(* A host's sandboxes by hand (xjqryv5a). See sandbox_admin.mli. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client
open Control_plane

type status = Ours of Sandbox.verdict | Made_before_label of Id.t | Another_server of string | Unknown
type line = { volume : volume; status : status }

let ( let* ) = Result.bind
let api what r = Result.map_error (fun e -> Format.asprintf "%s: %a" what C.pp_error e) r

let views client project =
  let* l = api "tasks" (C.tasks client project C.no_filter) in
  Ok (List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty l)

(* Who we are: the principal, and this server's identity. *)
let who client =
  let* me = api "whoami" (C.whoami client) in
  let* server = api "the server's identity" (C.server_id client) in
  Ok (me.handle, server)

(* Our own tasks' keys: what an unlabelled sandbox may be ours by. *)
let own_key ~project ~me views k =
  Id.Map.exists (fun id (v : Task_view.t) -> Handle.equal v.task.owner me && List.mem k (task_keys ~project ~me id)) views

let status_to_string = function
  | Ours (Sandbox.Collect reason) -> "this server's; collectable: " ^ reason_to_string reason
  | Ours (Sandbox.Keep why) -> "this server's; kept: " ^ why
  | Made_before_label id ->
      Printf.sprintf "made before the label, under task %s: never collected; coalesce agent reset %s removes it" (Id.to_string id)
        (Id.to_string id)
  | Another_server s -> Printf.sprintf "another server's (%s): never touched" s
  | Unknown ->
      "unlabelled, of no task of ours: neither collected nor reset; remove it on the control plane (DELETE \
       /v1/sandboxes/<its id> without keepVolume)"

let volumes ~client ~control ~project =
  let* me, server = who client in
  let* views = views client project in
  (* One index of the views read, for every verdict of the listing. *)
  let idx = Workstreams.index ~pin:Workstreams.Workspace_field ~me views in
  let* vs = Control_plane.volumes control ~labels:(labels ~project ~me ()) in
  let push = Push_expected.create client ~project in
  Push_expected.refresh push;
  let expects_push = Push_expected.expects push in
  let reviews = Id.Set.of_list (Sandbox_rules.reviewing ~expects_push ~me views) in
  let answers =
    Id.Set.of_list (Sandbox_rules.answering ~review_runs:(Owed.reviews ~expects_push ~me) ~me views)
  in
  let line (v : volume) =
    let r = record_of_volume v in
    let status =
      match Owned.classify ~server ~own_key:(own_key ~project ~me views) r with
      | `Ours o -> (
          if v.in_use then Ours (Sandbox.Keep "in use by its sandbox")
          else
            match Sandbox.listing_verdict ~client ~project ~me ~reviews ~answers idx (Owned.record o) with
            | Ok verdict -> Ours verdict
            | Error () -> Ours (Sandbox.Keep "a read failed: no verdict now"))
      | `Adoptable a -> (
          match task_of (Owned.Adoptable.record a) with Some id -> Made_before_label id | None -> Unknown)
      | `Not_ours r -> ( match List.assoc_opt label_server r.labels with Some s -> Another_server s | None -> Unknown)
    in
    { volume = v; status }
  in
  Ok (List.map line vs)

(* ---------- The switch's counts (g028244k's model §6 step 4; 80f2dfbq) ---------- *)

type foreign = { task : Id.t; volume : string; rule_root : Id.t; another_owner : bool }

type check = {
  principal : Handle.t;
  agents : Handle.t list;
  sweep : string list;
  resumed : string list;
  recreated : string list;
  other : (string * string) list;
  visits : string list;
  unlabelled : line list;
  foreign : foreign list;
  unreadable : (string * string) list;
  no_pr : Id.t list option;
  valued : Id.t list;
  given_up : Id.t list;
}

let switch_check ~client ~control ~project ~forge =
  let* lines = volumes ~client ~control ~project in
  let* me, _ = who client in
  let* views = views client project in
  let* members = api "members" (C.members client project) in
  let* principals = api "principals" (C.principals client) in
  let agents =
    List.filter_map
      (fun (m : Member.t) ->
        match List.find_opt (fun (p : Principal.t) -> Handle.equal p.handle m.handle) principals with
        | Some { kind = Principal.Agent; disabled = false; _ } -> Some m.handle
        | _ -> None)
      members
  in
  let* records = Control_plane.list control ~labels:(labels ~project ~me ()) in
  (* A visit's (a review's, an answer's: A6, no work, no mark, never
     swept): left out, by its key, and said. *)
  let ours = List.filter (fun (l : line) -> match l.status with Ours _ -> true | _ -> false) lines in
  let visits = List.filter_map (fun (l : line) -> if is_visit_volume l.volume then Some l.volume.vkey else None) ours in
  let ours = List.filter (fun (l : line) -> not (is_visit_volume l.volume)) ours in
  (* Count 1, by what the sweep does to read each (SH-2): a kept volume
     with no sandbox, made; a sandbox paused, resumed; one exited,
     recreated. *)
  let kept = List.filter_map (fun (l : line) -> if not l.volume.in_use then Some l.volume.vkey else None) ours in
  (* Every sandbox of ours, by its state, with no wildcard: a running one
     is read (count 3); any other lands in count 1 by what the sweep does,
     and in count 3's "not readable", with why. *)
  let resumed = ref [] and recreated = ref [] and other = ref [] and unread = ref [] in
  List.iter
    (fun r ->
      match (r.key, task_of r) with
      | Some k, Some _ when not (is_visit r) -> (
          let not_read why = unread := (k, why) :: !unread in
          match r.state with
          | State.Running -> ()
          | State.Paused ->
              resumed := k :: !resumed;
              not_read "paused: read once resumed by the sweep"
          | State.Exited ->
              recreated := k :: !recreated;
              not_read "exited: read once recreated by the sweep"
          | State.Creating ->
              other := (k, "being made") :: !other;
              not_read "being made: read once running"
          | State.Deleting ->
              other := (k, "being deleted") :: !other;
              not_read "being deleted"
          | State.Gone ->
              other := (k, "gone") :: !other;
              not_read "gone"
          | State.Unknown st ->
              other := (k, "in a state not known: " ^ st) :: !other;
              not_read ("in a state not known: " ^ st))
      | _ -> ())
    records;
  let resumed = List.rev !resumed and recreated = List.rev !recreated and other = List.rev !other in
  let unlabelled = List.filter (fun (l : line) -> match l.status with Made_before_label _ | Unknown -> true | Ours _ | Another_server _ -> false) lines in
  (* Count 3, a preview: in each running sandbox of ours, the task branches
     whose task's root by today's rule (its owner's index, today's pin) is
     not this sandbox's. A kept volume cannot be read without making its
     sandbox: listed as not readable, not guessed. *)
  let index = Hashtbl.create 4 in
  let root_by_rule (v : Task_view.t) =
    let owner = v.task.owner in
    let idx =
      match Hashtbl.find_opt index owner with
      | Some i -> i
      | None ->
          let i = Workstreams.index ~pin:Workstreams.Workspace_field ~me:owner views in
          Hashtbl.add index owner i;
          i
    in
    Workstreams.root_of idx v.task.id
  in
  let foreign =
    List.concat_map
      (fun (r : record) ->
        match task_of r with
        | Some root when State.is_running r.state && not (is_visit r) -> (
            let k = Option.value r.key ~default:r.id in
            match git_status control r.id with
            | Error e -> unread := (k, "its git status: " ^ e) :: !unread; []
            | Ok None -> unread := (k, "no git repository in its workspace") :: !unread; []
            | Ok (Some g) ->
                List.filter_map
                  (fun (name, _) ->
                    match String.split_on_char '/' name with
                    | [ "coalesce"; t ] -> (
                        match Option.bind (Result.to_option (Id.of_string t)) (fun id -> Id.Map.find_opt id views) with
                        | Some v when not (Id.equal (root_by_rule v) root) ->
                            let another_owner = match Id.Map.find_opt root views with Some rv -> not (Handle.equal rv.task.owner v.task.owner) | None -> true in
                            Some { task = v.task.id; volume = Option.value r.key ~default:r.id; rule_root = root_by_rule v; another_owner }
                        | _ -> None)
                    | _ -> None)
                  g.branches)
        | _ -> [])
      records
  in
  let unreadable = List.map (fun k -> (k, "kept, no sandbox: read by the sweep after the switch")) kept @ List.rev !unread in
  (* Count 5, a preview: our tasks with export work whose head is pushed
     and that have no pull request. *)
  let no_pr =
    if not forge then None
    else
    Some (Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        if
          Handle.equal v.task.owner me
          && Hosted.export_work v.effective_status
          && (match Host_fields.Export.get v with Some (Head _) -> true | _ -> false)
          && Host_fields.Pr.get v = None
        then id :: acc
        else acc)
      views []
    |> List.rev)
  in
  (* The project's tasks, every owner's, whose typed value is not empty
     (7b1b): none at the switch; else wiped first, the hosts stopped. *)
  let valued = Id.Map.fold (fun id (v : Task_view.t) acc -> if Hosted.equal (Hosted.wiped v.task.hosted) v.task.hosted then acc else id :: acc) views [] |> List.rev in
  (* What the wipe keeps (a person's decision), said beside it. *)
  let given_up =
    Id.Map.fold (fun id (v : Task_view.t) acc -> match v.task.hosted.work with Refused { refusal = Given_up _; _ } -> id :: acc | _ -> acc) views []
    |> List.rev
  in
  Ok { principal = me; agents; sweep = kept; resumed; recreated; other; visits; unlabelled; foreign; unreadable; no_pr; valued; given_up }

let check_lines c =
  let others = List.filter (fun h -> not (Handle.equal h c.principal)) c.agents in
  let n l = string_of_int (List.length l) in
  [ Printf.sprintf "The switch's counts for %s, this principal only (g028244k's model, step 4)." (Handle.to_string c.principal);
    "";
    "Conditions of the switch (3.0's deploy):";
    Printf.sprintf "  1. sandboxes the switch would make, resume or recreate once, to read their volumes: %d"
      (List.length c.sweep + List.length c.resumed + List.length c.recreated + List.length c.other);
    (* One at a time (7a's sweep): each a sandbox made, about 30 s, then
       one status read, about 5 s. *)
    (let n = List.length c.sweep + List.length c.resumed + List.length c.recreated + List.length c.other in
     Printf.sprintf "     about %d minute%s for the sweep, one at a time (about 35 s each: a sandbox made, then read)"
       ((n * 35 + 59) / 60) (if (n * 35 + 59) / 60 = 1 then "" else "s"));
    Printf.sprintf "     made, on a kept volume with no sandbox: %s" (n c.sweep) ]
  @ List.map (fun k -> "       " ^ k) c.sweep
  @ [ Printf.sprintf "     resumed, paused: %s" (n c.resumed) ]
  @ List.map (fun k -> "       " ^ k) c.resumed
  @ [ Printf.sprintf "     recreated, exited: %s" (n c.recreated) ]
  @ List.map (fun k -> "       " ^ k) c.recreated
  @ (if c.other = [] then [] else Printf.sprintf "     in another state (read once running): %s" (n c.other) :: List.map (fun (k, st) -> "       " ^ k ^ ": " ^ st) c.other)
  @ (if c.visits = [] then []
     else Printf.sprintf "     left out: visits' volumes (a review's or an answer's: no work, never swept): %s" (n c.visits) :: List.map (fun k -> "       " ^ k) c.visits)
  @ [ Printf.sprintf "  2. sandboxes or volumes without this server's label: %s" (n c.unlabelled) ]
  @ List.map (fun (l : line) -> "       " ^ l.volume.vkey ^ ": " ^ status_to_string l.status) c.unlabelled
  @ [ Printf.sprintf
        "  and the project's tasks (every owner's) whose typed value holds what the hosts derive: %s; none at the switch, else run coalesce agent wipe-hosted first, every agent host stopped"
        (n c.valued) ]
  @ List.map (fun id -> "       " ^ Id.to_string id) c.valued
  @ (if c.given_up = [] then []
     else Printf.sprintf "     kept by the wipe, a person's decision: given up, %s (lift one to have it tried again)" (n c.given_up)
          :: List.map (fun id -> "       " ^ Id.to_string id) c.given_up)
  @ [ "";
      "Previews (each binds a later move, and is counted again then):";
      Printf.sprintf
        "  3. task branches (some may hold no commits) in a running sandbox of another root than today's rule gives (binds the session start's move, 3.5): %s"
        (n c.foreign) ]
  @ List.map
      (fun f ->
        Printf.sprintf "       %s in %s (its root by today's rule: %s)%s" (Id.to_string f.task) f.volume (Id.to_string f.rule_root)
          (if f.another_owner then ", another owner's volume" else ""))
      c.foreign
  @ [ Printf.sprintf "     not readable now: %s" (n c.unreadable) ]
  @ List.map (fun (k, why) -> "       " ^ k ^ ": " ^ why) c.unreadable
  @ [
      "  4. forge branches a person removed or replaced after the push (binds the exporter's move, 3.2): not measured now; it needs the mirror's fetch, counted when 3.2 is planned";
      (match c.no_pr with
      | None -> "  5. tasks at the forge without their pull request (binds the pull requests' move, 3.3): no forge (--with-forge not given): not applicable"
      | Some l -> Printf.sprintf "  5. tasks at the forge without their pull request (binds the pull requests' move, 3.3): %s" (n l)) ]
  @ List.map (fun id -> "       " ^ Id.to_string id) (Option.value c.no_pr ~default:[])
  @ [ "";
      (if c.unlabelled = [] then Printf.sprintf "This principal: no unlabelled sandbox; %s to make once." (n c.sweep)
       else "This principal: unlabelled sandboxes to settle first (coalesce agent reset, or the control plane).");
      (match others with
      | [] -> "No other agent principal in the project: the conditions above are the whole project's."
      | l -> "Not ready from this run alone: run it as each of " ^ String.concat ", " (List.map Handle.to_string l) ^ ".") ]

type at_risk = {
  dirty : bool option;
  modified : int option;
  untracked : string list;
  untracked_truncated : bool;
  unpushed : (string * string) list;
  cannot_tell : string option;
}

let nothing_at_risk a =
  a.cannot_tell = None && a.dirty = Some false && a.untracked = [] && (not a.untracked_truncated) && a.unpushed = []

let at_risk_to_string a =
  let parts =
    (match a.cannot_tell with Some why -> [ "could not be inspected: " ^ why ] | None -> [])
    @ (match a.dirty with Some true -> [ "uncommitted changes" ] | None when a.cannot_tell = None -> [ "whether it has uncommitted changes (unknown)" ] | _ -> [])
    @ (match a.modified with Some n when n > 0 -> [ Printf.sprintf "%d changed tracked file%s" n (if n = 1 then "" else "s") ] | _ -> [])
    @ (match a.untracked with
      | [] -> []
      | l -> [ Printf.sprintf "untracked files: %s%s" (String.concat ", " l) (if a.untracked_truncated then ", and more" else "") ])
    @ List.map (fun (b, tip) -> Printf.sprintf "branch %s at %s, not pushed" b (String.sub tip 0 (min 12 (String.length tip)))) a.unpushed
  in
  match parts with [] -> "nothing the check sees" | l -> String.concat "; " l

let unknown why = { dirty = None; modified = None; untracked = []; untracked_truncated = false; unpushed = []; cannot_tell = Some why }

(* What the workspace holds that nothing pushed: as the git endpoint shows
   it, erring towards refusing (a branch counts as pushed only if its tip
   is one of the workstream's pushed heads, or an upstream tip). The
   endpoint shows no stashes: they are not checked. *)
let at_risk control (r : record) ~pushed =
  if not (State.is_running r.state) then unknown ("the sandbox is " ^ State.to_string r.state ^ ", not running")
  else
    match git_status control r.id with
    | Error e -> unknown ("its git status: " ^ e)
    (* No repository: the workspace may still hold the agent's files. *)
    | Ok None -> unknown "its workspace has no git repository: what it holds cannot be told"
    | Ok (Some g) ->
        let upstream = List.map snd g.upstream in
        {
          dirty = g.dirty;
          modified = g.modified;
          untracked = g.untracked;
          untracked_truncated = g.untracked_truncated;
          unpushed = List.filter (fun (_, tip) -> not (List.mem tip pushed || List.mem tip upstream)) g.branches;
          cannot_tell = None;
        }

let reset ?(before_mark = ignore) ~client ~control ~project ~force ~log task =
  let* me, server = who client in
  (* The principal's lease: no agent host acts meanwhile (one holder at a
     time); a host started now fails to take it, and says so. *)
  let holder = "reset-" ^ Secret.hex 8 in
  match C.lease client me ~holder ~host:"coalesce agent reset" ~ttl:300 with
  | Error (C.Api { status = 409; _ }) ->
      Error (Printf.sprintf "an agent host holds %s's lease: stop the agent host first" (Handle.to_string me))
  | Error e -> Error (Format.asprintf "the lease: %a" C.pp_error e)
  | Ok () ->
      Fun.protect ~finally:(fun () -> ignore (C.release_lease client me ~holder)) @@ fun () ->
      let* views = views client project in
      let* () =
        match Id.Map.find_opt task views with
        | Some v when Handle.equal v.task.owner me -> Ok ()
        | Some _ -> Error (Id.to_string task ^ " is not " ^ Handle.to_string me ^ "'s: only its own workstreams are reset")
        | None -> Error ("no task " ^ Id.to_string task)
      in
      let idx = Workstreams.index ~pin:Workstreams.Workspace_field ~me views in
      let root = Sandbox_rules.root_of idx task in
      let key = Control_plane.key ~project root in
      (* The root's mark (step 3.0's shadow: marks exist only where a
         shadow host wrote them). A reset under way is said on it
         ([Resetting]), so that no turn starts and no comparison is written
         meanwhile; one left by a stop is finished by the next reset, or,
         that one refused, given up (A1 of coalesce-61's review). *)
      let mark = Option.bind (Id.Map.find_opt root views) (fun (v : Task_view.t) -> v.task.hosted.slot) in
      let earlier = match mark with Some s when Hosted.resetting s -> Some s.turn | _ -> None in
      let hosted us =
        match C.As_host.update_hosted (C.As_host.of_client client) project root us with
        | Ok _ -> Ok ()
        | Error e -> Error (Format.asprintf "%a" C.pp_error e)
      in
      let refused why =
        match earlier with
        | None -> Error why
        | Some n -> (
            match hosted [ Not_collected { turn = n } ] with
            | Ok () -> Error (why ^ ". The earlier reset, left unfinished, is given up: the mark is as it was, and the prompts go again")
            | Error e -> Error (why ^ ". Giving up the earlier unfinished reset was refused: " ^ e))
      in
      let ( let+ ) r f = match r with Ok x -> f x | Error why -> refused why in
      let+ records = list control ~labels:(labels ~project ~me ()) in
      let+ vols = Control_plane.volumes control ~labels:(labels ~project ~me ()) in
      let found =
        match List.find_opt (fun (r : record) -> r.key = Some key) records with
        | Some r -> Some r
        | None -> Option.map record_of_volume (List.find_opt (fun (v : volume) -> v.vkey = key) vols)
      in
      match (found, earlier) with
      | None, Some n -> (
          (* The earlier reset's destroy was done, its record not. *)
          match hosted [ Collected { turn = n } ] with
          | Ok () ->
              log "the earlier reset had deleted the sandbox and its volumes; its record is written now";
              Ok ({ dirty = Some false; modified = Some 0; untracked = []; untracked_truncated = false; unpushed = []; cannot_tell = None }, [])
          | Error e -> Error ("the earlier reset's record (its destroy done) was refused: " ^ e))
      | _ ->
      let+ r = match found with Some r -> Ok r | None -> Error ("no sandbox or volume for " ^ Id.to_string root ^ "'s workstream") in
      let+ owned =
        match Owned.classify ~server ~own_key:(own_key ~project ~me views) r with
        | `Ours o -> Ok o
        | `Adoptable a -> Ok (Owned.for_reset a)
        | `Not_ours _ -> Error "another server's sandbox (or one under a key not ours): never reset from here"
      in
      let members =
        match List.assoc_opt root (Sandbox_rules.workstreams idx) with Some l -> l | None -> Option.to_list (Id.Map.find_opt root views)
      in
      (* The heads pushed: never "none" or "failed". *)
      let pushed = List.filter_map Host_fields.Export.head members in
      let risk = at_risk control r ~pushed in
      if (not (nothing_at_risk risk)) && not force then
        refused ("would lose: " ^ at_risk_to_string risk ^ ". Push it first, or give --force to reset anyway")
      else
        (* Said on the mark before the destroy: a Turn landed since the
           read refuses it, and nothing is destroyed. *)
        let+ () =
          match (mark, earlier) with
          | None, _ | _, Some _ -> Ok ()
          | Some s, None -> (
              before_mark ();
              match C.As_host.update_hosted (C.As_host.of_client client) project root [ Resetting { turn = s.turn } ] with
              | Ok _ -> Ok ()
              | Error (C.Api { status = 409; details; _ } as e) when List.assoc_opt "reason" details = Some (`String "stale") ->
                  Error (Format.asprintf "a turn started in this workstream meanwhile (%a): try again" C.pp_error e)
              | Error e -> Error (Format.asprintf "the workstream's mark refused the reset: %a" C.pp_error e))
        in
        let turn = match mark with Some s -> Some s.turn | None -> None in
        match destroy control ~log (Reset_by me) owned with
        | Error e -> (
            match turn with
            | Some n -> (
                match hosted [ Not_collected { turn = n } ] with
                | Ok () -> Error (e ^ " (the reset given up: the mark is as it was)")
                | Error e' -> Error (e ^ "; giving the reset up on its mark was refused: " ^ e'))
            | None -> Error e)
        | Ok () ->
        let unrecorded = ref [] in
        (match turn with
        | Some n -> (
            match hosted [ Collected { turn = n } ] with
            | Ok () -> ()
            | Error e -> unrecorded := ("the mark's Collected (" ^ e ^ "); the host's next pass writes it") :: !unrecorded)
        | None -> ());
        (* The reset happened: what records it is said if it fails, never
           a failure of the command (the person can write it by hand). *)
        let note_failed what e = unrecorded := Format.asprintf "%s: %a" what C.pp_error e :: !unrecorded in
        (* The sessions it recorded are in the deleted volumes. *)
        List.iter
          (fun (v : Task_view.t) ->
            if Host_fields.Acp_session.get v <> None then
              match C.As_host.edit_task (C.As_host.of_client client) project v.task.id Host_fields.Acp_session.unset with
              | Ok _ -> ()
              | Error e -> note_failed ("the session field of " ^ Id.to_string v.task.id ^ " could not be cleared") e)
          members;
        let lost = if nothing_at_risk risk then "" else " Lost (forced): " ^ at_risk_to_string risk ^ "." in
        (match
           C.As_host.post (C.As_host.of_client client) project (Entry.Task root) Note
             (Printf.sprintf
                "**Reset** by whoever runs %s's agent host: this workstream's sandbox and its volumes are deleted, \
                 the agent's session with them; the next sandbox starts from scratch.%s"
                (Handle.to_string me) lost)
         with
        | Ok _ -> ()
        | Error e -> note_failed ("the note on " ^ Id.to_string root ^ " could not be posted") e);
        Ok (risk, List.rev !unrecorded)
