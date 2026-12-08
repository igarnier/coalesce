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
  (* A work volume: the typed collector's to judge at the host's pass
     (B1b), not judged here (no comparison is made by this listing). *)
  | Ours (Sandbox.Collect (Settled _)) ->
      "this server's; the typed collector's: destroyed once its slot is collectable (every member settled), as the host's pass judges it"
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
  let idx = Workstreams.index ~me views in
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

(* ---------- A reset (SPEC §10.4: coalesce agent reset) ---------- *)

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

let nothing = { dirty = Some false; modified = Some 0; untracked = []; untracked_truncated = false; unpushed = []; cannot_tell = None }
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

(* [agent sandboxes] writing (80f2dfbq, 7b2): the principal's lease for as
   long as [sw] runs, as a host holds it (one holder at a time: refused
   while a host holds it), renewed every third of its lifetime; lost, the
   run stops. *)
exception Lease_lost of string

let hold_lease ~sw ~clock ~client ~host =
  let* me, _ = who client in
  let holder = "sandboxes-" ^ Secret.hex 8 and ttl = 60 in
  match C.lease client me ~holder ~host ~ttl with
  | Error (C.Api { status = 409; _ }) ->
      Error (Printf.sprintf "an agent host holds %s's lease: stop it first, or use --dry-run" (Handle.to_string me))
  | Error e -> Error (Format.asprintf "the lease: %a" C.pp_error e)
  | Ok () ->
      Eio.Switch.on_release sw (fun () -> Eio.Cancel.protect (fun () -> try ignore (C.release_lease client me ~holder) with _ -> ()));
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec renew () =
            Eio.Time.sleep clock (float_of_int ttl /. 3.);
            (match C.lease client me ~holder ~host ~ttl with
            | Ok () -> ()
            | Error (C.Api { status = 409; message; _ }) -> raise (Lease_lost message)
            | Error _ -> ());
            renew ()
          in
          renew ());
      Ok ()

(* [agent attach] (80f2dfbq, 7b2b; model.md's A10, A11): before a prompt
   is relayed into a work sandbox, its root's Turn, as a prompt of the
   host's writes it, through the host-marked client: so as the sandbox's
   agent principal (a person has no host: refused). A visit's sandbox
   (A6: no mark, no work) writes none. A work volume with no mark is
   refused (the markless guard's to see). Any refusal: nothing to relay. *)
let mark_attach ~client ~control ~project ~sandbox =
  let* records = Control_plane.list control ~labels:[] in
  match List.find_opt (fun (r : record) -> r.id = sandbox || r.key = Some sandbox) records with
  | None -> Error (Printf.sprintf "no sandbox %s on the control plane" sandbox)
  | Some r when Control_plane.is_visit r -> Ok ()
  | Some r -> (
      (* Its root by its label (as Shadow and agent volumes read a
         record), its key checked to be this project's work key. *)
      match Control_plane.task_of r with
      | Some root when r.key = Some (Control_plane.key ~project root) -> (
          let* v = api "the root" (C.task client project root) in
          match v.task.hosted.slot with
          | Some sl when Hosted.collecting sl -> Error (Printf.sprintf "%s: its volume is being collected: nothing relayed" (Id.to_string root))
          | Some sl when Hosted.resetting sl -> Error (Printf.sprintf "%s: a reset of its volume is under way: nothing relayed" (Id.to_string root))
          (* No mark beside its volume (A11 broken: a volume from
             before, or made outside coalesce): a Turn would mark it
             before its occupants are recorded and hide it from the
             markless guard. The host compares it first. *)
          | None ->
              Error
                (Printf.sprintf
                   "%s: its volume has no mark (made before the typed marks, or outside coalesce): an agent host compares it first; nothing relayed"
                   (Id.to_string root))
          | Some sl -> (
              let expected = Some sl.turn in
              match C.As_host.update_hosted (C.As_host.of_client client) project root [ Turn { expected } ] with
              | Ok _ -> Ok ()
              | Error (C.Api { status = 409; _ } as e) -> Error (Format.asprintf "%s: its mark refused (%a): nothing relayed" (Id.to_string root) C.pp_error e)
              | Error e ->
                  Error
                    (Format.asprintf
                       "%s: its mark refused (%a): attach writes the sandbox's Turn as its agent principal, so run it with that principal's configuration (COALESCE_CONFIG or --token-file); nothing relayed"
                       (Id.to_string root) C.pp_error e)))
      | _ -> Error (Printf.sprintf "%s: not a work sandbox of project %s" sandbox project))

let reset ?(before_mark = ignore) ?(renew_every = 100.) ~client ~control ~project ~force ~log task =
  let* me, server = who client in
  (* The principal's lease: no agent host acts meanwhile (one holder at a
     time); a host started now fails to take it, and says so. *)
  let holder = "reset-" ^ Secret.hex 8 in
  let lease () = C.lease client me ~holder ~host:"coalesce agent reset" ~ttl:300 in
  match lease () with
  | Error (C.Api { status = 409; _ }) ->
      Error (Printf.sprintf "an agent host holds %s's lease: stop the agent host first" (Handle.to_string me))
  | Error e -> Error (Format.asprintf "the lease: %a" C.pp_error e)
  | Ok () ->
      Fun.protect ~finally:(fun () -> ignore (C.release_lease client me ~holder)) @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      (* Renewed: a destroy may take as long as the lease (n2epk78x). Lost, the
         reset goes on: its mark holds every turn. *)
      Eio.Fiber.fork_daemon ~sw (fun () ->
          let rec renew () =
            Eio_unix.sleep renew_every;
            (match lease () with Ok () -> () | Error e -> log (Format.asprintf "renewing the lease: %a" C.pp_error e));
            renew ()
          in
          renew ());
      let* views = views client project in
      let* () =
        match Id.Map.find_opt task views with
        | Some v when Handle.equal v.task.owner me -> Ok ()
        | Some _ -> Error (Id.to_string task ^ " is not " ^ Handle.to_string me ^ "'s: only its own workstreams are reset")
        | None -> Error ("no task " ^ Id.to_string task)
      in
      let idx = Workstreams.index ~me views in
      let root = Sandbox_rules.root_of idx task in
      let key = Control_plane.key ~project root in
      (* The root's mark (step 3.0's shadow: marks exist only where a
         shadow host wrote them). A reset under way is said on it
         ([Resetting]), so that no turn starts and no comparison is written
         meanwhile. One left unfinished (a stop, or a destroy whose outcome is
         not known) is finished by the next reset, not judged again
         (n2epk78x): its loss was accepted when its mark was written, and no
         turn has started since. It ends only with the volumes gone: an
         answer to a later destroy says nothing of the first. *)
      let mark = Option.bind (Id.Map.find_opt root views) (fun (v : Task_view.t) -> v.task.hosted.slot) in
      let earlier = match mark with Some s when Hosted.resetting s -> Some s.turn | _ -> None in
      let hosted us =
        match C.As_host.update_hosted (C.As_host.of_client client) project root us with
        | Ok _ -> Ok ()
        | Error e -> Error (Format.asprintf "%a" C.pp_error e)
      in
      let again = "Until the reset is done, no turn starts in this workstream, and only this command ends that: run this again" in
      let refused why = Error (if earlier = None then why else why ^ ". An earlier reset is unfinished. " ^ again) in
      let ( let+ ) r f = match r with Ok x -> f x | Error why -> refused why in
      let+ records = list control ~labels:(labels ~project ~me ()) in
      let+ vols = Control_plane.volumes control ~labels:(labels ~project ~me ()) in
      let found =
        match List.find_opt (fun (r : record) -> r.key = Some key) records with
        | Some r -> Some r
        | None -> Option.map record_of_volume (List.find_opt (fun (v : volume) -> v.vkey = key) vols)
      in
      let members =
        match List.assoc_opt root (Sandbox_rules.workstreams idx) with Some l -> l | None -> Option.to_list (Id.Map.find_opt root views)
      in
      (* The volumes gone: recorded on the board. *)
      let finish ~turn risk =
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
            if v.task.hosted.session <> None then
              match C.As_host.update_hosted (C.As_host.of_client client) project v.task.id [ Hosted.Set_session None ] with
              | Ok _ -> ()
              | Error e -> note_failed ("the session of " ^ Id.to_string v.task.id ^ " could not be cleared") e)
          members;
        let lost =
          if earlier <> None then " It was begun earlier and finished now: what the workspace held was not looked at again."
          else if nothing_at_risk risk then ""
          else " Lost (forced): " ^ at_risk_to_string risk ^ "."
        in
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
      in
      match (found, earlier) with
      | None, Some n ->
          log "the earlier reset had deleted the sandbox and its volumes; it is recorded now";
          finish ~turn:(Some n) nothing
      | _ ->
      let+ r = match found with Some r -> Ok r | None -> Error ("no sandbox or volume for " ^ Id.to_string root ^ "'s workstream") in
      let+ owned =
        match Owned.classify ~server ~own_key:(own_key ~project ~me views) r with
        | `Ours o -> Ok o
        | `Adoptable a -> Ok (Owned.for_reset a)
        | `Not_ours _ -> Error "another server's sandbox (or one under a key not ours): never reset from here"
      in
      (* The heads at the forge (80f2dfbq, B3c: the typed value's
         At_forge.head, host.export no longer read): a reset loses only
         what is not there. A task waiting (Waiting.head: its work in the
         host's mirror, not pushed) is not counted: its branch is at risk,
         as before (the mirror may lose it). *)
      let pushed =
        List.filter_map
          (fun (v : Task_view.t) -> match v.task.hosted.work with At_forge { head; _ } -> Some (Hosted.head_to_string head) | _ -> None)
          members
      in
      let risk = if earlier = None then at_risk control r ~pushed else nothing in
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
        let give_up e =
          match turn with
          | None -> Error e
          | Some n -> (
              match hosted [ Not_collected { turn = n } ] with
              | Ok () -> Error (e ^ " (nothing deleted: the reset is given up, the mark is as it was)")
              | Error e' -> Error (e ^ "; giving the reset up on its mark was refused: " ^ e'))
        in
        match destroy control ~log (Reset_by me) owned with
        | Ok () -> finish ~turn risk
        (* This one touched no volume; an earlier one may have. *)
        | Error (Delete_failed e) -> if earlier = None then give_up e else refused e
        | Error (Delete_not_known e) ->
            let risked = if nothing_at_risk risk then "" else " At risk (forced): " ^ at_risk_to_string risk ^ "." in
            Error
              (Printf.sprintf "%s. Whether the sandbox and its volumes are deleted is not known.%s %s" e risked
                 (if turn = None then "Run this again" else again))
