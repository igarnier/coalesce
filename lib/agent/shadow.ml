(* Step 3.0's shadow. See shadow.mli. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client
module N = Host_needs
open Control_plane

type t = { file : string option; mutable unknown : string list; log : string -> unit; said : (string, unit) Hashtbl.t }

let save t =
  match t.file with
  | None -> ()
  | Some f -> (
      try Out_channel.with_open_bin f (fun oc -> List.iter (fun k -> output_string oc (k ^ "\n")) t.unknown)
      with Sys_error e -> t.log ("shadow: the unknown turns' file: " ^ e))

let create ~file ~state_read ~log =
  let unknown =
    match file with
    | Some f when Sys.file_exists f -> (
        try In_channel.with_open_bin f In_channel.input_lines |> List.filter (( <> ) "") with Sys_error _ -> [])
    | _ -> []
  in
  (* The running sandboxes are only known at the first pass: [state_read]
     false marks them there. *)
  let t = { file; unknown; log; said = Hashtbl.create 16 } in
  if not state_read then Hashtbl.replace t.said "<mark the running at the first pass>" ();
  t

let unknown_turns t = t.unknown

(* Said once per text. *)
let once t text =
  if not (Hashtbl.mem t.said text) then begin
    Hashtbl.replace t.said text ();
    t.log ("shadow: " ^ text)
  end

let ( let* ) = Result.bind
let api what r = Result.map_error (fun e -> Format.asprintf "%s: %a" what C.pp_error e) r

let pass_exn t ~client ~control ~project ~me ~code ~busy =
  let* l = api "tasks" (C.tasks client project C.no_filter) in
  let views = List.fold_left (fun m (v : Task_view.t) -> Id.Map.add v.task.id v m) Id.Map.empty l in
  let* records = Control_plane.list control ~labels:(labels ~project ~me ()) in
  let* volumes = Control_plane.volumes control ~labels:(labels ~project ~me ()) in
  (* A9's second case: at the first pass after a start without the state
     file, every sandbox running is not compared until seen stopped. *)
  if Hashtbl.mem t.said "<mark the running at the first pass>" then begin
    Hashtbl.remove t.said "<mark the running at the first pass>";
    let running = List.filter_map (fun r -> if State.is_running r.state then r.key else None) records in
    t.unknown <- List.sort_uniq compare (running @ t.unknown);
    if running <> [] then t.log (Printf.sprintf "shadow: state file not read at start: %d sandboxes not compared until stopped once" (List.length running));
    save t
  end;
  let stopped k = not (List.exists (fun r -> r.key = Some k && State.is_running r.state) records) in
  let before = t.unknown in
  t.unknown <- List.filter (fun k -> not (stopped k)) t.unknown;
  if t.unknown <> before then save t;
  (* Today's rule, per owner (the scope and the members by it). *)
  let index = Hashtbl.create 4 in
  let root_of (v : Task_view.t) =
    let o = v.task.owner in
    let idx =
      match Hashtbl.find_opt index o with
      | Some i -> i
      | None ->
          let i = Workstreams.index ~pin:Workstreams.Workspace_field ~me:o views in
          Hashtbl.add index o i;
          i
    in
    Workstreams.root_of idx v.task.id
  in
  let mine (v : Task_view.t) = Handle.equal v.task.owner me in
  let record_of r = List.find_opt (fun (x : record) -> task_of x = Some r && not (is_visit x)) records in
  let has_volume r = List.exists (fun (v : volume) -> match task_of (record_of_volume v) with Some x -> Id.equal x r | None -> false) volumes in
  let roots =
    Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        let acc = if mine v then root_of v :: acc else acc in
        let acc =
          match v.task.hosted.slot with
          | Some { occupants = Some { tasks; _ }; _ } when Id.Set.exists (fun o -> match Id.Map.find_opt o views with Some ov -> mine ov | None -> false) tasks -> id :: acc
          | _ -> acc
        in
        if mine v && (has_volume id || record_of id <> None) then id :: acc else acc)
      views []
    |> List.sort_uniq Id.compare
  in
  let sandbox_obs r : N.Sandbox_obs.t =
    match record_of r with
    | Some x -> (
        let rec_ = { N.Sandbox_obs.problems = List.map (fun (p : problem) -> Problem_kind.to_string p.pkind) x.problems } in
        match x.state with
        | State.Running -> Live rec_
        | State.Paused -> Suspended rec_
        | State.Exited -> Ended rec_
        | State.Creating -> Live rec_
        | State.Deleting | State.Gone | State.Unknown _ -> Absent { volume = has_volume r })
    | None -> Absent { volume = has_volume r }
  in
  let forge id : N.member_forge =
    match code with
    | None -> { branch = N.Not_known "no mirror"; merged = None }
    | Some c -> (
        let b = Code.Task_branch.of_task id in
        match Code.has_branch c b with
        | Ok false -> { branch = N.Seen None; merged = None }
        | Error e -> { branch = N.Not_known e; merged = None }
        | Ok true -> (
            match Result.bind (Code.tip ~branch:b c) Hosted.head_of_string with
            | Ok h -> { branch = N.Seen (Some h); merged = None }
            | Error e -> { branch = N.Not_known e; merged = None }))
  in
  let by_rule r = Id.Map.filter (fun _ (v : Task_view.t) -> Id.equal (root_of v) r) views in
  let observe ~unswept ~status r =
    match Id.Map.find_opt r views with
    | None -> None
    | Some root ->
        Some (N.slot_of ~unswept ~root ~by_rule:(by_rule r) ~views ~sandbox:(N.Seen (sandbox_obs r)) ~status ~forge ())
  in
  let unswept = N.unswept (List.filter_map (observe ~unswept:Id.Set.empty ~status:N.Not_asked) roots) in
  (* (b), the pin from the occupants: computed and logged where it differs
     from today's, never written until the session start moves (3.5). *)
  List.iter
    (fun (id, u) ->
      match (u, Id.Map.find_opt id views) with
      | Hosted.Set_pin (Some p), Some v when Host_fields.Workspace.get v <> Some p ->
          once t (Printf.sprintf "%s: the volumes would pin it to %s (today's pin: %s)" (Id.to_string id) (Id.to_string p)
            (match Host_fields.Workspace.get v with Some w -> Id.to_string w | None -> "none"))
      | _ -> ())
    (N.pins ~me views);
  let write id updates =
    match C.As_host.update_hosted (C.As_host.of_client client) project id updates with
    | Ok _ -> true
    | Error e ->
        once t (Format.asprintf "%s: %s refused: %a" (Id.to_string id) (String.concat "," (List.map Hosted.update_name updates)) C.pp_error e);
        false
  in
  List.iter
    (fun r ->
      let key = Option.bind (record_of r) (fun x -> x.key) in
      let status =
        match (record_of r, code) with
        | Some x, Some c when State.is_running x.state ->
            if (match key with Some k -> List.mem k t.unknown | None -> false) then N.Not_known "turns not known since a start without the state file"
            else (
              match git_status control x.id with
              | Error e -> N.Not_known ("git status: " ^ e)
              | Ok None -> N.Not_known "no git repository"
              | Ok (Some g) -> (
                  match Status_read.of_git ~code:c ~turn_running:(busy r) g with Ok st -> N.Seen st | Error e -> N.Not_known e))
        | _ -> N.Not_asked
      in
      match observe ~unswept ~status r with
      | None -> ()
      | Some so ->
          (match status with
          | N.Seen { turn_running = true; _ } -> once t (Printf.sprintf "%s: a turn running: not compared" (Id.to_string r))
          | _ -> ());
          if N.dirty so && (match status with N.Seen _ -> true | _ -> false) then begin
            let c = N.comparison ~me so in
            (* The world's order (c62bbe1b point 3): the occupants first;
               refused (stale, or not this host's right), the comparison's
               says are dropped and the slot left to the next pass or to
               its root's owner's host. A late answer is not taken
               (point 7): [write] counts only a known success. *)
            let fresh = match c.occupants with Some (turn, occupants) -> write r [ Hosted.Occupants { turn; occupants } ] | None -> true in
            let all = List.for_all (fun (id, u) -> write id [ u ]) c.updates in
            if fresh then List.iter (fun (id, _) -> once t (Printf.sprintf "%s: would say (on %s's slot)" (Id.to_string id) (Id.to_string r))) c.unsettled;
            (match c.mark with `Compared n when all && fresh -> ignore (write r [ Hosted.Compared { turn = n } ]) | _ -> ());
            if c.exports <> [] then once t (Printf.sprintf "%s: the typed rules would export %s" (Id.to_string r) (String.concat "," (List.map Id.to_string c.exports)))
          end;
          (* The disagreement on the volume (the log only, today decides). *)
          let today_holds = Sandbox_rules.holds (Workstreams.index ~pin:Workstreams.Workspace_field ~me views) r in
          let typed = N.collectable so in
          if typed && today_holds then once t (Printf.sprintf "%s: collectable by the typed rules, held by today's" (Id.to_string r));
          if (not typed) && (not today_holds) && not (N.dirty so) then once t (Printf.sprintf "%s: held by the typed rules, not by today's" (Id.to_string r)))
    roots;
  Ok ()

let pass t ~client ~control ~project ~me ~code ~busy =
  match pass_exn t ~client ~control ~project ~me ~code ~busy with
  | Ok () -> ()
  | Error e -> t.log ("shadow: pass not made: " ^ e)
  | exception e -> t.log ("shadow: pass failed: " ^ Printexc.to_string e)
