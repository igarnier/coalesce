open Coalesce_core
open Control_plane

type start = [ `Create of string | `Resume of string ]

type t = {
  control : control;
  server : string option;
  project : string;
  me : Handle.t;
  log : string -> unit;
  now : unit -> float;
  unanswered : (start, float) Hashtbl.t;
      (* Without an answer, yet or at all, and when they were sent: the control
         plane may go on with them, whatever the record says. *)
  start_takes : float;
}

let make ?(start_takes = 600.) ~now ~control ~server ~project ~me ~log () =
  { control; server; project; me; log; now; unanswered = Hashtbl.create 4; start_takes }

(* Over, done or not: the listing says what there is. *)
let drop_old_starts t = Hashtbl.filter_map_inplace (fun _ sent -> if t.now () -. sent < t.start_takes then Some sent else None) t.unanswered

let starting t what f =
  drop_old_starts t;
  Hashtbl.replace t.unanswered (what :> start) (t.now ());
  let answer = f () in
  (match answer with Error (Not_answered _) -> () | Ok _ | Error (Start_failed _ | Start_refused _) -> Hashtbl.remove t.unanswered (what :> start));
  answer

(* Those it runs: every state but one being deleted, a state not known
   included: the one exception to leaving it alone, since it may be running
   the agent of a principal cut off (a suspension keeps its volumes). *)
let runs records =
  List.filter
    (fun (r : record) ->
      r.suspended = None
      && match r.state with Creating | Running | Paused | Exited | Gone | Unknown _ -> true | Deleting -> false)
    records

(* Ours suspended (or removed, volumes kept, by a control plane
   without suspend). Unlabelled ones under this project's keys are
   suspended too, without being checkable against tasks (the board
   refuses us): this can suspend another server's sandbox made
   before the label, of a project with the same id. Deliberately:
   a principal cut off must have its agents stopped, a suspension
   keeps everything, and it lasts only while unlabelled sandboxes
   of the project remain. Never deleted for that
   (Suspendable.cut_off; SPEC §10.4). Another server's (its
   label) left alone. *)
let stop_one t (r : record) =
  match Suspendable.cut_off ~server:t.server ~project:t.project r with
  | None -> `Settled
  | Some s -> (
      let ours = match Owned.classify ~server:t.server ~own_key:(fun _ -> false) r with `Ours o -> Some o | _ -> None in
      (* A visit's volumes too: the collector's, once its visit is over. *)
      let removed why o =
        match delete t.control o with
        | Ok () ->
            t.log (Printf.sprintf "%s: cut off%s: removed (volumes kept)" r.id why);
            `Settled
        | Error e ->
            t.log (Printf.sprintf "%s: %s" r.id e);
            `May_run
      in
      match (suspend t.control s, ours) with
      | Ok (), _ ->
          t.log (Printf.sprintf "%s: suspended (cut off)" r.id);
          `Settled
      | Error `Unsupported, Some o -> removed "" o
      | Error (`Unfinished _), Some o -> removed ", its creation not finished" o
      | Error (`Unsupported | `Unfinished _), None ->
          t.log (Printf.sprintf "%s: cut off, not ours by label: left running" r.id);
          `Not_ours
      | Error (`Failed e), _ ->
          t.log (Printf.sprintf "%s: suspend: %s" r.id e);
          `May_run)

let say t why running =
  if running <> [] then t.log (Printf.sprintf "cut off from project %s (%s): suspending its %d sandbox(es)" t.project why (List.length running))

(* At once, so many: one that hangs holds no other. If so many hang, the ones
   after them wait for as long as a request may take ([Deadline.sandbox]), so for
   the whole cut-off: they are then among those that may still run. *)
let at_once = 8

let pass ~dry_run t why records =
  let running = runs records in
  say t why running;
  if not dry_run then Eio.Fiber.List.iter ~max_fibers:at_once (fun r -> ignore (stop_one t r)) running

type left = { listed : bool; may_run : string list; not_ours : string list }

let settled l = l.listed && l.may_run = []

let say_left log = function
  | { listed = false; _ } -> log "cut off: the control plane did not say which sandboxes there are: they may still run, and their agents with them"
  | { may_run = []; not_ours = []; _ } -> log "cut off: every sandbox is suspended"
  | { may_run; not_ours; _ } ->
      if may_run <> [] then log ("cut off: these sandboxes may still run, and their agents with them: " ^ String.concat ", " may_run);
      if not_ours <> [] then log ("cut off: these sandboxes can't be stopped from here, as they aren't this server's by their label: " ^ String.concat ", " not_ours)

let stop ?(every = 5.) ?(within = 300.) ~clock t =
  drop_old_starts t;
  let left = ref { listed = false; may_run = []; not_ours = [] } in
  let requests = Eio.Semaphore.make at_once in
  let request f =
    Eio.Semaphore.acquire requests;
    Fun.protect ~finally:(fun () -> Eio.Semaphore.release requests) f
  in
  let records () = list t.control ~labels:(labels ~project:t.project ~me:t.me ()) in
  (* One whose resume has no answer still reads as suspended: suspended
     again, which the control plane does after the resume. *)
  let running l =
    let runs = runs l in
    List.filter (fun (r : record) -> List.memq r runs || (r.suspended <> None && Hashtbl.mem t.unanswered (`Resume r.id))) l
  in
  (* Each sandbox with its own tries, so that a slow one delays no other's. *)
  let rec stop_until (r : record) =
    let settled () =
      Hashtbl.remove t.unanswered (`Resume r.id);
      left := { !left with may_run = List.filter (( <> ) r.id) !left.may_run }
    in
    match request (fun () -> stop_one t r) with
    | `Settled -> settled ()
    | `Not_ours ->
        settled ();
        left := { !left with not_ours = r.id :: !left.not_ours }
    | `May_run -> (
        Eio.Time.sleep clock every;
        (* Read again: an unanswered suspend may have been done, or the
           sandbox be gone. *)
        match request records with
        | Error e ->
            t.log e;
            stop_until r
        | Ok l -> ( match List.find_opt (fun (x : record) -> x.id = r.id) (running l) with Some r -> stop_until r | None -> settled ()))
  in
  (* A create without an answer, not listed yet: stopped once it is. *)
  let rec appear key =
    Eio.Time.sleep clock every;
    match request records with
    | Error e ->
        t.log e;
        appear key
    | Ok l -> (
        match List.find_opt (fun (r : record) -> r.key = Some key) l with
        | None -> appear key
        | Some r ->
            left := { !left with may_run = r.id :: List.filter (( <> ) key) !left.may_run };
            stop_until r)
  in
  let rec first () =
    match records () with
    | Ok l ->
        let running = running l in
        let unlisted =
          Hashtbl.fold
            (fun what _ keys ->
              match what with `Create key when not (List.exists (fun (r : record) -> r.key = Some key) l) -> key :: keys | _ -> keys)
            t.unanswered []
        in
        left := { listed = true; may_run = List.map (fun (r : record) -> r.id) running @ unlisted; not_ours = [] };
        say t "its access is gone" running;
        Eio.Fiber.both (fun () -> Eio.Fiber.List.iter stop_until running) (fun () -> Eio.Fiber.List.iter appear unlisted)
    | Error e ->
        t.log e;
        Eio.Time.sleep clock every;
        first ()
  in
  ignore (Coalesce_request.Deadline.within within first : unit option);
  !left

type request = {
  asked : unit Eio.Promise.t;
  ask : unit Eio.Promise.u;
  left : left Eio.Promise.t;
  answer : left Eio.Promise.u;
  every : float option;
  within : float option;
}

let request ?every ?within () =
  let asked, ask = Eio.Promise.create () and left, answer = Eio.Promise.create () in
  { asked; ask; left; answer; every; within }

let now c =
  ignore (Eio.Promise.try_resolve c.ask ());
  Eio.Promise.await c.left

let asked c = Eio.Promise.await c.asked

let serve ~clock t c = ignore (Eio.Promise.try_resolve c.answer (stop ?every:c.every ?within:c.within ~clock t))
