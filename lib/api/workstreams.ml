(* A principal's workstreams (SPEC §10.4): the agent host's rule and the
   web UI's Agents page, one definition (xmtg3j0s). See workstreams.mli. *)

open Coalesce_core
open V1

let open_ (v : Task_view.t) = Climb.open_ v.effective_status

type t = {
  me : Handle.t;
  views : Task_view.t Id.Map.t;
  roots : Id.t Id.Map.t;  (** of every task in the views *)
  unreadable : (Id.t * string) list;
}

type pin_source = Workspace_field | Hosted_pin

let pin_text ~pin (v : Task_view.t) =
  match pin with Workspace_field -> Task.String_map.find_opt Task.Host.workspace v.task.fields | Hosted_pin -> None

let pin_of ~pin (v : Task_view.t) =
  match pin with
  | Workspace_field -> Option.bind (pin_text ~pin v) (fun s -> Result.to_option (Id.of_string s))
  | Hosted_pin -> v.task.hosted.pin

let index ~pin:source ~me (views : Task_view.t Id.Map.t) =
  let pin_text = pin_text ~pin:source and pin = pin_of ~pin:source in
  let mine (v : Task_view.t) = Handle.equal v.task.owner me in
  let root_of id =
    match Id.Map.find_opt id views with
    | None -> id
    | Some v when not (mine v) -> id
    | Some v ->
        (* A closed task climbs through closed ones too (its export, kept
           for it); an open one through open ones only. *)
        let start_open = open_ v in
        let rec up (x : Task_view.t) =
          (* Taken as it is: a pinned root may pin elsewhere itself (its own
             work began elsewhere), which is not climbed. *)
          match pin x with
          | Some p -> p
          | None -> (
              match x.task.parent with
              | Some pid -> (
                  match Id.Map.find_opt pid views with
                  | Some pv when Climb.continues ~owner:me ~start_open ~parent_owner:pv.task.owner ~parent_open:(open_ pv) -> up pv
                  | _ -> x.task.id)
              | None -> x.task.id)
        in
        up v
  in
  let roots = Id.Map.mapi (fun id _ -> root_of id) views in
  let unreadable =
    Id.Map.fold
      (fun id (v : Task_view.t) acc -> match pin_text v with Some s when mine v && pin v = None -> (id, s) :: acc | _ -> acc)
      views []
  in
  { me; views; roots; unreadable = List.rev unreadable }

let views t = t.views
let root_of t id = match Id.Map.find_opt id t.roots with Some r -> r | None -> id
let own t (v : Task_view.t) = Handle.equal v.task.owner t.me

let list t =
  (* Grouped by root, in id order (a map's fold is ascending, each group
     built in reverse). *)
  let groups =
    Id.Map.fold
      (fun id (v : Task_view.t) acc ->
        if own t v && open_ v then Id.Map.update (root_of t id) (fun l -> Some (v :: Option.value l ~default:[])) acc else acc)
      t.views Id.Map.empty
  in
  List.map
    (fun (r, rev_members) ->
      let root, rest = List.partition (fun (v : Task_view.t) -> Id.equal v.task.id r) (List.rev rev_members) in
      (r, root @ rest))
    (Id.Map.bindings groups)

let members t r =
  let l = Id.Map.fold (fun id (v : Task_view.t) acc -> if own t v && open_ v && Id.equal (root_of t id) r then v :: acc else acc) t.views [] in
  let root, rest = List.partition (fun (v : Task_view.t) -> Id.equal v.task.id r) (List.rev l) in
  root @ rest

(* A push to start over from the sandbox (host.export_pending at stage
   sandbox), not given up (host.export failed or none): beside no
   host.export, or beside a head (a previous push: the branch moved past
   it, g37xypk7). *)
let export_from_sandbox (v : Task_view.t) =
  (match Task.Host.Export_pending.get v.task.fields with Some { stage = Sandbox; _ } -> true | _ -> false)
  && not (List.mem (Task.String_map.find_opt Task.Host.export v.task.fields) [ Some "failed"; Some "none" ])

let holds t r =
  Id.Map.exists
    (fun id (v : Task_view.t) ->
      own t v
      && v.effective_status = Eff.Done
      && ((not (Task.String_map.mem Task.Host.export v.task.fields)) || export_from_sandbox v)
      (* Its push waits on the forge, from the host's mirror (t56b6ag3):
         the sandbox is not needed for it (its volume is kept: made again
         if the push must start over from it). *)
      && (match Task.Host.Export_pending.get v.task.fields with Some { stage = Mirror _; _ } -> false | _ -> true)
      && Id.equal (root_of t id) r)
    t.views

let unreadable_pins t = t.unreadable
