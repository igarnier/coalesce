(* A principal's workstreams (SPEC §10.4): the agent host's rule and the
   web UI's Agents page, one definition (xmtg3j0s). See workstreams.mli. *)

open Coalesce_core
open V1

let open_ (v : Task_view.t) = not (Eff.is_terminal v.effective_status)

type t = {
  me : Handle.t;
  views : Task_view.t Id.Map.t;
  roots : Id.t Id.Map.t;  (** of every task in the views *)
  broken : (Id.t * Id.t) list;
}

let pin (v : Task_view.t) = Option.bind (Task.String_map.find_opt Task.Host.workspace v.task.fields) (fun s -> Result.to_option (Id.of_string s))

let index ~me (views : Task_view.t Id.Map.t) =
  let mine (v : Task_view.t) = Handle.equal v.task.owner me in
  let broken = ref [] in
  let root_of id =
    match Id.Map.find_opt id views with
    | None -> id
    | Some v when not (mine v) -> id
    | Some v ->
        (* A closed task climbs through closed ones too (its export, kept
           for it); an open one through open ones only. *)
        let closed = not (open_ v) in
        let rec up (x : Task_view.t) =
          match pin x with
          | Some p ->
              (match Id.Map.find_opt p views with
              | Some pv when mine pv && (match pin pv with Some q -> not (Id.equal q p) | None -> false) ->
                  broken := (p, Option.get (pin pv)) :: !broken
              | _ -> ());
              p
          | None -> (
              match x.task.parent with
              | Some pid -> (
                  match Id.Map.find_opt pid views with
                  | Some pv when mine pv && (open_ pv || closed) -> up pv
                  | _ -> x.task.id)
              | None -> x.task.id)
        in
        up v
  in
  let roots = Id.Map.mapi (fun id _ -> root_of id) views in
  { me; views; roots; broken = List.sort_uniq compare !broken }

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

let members t r = match List.assoc_opt r (list t) with Some l -> l | None -> []

let holds t r =
  Id.Map.exists
    (fun id (v : Task_view.t) ->
      own t v
      && v.effective_status = Eff.Done
      && (not (Task.String_map.mem Task.Host.export v.task.fields))
      && Id.equal (root_of t id) r)
    t.views

let broken_pins t = t.broken
