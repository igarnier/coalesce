type t = {
  tasks : Task.t Id.Map.t;
  children : Id.Set.t Id.Map.t;  (** parent id -> child ids *)
  dependents : Id.Set.t Id.Map.t;  (** prereq id -> dependent ids *)
  mutable eff_cache : (Id.t, Eff.t) Hashtbl.t option;
  mutable inherited_cache : (Id.t, Id.Set.t) Hashtbl.t option;
      (** memo for [inherited]; filled on demand, never invalidated: states
          are immutable *)
}

let make tasks children dependents =
  { tasks; children; dependents; eff_cache = None; inherited_cache = None }
let empty = make Id.Map.empty Id.Map.empty Id.Map.empty

let index_add key v m =
  Id.Map.update key
    (function None -> Some (Id.Set.singleton v) | Some s -> Some (Id.Set.add v s))
    m

let index_remove key v m =
  Id.Map.update key
    (function
      | None -> None
      | Some s ->
          let s = Id.Set.remove v s in
          if Id.Set.is_empty s then None else Some s)
    m

let unindex st (t : Task.t) =
  let children =
    match t.parent with None -> st.children | Some p -> index_remove p t.id st.children
  in
  let dependents =
    Id.Set.fold (fun p acc -> index_remove p t.id acc) t.depends_on st.dependents
  in
  (children, dependents)

let remove st id =
  match Id.Map.find_opt id st.tasks with
  | None -> st
  | Some t ->
      let children, dependents = unindex st t in
      make (Id.Map.remove id st.tasks) children dependents

let add st (t : Task.t) =
  let st = remove st t.id in
  let children =
    match t.parent with None -> st.children | Some p -> index_add p t.id st.children
  in
  let dependents =
    Id.Set.fold (fun p acc -> index_add p t.id acc) t.depends_on st.dependents
  in
  make (Id.Map.add t.id t st.tasks) children dependents

let of_tasks l = List.fold_left add empty l
let tasks st = st.tasks
let size st = Id.Map.cardinal st.tasks
let find st id = Id.Map.find_opt id st.tasks
let get st id = Id.Map.find id st.tasks
let mem st id = Id.Map.mem id st.tasks

let children st id =
  Option.value ~default:Id.Set.empty (Id.Map.find_opt id st.children)

let dependents st id =
  Option.value ~default:Id.Set.empty (Id.Map.find_opt id st.dependents)

let is_leaf st id = Id.Set.is_empty (children st id)

let parent st id =
  match find st id with
  | Some { parent = Some p; _ } when mem st p -> Some p
  | _ -> None

let ancestors st id =
  let rec go seen acc id =
    match parent st id with
    | Some p when not (Id.Set.mem p seen) -> go (Id.Set.add p seen) (p :: acc) p
    | _ -> List.rev acc
  in
  go (Id.Set.singleton id) [] id

let descendants st id =
  (* Pre-order, explicit stack (no deep recursion); [seen] guards against
     parent cycles in invalid states. *)
  let rec go seen acc = function
    | [] -> List.rev acc
    | x :: stack ->
        if Id.Set.mem x seen then go seen acc stack
        else
          go (Id.Set.add x seen) (x :: acc)
            (Id.Set.elements (children st x) @ stack)
  in
  go (Id.Set.singleton id) [] (Id.Set.elements (children st id))

let roots st =
  Id.Map.fold
    (fun id _ acc -> if Option.is_none (parent st id) then id :: acc else acc)
    st.tasks []
  |> List.rev

(* Effective status, SPEC §3.3. *)
let compute_eff st =
  let memo = Hashtbl.create (max 16 (size st)) in
  let visiting = Hashtbl.create 16 in
  let rec go id =
    match Hashtbl.find_opt memo id with
    | Some e -> e
    | None ->
        let e =
          if Hashtbl.mem visiting id then Eff.Todo (* parent cycle: invalid state *)
          else begin
            Hashtbl.add visiting id ();
            let t = get st id in
            let kids = children st id in
            let e =
              match t.status with
              | Cancelled -> Eff.Cancelled
              | _ when Id.Set.is_empty kids -> (
                  match t.status with
                  | Todo | Open -> Eff.Todo
                  | In_progress -> Eff.In_progress
                  | In_review -> Eff.In_review
                  | Done -> Eff.Done
                  | Cancelled -> Eff.Cancelled)
              | _ ->
                  let all_terminal = ref true
                  and any_done = ref false
                  and any_started = ref false in
                  Id.Set.iter
                    (fun k ->
                      match go k with
                      | Eff.Done ->
                          any_done := true;
                          any_started := true
                      | Eff.Cancelled -> ()
                      | Eff.In_progress | Eff.In_review ->
                          all_terminal := false;
                          any_started := true
                      | Eff.Todo -> all_terminal := false)
                    kids;
                  if !all_terminal then if !any_done then Eff.Done else Eff.Cancelled
                  else if !any_started then Eff.In_progress
                  else Eff.Todo
            in
            Hashtbl.remove visiting id;
            e
          end
        in
        Hashtbl.replace memo id e;
        e
  in
  Id.Map.iter (fun id _ -> ignore (go id)) st.tasks;
  memo

let eff st id =
  let cache =
    match st.eff_cache with
    | Some c -> c
    | None ->
        let c = compute_eff st in
        st.eff_cache <- Some c;
        c
  in
  match Hashtbl.find_opt cache id with Some e -> e | None -> raise Not_found

module Prereq = struct
  type t = Satisfied | Pending | Broken | Missing

  let to_string = function
    | Satisfied -> "satisfied"
    | Pending -> "pending"
    | Broken -> "broken"
    | Missing -> "missing"
end

(* Union of [depends_on] over a task and its ancestors, memoized; parents
   with no dependencies share their set with their children. *)
let inherited st id =
  let cache =
    match st.inherited_cache with
    | Some c -> c
    | None ->
        let c = Hashtbl.create 64 in
        st.inherited_cache <- Some c;
        c
  in
  let rec go seen id =
    match Hashtbl.find_opt cache id with
    | Some s -> s
    | None ->
        let own = match find st id with Some t -> t.depends_on | None -> Id.Set.empty in
        let up =
          match parent st id with
          | Some p when not (Id.Set.mem p seen) -> go (Id.Set.add p seen) p
          | _ -> Id.Set.empty
        in
        let s =
          if Id.Set.is_empty own then up
          else if Id.Set.is_empty up then own
          else Id.Set.union own up
        in
        (* On a parent cycle (invalid state, rejected by validation) the
           result depends on the entry point; that is acceptable. *)
        Hashtbl.replace cache id s;
        s
  in
  go (Id.Set.singleton id) id

let prereqs st id =
  Id.Set.elements (inherited st id)
  |> List.map (fun p ->
         let s : Prereq.t =
           if not (mem st p) then Missing
           else
             match eff st p with
             | Eff.Done -> Satisfied
             | Eff.Cancelled -> Broken
             | Eff.Todo | Eff.In_progress | Eff.In_review -> Pending
         in
         (p, s))

module Readiness = struct
  type t = Ready | Blocked | Broken

  let to_string = function Ready -> "ready" | Blocked -> "blocked" | Broken -> "broken"
  let of_string = function "ready" -> Some Ready | "blocked" -> Some Blocked | "broken" -> Some Broken | _ -> None
end

let readiness st id =
  if (not (mem st id)) || (not (is_leaf st id)) || Eff.is_terminal (eff st id) then None
  else
    let ps = prereqs st id in
    let is s = List.exists (fun (_, s') -> s' = s) ps in
    Some
      (if is Prereq.Broken || is Prereq.Missing then Readiness.Broken
       else if is Prereq.Pending then Readiness.Blocked
       else Readiness.Ready)

let resolve_prefix st prefix =
  match Id.of_string prefix with
  | Ok id when mem st id -> Ok id
  | _ -> (
      if not (Id.is_valid_prefix prefix) then Error `Not_found
      else
        let matches =
          Id.Map.fold
            (fun id _ acc -> if Id.has_prefix ~prefix id then id :: acc else acc)
            st.tasks []
        in
        match matches with
        | [] -> Error `Not_found
        | [ id ] -> Ok id
        | l -> Error (`Ambiguous (List.rev l)))
