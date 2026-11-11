(** The constraint graph of SPEC §3.5.

    Each task X yields [Gate X] ("all prerequisites of X and of its
    ancestors are satisfied") and [End X] ("X is complete"). An edge
    [u -> v] reads "u cannot happen before v":
    - [End L -> Gate L] for every leaf L;
    - [End X -> End c] and [Gate c -> Gate X] for every child c of X;
    - [Gate X -> End Y] for every [Y] in [depends_on X].

    The state is satisfiable iff this graph is acyclic (invariant I4). *)

type node = Gate of Id.t | End of Id.t

let node_task = function Gate id | End id -> id

let pp_node ppf = function
  | Gate id -> Format.fprintf ppf "gate(%a)" Id.pp id
  | End id -> Format.fprintf ppf "end(%a)" Id.pp id

let pp_cycle ppf nodes =
  Format.pp_print_list
    ~pp_sep:(fun ppf () -> Format.pp_print_string ppf " -> ")
    pp_node ppf nodes

(** Returns one cycle, as nodes [n1; ...; nk] with edges [n1 -> n2 -> ... ->
    nk -> n1], if the graph has any. Runs in time linear in the number of
    tasks plus edges. *)
let find_cycle st =
  let ids = Array.of_list (List.map fst (Id.Map.bindings (State.tasks st))) in
  let n = Array.length ids in
  let index = Hashtbl.create (max 16 n) in
  Array.iteri (fun i id -> Hashtbl.replace index id i) ids;
  let gate i = 2 * i and end_ i = (2 * i) + 1 in
  let succ = Array.make (2 * n) [] and pred = Array.make (2 * n) [] in
  let edge u v =
    succ.(u) <- v :: succ.(u);
    pred.(v) <- u :: pred.(v)
  in
  Array.iteri
    (fun i id ->
      let kids = State.children st id in
      if Id.Set.is_empty kids then edge (end_ i) (gate i);
      Id.Set.iter
        (fun c ->
          match Hashtbl.find_opt index c with
          | Some j ->
              edge (end_ i) (end_ j);
              edge (gate j) (gate i)
          | None -> ())
        kids;
      Id.Set.iter
        (fun y ->
          match Hashtbl.find_opt index y with
          | Some j -> edge (gate i) (end_ j)
          | None -> ())
        (State.get st id).depends_on)
    ids;
  (* Kahn's algorithm. *)
  let indeg = Array.map List.length pred in
  let queue = Queue.create () in
  Array.iteri (fun v d -> if d = 0 then Queue.add v queue) indeg;
  let removed = Array.make (2 * n) false in
  while not (Queue.is_empty queue) do
    let u = Queue.pop queue in
    removed.(u) <- true;
    List.iter
      (fun v ->
        indeg.(v) <- indeg.(v) - 1;
        if indeg.(v) = 0 then Queue.add v queue)
      succ.(u)
  done;
  let to_node v = if v mod 2 = 0 then Gate ids.(v / 2) else End ids.(v / 2) in
  let rec first v = if v >= 2 * n then None else if removed.(v) then first (v + 1) else Some v in
  match first 0 with
  | None -> None
  | Some start ->
      (* Every remaining node has a remaining predecessor: walk predecessors
         until a node repeats. *)
      let pos = Hashtbl.create 64 in
      let rec walk v k path =
        match Hashtbl.find_opt pos v with
        | Some k0 ->
            (* [path] is reversed: path = [v_{k-1}; ...; v_0]; the cycle is
               v_{k0} <- ... <- v_{k-1} <- v_{k0}. *)
            let cyc = List.filteri (fun i _ -> i < k - k0) path in
            (* cyc = [v_{k-1}; ...; v_{k0}], each followed (as successor) by
               the previous one in the walk, so cyc is in forward order. *)
            cyc
        | None ->
            Hashtbl.replace pos v k;
            let p = List.find (fun u -> not removed.(u)) pred.(v) in
            walk p (k + 1) (v :: path)
      in
      Some (List.map to_node (walk start 0 []))
