(** The constraint graph of SPEC §3.5.

    Each task X yields [Gate X] ("all prerequisites of X and of its
    ancestors are satisfied") and [End X] ("X is complete"). An edge
    [u -> v] reads "u cannot happen before v":
    - [End L -> Gate L] for every leaf L;
    - [End X -> End c] and [Gate c -> Gate X] for every child c of X;
    - [Gate X -> End Y] for every [Y] in [depends_on X].

    The state is satisfiable iff this graph is acyclic (invariant I4). *)

type node = Gate of Id.t | End of Id.t

val node_task : node -> Id.t
val pp_node : Format.formatter -> node -> unit
val pp_cycle : Format.formatter -> node list -> unit

(** One cycle, as nodes [n1; ...; nk] with edges [n1 -> n2 -> ... -> nk ->
    n1], if the graph has any. Linear in the number of tasks plus edges. *)
val find_cycle : State.t -> node list option
