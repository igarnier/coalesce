(** What a run knows of the code in each sandbox (53fz0s4n), from the last
    attach that came to its seed: the code is in, and the link was handed out;
    or it could not be given, and the link is held. And when a held one may be
    tried again: each attach costs a channel and commands in the sandbox.

    In memory: after a restart nothing is known until an attach comes to its
    seed. An attach that fails before says nothing of the code, and changes
    nothing here.

    A sandbox is told from one made again in its place by [made], its record's
    creation time ({!Control_plane.record}): its id is the same. *)

type 'slot t

(** [first]: the wait after a first attach held, doubled at each one after it,
    [longest] at most, in seconds. *)
val create : now:(unit -> float) -> first:float -> longest:float -> 'slot t

(** An attach held by its seed. [due]: in how many seconds it is worth trying
    again, when that is known (the mirror's own wait), in place of the doubled
    wait, which does not grow then. *)
val held : 'slot t -> 'slot -> made:string option -> ?due:float -> string -> unit

(** The code is in. *)
val handed_out : 'slot t -> 'slot -> made:string option -> unit

(** It is too early to attach again. *)
val waits : 'slot t -> 'slot -> made:string option -> bool

type known =
  | Held of { since : float; why : string }  (** since the first of the attaches held in a row *)
  | Handed_out
  | Not_known

val known : 'slot t -> 'slot -> made:string option -> known

(** Its sandbox does not run: nobody is trying to use it. A hold is forgotten,
    its wait with it; a code that is in stays in. *)
val set_aside : 'slot t -> 'slot -> unit
