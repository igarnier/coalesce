(** A review waiting for its round's push (e576j2md, SPEC §10.4,
    Reviews): when an agent's round is expected to be pushed
    ({!Push_expected}) and is not, the reviewer's host says so once a
    round, after [delay] seconds counted from when this host first saw
    the verdict owed (a host started long after the submission still
    waits its delay), and the review starts when the push arrives. Pure:
    times are given. *)

open Coalesce_core

type t

val create : delay:float -> t

(** Whether it is time to say it for this round of [task]: the first
    call starts the count; [true] once [delay] has passed and until
    {!told}. *)
val due : t -> now:float -> Id.t -> round:int -> bool

(** It was said (or found said): not due again for that round. *)
val told : t -> Id.t -> round:int -> unit
