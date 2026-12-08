(** The starts of a sandbox that failed, and when the next may be tried
    (6qbky6sc): a resume or a create whose agent never becomes ready costs a
    container started and stopped, and the reconciler's pass meanwhile. One
    count for both, by slot: each wait longer than the one before, and after
    {!max_resumes} failed resumes in a row the plan recreates the sandbox.

    In memory: a host started again tries at once, and counts from zero. *)

(** What was tried. A resume is of one sandbox, told from one made again in
    its place by [made], its record's creation time
    ({!Control_plane.record}): its id is the same. *)
type start = Create | Resume of { made : string option }

type 'slot t

(** 30 s, a minute, then five minutes each time. *)
val default_waits : float list

(** [waits]: after the first failure, the second, …, in seconds; the last one
    from then on. Not empty. *)
val create : now:(unit -> float) -> waits:float list -> 'slot t

(** The failed resumes in a row after which a sandbox is recreated. *)
val max_resumes : int

(** A start that failed, and the count of those in a row with it. Not
    [counted]: nothing is known of the container (no answer, say), so the first
    wait, and the count as it was. *)
val failed : 'slot t -> 'slot -> start -> counted:bool -> string -> int

(** It is too early to try that start again. A create waits only for a create
    that failed, a resume for one of the same sandbox. *)
val waits : 'slot t -> 'slot -> start -> bool

(** Its failures in a row, and why the last one failed. *)
val failures : 'slot t -> 'slot -> start -> int

val why : 'slot t -> 'slot -> start -> string option

(** The host itself deletes the sandbox whose resumes failed, to make it again:
    its create is tried at once, and if it fails too, the count goes on from
    the resumes'. A sandbox gone in another way (a person's reset) hands
    nothing on: see {!keep}. *)
val recreating : 'slot t -> 'slot -> made:string option -> unit

(** Forget those that [f] is false of. *)
val keep : 'slot t -> ('slot -> start -> bool) -> unit

(** In how many seconds the next wait ends, for a caller that looked at them at
    [since] ({!waits}): 0 for one that ended after it, which was too early then
    and is due now. None for one that had ended before. *)
val next : 'slot t -> since:float -> float option
