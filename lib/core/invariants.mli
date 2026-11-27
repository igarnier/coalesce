(** Store invariants I1–I11 and warnings W1–W5 (SPEC §3.6): private to
    the library; the rest of the code sees them through {!Validate}, whose
    [violations] is always complete (only {!Op} skips the constraint
    graph's check, with [~cycles:false], when an operation cannot have
    changed it). *)

type violation =
  | Malformed of { task : Id.t; field : string; reason : string }  (** I1 *)
  | Dangling_parent of { task : Id.t; parent : Id.t }  (** I2 *)
  | Dangling_dep of { task : Id.t; prereq : Id.t }  (** I2 *)
  | Self_dep of Id.t  (** I2 *)
  | Parent_cycle of Id.t list  (** I3 *)
  | Dep_ancestry of { dependent : Id.t; prereq : Id.t }  (** I4 *)
  | Dep_cycle of Constraint.node list  (** I4 *)
  | Status_kind of { task : Id.t; status : Task.status; leaf : bool }  (** I5 *)
  | Live_under_cancelled of { task : Id.t; cancelled : Id.t }  (** I6 *)
  | Closure_mismatch of Id.t  (** I7 *)
  | Missing_close_reason of Id.t  (** I8 *)
  | Review_state of { task : Id.t; reason : string }  (** I9 *)
  | Bad_cancelled_via of { task : Id.t; via : Id.t }  (** I10 *)
  | Hosted_state of { task : Id.t; reason : string }  (** I11 *)

type warning =
  | Unknown_principal of { task : Id.t; field : string; handle : Handle.t }  (** W1 *)
  | Done_with_unsatisfied of { task : Id.t; prereqs : Id.t list }  (** W2 *)
  | Not_member of { task : Id.t; field : string; handle : Handle.t }  (** W3 *)
  | Reviewer_missing of { task : Id.t; ancestor : Id.t; reviewers : Handle.t list }  (** W4 *)
  | Stale_export of Id.t  (** W5 *)

(** ["I1"] … ["I11"]. *)
val invariant : violation -> string

(** Its code in the API (["malformed"], …). *)
val code : violation -> string

val pp_violation : Format.formatter -> violation -> unit

(** A record read whose flat fields make no state (Task.state_of_flat):
    the violation Validate gave it before the type (fn442ta6). *)
val of_flat_error : Id.t -> Task.flat_error -> violation
val pp_warning : Format.formatter -> warning -> unit

(** Invariant violations; [cycles] (default true): with the constraint
    graph's cycle check (I4), the costly one. *)
val violations : ?cycles:bool -> State.t -> violation list

(** Warnings W1–W5. [known_principal] (W1): the server's principals;
    [is_member] (W3): the project's members. Absent, those are not
    checked. *)
val warnings : ?known_principal:(Handle.t -> bool) -> ?is_member:(Handle.t -> bool) -> State.t -> warning list
