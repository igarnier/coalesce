(** Humans' passwords (SPEC §1.2): argon2id, hashed off the main domain
    (a few at a time), never stored in clear. *)

val min_length : int
val max_length : int

(** Within the lengths, valid UTF-8. *)
val check : string -> (unit, string) result

(** Its PHC string (argon2id, a random salt). *)
val hash : string -> string

(** As [hash], in the calling domain (admin commands, before the server). *)
val hash_blocking : string -> string

val verify : encoded:string -> string -> bool

(** A hash of nothing, verified against when the handle is unknown, so
    that an unknown handle takes as long as a wrong password. *)
val dummy : unit -> string
