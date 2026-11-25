(** The one place the agent library builds a child process's environment
    (xmtg3j0s): the dispatcher's commands, the host's local agent, the
    mirror's isolated git. *)

(** The host's environment, without the variables [drop] names (by name;
    none by default), with [overrides] replacing any variable of their
    names. *)
val make : ?drop:(string -> bool) -> (string * string) list -> string array

(** Every [COALESCE_*] variable: what keeps a coalesce credential (a
    token, a configuration file holding one) out of a process that must not
    act as the host's principal, its local agent. *)
val coalesce_credentials : string -> bool
