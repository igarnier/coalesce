(** The one place the agent library builds a child process's environment
    (xmtg3j0s): the host's local agent, the mirror's git. [Process_group]
    takes it as given (its [env] is required), so there is no second way. *)

(** The host's environment without its coalesce credentials (every
    [COALESCE_*] variable: a token, a configuration file holding one), with
    [overrides] replacing any variable of their names. *)
val make : (string * string) list -> string array
