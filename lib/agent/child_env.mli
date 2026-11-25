(** The one place the agent library builds a child process's environment
    (xmtg3j0s): the dispatcher's commands, the host's local agent, the
    mirror's git. [Process_group] takes it as given (its [env] is
    required), so there is no second way. *)

(** The host's environment without its coalesce credentials (every
    [COALESCE_*] variable: a token, a configuration file holding one), with
    [overrides] replacing any variable of their names. [keep_credentials]
    keeps them: only for a process that acts as the host's principal, the
    dispatcher's command (SPEC §10.3). *)
val make : ?keep_credentials:bool -> (string * string) list -> string array
