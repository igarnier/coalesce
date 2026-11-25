(** What a local agent host runs (csdm1w1t): the operator's command, given
    with [--exec], or the principal's profile's, only when the host was
    started with [--trust-profile-command]. A profile is written by the
    server's admins; without that option, its command is a suggestion to
    show the operator, never run. *)

type choice =
  | Run of { command : string; from_profile : bool }
  | Refused of { suggestion : string option }
      (** no [--exec]: the operator is to give one (the profile's command,
          if any, shown as a suggestion) *)
  | Both  (** [--exec] with [--trust-profile-command] *)
  | No_command  (** [--trust-profile-command], and the profile names none *)

val choose : exec:string option -> trust_profile:bool -> profile_command:string option -> choice
