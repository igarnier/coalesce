(* What a local agent host runs (csdm1w1t). See local_command.mli. *)

type choice =
  | Run of { command : string; from_profile : bool }
  | Refused of { suggestion : string option }
  | Both
  | No_command

let choose ~exec ~trust_profile ~profile_command =
  match (exec, trust_profile, profile_command) with
  | Some _, true, _ -> Both
  | Some command, false, _ -> Run { command; from_profile = false }
  | None, true, Some command -> Run { command; from_profile = true }
  | None, true, None -> No_command
  | None, false, suggestion -> Refused { suggestion }
