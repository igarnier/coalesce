(** A git object id as git writes one: 40 or 64 lowercase hex digits (a
    SHA-1 or a SHA-256 name). The one rule, for the store's git
    ([Git.oid]) and the agent host's mirror ([Code]): a string that is not
    one never reaches a command line as an id (an option, a range, a
    rev-list argument). *)
val is_valid : string -> bool
