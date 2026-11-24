(** Files made of TOML front matter between [+++] lines, then a markdown
    body (SPEC §7). *)

(** The front matter's TOML and the body ([\r] dropped); [Error] when the
    delimiters are missing. *)
val split : string -> (string * string, string) result

(** A file from its front matter and body. *)
val join : toml:string -> body:string -> string
