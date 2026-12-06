(** [coalesce.toml] at the store root (SPEC §7): the project's settings. *)

open Coalesce_core

(** The project's code repository (SPEC §7): git only, for now; [kind]
    leaves room for others. [branch] is the base branch agents start from
    and their work is proposed to. *)
type repository = { kind : [ `Git ]; url : string; branch : string }

type t = {
  id : string;
  name : string;
  repository : repository option;
  reviewers : Handle.t list;  (** asked to review every pull request (SPEC §10.4) *)
  max_artifacts : int option;
      (** artifacts a task (or the project) may have at most (ydc9why4);
          absent: {!default_max_artifacts}. Changed through the API by
          project admins only: a push may not change it. *)
}

val default_max_artifacts : int

(** The limit in force. *)
val max_artifacts : t -> int

(** Between 1 and 100000. *)
val check_max_artifacts : int -> (int, string) result

(** Project ids follow the same rule as handles: [[a-z][a-z0-9-]{1,31}]. *)
val valid_id : string -> bool

(** The repository's URL and branch checked (git's rules for a branch). *)
val check_repository : repository -> (repository, string) result

val print : t -> string
val parse : string -> (t, string) result
