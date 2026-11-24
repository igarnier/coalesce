(** The projects' open stores, by project id (SPEC §9): one place, so that
    "no such project" is an answer ([find]), not an exception. *)

open Coalesce_store

type t

val create : unit -> t

(** The project's store, if it is open. *)
val find : t -> string -> Store.t option

(** Open a project's store here (its creation, or the server's start). *)
val add : t -> string -> Store.t -> unit
