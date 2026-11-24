(** What every part of the agent host knows and never changes: its client,
    project, principal and log. Built once by [Host.run], nested in each
    module's own context. *)

open Coalesce_core
module C = Coalesce_client.Client

type t = { client : C.t; project : string; me : Handle.t; log : string -> unit }

(** A client call's result; its error logged as [what], then [None]. *)
val errors : t -> string -> ('a, C.error) result -> 'a option
