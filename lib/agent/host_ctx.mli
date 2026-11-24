(** What every part of the agent host knows and never changes: its client,
    project, principal and log. Built once by [Host.run], nested in each
    module's own context. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type t = {
  client : C.t;
  poster : C.As_host.t;  (** the host's own entry writes, marked as its (SPEC §5.1) *)
  project : string;
  me : Handle.t;
  log : string -> unit;
}

(** A client call's result; its error logged as [what], then [None]. *)
val errors : t -> string -> ('a, C.error) result -> 'a option

(** A task's view through the client (an error logged): the lookup the
    pure rules take ({!Owed.lookup}). *)
val task : t -> Id.t -> Task_view.t option
