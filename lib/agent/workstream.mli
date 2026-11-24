(** What the code of a principal's workstreams needs to know, shared by
    its exports ({!Exporter}) and its pull requests' following
    ({!Forge_follow}): the project and the principal, the mirror and the
    forge, the task views, and the way to reach a task's agent. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type t = {
  client : C.t;
  poster : C.As_host.t;  (** the host's own entry writes, marked as its (SPEC §5.1) *)
  project : string;
  me : Handle.t;
  forge : (url:string -> (Coalesce_forge.Forge.t, string) result) option;
  code : unit -> Code.t option;  (** the project's mirror, if it has code *)
  views : unit -> Task_view.t Id.Map.t;
  feedback : Task_view.t -> Coalesce_core.Shown.t -> unit;  (** for the task's agent, which is resumed with it *)
  log : string -> unit;
}

(** A client call's result, its error logged as [what]. *)
val errors : t -> string -> ('a, C.error) result -> 'a option
