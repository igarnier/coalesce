(* What every part of the agent host knows and never changes: its client,
   project, principal and log. Built once by Host.run, nested in each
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

let errors t what = function Ok x -> Some x | Error e -> t.log (Format.asprintf "%s: %a" what C.pp_error e); None

let task t id : Task_view.t option = errors t "task" (C.task t.client t.project id)
