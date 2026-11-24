(* What every part of the agent host knows and never changes: its client,
   project, principal and log. Built once by Host.run, nested in each
   module's own context. *)

open Coalesce_core
module C = Coalesce_client.Client

type t = { client : C.t; project : string; me : Handle.t; log : string -> unit }

let errors t what = function Ok x -> Some x | Error e -> t.log (Format.asprintf "%s: %a" what C.pp_error e); None
