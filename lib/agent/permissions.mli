(** The agent's permission requests (SPEC §10.4, Permissions): the host's
    own tools allowed, then the policy; asked as a question on the task,
    once (a request the relay resends finds its question open, or already
    answered), the answer matched back to an option. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type policy = [ `Auto | `Ask | `Allow | `Deny ]

(** "ask", "allow", "deny"; anything else is [`Auto]. *)
val policy_of_string : string -> policy

type t = {
  client : C.t;
  project : string;
  me : Principal.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  sessions : Sessions.t;
  state : Host_state.t;
  policy : unit -> policy;  (** the policy now (the profile can change it) *)
  log : string -> unit;
}

(** The option chosen for the request from session [sid] on connection
    [conn] ([None]: no answer, the request is abandoned). [task] is the
    workstream's root when the request comes through a sandbox's link: a
    request replayed before its session is registered again waits a while
    for it. With [`Ask], blocks until the question is answered. *)
val ask : ?task:Id.t -> t -> conn:string -> sid:string -> Acp.permission -> string option
