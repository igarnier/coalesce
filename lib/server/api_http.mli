(** The HTTP side of API v1 (SPEC §9.2), below the handlers: requests and
    responses as values, errors as {!Coalesce_api.V1.Api_error.t} raised by {!fail}, JSON
    bodies and queries decoded, store errors mapped to answers. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1

type response = { status : int; headers : (string * string) list; body : string }

type request = {
  meth : Http.Method.t;
  path : string list;  (** as received, still percent-encoded (review.md 1.9) *)
  query : (string * string) list;
  header : string -> string option;
  body : string;
}

(** Raised by handlers; {!App.handle} answers it with {!error_response}. *)
exception Fail of Api_error.t

val fail : Api_error.t -> 'a

val json : ?status:int -> ?headers:(string * string) list -> J.t -> response
(** [{}], status 200. *)
val ok_empty : unit -> response

val error_response : Api_error.t -> response

(** A 409: its [reason] (a word for clients to branch on), more [details],
    the message. *)
val conflict : ?reason:string -> ?details:(string * J.t) list -> string -> Api_error.t

val store_error : Store.error -> Api_error.t

(** The registry's refusals (its integrity rules) as answers. *)
val registry_error : Registry.error -> Api_error.t

(** The result's value, or the refusal raised as its answer. *)
val or_fail : ('a, Registry.error) result -> 'a

(** The request's body as JSON (empty: [{}]); a 400 if it is not JSON. *)
val body_json : request -> J.t

(** The body decoded by [f]; a 400 with the decoder's message if it fails. *)
val decode_body : request -> (J.t -> 'a) -> 'a

val query : request -> string -> string option
val parse_id : string -> Id.t
val parse_handle : string -> Handle.t
