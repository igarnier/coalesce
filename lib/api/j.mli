(** JSON helpers for the API (SPEC §9.2): building objects with optional
    fields, and decoding with precise error messages. Unknown fields are
    ignored when decoding (clients must ignore unknown fields). The
    decoders of ids, handles, timestamps and dates go through their
    checked constructors: a value that breaks their rule is an {!Error}. *)

open Coalesce_core

type t = Yojson.Safe.t

(** A decoding failure: what is wrong (and where, through {!in_field}). *)
exception Error of string

val fail : ('a, unit, string, 'b) format4 -> 'a

(** {1 Encoding} *)

(** An object of the fields present: [J.obj J.[ "k" @: v; opt "o" f x ]]. *)
val obj : (string * t) option list -> t

val ( @: ) : string -> t -> (string * t) option

(** A field when present. *)
val opt : string -> ('a -> t) -> 'a option -> (string * t) option

(** A field when its list is not empty. *)
val nonempty : string -> ('a -> t) -> 'a list -> (string * t) option

val string : string -> t
val bool : bool -> t
val int : int -> t
val list : ('a -> t) -> 'a list -> t
val id : Id.t -> t
val handle : Handle.t -> t
val timestamp : Timestamp.t -> t
val date : Date.t -> t
val ids : Id.Set.t -> t
val to_string : t -> string
val to_pretty_string : t -> string

(** {1 Decoding} *)

(** An object's fields, or an {!Error} naming [what]. *)
val assoc : string -> t -> (string * t) list

(** Field presence, distinguishing absent from null (for patches). *)
val presence : string -> t -> [ `Absent | `Null | `Value of t ]

(** A field's value, absent or null: [None]. *)
val member : string -> t -> t option

(** A field as it is: a [null] is [Some `Null] (JSON-RPC: an id of null is a
    request, an absent one a notification); [None] when absent, or when
    the value is not an object. The one definition of what the agent's
    protocols read (xmtg3j0s). *)
val field : string -> t -> t option

(** Run a decoder on a field's value, its errors prefixed with the field. *)
val in_field : string -> (t -> 'a) -> t -> 'a

(** A required field ({!Error} when missing), an optional one, one with a
    default. *)
val req : string -> (t -> 'a) -> t -> 'a

val opt_field : string -> (t -> 'a) -> t -> 'a option
val default : string -> (t -> 'a) -> 'a -> t -> 'a
val get_string : t -> string
val get_bool : t -> bool
val get_int : t -> int

(** An array, each element decoded (its errors prefixed with its index). *)
val get_list : (t -> 'a) -> t -> 'a list

(** A result's value, or an {!Error}: for a checked constructor. *)
val of_result : ('a, string) result -> 'a

val get_id : t -> Id.t
val get_handle : t -> Handle.t
val get_timestamp : t -> Timestamp.t
val get_date : t -> Date.t

(** An optional array: absent, empty. *)
val list_field : string -> (t -> 'a) -> t -> 'a list

(** Run a decoder on a JSON text; [Error] for invalid JSON too. *)
val decode : (t -> 'a) -> string -> ('a, string) result

val decode_json : (t -> 'a) -> t -> ('a, string) result
