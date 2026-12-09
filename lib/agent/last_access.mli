(** Who a host was at its last good start (pe3bcmze), for one started when its
    access is already gone: the board doesn't say any more which sandboxes are
    its own, so it couldn't stop them.

    One file per server, principal and project, beside the host's state file. A
    good start with a new token replaces it, so that a host started again with
    the old one finds nothing, and stops no sandbox of the new one's. *)

open Coalesce_core

type t = {
  me : Handle.t;
  server : string;  (** the server's identity, which its sandboxes are labelled with *)
  project : string;
}

(** Written at a good start, with the token's SHA-256, never the token. A failure
    is logged, and the host goes on. *)
val write : log:(string -> unit) -> state_file:string -> token:string -> t -> unit

(** Its sandboxes all stopped: removed, so that the next start with this token
    does nothing to those that another host runs by then. Left if it isn't
    [token]'s any more: stopping them takes minutes, and a host with a new token
    may have written its own meanwhile. *)
val remove : log:(string -> unit) -> state_file:string -> token:string -> unit

(** Of the state files in [dir], the one whose last good start was with [token], in
    [project]; with what {!remove} takes. One that can't be read is logged. *)
val find : log:(string -> unit) -> dir:string -> token:string -> project:string -> (string * t) option
