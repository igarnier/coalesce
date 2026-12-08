(** The end of a person's reset (SPEC §10.4), its volumes known to be gone: one, for
    `coalesce agent reset` and for a host that finds an unfinished one so
    (n2epk78x), whichever comes first. *)

open Coalesce_core
open Coalesce_api

(** The sessions of [me]'s tasks among [members] forgotten (they were in the volumes),
    the mark's [Collected] written by [collected], the note posted on [root], ended
    with [lost]. In this order: a stop in between, or a session that can't be
    cleared, leaves the mark, and the next run or pass does the rest. Gives what
    could not be recorded. [collected] is [None] for a root without a mark. *)
val record :
  client:Coalesce_client.Client.t ->
  project:string ->
  me:Handle.t ->
  root:Id.t ->
  members:V1.Task_view.t list ->
  collected:(unit -> (unit, string) result) option ->
  lost:string ->
  string list

(** [lost], for a reset that an earlier run began. *)
val begun_earlier : string
