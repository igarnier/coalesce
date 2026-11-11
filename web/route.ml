(* Routes of the single-page UI, in the URL fragment (SPEC §10.2):

     #/                      home: the tree of the last project (or the first one)
     #/p/P                   the task tree of project P
     #/p/P/tasks/ID          the page of task ID
     #/p/P/ready             the caller's ready tasks in P
     #/inbox                 the caller's notifications, every project

   Project-scoped routes name the project, so a URL means the same thing to
   everyone. The server needs no route for them (SPEC §9.2, Web UI). *)

open Coalesce_core

type t =
  | Home
  | Inbox
  | Tree of string
  | Task of string * Id.t
  | Ready of string
  | Unknown of string  (** the fragment, verbatim *)

let of_hash h =
  let path = if String.starts_with ~prefix:"#" h then String.sub h 1 (String.length h - 1) else h in
  let segs = List.filter (( <> ) "") (String.split_on_char '/' path) in
  match segs with
  | [] -> Home
  | [ "inbox" ] -> Inbox
  | [ "p"; p ] -> Tree p
  | [ "p"; p; "ready" ] -> Ready p
  | [ "p"; p; "tasks"; id ] -> ( match Id.of_string id with Ok id -> Task (p, id) | Error _ -> Unknown h)
  | _ -> Unknown h

let to_hash = function
  | Home -> "#/"
  | Inbox -> "#/inbox"
  | Tree p -> "#/p/" ^ p
  | Task (p, id) -> "#/p/" ^ p ^ "/tasks/" ^ Id.to_string id
  | Ready p -> "#/p/" ^ p ^ "/ready"
  | Unknown h -> h

(** The project a route is about, if any. *)
let project = function Tree p | Task (p, _) | Ready p -> Some p | Home | Inbox | Unknown _ -> None

let equal a b =
  match (a, b) with
  | Task (p, i), Task (q, j) -> p = q && Id.equal i j
  | Task _, _ | _, Task _ -> false
  | a, b -> a = b
