(* Routes of the single-page UI, in the URL fragment (SPEC §10.2):

     #/                      home: the caller's projects
     #/p/P                   the task tree of project P
     #/p/P/tasks/ID          the page of task ID
     #/p/P/new               a form creating a task at the root of P
     #/p/P/tasks/ID/new      a form creating a subtask of ID
     #/p/P/ready             the caller's ready tasks in P
     #/p/P/settings          P's settings (its repository)
     #/inbox                 the caller's notifications, every project
     #/waiting               the questions waiting on the caller, every project
     #/agents                the Agents area: what the agents are doing (presence, workstreams)
     #/agents/profiles       its Profiles tab: how agents run
     #/agents/principals     its Principals tab: humans and agents, adding them, their tokens (also #/principals)
     #/me                    the caller: how they are signed in, their password

   Project-scoped routes name the project, so a URL means the same thing to
   everyone. The server needs no route for them (SPEC §9.2, Web UI). *)

open Coalesce_core

type t =
  | Home
  | Inbox
  | Waiting
  | Agents
  | Principals
  | Profiles
  | Me
  | Tree of string
  | Task of string * Id.t
  | New_task of string * Id.t option  (** project, parent *)
  | Ready of string
  | Settings of string
  | Project_log of string
  | Unknown of string  (** the fragment, verbatim *)

let of_hash h =
  let path = if String.starts_with ~prefix:"#" h then String.sub h 1 (String.length h - 1) else h in
  let segs = List.filter (( <> ) "") (String.split_on_char '/' path) in
  match segs with
  | [] -> Home
  | [ "inbox" ] -> Inbox
  | [ "waiting" ] -> Waiting
  | [ "agents" ] -> Agents
  | [ "principals" ] | [ "agents"; "principals" ] -> Principals
  | [ "agents"; "profiles" ] -> Profiles
  | [ "me" ] -> Me
  | [ "p"; p ] -> Tree p
  | [ "p"; p; "ready" ] -> Ready p
  | [ "p"; p; "settings" ] -> Settings p
  | [ "p"; p; "log" ] -> Project_log p
  | [ "p"; p; "new" ] -> New_task (p, None)
  | [ "p"; p; "tasks"; id; "new" ] -> (
      match Id.of_string id with Ok id -> New_task (p, Some id) | Error _ -> Unknown h)
  | [ "p"; p; "tasks"; id ] -> ( match Id.of_string id with Ok id -> Task (p, id) | Error _ -> Unknown h)
  | _ -> Unknown h

let to_hash = function
  | Home -> "#/"
  | Inbox -> "#/inbox"
  | Waiting -> "#/waiting"
  | Agents -> "#/agents"
  | Principals -> "#/agents/principals"
  | Profiles -> "#/agents/profiles"
  | Me -> "#/me"
  | Tree p -> "#/p/" ^ p
  | Task (p, id) -> "#/p/" ^ p ^ "/tasks/" ^ Id.to_string id
  | Ready p -> "#/p/" ^ p ^ "/ready"
  | Settings p -> "#/p/" ^ p ^ "/settings"
  | Project_log p -> "#/p/" ^ p ^ "/log"
  | New_task (p, None) -> "#/p/" ^ p ^ "/new"
  | New_task (p, Some id) -> "#/p/" ^ p ^ "/tasks/" ^ Id.to_string id ^ "/new"
  | Unknown h -> h

(** The project a route is about, if any. *)
let project = function Tree p | Task (p, _) | Ready p | Settings p | Project_log p | New_task (p, _) -> Some p | Home | Inbox | Waiting | Agents | Principals | Profiles | Me | Unknown _ -> None

let equal a b =
  match (a, b) with
  | Task (p, i), Task (q, j) -> p = q && Id.equal i j
  | Task _, _ | _, Task _ -> false
  | New_task (p, i), New_task (q, j) -> p = q && Option.equal Id.equal i j
  | New_task _, _ | _, New_task _ -> false
  | a, b -> a = b
