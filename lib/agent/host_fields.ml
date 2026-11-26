(* The agent host's own fields on a task (rgt4g15b). See host_fields.mli. *)

open Coalesce_core
open Coalesce_api
open V1

let raw key (v : Task_view.t) = Task.String_map.find_opt key v.task.fields
let set_patch key value = { Op.empty_patch with set_fields = [ (key, value) ] }
let unset_patch key = { Op.empty_patch with unset_fields = [ key ] }

module Sandbox_state = struct
  type t = Running | Suspended | Refused | Conflict | Failed | Unreadable

  let key = Task.Host.sandbox

  let to_string = function
    | Running -> "running"
    | Suspended -> "suspended"
    | Refused -> "refused"
    | Conflict -> "conflict"
    | Failed -> "failed"
    | Unreadable -> "unreadable"

  let of_string = function
    | "running" -> Some Running
    | "suspended" -> Some Suspended
    | "refused" -> Some Refused
    | "conflict" -> Some Conflict
    | "failed" -> Some Failed
    | "unreadable" -> Some Unreadable
    | _ -> None

  let get v = Option.bind (raw key v) of_string
  let is v s = raw key v = Option.map to_string s
  let patch = function Some s -> set_patch key (to_string s) | None -> unset_patch key
end

let is_hex s = String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

module Export = struct
  type t = Head of string | Nothing | Failed

  let key = Task.Host.export
  let to_string = function Head h -> h | Nothing -> "none" | Failed -> "failed"

  let of_string = function
    | "none" -> Some Nothing
    | "failed" -> Some Failed
    | h when String.length h >= 12 && is_hex h -> Some (Head h)
    | _ -> None

  let get v = Option.bind (raw key v) of_string
  let head v = match get v with Some (Head h) -> Some h | Some (Nothing | Failed) | None -> None

  (* A recorded head (12 hex at least, or it reads as absent) against a
     tip: a full id (40 or 64) by equality, an older 12-character prefix
     (or any shorter than a full one) as a prefix. *)
  let is_tip h ~tip =
    let n = String.length h in
    if n = 40 || n = 64 then String.equal h tip else n >= 12 && String.starts_with ~prefix:h tip

  let set e = (key, to_string e)
  let patch e = set_patch key (to_string e)
end

module Export_round = struct
  let key = Task.Host.export_round

  let get v =
    Option.bind (raw key v) (fun s ->
        match int_of_string_opt s with Some n when n >= 0 && string_of_int n = s -> Some n | _ -> None)

  let current (v : Task_view.t) = get v = Some v.task.round
  let set n = (key, string_of_int n)
  let patch n = set_patch key (string_of_int n)
end

module Pr_outcome = struct
  type t = Merged | Closed | Wrong_branch | Moved of int | Conflict of int

  let key = Task.Host.pr_outcome

  let to_string = function
    | Merged -> "merged"
    | Closed -> "closed"
    | Wrong_branch -> "wrong-branch"
    | Moved n -> "moved-" ^ string_of_int n
    | Conflict n -> "conflict-" ^ string_of_int n

  let round prefix s =
    if String.starts_with ~prefix s then
      let r = String.sub s (String.length prefix) (String.length s - String.length prefix) in
      match int_of_string_opt r with Some n when n >= 0 && string_of_int n = r -> Some n | _ -> None
    else None

  let of_string = function
    | "merged" -> Some Merged
    | "closed" -> Some Closed
    | "wrong-branch" -> Some Wrong_branch
    | s -> (
        match (round "moved-" s, round "conflict-" s) with
        | Some n, _ -> Some (Moved n)
        | None, Some n -> Some (Conflict n)
        | None, None -> None)

  let get v = Option.bind (raw key v) of_string
  let patch o = set_patch key (to_string o)
end

module Pr = struct
  let key = Task.Host.pr
  let get = raw key
  let patch url = set_patch key url
end

module Workspace = struct
  let key = Task.Host.workspace
  let get v = Option.bind (raw key v) (fun s -> Result.to_option (Id.of_string s))
  let patch root = set_patch key (Id.to_string root)
end

module Earlier_work = struct
  let key = Task.Host.earlier_work
  let get = raw key
  let patch head = set_patch key head
end

module Acp_session = struct
  let key = Task.Host.acp_session
  let get = raw key
  let patch sid = set_patch key sid
  let unset = unset_patch key
end

module Sandbox_problems = struct
  let key = Task.Host.sandbox_problems
  let get v = match raw key v with Some s -> List.filter (( <> ) "") (String.split_on_char ' ' s) | None -> []
  let patch = function [] -> unset_patch key | l -> set_patch key (String.concat " " l)
end
