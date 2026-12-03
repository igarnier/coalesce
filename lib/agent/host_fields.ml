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

module Sandbox_problems = struct
  let key = Task.Host.sandbox_problems
  let get v = match raw key v with Some s -> List.filter (( <> ) "") (String.split_on_char ' ' s) | None -> []
  let patch = function [] -> unset_patch key | l -> set_patch key (String.concat " " l)
end
