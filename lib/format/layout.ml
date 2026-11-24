(* Paths inside a store (SPEC §7). Paths are relative, '/'-separated. *)

open Coalesce_core

let project_file = "coalesce.toml"
let task_dir id =
  let s = Id.to_string id in
  Printf.sprintf "tasks/%s/%s" (String.sub s 0 2) s

let task_file id = task_dir id ^ "/task.md"

let entries_dir = function
  | Entry.Task id -> task_dir id ^ "/entries"
  | Entry.Project -> "project/entries"

let artifacts_dir = function
  | Entry.Task id -> task_dir id ^ "/artifacts"
  | Entry.Project -> "project/artifacts"

type kind =
  | Project_file
  | Task_file of Id.t
  | Entry of Entry.target * string  (** file name *)
  | Artifact of Entry.target * string  (** path relative to the artifacts dir *)
  | Unknown

let classify path =
  match String.split_on_char '/' path with
  | [ "coalesce.toml" ] -> Project_file
  | [ "project"; "entries"; f ] when Option.is_some (Entry.Key.of_filename f) -> Entry (Entry.Project, f)
  | "project" :: "artifacts" :: (_ :: _ as rest) -> Artifact (Entry.Project, String.concat "/" rest)
  | "tasks" :: shard :: id :: rest -> (
      match Id.of_string id with
      | Ok tid when String.length shard = 2 && String.starts_with ~prefix:shard id -> (
          match rest with
          | [ "task.md" ] -> Task_file tid
          | [ "entries"; f ] when Option.is_some (Entry.Key.of_filename f) -> Entry (Entry.Task tid, f)
          | "artifacts" :: (_ :: _ as rest) -> Artifact (Entry.Task tid, String.concat "/" rest)
          | _ -> Unknown)
      | _ -> Unknown)
  | _ -> Unknown

(** An artifact path given by a user must stay inside the artifacts
    directory. *)
let valid_artifact_path p =
  p <> ""
  && (not (String.starts_with ~prefix:"/" p))
  && List.for_all (fun seg -> seg <> "" && seg <> "." && seg <> "..") (String.split_on_char '/' p)
