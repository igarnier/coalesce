(* Whether a task's round is to be pushed (e576j2md). See push_expected.mli. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(* The project has a repository; the principals that are not agents. *)
type facts = { repository : bool; people : Handle.Set.t }
type t = { client : C.t option; project : string; mutable facts : facts option }

let create client ~project = { client = Some client; project; facts = None }
let of_facts ~repository ~people = { client = None; project = ""; facts = Some { repository; people = Handle.Set.of_list people } }

let refresh t =
  match t.client with
  | None -> ()
  | Some client -> (
      match (C.project client t.project, C.principals client) with
      | Ok p, Ok ps ->
          let people = List.filter_map (fun (p : Principal.t) -> if p.kind = Principal.Agent then None else Some p.handle) ps in
          t.facts <- Some { repository = p.repository <> None; people = Handle.Set.of_list people }
      | _ -> ())

(* An owner known as a person: never pushed; an agent, or unknown: expected. *)
let expects t (v : Task_view.t) =
  match t.facts with None -> true | Some f -> f.repository && not (Handle.Set.mem v.task.owner f.people)
