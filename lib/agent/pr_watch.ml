(* A task's pull request, observed at the forge (80f2dfbq, B3): the
   newest change of its branch, cached for the run, final states per
   (task, head), an open change or none read again after [cadence]. *)

open Coalesce_core
open Coalesce_api
open V1
module N = Host_needs
module F = Coalesce_forge.Forge

type t = {
  ws : Workstream.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  cadence : float;
  final : (Id.t * string, N.Pr_obs.t) Hashtbl.t;  (** merged, by (task, head) *)
  recent : (Id.t, float * N.Pr_obs.t) Hashtbl.t;  (** open, closed or none, when read *)
  clients : (string, F.t) Hashtbl.t;  (** the forge client, by repository URL *)
}

let create ?(cadence = 120.) ws ~clock = { ws; clock; cadence; final = Hashtbl.create 16; recent = Hashtbl.create 16; clients = Hashtbl.create 1 }

let obs_of_change (ch : F.change) : N.Pr_obs.t =
  let change = { N.Pr_obs.url = ch.url; head = Result.to_option (Hosted.head_of_string ch.head) } in
  match ch.state with F.Open -> Open change | F.Merged -> Merged change | F.Closed -> Closed change

(* Only a merge is final: a closed change may be reopened (coalesce-e8 on
   4405b9a), then merged, which must be seen. *)
let final = function N.Pr_obs.Merged _ -> true | Closed _ | Open _ | None_open -> false

let client t =
  match (t.ws.forge, t.ws.code ()) with
  | Some make, Some c -> (
      let url = Code.url c in
      match Hashtbl.find_opt t.clients url with
      | Some f -> Ok (Some f)
      | None -> (
          match make ~url with
          | Ok f ->
              Hashtbl.replace t.clients url f;
              Ok (Some f)
          | Error e -> Error e))
  | _ -> Ok None

let record t id ch = Hashtbl.replace t.recent id (Eio.Time.now t.clock, obs_of_change ch)

let observe t (v : Task_view.t) ~head : N.Pr_obs.t N.seen =
  let id = v.task.id in
  let key = (id, Hosted.head_to_string head) in
  match Hashtbl.find_opt t.final key with
  | Some o -> Seen o
  | None -> (
      let now = Eio.Time.now t.clock in
      match Hashtbl.find_opt t.recent id with
      | Some (at, o) when now -. at < t.cadence -> Seen o
      | _ -> (
          match client t with
          | Ok None -> Not_asked
          | Error e -> Not_known ("the forge: " ^ e)
          | Ok (Some f) -> (
              match f.changes ~branch:(Code.Task_branch.of_task id :> string) with
              | Error e -> Not_known (F.error_to_string e)
              | Ok l ->
                  let o = match l with ch :: _ -> obs_of_change ch | [] -> N.Pr_obs.None_open in
                  if final o then begin
                    Hashtbl.replace t.final key o;
                    Hashtbl.remove t.recent id
                  end
                  else Hashtbl.replace t.recent id (now, o);
                  Seen o)))
