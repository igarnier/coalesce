open Coalesce_core

type head = Hosted.head
type 'a seen = Not_asked | Not_known of string | Seen of 'a

module Sandbox_obs = struct
  type record = { problems : string list }
  type t = Absent of { volume : bool } | Live of record | Suspended of record | Ended of record
end

module Pr_obs = struct
  type change = { url : string; head : head option }
  type t = None_open | Open of change | Merged of change | Closed of change
end

type tip = { head : head option; ahead : int }
type status = { tips : tip Id.Map.t; turn_running : bool }

type slot_observed = {
  root : V1.Task_view.t;
  members : V1.Task_view.t Id.Map.t;
  sandbox : Sandbox_obs.t seen;
  status : status seen;
}

type observed = {
  task : V1.Task_view.t;
  slot : slot_observed;
  forge_branch : head option seen;
  pending_ref : head option seen;
  pr : Pr_obs.t seen;
  forge : [ `Answering | `Waited_for ];
  has_forge : bool;
  now : Timestamp.t;
}

let has_export_work (v : V1.Task_view.t) =
  match v.effective_status with Eff.Done | Eff.In_review -> true | Eff.Todo | Eff.In_progress | Eff.Cancelled -> false

type saying =
  | Pushed of head
  | Push_waiting of head
  | Forge_outcome of head
  | Lost of head option
  | Unsettled_member of head option

let told_key : saying -> Hosted.Told.key = function
  | Pushed h -> Pushed h
  | Push_waiting h -> Push_waiting h
  | Forge_outcome h -> Forge_outcome h
  | Lost h -> Lost h
  | Unsettled_member h -> Unsettled_member h

type need =
  | Keep_volume
  | Work_in_sandbox
  | Session of [ `Start | `Resume of string ]
  | Compare
  | Make_sandbox
  | Export
  | Push of head
  | Pull_request
  | Record of Hosted.update
  | Say of saying

let is_hold = function
  | Keep_volume -> true
  | Work_in_sandbox | Session _ | Compare | Make_sandbox | Export | Push _ | Pull_request | Record _ | Say _ -> false

let push_notice_after = 20. *. 60.

(* The K rows (model 1.4), first that applies wins. *)
let compare (w : Hosted.work) ~(tip : tip) ~forge_branch ~round =
  match w with
  (* K-0: a person's give-up, whatever the tip: only a lift leaves it. *)
  | Refused { refusal = Given_up _; _ } -> `Same
  (* K-1: a settled case at the tip's head: a turn that committed nothing. *)
  | (At_forge { head; _ } | Waiting { head; _ } | Refused { head = Some head; _ }) when tip.head = Some head -> `Same
  (* K-2: nothing to push, at the same tip, still nothing over the base. *)
  | Nothing_to_push { tip = t } when t = tip.head && tip.ahead = 0 -> `Same
  | Unknown | Nothing_to_push _ | Waiting _ | At_forge _ | Refused _ -> (
      if
        (* K-3: no commits over the base. *)
        tip.ahead = 0
      then `Update (Hosted.Nothing_to_push { tip = tip.head })
      else
        match (w, tip.head, forge_branch) with
        (* K-4: unknown, the sandbox's tip at the forge's head: adopted, as
           an export would have recorded it (U5). *)
        | Unknown, Some t, Some f when t = f -> `Update (Hosted.At_forge { head = t; round })
        (* K-5: otherwise (a moved tip, a refusal's new work, a sibling's
           branch moved by another member's turn): export. *)
        | _ -> `Export)

type comparison = {
  updates : (Id.t * Hosted.update) list;
  exports : Id.t list;
  unsettled : (Id.t * saying) list;
  mark : [ `Compared of int | `Stays_dirty ];
}
