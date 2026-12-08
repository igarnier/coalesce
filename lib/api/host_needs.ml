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

type tip = { head : head option; ahead : int; copy : bool }
type status = { tips : tip Id.Map.t; turn_running : bool }

type slot_observed = {
  root : V1.Task_view.t;
  members : V1.Task_view.t Id.Map.t;
  sandbox : Sandbox_obs.t seen;
  status : status seen;
  forges : member_forge Lazy.t Id.Map.t;
  strays : Id.Set.t;
  strays_unpinned : Id.Set.t;
  markless : markless;
}

and markless = { maybe : Id.Set.t; seen : Id.Set.t }

and member_forge = { branch : head option seen; merged : head option; copies : copies seen }

and copies = { mirror : bool; forge : at_forge }
and at_forge = Merged | In_branch | Not_there | Merge_not_known

(* L1 (80f2dfbq, the deep run's seed 659808004): work waiting at [h] whose
   head is neither in the mirror's pending ref nor at the forge (in its
   branch, in the base, or merged), all seen. In them, not only at their
   tips (wjpjt1p1): a stop between an export's move of the ref and its
   record leaves the ref ahead of the value, and another may push on top
   of a push that landed unrecorded, and merge it. The volume is the caller's to judge: absent ([needs]), or
   read with no branch for the task ([comparison]). The one test both
   doors call. *)
let lost_from (w : Hosted.work) ~copies =
  match w with
  | Waiting _ -> copies = Seen { mirror = false; forge = Not_there }
  | Unknown | Nothing_to_push _ | At_forge _ | Refused _ -> false

(* Its outcome, the same from both doors: the work refused as lost, at its
   head (said once by its row, R-2). *)
let lost_work (w : Hosted.work) = match w with Waiting { head; _ } -> Some (Hosted.Refused { head = Some head; refusal = Lost }) | _ -> None

let no_branch = { head = None; ahead = 0; copy = false }
let tip_of (st : status) id = Option.value (Id.Map.find_opt id st.tips) ~default:no_branch

(* The branches with commits ahead, copies left out (S1): what a status
   read records. *)
let occupants_of (st : status) = Id.Map.fold (fun id (t : tip) acc -> if t.ahead > 0 && not t.copy then Id.Set.add id acc else acc) st.tips Id.Set.empty

type copy_ref = Pending | Pushed

let copy_ref ~root (v : V1.Task_view.t) =
  match v.task.hosted.pin with
  | Some p when not (Id.equal p root) -> (
      match v.task.hosted.work with Waiting _ -> Some Pending | At_forge _ -> Some Pushed | Unknown | Nothing_to_push _ | Refused _ -> None)
  | Some _ | None -> None

let recorded_occupants (root : V1.Task_view.t) =
  match root.task.hosted.slot with Some { occupants = Some { tasks; _ }; _ } -> tasks | _ -> Id.Set.empty

(* The roots whose mark records [id] as an occupant: the one reading of
   the marks for occupancy, in [slot_of]'s classify, [first_prompt] and
   [pins]. *)
let recorded_on views id =
  Id.Map.fold (fun r (v : V1.Task_view.t) acc -> if Id.Set.mem id (recorded_occupants v) then r :: acc else acc) views []

let no_markless = { maybe = Id.Set.empty; seen = Id.Set.empty }

let slot_of ~markless ~root ~by_rule ~views ~sandbox ~status ~forge () =
  let r = root.V1.Task_view.task.id in
  let here_set =
    Id.Set.union (recorded_occupants root) (match status with Seen st -> occupants_of st | Not_asked | Not_known _ -> Id.Set.empty)
  in
  let candidates = Id.Set.union here_set (Id.Set.of_list (List.map fst (Id.Map.bindings by_rule))) in
  (* Occupancy wins over the tree (P3): an unpinned task recorded in one
     other volume is that slot's, not the rule's. Its work is its pin's
     volume, or its one volume (S2, kx0m7ttm): a branch with commits here
     of a task pinned elsewhere, or unpinned and recorded in another
     volume too where this is not its root by the rule, is a stray of
     this volume, judged by no rule here. Found here and recorded
     nowhere: this slot's member at once, so that its work is judged where
     it is (a stray first, its root by the rule would judge it "nothing to
     push" while it is here, and a clean slot collect it: the world's
     cross case). *)
  let classify id (v : V1.Task_view.t) =
    let here = Id.Set.mem id here_set and by_rule = Id.Map.mem id by_rule in
    let others = List.filter (fun r' -> not (Id.equal r' r)) (recorded_on views id) in
    match v.task.hosted.pin with
    | Some p when Id.equal p r -> `Member
    | Some _ -> if by_rule then `Member else if here then `Stray else `Out
    | None -> (
        match (here, others) with
        | true, [] -> `Member
        | true, _ :: _ -> if by_rule then `Member else `Stray
        | false, [ _ ] -> `Out
        | false, ([] | _ :: _ :: _) -> if by_rule then `Member else `Out)
  in
  let members, strays =
    Id.Set.fold
      (fun id (m, h) ->
        match Id.Map.find_opt id views with
        | None -> (m, h)
        | Some v -> (
            match classify id v with
            | `Member -> (Id.Map.add id v m, h)
            | `Stray -> (m, Id.Set.add id h)
            | `Out -> (m, h)))
      candidates (Id.Map.empty, Id.Set.empty)
  in
  let strays_unpinned = Id.Set.filter (fun id -> match Id.Map.find_opt id views with Some v -> v.task.hosted.pin = None | None -> false) strays in
  { root; members; sandbox; status; forges = Id.Map.mapi (fun id _ -> lazy (forge id)) members; strays; strays_unpinned; markless = { maybe = Id.Set.remove r markless.maybe; seen = Id.Set.remove r markless.seen } }

(* A slot with no mark beside a volume (model A-row "every volume has a
   mark"): the assumption broken, never made by the hosts (a [Turn] is
   written before the sandbox is made, [Collected] only after the
   destroy; a reset keeps the mark), but by a volume left from before
   the typed value, or made outside coalesce. Not "occupants never
   recorded": a fresh slot's first [Turn] makes a mark with none.

   Two readings. [maybe]: no mark, and the sandbox read shows a volume or
   is not known. A failed listing on a slot never worked counts (the
   suite's runs: every hit at 0be9070): conservative, a pass later, and a
   real markless volume whose listing fails stays guarded. [seen]: a
   volume seen, no mark: the case a person is told of. *)
let markless_maybe (s : slot_observed) =
  let maybe_volume = match s.sandbox with Seen (Absent { volume = false }) -> false | Seen _ | Not_known _ | Not_asked -> true in
  maybe_volume && s.root.task.hosted.slot = None

let markless_seen (s : slot_observed) =
  let volume = match s.sandbox with Seen (Absent { volume = true } | Live _ | Suspended _ | Ended _) -> true | Seen (Absent { volume = false }) | Not_known _ | Not_asked -> false in
  volume && s.root.task.hosted.slot = None

let first_mark : Hosted.update list =
  [ Turn { expected = None }; Occupants { turn = 1; occupants = Id.Set.empty }; Compared { turn = 1 } ]

let markless slots =
  let ids f = List.fold_left (fun acc s -> if f s then Id.Set.add s.root.task.id acc else acc) Id.Set.empty slots in
  { maybe = ids markless_maybe; seen = ids markless_seen }

(* One kind: said once however many markless slots there are; the slot
   is named in the saying's text. *)
let markless_kind = Result.get_ok (Hosted.kind_of_string "markless")

let first_prompt ~views (v : V1.Task_view.t) =
  match v.task.hosted.pin with
  | Some _ -> `Pinned
  | None -> (
      (* Occupancy first (b): recorded in one volume, its pin goes there
         and so does the turn; in none, or two or more, its root by the
         rule, its branches elsewhere strays (S2). *)
      match recorded_on views v.task.id with
      | [ r ] -> `Pin r
      | [] | _ :: _ :: _ -> `Go)

(* (b): a task of [me]'s with no pin, recorded as an occupant on exactly
   one mark, pinned there: the durable form of its membership. *)
let pins ~me (views : V1.Task_view.t Id.Map.t) =
  Id.Map.fold
    (fun id (v : V1.Task_view.t) acc ->
      if Handle.equal v.task.owner me && v.task.hosted.pin = None then
        match recorded_on views id with [ r ] -> (id, Hosted.Set_pin { expected = None; next = Some r }) :: acc | _ -> acc
      else acc)
    views []
  |> List.rev

type observed = {
  task : V1.Task_view.t;
  slot : slot_observed;
  forge_branch : head option seen;
  copies_at : copies seen;
  pr : Pr_obs.t seen;
  forge : [ `Answering | `Waited_for ];
  has_forge : bool;
  now : Timestamp.t;
  notice_after : float;
}

(* False for a cancelled task too: a cancelled member with commits holds
   its slot's volume by SH-4 ([slot_needs]: a member without export work
   is never settled), as an open one does. *)
let has_export_work (v : V1.Task_view.t) = Hosted.export_work v.effective_status

type saying =
  | Pushed of head
  | Push_waiting of head
  | Branch_moved of head
  | Branch_gone of head
  | Lost of head option
  | Unsettled_member of head option
  | Stray of Id.t
  | Strays_more
  | Markless of { slot : Id.t; seen : bool }
  | Work_lost of head

let told_key : saying -> Hosted.Told.key = function
  | Pushed h -> Pushed h
  | Push_waiting h -> Push_waiting h
  | Branch_moved h -> Branch_moved h
  | Branch_gone h -> Branch_gone h
  | Lost h -> Lost h
  | Unsettled_member h -> Unsettled_member h
  | Stray t -> Stray t
  | Strays_more -> Strays_more
  | Markless _ -> Start_held markless_kind
  | Work_lost h -> Work_lost h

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

(* Whether [s] is still to say of [v]: the one read of the told marks for
   what is said, by a task's needs ([say]) and by a comparison ([to_say]).
   A verdict never reads them (R1 of the review of ae05112). *)
let untold (v : V1.Task_view.t) s = not (Hosted.Told.mem (told_key s) v.task.hosted.told)
let say v s = if untold v s then [ Say s ] else []

(* A volume's strays as said on its root (S2): one [Stray] each, at most
   [Hosted.Told.strays_max]; past it the first [strays_max - 1] and one
   [Strays_more]. [found] sorted. *)
let stray_sayings found =
  let cap = Hosted.Told.strays_max in
  if List.length found <= cap then (found, false) else (List.filteri (fun i _ -> i < cap - 1) found, true)

(* The forge watch over a task at the forge (F-3, F-4) ends once its
   outcome is final (80f2dfbq, B4a; Ilias's answer 1 to d6aeafe2): merged
   ([merged]: [copies]' word, in the base or under the head merged, with
   another's commit on top or not, vysgc915: a later move or deletion of
   its branch tells nobody anything), or F-4 said (its branch gone). Then
   its forge is not read for its rows. F-3's mark does
   not end it, though it can name the work's own head: another's push,
   said, then taken in by the agent (71mfyedm). *)
let watch_ended (v : V1.Task_view.t) ~merged =
  match v.task.hosted.work with
  | At_forge a -> merged || Hosted.Told.mem (Branch_gone a.head) v.task.hosted.told
  | _ -> false

let dirty (s : slot_observed) =
  match s.root.task.hosted.slot with
  | Some sl -> Hosted.dirty sl
  | None -> (
      match s.sandbox with
      | Seen (Absent { volume = false }) -> false
      | Seen (Absent { volume = true } | Live _ | Suspended _ | Ended _) | Not_known _ | Not_asked -> true)

(* Its volume being collected (model 2.3): the mark clean, no turn may
   start; the collection is finished or given up before anything else. *)
let collecting_at (s : slot_observed) =
  match s.root.task.hosted.slot with Some sl when Hosted.collecting sl -> Some sl.turn | _ -> None

(* A person's reset under way (model 2.3): only a reset ends it; no
   sandbox, no comparison meanwhile. *)
let resetting_at (s : slot_observed) =
  match s.root.task.hosted.slot with Some sl when Hosted.resetting sl -> Some sl.turn | _ -> None

let merged_at (o : observed) = match o.copies_at with Seen { forge = Merged; _ } -> true | _ -> false

(* F-5: in review, a round submitted since it was pushed: compare (a second
   line, for a stop that lost a turn's mark). [there]: the forge seen at
   its head, or merged. *)
let round_row (o : observed) ~head ~(round : Hosted.round option) ~there =
  let t = o.task.task in
  match (o.task.effective_status, round, Hosted.round_of_int t.round) with
  | Eff.In_review, Some r, _ when (r :> int) = t.round -> []
  (* Not dirty, [there]: no new commit can exist (A4), and no comparison may
     run (no sandbox, no volume): recorded for its round here, so that its
     review may start (S3). A person's submission makes no turn. *)
  | Eff.In_review, _, Ok r when (not (dirty o.slot)) && there ->
      [ Record (Set_work { expected = At_forge { head; round }; next = At_forge { head; round = Some r } }) ]
  | Eff.In_review, _, _ -> [ Compare ]
  | (Eff.Todo | Eff.In_progress | Eff.Done | Eff.Cancelled), _, _ -> []

(* The task's rows (model 1.4): one group per case of the work; a hold
   adds up with everything, actions add up unless marked alone. *)
let task_rows (o : observed) =
  if not (has_export_work o.task) then []
  else
    let t = o.task.task in
    match t.hosted.work with
    | Unknown -> (
        match o.slot.sandbox with
        (* U-1: a running sandbox: compare. *)
        | Seen (Live _) -> [ Compare ]
        (* U-2: a kept volume, or a sandbox down: make it, compare (once per slot). *)
        | Seen (Absent { volume = true } | Suspended _ | Ended _) -> [ Make_sandbox; Compare ]
        (* U-3: no evidence of work: nothing. *)
        | Seen (Absent { volume = false }) -> []
        (* U-4: not known: nothing this pass (the slot holds). *)
        | Not_known _ | Not_asked -> [])
    | Waiting w when Id.Set.is_empty o.slot.markless.maybe
                     && o.slot.sandbox = Seen (Absent { volume = false })
                     && lost_from t.hosted.work ~copies:o.copies_at -> (
        (* L1, needs' door (W-6): not in the mirror, not at the forge nor
           merged there, and its slot has no volume: lost, recorded (a
           host's refusal, said by R-2 below). No markless volume in
           scope where it might be. A stray of it elsewhere is that
           volume's, kept and said there (S2). *)
        match lost_work t.hosted.work with
        | Some next -> [ Record (Hosted.Set_work { expected = t.hosted.work; next }) ]
        | None -> [])
    | Waiting w ->
        let overdue = Timestamp.to_unix_seconds o.now -. Timestamp.to_unix_seconds w.since >= o.notice_after in
        let notice = if overdue then say o.task (Push_waiting w.head) (* W-2: adds up *) else [] in
        let act =
          match o.copies_at with
          | Seen { mirror = true; forge } when (match forge with Merged | In_branch -> false | Not_there | Merge_not_known -> true) || o.forge_branch = Seen (Some w.head) -> (
              match o.forge with
              (* W-1: the work in the mirror, the forge answering: push it,
                 at its own head, the ref there or ahead of it. Not where
                 the forge's branch is past it: refused, as behind. At its
                 very head: pushed again, for the link its record writes
                 (a push whose answer was lost). *)
              | `Answering -> [ Push w.head ]
              (* W-4: the forge waited for: nothing this pass. *)
              | `Waited_for -> [])
          (* W-5: the forge has it, at its branch's tip or under another's
             push, or merged: the push landed, its record lost (a stop
             between the two); recorded, with no export (its volume may be
             gone: the deep run's seed 496071121, a reset after). A branch
             past it is then F-3's to say, or, by this host's own push
             unrecorded, the comparison's to export (wjpjt1p1). *)
          | Seen { forge = Merged | In_branch; _ } ->
              [ Record (Hosted.Set_work { expected = Waiting w; next = At_forge { head = w.head; round = w.round } }) ]
          (* Nowhere but perhaps in a merge not known, and no volume:
             nothing to export, and not said lost (wjpjt1p1). *)
          | Seen { forge = Merge_not_known; _ } when o.slot.sandbox = Seen (Absent { volume = false }) -> []
          (* W-3: the mirror lost it, or holds work without it (F6): export
             again from the sandbox, read first: a branch gone from it is
             L1's, decided by that comparison. *)
          | Seen _ -> [ Make_sandbox; Compare; Export ]
          (* W-4: not known where it is: nothing (judge nothing, 36d0471). *)
          | Not_known _ | Not_asked -> []
        in
        act @ notice
    | At_forge a when watch_ended o.task ~merged:(merged_at o) ->
        (* The watch ended. Merged: F-1 and F-5, as its review still waits
           for its round (vysgc915). Gone and said: F-1 alone, its review
           waits on a person. *)
        say o.task (Pushed a.head) @ if merged_at o then round_row o ~head:a.head ~round:a.round ~there:true else []
    | At_forge a -> (
        let pushed = say o.task (Pushed a.head) (* F-1: adds up *) in
        match o.forge_branch with
        (* F-3: moved by another: said once, alone. *)
        | Seen (Some h) when h <> a.head -> say o.task (Branch_moved h)
        (* F-4: the branch gone, decided by a read of its pull request made
           after the branch was seen gone (03c21c6, coalesce-e8's point 1:
           a merge must not be taken for a deletion). Merged at its head
           ended the watch above, or over it (F-0). Closed, none, or merged
           without it: deleted, its work not merged, said once; merged at a
           commit the mirror lacks: said once, with no claim (vysgc915).
           Open, not known, or merged at a head not read: nothing this
           pass; nor while git can't tell whether the base has it. No forge
           configured: said once, with no claim about a merge. *)
        | Seen None -> (
            match (o.copies_at, o.pr) with
            | Not_known _, _ -> pushed
            | _, Seen (Closed _ | None_open) -> pushed @ say o.task (Branch_gone a.head)
            | _, Seen (Merged { head = Some h; _ }) when h <> a.head -> pushed @ say o.task (Branch_gone a.head)
            | _, Not_asked -> pushed @ say o.task (Branch_gone a.head)
            | _, (Seen (Open _ | Merged _) | Not_known _) -> pushed)
        | Seen (Some _) | Not_known _ | Not_asked ->
            (* F-2: at its head, a forge, none open: find or open it. *)
            let pr =
              match (o.forge_branch, o.pr) with
              | Seen (Some _), Seen None_open when o.has_forge -> [ Pull_request ]
              (* The newest change closed or merged at an older head, new
                 work pushed since: a new one, as the host did after each
                 push (80f2dfbq, B3; coalesce-e8's point 2). Closed at this
                 very head: a person's decision, not reopened. *)
              | Seen (Some _), Seen (Closed { head; _ } | Merged { head; _ }) when o.has_forge && head <> Some a.head -> [ Pull_request ]
              | Seen (Some _), Seen None_open -> []
              | Seen (Some _), Seen (Open _ | Merged _ | Closed _) -> []
              | Seen (Some _), (Not_known _ | Not_asked) -> []
              | (Seen None | Not_known _ | Not_asked), _ -> []
            in
            (* F-6: otherwise, nothing. *)
            pushed @ pr @ round_row o ~head:a.head ~round:a.round ~there:(o.forge_branch = Seen (Some a.head)))
    (* N-2: nothing. (N-1 is dropped, model 1.4: new commits come only
       after a turn's mark, so the slot compares; with none, K-2.) *)
    | Nothing_to_push _ -> []
    (* R-2: lost (L1): said once; a person's lift takes it back. *)
    | Refused { refusal = Lost; head = Some h } -> say o.task (Work_lost h)
    (* R-1: nothing; a moved tip lifts it at the next comparison (K-5),
       a person's lift a give-up. *)
    | Refused _ -> []

(* While its slot is collected, nothing that needs the sandbox: none made
   on the volume about to go, nothing compared or exported from it, no
   session; the collection is finished or given up first (model 2.3;
   SH-0a). *)
let needs_sandbox = function
  | Make_sandbox | Compare | Export | Work_in_sandbox | Session _ -> true
  | Keep_volume | Push _ | Pull_request | Record _ | Say _ -> false

let needs (o : observed) =
  let n = task_rows o in
  if collecting_at o.slot = None && resetting_at o.slot = None then n else List.filter (fun x -> not (needs_sandbox x)) n

let settled (w : Hosted.work) (f : member_forge) =
  match w with
  | Nothing_to_push _ -> true
  | At_forge { head; _ } -> (
      f.branch = Seen (Some head) || f.merged = Some head || match f.copies with Seen { forge = Merged | In_branch; _ } -> true | _ -> false)
  | Unknown | Waiting _ | Refused _ -> false

(* The slot's rows (model 1.4). *)
let slot_needs (s : slot_observed) =
  let not_known = function Not_known _ | Not_asked -> true | Seen _ -> false in
  let forge id = match Id.Map.find_opt id s.forges with Some f -> Lazy.force f | None -> { branch = Not_asked; merged = None; copies = Not_asked } in
  (* SH-4 and SH-5 hold a volume: with none and no sandbox (seen absent),
     there is nothing to hold, and the forge is not read for them (B2b-2c:
     a collected slot reads nothing). *)
  let holds_something = match s.sandbox with Seen (Absent { volume = false }) -> false | _ -> true in
  let unsettled () =
    holds_something
    && Id.Map.exists
         (fun id (m : V1.Task_view.t) ->
           (* An open member (no export work: reopened, a new round's work
              going on) is not compared, so never settled: its work may be
              newer than any value (model 4.1, "open, not compared"). Its
              forge read only when its value's settledness needs it. *)
           (not (has_export_work m))
           || match m.task.hosted.work with Nothing_to_push _ -> false | At_forge _ -> not (settled m.task.hosted.work (forge id)) | Unknown | Waiting _ | Refused _ -> true)
         s.members
  in
  let dirty_rows =
    if not (dirty s) then []
    else
      match s.sandbox with
      (* SH-1: dirty, running: hold, and compare once no turn runs. *)
      | Seen (Live _) -> (
          Keep_volume
          ::
          (match s.status with
          (* Not read yet: the comparison reads it first, and judges nothing
             while a turn runs (comparison). *)
          | Seen { turn_running = false; _ } | Not_asked -> [ Compare ]
          | Seen { turn_running = true; _ } | Not_known _ -> []))
      (* SH-2: dirty, down or only a volume: hold, make it, compare. *)
      | Seen (Suspended _ | Ended _ | Absent { volume = true }) -> [ Keep_volume; Make_sandbox; Compare ]
      (* SH-3: dirty, its volume gone outside the host (F7): said once, on the root. *)
      (* Reached only with a mark: with none and no volume the slot is not
         dirty. *)
      | Seen (Absent { volume = false }) -> say s.root (Lost None)
      | Not_known _ | Not_asked -> [ Keep_volume ]
  in
  (* SH-4: a member, any owner's, not settled at the forge, or a stray
     (S2): hold the volume. A stray does not keep the sandbox running:
     nothing here is dirty for it, and the collection's re-read (SH-0a)
     sees it again before any destroy. *)
  let sh4 () = if (holds_something && not (Id.Set.is_empty s.strays)) || unsettled () then [ Keep_volume ] else [] in
  (* SH-5: an input not known: hold. *)
  let sh5 () =
    if not_known s.sandbox || (holds_something && Id.Map.exists (fun id _ -> not_known (forge id).branch) s.forges) then [ Keep_volume ] else []
  in
  match (resetting_at s, collecting_at s) with
  | Some turn, _ -> (
      match s.sandbox with
      (* SH-0b, for a reset: its destroy done, its record not. *)
      | Seen (Absent { volume = false }) -> [ Record (Hosted.Collected { turn }) ]
      (* Otherwise held, whatever the members: a reset is a person's,
         S1's stated exception; only reset itself goes on or gives up. *)
      | Seen (Absent { volume = true } | Live _ | Suspended _ | Ended _) | Not_known _ | Not_asked -> [ Keep_volume ])
  | None, Some turn -> (
      (* Collecting: never dirty, so SH-1 to SH-3 do not fire. *)
      match s.sandbox with
      (* SH-0b: neither volume nor sandbox: the destroy was done, its
         record not (a stop between them). *)
      | Seen (Absent { volume = false }) -> [ Record (Hosted.Collected { turn }) ]
      (* SH-0a: the re-read. An input not known (SH-5 first: SH-4 reads
         a forge branch not known as unsettled too): nothing known to have
         changed, so the hold alone, the need kept for the next pass. A
         member unsettled (a reopen, a reassign, the forge): given up, the
         mark clean again. Otherwise collectable: the destroy, then
         [Collected]. *)
      | Seen (Absent { volume = true } | Live _ | Suspended _ | Ended _) | Not_known _ | Not_asked ->
          if sh5 () <> [] then [ Keep_volume ]
          else if sh4 () <> [] then [ Keep_volume; Record (Hosted.Not_collected { turn }) ]
          else [])
  | None, None ->
      (* SH-6: otherwise, nothing: collectable. One hold is enough. *)
      (* One hold is enough: SH-4 and SH-5 (which read the forge) only
         when the dirty rows hold nothing. And a sandbox not known looked
         at before them: SH-5 holds for it whatever the forge says, so
         SH-4's read would decide nothing (3czxy4ty). Not the whole of
         SH-5 first, which reads every member's forge where an open member
         holds without a read. *)
      let holds = if List.mem Keep_volume dirty_rows || not_known s.sandbox || sh4 () <> [] || sh5 () <> [] then [ Keep_volume ] else [] in
      (* The strays the mark records (a read found them, and its
         occupants were written) not told yet on the root (S2): said from
         here too, so that a comparison's sayings dropped (its writes
         answered late, then taken) are said at a later pass of a clean
         slot, which no comparison reads again (the deep run's seed
         571356678). *)
      let strays_said =
        let found = Id.Set.elements (Id.Set.inter s.strays (recorded_occupants s.root)) in
        let one, more = stray_sayings found in
        List.concat_map (fun t -> say s.root (Stray t)) one @ if more then say s.root Strays_more else []
      in
      holds @ List.filter (fun n -> not (is_hold n)) dirty_rows @ strays_said

(* The K rows (model 1.4), first that applies wins. *)
let compare ?(lost = false) (w : Hosted.work) ~(tip : tip) ~forge_branch ~round =
  match w with
  (* K-0: a person's give-up, whatever the tip: only a lift leaves it. *)
  | Refused { refusal = Given_up _; _ } -> `Same
  (* K-1: a settled case at the tip's head: a turn that committed nothing.
     At the forge for another round (a new round with no new commit): the
     same head recorded for this round, so that its review may start (S3);
     no push is needed, the forge has the head. *)
  | At_forge { head; round = r } when tip.head = Some head ->
      if round = None || r = round then `Same else `Update (Hosted.At_forge { head; round })
  | (Waiting { head; _ } | Refused { head = Some head; _ }) when tip.head = Some head -> `Same
  (* K-2: nothing to push, at the same tip, still nothing over the base. *)
  | Nothing_to_push { tip = t } when t = tip.head && tip.ahead = 0 -> `Same
  (* L1, the comparison's door: waiting at a head, no branch for it in the
     volume read, and [lost] (neither the mirror nor the forge has it):
     lost. Not lost (the mirror has it, or not known): left to the W rows.
     Lost already: stays. Never "nothing to push" for a recorded head
     with no branch. *)
  | Waiting _ when tip.head = None -> ( match (lost, lost_work w) with true, Some next -> `Update next | _ -> `Same)
  | Refused { refusal = Lost; _ } when tip.head = None -> `Same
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
           branch moved by another member's turn): export. A refusal that
           named no head has nothing to compare with: every comparison
           exports, a retry per turn (a comparison follows a turn), not
           per pass. *)
        | _ -> `Export)

(* What a value without export work says of its branch (2a): a head to
   hold it to, or nothing ([Unknown], a give-up, a refusal that named
   none). *)
let recorded_head : Hosted.work -> [ `Tip of head option | `Head of head ] option = function
  | Nothing_to_push { tip } -> Some (`Tip tip)
  | Waiting { head; _ } | At_forge { head; _ } | Refused { head = Some head; refusal = Ours _ | Repositorys _ } -> Some (`Head head)
  | Unknown | Refused { head = None; _ } | Refused { refusal = Given_up _ | Lost; _ } -> None

let left w (tip : tip) =
  match recorded_head w with
  | Some (`Tip t) -> tip.head <> t || tip.ahead > 0
  | Some (`Head h) -> tip.head <> Some h
  | None -> false

type comparison = {
  updates : (Id.t * Hosted.update) list;
  exports : Id.t list;
  unsettled : (Id.t * saying) list;
  occupants : (int * Id.Set.t) option;
  mark : [ `Compared of int | `Stays_dirty ];
}

let nothing = { updates = []; exports = []; unsettled = []; occupants = None; mark = `Stays_dirty }

let comparison ~me (s : slot_observed) =
  match s.status with
  | Not_asked | Not_known _ | Seen { turn_running = true; _ } -> nothing
  | Seen ({ turn_running = false; _ } as st) -> (
      (* The turn as read with the mark, before the status: a turn started
         meanwhile keeps the slot dirty (the compare-and-set). *)
      let turn = match s.root.task.hosted.slot with Some sl -> sl.turn | None -> 0 in
      let judged =
        Id.Map.fold
          (fun id (m : V1.Task_view.t) acc ->
            match acc with
            | None -> None
            (* R2, the markless guard: an unpinned [Unknown] member with no
               branch here may have its work in a markless volume; not
               judged "nothing to push" while one may be in scope. Said
               only for a markless volume seen ([to_say]). *)
            (* [me]'s only: [s.markless] is this host's scope; another's
               member goes to the judgement, and is unsettled there. *)
            | Some (c, _)
              when has_export_work m && Handle.equal m.task.owner me && m.task.hosted.pin = None && m.task.hosted.work = Unknown
                   && (tip_of st id).head = None && not (Id.Set.is_empty s.markless.maybe) ->
                let seen = not (Id.Set.is_empty s.markless.seen) in
                let slot = Id.Set.min_elt (if seen then s.markless.seen else s.markless.maybe) in
                Some ({ c with unsettled = (id, Markless { slot; seen }) :: c.unsettled }, false)
            | Some (c, clean) when has_export_work m -> (
                let tip = tip_of st id in
                (* The comparison reads its members' forges (with export
                   work only): forced here. *)
                match Option.map Lazy.force (Id.Map.find_opt id s.forges) with
                | None | Some { branch = Not_asked; _ } -> None
                (* Its forge branch not known (a failed fetch, the
                   repository away): judged all the same, with no forge
                   branch (80f2dfbq, coalesce-e8 on B2b-1: an outage keeps
                   no sandbox running, coalesce-52). Only K-4's adoption
                   reads the forge branch, and it does not apply; an
                   Unknown member with commits ahead is exported, which
                   only ever ends in a fast-forward push: a head the forge
                   has is a push of nothing recorded at the forge, a forge
                   moved elsewhere refuses it. L1 stays shut ([lost_from]
                   wants both seen). *)
                | Some f -> (
                    (* Not_asked is matched above: here, seen or not known. *)
                    let forge_branch = match f.branch with Seen b -> b | _ -> None in
                    let round = match m.effective_status with Eff.In_review -> Result.to_option (Hosted.round_of_int m.task.round) | _ -> None in
                    let w = m.task.hosted.work in
                    let mine = Handle.equal m.task.owner me in
                    let lost = Id.Set.is_empty s.markless.maybe && lost_from w ~copies:f.copies in
                    match compare ~lost w ~tip ~forge_branch ~round with
                    | `Same -> Some (c, clean)
                    | `Update next when mine ->
                        Some ({ c with updates = (id, Hosted.Set_work { expected = w; next }) :: c.updates }, clean)
                    | `Export when mine -> Some ({ c with exports = id :: c.exports }, false)
                    (* Another owner's: not this host's to settle. *)
                    | `Update _ | `Export ->
                        Some ({ c with unsettled = (id, Unsettled_member tip.head) :: c.unsettled }, false)))
            (* Without export work (open, reopened, cancelled): its value
               names a head its branch may have left (2a). Left: its own
               known again ([Unknown], the host's edge on such a task),
               another's unsettled; so that "clean, at the forge at A"
               means a comparison saw the branch at A since the last turn. *)
            | Some (c, clean) -> (
                let w = m.task.hosted.work in
                match recorded_head w with
                | None -> Some (c, clean)
                | Some _ -> (
                    match tip_of st id with
                    | tip when not (left w tip) -> Some (c, clean)
                    | tip ->
                        if Handle.equal m.task.owner me then
                          Some ({ c with updates = (id, Hosted.Set_work { expected = w; next = Unknown }) :: c.updates }, clean)
                        else
                          Some ({ c with unsettled = (id, Unsettled_member tip.head) :: c.unsettled }, false))))
          s.members (Some (nothing, true))
      in
      (* The occupants, from the status alone: recorded whatever the
         judgement (R1 of the review: another owner's occupant is found
         through them). *)
      let occupants = Some (turn, occupants_of st) in
      (* The volume's strays as this read finds them (S2), said on the
         root, at most [Hosted.Told.strays_max] marks, the last one
         [Strays_more] past it; the root's marks for those no longer found
         (gone, or a copy now) taken back: only on a read, so here. They
         keep nothing dirty: a stray is no member's work. *)
      let r = s.root.task.id in
      let found = Id.Set.elements (Id.Set.inter s.strays (occupants_of st)) in
      let say_strays, more = stray_sayings found in
      let strays_said = List.map (fun t -> (r, Stray t)) say_strays @ if more then [ (r, Strays_more) ] else [] in
      let taken_back =
        List.filter_map
          (function
            | Hosted.Told.Stray t when not (List.mem t say_strays) -> Some (r, Hosted.Remove_told (Stray t))
            | Hosted.Told.Strays_more when not more -> Some (r, Hosted.Remove_told Strays_more)
            | _ -> None)
          (Hosted.Told.elements s.root.task.hosted.told)
      in
      (* An unpinned task's stray keeps the slot dirty, read each pass
         (and its sandbox running), as the hold did, for that case alone:
         its other volume collected, it becomes this slot's member by the
         mark alone, and only a comparison may judge its branch here, never
         a clean slot's collection (the strays' own runs' seed 2744). A
         pinned one never becomes a member here: a pin never moves. *)
      let unpinned_found = List.exists (fun t -> Id.Set.mem t s.strays_unpinned) found in
      match judged with
      | None -> { nothing with occupants }
      | Some (c, clean) ->
          let clean = clean && not unpinned_found in
          {
            updates = List.rev c.updates @ taken_back;
            exports = List.rev c.exports;
            unsettled = List.rev c.unsettled @ strays_said;
            occupants;
            mark = (if clean then `Compared turn else `Stays_dirty);
          })

let collectable s = not (List.exists is_hold (slot_needs s))

module Testing = struct
  let unchecked_slot ?(strays = Id.Set.empty) ?(markless = no_markless) ~root ~members ~sandbox ~status ~forges () =
    { root; members; sandbox; status; forges = Id.Map.map Lazy.from_val forges; strays; strays_unpinned = Id.Set.empty; markless }

  let markless ~maybe ~seen = { maybe = Id.Set.union maybe seen; seen }

  let unchecked ?root ?members ?sandbox ?status ?forges ?strays ?markless (s : slot_observed) =
    let ( |? ) o d = Option.value o ~default:d in
    {
      root = root |? s.root;
      members = members |? s.members;
      sandbox = sandbox |? s.sandbox;
      status = status |? s.status;
      forges = (match forges with Some f -> Id.Map.map Lazy.from_val f | None -> s.forges);
      strays = strays |? s.strays;
      strays_unpinned = s.strays_unpinned;
      markless = markless |? s.markless;
    }
end

(* What a comparison leaves to say: its unsettled members not told yet;
   a markless guard only for a markless volume seen (a failed listing is
   no news for a person). *)
let to_say (s : slot_observed) (c : comparison) =
  List.filter
    (fun (id, sy) ->
      match sy with
      | Markless { seen = false; _ } -> false
      (* A stray is said on the root, a member or not (S2). *)
      | _ when Id.equal id s.root.task.id -> untold s.root sy
      | _ -> ( match Id.Map.find_opt id s.members with Some v -> untold v sy | None -> true))
    c.unsettled

(* What nothing this host does will change: another owner's member
   unsettled there (said [Unsettled_member]). Not a markless guard
   ([Markless]), which lifts once the other slot is read (the world's
   runs, seed 39 of the review of the world change). A stray keeps nothing
   dirty (S2): not counted here. *)
let waits_on_others (_ : slot_observed) (c : comparison) =
  List.filter (fun (_, sy) -> match sy with Unsettled_member _ -> true | _ -> false) c.unsettled

let releasable ?(due = fun _ -> true) (s : slot_observed) (c : comparison) =
  let exports = List.filter due c.exports in
  let dropped = List.length exports < List.length c.exports in
  match s.status with
  | Seen { turn_running = false; _ } -> (
      (* A mark the comparison makes clean has its updates written
         first (the caller's order, S1): released with them. Kept dirty
         only by another owner's member, or by exports the caller will
         not make: released too. *)
      (not (dirty s))
      || exports = []
         && match c.mark with
            | `Compared _ -> true
            | `Stays_dirty ->
                (* A markless guard says nothing on this comparison, and
                   lifts once the other slot is read: while one stands,
                   kept (the deep run's seed 205163449). *)
                (* A stray's saying keeps nothing (S2): not counted. *)
                let unsettled = List.filter (fun (_, sy) -> match sy with Stray _ | Strays_more -> false | _ -> true) c.unsettled in
                Id.Set.is_empty s.markless.maybe
                && c.updates = [] && List.length (waits_on_others s c) = List.length unsettled && (unsettled <> [] || dropped))
  | Seen { turn_running = true; _ } | Not_known _ | Not_asked -> false

(* What [comparison] and [releasable] read of a slot to reach their
   verdict, but the status, which only a read of its running sandbox gives
   (and which changes only in a turn, A4, which moves the mark's turn):
   the root's mark, each member's owner, typed work, pin, round and
   effective status, its forge branch and merge, the strays and the
   host's markless slots (the review of the world change, C2). The sweep's
   record is this at the read; [sweep_again] is "would they read anything
   different now". *)
type member_input = {
  m_owner : Handle.t;
  m_work : Hosted.work;
  m_pin : Id.t option;
  m_round : int;
  m_eff : Eff.t;
  m_branch : head option seen;
  m_merged : head option;
}

type inputs = { mark : Hosted.slot option; members : (Id.t * member_input) list; strays : Id.Set.t; markless : markless }

let inputs (s : slot_observed) =
  {
    mark = s.root.task.hosted.slot;
    members =
      Id.Map.bindings s.members
      |> List.map (fun (id, (v : V1.Task_view.t)) ->
             (* Read only for a member the comparison judges by it (with
                export work, B2b-2c): another's forge decides nothing. *)
             let f = if has_export_work v then Option.map Lazy.force (Id.Map.find_opt id s.forges) else None in
             ( id,
               {
                 m_owner = v.task.owner;
                 m_work = v.task.hosted.work;
                 m_pin = v.task.hosted.pin;
                 m_round = v.task.round;
                 m_eff = v.effective_status;
                 m_branch = (match f with Some f -> f.branch | None -> Not_asked);
                 m_merged = (match f with Some f -> f.merged | None -> None);
               } ));
    strays = s.strays;
    markless = s.markless;
  }

type last_read = inputs

let last_read (s : slot_observed) (c : comparison) = match waits_on_others s c with [] -> None | _ -> Some (inputs s)

(* A forge branch not known now counts as unchanged: nothing new is known
   of it. *)
let same_member (a : member_input) (b : member_input) =
  { a with m_branch = Not_asked } = { b with m_branch = Not_asked }
  && match (a.m_branch, b.m_branch) with Seen x, Seen y -> x = y | (Not_known _ | Not_asked), Seen _ -> false | _, (Not_known _ | Not_asked) -> true

let sweep_again (s : slot_observed) = function
  | None -> true
  | Some (l : inputs) ->
      let now = inputs s in
      (not (Option.equal Hosted.slot_equal l.mark now.mark))
      || (not (Id.Set.equal l.strays now.strays))
      || (not (Id.Set.equal l.markless.maybe now.markless.maybe && Id.Set.equal l.markless.seen now.markless.seen))
      || List.map fst l.members <> List.map fst now.members
      || not (List.for_all2 (fun (_, a) (_, b) -> same_member a b) l.members now.members)

type verdict = { at : int; releasable : bool; read : bool; seen : last_read option }

let wakes (s : slot_observed) ~rows ~compared last =
  collecting_at s = None
  && resetting_at s = None
  && (List.mem Export rows
     || ((not compared) && (List.mem Compare rows || List.mem Make_sandbox rows))
     || dirty s
        &&
        let turn = match s.root.task.hosted.slot with Some m -> m.turn | None -> 0 in
        match last with
        | Some { at; releasable = true; read = true; seen = Some _ as seen } when at = turn -> sweep_again s seen
        | _ -> true)
