(* The agent host's sessions at work (SPEC §10.4): registered, each run
   by its own fiber one turn at a time, ended or abandoned; the
   notifications each turn delivers acknowledged or held; the transcript
   kept; and the turns left running, awaited by an owner of their own: an
   earlier run's, and this run's whose link was lost. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client
open Sessions

type ctx = {
  base : Host_ctx.t;
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  sessions : Sessions.t;  (** the registry: only Runner adds and removes *)
  state : Host_state.t;  (** the saved state: Runner writes it (and Permissions, a request's id) *)
  delivery : Delivery.t;
  opening : Session_open.t;
  visit_end : Visit_end.t;
  agents : unit -> Agents.t;  (** the stack (the one cycle: built after the host, read when needed) *)
  model : unit -> string option;  (** the profile's model now *)
  poke : unit -> unit;  (** asks the sandbox reconciler for a pass *)
  waiting : Waiting.t;  (** what waits for a task's session: its feedback, taken at its registration, put back if not delivered; its resume *)
  turn_ended : unit -> unit;  (** a turn over: the shadow asked for a pass (7a) *)
  awaits : float * float;
      (** a turn left running: how long it is awaited while its agent is not
          known to be in a turn, and how often that is looked at *)
  lead : fresh:bool -> root:Id.t option -> Id.t -> ((Shown.t * (unit -> unit)) option, string) result;
      (** what leads a task's prompt ({!Sessions.lead}), made as it goes, for
          the sandbox of [root], and what to do once the agent has taken it;
          [Error]: it cannot be told now, and the prompt is held *)
}

(* How a turn left running (by an earlier run of the host, or on a link lost
   since, tdqbpbdv) ended: its response came; it was lost (its agent gone, or
   given up at the timeout); or no response will come, its agent still there
   (p313z66r): received before and not recorded, or the prompt never reached
   it. *)
type earlier_end = [ `Response | `Lost | `Idle ]

(* Such a turn awaited: its task, and its agent's channel. [give_back]: what
   this run told it, if this run did (tdqbpbdv), to be told again; called once,
   if it ends without its response. *)
type earlier = {
  of_task : Id.t;
  on_channel : string;
  over : earlier_end Eio.Promise.t;
  end_as : earlier_end Eio.Promise.u;
  give_back : unit -> unit;
}

type t = {
  ctx : ctx;
  held_said : (Id.t * Hosted.kind, unit) Hashtbl.t;
      (** the tasks this run said "start held" on: said once a run, whatever
          becomes of its told mark (S5) *)
  pin_logged : (Id.t, unit) Hashtbl.t;  (** a typed pin other than today's root, logged once *)
  stale : (string, earlier) Hashtbl.t;
      (** the turns left running, by
          prompt id: resolved once ended, with how. One resolved [`Idle]
          stays until its session takes it out (run_session) *)
}

let create ctx = { ctx; stale = Hashtbl.create 4; held_said = Hashtbl.create 4; pin_logged = Hashtbl.create 4 }

let hold t id = Delivery.hold t.ctx.delivery id
let ack t ids = Delivery.ack t.ctx.delivery ids

(* The notifications the turn left running on [task]
   delivered: acknowledged once it ends ([~ended:true]), or handled again
   when it was lost. *)
let settle_delivered t task ~ended = Delivery.settle_delivered t.ctx.delivery task ~ended

(* The turn left running on [task], if any: done once its
   stale response comes, its agent goes or is idle, or it is given up. *)
let stale_turn t task =
  Hashtbl.fold (fun _ e acc -> if Id.equal task e.of_task then Some e.over else acc) t.stale None

(* Out of the table, without its response ([on_stale] takes out one whose
   response came): what this run told it is given back; the notifications
   kept from the inbox are left as they are. *)
let forget_stale t task =
  let over = Hashtbl.fold (fun id e acc -> if Id.equal task e.of_task then (id, e) :: acc else acc) t.stale [] in
  List.iter
    (fun (id, e) ->
      Hashtbl.remove t.stale id;
      ignore (Eio.Promise.try_resolve e.end_as `Lost);
      e.give_back ())
    over

let end_stale t task =
  settle_delivered t task ~ended:false;
  forget_stale t task

(* Its question first: the turn keeps the sandbox in use, and once it is over,
   a question still open would have the reconciler suspend it (17sz80q9). *)
let agent_gone t task ~why =
  Permissions.close_if_ours t.ctx.base ~sessions:t.ctx.sessions task ~why;
  end_stale t task

(* What such a turn delivered, kept from the inbox until its session is
   resumed (run_session, after [`Idle]), released to it: unless such a turn
   is still awaited, or the resume still to come. *)
let release_delivered t task =
  if stale_turn t task = None && not (Waiting.resume_wanted t.ctx.waiting task) then settle_delivered t task ~ended:false


let max_transcript = Sessions.Transcript.max

let save_transcript t s =
  let content = Sessions.Transcript.contents s.transcript in
  let content =
    if String.length content <= max_transcript then content
    else "…\n" ^ String.sub content (String.length content - max_transcript) max_transcript
  in
  ignore
    (Host_ctx.errors t.ctx.base "transcript"
       (C.put_artifact t.ctx.base.client t.ctx.base.project (Entry.Task s.task) ("transcripts/" ^ s.sid ^ ".md") content))

let drop_kept t task = Host_state.drop_kept t.ctx.state task

(* [keep]: its saved state, for its resume: [`Session], no prompt in flight
   (its agent gone with something undelivered); [`Turn], as it is, its prompt
   too (a turn left running). *)
let forget_session ?(keep = `Nothing) t s =
  (* What is kept by task (its tools, its saved state) is that session's
     only if it was the one registered. *)
  if Sessions.remove t.ctx.sessions s then
    (match keep with
    | `Turn -> ()
    | `Session -> Host_state.set t.ctx.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = None; acks = [] }))
    | `Nothing -> Host_state.set t.ctx.state s.task (fun _ -> None));
  (* Its sandbox may go now. *)
  t.ctx.poke ()


(* The retry loop, now (or as soon as it is done with its current round). *)
let wake_retry t = Delivery.wake_retry t.ctx.delivery

(* On a session known to be registered: its registration, its own fiber. *)
let push s item = Eio.Stream.add s.queue item

let give_feedback t task text =
  match Sessions.find t.ctx.sessions task with
  (* Its link dead or not: it ends through [abandon], which puts it back, or
     is closed, its task over. Made to wait instead, it could wait for ever:
     the retry loop drops the wish for a resume of a task that has a session
     (b33sn9wx). *)
  | Some s when s.kind = Own ->
      push s (Sessions.item ~feedback:text text);
      `Queued
  | _ ->
      Waiting.add t.ctx.waiting task text;
      Waiting.want_resume t.ctx.waiting task;
      `Waits

(* What [s], ended, did not deliver: its notifications held, its feedback to
   [feedback], and a resume asked for a prompt with neither ("continue"), but
   for a stop; the last two on a task's own session only. Without the empty
   items, which only wake a session: those that counted. *)
let kept t s items ~feedback =
  let items = List.filter (fun i -> i.acks <> [] || Shown.to_string i.text <> "") items in
  List.iter (fun i -> List.iter (hold t) i.acks) items;
  if s.kind = Own then begin
    (match List.filter_map (fun i -> i.feedback) items with [] -> () | l -> feedback (Shown.concat (Shown.literal "\n\n") l));
    if List.exists (fun i -> i.acks = [] && i.feedback = None && not i.close) items then Waiting.want_resume t.ctx.waiting s.task
  end;
  items

let enqueue t s item =
  match Sessions.find t.ctx.sessions s.task with
  | Some x when x == s -> push s item
  (* Ended since it was looked up (b33sn9wx): nobody would take it. *)
  | _ ->
      t.ctx.base.log (Printf.sprintf "%s: its session ended before it was told: kept" (Id.to_string s.task));
      ignore (kept t s [ item ] ~feedback:(fun text -> ignore (give_feedback t s.task text)))

(* Its sessions' permission requests will never be answered through it:
   released. Lost, the relay resends them to the next attach, which finds their
   questions open, and the agent may still be in its turn, which is awaited,
   its link asked for again by its owner (fgrk1yre). The agent gone,
   nothing comes back (5cwtj0p0): so for the tasks of its sessions, whatever
   turn they are in (one of them may await a turn on another channel, its task
   moved to this sandbox since), and for those with a turn left running on its
   channel, which may have no session. *)
let link_ended t (link : Sessions.link) (ended : Sessions.ending) =
  let on_it () =
    let l = ref [] in
    Sessions.iter t.ctx.sessions (fun s -> if s.link == link then l := s :: !l);
    !l
  in
  let ours = on_it () in
  List.iter (fun s -> ignore (Sessions.resolve_permission s (Ended { final = ended <> Lost }))) ours;
  let gone why =
    Hashtbl.fold (fun _ e acc -> if String.equal e.on_channel link.conn then e.of_task :: acc else acc) t.stale (List.map (fun (s : Sessions.session) -> s.task) ours)
    |> List.sort_uniq Id.compare
    |> List.iter (fun task -> agent_gone t task ~why)
  in
  (match ended with Exited -> gone "its agent exited" | Gone -> gone "its agent is gone" | Lost -> ());
  (* Its sessions woken, which then end. *)
  List.iter (fun s -> enqueue t s (Sessions.item Shown.empty)) (on_it ())

(* What is queued, taken. *)
let drain (s : Sessions.session) =
  let rec go acc = match Eio.Stream.take_nonblocking s.queue with Some i -> go (i :: acc) | None -> List.rev acc in
  go []

(* A session given up (its agent gone, or its fiber failed), with what it
   did not deliver: [undelivered] (the turn its agent went in, what was
   taken from the queue), the turn in progress, whatever else is queued.
   Its notifications are held, to be handled again. On a task's own session
   (zjpf72g9), its feedback is put back, in order, and a resume is asked
   for if no notification would bring one: for feedback, or for a prompt that
   delivered none ("continue"). [why]: its agent went ([`Gone]: with it, or
   not, a turn left running, which delivered notifications,
   [`Told], handled again, or none, [`Untold]); its fiber failed; or its
   agent is idle after such a turn whose response never came ([`Idle]): a
   resume is always asked for then, which finds the session still live and
   gives it its next prompt; or only its link was lost, its agent perhaps
   still in its turn ([`In_turn], fgrk1yre): that turn is still
   awaited, by its owner, with its saved state and what it delivered left as
   they are, and a resume is asked for, which finds the session in it. The
   retry loop is not woken: an agent that goes at each prompt, its sandbox
   still running, or a session that fails at each turn, would be tried
   without a pause. It has its pace, and an attach wakes it.
   A visit is started again by its own loop while it is owed. An idle session
   asks for nothing: its link's end wakes it with an empty item, and one
   suspended while its question waits would be asked for until the reply. *)
let abandon ~why t s ~undelivered =
  (* The end of a session rejects its permission request (SPEC §10.4):
     for good on a live link (its fiber failed: the agent, answered
     cancelled, will not ask it again), its question closed; on a dead
     one, not (a sandbox suspended or stopped: the relay may resend it;
     the link's end said whether its agent exited, 5cwtj0p0). *)
  let final = s.link.alive in
  ignore (Sessions.resolve_permission s (Ended { final }));
  (match why with
  | `Idle -> () (* closed by run_session, before its queue is looked at *)
  | `Gone _ | `Failed | `In_turn -> if final then Permissions.close_if_ours t.ctx.base ~sessions:t.ctx.sessions s.task ~why:"its session failed");
  let turn = Sessions.end_turn s in
  let items =
    kept t s (undelivered @ turn @ drain s) ~feedback:(fun text ->
        Waiting.put_back t.ctx.waiting s.task text;
        Waiting.want_resume t.ctx.waiting s.task)
  in
  if s.kind = Own && (why = `Idle || why = `In_turn || why = `Gone (Some `Untold)) then Waiting.want_resume t.ctx.waiting s.task;
  (* Its agent gone, its saved state says whether it ever took a prompt: a
     resume then gives it its first one again, not "continue" (e9qa1d9t).
     On a live link, forgotten: the same channel would be taken for a
     session still live in its agent; kept if it is (idle). *)
  let session kept = if kept && s.kind = Own then `Session else `Nothing in
  let keep =
    match why with
    | `In_turn -> `Turn
    | `Idle -> session true
    | `Gone (Some _) -> session (not final)
    | `Gone None | `Failed -> session ((not final) && items <> [])
  in
  forget_session ~keep t s

(* A step after a turn (saving its transcript, exporting, integrating):
   its failure is logged, and the session goes on (the export is retried by
   the host's loop). *)
let after_turn t s what f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> t.ctx.base.log (Printf.sprintf "%s: %s failed: %s" (Id.to_string s.task) what (Printexc.to_string e))

(* After a turn, whichever ended it (the agent: [`Ended]; the prompt
   failed; the agent went; or a turn left running, whose end
   came now: [`Earlier]): out of the turn, the saved prompt cleared, the
   transcript saved, the work exported; then whether the session is done.
   Its own task: once done (integrated). A visit: once nothing is owed, or
   the verdict owed is another round's than its own;
   else, after a turn the agent ended, one more prompt then the end (the
   bound, Visit_end); after a turn that failed, or one left running, the
   visit ends uncounted and the follow loop starts it again (each capped
   by Visits.max_starts: a review's per round, an answer's per question;
   hyvyfy85);
   after its agent went, it ends with its link. *)
let turn_over t s outcome =
  ignore (Sessions.end_turn s);
  t.ctx.turn_ended ();
  Host_state.set t.ctx.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = None; acks = [] }));
  after_turn t s "saving the transcript" (fun () -> save_transcript t s);
  after_turn t s "exporting" (fun () -> (t.ctx.agents ()).after_turn s);
  (* The agent completing its task notifies nobody it would hear from:
     look after each turn. *)
  match Host_ctx.task t.ctx.base s.task with
  (* Not read: a visit, which nothing would come to wake, ends as after a turn
     that failed, unless its link's end is awaited. *)
  | None -> ( match (s.kind, outcome) with (Review | Answer), (`Ended | `Failed | `Earlier) -> true | Own, _ | _, `Gone -> false)
  | Some v -> (
      match s.kind with
      | Own ->
          if v.effective_status = Eff.Done then begin
            after_turn t s "integrating" (fun () -> (t.ctx.agents ()).finished s v);
            true
          end
          else false
      | Review | Answer -> (
          match (Visits.owed ~me:t.ctx.base.me s.kind v, outcome) with
          | None, _ -> true
          (* Another round submitted during its turn (4dpmaecz): what is owed
             now is not this session's to give, and counts no turn. The follow
             loop starts that round's. *)
          | Some (Verdict { round; _ }), `Ended when s.round <> None && s.round <> Some round -> true
          | Some o, `Ended -> (
              match Visit_end.unfinished t.ctx.visit_end v o with
              | `Prompt text ->
                  push s (Sessions.item text);
                  false
              | `End -> true)
          | Some _, (`Failed | `Earlier) -> true
          | Some _, `Gone -> false))

(* Step 3.0's shadow (g028244k's model §6; 80f2dfbq, commit 4): before a
   task's own prompt, its pin if the typed one is none (today's root), then
   the branches owed to its sandbox (ckp0nwm0), then the root's [Turn],
   binding. A visit's session (A6: no mark, no work) writes neither, and
   is owed no branch. [true]: taken, the prompt goes; [false]: held. *)
let collecting_kind = Result.get_ok (Hosted.kind_of_string "collecting")
let resetting_kind = Result.get_ok (Hosted.kind_of_string "resetting")
let owed_kind = Result.get_ok (Hosted.kind_of_string "owed")
let lead_kind = Result.get_ok (Hosted.kind_of_string "earlier")

(* A held start's kind, and what it says. *)
let held_start = function
  | `Collecting -> (collecting_kind, "**Start held**: the sandbox's volume is being collected; the prompt goes once that is finished or given up.")
  | `Resetting ->
      ( resetting_kind,
        "**Start held**: a reset of this workstream's volume was begun and not finished. Run `coalesce agent reset` on this task again: it finishes the reset, or, refused, gives it up; the prompt goes after either." )
  (* ckp0nwm0: [why] bounded by Attach_links.owed_in. *)
  | `Owed why ->
      ( owed_kind,
        "**Prompt held**: a branch owed to this workstream's sandbox (a member's or a prerequisite's pushed work) is not in it: "
        ^ why ^ ". The prompt goes once it is brought in; the host tries again at least once a minute." )
  (* rtfvdnq5: [why] bounded by turn_gate. *)
  | `Lead why ->
      ( lead_kind,
        "**Prompt held**: what became of this task's earlier work, which its agent is told first, cannot be read: "
        ^ why ^ ". The prompt goes once it can; the host tries again at least once a minute." )

(* [lead]: its prompt has one to make (rtfvdnq5), after the branches owed, which
   it reads, and before the root's [Turn], as a prompt held writes none. [`Go]
   with it. *)
let turn_gate t s ~lead =
  let make root =
    match lead with
    | Not_led -> Ok None
    | Led { fresh } -> (
        match t.ctx.lead ~fresh ~root s.task with
        | r -> Result.map_error (Log_text.shown ~max:1000) r
        | exception (Eio.Cancel.Cancelled _ as e) -> raise e
        | exception e -> Error (Log_text.shown ~max:1000 (Printexc.to_string e)))
  in
  match (s.kind, s.link.root) with
  (* A visit's (A6), and the local runtime's one link, with no root (A2:
     no sandbox, no volume, no mark): neither written. *)
  | (Review | Answer), _ -> `Go None
  | Own, None -> (
      match make None with
      | Ok lead -> `Go lead
      | Error why ->
          t.ctx.base.log (Printf.sprintf "%s: prompt held, what leads it cannot be made: %s" (Id.to_string s.task) why);
          `Held)
  | Own, Some root -> (
      let base = t.ctx.base in
      let host = C.As_host.of_client base.client in
      let log m = base.log (Printf.sprintf "%s: shadow: %s" (Id.to_string s.task) m) in
      let write id us = C.As_host.update_hosted host base.project id us in
      let stale = function
        | Error (C.Api { status = 409; details; _ }) -> List.assoc_opt "reason" details = Some (`String "stale")
        | _ -> false
      in
      let pinned =
        match C.task base.client base.project s.task with
        | Error e -> log (Format.asprintf "its view: %a" C.pp_error e); false
        | Ok v -> (
            (* The typed pin is the only pin (80f2dfbq, B5a): its sandbox
               is its pin's, so a turn goes nowhere else (way 2 of
               d560407d closed). A first prompt of an unpinned task goes
               by occupancy first (model 1.4): recorded in one volume, its
               pin goes there; else its root by the rule, its branches in
               other volumes strays there (kx0m7ttm, S2).
               The pin is written before the turn, a compare-and-set from
               none: the pass (the pin from the volumes) may have pinned it
               meanwhile; then the pin written decides. *)
            let pin_to r =
              match write s.task [ Set_pin { expected = None; next = Some r } ] with
              | Ok _ -> Some r
              | Error _ as e when stale e -> Option.bind (Result.to_option (C.task base.client base.project s.task)) (fun v -> v.task.hosted.pin)
              | Error e -> log (Format.asprintf "its pin refused: %a" C.pp_error e); None
            in
            let here = function
              | Some p when Id.equal p root -> true
              | Some p ->
                  if not (Hashtbl.mem t.pin_logged s.task) then begin
                    Hashtbl.replace t.pin_logged s.task ();
                    log (Printf.sprintf "pinned to %s, not this sandbox's root %s: no turn here, its turn goes to its pin" (Id.to_string p) (Id.to_string root))
                  end;
                  false
              | None -> false
            in
            match v.task.hosted.pin with
            | Some _ as p -> here p
            | None -> (
                let views () =
                  match C.tasks base.client base.project C.no_filter with
                  | Ok l -> Some (List.fold_left (fun m (x : Task_view.t) -> Id.Map.add x.task.id x m) Id.Map.empty l)
                  | Error e -> log (Format.asprintf "the views: %a" C.pp_error e); None
                in
                match views () with
                | None -> false
                | Some views -> (
                    match Coalesce_api.Host_needs.first_prompt ~views v with
                    | `Pinned -> false
                    | `Pin r -> here (pin_to r)
                    | `Go -> here (pin_to root))))
      in
      let said (v : Task_view.t) = List.filter (fun k -> Hosted.Told.mem (Start_held k) v.task.hosted.told) [ collecting_kind; resetting_kind; owed_kind; lead_kind ] in
      let rec turn tries =
        match C.task base.client base.project root with
        | Error e -> log (Format.asprintf "its root's view: %a" C.pp_error e); `Held
        | Ok rv -> (
            match rv.task.hosted.slot with
            | Some sl when Hosted.collecting sl -> `Held_start `Collecting
            | Some sl when Hosted.resetting sl -> `Held_start `Resetting
            | slot -> (
                let expected = Option.map (fun (sl : Hosted.slot) -> sl.turn) slot in
                match write root [ Turn { expected } ] with
                | Ok _ -> `Go
                | r when stale r && tries > 0 -> turn (tries - 1)
                | Error e -> log (Format.asprintf "the sandbox's mark refused: %a" C.pp_error e); `Held))
      in
      let own () = Result.to_option (C.task base.client base.project s.task) in
      (* Said once: by its told mark across runs, and by this run's own
         record whatever becomes of the mark's write. *)
      let hold why =
        let kind, text = held_start why in
        (match own () with
        | Some v when (not (List.mem kind (said v))) && not (Hashtbl.mem t.held_said (s.task, kind)) -> (
            match C.As_host.post host base.project (Entry.Task s.task) Entry.Note text with
            | Ok _ -> (
                Hashtbl.replace t.held_said (s.task, kind) ();
                match write s.task [ Add_told (Start_held kind) ] with
                | Ok _ -> ()
                | Error e -> log (Format.asprintf "the held start's mark: %a" C.pp_error e))
            | Error e -> log (Format.asprintf "the held start's note: %a" C.pp_error e))
        | _ -> ());
        `Held
      in
      if not pinned then `Held
      else
        (* The branches owed to the sandbox (ckp0nwm0), once per prompt,
           before the root's [Turn]: a held prompt writes no turn, and
           the turn's stale retry does not repeat the imports. *)
        match (t.ctx.agents ()).owed_in root with
        | Error why ->
            log ("prompt held, a branch owed not in its sandbox: " ^ why);
            hold (`Owed why)
        | Ok () -> (
        match make (Some root) with
        | Error why ->
            log ("prompt held, what leads it cannot be made: " ^ why);
            hold (`Lead why)
        | Ok lead -> (
        match turn 1 with
        | `Go ->
            (* The held start taken back, so that it is said again; a
               failure logged, tried again at the next prompt. *)
            Hashtbl.remove t.held_said (s.task, collecting_kind);
            Hashtbl.remove t.held_said (s.task, resetting_kind);
            Hashtbl.remove t.held_said (s.task, owed_kind);
            Hashtbl.remove t.held_said (s.task, lead_kind);
            (match own () with
            | Some v ->
                List.iter
                  (fun k ->
                    match write s.task [ Remove_told (Start_held k) ] with
                    | Ok _ -> ()
                    | Error e -> log (Format.asprintf "the held start's mark not taken back: %a" C.pp_error e))
                  (said v)
            | None -> ());
            `Go lead
        | `Held -> `Held
        | `Held_start why -> hold (why :> [ `Collecting | `Resetting | `Owed of string | `Lead of string ]))))

(* One turn awaited: its response will come to us, as a stale one (perhaps as
   soon as we attach). It gets an owner, whether or not a session ever takes
   it: it ends by exactly one of its response (on_stale), its agent gone
   (end_stale), no response to come, or the owner's timer, whichever comes
   first.

   No response to come (p313z66r): if an earlier run received it
   and stopped before recording it, or stopped before sending the prompt it
   had recorded; or if this run's prompt was sent while its connection was
   down, the link then lost with it (tdqbpbdv). One read tells, whatever the
   agent's other sessions do (0pfknnrn, Attach_links.idle). With an older
   image, only an idle agent does: the relay sends what was not acknowledged
   right after its hello, and the sandbox is busy until the response is there
   to send, so two reads in a row that say idle, on one connection.

   The timer (6wgzqw9w) counts from the last read that said the agent in a
   turn (this one, if its image names the prompts): for one out of reach, or
   of which nothing is known, never for a long turn, or one that waits for a
   permission. Counted by the reads, not the clock: a machine that slept looks
   first. *)
let await_turn ?(give_back = ignore) t task ~prompt ~channel ~acks =
  let log = t.ctx.base.log and timeout, every = t.ctx.awaits in
  (* [last]: the connection of the last read, if it said idle; [unseen]: how
     long the agent has not been known in a turn. *)
  let until_given_up () =
    let rec go last ~unseen =
      let wait = Float.min every (timeout -. unseen) in
      Eio.Time.sleep t.ctx.clock wait;
      let unseen = unseen +. wait in
      let next last = if unseen >= timeout then `Timeout else go last ~unseen in
      match
        (* Without its link, neither its response nor its tool calls come. *)
        (t.ctx.agents ()).relink task;
        (t.ctx.agents ()).idle task ~prompt ~channel
      with
      | `Never_comes -> `Idle "its agent does not have it, and no response will come"
      | `Idle n when last = Some n -> `Idle "its agent is idle and no response came"
      | `Idle n -> next (Some n)
      | `In_turn -> go None ~unseen:0.
      | `Not_idle -> next None
      | exception (Eio.Cancel.Cancelled _ as e) -> raise e
      | exception e ->
          log (Printf.sprintf "%s: whether its agent is idle: %s" (Id.to_string task) (Printexc.to_string e));
          next None
    in
    go None ~unseen:0.
  in
  let p, u = Eio.Promise.create () in
  Hashtbl.replace t.stale prompt { of_task = task; on_channel = channel; over = p; end_as = u; give_back };
  List.iter (fun id -> Delivery.note_delivered t.ctx.delivery id task) acks;
  Eio.Fiber.fork_daemon ~sw:t.ctx.sw (fun () ->
      (* Guarded: whatever it raises ends this fiber, logged,
         never the host. *)
      (try
         (* Its workstream's link asked for, so that the relay can
            deliver the response: through link_for, the same
            running test as any attach (no sandbox that should
            stay suspended is attached). *)
         ignore ((t.ctx.agents ()).link_for task);
         let how : [ `Over | `Idle of string | `Timeout ] = Eio.Fiber.first (fun () -> ignore (Eio.Promise.await p); `Over) until_given_up in
         (match how with
         | _ when Eio.Promise.is_resolved p -> ()
         | `Over -> ()
         | `Idle why -> (
             log (Printf.sprintf "%s: the turn left running: %s; given up" (Id.to_string task) why);
             (* Its own session settles what the turn delivered,
                once resumed (run_session). With none, or a visit's,
                nothing would: here, at once, as at the timeout. *)
             match Sessions.find t.ctx.sessions task with
             | Some s when s.kind = Own -> Eio.Promise.resolve u `Idle
             | _ -> end_stale t task)
         | `Timeout ->
             log (Printf.sprintf "%s: the turn left running did not end; given up" (Id.to_string task));
             end_stale t task);
         (* Awaited no more, ended or given up: a pass asked for, as
            at a turn's end, so that its slot is compared and SH-1
            may release it (80f2dfbq, B1a). *)
         t.ctx.turn_ended ();
         (* Its saved prompt cleared, unless a session took the
            turn over (it clears it itself): a later run must not
            await it again. *)
         if not (Sessions.mem t.ctx.sessions task) then
           Host_state.set t.ctx.state task
             (Option.map (fun (a : Host_state.agent_state) -> if a.prompt = Some prompt then { a with prompt = None; acks = [] } else a))
       with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e -> log (Printf.sprintf "%s: the turn left running: %s" (Id.to_string task) (Printexc.to_string e)));
      `Stop_daemon);
  p

(* What a turn of [s] was told, which ended without its response, to be told
   again: as [abandon] does, but to the session in it since, if there is one.
   A resume asked for would be dropped then, so a prompt that delivered nothing
   ("continue") is told to it as it is. *)
let told_again t s items =
  match Sessions.find t.ctx.sessions s.task with
  | Some x when x.kind = Own && s.kind = Own ->
      let bare, rest = List.partition (fun i -> i.acks = [] && i.feedback = None && (not i.close) && Shown.to_string i.text <> "") items in
      ignore (kept t s rest ~feedback:(fun text -> ignore (give_feedback t s.task text)));
      List.iter (push x) bare
  | _ ->
      ignore
        (kept t s items ~feedback:(fun text ->
             Waiting.put_back t.ctx.waiting s.task text;
             Waiting.want_resume t.ctx.waiting s.task))

(* One fiber per session: one turn at a time; what arrived meanwhile is
   delivered together as the next prompt. *)
(* [earlier]: the turn left running that it is in ([register]). *)
let run_session t s ~earlier =
  (* The session done: forgotten. What was still queued is kept, as what is
     told to a session that has ended, to be decided with the task as it is by
     then: over, it is acknowledged; reopened or given back, it may be what
     starts the next session (42dfjdsj). *)
  let close () =
    forget_session t s;
    ignore (kept t s (drain s) ~feedback:(fun text -> ignore (give_feedback t s.task text)));
    t.ctx.base.log (Printf.sprintf "%s: session closed" (Id.to_string s.task));
    (* At once, for that and for what was held until its end (an assignment,
       not in its queue). Never without a pause: a session closes once, after a
       turn, whose notifications are acknowledged; not so in [abandon]. *)
    wake_retry t
  in
  (* The agent is gone (its sandbox stopped or was suspended): what was
     queued is not delivered: it is kept for the next session. *)
  let gone ?earlier undelivered =
    abandon ~why:(`Gone earlier) t s ~undelivered;
    t.ctx.base.log (Printf.sprintf "%s: session ended with its agent" (Id.to_string s.task))
  in
  (* The agent went in a turn: its link's end is awaited, which wakes the
     session once it has settled the permission requests (and the link is
     then dead: Acp's [on_gone]). Nothing is prompted meanwhile: what comes
     joins [items], the turn's, behind them. *)
  let rec link_end ?earlier items =
    let next = Eio.Stream.take s.queue in
    let items = items @ (next :: drain s) in
    if s.link.alive then link_end ?earlier items else gone ?earlier items
  in
  (* [held]: the items of a prompt held (step 3.0's shadow), kept by the
     loop itself: after a while, prompted again in front of whatever
     arrived meanwhile, so the session's order is kept. [delay]: how long,
     doubled at each one held in a row (53fz0s4n). *)
  let first_delay = 5. and longest_delay = 60. in
  let rec loop ?(delay = first_delay) held =
    let items =
      match held with
      | [] ->
          let first = Eio.Stream.take s.queue in
          first :: drain s
      | _ ->
          Eio.Time.sleep t.ctx.clock delay;
          held @ drain s
    in
    if not s.link.alive then gone items
    else
    (* A stop goes alone: the session ends after it, and whatever else it was
       told would be told to nobody. The rest, put back, is kept at its close
       (42dfjdsj). Nothing came since the queue was drained. *)
    let items =
      match List.partition (fun i -> i.close) items with
      | [], _ -> items
      | stops, others ->
          List.iter (push s) others;
          stops
    in
    (* Several items may be led: once, as for a new session if one is. *)
    let led = List.filter (fun (i : item) -> i.lead <> Not_led) items in
    let lead = if led = [] then Not_led else Led { fresh = List.exists (fun (i : item) -> i.lead = Led { fresh = true }) led } in
    let acks = List.concat_map (fun i -> i.acks) items in
    (* While a turn runs, its sandbox is not suspended (the agent may be
       waiting for a permission). In the turn before its [Turn] is written
       (step 3.0's shadow): a comparison that reads the mark after the
       [Turn] then finds this run busy; one that read it before finds its
       [Compared] stale. *)
    let taken = Sessions.begin_turn t.ctx.sessions s items in
    (* Before each prompt of a task's own session, its pin (if it has
       none) and the root's [Turn], binding: not taken, the prompt is held
       (always, since 80f2dfbq's B1a). *)
    match turn_gate t s ~lead with
    | `Held ->
      ignore (Sessions.end_turn s);
      loop ~delay:(match held with [] -> first_delay | _ -> Float.min longest_delay (delay *. 2.)) items
    | `Go lead -> begin
    let texts =
      List.map
        (fun i ->
          match (lead, led) with
          | Some (m, _), first :: _ when first == i -> Shown.concat (Shown.literal "\n\n") [ m; i.text ]
          | _ -> i.text)
        items
    in
    let text = Shown.to_string (Shown.concat (Shown.literal "\n\n---\n\n") texts) in
    Sessions.Transcript.add s.transcript ("\n\n## Prompt\n\n" ^ text ^ "\n\n## Agent\n\n");
    let sent = ref None in
    let on_id id =
      let id = Yojson.Safe.to_string id in
      sent := Some id;
      Host_state.set t.ctx.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = Some id; acks }))
    in
    (* Its prompt failed as gone. Its link may only be lost, its agent still in
       the turn (tdqbpbdv): how it ended is awaited, soon there (Acp's
       [on_gone] closes the attach), and the turn is then awaited as one left
       running. At once: its response may come on the next link. Not for a
       local agent, whose link does not end. *)
    let went () =
      if s.link.root = None then `Gone
      else
        match (Eio.Promise.await s.link.ended, !sent) with
        | Lost, Some prompt ->
            let items = Sessions.leave_turn t.ctx.sessions s in
            `Left (await_turn t s.task ~prompt ~channel:s.link.conn ~acks ~give_back:(fun () -> told_again t s items))
        | (Exited | Gone | Lost), _ -> `Gone
    in
    (* How the turn went: the agent ended it (its stop reason), the prompt
       failed (an error it answered), the agent went, or only its link. *)
    let prompt () =
      match Acp.prompt ~on_id s.link.acp ~session:s.sid text with
      | stop ->
          (* Its response, a stop reason: the prompt taken (e9qa1d9t). *)
          Host_state.prompt_taken t.ctx.state s.task ~session:s.sid;
          t.ctx.base.log (Printf.sprintf "%s: turn ended (%s)" (Id.to_string s.task) (Acp.Stop_reason.to_string stop));
          `Ended
      | exception (Acp.Rpc_error { message; _ } as e) ->
          t.ctx.base.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) message);
          if Acp.is_gone e then went () else `Failed
      | exception (Eio.Cancel.Cancelled _ as e) ->
          ignore (Sessions.end_turn s);
          raise e
      | exception e ->
          t.ctx.base.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) (Printexc.to_string e));
          `Failed
    in
    (* Beside it, once the agent has taken it, what its items asked for then
       (the earlier work marked told). Over before the steps after the turn,
       which read it (a pull request's body), and while the session is
       still registered: a mark never lands after the next one's record.
       Its failure is not the turn's. *)
    let outcome, () =
      Eio.Fiber.pair
        (fun () ->
          let outcome = prompt () in
          (match outcome with `Ended -> Sessions.took s | `Failed | `Gone -> Sessions.not_taken s | `Left _ -> ());
          outcome)
        (fun () -> if Eio.Promise.await taken then Option.iter (fun (_, told) -> after_turn t s "marking what it was told" told) lead)
    in
    match outcome with
    | `Left over ->
        (* Its transcript so far, which the session registered in that turn
           again goes on from. *)
        after_turn t s "saving the transcript" (fun () -> save_transcript t s);
        left_running over
    | (`Ended | `Failed | `Gone) as outcome ->
        (* The turn over: what it delivered is acknowledged at once (held if
           the agent went), before the steps after it, whose failure must not
           deliver it again. *)
        (match outcome with `Gone -> List.iter (hold t) acks | `Ended | `Failed -> ack t acks);
        (* Out of its turn only once that is recorded: an exception before
           (the acknowledgement itself) finds them in the turn, held. *)
        let finished = turn_over t s (outcome :> [ `Ended | `Failed | `Gone | `Earlier ]) in
        if finished || List.exists (fun i -> i.close) items then close ()
        else match outcome with `Gone -> link_end items | `Ended | `Failed -> loop []
    end
  (* A turn left running, by an earlier run of the host or on a link lost since:
     the agent is still in it. Nothing is prompted until it ends (its response
     comes, as stale) or the agent goes, or its owner ([await_turn]) finds the
     agent idle or gives up on it. Its link lost, and that alone: the turn goes
     on without this session (fgrk1yre). *)
  and left_running ended =
    (* What it delivered, handled again if it is lost: through the inbox,
       another fiber than the retry loop's, so a resume is asked for only
       if there is none (two starts at once would collide). *)
    let delivered = match Host_state.find t.ctx.state s.task with Some a -> a.acks | None -> [] in
    let link_over =
      Eio.Fiber.first (fun () -> ignore (Eio.Promise.await ended); None) (fun () -> Some (Eio.Promise.await s.link.ended))
    in
    if link_over = Some Sessions.Lost && not (Eio.Promise.is_resolved ended) then begin
      t.ctx.base.log (Printf.sprintf "%s: its link lost in its turn, which is still awaited" (Id.to_string s.task));
      abandon ~why:`In_turn t s ~undelivered:[]
    end
    else begin
      (* Its agent gone: its link's end ends the turn (link_ended). *)
      let how = Eio.Promise.await ended in
      forget_stale t s.task;
      (* Handled again from now, but after [`Idle]: an own session then
         leaves the registry until its resume, and the inbox, finding none,
         could start a second one. The retry loop handles them right after
         that resume. *)
      let settle () = settle_delivered t s.task ~ended:false in
      if how <> `Idle then settle ();
      let lost = not s.link.alive in
      if turn_over t s `Earlier then begin
        settle ();
        close ()
      end
      else if lost then begin
        settle ();
        link_end ~earlier:(if delivered = [] then `Untold else `Told) []
      end
      else if how = `Idle && s.kind = Own then begin
        (* In no turn, whatever the agent's other sessions do, so no request of
           it is pending: a question of ours still open is a leftover, and
           would have the resume wait for its answer. First: nothing may come
           into the queue between the look at it and the session's end. *)
        Permissions.close_if_ours t.ctx.base ~sessions:t.ctx.sessions s.task ~why:"the turn it was asked in is over";
        let queued = drain s in
        List.iter (push s) queued;
        if List.exists (fun i -> i.close) queued then begin
          (* Told to stop meanwhile: the task may not be ours any more, and
             would not be resumed. It is told so here. *)
          settle ();
          loop []
        end
        else begin
          abandon ~why:`Idle t s ~undelivered:[];
          (* Once for each turn left running: never without a pause. *)
          wake_retry t
        end
      end
      else begin
        settle ();
        loop []
      end
    end
  in
  match earlier with
  | None -> loop []
  | Some ended ->
      t.ctx.base.log (Printf.sprintf "%s: waiting for the turn left running" (Id.to_string s.task));
      left_running ended


(* [s]'s model as it should be (the profile's; none: the agent's default),
   if the agent offers a model option (ACP Session Config Options) and it
   differs: set from its next turn. *)
let apply_model t s =
  let want = Option.value (t.ctx.model ()) ~default:"default" in
  match Acp.model s.link.acp ~session:s.sid with
  | Some (_, current) when current <> want -> (
      match Acp.set_model s.link.acp ~session:s.sid want with
      | () -> t.ctx.base.log (Printf.sprintf "%s: model %s (was %s), from its next turn" (Id.to_string s.task) want current)
      | exception Acp.Rpc_error { message; _ } -> t.ctx.base.log (Printf.sprintf "%s: choosing model %s: %s" (Id.to_string s.task) want message))
  | _ -> ()

(* Register a session and start its fiber; [transcript] continues an
   earlier one. *)
let register ?round ~kind ?tools t link task sid ~transcript ~first =
  let s = Sessions.make_session ?round ~task ~sid ~link ~kind ~tools ~transcript () in
  (* Never while the local sweep integrates its task (vaz0thbc). *)
  let earlier =
    (t.ctx.agents ()).exclusive.run task (fun () ->
        Sessions.add t.ctx.sessions s;
        (* From here to the end of this function, no yield: whoever finds the
           session registered comes after all of it (bn0saf2x). The earlier
           run's turn it is in, taken now: its end forgets it. *)
        let earlier = stale_turn t task in
        if earlier <> None then Sessions.begin_stale t.ctx.sessions s;
        (* Its first prompt, then the feedback waiting for it (its sandbox was
           suspended). *)
        Option.iter (push s) first;
        Option.iter (fun text -> push s (Sessions.item ~feedback:text text)) (Waiting.take t.ctx.waiting task);
        (* Its link ended before it was there to be woken: woken here. *)
        if not link.alive then push s (Sessions.item Shown.empty);
        earlier)
  in
  (* Recorded for a later run; a prompt in flight on this same session and
     channel stays recorded. *)
  let tools_name = Option.map fst tools in
  (* [prompted] (e9qa1d9t) is the session's, on any channel: kept from its
     record (a new session's, written at its opening; a resumed one's, from
     an earlier run). A session reattached with no record of it was told to
     continue, as one prompted: so it is recorded. *)
  Host_state.set t.ctx.state task (function
    | Some a when a.channel = link.conn && a.session = sid -> Some { a with tools_name }
    | Some a when a.session = sid ->
        Some { channel = link.conn; session = sid; prompt = None; acks = []; permission = None; tools_name; prompted = a.prompted }
    | _ -> Some { channel = link.conn; session = sid; prompt = None; acks = []; permission = None; tools_name; prompted = true });
  (* The profile's model, if this session is on another. *)
  apply_model t s;
  Waiting.reached t.ctx.waiting task;
  (* A daemon: it waits for prompts forever, and must not keep the host's
     switch from finishing. *)
  Eio.Fiber.fork_daemon ~sw:t.ctx.sw (fun () ->
      (* A session's failure ends that session, not the host (84jyqfmf §2.7). *)
      (try run_session t s ~earlier with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e ->
          (* As when its agent goes: what was being delivered to it
             (queued, or in the turn that failed) is held, the session
             forgotten; the retry loop resumes the task with a new one. *)
          t.ctx.base.log (Printf.sprintf "%s: session failed: %s" (Id.to_string s.task) (Printexc.to_string e));
          abandon ~why:`Failed t s ~undelivered:[];
          (* What a turn left running delivered, if it failed after it. *)
          release_delivered t s.task);
      `Stop_daemon);
  s

(* A new session of [kind], with that kind's tools, registered: one step,
   so that kind and tools cannot disagree. *)
let open_and_register ?round ~kind t link task ~cwd ~transcript ~first =
  (* Refused before anything is opened with the agent (Sessions.add would
     refuse the registration after). *)
  if Sessions.mem t.ctx.sessions task then raise (Sessions.Already_registered task);
  Result.map
    (fun (sid, tools) ->
      (* A new session: an earlier one's permission request cannot come
         into it, so a question of ours still open on the task is closed,
         before anything is asked or prompted (5cwtj0p0). *)
      Permissions.close_if_ours t.ctx.base ~sessions:t.ctx.sessions task ~why:"a new session started on the task, which the earlier request cannot reach";
      register ?round ~kind ?tools t link task sid ~transcript ~first)
    (Session_open.open_session ?round ~kind t.ctx.opening link task ~cwd)


(* ---------- The turns left running ---------- *)

(* Those an earlier run left running: in flight in the saved state, at the
   host's start. *)
let await_earlier_turns t =
  Host_state.iter t.ctx.state (fun task (a : Host_state.agent_state) ->
      Option.iter (fun prompt -> ignore (await_turn t task ~prompt ~channel:a.channel ~acks:a.acks)) a.prompt)

(* The response to a turn left running, come as a stale one. [root] is its
   link's: the turn may be of any task in that sandbox (pm20hk2z). *)
let on_stale t ~root id (msg : Yojson.Safe.t) =
  let log = t.ctx.base.log in
  match Hashtbl.find_opt t.stale (Yojson.Safe.to_string id) with
  | Some e ->
      let task = e.of_task in
      let stop =
        match msg with
        | `Assoc l -> (
            match List.assoc_opt "result" l with
            | Some (`Assoc r) -> ( match List.assoc_opt "stopReason" r with Some (`String s) -> s | _ -> "?")
            | _ -> "failed")
        | _ -> "?"
      in
      log (Printf.sprintf "%s: the turn left running ended (%s)" (Id.to_string task) stop);
      (* Its response, a stop reason: the prompt taken (e9qa1d9t), by the
         session the saved state names (the one that prompt went to). *)
      (match (stop, Host_state.find t.ctx.state task) with
      | ("failed" | "?"), _ | _, None -> ()
      | _, Some a -> Host_state.prompt_taken t.ctx.state task ~session:a.session);
      (* Over before its notifications are acknowledged, a request: an end
         that came meanwhile would find it, and give back what it was told.
         They are out of what is delivered by then, with no yield. *)
      Hashtbl.remove t.stale (Yojson.Safe.to_string id);
      ignore (Eio.Promise.try_resolve e.end_as `Response);
      settle_delivered t task ~ended:true
  | None -> log (Printf.sprintf "%s: response to unknown request %s" (Id.to_string root) (Yojson.Safe.to_string id))

(* A turn left running in the workstream of [root], still
   awaited. *)
let stale_turn_in t ~root_of root =
  Hashtbl.fold (fun _ e acc -> acc || ((not (Eio.Promise.is_resolved e.over)) && Id.equal (root_of e.of_task) root)) t.stale false

let any_stale_turn t = Hashtbl.fold (fun _ e acc -> acc || not (Eio.Promise.is_resolved e.over)) t.stale false

let saved t task = Host_state.find t.ctx.state task
let dropped t task ~session = Host_state.dropped t.ctx.state task ~session
let saved_tasks t = Host_state.tasks t.ctx.state
