(* The agent host's sessions at work (SPEC §10.4): registered, each run
   by its own fiber one turn at a time, ended or abandoned; the
   notifications each turn delivers acknowledged or held; the transcript
   kept; and the turns an earlier run left running, awaited by an owner of
   their own. *)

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
  take_feedback : Id.t -> string option;  (** feedback waiting for a task's session, taken (marked delivered) *)
}

type t = {
  ctx : ctx;
  stale : (string, Id.t * unit Eio.Promise.t * unit Eio.Promise.u) Hashtbl.t;
      (** turns an earlier run of the host started and did not see end, by
          prompt id: resolved when their response comes (as stale) *)
}

let create ctx = { ctx; stale = Hashtbl.create 4 }

let hold t id = Delivery.hold t.ctx.delivery id
let ack t ids = Delivery.ack t.ctx.delivery ids

(* The notifications the turn an earlier run left running on [task]
   delivered: acknowledged once it ends ([~ended:true]), or handled again
   when it was lost. *)
let settle_delivered t task ~ended = Delivery.settle_delivered t.ctx.delivery task ~ended

(* The turn an earlier run left running on [task], if any: done once its
   stale response comes, or the agent goes. *)
let stale_turn t task =
  Hashtbl.fold (fun _ (task', p, _) acc -> if Id.equal task task' then Some p else acc) t.stale None

let end_stale t task =
  settle_delivered t task ~ended:false;
  Hashtbl.filter_map_inplace
    (fun _ ((task', p, u) as e) ->
      if Id.equal task task' then (
        if not (Eio.Promise.is_resolved p) then Eio.Promise.resolve u ();
        None)
      else Some e)
    t.stale


let max_transcript = 256 * 1024

let save_transcript t s =
  let content = Buffer.contents s.transcript in
  let content =
    if String.length content <= max_transcript then content
    else "…\n" ^ String.sub content (String.length content - max_transcript) max_transcript
  in
  ignore
    (Host_ctx.errors t.ctx.base "transcript"
       (C.put_artifact t.ctx.base.client t.ctx.base.project (Entry.Task s.task) ("transcripts/" ^ s.sid ^ ".md") content))

let forget_session t s =
  (* What is kept by task (its tools, its saved state) is that session's
     only if it was the one registered. *)
  if Sessions.remove t.ctx.sessions s then begin
    Host_state.set t.ctx.state s.task (fun _ -> None)
  end;
  (* Its sandbox may go now. *)
  t.ctx.poke ()


(* The retry loop, now (or as soon as it is done with its current round). *)
let wake_retry t = Delivery.wake_retry t.ctx.delivery

let enqueue s item = Eio.Stream.add s.queue item

(* A session given up (its agent gone, or its fiber failed): what it held
   (the turn in progress, [queued], whatever else is queued) is held, to be
   handled again; the session is forgotten; the retry loop resumes the
   task with a new one. *)
let abandon t s ~queued =
  (* The end of a session rejects its permission request (SPEC §10.4). *)
  Sessions.resolve_permission s None;
  List.iter (fun i -> List.iter (hold t) i.acks) queued;
  List.iter (hold t) (Sessions.end_turn s);
  let rec drain () =
    match Eio.Stream.take_nonblocking s.queue with
    | Some i ->
        List.iter (hold t) i.acks;
        drain ()
    | None -> ()
  in
  drain ();
  forget_session t s;
  wake_retry t

(* A step after a turn (saving its transcript, exporting, integrating):
   its failure is logged, and the session goes on (the export is retried by
   the host's loop). *)
let after_turn t s what f =
  try f () with
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e -> t.ctx.base.log (Printf.sprintf "%s: %s failed: %s" (Id.to_string s.task) what (Printexc.to_string e))

(* One fiber per session: one turn at a time; what arrived meanwhile is
   delivered together as the next prompt. *)
let run_session t s =
  let rec loop () =
    let first = Eio.Stream.take s.queue in
    let rec drain acc = match Eio.Stream.take_nonblocking s.queue with Some i -> drain (i :: acc) | None -> List.rev acc in
    let items = drain [ first ] in
    if not s.link.alive then begin
      (* The agent is gone (its sandbox stopped or was suspended): what was
         queued is not delivered: held, it is handled again later, which
         resumes the task with a new agent. *)
      abandon t s ~queued:items;
      t.ctx.base.log (Printf.sprintf "%s: session ended with its agent" (Id.to_string s.task))
    end
    else
    let text = String.concat "\n\n---\n\n" (List.map (fun i -> i.text) items) in
    let acks = List.concat_map (fun i -> i.acks) items in
    Buffer.add_string s.transcript ("\n\n## Prompt\n\n" ^ text ^ "\n\n## Agent\n\n");
    (* While a turn runs, its sandbox is not suspended (the agent may be
       waiting for a permission). *)
    Sessions.begin_turn t.ctx.sessions s acks;
    let on_id id = Host_state.set t.ctx.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = Some (Yojson.Safe.to_string id); acks })) in
    (* How the turn went: the agent ended it (its stop reason), the prompt
       failed (an error it answered), or the agent went. *)
    let outcome =
      match Acp.prompt ~on_id s.link.acp ~session:s.sid text with
      | stop ->
          t.ctx.base.log (Printf.sprintf "%s: turn ended (%s)" (Id.to_string s.task) stop);
          `Ended
      | exception (Acp.Rpc_error { message; _ } as e) ->
          t.ctx.base.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) message);
          if Acp.is_gone e then `Gone else `Failed
      | exception (Eio.Cancel.Cancelled _ as e) ->
          ignore (Sessions.end_turn s);
          raise e
      | exception e ->
          t.ctx.base.log (Printf.sprintf "%s: prompt failed: %s" (Id.to_string s.task) (Printexc.to_string e));
          `Failed
    in
    (* The turn over: what it delivered is acknowledged at once (held if
       the agent went), before the steps after it, whose failure must not
       deliver it again. *)
    (match outcome with `Gone -> List.iter (hold t) acks | `Ended | `Failed -> ack t acks);
    (* Out of its turn only once that is recorded: an exception before
       (the acknowledgement itself) finds them in the turn, held. *)
    ignore (Sessions.end_turn s);
    Host_state.set t.ctx.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = None; acks = [] }));
    after_turn t s "saving the transcript" (fun () -> save_transcript t s);
    after_turn t s "exporting" (fun () -> (t.ctx.agents ()).after_turn s);
    (* The agent completing its task notifies nobody it would hear from:
       look after each turn. *)
    let finished =
      match Host_ctx.errors t.ctx.base "task" (C.task t.ctx.base.client t.ctx.base.project s.task) with
      | None -> false
      | Some v -> (
          match s.kind with
          | Own ->
              if v.effective_status = Eff.Done then begin
                after_turn t s "integrating" (fun () -> (t.ctx.agents ()).finished s v);
                true
              end
              else false
          (* A visit: done once what it owes is given (or no longer asked);
             else, after a turn the agent ended, one more prompt, then ended
             (the bound). A turn that failed, or whose agent went, is not
             the agent's: nothing is counted. Failed, the visit ends, and
             the follow loop starts it again; gone, it ends with its link. *)
          | Review | Answer -> (
              match (Visits.owed ~me:t.ctx.base.me s.kind v, outcome) with
              | None, _ -> true
              | Some o, `Ended -> (
                  match Visit_end.unfinished t.ctx.visit_end v o with
                  | `Prompt text ->
                      enqueue s { text; acks = []; close = false };
                      false
                  | `End -> true)
              (* Restarted by the follow loop: an answer's restarts are
                 capped (Visits.max_starts), a review's are not (hyvyfy85). *)
              | Some _, `Failed -> true
              | Some _, `Gone -> false))
    in
    if finished || List.exists (fun i -> i.close) items then begin
      forget_session t s;
      (* What was still queued will not be delivered: acknowledge it. *)
      let rest = drain [] in
      let acks = List.concat_map (fun i -> i.acks) rest in
      ack t acks;
      t.ctx.base.log (Printf.sprintf "%s: session closed" (Id.to_string s.task))
    end
    else loop ()
  in
  (* A turn an earlier run of the host started and did not see end: the
     agent is still in it. Nothing is prompted until it ends (its response
     comes, as stale) or the agent goes, or its owner (started with the
     host) gives up on it. *)
  match stale_turn t s.task with
  | None -> loop ()
  | Some ended ->
      t.ctx.base.log (Printf.sprintf "%s: waiting for the turn an earlier run started" (Id.to_string s.task));
      Sessions.begin_stale t.ctx.sessions s;
      Eio.Promise.await ended;
      end_stale t s.task;
      ignore (Sessions.end_turn s);
      Host_state.set t.ctx.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = None; acks = [] }));
      after_turn t s "saving the transcript" (fun () -> save_transcript t s);
      after_turn t s "exporting" (fun () -> (t.ctx.agents ()).after_turn s);
      let finished =
        match Host_ctx.errors t.ctx.base "task" (C.task t.ctx.base.client t.ctx.base.project s.task) with
        | Some v when v.effective_status = Eff.Done ->
            after_turn t s "integrating" (fun () -> (t.ctx.agents ()).finished s v);
            true
        | _ -> false
      in
      if finished then begin
        forget_session t s;
        t.ctx.base.log (Printf.sprintf "%s: session closed" (Id.to_string s.task))
      end
      else loop ()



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
let register ~kind ?tools t link task sid ~transcript =
  let s = Sessions.make_session ~task ~sid ~link ~kind ~tools ~transcript in
  Sessions.add t.ctx.sessions s;
  (* Recorded for a later run; a prompt in flight on this same session and
     channel stays recorded. *)
  let tools_name = Option.map fst tools in
  Host_state.set t.ctx.state task (function
    | Some a when a.channel = link.conn && a.session = sid -> Some { a with tools_name }
    | _ -> Some { channel = link.conn; session = sid; prompt = None; acks = []; permission = None; tools_name });
  (* The profile's model, if this session is on another. *)
  apply_model t s;
  (* Review feedback waiting for it (its sandbox was suspended). *)
  (match t.ctx.take_feedback task with Some text -> enqueue s { text; acks = []; close = false } | None -> ());
  (* A daemon: it waits for prompts forever, and must not keep the host's
     switch from finishing. *)
  Eio.Fiber.fork_daemon ~sw:t.ctx.sw (fun () ->
      (* A session's failure ends that session, not the host (84jyqfmf §2.7). *)
      (try run_session t s with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | e ->
          (* As when its agent goes: what was being delivered to it
             (queued, or in the turn that failed) is held, the session
             forgotten; the retry loop resumes the task with a new one. *)
          t.ctx.base.log (Printf.sprintf "%s: session failed: %s" (Id.to_string s.task) (Printexc.to_string e));
          abandon t s ~queued:[]);
      `Stop_daemon);
  s

(* A new session of [kind], with that kind's tools, registered: one step,
   so that kind and tools cannot disagree. *)
let open_and_register ~kind t link task ~cwd ~transcript =
  (* Refused before anything is opened with the agent (Sessions.add would
     refuse the registration after). *)
  if Sessions.mem t.ctx.sessions task then raise (Sessions.Already_registered task);
  Option.map
    (fun (sid, tools) -> register ~kind ?tools t link task sid ~transcript)
    (Session_open.open_session ~kind t.ctx.opening link task ~cwd)


(* ---------- The turns an earlier run left running ---------- *)

(* The turns an earlier run left running (its saved state): their
   responses will come to us, as stale ones (perhaps as soon as we
   attach). Each gets an owner, whether or not a session ever takes it:
   the turn ends by exactly one of its response (on_stale), its agent's
   channel ending (end_stale), or the owner's timer, whichever comes
   first. *)
let await_earlier_turns t ~timeout =
  let log = t.ctx.base.log in
  Host_state.iter t.ctx.state (fun task (a : Host_state.agent_state) ->
      Option.iter
        (fun prompt ->
          let p, u = Eio.Promise.create () in
          Hashtbl.replace t.stale prompt (task, p, u);
          List.iter (fun id -> Delivery.note_delivered t.ctx.delivery id task) a.acks;
          Eio.Fiber.fork_daemon ~sw:t.ctx.sw (fun () ->
              (* Guarded: whatever it raises ends this fiber, logged,
                 never the host. *)
              (try
                 (* Its workstream's link asked for, so that the relay can
                    deliver the response: through link_for, the same
                    running test as any attach (no sandbox that should
                    stay suspended is attached). *)
                 ignore ((t.ctx.agents ()).link_for task);
                 (match Eio.Time.with_timeout t.ctx.clock timeout (fun () -> Ok (Eio.Promise.await p)) with
                 | Ok () -> ()
                 | Error `Timeout ->
                     log (Printf.sprintf "%s: the turn an earlier run started did not end; given up" (Id.to_string task));
                     end_stale t task);
                 (* Its saved prompt cleared, unless a session took the
                    turn over (it clears it itself): a later run must not
                    await it again. *)
                 if not (Sessions.mem t.ctx.sessions task) then
                   Host_state.set t.ctx.state task
                     (Option.map (fun (a : Host_state.agent_state) -> { a with prompt = None; acks = [] }))
               with
              | Eio.Cancel.Cancelled _ as e -> raise e
              | e -> log (Printf.sprintf "%s: the earlier run's turn: %s" (Id.to_string task) (Printexc.to_string e)));
              `Stop_daemon))
        a.prompt)

(* The response to a turn an earlier run started, come as a stale one. *)
let on_stale t ~task id (msg : Yojson.Safe.t) =
  let log = t.ctx.base.log in
  match Hashtbl.find_opt t.stale (Yojson.Safe.to_string id) with
  | Some (_, p, u) ->
      let stop =
        match msg with
        | `Assoc l -> (
            match List.assoc_opt "result" l with
            | Some (`Assoc r) -> ( match List.assoc_opt "stopReason" r with Some (`String s) -> s | _ -> "?")
            | _ -> "failed")
        | _ -> "?"
      in
      log (Printf.sprintf "%s: the turn an earlier run started ended (%s)" (Id.to_string task) stop);
      settle_delivered t task ~ended:true;
      if not (Eio.Promise.is_resolved p) then Eio.Promise.resolve u ();
      Hashtbl.remove t.stale (Yojson.Safe.to_string id)
  | None -> log (Printf.sprintf "%s: response to unknown request %s" (Id.to_string task) (Yojson.Safe.to_string id))

(* A turn an earlier run left running in the workstream of [root], still
   awaited. *)
let stale_turn_in t ~root_of root =
  Hashtbl.fold (fun _ (task, p, _) acc -> acc || ((not (Eio.Promise.is_resolved p)) && Id.equal (root_of task) root)) t.stale false

let saved t task = Host_state.find t.ctx.state task
let saved_tasks t = Host_state.tasks t.ctx.state
