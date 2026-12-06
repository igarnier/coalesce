(* What the agent host does with one notification (SPEC §10.4): the
   facts it is decided on, gathered here (the table's lookups among them:
   a session on the task or above, an earlier run's session owning it, an
   answer owed), Dispatch.decide's action, and that action carried out
   through Starts and Runner. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client
open Sessions

type ctx = {
  base : Host_ctx.t;
  runner : Runner.t;
  starts : Starts.t;
  sessions : Sessions.t;  (** the registry, read (Runner registers) *)
  delivery : Delivery.t;  (** the notifications' bookkeeping (answers noted here) *)
}

type t = ctx

let create ctx = ctx

(* A task through the client, for the pure rules (Owed). *)
let lookup t id = Host_ctx.task t.base id

(* The latest entry by [author] on [task], to quote in the prompt. *)
let latest_entry t task author =
  match Host_ctx.errors t.base "entries" (C.entries t.base.client t.base.project (Entry.Task task)) with
  | Some l -> List.find_opt (fun (e : Entry.t) -> Handle.to_string e.author = author) (List.rev l)
  | None -> None

let describe t n = Host_text.describe ~latest_entry:(latest_entry t) n

(* [author]'s latest entry on [task], as a reply to a permission question:
   with the question it answers, the latest asked before it (by its entry
   in the log). *)
let permission_reply t task author ~closed =
  Option.bind (Host_ctx.errors t.base "entries" (C.log t.base.client t.base.project (Entry.Task task))) (fun l ->
      Permissions.reply_in l ~author ~closed)



let resumable t task = Owed.recorded_session ~me:t.base.me (lookup t) task

(* The session working on [task] or on one of its ancestors (agents create
   subtasks below their task). *)
let rec session_for t task =
  match Sessions.find t.sessions task with
  | Some s -> Some s
  | None -> (
      match Host_ctx.errors t.base "task" (C.task t.base.client t.base.project task) with
      | Some { task = { parent = Some p; _ }; _ } -> session_for t p
      | _ -> None)

(* Whether this principal owes an answer on [task] (Owed.owes_answer, the
   reconciler's rule too). *)
let owes_answer t task =
  match lookup t task with Some v -> Owed.owes_answer ~review_runs:(Starts.review_runs t.starts) ~me:t.base.me (lookup t) v | None -> false

let resolve_pending t task answer =
  match Sessions.find t.sessions task with
  | Some s ->
      (* No reply read (no author, the log unread): the wait ends, not for
         good (as before 5cwtj0p0: the question stays open). *)
      let answer = match answer with Some r -> Sessions.Replied r | None -> Ended { final = false } in
      if not (Sessions.resolve_permission s answer) then
        t.base.log (Id.to_string task ^ ": a reply by someone the permission was not asked of, or none waiting: not its answer")
  | None -> ()

(* ---------- Notifications ---------- *)

(* The unknown kinds already said (once per host). *)
let unknown_kinds : (string, unit) Hashtbl.t = Hashtbl.create 4

let handle t (n : Notification.t) =
  let field k = List.assoc_opt k n.fields in
  let task = Option.bind (field "task") (fun s -> Result.to_option (Id.of_string s)) in
  let acks = [ n.id ] in
  (let open Event.Name in
   match (n.kind, task) with
   | Known (Replied | Closed), Some id -> Delivery.note_answer t.delivery n id
   | ( Known
         ( Replied | Closed | Message_posted | Mentioned | Asked | Task_edited | Prereq_done | Prereq_cancelled
         | Prereq_reopened | Task_ready | Task_done | Task_cancelled | Owner_changed | Review_task_changed | Review_requested ),
       _ ) ->
       ()
   (* A newer server's kind: said once; decide tells it to a session with
      the context, if any. *)
   | Unknown k, _ ->
       if not (Hashtbl.mem unknown_kinds k) then begin
         Hashtbl.replace unknown_kinds k ();
         t.base.log ("a notification of a kind this host does not know (" ^ k ^ "): told to a session with the context, if any, else acknowledged")
       end);
  match task with
  | None -> Runner.ack t.runner acks
  | Some id -> (
      let own = Sessions.find t.sessions id in
      let above = lazy (session_for t id) in
      let resumed = lazy (resumable t id) in
      let author = field "author" in
      let facts : Dispatch.facts =
        {
          kind = n.kind;
          task;
          author;
          owner = field "owner";
          me = Handle.to_string t.base.me;
          is_answer = Delivery.is_answer t.delivery n id;
          awaiting_permission = (match own with Some s -> Sessions.awaiting_permission s | None -> false);
          answered = (match author with Some a -> Delivery.answered t.delivery id a | None -> false);
          has_session = own <> None;
          session_for = lazy (Option.is_some (Lazy.force above));
          resumable = lazy (Option.is_some (Lazy.force resumed));
          owes_answer = lazy (owes_answer t id);
        }
      in
      (* Over, or another's, with no session: the state kept for its resume
         (its agent went in a turn, zjpf72g9) is for nothing. Not one whose
         turn an earlier run started, not registered again yet. *)
      (match n.kind with
      | Known (Task_done | Task_cancelled) when own = None -> Runner.drop_kept t.runner id
      | Known Owner_changed when own = None && facts.owner <> Some facts.me -> Runner.drop_kept t.runner id
      | _ -> ());
      match Dispatch.decide facts with
      | Ack -> Runner.ack t.runner acks
      | Answer_permission ->
          (* The answer to a permission question: back to the agent, not
             as a prompt. *)
          let reply = Option.bind author (fun a -> permission_reply t id a ~closed:(n.kind = Known Closed)) in
          Option.iter (Delivery.note_answered t.delivery id) author;
          resolve_pending t id reply;
          Runner.ack t.runner acks
      | Ack_answered ->
          Option.iter (fun a -> ignore (Delivery.take_answered t.delivery id a)) author;
          Runner.ack t.runner acks
      | Start_review -> Starts.start_review_session t.starts id ~acks
      | Start_if_ready -> (
          match Host_ctx.errors t.base "task" (C.task t.base.client t.base.project id) with
          | Some v when Task_view.is_ready v.readiness || (Task.status v.task) = Task.In_progress -> Starts.start_session t.starts id ~acks
          | _ ->
              (* Blocked (or not a leaf): task_ready will start it. *)
              Runner.ack t.runner acks)
      | Start -> Starts.start_session t.starts id ~acks
      | Stop reason -> (
          match own with Some s -> Starts.stop_session t.starts s ~reason ~acks | None -> Runner.ack t.runner acks)
      | Tell -> (
          match Lazy.force above with
          | Some s -> Runner.enqueue s (Sessions.item ~acks (describe t n))
          | None -> Runner.ack t.runner acks)
      | Resume -> (
          (* No live session (the host restarted): resume the one that owns
             this task, and deliver it there. *)
          match Lazy.force resumed with
          | Some v -> ignore (Starts.resume_session t.starts v ~prompt:(Some (describe t n)) ~acks)
          | None -> Runner.ack t.runner acks)
      | Start_answer -> Starts.start_answer_session t.starts id ~acks)


(* Handling one notification, guarded (84jyqfmf §2.7): an exception is
   logged and the notification held, to be handled again; after three
   failures it is acknowledged (and said so), rather than failing for
   ever, or stopping the host, and on its restart again. [fatal]: those
   that stop the host. *)
let guarded t ~fatal (n : Notification.t) = Delivery.guarded t.delivery ~fatal (handle t) n
