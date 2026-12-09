(* The agent host's sessions (SPEC §10.4): one per task at most, each on a
   link to an agent; the registry only (who is registered, lookups). What
   runs them is the host's. *)

open Coalesce_core

type lead = Not_led | Led of { fresh : bool }
type item = { text : Shown.t; acks : string list; feedback : Shown.t option; close : bool; lead : lead }

let item ?(acks = []) ?feedback ?(close = false) ?(lead = Not_led) text = { text; acks; feedback; close; lead }

(** How a link ended, as far as its agent goes: it exited; it is there no
    more without having said so (another runs in its place, its sandbox was
    removed); or only the link is known to be over, and the agent may still
    run, in its turn (fgrk1yre). *)
type ending = Exited | Gone | Lost

(* A connection to an agent process: the one local agent (shared by every
   session), or a task's agent in its sandbox (one per task). *)
type own_tools = By_title | By_start

type link = {
  conn : string;
      (** identifies the connection: the relay's channel, or a random id for
          a local agent; in the idempotency keys of tool calls (§9.2) *)
  acp : Acp.t;
  load_session : bool;  (** the agent supports session/load *)
  resume_session : bool;  (** the agent supports session/resume (preferred: no replay) *)
  mcp_mode : [ `Acp | `Http of string | `None ];
      (** how sessions reach the coalesce tools: MCP over ACP, HTTP at this
          base URL, or not at all *)
  mutable alive : bool;
  ended : ending Eio.Promise.t;  (** once not [alive], how it ended; never for a local agent's, which ends with the host *)
  ended_as : ending Eio.Promise.u;
  root : Id.t option;  (** with sandboxes: the workstream root whose sandbox this is *)
  confined : bool;
  own_tools : own_tools;
      (** in a sandbox whose egress is an allow-list (abscind's
          "allowlist"): nothing leaves it but through the host, so its tool
          calls need no approval under [`Auto] *)
}

(** A session on one of its own tasks; reviewing someone else's (SPEC
    §10.4, Reviews: the review tools); or answering a question asked of it
    on someone else's (Questions on others' tasks: read and post only). *)
(** A session's coalesce tools: their server, with the name the session
    knows it by. *)
type tools = string * Coalesce_mcp.Mcp.t

type kind = Own | Review | Answer

let mode_of_kind : kind -> Coalesce_mcp.Tools.mode = function Own -> `Own | Review -> `Review | Answer -> `Answer

(** Where a session's agent is: between turns; in a turn this host started,
    delivering those items ([taken]: whether the agent took it, settled
    once); in a turn left running, started by an earlier run of the host or
    on an earlier link (its response comes as stale). *)
type turn = Idle | In_turn of { items : item list; taken : bool Eio.Promise.u } | Stale

(** A reply to a permission question: its body, whether it closed the
    question, and the question it answers (the latest asked before it in
    the log; [None] if none). *)
type reply = { author : Handle.t; body : string; closed : bool; question : Entry.logged option }

(* What the agent says grows a transcript without end; only its last
   [max] is ever saved, so no more is kept (hyvyfy85): trimmed once it
   doubles, from a character's start, marked as cut. Abstract, so that
   nothing appends around the bound. *)
module Transcript = struct
  type t = Buffer.t

  let max = 256 * 1024

  let create text =
    let b = Buffer.create 4096 in
    Buffer.add_string b text;
    b

  let contents = Buffer.contents

  let add b text =
    Buffer.add_string b text;
    let n = Buffer.length b in
    if n > 2 * max then begin
      let rec start i = if i < n && Char.code (Buffer.nth b i) land 0xC0 = 0x80 then start (i + 1) else i in
      let from = start (n - max + 4) in
      let keep = Buffer.sub b from (n - from) in
      Buffer.clear b;
      Buffer.add_string b "…\n";
      Buffer.add_string b keep
    end
end

(** How a permission's wait ends: a reply, or the end of the wait without
    one. [final]: the request cannot come back (the session ended for
    good: stopped, failed, its agent exited, SPEC §10.4 Permissions), so
    the host closes the question; otherwise (the link lost, the relay may
    resend it to the next host) the question stays open. *)
type answer = Replied of reply | Ended of { final : bool }

(** A permission question's answer, awaited: the resolver, and the
    question (its entry) and whom it was put to, once posted (the promise
    is made before, so that no early answer is missed). *)
type pending = { answer : answer Eio.Promise.u; mutable question : Entry.Key.t option; mutable asked : Handle.Set.t option }

type session = {
  task : Id.t;
  sid : string;
  link : link;
  kind : kind;
  round : int option;
  tools : tools option;
      (** the name its coalesce tools' server was given for it, and that
          server (84jyqfmf §2.2); none without MCP *)
  queue : item Eio.Stream.t;
  transcript : Transcript.t;
  mutable turn : turn;
  asking : Eio.Mutex.t;  (** one permission question at a time (it holds one open question): a
      second request waits for the first (84jyqfmf §2.3) *)
  mutable pending : pending option;  (** the permission question waiting for its answer *)
      (** changed only by the transitions below (a turn's notifications,
          until acknowledged, are held if the session fails: 84jyqfmf §2.7) *)
}

type t = {
  by_task : (Id.t, session) Hashtbl.t;
  by_sid : (string, session) Hashtbl.t;
  question_locks : (Id.t, Eio.Mutex.t) Hashtbl.t;
  opening : (Id.t, bool ref) Hashtbl.t;  (** the tasks a session is being opened on; whether another fiber asked meanwhile *)
  log : string -> unit;
}

let create ~log = { by_task = Hashtbl.create 8; by_sid = Hashtbl.create 8; question_locks = Hashtbl.create 8; opening = Hashtbl.create 8; log }

(* Read-only use: it guards no data here, so an exception must not poison
   it. *)
let with_question_lock t task f =
  let m =
    match Hashtbl.find_opt t.question_locks task with
    | Some m -> m
    | None ->
        let m = Eio.Mutex.create () in
        Hashtbl.replace t.question_locks task m;
        m
  in
  Eio.Mutex.use_ro m f

let being_opened t task = Hashtbl.mem t.opening task

let ask_opening t task =
  match Hashtbl.find_opt t.opening task with
  | Some asked ->
      let first = not !asked in
      asked := true;
      (* Said once an opening: one that hangs is asked again at each retry. *)
      if first then t.log (Printf.sprintf "%s: its session is being opened: the rest later" (Id.to_string task))
  | None -> ()

let one_opening t task f =
  if being_opened t task then invalid_arg "Sessions.one_opening: being opened";
  let asked = ref false in
  Hashtbl.replace t.opening task asked;
  let r = Fun.protect ~finally:(fun () -> Hashtbl.remove t.opening task) f in
  (r, !asked)

let sid_key conn sid = conn ^ "\n" ^ sid

let make_link ~conn ~acp ~load_session ~resume_session ~mcp_mode ~root ~confined ~own_tools =
  let ended, ended_as = Eio.Promise.create () in
  { conn; acp; load_session; resume_session; mcp_mode; alive = true; ended; ended_as; root; confined; own_tools }

let link_gone l how =
  l.alive <- false;
  ignore (Eio.Promise.try_resolve l.ended_as how)

let make_session ?round ~task ~sid ~link ~kind ~tools ~transcript () =
  { task; sid; link; kind; round; tools; queue = Eio.Stream.create max_int; transcript = Transcript.create transcript; turn = Idle; asking = Eio.Mutex.create (); pending = None }

(* The transitions of [turn], each checked from the state it starts from:
   said in the log when it is not the expected one (a convention broken). *)
let begin_turn t s items =
  (match s.turn with Idle -> () | _ -> t.log (Printf.sprintf "%s: a turn begun while not idle" (Id.to_string s.task)));
  let known, taken = Eio.Promise.create () in
  s.turn <- In_turn { items; taken };
  known

let settle s v = match s.turn with In_turn { taken; _ } -> ignore (Eio.Promise.try_resolve taken v) | Idle | Stale -> ()
let took s = settle s true
let not_taken s = settle s false

let begin_stale t s =
  (match s.turn with Idle -> () | _ -> t.log (Printf.sprintf "%s: a turn left running while not idle" (Id.to_string s.task)));
  s.turn <- Stale

let leave_turn t s =
  (match s.turn with In_turn _ -> () | _ -> t.log (Printf.sprintf "%s: a turn left running while in none" (Id.to_string s.task)));
  not_taken s;
  let items = match s.turn with In_turn { items; _ } -> items | Idle | Stale -> [] in
  s.turn <- Stale;
  items

let end_turn s =
  let items = match s.turn with In_turn { items; _ } -> items | Idle | Stale -> [] in
  s.turn <- Idle;
  items

let in_turn s = s.turn <> Idle

(* Its permission question: one at a time ([permission_lock], read-only
   use: it guards no data, so an exception must not poison it), its answer
   awaited through [pending]. *)
let permission_lock s f = Eio.Mutex.use_ro s.asking f

let await_permission t s =
  (match s.pending with
  | Some _ -> t.log (Printf.sprintf "%s: a permission question while one waits" (Id.to_string s.task))
  | None -> ());
  let p, u = Eio.Promise.create () in
  s.pending <- Some { answer = u; question = None; asked = None };
  p

let permission_asked s ~question asked =
  Option.iter
    (fun p ->
      p.question <- Some question;
      p.asked <- Some asked)
    s.pending

let resolve_permission s answer =
  match (s.pending, answer) with
  (* A reply by someone the question was not put to: not its answer. *)
  | Some { asked = Some a; _ }, Replied r when not (Handle.Set.mem r.author a) -> false
  | Some p, _ ->
      s.pending <- None;
      Eio.Promise.resolve p.answer answer;
      true
  | None, _ -> false

let clear_permission s = s.pending <- None

let awaiting_permission s = Option.is_some s.pending

exception Already_registered of Id.t

let add t s =
  (* One session per task: the invariant the others rest on (two fibers on
     one task, and a notification acknowledged or held once is gone),
     enforced here rather than by each caller's check. *)
  (match Hashtbl.find_opt t.by_task s.task with
  | Some old when old != s ->
      t.log (Printf.sprintf "%s: a second session (%s) refused: %s is registered" (Id.to_string s.task) s.sid old.sid);
      raise (Already_registered s.task)
  | _ -> ());
  Hashtbl.replace t.by_task s.task s;
  Hashtbl.replace t.by_sid (sid_key s.link.conn s.sid) s

let remove t s =
  (match Hashtbl.find_opt t.by_sid (sid_key s.link.conn s.sid) with
  | Some x when x == s -> Hashtbl.remove t.by_sid (sid_key s.link.conn s.sid)
  | _ -> ());
  match Hashtbl.find_opt t.by_task s.task with
  | Some x when x == s ->
      Hashtbl.remove t.by_task s.task;
      true
  | Some _ ->
      t.log (Printf.sprintf "%s: session %s forgotten, but another is registered: kept" (Id.to_string s.task) s.sid);
      false
  | None -> false

let find t task = Hashtbl.find_opt t.by_task task

let may_await t ~task key =
  match find t task with
  | Some { pending = Some { question = Some q; _ }; _ } -> Entry.Key.equal q key
  | Some { pending = Some { question = None; _ }; _ } -> true
  | _ -> false
let mem t task = Hashtbl.mem t.by_task task
let find_sid t ~conn ~sid = Hashtbl.find_opt t.by_sid (sid_key conn sid)
let to_list t = Hashtbl.fold (fun _ s acc -> s :: acc) t.by_task []
let iter t f = List.iter f (to_list t)
let exists t f = List.exists f (to_list t)
