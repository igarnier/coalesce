(* The agent's permission requests (SPEC §10.4, Permissions): the host's
   own tools allowed, then the policy; asked as a question on the task,
   once (a request the relay resends finds its question open, or already
   answered), the answer matched back to an option. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type policy = Ceiling.policy

type t = {
  client : C.t;
  poster : C.As_host.t;  (** the host's own entry writes, marked as its (SPEC §5.1) *)
  project : string;
  me : Principal.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  sessions : Sessions.t;
  state : Host_state.t;
  policy : unit -> policy;  (** the policy now (the profile can change it) *)
  log : string -> unit;
}

(** A permission request from the session [sid] (SPEC §10.4): with [`Ask],
    a question on its task whose choices are the request's options, asked
    of the sponsor; the answer, matched to an option by name, goes back to
    the agent. Any other answer rejects. *)
let own_tool (rule : Sessions.own_tools) (tools : (string * Coalesce_mcp.Mcp.t) option) (p : Acp.permission) =
  match tools with
  | None -> false
  | Some (server, m) -> (
      (* [s] is exactly [prefix] then the name of a tool of ours. *)
      let names ~prefix s =
        String.starts_with ~prefix s
        &&
        let name = String.sub s (String.length prefix) (String.length s - String.length prefix) in
        List.exists (fun (tl : Coalesce_mcp.Mcp.tool) -> tl.name = name) (Coalesce_mcp.Mcp.tools m)
      in
      match rule with
      | By_title -> p.tool_kind = Acp.Tool_kind.Other && names ~prefix:("mcp__" ^ server ^ "__") p.title
      | By_start -> (
          match p.start with
          | Some { kind = Some k; effect_kind = Some "tool"; tool_name = Some name } ->
              Acp.Tool_kind.of_string k = Other && names ~prefix:("mcp_" ^ server ^ ".") name
          | Some _ | None -> false))

(* ---------- The question's end (5cwtj0p0) ---------- *)

let intro = "The agent asks permission to run:"

(* In fenced blocks: rendered as code, and their "@..." are not mentions
   (which would address the question to them). *)
let shown (w : Tool_calls.what) =
  let block = Host_text.code_block in
  let by_id said call = if call = "" then said else said ^ " Its tool call:\n\n" ^ block (Log_text.shown call) in
  match w with
  | Command s | Title s -> block s
  | Input { title = None; input } -> block input
  | Input { title = Some title; input } -> block title ^ "\n\nIts input:\n\n" ^ block input
  | Input_too_long { title } -> block title ^ "\n\nIts input is too long to show."
  | Too_long { call } -> by_id "(Too long to show.)" call
  | Not_said { call } -> by_id "(It did not say what.)" call

let is_ours ~me (e : Entry.t) =
  e.kind = Question && e.via_host && Handle.equal e.author me && e.choices <> [] && String.starts_with ~prefix:intro e.body

let close_if_ours (base : Host_ctx.t) ~sessions task ~why =
  let what = Id.to_string task ^ ": closing a permission question" in
  Sessions.with_question_lock sessions task @@ fun () ->
  match Host_ctx.errors base what (C.task base.client base.project task) with
  | Some { task = { waiting = Some w; _ }; _ } when Sessions.may_await sessions ~task w.entry ->
      base.log (Printf.sprintf "%s: a permission question a session awaits: left open" (Id.to_string task))
  | Some { task = { waiting = Some w; _ }; _ } -> (
      match Host_ctx.errors base what (C.log base.client base.project (Entry.Task task)) with
      | Some log
        when List.exists (fun (l : Entry.logged) -> Entry.Key.equal l.key w.entry && is_ours ~me:base.me l.entry) log -> (
          match
            C.As_host.post ~resolve:true base.poster base.project (Entry.Task task) Note
              (Printf.sprintf "Permission cancelled: %s. The agent was answered cancelled; if it still needs it, it asks again." why)
          with
          | Ok _ -> base.log (Printf.sprintf "%s: permission question closed: %s" (Id.to_string task) why)
          | Error e -> base.log (Format.asprintf "%s: %a" what C.pp_error e))
      | _ -> ())
  | _ -> ()

(* Ended for good while its question was being posted: the end may have
   found none to close (its entry not known then: awaited); this closes it
   (5cwtj0p0). Both read the board, so whichever comes second finds it
   closed: one note. Never under the question lock: close_if_ours takes
   it. *)
let close_if_ended base ~sessions task promise =
  match Eio.Promise.peek promise with
  | Some (Sessions.Ended { final = true }) -> close_if_ours base ~sessions task ~why:"its session ended while it was being asked"
  | _ -> ()

(* ---------- Which question a reply answers (ymjr1x7s) ---------- *)

let reply_in log ~entry ~closed =
  let rec go question = function
    | [] -> None
    | (l : Entry.logged) :: _ when Entry.Key.equal l.key entry ->
        Some { Sessions.author = l.entry.author; body = l.entry.body; closed; question }
    | l :: rest -> go (if l.entry.kind = Question then Some l else question) rest
  in
  go None log

let answer_after log ~question ~asked =
  let rec from = function
    | [] -> None
    | (l : Entry.logged) :: rest when Entry.Key.equal l.key question ->
        let rec first = function
          | [] -> None
          | (e : Entry.logged) :: _ when e.entry.kind = Question -> None
          | (e : Entry.logged) :: _ when Handle.Set.mem e.entry.author asked ->
              Some { Sessions.author = e.entry.author; body = e.entry.body; closed = true; question = Some l }
          | _ :: rest -> first rest
        in
        first rest
    | _ :: rest -> from rest
  in
  from log

let answers ~question ~asked (r : Sessions.reply) =
  Handle.Set.mem r.author asked
  && match r.question with Some q -> Entry.Key.equal q.key question && q.entry.via_host | None -> false

let ask ?task t ~conn ~sid (p : Acp.permission) =
  let pick kinds = Option.map (fun (o : Acp.option_) -> o.option_id) (Acp.pick p kinds) in
  let reject () = pick [ Acp.Option_kind.Reject_once; Reject_always ] in
  (* The coalesce tools enforce their own rules (scope): always allowed.
     Recognised by what the adapter reports, not by text the agent writes
     (84jyqfmf §2.2): an MCP tool's call is of kind "other" and titled by
     its name, exactly "mcp__<server>__<tool>" for a tool of the server the
     host declared to the session the request comes from, <server> being
     the name it gave that session (its [tools]: no server from the
     agent's own configuration can have it).
     A shell command (kind "execute") is titled by the command itself: a
     prefix would let "mcp__coalesce__x; anything" through. (The one other
     "other" titled from its input, a question to the user, gains nothing
     by matching.) *)
  (* A request the relay replays as soon as a new host attaches comes
     before the session is registered again: give it a moment. *)
  let rec session n =
    match (Sessions.find_sid t.sessions ~conn ~sid, task) with
    | Some s, _ -> Some s
    | None, Some _ when n > 0 ->
        Eio.Time.sleep t.clock 0.5;
        session (n - 1)
    | None, _ -> None
  in
  (* Looked for once: with no session (an earlier run's turn on a task done
     or in review), the agent waits for it once, then is refused. *)
  let session = lazy (session 60) in
  (* Only a request that could name one of ours, by either rule, waits for
     its session, whose agent says which rule is its. *)
  let could =
    (p.tool_kind = Acp.Tool_kind.Other && String.starts_with ~prefix:"mcp__coalesce_" p.title)
    || match p.start with Some { tool_name = Some n; _ } -> String.starts_with ~prefix:"mcp_coalesce" n | _ -> false
  in
  let own =
    could
    && match Lazy.force session with Some (s : Sessions.session) -> own_tool s.link.own_tools s.tools p | None -> false
  in
  if own then pick [ Acp.Option_kind.Allow_once; Allow_always ]
  else
  let policy =
    match (t.policy () :> Coalesce_api.V1.Profile.policy) with
    | (`Allow | `Deny | `Ask) as p -> p
    | `Auto -> (
        (* In a sandbox with an allow-list, the agent's work stays there
           until the host exports it: no approval (SPEC §10.4). *)
        match Lazy.force session with
        | Some s when s.link.confined ->
            t.log (Printf.sprintf "%s: allowed (sandbox with an allow-list): %s" (Id.to_string s.task) (Log_text.shown (Tool_calls.brief p.what)));
            `Allow
        | _ -> `Ask)
  in
  match policy with
  | `Allow -> pick [ Acp.Option_kind.Allow_once; Allow_always ]
  | `Deny -> reject ()
  | `Ask -> (
      match Lazy.force session with
      | None -> reject ()
      | Some s ->
          Sessions.permission_lock s @@ fun () -> (
          (* Each option as a valid choice (§5.1: one line, at most 100
             bytes, distinct); the answer is matched back through [labels]. *)
          let labels = Host_text.choice_labels p.options in
          let choices = List.map fst labels in
          let long = List.filter (fun ((l, o) : string * Acp.option_) -> l <> o.name) labels in
          let body =
            Printf.sprintf "%s\n\n%s\n\nAnswer with one of the choices (anything else rejects).%s" intro
              (shown p.what)
              (String.concat ""
                 (List.map (fun ((l, o) : string * Acp.option_) -> Printf.sprintf "\n\n%s: %s" l o.name) long))
          in
          let promise = Sessions.await_permission t.sessions s in
          (* Every pending ends: resolved, or cleared here whatever ends the
             ask (an exception, a cancellation), so that no question stays
             "awaited" ([Sessions.may_await]) for ever. Under the session's
             permission lock: no newer pending of it to clear. *)
          Fun.protect ~finally:(fun () -> Sessions.clear_permission s) @@ fun () ->
          let norm x = String.lowercase_ascii (String.trim x) in
          let decide (r : Sessions.reply) ~closed =
            match List.find_opt (fun (l, _) -> norm l = norm r.body) labels with
            | Some ((_, o) : string * Acp.option_) ->
                (* A choice: that closed the question. *)
                t.log (Printf.sprintf "%s: permission answered: %s" (Id.to_string s.task) (Log_text.shown o.name));
                Some o.option_id
            | None ->
                (* Any other reply rejects, and the host, which asked,
                   closes the question (§5.1), unless the reply did. *)
                (match
                   C.As_host.post ~resolve:(not closed) t.poster t.project (Entry.Task s.task) Note
                     "Permission rejected: the reply was not one of the choices."
                 with
                | Ok _ -> ()
                | Error e -> t.log (Format.asprintf "closing the permission question: %a" C.pp_error e));
                reject ()
          in
          (* The same request again (a relay resends the agent's unanswered
             requests to a new host)? Its question is the entry saved with
             its id, once posted: still open, answered there; or answered
             since. Never another question that looks like it. *)
          let earlier =
            match Host_state.find t.state s.task with
            | Some { permission = Some saved; _ } when saved.request = p.request_id -> Some saved
            | _ -> None
          in
          let earlier_state =
            match earlier with
            | None -> `Ask
            | Some saved -> (
                let { Host_state.question; asked; _ } = saved in
                match (C.task t.client t.project s.task, C.log t.client t.project (Entry.Task s.task)) with
                | Ok v, _ when Option.fold ~none:false ~some:(fun (w : Task.waiting) -> Entry.Key.equal w.entry question) v.task.waiting ->
                    `Open (Ok (question, asked))
                | _, Ok log -> (
                    match answer_after log ~question ~asked with
                    | Some r when answers ~question ~asked r -> `Answered r
                    | _ -> `Ask)
                | _ -> `Ask)
          in
          match earlier_state with
          | `Answered r ->
              Sessions.clear_permission s;
              t.log (Printf.sprintf "%s: permission already answered: %s" (Id.to_string s.task) r.body);
              decide r ~closed:true
          | (`Open _ | `Ask) as st -> (
          let asked =
            match st with
            | `Open q -> q
            | `Ask -> (
                (* Under the task's question lock until its entry is on the
                   pending: no closing resolves it meanwhile (5cwtj0p0). *)
                Sessions.with_question_lock t.sessions s.task @@ fun () ->
                match C.As_host.post ~choices t.poster t.project (Entry.Task s.task) Question body with
                | Error e -> Error (Format.asprintf "%a" C.pp_error e)
                | Ok { entry; asks = Some asked; _ } ->
                    (* Its entry and whom it asks, as the post returns them
                       (the waiting it opened, in the same commit): known
                       now, before anything else. *)
                    Sessions.permission_asked s ~question:entry asked;
                    Host_state.set t.state s.task
                      (Option.map (fun (a : Host_state.agent_state) ->
                           { a with permission = Some { request = p.request_id; question = entry; asked } }));
                    Ok (entry, asked)
                | Ok { asks = None; _ } -> Error "posted, but it opened no question")
          in
          match asked with
          | Error e ->
              Sessions.clear_permission s;
              t.log (Printf.sprintf "%s: permission question: %s" (Id.to_string s.task) e);
              reject ()
          | Ok (question, asked) -> (
              Sessions.permission_asked s ~question asked;
              (* (Again for a question still open from an earlier run.) *)
              t.log
                (Printf.sprintf "%s: permission %s: %s" (Id.to_string s.task)
                   (match st with `Open _ -> "still asked" | `Ask -> "asked")
                   (Log_text.shown (Tool_calls.brief p.what)));
              (* Outside the question lock (released with the post above):
                 close_if_ours takes it. *)
              close_if_ended
                { client = t.client; poster = t.poster; project = t.project; me = t.me.handle; log = t.log }
                ~sessions:t.sessions s.task promise;
              match Eio.Promise.await promise with
              | Ended _ -> None
              (* Only a reply to that very question, the host's own, answers
                 it (ymjr1x7s): one to another question (one its agent
                 asked, swapped in) rejects the permission, said in a note,
                 which closes the permission's question if still open. *)
              | Replied r when not (answers ~question ~asked r) ->
                  t.log (Printf.sprintf "%s: a reply to another question than the permission's: rejected" (Id.to_string s.task));
                  let still_open =
                    match C.task t.client t.project s.task with
                    | Ok v -> ( match v.task.waiting with Some w -> Entry.Key.equal w.entry question | None -> false)
                    | Error _ -> false
                  in
                  (match
                     C.As_host.post ~resolve:still_open t.poster t.project (Entry.Task s.task) Note
                       "Permission rejected: the reply answered another question than the permission's."
                   with
                  | Ok _ -> ()
                  | Error e -> t.log (Format.asprintf "rejecting the permission: %a" C.pp_error e));
                  reject ()
              | Replied r -> decide r ~closed:r.closed))))

