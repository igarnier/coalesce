(* The agent's permission requests (SPEC §10.4, Permissions): the host's
   own tools allowed, then the policy; asked as a question on the task,
   once (a request the relay resends finds its question open, or already
   answered), the answer matched back to an option. *)

open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

type policy = [ `Auto | `Ask | `Allow | `Deny ]

let policy_of_string = function "ask" -> `Ask | "allow" -> `Allow | "deny" -> `Deny | _ -> `Auto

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
let own_tool (tools : (string * Coalesce_mcp.Mcp.t) option) (p : Acp.permission) =
  p.tool_kind = "other"
  &&
  match tools with
  | None -> false
  | Some (server, m) ->
      let prefix = "mcp__" ^ server ^ "__" in
      String.starts_with ~prefix p.title
      &&
      let name = String.sub p.title (String.length prefix) (String.length p.title - String.length prefix) in
      List.exists (fun (tl : Coalesce_mcp.Mcp.tool) -> tl.name = name) m.tools

(* ---------- Which question a reply answers (ymjr1x7s) ---------- *)

let reply_in log ~author ~closed =
  let _, reply =
    List.fold_left
      (fun (question, reply) (l : Entry.logged) ->
        let reply =
          if Handle.to_string l.entry.author = author then
            Some { Sessions.author = l.entry.author; body = l.entry.body; closed; question }
          else reply
        in
        ((if l.entry.kind = Question then Some l else question), reply))
      (None, None) log
  in
  reply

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
  let pick kinds = List.find_map (fun (o : Acp.option_) -> if List.mem o.kind kinds then Some o.option_id else None) p.options in
  let reject () = pick [ "reject_once"; "reject_always" ] in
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
  (* Only a title that could name one of ours waits for its session. *)
  let own =
    p.tool_kind = "other"
    && String.starts_with ~prefix:"mcp__coalesce_" p.title
    && own_tool (Option.bind (session 60) (fun (s : Sessions.session) -> s.tools)) p
  in
  if own then pick [ "allow_once"; "allow_always" ]
  else
  let policy =
    match t.policy () with
    | (`Allow | `Deny | `Ask) as p -> p
    | `Auto -> (
        (* In a sandbox with an allow-list, the agent's work stays there
           until the host exports it: no approval (SPEC §10.4). *)
        match session 60 with
        | Some s when s.link.confined ->
            t.log (Printf.sprintf "%s: allowed (sandbox with an allow-list): %s" (Id.to_string s.task) p.title);
            `Allow
        | _ -> `Ask)
  in
  match policy with
  | `Allow -> pick [ "allow_once"; "allow_always" ]
  | `Deny -> reject ()
  | `Ask -> (
      match session 60 with
      | None -> reject ()
      | Some s ->
          Sessions.permission_lock s @@ fun () -> (
          (* Each option as a valid choice (§5.1: one line, at most 100
             bytes, distinct); the answer is matched back through [labels]. *)
          let labels = Host_text.choice_labels p.options in
          let choices = List.map fst labels in
          let long = List.filter (fun ((l, o) : string * Acp.option_) -> l <> o.name) labels in
          let body =
            Printf.sprintf "The agent asks permission to run:\n\n%s\n\nAnswer with one of the choices (anything else rejects).%s"
              (* The full command when the request has it (Claude's title
                 is a summary, cut short for long commands), in a fenced
                 block: rendered as code, and its "@..." are not mentions
                 (which would address the question to them). *)
              (Host_text.code_block (Option.value p.command ~default:p.title))
              (String.concat ""
                 (List.map (fun ((l, o) : string * Acp.option_) -> Printf.sprintf "\n\n%s: %s" l o.name) long))
          in
          let promise = Sessions.await_permission t.sessions s in
          let norm x = String.lowercase_ascii (String.trim x) in
          let decide (r : Sessions.reply) ~closed =
            match List.find_opt (fun (l, _) -> norm l = norm r.body) labels with
            | Some ((_, o) : string * Acp.option_) ->
                (* A choice: that closed the question. *)
                t.log (Printf.sprintf "%s: permission answered: %s" (Id.to_string s.task) o.name);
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
                match C.As_host.post ~choices t.poster t.project (Entry.Task s.task) Question body with
                | Error e -> Error (Format.asprintf "%a" C.pp_error e)
                | Ok (r : C.posted) -> (
                    (* Whom it was put to: the waiting, read once, if it
                       names that very entry (its agent cannot have
                       replaced it: the server's rule, SPEC §5.1). *)
                    match C.task t.client t.project s.task with
                    | Ok { task = { waiting = Some w; _ }; _ } when Entry.Key.equal w.entry r.entry ->
                        (* Saved only now: its id, its question, whom it asks. *)
                        Host_state.set t.state s.task
                          (Option.map (fun (a : Host_state.agent_state) ->
                               { a with permission = Some { request = p.request_id; question = r.entry; asked = w.on } }));
                        Ok (r.entry, w.on)
                    | _ -> Error "posted, but the task's question is not it any more (answered or replaced at once)"))
          in
          match asked with
          | Error e ->
              Sessions.clear_permission s;
              t.log (Printf.sprintf "%s: permission question: %s" (Id.to_string s.task) e);
              reject ()
          | Ok (question, asked) -> (
              Sessions.permission_asked s asked;
              t.log
                (Printf.sprintf "%s: permission %s: %s" (Id.to_string s.task)
                   (match st with `Open _ -> "still asked" | `Ask -> "asked") p.title);
              match Eio.Promise.await promise with
              | None -> None
              (* Only a reply to that very question, the host's own, answers
                 it (ymjr1x7s): one to another question (one its agent
                 asked, swapped in) rejects the permission, said in a note,
                 which closes the permission's question if still open. *)
              | Some r when not (answers ~question ~asked r) ->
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
              | Some r -> decide r ~closed:r.closed))))

