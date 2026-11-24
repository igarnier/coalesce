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
          (* The same request again (a relay resends the agent's unanswered
             requests to a new host): the question asked for it is still
             open, with the same choices; it is answered there, not asked
             twice. *)
          (* The same request again (same id, recorded when it was asked)? *)
          let resent =
            match Host_state.find t.state s.task with Some (a : Host_state.agent_state) -> a.permission = Some p.request_id | None -> false
          in
          let already_open =
            if not resent then None
            else
              match C.task t.client t.project s.task with
              | Ok v -> (
                  match v.task.waiting with
                  | Some w ->
                      (* Still asked of the sponsor: one asked of someone
                         else (a mention in the command, before commands
                         were fenced) is asked again, which replaces it. *)
                      let of_sponsor = match t.me.sponsor with Some sp -> Handle.Set.mem sp w.on | None -> true in
                      (* And the host's own (marked), not one its agent
                         asked with the same choices. *)
                      let marked () =
                        match C.log t.client t.project (Entry.Task s.task) with
                        | Ok l -> List.exists (fun (l : Entry.logged) -> Entry.Key.equal l.key w.entry && l.entry.via_host) l
                        | Error _ -> false
                      in
                      if Handle.equal w.by t.me.handle && w.turn = Task.On && w.choices = choices && of_sponsor && marked ()
                      then Some w.entry
                      else None
                  | None -> None)
              | Error _ -> None
          in
          (* Or it was already answered, before this host got the request
             again: the latest such question of ours, closed by a choice. *)
          let answered_before =
            if already_open <> None || not resent then None
            else
              match C.entries t.client t.project (Entry.Task s.task) with
              | Error _ -> None
              | Ok entries -> (
                  let rec after_ours = function
                    | [] -> None
                    | (e : Entry.t) :: rest ->
                        if e.kind = Question && Handle.equal e.author t.me.handle && e.via_host && e.choices = choices then
                          match after_ours rest with Some _ as later -> later | None -> Some rest
                        else after_ours rest
                  in
                  match after_ours entries with
                  | None -> None
                  | Some later ->
                      (* Answers to it: until another question is asked. *)
                      let rec until_question = function
                        | (e : Entry.t) :: rest when e.kind <> Question -> e :: until_question rest
                        | _ -> []
                      in
                      let later = until_question later in
                      let norm x = String.lowercase_ascii (String.trim x) in
                      List.find_map
                        (fun (e : Entry.t) ->
                          if (not (Handle.equal e.author t.me.handle)) && e.kind = Message
                             && List.exists (fun c -> norm c = norm e.body) choices
                          then Some e.body
                          else None)
                        later)
          in
          match answered_before with
          | Some answer ->
              Sessions.clear_permission s;
              t.log (Printf.sprintf "%s: permission already answered: %s" (Id.to_string s.task) answer);
              let norm x = String.lowercase_ascii (String.trim x) in
              (match List.find_opt (fun (l, _) -> norm l = norm answer) labels with
              | Some ((_, o) : string * Acp.option_) -> Some o.option_id
              | None -> reject ())
          | None ->
          Host_state.set t.state s.task (Option.map (fun (a : Host_state.agent_state) -> { a with permission = Some p.request_id }));
          (* Its question, by its entry: the one open, or the one posted. *)
          let asked =
            match already_open with
            | Some key -> Ok (Some key)
            | None -> Result.map (fun (r : C.posted) -> r.entry) (C.As_host.post ~choices t.poster t.project (Entry.Task s.task) Question body)
          in
          match asked with
          | Error e ->
              Sessions.clear_permission s;
              t.log (Format.asprintf "permission question: %a" C.pp_error e);
              reject ()
          | Ok None ->
              Sessions.clear_permission s;
              t.log (Printf.sprintf "%s: permission question: posted, but its entry is unknown" (Id.to_string s.task));
              reject ()
          | Ok (Some question) -> (
              t.log
                (Printf.sprintf "%s: permission %s: %s" (Id.to_string s.task)
                   (if already_open <> None then "still asked" else "asked") p.title);
              match Eio.Promise.await promise with
              | None -> None
              (* Only a reply to that very question, the host's own, answers
                 it (ymjr1x7s): one to another question (one its agent
                 asked, swapped in) rejects the permission, said in a note,
                 which closes the permission's question if still open. *)
              | Some r when not (Sessions.answers ~question r) ->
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
              | Some { body = answer; closed; _ } -> (
                  let norm x = String.lowercase_ascii (String.trim x) in
                  match List.find_opt (fun (l, _) -> norm l = norm answer) labels with
                  | Some (_, o) ->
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
                      reject ()))))

