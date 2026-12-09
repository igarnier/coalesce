(* The agent host's state across its runs, per task (SPEC §10.4, Sessions in
   sandboxes): the session its agent holds, a prompt in flight and what it
   delivers, the permission question last asked, the tools' server's name.
   Kept in a file with sandboxes; not kept otherwise. *)

open Coalesce_core

(* Per task. [prompt]: the id (JSON text) of the session/prompt
   in flight. *)
(** A permission question asked: its request's id (a request with this id
    is the same one, sent again), its entry, and whom it was put to.
    Written only once the post has returned and the task's waiting names
    that entry. *)
type permission = { request : string; question : Entry.Key.t; asked : Handle.Set.t }

type agent_state = {
  channel : string;
  session : string;
  prompt : string option;
  acks : string list;  (** the notifications the prompt in flight delivers *)
  permission : permission option;  (** the permission question last asked *)
  tools_name : string option;
      (** the name the session knows the coalesce tools' server by
          (the session's [tools]): a session still live in its agent after a
          restart of the host keeps it *)
  prompted : bool;
      (** [false]: this host has no evidence that the session received its
          first prompt (e9qa1d9t); a resume then sends it its first prompt,
          not "continue". Written [false] when the session is opened,
          before the board records it, so that a stop anywhere between its
          opening and its first prompt leaves [false]; [true] at the first
          evidence the agent took a prompt: an update of its own work
          ({!took_kind}) while a prompt is in flight, or the prompt's
          response with a stop reason. Not on the request's sending alone:
          a prompt lost with its agent would leave a session told to
          continue without its protocol, the worse failure; the cost is a
          first prompt sent twice to an agent that took it and died before
          showing it. *)
}

type t = {
  file : string option;
  tbl : (Id.t, agent_state) Hashtbl.t;
  log : string -> unit;
  read : bool;
  recorded : (Id.t * string, unit) Hashtbl.t;  (** the tasks' sessions recorded in this run, also once dropped *)
}

(* The saved permission. An earlier form (the request id alone, saved
   before the question was posted; or without whom it was asked) is none:
   the request is asked anew. *)
let permission v =
  match v with
  | `Assoc l -> (
      match List.assoc_opt "permission" l with
      | Some (`Assoc p) -> (
          match (List.assoc_opt "request" p, List.assoc_opt "question" p, List.assoc_opt "asked" p) with
          | Some (`String request), Some (`String q), Some (`List hs) -> (
              let asked = List.filter_map (function `String h -> Result.to_option (Handle.of_string h) | _ -> None) hs in
              match Entry.Key.of_string q with
              | Ok question when asked <> [] -> Some { request; question; asked = Handle.Set.of_list asked }
              | _ -> None)
          | _ -> None)
      | _ -> None)
  | _ -> None

let load file =
  let tbl = Hashtbl.create 8 in
  let read = ref false in
  (match Yojson.Safe.from_file file with
  | `Assoc tasks ->
      List.iter
        (fun (id, v) ->
          let str k = match v with `Assoc l -> ( match List.assoc_opt k l with Some (`String s) -> Some s | _ -> None) | _ -> None in
          let prompted = match v with `Assoc l -> ( match List.assoc_opt "prompted" l with Some (`Bool b) -> Some b | _ -> None) | _ -> None in
          match (Id.of_string id, str "channel", str "session", prompted) with
          | Ok id, Some channel, Some session, Some prompted ->
              let acks =
                match v with
                | `Assoc l -> (
                    match List.assoc_opt "acks" l with
                    | Some (`List a) -> List.filter_map (function `String s -> Some s | _ -> None) a
                    | _ -> [])
                | _ -> []
              in
              Hashtbl.replace tbl id { channel; session; prompt = str "prompt"; acks; permission = permission v; tools_name = str "tools_name"; prompted }
          | _ -> ())
        tasks;
      read := true
  | _ -> ()
  | exception (Sys_error _ | Yojson.Json_error _) -> ());
  (tbl, !read)

let create ~file ~log =
  let tbl, read = match file with Some f -> load f | None -> (Hashtbl.create 8, true) in
  { file; tbl; log; read; recorded = Hashtbl.create 8 }

let read t = t.read

let save t =
  match t.file with
  | None -> ()
  | Some file -> (
      let json =
        `Assoc
          (Hashtbl.fold
             (fun id a acc ->
               ( Id.to_string id,
                 `Assoc
                   ([ ("channel", `String a.channel); ("session", `String a.session); ("prompted", `Bool a.prompted) ]
                   @ (match a.prompt with Some p -> [ ("prompt", `String p) ] | None -> [])
                   @ (if a.acks = [] then [] else [ ("acks", `List (List.map (fun x -> `String x) a.acks)) ])
                   @ (match a.permission with
                     | Some p ->
                         [
                           ( "permission",
                             `Assoc
                               [
                                 ("request", `String p.request);
                                 ("question", `String (Entry.Key.to_string p.question));
                                 ("asked", `List (List.map (fun h -> `String (Handle.to_string h)) (Handle.Set.elements p.asked)));
                               ] );
                         ]
                     | None -> [])
                   @ match a.tools_name with Some n -> [ ("tools_name", `String n) ] | None -> []) )
               :: acc)
             t.tbl [])
      in
      let tmp = file ^ ".tmp" in
      try
        (match Coalesce_fsutil.Dirs.make (Filename.dirname file) with Ok () -> () | Error e -> raise (Sys_error e));
        Yojson.Safe.to_file tmp json;
        Sys.rename tmp file
      with Sys_error e -> t.log ("saving the host's state: " ^ e))

let find t task = Hashtbl.find_opt t.tbl task
let dropped t task ~session = t.file <> None && (t.read || Hashtbl.mem t.recorded (task, session))

let set t task f =
  if t.file <> None then begin
    (match f (Hashtbl.find_opt t.tbl task) with
    | Some a ->
        Hashtbl.replace t.recorded (task, a.session) ();
        Hashtbl.replace t.tbl task a
    | None -> Hashtbl.remove t.tbl task);
    save t
  end

let opened t task ~channel ~session =
  set t task (fun _ -> Some { channel; session; prompt = None; acks = []; permission = None; tools_name = None; prompted = false })

let drop_kept t id =
  match find t id with
  | Some { prompt = None; _ } -> set t id (fun _ -> None)
  | Some { prompt = Some _; _ } | None -> ()

let prompt_taken t task ~session =
  match find t task with
  | Some a when a.session = session && not a.prompted -> set t task (fun _ -> Some { a with prompted = true })
  | _ -> ()

let took_kind = function "agent_message_chunk" | "agent_thought_chunk" | "tool_call" | "tool_call_update" | "plan" -> true | _ -> false

let iter t f = Hashtbl.iter f t.tbl
let tasks t = Hashtbl.fold (fun id _ acc -> id :: acc) t.tbl []
