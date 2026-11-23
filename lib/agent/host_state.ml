(* The agent host's state across its runs, per task (SPEC §10.4, Sessions in
   sandboxes): the session its agent holds, a prompt in flight and what it
   delivers, the permission question last asked, the tools' server's name.
   Kept in a file with sandboxes; in memory only otherwise. *)

open Coalesce_core

(* Per task. [prompt]: the id (JSON text) of the session/prompt
   in flight. *)
type agent_state = {
  channel : string;
  session : string;
  prompt : string option;
  acks : string list;  (** the notifications the prompt in flight delivers *)
  permission : string option;
      (** the request id of the permission question last asked: a request
          with this id is the same one, sent again *)
  tools_name : string option;
      (** the name the session knows the coalesce tools' server by
          ([session_tools]): a session still live in its agent after a
          restart of the host keeps it *)
}

type t = { file : string option; tbl : (Id.t, agent_state) Hashtbl.t; log : string -> unit }

let load file =
  let tbl = Hashtbl.create 8 in
  (match Yojson.Safe.from_file file with
  | `Assoc tasks ->
      List.iter
        (fun (id, v) ->
          let str k = match v with `Assoc l -> ( match List.assoc_opt k l with Some (`String s) -> Some s | _ -> None) | _ -> None in
          match (Id.of_string id, str "channel", str "session") with
          | Ok id, Some channel, Some session ->
              let acks =
                match v with
                | `Assoc l -> (
                    match List.assoc_opt "acks" l with
                    | Some (`List a) -> List.filter_map (function `String s -> Some s | _ -> None) a
                    | _ -> [])
                | _ -> []
              in
              Hashtbl.replace tbl id { channel; session; prompt = str "prompt"; acks; permission = str "permission"; tools_name = str "tools_name" }
          | _ -> ())
        tasks
  | _ -> ()
  | exception (Sys_error _ | Yojson.Json_error _) -> ());
  tbl

let create ~file ~log = { file; tbl = (match file with Some f -> load f | None -> Hashtbl.create 8); log }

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
                   ([ ("channel", `String a.channel); ("session", `String a.session) ]
                   @ (match a.prompt with Some p -> [ ("prompt", `String p) ] | None -> [])
                   @ (if a.acks = [] then [] else [ ("acks", `List (List.map (fun x -> `String x) a.acks)) ])
                   @ (match a.permission with Some p -> [ ("permission", `String p) ] | None -> [])
                   @ match a.tools_name with Some n -> [ ("tools_name", `String n) ] | None -> []) )
               :: acc)
             t.tbl [])
      in
      let tmp = file ^ ".tmp" in
      try
        (try Sys.mkdir (Filename.dirname file) 0o700 with Sys_error _ -> ());
        Yojson.Safe.to_file tmp json;
        Sys.rename tmp file
      with Sys_error e -> t.log ("saving the host's state: " ^ e))

let find t task = Hashtbl.find_opt t.tbl task

let set t task f =
  if t.file <> None then begin
    (match f (Hashtbl.find_opt t.tbl task) with
    | Some a -> Hashtbl.replace t.tbl task a
    | None -> Hashtbl.remove t.tbl task);
    save t
  end

let iter t f = Hashtbl.iter f t.tbl
let tasks t = Hashtbl.fold (fun id _ acc -> id :: acc) t.tbl []
