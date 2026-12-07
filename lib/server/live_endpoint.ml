(* GET /api/v1/events (SPEC §6.3, §9.2): the caller's live updates, as
   server-sent events. The response body is a flow whose reads block until
   there is something to send: events from Live_hub that concern the
   caller, or a keep-alive comment when nothing was sent for [keepalive]
   seconds. A client that disconnects is noticed when a write fails (at the
   latest at the second keep-alive); the connection's fiber then ends, and
   the hub holds nothing for it. *)

open Coalesce_core
open Coalesce_store
open Coalesce_api
open V1

let path = [ "api"; "v1"; "events" ]
let default_keepalive = Coalesce_api.V1.Live.keepalive

(* A source whose [next] blocks and returns a non-empty string, or raises
   End_of_file to end the body. *)
module Blocking_source = struct
  type t = { next : unit -> string; mutable pending : string; mutable offset : int }

  let single_read t dst =
    if t.offset >= String.length t.pending then begin
      t.pending <- t.next ();
      t.offset <- 0
    end;
    let len = min (Cstruct.length dst) (String.length t.pending - t.offset) in
    Cstruct.blit_from_string t.pending t.offset dst 0 len;
    t.offset <- t.offset + len;
    len

  let read_methods = []
end

let source next : Eio.Flow.source_ty Eio.Resource.t =
  Eio.Resource.T ({ Blocking_source.next; pending = ""; offset = 0 }, Eio.Flow.Pi.source (module Blocking_source))

let headers =
  [ ("content-type", "text/event-stream"); ("cache-control", "no-cache"); ("x-accel-buffering", "no") ]

let encode e = Sse.encode (Live.to_sse e)

(* Open a stream for [req], or fail with an API error. [on_close] registers
   a function to run when the connection ends. *)
let open_stream ~clock ~keepalive ~on_close (app : Server_state.t) (req : Api_http.request) =
  let caller = Auth.authenticate app req in
  let filter =
    Option.map
      (fun s -> List.filter (( <> ) "") (String.split_on_char ',' s))
      (Api_http.query req "project")
  in
  let wanted pid = match filter with None -> true | Some l -> List.mem pid l in
  (* Check the filter, and pick up pushed commits so the heads are current. *)
  let projects =
    match filter with
    | Some l -> List.sort_uniq compare l
    | None ->
        List.filter_map
          (fun (p : Registry.project) ->
            if Caller.role_in caller app.registry p <> None then Some p.id else None)
          app.registry.projects
  in
  List.iter (fun pid -> ignore (Auth.project_for app caller pid ~required:Role.Viewer)) projects;
  (* From here on nothing yields: an event published before the cursor is
     reflected in the heads and the inbox read below, a later one is
     streamed. *)
  let hub = app.live in
  let cursor = ref (Live_hub.cursor hub) in
  let hello =
    Live.Hello
      (List.filter_map
         (fun pid -> Option.map (fun s -> { Live.project = pid; revision = ((Store.snapshot s).commit :> string) }) (Stores.find app.stores pid))
         projects)
  in
  let unread =
    List.filter
      (fun (n : Notification.t) -> wanted n.project && Caller.sees_project caller n.project)
      (Notifier.list app.notifier (Caller.handle caller))
  in
  let initial = hello :: List.map (fun n -> Live.Notification n) unread in
  let first = ref (Some (String.concat "" (List.map encode initial))) in
  Live_hub.stream_opened hub;
  on_close (fun () -> Live_hub.stream_closed hub);
  let now () = Eio.Time.now clock in
  let deadline = ref (now () +. keepalive) in
  let sent s =
    deadline := now () +. keepalive;
    s
  in
  (* The caller as of now: a revoked token or a disabled principal ends the
     stream, and a changed role applies to the next events. *)
  let current_caller () = match Auth.authenticate app req with p -> Some p | exception Api_http.Fail _ -> None in
  let render (caller : Caller.t) = function
    | Live_hub.Revision r ->
        let member =
          match Registry.find_project app.registry r.project with
          | Some p -> Caller.role_in caller app.registry p <> None
          | None -> false
        in
        if member && wanted r.project then Some (encode (Revision r)) else None
    | Notification (h, n) ->
        if Handle.equal h (Caller.handle caller) && wanted n.project && Caller.sees_project caller n.project then
          Some (encode (Notification n))
        else None
  in
  let rec next () =
    match !first with
    | Some s ->
        first := None;
        sent s
    | None -> (
        match (Live_hub.read hub ~from:!cursor, current_caller ()) with
        | `Lost, _ | _, None -> raise End_of_file
        | `Events (events, c), Some caller -> (
            cursor := c;
            match String.concat "" (List.filter_map (render caller) events) with
            | "" ->
                let remaining = !deadline -. now () in
                if remaining <= 0. then sent (Sse.comment "keep-alive")
                else begin
                  ignore
                    (Eio.Time.with_timeout clock remaining (fun () ->
                         Live_hub.await hub ~from:!cursor;
                         Ok ()));
                  next ()
                end
            | s -> sent s))
  in
  source next

(** [Some] response when [req] is for this endpoint: a stream, or an error. *)
let handle ~clock ?(keepalive = default_keepalive) ~on_close app (req : Api_http.request) =
  match (req.meth, req.path) with
  | `GET, p when p = path -> (
      match open_stream ~clock ~keepalive ~on_close app req with
      | s -> Some (`Stream (headers, s))
      | exception Api_http.Fail e -> Some (`Response (Api_http.error_response e))
      | exception (Store.Invalid_store msg | Failure msg) ->
          Some (`Response (Api_http.error_response (Api_error.make 500 "internal" msg)))
      | exception (Git.Error _ as e) ->
          Some (`Response (Api_http.error_response (Api_error.make 500 "internal" (Printexc.to_string e)))))
  | _ -> None
