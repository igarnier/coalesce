(* A principal's inbox in API v1 (SPEC §6, §9.2): its notifications
   (long-polled), acknowledging them, and the agent hosts' presence. *)

open Coalesce_core
open Coalesce_api
open V1
open Api_http
open Server_state

let handle t (req : request) (caller : Caller.t) rest =
  match (req.meth, rest) with
  | `GET, [ "inbox" ] ->
      let project = query req "project" in
      let wait =
        match query req "wait" with
        | None -> 0.
        | Some s -> (
            match float_of_string_opt s with
            | Some w when w >= 0. -> Float.min w 300.
            | _ -> fail (Api_error.bad_request ~field:"wait" "wait must be a number of seconds"))
      in
      let deadline = Unix.gettimeofday () +. wait in
      let rec loop () =
        let l = Notifier.list ?project t.notifier (Caller.handle caller) in
        let remaining = deadline -. Unix.gettimeofday () in
        if l <> [] || remaining <= 0. then l
        else begin
          t.timeout remaining (fun () -> Eio.Condition.await_no_mutex (Notifier.changed t.notifier));
          loop ()
        end
      in
      json (J.list Notification.to_json (loop ()))
  | `POST, [ "inbox"; "ack" ] ->
      let which =
        decode_body req (fun j ->
            if J.default "all" J.get_bool false j then `All else `Ids (J.list_field "ids" J.get_string j))
      in
      json (J.obj J.[ "acked" @: int (Notifier.ack t.notifier (Caller.handle caller) which) ])
  | `GET, [ "presence" ] ->
      let now = Unix.gettimeofday () in
      json
        (J.list Presence.to_json
           (List.map
              (fun (handle, (l : Lease.lease)) ->
                let online = Lease.online l ~now in
                { Presence.handle; online; host = l.host; since = l.since; last_seen = l.renewed; offers = (if online then l.offers else None) })
              (List.sort (fun (a, _) (b, _) -> Handle.compare a b) (Lease.bindings t.leases))))
  | _ -> error_response (Api_error.not_found "no such endpoint")
