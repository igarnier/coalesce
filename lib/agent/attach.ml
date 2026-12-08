(* The attach transport (abscind relay mode, A2): JSON-RPC messages with a
   relay-mode sandbox's agent, through the control plane's
   GET /v1/sandboxes/ID/attach WebSocket. SPEC §10.4.

   Frames from the relay: {"hello": {"channel", "lastHostSeq"}} first, then
   {"seq", "msg"} numbered within the channel, {"ack": n} (it has our
   frames up to n, and keeps them: 9kp0ym67), and {"exit": {"status"}}
   when the agent has exited (then the connection closes). Frames to it:
   {"seq", "msg"} numbered within our epoch, and {"ack": n}. Each attach
   takes its own epoch, higher than any earlier one (Epoch): the relay
   then numbers our frames from 1 again, so nothing of an earlier
   attach's numbering is carried, nor any gap left in it.

   The connection is reopened when it drops, with the same epoch and
   [after]/[channel], so that only what we have not seen is replayed;
   frames the relay already has (its hello says up to which) are not sent
   again. A message seen once is not delivered twice: the relay sends the
   agent's unanswered requests again on every attach, with their seq. *)

type json = Yojson.Safe.t

type ending =
  | Exited of Exit_status.t option  (** The agent exited, with how ([None]: not said): one type with a record's exitStatus *)
  | Gone of string
      (** The agent is there no more, without its exit: another runs in its
          place (a new channel), or its sandbox is not there: which. *)
  | Lost of string  (** Refused, unreachable, or closed by this host: why. The agent may still run. *)

type config = {
  base : Uri.t;  (** The control plane: http or https (see attach.mli). *)
  token : string;
  sandbox : string;  (** Its id or key. *)
  epoch : Epoch.t;  (** This attach's, higher than any earlier one's. *)
}

(* The run's state for one sandbox (SPEC §10.4, Attach): where we are in
   the relay's channel, across the attaches of a host's run, so that a
   later attach resumes like a reattach (with [after]/[channel]) and is
   not replayed what an earlier one received. Our own frames' numbering
   is not in it: each attach's epoch restarts it. One live attach at a
   time: [taken] holds its ticket. *)
type state = {
  mutable channel : string option;  (** The relay's channel, once a hello named it. *)
  mutable last_seq : int;
      (** The highest seq received on [channel], by any attach: where the
          next one resumes ([after]). Not what an attach drops as seen:
          the relay sends the agent's unanswered requests again on every
          attach, with their seq, even below [after], and a later attach
          (another client) must have them; see [seen]. *)
  mutable taken : int option;  (** The live attach's ticket. *)
  mutable tickets : int;
}

module State = struct
  type t = state

  let create () = { channel = None; last_seq = 0; taken = None; tickets = 0 }
end

type t = {
  config : config;
  connect : unit -> (Websocket.t * (unit -> unit), int * string) result;
      (** A WebSocket, and how to release its connection. *)
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  log : string -> unit;
  patience : float;
  steady : float;
      (** how long a connection must last after its hello to count as one
          (no backoff after it) *)
  hello_timeout : float;  (** how long the relay has to say hello once upgraded *)
  send_lock : Eio.Mutex.t;
  mutable ws : Websocket.t option;
  mutable release : unit -> unit;
      (** the current connection's release: [finish] calls it too, so that
          a close from this side does not wait on the peer *)
  state : state;
  ticket : int;  (** This attach's, in [state.taken] while it lives. *)
  mutable greeted : bool;  (** A hello came on this attach. *)
  mutable connection : int;  (** The connections whose hello was taken, counted. *)
  mutable seen : int;
      (** The highest seq this attach delivered: a frame at or below it,
          sent again on a reconnect, is not delivered twice. This relies
          on the relay sending each connection's frames in ascending seq
          order, its replay (the agent's unanswered requests merged with
          what follows [after]) before anything new: abscind's does
          (agent/libs/relay/relay.ml, Relay.attach: the replay sorted by
          seq, each once; relay.mli's [attach]). A request sent after a
          higher seq would be dropped as seen. *)
  mutable host_seq : int;  (** Within this attach's epoch. *)
  unconfirmed : (int * string) Queue.t;  (** Our frames, until a hello or an ack confirms them. *)
  mutable unconfirmed_bytes : int;  (** of the frames in [unconfirmed] *)
  mutable left_at_hello : int;
      (** the bytes of the frames in [unconfirmed] that were already there
          at the last hello: [unconfirmed_bytes - left_at_hello] is what was
          sent since and is still unconfirmed. The queue is in order, so an
          ack prunes those first (by subtraction, never below 0). *)
  max_unconfirmed : int;
  mutable confirmed : int;  (** the highest of our seqs confirmed in this attach, by a hello or an ack *)
  mutable confirming : bool;
      (** the connection was dropped to have [unconfirmed] confirmed; the
          next hello, or an ack before it, must confirm some of it *)
  mutable progressed : bool;  (** something was confirmed since [confirming] was set *)
  mutable odd_ack_said : bool;  (** an ack out of range said, once a connection *)
  incoming : (json option * int * int) Eio.Stream.t;  (** with each message's size, in bytes, and its seq *)
  mutable reading : int;  (** the seq of the message the reader took last *)
  mutable handled : int;  (** of the last one it has finished with *)
  mutable queued : int;  (** bytes of the messages in [incoming] *)
  max_queued : int;
  room : Eio.Condition.t;  (** [queued] went down *)
  ending : ending Eio.Promise.t * ending Eio.Promise.u;
}

let member = Coalesce_api.J.field

let resource t =
  (* A key holds "/": one path segment, as %2F. *)
  let segment = String.concat "%2F" (String.split_on_char '/' (Uri.pct_encode ~component:`Path t.config.sandbox)) in
  let path = Printf.sprintf "/v1/sandboxes/%s/attach" segment in
  let query =
    ("epoch", [ Epoch.to_string t.config.epoch ])
    :: (match t.state.channel with
       | Some c -> [ ("after", [ string_of_int t.state.last_seq ]); ("channel", [ c ]) ]
       | None -> [])
  in
  path ^ "?" ^ Uri.encoded_of_query query

let ending t = fst t.ending
let channel t = t.state.channel
let epoch t = t.config.epoch
let received t = t.seen
let handled t = t.handled
let connection t = if t.ws = None || Eio.Promise.is_resolved (fst t.ending) then None else Some t.connection

(* The sandbox's state left for the next attach; only by this one, if it
   still holds it. *)
let release_state t = if t.state.taken = Some t.ticket then t.state.taken <- None

(* Ended: the state is left at once (the next attach may take it while
   this one's pump winds down), and no frame received from now on moves
   it. Our frames still unconfirmed are dropped, on purpose: the requests
   among them failed for their callers when the link ended, and must not
   reach the agent later; an answer to one of the agent's requests among
   them is given again by the next link, since the relay sends the
   agent's unanswered requests again on every attach. The next attach's
   epoch is higher, so their seqs leave no gap in its numbering. The
   agent's messages this attach received and acknowledged but its reader
   had not taken are dropped too: they are behind [after] for the next
   attach, which is right for the answers and updates of the closed link,
   and the agent's unanswered requests among them come again anyway. *)
let finish t e =
  if not (Eio.Promise.is_resolved (fst t.ending)) then (
    Eio.Promise.resolve (snd t.ending) e;
    release_state t;
    Eio.Stream.add t.incoming (None, 0, 0);
    Option.iter (fun ws -> Websocket.close ws) t.ws;
    t.ws <- None;
    (* The connection itself, at once: a peer that ignores the close frame
       would otherwise keep the pump reading, and the connection open. *)
    let release = t.release in
    t.release <- ignore;
    release ())

(** End the channel from this side (an attach given up): the socket
    closed, no reattaching (each attempt first checks {!ending}), {!ending}
    resolved and {!receive} told. *)
let close t = finish t (Lost "closed by this host")

(* Send [frame] if connected; it stays in [unconfirmed] either way when it
   is one of ours ([seq]). A write that fails, or passes its deadline (a
   relay that stops reading), leaves the socket broken (Websocket): the
   connection is dropped, the pump's read ends, and the attach reattaches
   and sends again what the hello does not confirm (3ezk3hn1). *)
let write t frame =
  match t.ws with
  | Some ws -> (
      try Websocket.send_text ws frame with
      | Eio.Cancel.Cancelled _ as e -> raise e
      | _ ->
          t.log "attach: send failed; dropping the connection to attach again";
          t.ws <- None;
          let release = t.release in
          t.release <- ignore;
          release ())
  | None -> ()

(* The lock of our frames' order: unprotected ([use_ro], which unlocks on
   an exception without poisoning), so that a stop ends a send blocked on
   the relay (3ezk3hn1); a cancelled send leaves its socket broken, and
   [unconfirmed] keeps the frame for the reattach. *)
let sending t f = Eio.Mutex.use_ro t.send_lock f

(* Bytes of our frames sent since the last hello, unconfirmed, at most
   (nyr516cx): the relay acknowledges none of them but in a hello, which
   comes only on a (re)attach. Past it, the attach reattaches to have them
   confirmed. One frame is far below it: the largest the host sends holds
   a file of at most 1 MiB (the tools' artifact bound) against 16 MiB;
   raise one, look at the other. *)
let default_max_unconfirmed = 16 * 1024 * 1024

(* Past this, whatever the relay's progress, the attach ends (9kp0ym67):
   a relay confirming a frame per reattach would otherwise let the queue
   grow by the bound each cycle. *)
let ceiling t = 4 * t.max_unconfirmed

(** Send one message to the agent. *)
let send t (msg : json) =
  sending t (fun () ->
      (* Ended: nothing is queued any more (the ceiling bounds nothing
         after the end otherwise). *)
      if Eio.Promise.is_resolved (fst t.ending) then ()
      else begin
      t.host_seq <- t.host_seq + 1;
      let frame = Yojson.Safe.to_string (`Assoc [ ("seq", `Int t.host_seq); ("msg", msg) ]) in
      Queue.push (t.host_seq, frame) t.unconfirmed;
      t.unconfirmed_bytes <- t.unconfirmed_bytes + String.length frame;
      write t frame;
      (* Past the bound since the last hello: the connection dropped on
         purpose (once, until the next hello), so that the reattach's
         hello confirms what the relay has. Nothing is lost: what it does
         not confirm is sent again, and what it sent us after our last
         read is replayed, by [after], as after any drop. *)
      (* Past the ceiling, connected or not (frames queue while the link
         reconnects): the end, by the one path. *)
      if t.unconfirmed_bytes > ceiling t then
        finish t (Lost (Printf.sprintf "the relay confirms too little: %d bytes unconfirmed" t.unconfirmed_bytes))
      else if (not t.confirming) && t.ws <> None && t.unconfirmed_bytes - t.left_at_hello > t.max_unconfirmed then (
        t.log (Printf.sprintf "attach: %d bytes unconfirmed; reattaching to have them confirmed" t.unconfirmed_bytes);
        t.confirming <- true;
        t.progressed <- false;
        t.release ())
      end)

(* Our frames confirmed up to [n] (by a hello's lastHostSeq or an ack),
   under [sending]: [`Pruned k] with the frames pruned; [`Duplicate] at
   the highest confirmed already (silent); [`Below] under it, a relay
   naming as missing frames it had confirmed; [`Beyond] above our own
   highest seq. Nothing pruned but for [`Pruned]. *)
let confirm t n =
  if n = t.confirmed then `Duplicate
  else if n < t.confirmed then `Below
  else if n > t.host_seq then `Beyond
  else begin
    let k = ref 0 and bytes = ref 0 in
    while (match Queue.peek_opt t.unconfirmed with Some (s, _) -> s <= n | None -> false) do
      let _, frame = Queue.pop t.unconfirmed in
      bytes := !bytes + String.length frame;
      incr k
    done;
    t.unconfirmed_bytes <- t.unconfirmed_bytes - !bytes;
    t.left_at_hello <- max 0 (t.left_at_hello - !bytes);
    t.confirmed <- n;
    if !k > 0 && t.confirming then t.progressed <- true;
    `Pruned !k
  end

(** The next message from the agent; [None] once the channel has ended
    (see {!ending}). *)
let receive t =
  t.handled <- t.reading;
  let m, n, seq = Eio.Stream.take t.incoming in
  t.reading <- max t.reading seq;
  t.queued <- t.queued - n;
  Eio.Condition.broadcast t.room;
  (* The end, for every later receive too (one None is queued at the end):
     put back, so a second receive does not block for ever. *)
  if m = None then Eio.Stream.add t.incoming (None, 0, 0);
  m

(* Bytes of the agent's messages held for the reader at most (hyvyfy85):
   past it, the pump waits, reading nothing more from the relay, which
   keeps what it has not had acknowledged. One message is always let in,
   whatever its size. *)
let default_max_queued = 64 * 1024 * 1024

let enqueue t m n ~seq =
  while t.queued > 0 && t.queued + n > t.max_queued do
    Eio.Condition.await_no_mutex t.room
  done;
  t.queued <- t.queued + n;
  Eio.Stream.add t.incoming (Some m, n, seq)

(* The hello: the relay has our frames up to [last_host]; send the rest
   again, in order, before anything new. *)
(* [`New_channel] when the relay now speaks for another agent process:
   the sessions this link held are gone with the earlier one. *)
(* This attach's first hello: another channel than the state's (another
   agent process, as after a sandbox made again) is followed from its
   start, and the attach goes on (it has no sessions yet). *)
let handle_hello t ws hello =
  let first = not t.greeted in
  t.greeted <- true;
  match member "channel" hello with
  | Some (`String c) when (not first) && t.state.channel <> Some c -> `New_channel
  | ch ->
  (match ch with
  | Some (`String c) when t.state.channel <> Some c ->
      if t.state.channel <> None then t.log (Printf.sprintf "attach: a new channel (%s): the agent's frames followed from its start" c);
      t.state.channel <- Some c;
      t.state.last_seq <- 0
  | _ -> ());
  let last_host = match member "lastHostSeq" hello with Some (`Int n) -> n | _ -> 0 in
  t.odd_ack_said <- false;
  sending t (fun () ->
      match confirm t last_host with
      (* Outside what can be: under what it had confirmed (an ack promises
         the relay keeps them, SPEC §10.4), those frames are gone from
         here; above our highest seq, it would drop ours as seen. Either
         way requests among them would wait for ever: the attach ends. *)
      | `Below -> `Regressed (Printf.sprintf "the relay's hello names %d, below the %d it had confirmed" last_host t.confirmed)
      | `Beyond -> `Regressed (Printf.sprintf "the relay's hello names %d, above the %d we sent" last_host t.host_seq)
      | `Pruned _ | `Duplicate ->
      t.left_at_hello <- t.unconfirmed_bytes;
      (* Dropped to be confirmed, and nothing was since (by this hello or
         an ack before it), with frames still waiting: a relay that keeps
         none of what it receives, judged on its progress (what we sent
         while reattaching is not its fault). *)
      let confirms_nothing = t.confirming && (not t.progressed) && not (Queue.is_empty t.unconfirmed) in
      t.confirming <- false;
      t.progressed <- false;
      if confirms_nothing then `Confirms_nothing t.unconfirmed_bytes
      else (
        t.ws <- Some ws;
        t.connection <- t.connection + 1;
        Queue.iter (fun (_, frame) -> write t frame) t.unconfirmed;
        `Same))

(* Frames until the connection ends: [`Exit], [`Dropped] (also when no
   hello comes within [t.hello_timeout]), [`New_channel], or
   [`Confirms_nothing] (a hello after a reattach to be confirmed). *)
let pump ?(on_hello = ignore) t ws =
  let greeted = ref false in
  let receive () =
    if !greeted then Websocket.receive ws
    else
      match Eio.Time.with_timeout t.clock t.hello_timeout (fun () -> Ok (Websocket.receive ws)) with
      | Ok r -> r
      | Error `Timeout ->
          t.log "attach: no hello from the relay";
          Error None
  in
  let rec loop () =
    match receive () with
    | Error _ -> `Dropped
    | Ok (Websocket.Binary _) -> loop ()
    | Ok (Websocket.Text text) -> (
        match Yojson.Safe.from_string text with
        | exception Yojson.Json_error e ->
            t.log ("attach: invalid frame: " ^ Log_text.shown e);
            loop ()
        | frame -> (
            match (member "hello" frame, member "seq" frame, member "exit" frame) with
            | Some h, _, _ -> (
                match handle_hello t ws h with
                | `New_channel -> `New_channel
                | `Confirms_nothing n -> `Confirms_nothing n
                | `Regressed why -> `Regressed why
                | `Same ->
                    greeted := true;
                    on_hello ();
                    loop ())
            | None, Some (`Int seq), _ ->
                if seq > t.seen && not (Eio.Promise.is_resolved (fst t.ending)) then (
                  t.seen <- seq;
                  t.state.last_seq <- max t.state.last_seq seq;
                  (* Acknowledged once queued: while the queue is full, the
                     relay keeps it (no keep-alive to miss: the relay sends
                     no pings). *)
                  Option.iter (fun m -> enqueue t m (String.length text) ~seq) (member "msg" frame);
                  sending t (fun () ->
                      write t (Yojson.Safe.to_string (`Assoc [ ("ack", `Int seq) ]))));
                loop ()
            | None, None, Some e -> `Exit (Option.value (member "status" e) ~default:`Null)
            (* The relay's ack of our frames (9kp0ym67): pruned as a hello
               prunes. Before this connection's hello, ignored (the hello
               says where it is). Not an integer: an unknown frame. *)
            | None, None, None -> (
                match member "ack" frame with
                | Some (`Int n) when !greeted ->
                    (match sending t (fun () -> (confirm t n, t.confirmed, t.host_seq)) with
                    | (`Below | `Beyond), lo, hi ->
                        if not t.odd_ack_said then begin
                          t.odd_ack_said <- true;
                          t.log (Printf.sprintf "attach: an ack of %d, outside %d..%d: ignored" n lo hi)
                        end
                    | (`Pruned _ | `Duplicate), _, _ -> ());
                    loop ()
                | _ -> loop ())
            | _ -> loop ()))
  in
  loop ()

(* A refusal before the upgrade: what it means for us. *)
let refused t (status, body) =
  let record = try member "sandbox" (Yojson.Safe.from_string body) with Yojson.Json_error _ -> None in
  let field k = Option.bind record (member k) in
  match (status, field "state", field "exitStatus") with
  | 409, _, Some s when s <> `Null -> `End (Exited (Exit_status.of_json s))
  | 409, Some (`String ("exited" | "stopped")), _ -> `End (Exited None)
  | 404, _, _ -> `End (Gone (Printf.sprintf "attach refused (404): %s" (String.trim body)))
  | (400 | 401 | 403 | 409 | 426), _, _ ->
      ignore t;
      `End (Lost (Printf.sprintf "attach refused (%d): %s" status (String.trim body)))
  | _ -> `Retry (Printf.sprintf "attach failed (%d): %s" status (String.trim body))

(* Attach, and reattach while the channel lasts. [first] is resolved once
   the first attach succeeded or failed for good. *)
let run t ~first =
  let resolve_first r = if not (Eio.Promise.is_resolved (fst first)) then Eio.Promise.resolve (snd first) r in
  let rec attempt ?(dropped = false) ~since ~delay () =
    if Eio.Promise.is_resolved (fst t.ending) then ()
    else
      match (try t.connect () with exn -> Error (0, Printexc.to_string exn)) with
      | Ok (ws, release) -> (
          t.release <- release;
          (* Attached once the hello is in: the channel is known. *)
          (* Steady from its hello only: a connection that never says hello
             is a quick drop however long it lasted (84jyqfmf §6). *)
          let greeted = ref None in
          let r =
            try
              pump t ws ~on_hello:(fun () ->
                  if !greeted = None then greeted := Some (Eio.Time.now t.clock);
                  resolve_first (Ok ()))
            with
            | Eio.Cancel.Cancelled _ as e -> raise e
            | e ->
                t.log ("attach: " ^ Printexc.to_string e);
                `Dropped
          in
          t.ws <- None;
          Websocket.close ws;
          t.release <- ignore;
          release ();
          match r with
          | `Exit status -> finish t (Exited (Exit_status.of_json status))
          | `Confirms_nothing n ->
              let ending = Lost (Printf.sprintf "the relay confirms none of %d bytes sent" n) in
              resolve_first (Error ending);
              finish t ending
          | `Regressed why ->
              let ending = Lost why in
              resolve_first (Error ending);
              finish t ending
          | `New_channel ->
              (* Another agent process (restarted): this link's sessions
                 are gone; it ends, and the host starts again with it. *)
              let ending = Gone "the agent was restarted (a new channel)" in
              resolve_first (Error ending);
              finish t ending
          | `Dropped ->
              (* A connection that lasted: attach again at once, with fresh
                 patience. One that dropped soon (no hello, a relay that
                 fails each time): backing off, within the same patience.
                 Ended meanwhile (closed by this host, its connection
                 released): nothing more, not even a word of retrying. *)
              let now = Eio.Time.now t.clock in
              if Eio.Promise.is_resolved (fst t.ending) then ()
              else if match !greeted with Some at -> now -. at > t.steady | None -> false then (
                t.log "attach: the connection dropped; attaching again";
                attempt ~dropped:true ~since:now ~delay:0.2 ())
              else if now -. since > t.patience then (
                let ending = Lost "the connection keeps dropping" in
                resolve_first (Error ending);
                finish t ending)
              else (
                t.log (Printf.sprintf "attach: the connection dropped soon; again in %.1fs" delay);
                Eio.Time.sleep t.clock delay;
                attempt ~dropped:true ~since ~delay:(Float.min 5.0 (delay *. 2.)) ()))
      (* Gone after a drop: removed (e.g. once its session closed), not a
         failure. *)
      | Error (404, _) when dropped -> finish t (Gone "its sandbox was removed")
      | Error e -> (
          match refused t e with
          | `End ending ->
              resolve_first (Error ending);
              finish t ending
          | `Retry why ->
              if Eio.Time.now t.clock -. since > t.patience then (
                let ending = Lost why in
                resolve_first (Error ending);
                finish t ending)
              else (
                t.log ("attach: " ^ why);
                Eio.Time.sleep t.clock delay;
                attempt ~dropped ~since ~delay:(Float.min 5.0 (delay *. 2.)) ()))
  in
  attempt ~since:(Eio.Time.now t.clock) ~delay:0.2 ();
  (* Ended (the channel exited, even before its first hello): whoever
     waits for the first attach is told, never left waiting (84jyqfmf §6). *)
  match Eio.Promise.peek (fst t.ending) with Some e -> resolve_first (Error e) | None -> ()

(** Attach to [config.sandbox], returning once attached: [Error] when
    refused (a stale epoch, not relay mode, the agent already exited, …) or
    unreachable for [patience] seconds. The connection is kept, and
    reopened, until the channel ends or [sw] does. *)
let connect ?(log = ignore) ?(patience = 120.) ?(steady = 10.) ?(hello_timeout = 30.) ?(max_queued = default_max_queued) ?(max_unconfirmed = default_max_unconfirmed) ?write_deadline ~sw ~net ~clock ~state config =
  (* The scheme says how: http, or https (TLS, its certificate checked);
     nothing else, and never the token in clear for an https URL
     (84jyqfmf §6). *)
  match Uri.scheme config.base with
  | (Some s) when s <> "http" && s <> "https" -> Error (Lost (Printf.sprintf "attach: unsupported scheme %s (http or https)" s))
  (* Two live attaches of one sandbox would both move its state. *)
  | _ when state.taken <> None -> Error (Lost "attach: another attach of this sandbox is live")
  | scheme ->
  state.tickets <- state.tickets + 1;
  let ticket = state.tickets in
  state.taken <- Some ticket;
  let tls = scheme = Some "https" in
  let host = Option.value (Uri.host config.base) ~default:"127.0.0.1" in
  let port = Option.value (Uri.port config.base) ~default:(if tls then 443 else 80) in
  let wrap = if tls then Some Coalesce_forge.Https.connect else None in
  let rec t =
    {
      config;
      connect;
      clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
      log;
      patience;
      steady;
      hello_timeout;
      send_lock = Eio.Mutex.create ();
      ws = None;
      release = ignore;
      state;
      ticket;
      greeted = false;
      seen = 0;
      host_seq = 0;
      unconfirmed = Queue.create ();
      unconfirmed_bytes = 0;
      left_at_hello = 0;
      confirmed = 0;
      progressed = false;
      odd_ack_said = false;
      connection = 0;
      max_unconfirmed;
      confirming = false;
      incoming = Eio.Stream.create max_int;
      reading = 0;
      handled = 0;
      queued = 0;
      max_queued;
      room = Eio.Condition.create ();
      ending = Eio.Promise.create ();
    }
  and connect () =
    match Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host with
    | [] -> Error (0, "cannot resolve " ^ host)
    | addr :: _ ->
        let raw = Eio.Net.connect ~sw net addr in
        (* Shut down first: Eio defers closing a descriptor another fiber
           is reading (the pump, waiting on a peer that may never answer a
           close frame); a shutdown ends that read at once. *)
        let release () =
          (try Eio.Flow.shutdown raw `All with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
          try Eio.Flow.close raw with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ()
        in
        (* Whatever fails from here, the connection is closed (no
           descriptor left per failed handshake). *)
        match
          let flow =
            match wrap with
            | Some w -> (w config.base raw :> [ `Flow | `R | `W ] Eio.Resource.t)
            | None -> (raw :> [ `Flow | `R | `W ] Eio.Resource.t)
          in
          Websocket.connect ?write_deadline flow ~host:(Printf.sprintf "%s:%d" host port) ~resource:(resource t)
            ~headers:[ ("Authorization", "Bearer " ^ config.token) ]
        with
        | exception (Eio.Cancel.Cancelled _ as e) ->
            release ();
            raise e
        | exception e ->
            release ();
            Error (0, Printexc.to_string e)
        | Error e ->
            release ();
            Error e
        | Ok ws -> Ok (ws, release)
  in
  let first = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      (* Left on every path, a cancelled one too ([finish] leaves it as
         soon as the attach has ended). *)
      Fun.protect ~finally:(fun () -> release_state t) (fun () -> run t ~first);
      `Stop_daemon);
  match Eio.Promise.await (fst first) with Ok () -> Ok t | Error e -> Error e

module For_tests = struct
  let unconfirmed_bytes t = sending t (fun () -> t.unconfirmed_bytes)

  (* As [send] past the bound: dropped on purpose, to be confirmed. *)
  let reattach t =
    sending t (fun () ->
        t.confirming <- true;
        t.progressed <- false;
        t.release ())

  (* As the pump on an ack: an ack read from a connection's buffer after
     the decision to reattach (the race of 9kp0ym67's point 1). *)
  let ack t n = ignore (sending t (fun () -> confirm t n))
end
