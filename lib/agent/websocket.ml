(* A minimal WebSocket (RFC 6455), for the attach transport (attach.ml):
   the client side, and enough of the server side for tests. Text and
   binary messages, fragmentation, ping/pong and close; no extensions.
   cohttp-eio has no WebSocket support.

   A frame that breaks RFC 6455 ends the connection with a close 1002 (a
   message past max_message, 1009) (va1c7n15). A Text message's UTF-8 is
   not checked here: what reads these messages parses them as JSON, where
   an invalid sequence is a parse failure or an opaque string. *)

(* ---------- The handshake's accept key (RFC 6455 §4.2.2) ---------- *)

let accept_key key =
  Base64.encode_string Digestif.SHA1.(to_raw_string (digest_string (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")))

(* ---------- Connections ---------- *)

type role = Client | Server

type t = {
  role : role;
  write : string -> unit;  (** bytes out, in order *)
  reader : Eio.Buf_read.t;
  write_lock : Eio.Mutex.t;
  max_message : int;
  write_deadline : float;
  mutable close_sent : bool;
  mutable broken : bool;
      (** a write raised (failed, cancelled or past its deadline): it may have
          left half a frame, so nothing is written any more *)
}

type message = Text of string | Binary of string

exception Closed

(* A frame that breaks the protocol, with the close code it calls for:
   raised by read_frame, never out of receive. *)
exception Protocol of int

(** A WebSocket over an upgraded connection: [reader] for what comes in,
    [write] for what goes out. *)
(* A message's size at most (hyvyfy85): the tools take an artifact of at
   most 1 MiB; the agent's own messages are far smaller. *)
let default_max_message = 16 * 1024 * 1024

let make ?(max_message = default_max_message) ?(write_deadline = Coalesce_deadline.Deadline.request) role ~reader ~write =
  {
    role;
    write;
    reader;
    write_lock = Eio.Mutex.create ();
    max_message;
    write_deadline;
    close_sent = false;
    broken = false;
  }

let write_frame t ~opcode payload =
  let len = String.length payload in
  let masked = t.role = Client in
  let header = Buffer.create 14 in
  Buffer.add_char header (Char.chr (0x80 lor opcode));
  let mask_bit = if masked then 0x80 else 0 in
  if len < 126 then Buffer.add_char header (Char.chr (mask_bit lor len))
  else if len < 65536 then (
    Buffer.add_char header (Char.chr (mask_bit lor 126));
    Buffer.add_uint16_be header len)
  else (
    Buffer.add_char header (Char.chr (mask_bit lor 127));
    Buffer.add_int64_be header (Int64.of_int len));
  let body =
    if masked then (
      let key = Secret.bytes 4 in
      Buffer.add_string header key;
      String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code key.[i land 3])) payload)
    else payload
  in
  (* A socket is whole (every frame written completely) or broken (never
     written to again), and this is the one place that breaks it
     (3ezk3hn1). No protected section: a write waits on a peer, which may
     have gone (cohttp's writer then cancels the flush) or stopped reading,
     and a protected wait on it was one nothing could end (19d5msdz).
     Each frame's write is bounded by [write_deadline]. [use_ro]: it
     unlocks on an exception without poisoning the lock; [broken] is what
     records the damage. *)
  Eio.Mutex.use_ro t.write_lock (fun () ->
      if t.broken then raise Closed;
      match Coalesce_deadline.Deadline.within t.write_deadline (fun () -> t.write (Buffer.contents header ^ body)) with
      | Some () -> ()
      | None ->
          t.broken <- true;
          raise Closed
      | exception e ->
          t.broken <- true;
          raise e)

let send_text t s = if t.close_sent || t.broken then raise Closed else write_frame t ~opcode:1 s

let close ?(code = 1000) t =
  if not t.close_sent then (
    t.close_sent <- true;
    let b = Bytes.create 2 in
    Bytes.set_uint16_be b 0 code;
    try write_frame t ~opcode:8 (Bytes.to_string b) with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ())

(* One frame: (fin, opcode, payload); [Protocol code] for one that breaks
   RFC 6455 (§5.2-5.5). *)
let read_frame t =
  let r = t.reader in
  let b0 = Char.code (Eio.Buf_read.any_char r) and b1 = Char.code (Eio.Buf_read.any_char r) in
  let fin = b0 land 0x80 <> 0 and opcode = b0 land 0x0f and masked = b1 land 0x80 <> 0 in
  (* No extension is negotiated: no RSV bit may be set. *)
  if b0 land 0x70 <> 0 then raise (Protocol 1002);
  (* A client's frames are masked, a server's never: by the reader's role. *)
  if masked <> (t.role = Server) then raise (Protocol 1002);
  (* Reserved opcodes. *)
  if (opcode >= 3 && opcode <= 7) || opcode >= 0xB then raise (Protocol 1002);
  (* The length compared as read, an Int64, before it is an int: OCaml's
     int has 63 bits, and Int64.to_int drops the top one. *)
  let len =
    match b1 land 0x7f with
    | 126 -> Int64.of_int (Eio.Buf_read.BE.uint16 r)
    | 127 -> Eio.Buf_read.BE.uint64 r
    | n -> Int64.of_int n
  in
  (* A 64-bit length's top bit is 0 (§5.2): negative as an Int64. *)
  if Int64.compare len 0L < 0 then raise (Protocol 1002);
  (* A control frame: at most 125 bytes, never fragmented (§5.5). *)
  if opcode >= 8 && (Int64.compare len 125L > 0 || not fin) then raise (Protocol 1002);
  if Int64.compare len (Int64.of_int t.max_message) > 0 then raise (Protocol 1009);
  let len = Int64.to_int len in
  let key = if masked then Some (Eio.Buf_read.take 4 r) else None in
  let payload = Eio.Buf_read.take len r in
  let payload =
    match key with
    | Some k -> String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code k.[i land 3])) payload
    | None -> payload
  in
  (fin, opcode, payload)

(* A close code a peer may send (RFC 6455 §7.4, and IANA's 1012-1014):
   others (below 1000, 1004-1006, 1015, 1016-2999, 5000 and up) are a
   violation. A valid one is only passed on: the attach acts on none. *)
let peer_may_send code = (code >= 1000 && code <= 1003) || (code >= 1007 && code <= 1014) || (code >= 3000 && code <= 4999)

(** The next message, answering pings on the way. [Error code] once the
    connection is closed (the peer's close code, if it sent one). *)
let receive t =
  let buf = Buffer.create 256 in
  (* A violation: closed with its code. That close is a write to a peer
     just found misbehaving, under the same protected write as any other:
     bounded by nothing until 3ezk3hn1. *)
  let violation code =
    close ~code t;
    Error None
  in
  (* [kind]: the opcode of the message being assembled, if one is open. *)
  let rec loop kind =
    match read_frame t with
    | exception Protocol code -> violation code
    (* The buffer's own bound (sized from max_message: see connect) is an
       end like any other, never an exception out of receive. *)
    | exception (End_of_file | Eio.Io _ | Closed | Eio.Buf_read.Buffer_limit_exceeded) -> Error None
    | fin, opcode, payload -> (
        match (opcode, kind) with
        (* Control frames, between a message's fragments too (§5.4). *)
        | 0x9, _ ->
            (try write_frame t ~opcode:0xA payload with Eio.Cancel.Cancelled _ as e -> raise e | _ -> ());
            loop kind
        | 0xA, _ -> loop kind
        | 0x8, _ -> (
            match String.length payload with
            | 0 ->
                close t;
                Error None
            | 1 -> violation 1002
            | _ ->
                let code = String.get_uint16_be payload 0 in
                if peer_may_send code then (
                  close ~code t;
                  Error (Some code))
                else violation 1002)
        (* A continuation with no message open, or a new message inside
           one (§5.4). *)
        | 0x0, None | (0x1 | 0x2), Some _ -> violation 1002
        | (0x0 | 0x1 | 0x2), _ ->
            let kind = Option.value kind ~default:opcode in
            Buffer.add_string buf payload;
            if Buffer.length buf > t.max_message then violation 1009
            else if fin then
              Ok (if kind = 2 then Binary (Buffer.contents buf) else Text (Buffer.contents buf))
            else loop (Some kind)
        | _ -> violation 1002)
  in
  loop None

(* ---------- HTTP/1.1 upgrade ---------- *)

(* The header block after a request or status line: lowercase names. *)
let read_headers r =
  let rec loop acc =
    match Eio.Buf_read.line r with
    | "" -> List.rev acc
    | l -> (
        match String.index_opt l ':' with
        | Some i ->
            loop ((String.lowercase_ascii (String.sub l 0 i), String.trim (String.sub l (i + 1) (String.length l - i - 1))) :: acc)
        | None -> loop acc)
  in
  loop []

(** Open a WebSocket on [flow] (a connection to [host]) for [resource].
    [Error (status, body)] when the server answers without upgrading. *)
let connect ?(max_message = default_max_message) ?write_deadline flow ~host ~resource ~headers =
  let key = Base64.encode_string (Secret.bytes 16) in
  let request =
    String.concat ""
      ([
         Printf.sprintf "GET %s HTTP/1.1\r\n" resource;
         Printf.sprintf "Host: %s\r\n" host;
         "Upgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Version: 13\r\n";
         Printf.sprintf "Sec-WebSocket-Key: %s\r\n" key;
       ]
      @ List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) headers
      @ [ "\r\n" ])
  in
  Eio.Flow.copy_string request flow;
  (* The buffer holds a whole frame of max_message, with its header (14
     bytes at most): a frame the limit allows never overflows it. *)
  let r = Eio.Buf_read.of_flow flow ~max_size:(max_message + 64) in
  let status_line = Eio.Buf_read.line r in
  let status =
    match String.split_on_char ' ' status_line with _ :: code :: _ -> int_of_string_opt code | _ -> None
  in
  let hs = read_headers r in
  (* A header's comma-separated tokens, compared without case. *)
  let has_token name token =
    match List.assoc_opt name hs with
    | Some v -> List.exists (fun s -> String.lowercase_ascii (String.trim s) = token) (String.split_on_char ',' v)
    | None -> false
  in
  match status with
  | Some 101 ->
      (* §4.1: a 101 without these is no WebSocket upgrade. *)
      if not (has_token "upgrade" "websocket") then Error (502, "the server's 101 lacks Upgrade: websocket")
      else if not (has_token "connection" "upgrade") then Error (502, "the server's 101 lacks Connection: Upgrade")
      else if List.assoc_opt "sec-websocket-accept" hs = Some (accept_key key) then
        Ok (make ~max_message ?write_deadline Client ~reader:r ~write:(fun s -> Eio.Flow.copy_string s flow))
      else Error (502, "the server's Sec-WebSocket-Accept does not match")
  | Some code ->
      (* A refusal's body, by its length, at most 64 KiB; without one, not
         read: a keep-alive server never ends it, and reading to the end
         hung the attach (pgp27de4). Its status says what matters. *)
      let body =
        match Option.bind (List.assoc_opt "content-length" hs) int_of_string_opt with
        | Some n when n >= 0 && n <= 65536 -> ( try Eio.Buf_read.take n r with End_of_file | Eio.Buf_read.Buffer_limit_exceeded -> "")
        | Some _ | None -> ""
      in
      Error (code, body)
  | None -> Error (502, "not HTTP: " ^ status_line)

(** For tests: accept a client's upgrade on [flow], with [respond]
    choosing, from the request line and headers, between upgrading and an
    HTTP refusal [(status, body)]. *)
let accept flow ~respond =
  let r = Eio.Buf_read.of_flow flow ~max_size:(1024 * 1024) in
  let request_line = Eio.Buf_read.line r in
  let hs = read_headers r in
  let answer = respond request_line hs in
  match (answer, List.assoc_opt "sec-websocket-key" hs) with
  | Ok (), Some key ->
      Eio.Flow.copy_string
        (Printf.sprintf
           "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n"
           (accept_key key))
        flow;
      Some (make Server ~reader:r ~write:(fun s -> Eio.Flow.copy_string s flow))
  | Ok (), None | Error _, _ ->
      let status, body = match answer with Error e -> e | Ok () -> (400, "not a WebSocket") in
      Eio.Flow.copy_string
        (Printf.sprintf "HTTP/1.1 %d Refused\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
           status (String.length body) body)
        flow;
      None

module For_tests = struct
  let server ~reader ~write = make Server ~reader ~write
  let accept = accept
end
