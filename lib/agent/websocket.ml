(* A minimal WebSocket (RFC 6455), for the attach transport (attach.ml):
   the client side, and enough of the server side for tests. Text and
   binary messages, fragmentation, ping/pong and close; no extensions.
   cohttp-eio has no WebSocket support. *)

(* ---------- SHA-1 (RFC 3174), for the handshake's accept key ---------- *)

let sha1 (s : string) =
  let ( +% ) a b = Int32.add a b in
  let rotl x n = Int32.logor (Int32.shift_left x n) (Int32.shift_right_logical x (32 - n)) in
  let h = [| 0x67452301l; 0xEFCDAB89l; 0x98BADCFEl; 0x10325476l; 0xC3D2E1F0l |] in
  let len = String.length s in
  let padded = ((len + 8) / 64 + 1) * 64 in
  let b = Bytes.make padded '\000' in
  Bytes.blit_string s 0 b 0 len;
  Bytes.set b len '\x80';
  Bytes.set_int64_be b (padded - 8) (Int64.mul (Int64.of_int len) 8L);
  let w = Array.make 80 0l in
  for chunk = 0 to (padded / 64) - 1 do
    for i = 0 to 15 do
      w.(i) <- Bytes.get_int32_be b ((chunk * 64) + (i * 4))
    done;
    for i = 16 to 79 do
      w.(i) <- rotl (Int32.logxor (Int32.logxor w.(i - 3) w.(i - 8)) (Int32.logxor w.(i - 14) w.(i - 16))) 1
    done;
    let a = ref h.(0) and b' = ref h.(1) and c = ref h.(2) and d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then (Int32.logor (Int32.logand !b' !c) (Int32.logand (Int32.lognot !b') !d), 0x5A827999l)
        else if i < 40 then (Int32.logxor !b' (Int32.logxor !c !d), 0x6ED9EBA1l)
        else if i < 60 then
          ( Int32.logor (Int32.logor (Int32.logand !b' !c) (Int32.logand !b' !d)) (Int32.logand !c !d),
            0x8F1BBCDCl )
        else (Int32.logxor !b' (Int32.logxor !c !d), 0xCA62C1D6l)
      in
      let temp = rotl !a 5 +% f +% !e +% k +% w.(i) in
      e := !d;
      d := !c;
      c := rotl !b' 30;
      b' := !a;
      a := temp
    done;
    h.(0) <- h.(0) +% !a;
    h.(1) <- h.(1) +% !b';
    h.(2) <- h.(2) +% !c;
    h.(3) <- h.(3) +% !d;
    h.(4) <- h.(4) +% !e
  done;
  let out = Bytes.create 20 in
  Array.iteri (fun i x -> Bytes.set_int32_be out (i * 4) x) h;
  Bytes.to_string out

let accept_key key = Base64.encode_string (sha1 (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))

(* ---------- Connections ---------- *)

type role = Client | Server

type t = {
  role : role;
  write : string -> unit;  (** bytes out, in order *)
  reader : Eio.Buf_read.t;
  write_lock : Eio.Mutex.t;
  max_message : int;
  mutable close_sent : bool;
}

type message = Text of string | Binary of string

exception Closed

(** A WebSocket over an upgraded connection: [reader] for what comes in,
    [write] for what goes out. *)
(* A message's size at most (hyvyfy85): the tools take an artifact of at
   most 1 MiB; the agent's own messages are far smaller. *)
let default_max_message = 16 * 1024 * 1024

let make ?(max_message = default_max_message) role ~reader ~write =
  {
    role;
    write;
    reader;
    write_lock = Eio.Mutex.create ();
    max_message;
    close_sent = false;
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
  Eio.Mutex.use_rw ~protect:true t.write_lock (fun () ->
      t.write (Buffer.contents header ^ body))

let send_text t s = if t.close_sent then raise Closed else write_frame t ~opcode:1 s

let close ?(code = 1000) t =
  if not t.close_sent then (
    t.close_sent <- true;
    let b = Bytes.create 2 in
    Bytes.set_uint16_be b 0 code;
    try write_frame t ~opcode:8 (Bytes.to_string b) with _ -> ())

(* One frame: (fin, opcode, payload). *)
let read_frame t =
  let r = t.reader in
  let b0 = Char.code (Eio.Buf_read.any_char r) and b1 = Char.code (Eio.Buf_read.any_char r) in
  let len =
    match b1 land 0x7f with
    | 126 -> Eio.Buf_read.BE.uint16 r
    | 127 -> Int64.to_int (Eio.Buf_read.BE.uint64 r)
    | n -> n
  in
  if len < 0 || len > t.max_message then raise Closed;
  let key = if b1 land 0x80 <> 0 then Some (Eio.Buf_read.take 4 r) else None in
  let payload = Eio.Buf_read.take len r in
  let payload =
    match key with
    | Some k -> String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code k.[i land 3])) payload
    | None -> payload
  in
  (b0 land 0x80 <> 0, b0 land 0x0f, payload)

(** The next message, answering pings on the way. [Error code] once the
    connection is closed (the peer's close code, if it sent one). *)
let receive t =
  let buf = Buffer.create 256 in
  let rec loop kind =
    match read_frame t with
    | exception (End_of_file | Eio.Io _ | Closed) -> Error None
    | fin, opcode, payload -> (
        match opcode with
        | 0x9 ->
            (try write_frame t ~opcode:0xA payload with _ -> ());
            loop kind
        | 0xA -> loop kind
        | 0x8 ->
            let code = if String.length payload >= 2 then Some (String.get_uint16_be payload 0) else None in
            close ?code t;
            Error code
        | 0x0 | 0x1 | 0x2 ->
            let kind = if opcode = 0 then kind else opcode in
            Buffer.add_string buf payload;
            if Buffer.length buf > t.max_message then Error None
            else if fin then
              Ok (if kind = 2 then Binary (Buffer.contents buf) else Text (Buffer.contents buf))
            else loop kind
        | _ -> Error None)
  in
  loop 1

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
let connect ?max_message flow ~host ~resource ~headers =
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
  let r = Eio.Buf_read.of_flow flow ~max_size:default_max_message in
  let status_line = Eio.Buf_read.line r in
  let status =
    match String.split_on_char ' ' status_line with _ :: code :: _ -> int_of_string_opt code | _ -> None
  in
  let hs = read_headers r in
  match status with
  | Some 101 ->
      if List.assoc_opt "sec-websocket-accept" hs = Some (accept_key key) then
        Ok (make ?max_message Client ~reader:r ~write:(fun s -> Eio.Flow.copy_string s flow))
      else Error (502, "the server's Sec-WebSocket-Accept does not match")
  | Some code ->
      let body =
        match Option.bind (List.assoc_opt "content-length" hs) int_of_string_opt with
        | Some n -> ( try Eio.Buf_read.take n r with End_of_file -> "")
        | None -> ( try Eio.Buf_read.take_all r with _ -> "")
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
