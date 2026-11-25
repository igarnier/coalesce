(* Server-sent events framing (the text/event-stream format of the WHATWG
   HTML standard), used by the live-updates endpoint (SPEC §6.3, §9.2).
   Pure: the server encodes with it, and clients (the CLI's client, the web
   UI reading a fetch() body) decode with it. Only the [event] and [data]
   fields are used; [id] and [retry] are ignored (a reconnecting reader
   resumes by its own means: the live endpoint's hello, §9.2). *)

type event = { event : string; data : string }

(** One event: an [event:] line and one [data:] line per line of [data]. *)
let encode { event; data } =
  let b = Buffer.create (String.length data + 32) in
  Buffer.add_string b "event: ";
  Buffer.add_string b event;
  Buffer.add_char b '\n';
  List.iter
    (fun l ->
      Buffer.add_string b "data: ";
      Buffer.add_string b l;
      Buffer.add_char b '\n')
    (String.split_on_char '\n' data);
  Buffer.add_char b '\n';
  Buffer.contents b

(** A comment line, ignored by readers (used as a keep-alive). *)
let comment s = ": " ^ s ^ "\n\n"

(* A line, and an event's data, at most (bgpv2ctd): past either, the
   stream is given up. *)
let max_line = 1024 * 1024

(** Incremental decoder: feed it the stream in chunks of any size. *)
type decoder = {
  partial : Buffer.t;  (** the current incomplete line *)
  mutable last_cr : bool;  (** the previous chunk ended with CR *)
  mutable name : string;
  data : Buffer.t;
  mutable has_data : bool;
  mutable bom : int;  (** the leading BOM's bytes matched so far; -1 once past the start *)
  mutable failed : string option;  (** for good: nothing more is read *)
}

let decoder () =
  { partial = Buffer.create 256; last_cr = false; name = ""; data = Buffer.create 256; has_data = false; bom = 0; failed = None }

let line d l =
  if l = "" then begin
    let ev =
      if d.has_data then
        Some { event = (if d.name = "" then "message" else d.name); data = Buffer.contents d.data }
      else None
    in
    d.name <- "";
    Buffer.clear d.data;
    d.has_data <- false;
    ev
  end
  else if l.[0] = ':' then None
  else
    let field, value =
      match String.index_opt l ':' with
      | None -> (l, "")
      | Some i ->
          let v = String.sub l (i + 1) (String.length l - i - 1) in
          (String.sub l 0 i, if String.starts_with ~prefix:" " v then String.sub v 1 (String.length v - 1) else v)
    in
    (match field with
    | "event" -> d.name <- value
    | "data" ->
        if d.has_data then Buffer.add_char d.data '\n';
        Buffer.add_string d.data value;
        d.has_data <- true;
        if Buffer.length d.data > max_line then d.failed <- Some (Printf.sprintf "an event's data over %d bytes" max_line)
    | _ -> ());
    None

let bom = "\xEF\xBB\xBF"

(** Feed a chunk; returns the events it completes, in order, and why the
    decoder failed, if it has. Lines end with LF, CR or CRLF. *)
let feed d chunk =
  let events = ref [] in
  let end_line () =
    let l = Buffer.contents d.partial in
    Buffer.clear d.partial;
    Option.iter (fun e -> events := e :: !events) (line d l)
  in
  let byte c =
    match c with
    | '\n' when d.last_cr -> d.last_cr <- false
    | '\n' -> end_line ()
    | '\r' ->
        end_line ();
        d.last_cr <- true
    | c ->
        d.last_cr <- false;
        Buffer.add_char d.partial c;
        if Buffer.length d.partial > max_line then d.failed <- Some (Printf.sprintf "a line over %d bytes" max_line)
  in
  (* A single leading BOM is ignored (WHATWG HTML §9.2.6), matched byte by
     byte, so that one split across chunks is too; bytes that began like
     one but are not are the stream's. *)
  let step c =
    if d.bom < 0 then byte c
    else if c = bom.[d.bom] then (
      d.bom <- d.bom + 1;
      if d.bom = String.length bom then d.bom <- -1)
    else (
      let matched = String.sub bom 0 d.bom in
      d.bom <- -1;
      String.iter byte matched;
      byte c)
  in
  String.iter (fun c -> if d.failed = None then step c) chunk;
  (List.rev !events, d.failed)
