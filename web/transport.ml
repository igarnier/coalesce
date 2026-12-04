(* Browser side of the UI's I/O: performs the HTTP requests of api.ml with
   fetch(), and holds the credentials. Every API call of the UI goes
   through [fetch] here: switching from the pasted API token to the
   same-origin session cookie of the web login (SPEC §1.2) only changes
   this module. JS only. *)

open Coalesce_api
open Coalesce_web

let window () = Ojs.get_prop_ascii Ojs.global "window"
let str = Ojs.string_to_js

(* ---------- Local storage (it may be missing or throw: private modes) ---------- *)

let storage () =
  match Ojs.get_prop_ascii (window ()) "localStorage" with
  | s when Ojs.is_null s -> None
  | s -> Some s
  | exception _ -> None

let get_item k =
  match storage () with
  | None -> None
  | Some s -> (
      match Ojs.call s "getItem" [| str k |] with
      | v when Ojs.is_null v -> None
      | v -> Some (Ojs.string_of_js v)
      | exception _ -> None)

let set_item k = function
  | Some v -> ( match storage () with Some s -> ( try ignore (Ojs.call s "setItem" [| str k; str v |]) with _ -> ()) | None -> ())
  | None -> ( match storage () with Some s -> ( try ignore (Ojs.call s "removeItem" [| str k |]) with _ -> ()) | None -> ())

(* Whether this page may keep anything in the browser's storage: a write
   tried and taken back (blocked storage throws, or is missing). *)
let storage_writable () =
  match storage () with
  | None -> false
  | Some s -> (
      try
        ignore (Ojs.call s "setItem" [| str "coalesce.probe"; str "1" |]);
        ignore (Ojs.call s "removeItem" [| str "coalesce.probe" |]);
        true
      with _ -> false)

let token_key = "coalesce.token"
let project_key = "coalesce.project"
(* The token this page acts with: read from storage once, at load, then
   held in memory. Another tab storing a token (signing in as someone else)
   changes nothing here: this page keeps writing as the user it shows
   (84jyqfmf §5). *)
let current = lazy (ref (get_item token_key))
let token () = !(Lazy.force current)

let set_token t =
  Lazy.force current := t;
  set_item token_key t

(* ---------- URL fragment ---------- *)

let location () = Ojs.get_prop_ascii (window ()) "location"
let hash () = Ojs.string_of_js (Ojs.get_prop_ascii (location ()) "hash")
let set_hash h = Ojs.set_prop_ascii (location ()) "hash" (str h)
let origin () =
  match Ojs.get_prop_ascii (location ()) "origin" with
  | o when Ojs.is_null o || Ojs.type_of o <> "string" -> ""
  | o -> Ojs.string_of_js o

(* The clipboard (navigator.clipboard, secure contexts only: https or
   localhost); nothing happens without it. *)
(* Focus the first element matching [selector] and put its caret at [n]
   (UTF-16 code units); nothing if there is none. *)
let set_caret selector n =
  try
    let doc = Ojs.get_prop_ascii (window ()) "document" in
    let el = Ojs.call doc "querySelector" [| str selector |] in
    if not (Ojs.is_null el) then begin
      ignore (Ojs.call el "focus" [||]);
      ignore (Ojs.call el "setSelectionRange" [| Ojs.int_to_js n; Ojs.int_to_js n |])
    end
  with _ -> ()

let copy text =
  try
    let clip = Ojs.get_prop_ascii (Ojs.get_prop_ascii (window ()) "navigator") "clipboard" in
    if not (Ojs.is_null clip) then ignore (Ojs.call clip "writeText" [| str text |])
  with _ -> ()

let on_hashchange f =
  ignore
    (Ojs.call (window ()) "addEventListener"
       [| str "hashchange"; Ojs.fun_to_js 1 (fun _ -> f (hash ())) |])

(* ---------- Promises ---------- *)

let then_ p ok err =
  ignore
    (Ojs.call p "then"
       [| Ojs.fun_to_js 1 (fun v -> ok v; Ojs.null); Ojs.fun_to_js 1 (fun e -> err e; Ojs.null) |])

let error_text e =
  match Ojs.string_of_js (Ojs.call e "toString" [||]) with s -> s | exception _ -> "network error"

(* ---------- Requests ---------- *)

(* The web session's page token (SPEC §9.2, Web sessions; jttk1nm8): given
   once at sign-in, kept in this origin's storage (port included: no other
   local server's page can read it), sent with every request. Without it,
   the session cookie opens nothing. *)
let page_key = "coalesce.page"
let page = lazy (ref (get_item page_key))

let set_page_token p =
  Lazy.force page := p;
  set_item page_key p

(** The headers and options common to every request: the credentials. A
    pasted token goes in [Authorization]; otherwise the browser sends the
    session cookie by itself, and every request carries the page token. *)
let init ~meth ~headers ?body ?signal () =
  ignore meth;
  let headers =
    (match (token (), !(Lazy.force page)) with
    | Some t, _ -> [ ("Authorization", "Bearer " ^ t) ]
    | None, Some p -> [ ("X-Coalesce-Page-Token", p) ]
    | None, None -> [])
    @ headers
  in
  Ojs.obj
    (Array.of_list
       ([
          ("method", str meth);
          ("headers", Ojs.obj (Array.of_list (List.map (fun (k, v) -> (k, str v)) headers)));
          ("credentials", str "same-origin");
        ]
       @ (match body with Some b -> [ ("body", b) ] | None -> [])
       @ match signal with Some s -> [ ("signal", s) ] | None -> []))

(** Start fetch(); [k] gets the Response object, or the failure. *)
let raw_fetch ~url init (k : (Ojs.t, string) result -> unit) =
  match Ojs.call (window ()) "fetch" [| str url; init |] with
  | p -> then_ p (fun resp -> k (Ok resp)) (fun e -> k (Error (error_text e)))
  | exception e -> k (Error (Printexc.to_string e))

let status resp = Ojs.int_of_js (Ojs.get_prop_ascii resp "status")

let fetch (r : Api.request) (k : Api.response -> unit) =
  let body, ctype =
    match r.body with
    | Api.No_body -> (None, [])
    | Api.Json j -> (Some (str (J.to_string j)), [ ("Content-Type", "application/json") ])
    | Api.Blob o -> (Some (Vdom_blit.extract_js_object o), [ ("Content-Type", "application/octet-stream") ])
  in
  let if_match = match r.if_match with Some e -> [ ("If-Match", "\"" ^ e ^ "\"") ] | None -> [] in
  let init = init ~meth:(Api.meth_to_string r.meth) ~headers:(ctype @ if_match) ?body () in
  raw_fetch ~url:(Api.url r) init (function
    | Error e -> k { status = 0; text = e }
    | Ok resp ->
        then_
          (Ojs.call resp "text" [||])
          (fun t -> k { status = status resp; text = Ojs.string_of_js t })
          (fun e -> k { status = 0; text = error_text e }))

(* ---------- Live updates (GET /api/v1/events, SPEC §9.2) ---------- *)

(* EventSource cannot send the Authorization header: read the stream with
   fetch() and a streaming body, and decode it with Coalesce_api.Sse. One
   stream at a time; [live_gen] tells a closed stream's late callbacks to
   stay silent. *)

let live_gen = ref 0
let live_abort = ref Ojs.null

let after ms f = ignore (Ojs.call (window ()) "setTimeout" [| Ojs.fun_to_js 1 (fun _ -> f ()); Ojs.int_to_js ms |])

let live_close () =
  incr live_gen;
  if not (Ojs.is_null !live_abort) then (try ignore (Ojs.call !live_abort "abort" [||]) with _ -> ());
  live_abort := Ojs.null

let live_open ~(on_event : V1.Live.t -> unit) ~(on_closed : Api.response -> unit) =
  live_close ();
  let gen = !live_gen in
  let current () = gen = !live_gen in
  let controller = Ojs.new_obj (Ojs.get_prop_ascii Ojs.global "AbortController") [||] in
  live_abort := controller;
  let closed r =
    if current () then begin
      live_abort := Ojs.null;
      on_closed r
    end
  in
  let init =
    init ~meth:"GET" ~headers:[ ("Accept", "text/event-stream") ] ~signal:(Ojs.get_prop_ascii controller "signal") ()
  in
  raw_fetch ~url:(V1.prefix ^ "/events") init (function
    | Error e -> closed { status = 0; text = e }
    | Ok resp ->
        let st = status resp in
        if st <> 200 then
          then_ (Ojs.call resp "text" [||])
            (fun t -> closed { status = st; text = Ojs.string_of_js t })
            (fun e -> closed { status = st; text = error_text e })
        else
          let reader = Ojs.call (Ojs.get_prop_ascii resp "body") "getReader" [||] in
          let text = Ojs.new_obj (Ojs.get_prop_ascii Ojs.global "TextDecoder") [||] in
          let stream = Ojs.obj [| ("stream", Ojs.bool_to_js true) |] in
          let decoder = Sse.decoder () in
          (* An idle timeout (frpf4jfv): no data at all, not even the
             server's keep-alive comment (every V1.Live.keepalive seconds),
             for three of its intervals since the last chunk: the
             connection is half-open, and is given up as dropped (and so
             reconnected) rather than shown live for ever. Measured from the
             last chunk (the comments included) and checked every interval,
             so it is caught 45 to 60 s after the last one; a window counted
             from the timer's own start caught it only 45 to 90 s after,
             missed by a 55 s freeze in the browser check. *)
          let now () = Ojs.float_of_js (Ojs.call (Ojs.get_prop_ascii Ojs.global "Date") "now" [||]) in
          let last = ref (now ()) in
          let interval_ms = int_of_float (V1.Live.keepalive *. 1000.) in
          let idle_ms = 3. *. V1.Live.keepalive *. 1000. in
          let rec watch () =
            after interval_ms (fun () ->
                if current () then
                  if now () -. !last >= idle_ms then begin
                    live_close ();
                    on_closed { status = 0; text = "the stream went silent" }
                  end
                  else watch ())
          in
          watch ();
          let rec read () =
            then_ (Ojs.call reader "read" [||])
              (fun r ->
                if current () then
                  if Ojs.bool_of_js (Ojs.get_prop_ascii r "done") then closed { status = 200; text = "the stream ended" }
                  else begin
                    last := now ();
                    let chunk = Ojs.string_of_js (Ojs.call text "decode" [| Ojs.get_prop_ascii r "value"; stream |]) in
                    let events, failed = Sse.feed decoder chunk in
                    List.iter
                      (fun e ->
                        match V1.Live.of_sse e with
                        | Ok ev -> if current () then on_event ev
                        | Error _ -> () (* a malformed event: skip it *))
                      events;
                    (* Past the decoder's bounds (bgpv2ctd): the stream
                       is given up, as one that ended. *)
                    match failed with
                    | Some why -> closed { status = 0; text = "the stream: " ^ why }
                    | None -> read ()
                  end)
              (fun e -> closed { status = 0; text = error_text e })
          in
          read ())


(** Fetch an artifact with the credentials and hand it to the user as a
    file: an object URL, clicked through a temporary download link. *)
let download (r : Api.request) filename (k : Api.response -> unit) =
  raw_fetch ~url:(Api.url r) (init ~meth:"GET" ~headers:[] ()) (function
    | Error e -> k { status = 0; text = e }
    | Ok resp ->
        let st = status resp in
        if st < 200 || st >= 300 then
          then_ (Ojs.call resp "text" [||])
            (fun t -> k { status = st; text = Ojs.string_of_js t })
            (fun e -> k { status = 0; text = error_text e })
        else
          then_ (Ojs.call resp "blob" [||])
            (fun blob ->
              let url = Ojs.get_prop_ascii (window ()) "URL" in
              let href = Ojs.call url "createObjectURL" [| blob |] in
              let doc = Ojs.get_prop_ascii Ojs.global "document" in
              let a = Ojs.call doc "createElement" [| str "a" |] in
              Ojs.set_prop_ascii a "href" href;
              Ojs.set_prop_ascii a "download" (str filename);
              let body = Ojs.get_prop_ascii doc "body" in
              ignore (Ojs.call body "appendChild" [| a |]);
              ignore (Ojs.call a "click" [||]);
              ignore (Ojs.call body "removeChild" [| a |]);
              ignore
                (Ojs.call (window ()) "setTimeout"
                   [| Ojs.fun_to_js 1 (fun _ -> ignore (Ojs.call url "revokeObjectURL" [| href |])); Ojs.int_to_js 10_000 |]);
              k { status = st; text = "" })
            (fun e -> k { status = 0; text = error_text e }))
