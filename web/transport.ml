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

let token_key = "coalesce.token"
let project_key = "coalesce.project"
let token () = get_item token_key
let set_token t = set_item token_key t

(* ---------- URL fragment ---------- *)

let location () = Ojs.get_prop_ascii (window ()) "location"
let hash () = Ojs.string_of_js (Ojs.get_prop_ascii (location ()) "hash")
let set_hash h = Ojs.set_prop_ascii (location ()) "hash" (str h)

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

(** The headers and options common to every request: the credentials. *)
let init ~meth ~headers ?body ?signal () =
  let headers =
    (match token () with Some t -> [ ("Authorization", "Bearer " ^ t) ] | None -> []) @ headers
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
