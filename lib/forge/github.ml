(* GitHub's REST API (https://docs.github.com/en/rest), the forge interface's
   first implementation. Written from GitHub's documentation; HTTPS in
   process (tls-eio, the system's CA certificates), so that the token stays
   in this process: never in a command line or an environment. *)

open Forge

let default_api = "https://api.github.com"

(* ---------- HTTPS ---------- *)

let rng_ready = lazy (Mirage_crypto_rng_unix.use_default ())

(** The HTTPS hook of a cohttp-eio client: TLS over the connection,
    checked against the system's CA certificates. *)
let https () =
  Lazy.force rng_ready;
  let authenticator =
    match Ca_certs.authenticator () with Ok a -> a | Error (`Msg m) -> failwith ("CA certificates: " ^ m)
  in
  let config = match Tls.Config.client ~authenticator () with Ok c -> c | Error (`Msg m) -> failwith ("TLS: " ^ m) in
  fun uri raw ->
    let host =
      Option.bind (Uri.host uri) (fun h -> Result.to_option (Result.bind (Domain_name.of_string h) Domain_name.host))
    in
    Tls_eio.client_of_flow config ?host raw

(* ---------- Requests ---------- *)

type client = { http : Cohttp_eio.Client.t; api : string; token : string; clock : float Eio.Time.clock_ty Eio.Resource.t }

let headers c ~body =
  Http.Header.of_list
    ([
       ("authorization", "Bearer " ^ c.token);
       ("accept", "application/vnd.github+json");
       ("x-github-api-version", "2022-11-28");
       ("user-agent", "coalesce");
     ]
    @ if body then [ ("content-type", "application/json") ] else [])

let message_of text =
  match Yojson.Safe.from_string text with
  | `Assoc l -> (
      match List.assoc_opt "message" l with
      | Some (`String m) -> (
          (* Validation failures say what in [errors]. *)
          match List.assoc_opt "errors" l with
          | Some (`List (`Assoc e :: _)) -> (
              match List.assoc_opt "message" e with Some (`String d) -> m ^ ": " ^ d | _ -> m)
          | _ -> m)
      | _ -> String.trim text)
  | _ -> String.trim text
  | exception _ -> String.trim text

(* [path] is already encoded. *)
let call c meth ?body path =
  let uri = Uri.of_string (c.api ^ path) in
  match
    Eio.Switch.run @@ fun sw ->
    let headers = headers c ~body:(body <> None) in
    let body = Option.map (fun b -> Cohttp_eio.Body.of_string (Yojson.Safe.to_string b)) body in
    let resp, rbody = Cohttp_eio.Client.call c.http ~sw ~headers ?body meth uri in
    let text = Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(16 * 1024 * 1024) in
    (resp, text)
  with
  | exception (Eio.Io _ as e) -> Error (Other ("GitHub unreachable: " ^ Printexc.to_string e))
  | exception (Unix.Unix_error _ as e) -> Error (Other ("GitHub unreachable: " ^ Printexc.to_string e))
  | exception Failure m -> Error (Other ("GitHub: " ^ m))
  | exception (Tls_eio.Tls_failure _ as e) -> Error (Other ("GitHub: TLS: " ^ Printexc.to_string e))
  | resp, text -> (
      let status = Http.Status.to_int (Http.Response.status resp) in
      let header k = Http.Header.get (Http.Response.headers resp) k in
      let json () = try Ok (Yojson.Safe.from_string text) with _ -> Error (Other ("GitHub: not JSON: " ^ text)) in
      (* Rate limits: the primary one says when it resets; the secondary
         ones say how long to wait (Retry-After). *)
      let rate_limited () =
        match (header "retry-after", header "x-ratelimit-remaining", header "x-ratelimit-reset") with
        | Some s, _, _ -> Option.map (fun s -> Rate_limited s) (float_of_string_opt s)
        | None, Some "0", Some reset ->
            Option.map (fun r -> Rate_limited (Float.max 1. (r -. Eio.Time.now c.clock))) (float_of_string_opt reset)
        | _ -> None
      in
      match status with
      | 204 -> Ok `Null
      | s when s >= 200 && s < 300 -> json ()
      | (403 | 429) when rate_limited () <> None -> Error (Option.get (rate_limited ()))
      | 401 | 403 -> Error (Unauthorized (message_of text))
      | 404 -> Error (Not_found (message_of text))
      | 405 | 409 | 422 -> Error (Conflict (message_of text))
      | s -> Error (Other (Printf.sprintf "GitHub answered %d: %s" s (message_of text))))

(* ---------- Decoding ---------- *)

let ( let* ) = Result.bind

let change_of_json j =
  let open Yojson.Safe.Util in
  try
    let merged = match member "merged_at" j with `Null -> false | _ -> true in
    Ok
      {
        number = member "number" j |> to_int;
        url = member "html_url" j |> to_string;
        title = member "title" j |> to_string;
        branch = member "head" j |> member "ref" |> to_string;
        head = member "head" j |> member "sha" |> to_string;
        base = member "base" j |> member "ref" |> to_string;
        state = (if merged then Merged else match member "state" j with `String "open" -> Open | _ -> Closed);
      }
  with Type_error (m, _) | Undefined (m, _) -> Error (Other ("GitHub: unexpected pull request: " ^ m))

(* ---------- The interface ---------- *)

let enc = Uri.pct_encode ~component:`Path

(** A client for [repository] ("owner/repo") on GitHub, or on GitHub
    Enterprise with its [api] (e.g. https://ghe.example.com/api/v3). *)
let make ?(api = default_api) ~net ~clock ~token repository =
  let api = if String.ends_with ~suffix:"/" api then String.sub api 0 (String.length api - 1) else api in
  let https = if String.starts_with ~prefix:"https:" api then Some (https ()) else None in
  let c = { http = Cohttp_eio.Client.make ~https net; api; token; clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t) } in
  let owner = List.hd (String.split_on_char '/' repository) in
  let repo = "/repos/" ^ String.concat "/" (List.map enc (String.split_on_char '/' repository)) in
  let pulls = repo ^ "/pulls" in
  let whoami () =
    let* j = call c `GET "/user" in
    match Yojson.Safe.Util.member "login" j with `String l -> Ok l | _ -> Error (Other "GitHub: no login in /user")
  in
  let find_change ~branch =
    let q = Uri.encoded_of_query [ ("head", [ owner ^ ":" ^ branch ]); ("state", [ "open" ]) ] in
    let* j = call c `GET (pulls ^ "?" ^ q) in
    match j with
    | `List (p :: _) -> Result.map Option.some (change_of_json p)
    | `List [] -> Ok None
    | _ -> Error (Other "GitHub: unexpected list of pull requests")
  in
  let open_change ~branch ~base ~title ~body =
    let* j =
      call c `POST pulls
        ~body:(`Assoc [ ("title", `String title); ("head", `String branch); ("base", `String base); ("body", `String body) ])
    in
    change_of_json j
  in
  let update_change ch ?title ?body () =
    let fields =
      List.filter_map Fun.id
        [ Option.map (fun t -> ("title", `String t)) title; Option.map (fun b -> ("body", `String b)) body ]
    in
    if fields = [] then Ok ch
    else
      let* j = call c `PATCH (Printf.sprintf "%s/%d" pulls ch.number) ~body:(`Assoc fields) in
      change_of_json j
  in
  let merge ch ~title ~message =
    let* _ =
      call c `PUT
        (Printf.sprintf "%s/%d/merge" pulls ch.number)
        ~body:
          (`Assoc
            [
              ("merge_method", `String "squash");
              ("commit_title", `String title);
              ("commit_message", `String message);
              (* Only what was reviewed: refused if the branch moved since. *)
              ("sha", `String ch.head);
            ])
    in
    Ok ()
  in
  let delete_branch branch =
    let path = repo ^ "/git/refs/heads/" ^ String.concat "/" (List.map enc (String.split_on_char '/' branch)) in
    match call c `DELETE path with
    | Ok _ -> Ok ()
    (* Already gone (GitHub answers 422 "Reference does not exist"). *)
    | Error (Not_found _ | Conflict _) -> Ok ()
    | Error e -> Error e
  in
  { name = "github"; repository; whoami; find_change; open_change; update_change; merge; delete_branch }
