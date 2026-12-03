(* GitHub's REST API (https://docs.github.com/en/rest), the forge interface's
   first implementation. Written from GitHub's documentation; HTTPS in
   process (tls-eio, the system's CA certificates), so that the token stays
   in this process: never in a command line or an environment. *)

open Forge

let default_api = "https://api.github.com"

(* ---------- HTTPS ---------- *)

(* TLS: {!Https}. *)

(* ---------- Requests ---------- *)

type client = {
  http : Cohttp_eio.Client.t;
  api : string;
  token : string;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  deadline : float;  (** a request's, in seconds *)
  cache : (string, string * Yojson.Safe.t) Hashtbl.t;
      (** GET path -> its ETag and answer: asked again with If-None-Match,
          a 304 costs no rate limit; at most [max_cached], the oldest
          entry dropped first (pgp27de4) *)
  cached_order : string Queue.t;  (** the cache's paths, oldest first *)
  max_cached : int;
}

let remember c path entry =
  if not (Hashtbl.mem c.cache path) then begin
    Queue.add path c.cached_order;
    if Queue.length c.cached_order > c.max_cached then Hashtbl.remove c.cache (Queue.pop c.cached_order)
  end;
  Hashtbl.replace c.cache path entry

let headers ?etag c ~body =
  Http.Header.of_list
    ((match etag with Some e -> [ ("if-none-match", e) ] | None -> [])
    @ [
       ("authorization", "Bearer " ^ c.token);
       ("accept", "application/vnd.github+json");
       ("x-github-api-version", "2022-11-28");
       ("user-agent", "coalesce");
     ]
    @ if body then [ ("content-type", "application/json") ] else [])

(* GitHub's own text in an error, at most 1 KiB (pgp27de4): an error page
   (HTML, up to 16 MiB) must not reach a note whole. Cut at a character's
   start, said. *)
let max_said = 1024

let cut s = Coalesce_core.Text.cut ~max:max_said ~marker:" … (cut)" (String.trim s)

let message_of text =
  cut @@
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

(* [path] is already encoded. A redirect (pgp27de4) is followed for a read
   only, to the same host, scheme and port, at most 3 times; a write's is
   an error naming where it points, so that nothing is done twice or
   elsewhere (a renamed repository: one clear note). Where it points is
   GitHub's text, in the host's note: a code span it cannot close. *)
let port_of u = match (Uri.port u, Uri.scheme u) with Some p, _ -> Some p | None, Some "https" -> Some 443 | None, Some "http" -> Some 80 | None, _ -> None
let rec call ?(hops = 0) ?at c meth ?body path =
  let uri = match at with Some u -> u | None -> Uri.of_string (c.api ^ path) in
  let cached = if meth = `GET then Hashtbl.find_opt c.cache path else None in
  match
    Coalesce_request.Guard.run ~peer:Https.peer_failure @@ fun () ->
    (* Within a deadline (pgp27de4): a stalled GitHub blocks neither the
       forge's loop nor a session's steps after a turn. *)
    Coalesce_request.Deadline.within c.deadline @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    let headers = headers ?etag:(Option.map fst cached) c ~body:(body <> None) in
    let body = Option.map (fun b -> Cohttp_eio.Body.of_string (Yojson.Safe.to_string b)) body in
    let resp, rbody = Cohttp_eio.Client.call c.http ~sw ~headers ?body meth uri in
    let text = Eio.Buf_read.(parse_exn take_all) rbody ~max_size:(16 * 1024 * 1024) in
    (resp, text)
  with
  | Ok None -> Error (Other (Printf.sprintf "GitHub: no answer within %.0f s" c.deadline))
  (* Its exceptions sorted (Guard): the peer's (the network, TLS), the
     call's error; anything else, a bug of ours said as one, then an error
     of this call too, never an exception out of the host's loops
     (84jyqfmf §2.7, §6). *)
  | Error (Peer m) -> Error (Other ("GitHub unreachable: " ^ m))
  | Error (Unexpected m) -> Error (Other ("GitHub: unexpected: " ^ m))
  | Ok (Some (resp, text)) -> (
      let status = Http.Status.to_int (Http.Response.status resp) in
      let header k = Http.Header.get (Http.Response.headers resp) k in
      let json () = try Ok (Yojson.Safe.from_string text) with _ -> Error (Other ("GitHub: not JSON: " ^ cut text)) in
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
      | 304 -> ( match cached with Some (_, j) -> Ok j | None -> Error (Other "GitHub: 304 without a cached answer"))
      | 204 -> Ok `Null
      | 200 when meth = `GET -> (
          match json () with
          | Ok j as r ->
              Option.iter (fun e -> remember c path (e, j)) (header "etag");
              r
          | e -> e)
      | s when s >= 200 && s < 300 -> json ()
      | (403 | 429) when rate_limited () <> None -> Error (Option.get (rate_limited ()))
      | 401 | 403 -> Error (Unauthorized (message_of text))
      | 404 -> Error (Not_found (message_of text))
      | 405 | 409 | 422 -> Error (Conflict (message_of text))
      | 301 | 302 | 303 | 307 | 308 -> (
          let api = Uri.of_string c.api in
          match header "location" with
          | None -> Error (Other (Printf.sprintf "GitHub answered %d without a location" status))
          | Some loc ->
              let target = Uri.resolve "" uri (Uri.of_string loc) in
              if meth <> `GET then
                Error
                  (Other
                     (Printf.sprintf
                        "GitHub: this has moved (to %s), not followed for a write: the repository may have been renamed (update the project's repository URL)"
                        (code_span (cut loc))))
              else if hops >= 3 then Error (Other "GitHub: more than 3 redirects, not followed")
              else if Uri.host target <> Uri.host api || Uri.scheme target <> Uri.scheme api || port_of target <> port_of api then
                Error (Other (Printf.sprintf "GitHub: redirected elsewhere (%s), not followed" (code_span (cut loc))))
              else call ~hops:(hops + 1) ~at:target c meth path)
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
let make ?(api = default_api) ?(insecure_http_for_tests = false) ?(deadline = Coalesce_request.Deadline.request) ?(max_cached = 256) ~net ~clock ~token repository =
  let api = if String.ends_with ~suffix:"/" api then String.sub api 0 (String.length api - 1) else api in
  (* The token goes over https only (pgp27de4): an http API, which would
     send it in clear, only for the tests' fake, said so. *)
  if (not (String.starts_with ~prefix:"https://" api)) && not insecure_http_for_tests then
    invalid_arg ("GitHub's API must be https (the token would go in clear): " ^ api);
  let https = if String.starts_with ~prefix:"https:" api then Some Https.connect else None in
  let c =
    {
      http = Cohttp_eio.Client.make ~https net;
      api;
      token;
      clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
      deadline;
      cache = Hashtbl.create 16;
      cached_order = Queue.create ();
      max_cached;
    }
  in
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
  let changes ~branch =
    let q =
      Uri.encoded_of_query
        [ ("head", [ owner ^ ":" ^ branch ]); ("state", [ "all" ]); ("sort", [ "created" ]); ("direction", [ "desc" ]) ]
    in
    let* j = call c `GET (pulls ^ "?" ^ q) in
    match j with
    | `List ps ->
        List.fold_right (fun p acc -> let* l = acc in let* ch = change_of_json p in Ok (ch :: l)) ps (Ok [])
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
    (* Already gone: a 404, or GitHub's 422 "Reference does not exist".
       Another refusal (a protected branch: 422 "Cannot delete…") is an
       error, not done (pgp27de4). *)
    | Error (Not_found _) -> Ok ()
    | Error (Conflict m) when String.starts_with ~prefix:"Reference does not exist" m -> Ok ()
    | Error e -> Error e
  in
  (* A pull request's page: https://github.com/<owner>/<repo>/pull/<n>,
     of this repository only. *)
  let change_number url =
    match String.split_on_char '/' url with
    | [ "https:"; ""; "github.com"; o; r; "pull"; n ]
      when String.equal (String.lowercase_ascii (o ^ "/" ^ r)) (String.lowercase_ascii repository) -> (
        match int_of_string_opt n with Some k when k > 0 -> Some k | _ -> None)
    | _ -> None
  in
  let get_change n =
    let* j = call c `GET (Printf.sprintf "%s/%d" pulls n) in
    change_of_json j
  in
  (* Every page of a list (100 at a time). *)
  let all path =
    let rec go page acc =
      let sep = if String.contains path '?' then "&" else "?" in
      let* j = call c `GET (Printf.sprintf "%s%sper_page=100&page=%d" path sep page) in
      match j with
      | `List l when List.length l = 100 -> go (page + 1) (acc @ l)
      | `List l -> Ok (acc @ l)
      | _ -> Error (Other "GitHub: expected a list")
    in
    go 1 []
  in
  let events ch =
    let open Yojson.Safe.Util in
    let str k j = match member k j with `String s -> s | _ -> "" in
    let login j = match member "user" j with `Assoc _ as u -> str "login" u | _ -> "" in
    let int_opt k j = match member k j with `Int n -> Some n | _ -> None in
    let id prefix j = match member "id" j with `Int n -> Printf.sprintf "%s%d" prefix n | `Intlit s -> prefix ^ s | _ -> prefix in
    let* reviews = all (Printf.sprintf "%s/%d/reviews" pulls ch.number) in
    let* line = all (Printf.sprintf "%s/%d/comments" pulls ch.number) in
    let* issue = all (Printf.sprintf "%s/issues/%d/comments" repo ch.number) in
    let line_of j = { path = str "path" j; line = (match int_opt "line" j with Some _ as l -> l | None -> int_opt "original_line" j); body = str "body" j } in
    let in_review j = int_opt "pull_request_review_id" j in
    let review_events =
      List.filter_map
        (fun r ->
          let verdict =
            match str "state" r with
            | "APPROVED" -> Some Approved
            | "CHANGES_REQUESTED" -> Some Changes_requested
            | "COMMENTED" -> Some Commented
            | "DISMISSED" -> Some Dismissed
            | _ -> None (* PENDING: not submitted *)
          in
          Option.map
            (fun verdict ->
              let rid = int_opt "id" r in
              let comments = List.filter_map (fun j -> if in_review j = rid && rid <> None then Some (line_of j) else None) line in
              ( str "submitted_at" r,
                Review { id = id "r" r; author = login r; verdict; body = str "body" r; comments } ))
            verdict)
        reviews
    in
    (* Line comments of no review we list (replies), and comments. *)
    let review_ids = List.filter_map (fun r -> int_opt "id" r) reviews in
    let loose =
      List.filter_map
        (fun j ->
          match in_review j with
          | Some r when List.mem r review_ids -> None
          | _ -> Some (str "created_at" j, Comment { id = id "l" j; author = login j; body = str "body" j; at = Some (line_of j) }))
        line
    in
    let comments = List.map (fun j -> (str "created_at" j, Comment { id = id "c" j; author = login j; body = str "body" j; at = None })) issue in
    (* Oldest first: GitHub's timestamps are ISO 8601, in UTC. *)
    Ok (List.map snd (List.stable_sort (fun (a, _) (b, _) -> compare a b) (review_events @ loose @ comments)))
  in
  let request_review ch ~logins =
    if logins = [] then Ok ()
    else
      let* _ =
        call c `POST
          (Printf.sprintf "%s/%d/requested_reviewers" pulls ch.number)
          ~body:(`Assoc [ ("reviewers", `List (List.map (fun l -> `String l) logins)) ])
      in
      Ok ()
  in
  let comment ch body =
    let* _ = call c `POST (Printf.sprintf "%s/issues/%d/comments" repo ch.number) ~body:(`Assoc [ ("body", `String body) ]) in
    Ok ()
  in
  {
    name = "github";
    repository;
    whoami;
    request_review;
    comment;
    find_change;
    changes;
    get_change;
    change_number;
    events;
    open_change;
    update_change;
    merge;
    delete_branch;
  }
