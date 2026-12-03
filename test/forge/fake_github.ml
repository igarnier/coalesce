(* A fake GitHub: the REST subset the forge interface uses, in memory, over
   plain HTTP. Shared by the forge's tests and the agent host's. *)

type pull = {
  number : int;
  mutable title : string;
  mutable body : string;
  branch : string;
  base : string;
  mutable head : string;
  mutable state : string;  (** "open" or "closed" *)
  mutable merged : bool;
}

type t = {
  owner : string;
  repo : string;
  token : string;
  login : string;
  mutable pulls : pull list;
  mutable calls : string list;  (** "METHOD path", latest first *)
  mutable merges : (int * Yojson.Safe.t) list;  (** each merge's request body *)
  mutable deleted : string list;  (** branches deleted *)
  mutable protected : string list;  (** branches GitHub refuses to delete *)
  mutable error_page : bool;  (** answer every request with a large HTML page (a 502) *)
  mutable renamed_from : string option;
  mutable redirect_to : string option;  (** every request answered 301 there (a Location as given) *)
      (** the repository's old name ("owner/old"): its requests answered 301
          to the same path under the current name *)
  mutable mergeable : bool;
  mutable rate_limited : bool;  (** answer 403 with a spent rate limit *)
  mutable refuse_open : bool;  (** refuse a pull request's creation (a 422), every other request answered *)
  mutable reviews : (int * Yojson.Safe.t) list;  (** pull number, review (GitHub's JSON) *)
  mutable line_comments : (int * Yojson.Safe.t) list;
  mutable comments : (int * Yojson.Safe.t) list;
  mutable not_modified : int;  (** 304s answered *)
  mutable requested : (int * string) list;  (** reviews requested: pull, login *)
  mutable next_id : int;
}

let user login = `Assoc [ ("login", `String login) ]

(** Someone reviews pull [n]: its verdict ("APPROVED", "CHANGES_REQUESTED",
    "COMMENTED"), body, and line comments (path, line, body). *)
let review t ~n ~by ~state ?(lines = []) body =
  t.next_id <- t.next_id + 1;
  let rid = t.next_id in
  t.reviews <-
    t.reviews
    @ [
        ( n,
          `Assoc
            [
              ("id", `Int rid); ("user", user by); ("state", `String state); ("body", `String body);
              ("submitted_at", `String (Printf.sprintf "2026-11-23T10:%02d:00Z" (rid mod 60)));
            ] );
      ];
  List.iter
    (fun (path, line, body) ->
      t.next_id <- t.next_id + 1;
      t.line_comments <-
        t.line_comments
        @ [
            ( n,
              `Assoc
                [
                  ("id", `Int t.next_id); ("user", user by); ("body", `String body); ("path", `String path); ("line", `Int line);
                  ("pull_request_review_id", `Int rid);
                  ("created_at", `String (Printf.sprintf "2026-11-23T10:%02d:00Z" (rid mod 60)));
                ] );
          ])
    lines

let comment t ~n ~by body =
  t.next_id <- t.next_id + 1;
  t.comments <-
    t.comments
    @ [
        ( n,
          `Assoc
            [
              ("id", `Int t.next_id); ("user", user by); ("body", `String body);
              ("created_at", `String (Printf.sprintf "2026-11-23T10:%02d:00Z" (t.next_id mod 60)));
            ] );
      ]

let pull_json t p =
  `Assoc
    [
      ("number", `Int p.number);
      ("html_url", `String (Printf.sprintf "https://github.com/%s/%s/pull/%d" t.owner t.repo p.number));
      ("title", `String p.title);
      ("body", `String p.body);
      ("state", `String p.state);
      ("merged_at", if p.merged then `String "2026-11-22T00:00:00Z" else `Null);
      ("head", `Assoc [ ("ref", `String p.branch); ("sha", `String p.head) ]);
      ("base", `Assoc [ ("ref", `String p.base) ]);
    ]

let error status message =
  (status, Some (`Assoc [ ("message", `String message); ("documentation_url", `String "https://docs.github.com") ]))

let handle t meth path query (body : Yojson.Safe.t) =
  let member k = Yojson.Safe.Util.member k body in
  let str k = match member k with `String s -> Some s | _ -> None in
  let find n = List.find_opt (fun p -> p.number = n) t.pulls in
  match (meth, path) with
  | `GET, [ "user" ] -> (200, Some (`Assoc [ ("login", `String t.login) ]))
  | _, "repos" :: o :: r :: _ when o <> t.owner || r <> t.repo -> error 404 "Not Found"
  | `GET, [ "repos"; _; _; "pulls" ] ->
      let first k = Option.bind (List.assoc_opt k query) (fun l -> List.nth_opt l 0) in
      let head = first "head" in
      let state = Option.value (first "state") ~default:"open" in
      let l =
        List.filter
          (fun p ->
            (state = "all" || p.state = state) && match head with Some h -> h = t.owner ^ ":" ^ p.branch | None -> true)
          t.pulls
      in
      (* Newest first, as GitHub's default order (created, descending). *)
      (200, Some (`List (List.map (pull_json t) (List.rev l))))
  | `POST, [ "repos"; _; _; "pulls" ] when t.refuse_open -> error 422 "Validation Failed: refused by the test"
  | `POST, [ "repos"; _; _; "pulls" ] -> (
      match (str "head", str "base", str "title") with
      | Some branch, Some base, Some title ->
          if List.exists (fun p -> p.branch = branch && p.state = "open") t.pulls then
            ( 422,
              Some
                (`Assoc
                  [
                    ("message", `String "Validation Failed");
                    ("errors", `List [ `Assoc [ ("message", `String ("A pull request already exists for " ^ t.owner ^ ":" ^ branch ^ ".")) ] ]);
                  ]) )
          else
            let p =
              {
                number = List.length t.pulls + 1;
                title;
                body = Option.value (str "body") ~default:"";
                branch;
                base;
                head = Digest.to_hex (Digest.string branch);
                state = "open";
                merged = false;
              }
            in
            t.pulls <- t.pulls @ [ p ];
            (201, Some (pull_json t p))
      | _ -> error 422 "Validation Failed")
  | `GET, [ "repos"; _; _; "pulls"; n ] -> (
      match find (int_of_string n) with None -> error 404 "Not Found" | Some p -> (200, Some (pull_json t p)))
  | `GET, [ "repos"; _; _; "pulls"; n; "reviews" ] ->
      (200, Some (`List (List.filter_map (fun (m, r) -> if m = int_of_string n then Some r else None) t.reviews)))
  | `GET, [ "repos"; _; _; "pulls"; n; "comments" ] ->
      (200, Some (`List (List.filter_map (fun (m, r) -> if m = int_of_string n then Some r else None) t.line_comments)))
  | `GET, [ "repos"; _; _; "issues"; n; "comments" ] ->
      (200, Some (`List (List.filter_map (fun (m, r) -> if m = int_of_string n then Some r else None) t.comments)))
  | `POST, [ "repos"; _; _; "pulls"; n; "requested_reviewers" ] -> (
      match find (int_of_string n) with
      | None -> error 404 "Not Found"
      | Some p -> (
          match member "reviewers" with
          | `List l ->
              t.requested <- t.requested @ List.filter_map (function `String s -> Some (p.number, s) | _ -> None) l;
              (201, Some (pull_json t p))
          | _ -> error 422 "Validation Failed"))
  | `POST, [ "repos"; _; _; "issues"; n; "comments" ] -> (
      match str "body" with
      | Some b ->
          comment t ~n:(int_of_string n) ~by:t.login b;
          (201, Some (`Assoc [ ("id", `Int t.next_id) ]))
      | None -> error 422 "Validation Failed")
  | `PATCH, [ "repos"; _; _; "pulls"; n ] -> (
      match find (int_of_string n) with
      | None -> error 404 "Not Found"
      | Some p ->
          Option.iter (fun s -> p.title <- s) (str "title");
          Option.iter (fun s -> p.body <- s) (str "body");
          (200, Some (pull_json t p)))
  | `PUT, [ "repos"; _; _; "pulls"; n; "merge" ] -> (
      match find (int_of_string n) with
      | None -> error 404 "Not Found"
      | Some p when p.state <> "open" || not t.mergeable -> error 405 "Pull Request is not mergeable"
      | Some p when str "sha" <> None && str "sha" <> Some p.head -> error 409 "Head branch was modified. Review and try the merge again."
      | Some p ->
          t.merges <- (p.number, body) :: t.merges;
          p.merged <- true;
          p.state <- "closed";
          (200, Some (`Assoc [ ("merged", `Bool true); ("sha", `String "squashed"); ("message", `String "Pull Request successfully merged") ])))
  | `DELETE, "repos" :: _ :: _ :: "git" :: "refs" :: "heads" :: branch ->
      let b = String.concat "/" branch in
      if List.mem b t.protected then error 422 "Cannot delete this protected branch"
      else if List.mem b t.deleted then error 422 "Reference does not exist"
      else (
        t.deleted <- b :: t.deleted;
        (204, None))
  | _ -> error 404 "Not Found"

(** Serve a fake GitHub for [owner/repo] on a local port, calling [f] with
    it and its API base URL. *)
let with_github ?(token = "gh-token") ?(login = "coalesce-bot") ~sw ~net ~owner ~repo f =
  let t =
    {
      owner;
      repo;
      token;
      login;
      pulls = [];
      calls = [];
      merges = [];
      deleted = [];
      protected = [];
      error_page = false;
      renamed_from = None;
      redirect_to = None;
      mergeable = true;
      rate_limited = false;
      refuse_open = false;
      reviews = [];
      line_comments = [];
      comments = [];
      not_modified = 0;
      requested = [];
      next_id = 100;
    }
  in
  let socket = Eio.Net.listen ~sw ~backlog:16 ~reuse_addr:true net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> assert false in
  let callback _conn req body : Cohttp_eio.Server.response_action =
    let uri = Uri.of_string (Http.Request.resource req) in
    let path = String.split_on_char '/' (Uri.path uri) |> List.filter (( <> ) "") |> List.map Uri.pct_decode in
    let meth = Http.Request.meth req in
    t.calls <- (Http.Method.to_string meth ^ " " ^ Uri.path uri) :: t.calls;
    let text = try Eio.Buf_read.(parse_exn take_all) body ~max_size:1_000_000 with _ -> "" in
    let json = try Yojson.Safe.from_string text with _ -> `Null in
    let headers = Http.Request.headers req in
    let path_s = Uri.path uri in
    let old_prefix = match t.renamed_from with Some o -> Some ("/repos/" ^ o ^ "/") | None -> None in
    match old_prefix with
    | _ when t.redirect_to <> None ->
        `Response
          (Cohttp_eio.Server.respond_string ~status:(Http.Status.of_int 301)
             ~headers:(Http.Header.of_list [ ("location", Option.get t.redirect_to) ])
             ~body:"" ())
    | Some pre when String.starts_with ~prefix:pre path_s ->
        let rest = String.sub path_s (String.length pre) (String.length path_s - String.length pre) in
        `Response
          (Cohttp_eio.Server.respond_string ~status:(Http.Status.of_int 301)
             ~headers:(Http.Header.of_list [ ("location", "/repos/" ^ t.owner ^ "/" ^ t.repo ^ "/" ^ rest) ])
             ~body:"" ())
    | _ ->
    if t.error_page then
      `Response
        (Cohttp_eio.Server.respond_string ~status:(Http.Status.of_int 502)
           ~headers:(Http.Header.of_list [ ("content-type", "text/html") ])
           ~body:("<html><body>" ^ String.make (100 * 1024) 'x' ^ "</body></html>")
           ())
    else
    let status, j, extra =
      if Http.Header.get headers "authorization" <> Some ("Bearer " ^ token) then
        let s, j = error 401 "Bad credentials" in
        (s, j, [])
      else if t.rate_limited then
        let s, j = error 403 "API rate limit exceeded" in
        (s, j, [ ("x-ratelimit-remaining", "0"); ("x-ratelimit-reset", string_of_int (int_of_float (Unix.gettimeofday ()) + 60)) ])
      else
        let s, j = handle t meth path (Uri.query uri) json in
        (* ETags on GETs: the answer's digest; If-None-Match it, a 304. *)
        match (meth, j) with
        | `GET, Some j when s = 200 ->
            let etag = "\"" ^ Digest.to_hex (Digest.string (Yojson.Safe.to_string j)) ^ "\"" in
            if Http.Header.get headers "if-none-match" = Some etag then (
              t.not_modified <- t.not_modified + 1;
              (304, None, [ ("etag", etag) ]))
            else (s, Some j, [ ("etag", etag) ])
        | _ -> (s, j, [])
    in
    `Response
      (Cohttp_eio.Server.respond_string ~status:(Http.Status.of_int status)
         ~headers:(Http.Header.of_list (("content-type", "application/json") :: extra))
         ~body:(match j with Some j -> Yojson.Safe.to_string j | None -> "")
         ())
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      Cohttp_eio.Server.run socket (Cohttp_eio.Server.make_response_action ~callback ()) ~on_error:(fun _ -> ()));
  f t (Printf.sprintf "http://127.0.0.1:%d" port)
