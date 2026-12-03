(* The forge interface's GitHub client against a fake GitHub. *)

open Coalesce_forge

let repository_of_url () =
  let check url expected =
    Alcotest.(check (option string)) url expected (Forge.repository_of_url ~host:"github.com" url)
  in
  check "https://github.com/o/r" (Some "o/r");
  check "https://github.com/o/r.git" (Some "o/r");
  check "https://github.com/o/r/" (Some "o/r");
  check "git@github.com:o/r.git" (Some "o/r");
  check "ssh://git@github.com/o/r.git" (Some "o/r");
  check "https://gitlab.com/o/r" None;
  check "/srv/git/r.git" None;
  check "https://github.com/o" None

(* Another client of the same fake GitHub, made by the test (a repository
   by another name, another cache bound). *)
let another : (?max_cached:int -> string -> Forge.t) ref = ref (fun ?max_cached:_ _ -> assert false)

let with_client ?token f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  Fake_github.with_github ~sw ~net ~owner:"o" ~repo:"r" @@ fun fake api ->
  let token = Option.value token ~default:"gh-token" in
  let forge = Github.make ~api ~insecure_http_for_tests:true ~net ~clock:(Eio.Stdenv.clock env) ~token "o/r" in
  (another := fun ?max_cached r -> Github.make ~api ~insecure_http_for_tests:true ?max_cached ~net ~clock:(Eio.Stdenv.clock env) ~token r);
  f fake forge

let ok = function Ok x -> x | Error e -> Alcotest.fail (Forge.error_to_string e)

let changes () =
  with_client @@ fun fake forge ->
  Alcotest.(check string) "whoami" "coalesce-bot" (ok (forge.whoami ()));
  Alcotest.(check bool) "none yet" true (ok (forge.find_change ~branch:"coalesce/t1") = None);
  let ch = ok (forge.open_change ~branch:"coalesce/t1" ~base:"main" ~title:"Paint the shed" ~body:"Task t1.") in
  Alcotest.(check int) "number" 1 ch.number;
  Alcotest.(check string) "url" "https://github.com/o/r/pull/1" ch.url;
  Alcotest.(check string) "branch" "coalesce/t1" ch.branch;
  Alcotest.(check bool) "open" true (ch.state = Forge.Open);
  (match forge.find_change ~branch:"coalesce/t1" with
  | Ok (Some c) -> Alcotest.(check int) "found" 1 c.number
  | _ -> Alcotest.fail "not found");
  (* Opening it again: GitHub's validation failure, with its reason. *)
  (match forge.open_change ~branch:"coalesce/t1" ~base:"main" ~title:"x" ~body:"" with
  | Error (Forge.Conflict m) ->
      Alcotest.(check bool) "says why" true (String.length m > 0 && String.ends_with ~suffix:"coalesce/t1." m)
  | _ -> Alcotest.fail "expected a conflict");
  let ch = ok (forge.update_change ch ~title:"Paint the shed red" ()) in
  Alcotest.(check string) "updated" "Paint the shed red" ch.title;
  (* Squash, only what was reviewed. *)
  fake.mergeable <- false;
  (match forge.merge ch ~title:"t" ~message:"m" with Error (Forge.Conflict _) -> () | _ -> Alcotest.fail "not mergeable");
  fake.mergeable <- true;
  (match forge.merge { ch with head = "moved" } ~title:"t" ~message:"m" with
  | Error (Forge.Conflict _) -> ()
  | _ -> Alcotest.fail "the branch moved");
  ok (forge.merge ch ~title:"Paint the shed (t1)" ~message:"Coalesce-Task: t1");
  (match fake.merges with
  | [ (1, body) ] ->
      let s k = Yojson.Safe.Util.(member k body |> to_string) in
      Alcotest.(check string) "squash" "squash" (s "merge_method");
      Alcotest.(check string) "title" "Paint the shed (t1)" (s "commit_title");
      Alcotest.(check string) "the reviewed head" ch.head (s "sha")
  | _ -> Alcotest.fail "one merge expected");
  Alcotest.(check bool) "no longer open" true (ok (forge.find_change ~branch:"coalesce/t1") = None);
  (* Its changes in any state, newest first (80f2dfbq, B3): merged; then a
     second one opened on the same branch, newest. *)
  (match ok (forge.changes ~branch:"coalesce/t1") with
  | [ c ] -> Alcotest.(check bool) "changes: the merged one" true (c.number = 1 && c.state = Forge.Merged)
  | l -> Alcotest.failf "changes: %d" (List.length l));
  let ch2 = ok (forge.open_change ~branch:"coalesce/t1" ~base:"main" ~title:"Again" ~body:"") in
  (match ok (forge.changes ~branch:"coalesce/t1") with
  | [ a; b ] -> Alcotest.(check bool) "  newest first: open, then merged" true (a.number = ch2.number && a.state = Forge.Open && b.number = 1 && b.state = Forge.Merged)
  | l -> Alcotest.failf "changes: %d" (List.length l));
  Alcotest.(check bool) "  another branch's: none" true (ok (forge.changes ~branch:"coalesce/t9") = []);
  ok (forge.delete_branch "coalesce/t1");
  Alcotest.(check (list string)) "deleted" [ "coalesce/t1" ] fake.deleted;
  ok (forge.delete_branch "coalesce/t1");
  Alcotest.(check bool) "the branch's slash kept in the path" true
    (List.mem "DELETE /repos/o/r/git/refs/heads/coalesce/t1" fake.calls);
  (* A protected branch's refusal is an error, not "already gone"
     (pgp27de4). *)
  fake.protected <- [ "coalesce/kept" ];
  (match forge.delete_branch "coalesce/kept" with
  | Error (Forge.Conflict m) -> Alcotest.(check bool) ("refused: " ^ m) true (String.length m > 0)
  | Ok () -> Alcotest.fail "a protected branch: taken as deleted"
  | Error e -> Alcotest.fail (Forge.error_to_string e));
  (* An error page (HTML, 100 KiB): its text at most 1 KiB, said as cut. *)
  fake.error_page <- true;
  (match forge.whoami () with
  | Ok _ -> Alcotest.fail "an error page: accepted"
  | Error e ->
      let m = Forge.error_to_string e in
      Alcotest.(check bool) (Printf.sprintf "cut (%d bytes)" (String.length m)) true (String.length m < 1200 && String.ends_with ~suffix:"(cut)" m));
  fake.error_page <- false;
  (* A renamed repository (pgp27de4): a read follows the redirect; a write
     does not, and says where it points. *)
  fake.renamed_from <- Some "o/old";
  let old = !another "o/old" in
  Alcotest.(check bool) "a read, followed" true (Result.is_ok (old.find_change ~branch:"coalesce/none"));
  (match old.open_change ~branch:"coalesce/t9" ~base:"main" ~title:"x" ~body:"" with
  | Error (Forge.Other m) -> Alcotest.(check bool) ("a write, not followed: " ^ m) true (String.length m > 0)
  | Ok _ -> Alcotest.fail "a write followed a redirect"
  | Error e -> Alcotest.fail (Forge.error_to_string e));
  fake.renamed_from <- None;
  (* A redirect to the same host on another port: not followed; where it
     points, GitHub's text, in a code span it cannot close. *)
  let contains s sub =
    let n = String.length sub in
    let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
    go 0
  in
  fake.redirect_to <- Some "http://127.0.0.1:1/repos/o/r/pulls?`x`";
  (match forge.find_change ~branch:"coalesce/none" with
  | Error (Forge.Other m) ->
      Alcotest.(check bool) ("another port, not followed: " ^ m) true (contains m "not followed" && contains m "`http://127.0.0.1:1/repos/o/r/pulls?x`")
  | Ok _ -> Alcotest.fail "a redirect to another port: followed"
  | Error e -> Alcotest.fail (Forge.error_to_string e));
  fake.redirect_to <- None;
  (* The ETag cache, bounded (pgp27de4): at one entry, a second path drops
     the first, which is then asked whole again (a 200, not a 304). *)
  let small = !another ~max_cached:1 "o/r" in
  ignore (ok (small.find_change ~branch:"coalesce/a"));
  let before = fake.not_modified in
  ignore (ok (small.find_change ~branch:"coalesce/a"));
  Alcotest.(check int) "cached: a 304" (before + 1) fake.not_modified;
  ignore (ok (small.find_change ~branch:"coalesce/b"));
  ignore (ok (small.find_change ~branch:"coalesce/a"));
  Alcotest.(check int) "dropped: asked whole" (before + 1) fake.not_modified;
  (* What the host quotes from GitHub: every line in a blockquote; a code
     span that a backtick in it cannot close. *)
  Alcotest.(check string) "quoted" "> one\n> **two**" (Forge.quoted "one\n**two**");
  (* A lone \r and a \r\n are line endings to a reader: every line after
     one quoted too. *)
  Alcotest.(check string) "a lone CR" "> a\n> # [coalesce] forged" (Forge.quoted "a\r# [coalesce] forged");
  Alcotest.(check string) "a CRLF" "> a\n> b" (Forge.quoted "a\r\nb");
  Alcotest.(check string) "a code span" "`a b c`" (Forge.code_span "a`\nb c`")

(* What was said on a change: reviews with their line comments, comments,
   oldest first; asked again, unchanged answers come back as 304s. *)
let events () =
  with_client @@ fun fake forge ->
  let ch = ok (forge.open_change ~branch:"coalesce/t2" ~base:"main" ~title:"Roof" ~body:"") in
  Alcotest.(check int) "nothing yet" 0 (List.length (ok (forge.events ch)));
  Fake_github.review fake ~n:ch.number ~by:"ilias" ~state:"CHANGES_REQUESTED" ~lines:[ ("roof.ml", 12, "Use tiles.") ] "Not yet.";
  Fake_github.comment fake ~n:ch.number ~by:"bob" "Also the gutter?";
  (match ok (forge.events ch) with
  | [ Forge.Review r; Forge.Comment c ] ->
      Alcotest.(check string) "reviewer" "ilias" r.author;
      Alcotest.(check bool) "verdict" true (r.verdict = Forge.Changes_requested);
      Alcotest.(check string) "body" "Not yet." r.body;
      Alcotest.(check (list string)) "its line comment" [ "roof.ml:12 Use tiles." ]
        (List.map (fun (l : Forge.line_comment) -> Printf.sprintf "%s:%d %s" l.path (Option.value l.line ~default:0) l.body) r.comments);
      Alcotest.(check string) "comment" "Also the gutter?" c.body;
      Alcotest.(check bool) "distinct ids" true (r.id <> c.id)
  | l -> Alcotest.failf "%d events" (List.length l));
  let before = fake.not_modified in
  ignore (ok (forge.events ch));
  Alcotest.(check int) "unchanged: three 304s" (before + 3) fake.not_modified;
  Alcotest.(check string) "by number" "Roof" (ok (forge.get_change ch.number)).title;
  (* A change's number from its page (76bc52rg): its own, of this
     repository only. *)
  Alcotest.(check (option int)) "its page's number" (Some ch.number) (forge.change_number ch.url);
  Alcotest.(check (option int)) "another repository's" None (forge.change_number "https://github.com/someone/else/pull/1");
  Alcotest.(check (option int)) "not a pull request's page" None (forge.change_number (ch.url ^ "/files"))

let errors () =
  (with_client ~token:"wrong" @@ fun _ forge ->
   match forge.whoami () with
   | Error (Forge.Unauthorized m) -> Alcotest.(check string) "GitHub's message" "Bad credentials" m
   | _ -> Alcotest.fail "expected unauthorized");
  with_client @@ fun fake forge ->
  fake.rate_limited <- true;
  (match forge.whoami () with
  | Error (Forge.Rate_limited s) -> Alcotest.(check bool) "about a minute" true (s > 30. && s <= 61.)
  | _ -> Alcotest.fail "expected rate limited");
  fake.rate_limited <- false;
  Alcotest.(check string) "then fine again" "coalesce-bot" (ok (forge.whoami ()))

let () =
  Alcotest.run "forge"
    [
      ( "github",
        [
          Alcotest.test_case "repository from its URL" `Quick repository_of_url;
          Alcotest.test_case "changes: find, open, update, squash merge, delete" `Quick changes;
          Alcotest.test_case "errors: credentials, rate limit" `Quick errors;
          Alcotest.test_case "events: reviews, line comments, comments; 304s" `Quick events;
        ] );
    ]
