open Coalesce_core
open Coalesce_format

let id = Id.of_string_exn
let h = Handle.of_string_exn
let ts = Timestamp.of_string_exn
let task_t = Alcotest.testable (fun ppf (t : Task.t) -> Format.pp_print_string ppf (Task_file.print t)) Task.equal

let parse_ok ?(id = id "k3m9x2qa") src =
  match Task_file.parse ~id src with Ok t -> t | Error e -> Alcotest.failf "parse error: %s" e

let parse_err src =
  match Task_file.parse ~id:(id "k3m9x2qa") src with
  | Ok _ -> Alcotest.fail "expected a parse error"
  | Error e -> e

(* ---------- The example from SPEC §7 ---------- *)

let spec_example =
  {|+++
title = "Implement constraint-graph cycle check"
owner = "ilias"
parent = "k3m9x2qa"
depends_on = [
  "p7d1zz0c",
]
status = "todo"
priority = "p1"
labels = [
  "core",
]
created_at = 2026-11-11T15:37:00Z
created_by = "ilias"

[fields]
component = "graph"
+++

Build the gate/end graph of SPEC §3.5 and reject writes that introduce a cycle.
|}

let test_spec_example () =
  let t = parse_ok ~id:(id "a1b2c3d4") spec_example in
  Alcotest.(check string) "title" "Implement constraint-graph cycle check" t.title;
  Alcotest.(check (option string)) "parent" (Some "k3m9x2qa") (Option.map Id.to_string t.parent);
  Alcotest.(check bool) "priority" true (t.priority = P1);
  Alcotest.(check (option string)) "field" (Some "graph") (Task.String_map.find_opt "component" t.fields);
  Alcotest.(check string) "description"
    "Build the gate/end graph of SPEC §3.5 and reject writes that introduce a cycle." t.description;
  (* The example is in canonical form. *)
  Alcotest.(check string) "canonical" spec_example (Task_file.print t)

(* ---------- Lenient inputs (hand edits) ---------- *)

let test_lenient () =
  let t =
    parse_ok
      {|+++
title = 'literal "quoted"'
owner = "ilias"
status = "done"
depends_on = ["p7d1zz0c", "a1b2c3d4"]
due = 2026-12-01
created_at = 2026-11-11 15:37:00.250z
created_by = "ilias"
closed_at = "2026-11-12T08:00:00Z"
closed_by = "bob"
links = [{ rel = "pr", target = "https://example.com/pr/1" }]
fields = { "a.b" = "x" }
+++
Body right after the delimiter.


|}
  in
  Alcotest.(check string) "literal string" {|literal "quoted"|} t.title;
  Alcotest.(check bool) "default priority" true (t.priority = Task.default_priority);
  Alcotest.(check int) "deps" 2 (Id.Set.cardinal t.depends_on);
  Alcotest.(check string) "timestamp normalized" "2026-11-11T15:37:00Z" (Timestamp.to_string t.created_at);
  Alcotest.(check (option string)) "due" (Some "2026-12-01") (Option.map Date.to_string t.due);
  Alcotest.(check bool) "closed" true (Option.is_some t.closed);
  Alcotest.(check int) "links" 1 (List.length t.links);
  Alcotest.(check (option string)) "quoted field key" (Some "x") (Task.String_map.find_opt "a.b" t.fields);
  Alcotest.(check string) "body" "Body right after the delimiter." t.description;
  (* CRLF files. *)
  let crlf = String.concat "\r\n" (String.split_on_char '\n' spec_example) in
  ignore (parse_ok crlf)

(* ---------- Errors ---------- *)

let contains ~sub s =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let minimal extra =
  Printf.sprintf
    "+++\ntitle = \"T\"\nowner = \"ilias\"\nstatus = \"todo\"\ncreated_at = 2026-11-11T15:37:00Z\ncreated_by = \"ilias\"\n%s+++\n\nBody\n"
    extra

let test_errors () =
  ignore (parse_ok (minimal ""));
  let expect sub src =
    let e = parse_err src in
    if not (contains ~sub e) then Alcotest.failf "error %S does not mention %S" e sub
  in
  expect "unknown key \"titel\"" (minimal "titel = \"x\"\n");
  expect "missing required key \"title\"" "+++\nowner = \"ilias\"\nstatus = \"todo\"\ncreated_at = 2026-11-11T15:37:00Z\ncreated_by = \"ilias\"\n+++\n";
  expect "invalid status"
    "+++\ntitle = \"T\"\nowner = \"ilias\"\nstatus = \"doing\"\ncreated_at = 2026-11-11T15:37:00Z\ncreated_by = \"ilias\"\n+++\n";
  expect "closed_at and closed_by" (minimal "closed_at = 2026-11-12T00:00:00Z\n");
  expect "UTC date-time" (minimal "closed_at = 2026-11-12T00:00:00+02:00\nclosed_by = \"bob\"\n");
  expect "invalid handle" (minimal "watchers = [\"Bob\"]\n");
  expect "invalid task id" (minimal "parent = \"nope\"\n");
  expect "must be a string" (minimal "[fields]\nx.y = \"nested\"\n");
  expect "invalid TOML" (minimal "labels = [\n");
  expect "must start with" "title = \"T\"\n";
  expect "missing closing" "+++\ntitle = \"T\"\n"

(* ---------- Round-trip property ---------- *)

let pieces_line =
  [| "a"; "Z"; " "; "\""; "\\"; "'"; "'''"; "\"\"\""; "é"; "日本"; "\t"; "\001"; "\127"; "#"; "="; "["; "]"; "{"; "+"; "+++"; "\\n"; "😀" |]

let pieces_multi = Array.append pieces_line [| "\n"; "\n+++\n"; "\n  "; "\r" |]

let random_string rs pieces n =
  String.concat "" (List.init (Random.State.int rs n) (fun _ -> pieces.(Random.State.int rs (Array.length pieces))))

let pick rs a = a.(Random.State.int rs (Array.length a))
let ids = [| id "k3m9x2qa"; id "p7d1zz0c"; id "a1b2c3d4"; id "zzzzzzzz" |]
let handles = [| h "ilias"; h "bob"; h "agent-7" |]
let stamps = [| ts "2026-11-11T15:37:00Z"; ts "2024-02-29T23:59:60Z"; ts "0001-01-01T00:00:00Z" |]

let random_task rs =
  let opt f = if Random.State.bool rs then Some (f ()) else None in
  let set f = List.init (Random.State.int rs 4) (fun _ -> f ()) in
  let closed = opt (fun () -> { Task.at = pick rs stamps; by = pick rs handles }) in
  Task.make ~id:(id "k3m9x2qa")
    ~title:(random_string rs pieces_line 12)
    ~description:(Text.normalize_body (random_string rs pieces_multi 30))
    ~owner:(pick rs handles) ~created_at:(pick rs stamps) ~created_by:(pick rs handles)
    ?parent:(opt (fun () -> pick rs ids))
    ~depends_on:(Id.Set.of_list (set (fun () -> pick rs ids)))
    ~status:(pick rs [| Task.Todo; In_progress; In_review; Done; Cancelled; Open |])
    ~priority:(pick rs [| Task.P0; P1; P2; P3 |])
    ~labels:(Task.String_set.of_list (set (fun () -> pick rs [| "core"; "a:b/c.d_e-f"; "x" |])))
    ?due:(opt (fun () -> Date.of_string_exn "2026-12-31"))
    ~links:
      (set (fun () ->
           { Task.rel = pick rs [| Task.Commit; Pr; Issue; File; Url; Other |]; target = random_string rs pieces_line 8 }))
    ?acceptance:(opt (fun () -> random_string rs pieces_multi 20))
    ~watchers:(Handle.Set.of_list (set (fun () -> pick rs handles)))
    ~fields:
      (Task.String_map.of_seq
         (List.to_seq
            (set (fun () -> (pick rs [| "k"; "a.b"; "0-x_y"; "with.many.dots" |], random_string rs pieces_multi 10)))))
    ?closed
    ?close_reason:(opt (fun () -> random_string rs pieces_multi 15))
    ?cancelled_via:(opt (fun () -> pick rs ids))
    ~forced_over:(Id.Set.of_list (set (fun () -> pick rs ids)))
    ?waiting:
      (opt (fun () ->
           {
             Task.on = Handle.Set.of_list (pick rs handles :: set (fun () -> pick rs handles));
             by = pick rs handles;
             since = pick rs stamps;
             entry = Result.get_ok (Entry.Key.of_string (Printf.sprintf "20261111T120000Z-%04d" (Random.State.int rs 10000)));
             turn = pick rs [| Task.On; Task.By |];
             choices = set (fun () -> pick rs [| "Yes"; "No"; "Later, maybe" |]) |> List.sort_uniq compare;
           }))
    ~reviewers:(Handle.Set.of_list (set (fun () -> pick rs handles)))
    ~verdicts:(set (fun () -> { Task.reviewer = pick rs handles; approve = Random.State.bool rs; at = pick rs stamps }))
    ~round:(Random.State.int rs 4)
    ()

let test_roundtrip () =
  let rs = Random.State.make [| 99 |] in
  for _ = 1 to 3000 do
    let t = random_task rs in
    let printed = Task_file.print t in
    match Task_file.parse ~id:t.id printed with
    | Error e -> Alcotest.failf "cannot re-parse (%s):\n%s" e printed
    | Ok t' ->
        Alcotest.check task_t "round trip" t t';
        Alcotest.(check string) "canonical is a fixpoint" printed (Task_file.print t')
  done

(* ---------- Entries, project file, layout ---------- *)

let test_entry () =
  let e =
    Entry.stored ~author:(h "bob") ~at:(ts "2026-11-11T15:37:00Z") ~kind:Message ~choices:[] ~resolves:false "Hello @ilias\n\n```\ncode\n```"
  in
  (match Entry_file.parse (Entry_file.print e) with
  | Ok e' -> Alcotest.(check bool) "entry round trip" true (e = e')
  | Error err -> Alcotest.fail err);
  (match Entry_file.parse (Entry_file.print (Entry.stored ~author:e.author ~at:e.at ~kind:e.kind ~choices:e.choices ~resolves:true e.body)) with
  | Ok e' -> Alcotest.(check bool) "resolves round trip" true e'.resolves
  | Error err -> Alcotest.fail err);
  (match Entry_file.parse (Entry_file.print (Entry.stored ~via_host:true ~author:e.author ~at:e.at ~kind:e.kind ~choices:[] ~resolves:false e.body)) with
  | Ok e' -> Alcotest.(check bool) "via_host round trip" true e'.via_host
  | Error err -> Alcotest.fail err);
  let q = Entry.stored ~author:e.author ~at:e.at ~kind:Question ~choices:[ "Allow"; "Deny \"for now\"" ] ~resolves:false e.body in
  (match Entry_file.parse (Entry_file.print q) with
  | Ok q' -> Alcotest.(check (list string)) "choices round trip" q.choices q'.choices
  | Error err -> Alcotest.fail err);
  (* Its key, and so its file's name (Entry.Key: the one definition). *)
  let module K = Entry.Key in
  let k = K.fresh ~existing:[] ~at:e.at (Random.State.make [| 1 |]) in
  let f = K.filename k in
  Alcotest.(check bool) "filename prefix" true (String.starts_with ~prefix:"20261111T153700Z-" f);
  Alcotest.(check bool) "a key's file name" true (K.of_filename f <> None);
  Alcotest.(check bool) "named after its time" true (K.at_matches k e.at);
  Alcotest.(check bool) "not an entry's" true (K.of_filename "notes.md" = None);
  Alcotest.(check bool) "bad suffix" true (K.of_filename "20261111T153700Z-ABCD.md" = None);
  (* Entries posted in the same second sort in posting order. *)
  (match K.fresh ~existing:[ Result.get_ok (K.of_string "20261111T153700Z-zzzz") ] ~at:e.at (Random.State.make [| 5 |]) with
  | _ -> Alcotest.fail "expected overflow"
  | exception Failure _ -> ());
  let rs = Random.State.make [| 6 |] in
  let keys = List.fold_left (fun acc _ -> acc @ [ K.fresh ~existing:acc ~at:e.at rs ]) [] (List.init 200 Fun.id) in
  let names = List.map K.to_string keys in
  Alcotest.(check (list string)) "posting order" names (List.sort compare names);
  Alcotest.(check int) "distinct" 200 (List.length (List.sort_uniq compare names))

let test_project_file () =
  let p = { Project_file.id = "coalesce"; name = "Coalesce \"tracker\""; repository = None; reviewers = [] } in
  (match Project_file.parse (Project_file.print p) with
  | Ok p' -> Alcotest.(check bool) "project round trip" true (p = p')
  | Error e -> Alcotest.fail e);
  (match Project_file.parse "format_version = 2\nid = \"x1\"\nname = \"n\"\n" with
  | Error e -> Alcotest.(check bool) "version" true (contains ~sub:"format_version" e)
  | Ok _ -> Alcotest.fail "expected version error");
  (match Project_file.parse "format_version = 1\nid = \"Bad Id\"\nname = \"n\"\n" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected id error");
  (* The repository (git only). *)
  let r = { Project_file.kind = `Git; url = "git@github.com:me/coalesce.git"; branch = "main" } in
  let p = { p with repository = Some r } in
  (match Project_file.parse (Project_file.print p) with
  | Ok p' -> Alcotest.(check bool) "repository round trip" true (p = p')
  | Error e -> Alcotest.fail e);
  let refused what toml =
    match Project_file.parse ("format_version = 1\nid = \"x1\"\nname = \"n\"\n[repository]\n" ^ toml) with
    | Error _ -> ()
    | Ok _ -> Alcotest.failf "expected an error: %s" what
  in
  refused "kind" "kind = \"hg\"\nurl = \"u\"\nbranch = \"main\"\n";
  refused "url" "kind = \"git\"\nurl = \"--upload-pack=x\"\nbranch = \"main\"\n";
  refused "branch" "kind = \"git\"\nurl = \"u\"\nbranch = \"a..b\"\n";
  refused "unknown key" "kind = \"git\"\nurl = \"u\"\nbranch = \"main\"\nfoo = 1\n"

let test_layout () =
  let tid = id "k3m9x2qa" in
  Alcotest.(check string) "task file" "tasks/k3/k3m9x2qa/task.md" (Layout.task_file tid);
  let kind = function
    | Layout.Project_file -> "project"
    | Task_file i -> "task " ^ Id.to_string i
    | Entry (Entry.Task i, f) -> "entry " ^ Id.to_string i ^ " " ^ f
    | Entry (Entry.Project, f) -> "project entry " ^ f
    | Artifact (Entry.Task i, p) -> "artifact " ^ Id.to_string i ^ " " ^ p
    | Artifact (Entry.Project, p) -> "project artifact " ^ p
    | Unknown -> "unknown"
  in
  List.iter
    (fun (path, expected) -> Alcotest.(check string) path expected (kind (Layout.classify path)))
    [
      ("coalesce.toml", "project");
      ("tasks/k3/k3m9x2qa/task.md", "task k3m9x2qa");
      ("tasks/k3/k3m9x2qa/entries/20261111T153700Z-ab12.md", "entry k3m9x2qa 20261111T153700Z-ab12.md");
      ("tasks/k3/k3m9x2qa/artifacts/design/notes.md", "artifact k3m9x2qa design/notes.md");
      ("project/entries/20261111T153700Z-ab12.md", "project entry 20261111T153700Z-ab12.md");
      ("project/artifacts/memory.md", "project artifact memory.md");
      ("tasks/zz/k3m9x2qa/task.md", "unknown");
      ("tasks/k3/k3m9x2qa/other.md", "unknown");
      ("README.md", "unknown");
    ];
  List.iter
    (fun (p, ok) -> Alcotest.(check bool) p ok (Layout.valid_artifact_path p))
    [ ("a/b.md", true); ("../x", false); ("/etc/passwd", false); ("a//b", false); ("a/./b", false); ("", false) ]

let () =
  Alcotest.run "coalesce.format"
    [
      ( "task file",
        [ Alcotest.test_case "SPEC example" `Quick test_spec_example;
          Alcotest.test_case "lenient inputs" `Quick test_lenient;
          Alcotest.test_case "errors" `Quick test_errors;
          Alcotest.test_case "round trip" `Quick test_roundtrip ] );
      ( "other files",
        [ Alcotest.test_case "entry" `Quick test_entry;
          Alcotest.test_case "project file" `Quick test_project_file;
          Alcotest.test_case "layout" `Quick test_layout ] );
    ]
