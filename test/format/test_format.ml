open Coalesce_core
open Coalesce_format

let id = Id.of_string_exn
let h = Handle.of_string_exn
let ts = Timestamp.of_string_exn
let task_t = Alcotest.testable (fun ppf (t : Task.t) -> Format.pp_print_string ppf (Task_file.print t)) Task.equal

let parse_ok ?(id = id "k3m9x2qa") src =
  match Task_file.parse ~id src with Ok t -> t | Error e -> Alcotest.failf "parse error: %s" (Task_file.error_to_string e)

let parse_err src =
  match Task_file.parse ~id:(id "k3m9x2qa") src with
  | Ok _ -> Alcotest.fail "expected a parse error"
  | Error e -> Task_file.error_to_string e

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
  Alcotest.(check bool) "closed" true (Option.is_some (Task.closed t));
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

(* Live board data (80f2dfbq, B4; coalesce-e8's point 2 on 32b24088): a
   task file with today's told keys, the new ones beside them, and today's
   host.* fields loads unchanged, each key and field kept, its canonical
   print a fixpoint. *)
let test_told_live () =
  let a40 = String.make 40 'a' and b40 = String.make 40 'b' in
  let told =
    [ "pushed:" ^ a40; "push_waiting:" ^ a40; "pr_failed:" ^ a40; "branch_moved:" ^ b40; "branch_gone:" ^ b40; "earlier_work:" ^ b40;
      "start_held:collecting"; "lost"; "unsettled_member:" ^ b40; "sandbox:refused"; "push_awaited:2"; "visit_given_up:2";
      "work_lost:" ^ a40; "pr_outcome:" ^ a40 ^ ":moved"; "pr_outcome:" ^ a40 ^ ":closed"; "rewritten_under:" ^ a40 ]
  in
  let fields =
    [ ("host.export", a40); ("host.export_round", "2"); ("host.pr", "https://github.com/o/r/pull/1"); ("host.pr_outcome", "merged");
      ("host.export_pending", "since=2026-11-27T10:00:00Z stage=mirror head=" ^ a40 ^ " told"); ("host.earlier_work", b40);
      ("host.acp.session", "b4afa64b-be38-48c5-91bb-56e445e1757c") ]
  in
  let src =
    minimal
      (Printf.sprintf "[fields]\n%s[hosted]\nwork = \"at_forge\"\nhead = %S\nround = 2\ntold = [%s]\n"
         (String.concat "" (List.map (fun (k, v) -> Printf.sprintf "%S = %S\n" k v) fields))
         a40
         (String.concat ", " (List.map (Printf.sprintf "%S") told)))
  in
  let t = parse_ok src in
  Alcotest.(check (list string)) "every told key kept" (List.sort compare told)
    (List.sort compare (List.map Hosted.Told.key_to_string (Hosted.Told.elements t.hosted.told)));
  List.iter (fun (k, v) -> Alcotest.(check (option string)) ("field " ^ k) (Some v) (Task.String_map.find_opt k t.fields)) fields;
  let printed = Task_file.print t in
  let t' = parse_ok printed in
  Alcotest.check task_t "loads back unchanged" t t';
  Alcotest.(check string) "its print a fixpoint" printed (Task_file.print t')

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
  (* The host's value (I11's table): strict, every shape refused by name. *)
  let a40 = String.make 40 'a' in
  expect "hosted: \"doing\" is not a work state" (minimal "[hosted]\nwork = \"doing\"\n");
  expect "missing required key \"work\"" (minimal "[hosted]\nsession = \"s\"\n");
  expect "is not a full object id" (minimal "[hosted]\nwork = \"at_forge\"\nhead = \"abc\"\n");
  expect "needs a head" (minimal "[hosted]\nwork = \"at_forge\"\n");
  expect "needs since" (minimal (Printf.sprintf "[hosted]\nwork = \"waiting\"\nhead = %S\n" a40));
  expect "since does not go with" (minimal (Printf.sprintf "[hosted]\nwork = \"at_forge\"\nhead = %S\nsince = 2026-11-11T15:37:00Z\n" a40));
  expect "needs a refusal" (minimal "[hosted]\nwork = \"refused\"\n");
  expect "given_up needs given_up_by" (minimal "[hosted]\nwork = \"refused\"\nrefusal = \"given_up\"\n");
  expect "compared needs turn" (minimal "[hosted]\nwork = \"unknown\"\ncompared = 2\n");
  expect "occupants need turn" (minimal "[hosted]\nwork = \"unknown\"\noccupants = []\n");
  expect "an occupant twice" (minimal "[hosted]\nwork = \"unknown\"\nturn = 1\noccupants = [\"t0000001\", \"t0000001\"]\noccupants_at = 1\n");
  expect "collecting needs a clean mark, not turn 2 compared none" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\ncollecting = true\n");
  expect "collecting needs a clean mark" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\ncompared = 1\noccupants = []\noccupants_at = 1\ncollecting = true\n");
  (* A clean mark only with the occupants read at its turn (S1 reads it). *)
  expect "compared 2 needs the occupants recorded at it" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\ncompared = 2\n");
  expect "compared 2 needs the occupants recorded at it, not at 1" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\ncompared = 2\noccupants = []\noccupants_at = 1\n");
  expect "occupants and occupants_at go together" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\noccupants = []\n");
  expect "collecting needs a mark (turn)" (minimal "[hosted]\nwork = \"unknown\"\ncollecting = true\n");
  expect "resetting needs a mark (turn)" (minimal "[hosted]\nwork = \"unknown\"\nresetting = true\n");
  expect "collecting and resetting together" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\ncompared = 2\noccupants = []\noccupants_at = 2\ncollecting = true\nresetting = true\n");
  expect "hosted.collecting must be a boolean" (minimal "[hosted]\nwork = \"unknown\"\nturn = 2\ncompared = 2\ncollecting = 1\n");
  expect "told key \"said\": not a told key" (minimal "[hosted]\nwork = \"unknown\"\ntold = [\"said\"]\n");
  expect "a round of at least 1" (minimal "[hosted]\nwork = \"unknown\"\ntold = [\"push_awaited:0\"]\n");
  expect "two verdicts for round 2" (minimal "[hosted]\nwork = \"unknown\"\nverdicts = [\"2:moved\", \"2:conflict\"]\n");
  expect "unknown key \"heads\"" (minimal "[hosted]\nwork = \"unknown\"\nheads = \"x\"\n");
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

(* A host value of every shape (g028244k's model, 1.2). *)
let random_hosted rs =
  let opt f = if Random.State.bool rs then Some (f ()) else None in
  let head () =
    Result.get_ok (Hosted.head_of_string (String.init 40 (fun _ -> "0123456789abcdef".[Random.State.int rs 16])))
  in
  let round () = Result.get_ok (Hosted.round_of_int (1 + Random.State.int rs 3)) in
  let kind s = Result.get_ok (Hosted.kind_of_string s) and line s = Result.get_ok (Hosted.line_of_string s) in
  let work : Hosted.work =
    match Random.State.int rs 7 with
    | 0 -> Unknown
    | 1 -> Nothing_to_push { tip = opt head }
    | 2 -> Waiting { head = head (); round = opt round; since = pick rs stamps }
    | 3 -> At_forge { head = head (); round = opt round }
    | 4 -> Refused { head = opt head; refusal = Ours (line "not a fast-forward") }
    | 5 -> Refused { head = opt head; refusal = Repositorys (line "! [remote rejected] (\"protected\")") }
    | _ -> Refused { head = None; refusal = Given_up (pick rs handles) }
  in
  let key () : Hosted.Told.key =
    match Random.State.int rs 12 with
    | 0 -> Pushed (head ())
    | 1 -> Push_waiting (head ())
    | 2 -> Pr_failed (head ())
    | 3 -> Branch_moved (head ())
    | 10 -> Branch_gone (head ())
    | 4 -> Earlier_work (head ())
    | 5 -> Start_held (kind "seed-failed")
    | 6 -> Lost (opt head)
    | 7 -> Unsettled_member (opt head)
    | 8 -> Sandbox Refused
    | 9 -> Push_awaited (round ())
    | _ -> Visit_given_up (round ())
  in
  Hosted.empty
  |> Hosted.with_work work
  |> Hosted.with_slot
       (opt (fun () ->
            (* Any mark its rules allow: compared <= occupants.at <= turn,
               compared absent or not, occupants absent (only when never
               compared), empty or some. *)
            let int n = Random.State.int rs n in
            let turn = int 6 in
            let compared = if int 4 = 0 then None else Some (int (turn + 1)) in
            let tasks () =
              match int 3 with
              | 0 -> Id.Set.empty
              | _ -> Id.Set.of_list (List.init (1 + int 3) (fun _ -> Id.of_string_exn (Printf.sprintf "t%07d" (int 100))))
            in
            let occupants =
              match compared with
              | Some c -> Some { Hosted.at = c + int (turn - c + 1); tasks = tasks () }
              | None -> if int 2 = 0 then None else Some { Hosted.at = int (turn + 1); tasks = tasks () }
            in
            let s = Result.get_ok (Hosted.slot_of_ints ~turn ~compared ~occupants) in
            (* Collecting, only ever on a clean mark. *)
            if (not (Hosted.dirty s)) && Random.State.bool rs then Option.get (Hosted.slot_collecting s) else s))
  |> Hosted.with_verdicts
       (List.fold_left
          (fun m r -> Hosted.Round_map.add r (pick rs [| Hosted.Wrong_branch; Moved; Conflict |]) m)
          Hosted.Round_map.empty
          (List.init (Random.State.int rs 3) (fun _ -> round ())))
  |> Hosted.with_session (opt (fun () -> line ("sess-" ^ string_of_int (Random.State.int rs 1000))))
  |> Hosted.with_pin (opt (fun () -> pick rs ids))
  |> Hosted.with_told (Hosted.Told.of_list (List.init (Random.State.int rs 4) (fun _ -> key ())))

let random_task rs =
  let opt f = if Random.State.bool rs then Some (f ()) else None in
  let set f = List.init (Random.State.int rs 4) (fun _ -> f ()) in
  (* A state of every kind (fn442ta6), its reasons non-blank. *)
  let closure () = { Task.at = pick rs stamps; by = pick rs handles } in
  let some_ids () = Id.Set.of_list (pick rs ids :: set (fun () -> pick rs ids)) in
  let words () = pick rs [| "why"; "Two words."; "Quoted \"x\", and \\." |] in
  let reason () : Task.Stored.reason =
    match Random.State.int rs 3 with 0 -> Plain | 1 -> Note (words ()) | _ -> Forced (Option.get (Task.Stored.forced ~over:(some_ids ()) ~reason:(words ())))
  in
  let state : Task.Stored.t =
    match Random.State.int rs 6 with
    | 0 -> Todo
    | 1 -> In_progress
    | 2 -> Open
    | 3 -> In_review { reason = reason () }
    | 4 -> Done { closure = closure (); reason = reason () }
    | _ ->
        Cancelled
          {
            closure = closure ();
            reason = words ();
            via = opt (fun () -> pick rs ids);
            over = (if Random.State.bool rs then some_ids () else Id.Set.empty);
          }
  in
  Task.make ~id:(id "k3m9x2qa")
    ~title:(random_string rs pieces_line 12)
    ~description:(Text.normalize_body (random_string rs pieces_multi 30))
    ~owner:(pick rs handles) ~created_at:(pick rs stamps) ~created_by:(pick rs handles)
    ?parent:(opt (fun () -> pick rs ids))
    ~depends_on:(Id.Set.of_list (set (fun () -> pick rs ids)))
    ~state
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
    ~hosted:(if Random.State.int rs 3 = 0 then Hosted.empty else random_hosted rs)
    ()

let test_roundtrip () =
  let rs = Random.State.make [| 99 |] in
  for _ = 1 to 3000 do
    let t = random_task rs in
    let printed = Task_file.print t in
    match Task_file.parse ~id:t.id printed with
    | Error e -> Alcotest.failf "cannot re-parse (%s):\n%s" (Task_file.error_to_string e) printed
    | Ok t' ->
        Alcotest.check task_t "round trip" t t';
        Alcotest.(check string) "canonical is a fixpoint" printed (Task_file.print t')
  done

(* Every flat record of the five state fields (fn442ta6): the six
   statuses, each with and without a closure, a reason, cancelled_via and
   forced_over (96 records). The oracle is SPEC's rules on them as Validate
   checked them before the type, written here from SPEC §3.6: I1 (forced_over,
   else close_reason, only in review, done or cancelled), I10
   (cancelled_via only when cancelled), I7 (a closure exactly when done or
   cancelled), I8 (a reason when cancelled or forced). A record that
   breaks none decodes, its state's flat fields are the record's, and it
   prints canonically (a fixpoint); one that breaks some is refused with
   exactly those codes. *)
let test_flat_records () =
  let base = Task_file.print (Task.make ~id:(id "k3m9x2qa") ~title:"t" ~description:"d" ~owner:(h "ilias")
    ~created_at:(ts "2026-11-11T15:37:00Z") ~created_by:(h "ilias") ()) in
  let drop k l = not (String.starts_with ~prefix:(k ^ " =") l) in
  let lines = String.split_on_char '\n' base in
  let lines = List.filter (fun l -> List.for_all (fun k -> drop k l) [ "status"; "closed_at"; "closed_by"; "close_reason"; "cancelled_via"; "forced_over" ]) lines in
  let with_flat flat =
    match lines with
    | "+++" :: rest -> String.concat "\n" ("+++" :: flat @ rest)
    | _ -> Alcotest.fail "front matter"
  in
  let statuses = [ Task.Todo; In_progress; In_review; Done; Cancelled; Open ] in
  let bools = [ false; true ] in
  let n = ref 0 and refused = ref 0 in
  List.iter
    (fun status ->
      List.iter
        (fun closed ->
          List.iter
            (fun reason ->
              List.iter
                (fun via ->
                  List.iter
                    (fun forced ->
                      incr n;
                      let s = Task.status_to_string status in
                      let flat =
                        [ Printf.sprintf "status = \"%s\"" s ]
                        @ (if closed then [ "closed_at = 2026-11-12T10:00:00Z"; "closed_by = \"bob\"" ] else [])
                        @ (if reason then [ "close_reason = \"why\"" ] else [])
                        @ (if via then [ "cancelled_via = \"p7d1zz0c\"" ] else [])
                        @ if forced then [ "forced_over = [\"a1b2c3d4\"]" ] else []
                      in
                      let terminal = status = Done || status = Cancelled in
                      let carrier = terminal || status = In_review in
                      let expected =
                        List.sort compare
                          ((if carrier then [] else if forced || reason then [ "malformed" ] else [])
                          @ (if via && status <> Cancelled then [ "bad_cancelled_via" ] else [])
                          @ (if terminal <> closed then [ "closure_mismatch" ] else [])
                          @ if (status = Cancelled || forced) && not reason then [ "missing_close_reason" ] else [])
                      in
                      let what = String.concat ", " flat in
                      match (Task_file.parse ~id:(id "k3m9x2qa") (with_flat flat), expected) with
                      | Ok t, [] ->
                          Alcotest.(check string) ("status: " ^ what) s (Task.status_to_string (Task.status t));
                          Alcotest.(check bool) ("closed: " ^ what) closed (Option.is_some (Task.closed t));
                          Alcotest.(check (option string)) ("reason: " ^ what) (if reason then Some "why" else None) (Task.close_reason t);
                          Alcotest.(check (option string)) ("via: " ^ what) (if via then Some "p7d1zz0c" else None)
                            (Option.map Id.to_string (Task.cancelled_via t));
                          Alcotest.(check (list string)) ("over: " ^ what) (if forced then [ "a1b2c3d4" ] else [])
                            (List.map Id.to_string (Id.Set.elements (Task.forced_over t)));
                          let printed = Task_file.print t in
                          Alcotest.(check string) ("a fixpoint: " ^ what) printed (Task_file.print (parse_ok printed))
                      | Ok _, e -> Alcotest.failf "accepted, expected %s: %s" (String.concat " " e) what
                      | Error (Task_file.Refused vs), (_ :: _ as e) ->
                          incr refused;
                          Alcotest.(check (list string)) ("codes: " ^ what) e (List.sort compare (List.map Validate.code vs))
                      | Error e, _ -> Alcotest.failf "%s, for %s" (Task_file.error_to_string e) what)
                    bools)
                bools)
            bools)
        bools)
    statuses;
  Alcotest.(check int) "every record" 96 !n;
  (* The forced constructor (Stored.forced): at least one prerequisite,
     and a reason not blank; a record forced with a blank reason refused
     with the I1 text check Validate gave it before. *)
  Alcotest.(check bool) "forced over nothing: none" true (Task.Stored.forced ~over:Id.Set.empty ~reason:"why" = None);
  Alcotest.(check bool) "forced without a reason: none" true (Task.Stored.forced ~over:(Id.Set.singleton (id "a1b2c3d4")) ~reason:" \n" = None);
  (match
     Task_file.parse ~id:(id "k3m9x2qa")
       (with_flat
          [ "status = \"done\""; "closed_at = 2026-11-12T10:00:00Z"; "closed_by = \"bob\""; "close_reason = \"  \""; "forced_over = [\"a1b2c3d4\"]" ])
   with
  | Error (Task_file.Refused vs) ->
      Alcotest.(check (list string)) "forced, its reason blank" [ "malformed" ] (List.map Validate.code vs)
  | _ -> Alcotest.fail "a forced record with a blank reason was accepted");
  Alcotest.(check bool) "some refused, some not" true (!refused > 0 && !refused < 96)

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
  let p = { Project_file.id = "coalesce"; name = "Coalesce \"tracker\""; repository = None; reviewers = []; max_artifacts = None } in
  (match Project_file.parse (Project_file.print p) with
  | Ok p' -> Alcotest.(check bool) "project round trip" true (p = p')
  | Error e -> Alcotest.fail e);
  (match Project_file.parse "format_version = 2\nid = \"x1\"\nname = \"n\"\n" with
  | Error e -> Alcotest.(check bool) "version" true (contains ~sub:"format_version" e)
  | Ok _ -> Alcotest.fail "expected version error");
  (match Project_file.parse "format_version = 1\nid = \"Bad Id\"\nname = \"n\"\n" with
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected id error");
  (* The artifact limit (ydc9why4): kept, defaulted, bounded. *)
  (match Project_file.parse (Project_file.print { p with max_artifacts = Some 5 }) with
  | Ok p' -> Alcotest.(check int) "max_artifacts kept" 5 (Project_file.max_artifacts p')
  | Error e -> Alcotest.fail e);
  Alcotest.(check int) "default" 1000 (Project_file.max_artifacts p);
  Alcotest.(check bool) "0 refused" true
    (Result.is_error (Project_file.parse "format_version = 1\nid = \"x1\"\nname = \"n\"\nmax_artifacts = 0\n"));
  Alcotest.(check bool) "100001 refused" true (Result.is_error (Project_file.check_max_artifacts 100_001));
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
  (* An artifact's path (ydc9why4): the strict rule for what is written,
     the lenient one for what is stored. *)
  let fresh p = Result.is_ok (Artifact_path.Fresh.of_string p) and stored p = Result.is_ok (Artifact_path.stored p) in
  List.iter
    (fun (p, f, s) ->
      Alcotest.(check bool) ("fresh " ^ String.escaped p) f (fresh p);
      Alcotest.(check bool) ("stored " ^ String.escaped p) s (stored p))
    [
      ("a/b.md", true, true); ("my file.md", true, true); ("Ωμέγα/日本.md", true, true);
      ("../x", false, false); ("/etc/passwd", false, false); ("a//b", false, false); ("a/./b", false, false); ("", false, false);
      ("a\nb", false, false); ("a\000b", false, false);
      ("a\tb", false, true); ("x\226\128\174.md", false, true); ("x\243\160\129\129", false, true); ("a\\b", false, true);
      (".git/config", false, true); (".gitmodules", false, true); ("d/.GitAttributes", false, true); ("x.gitignore", true, true); ("d/GIT~1", false, true); ("git~2", true, true);
      ("ends.", false, true); ("ends ", false, true); (" lead", false, true);
      (String.make 256 'a', false, true); (String.concat "/" (List.init 205 (fun _ -> "abcd")), true, true); (String.concat "/" (List.init 206 (fun _ -> "abcd")), false, true);
      ("\255\254", false, true);
    ];
  (* A URL segment, decoded exactly. *)
  let dec s = Artifact_path.decode_segment s in
  Alcotest.(check (result string string)) "%20" (Ok "my file.md") (dec "my%20file.md");
  Alcotest.(check bool) "%zz" true (Result.is_error (dec "a%zz"));
  Alcotest.(check bool) "trailing %" true (Result.is_error (dec "a%"));
  Alcotest.(check bool) "one digit" true (Result.is_error (dec "a%2"));
  Alcotest.(check bool) "%2F" true (Result.is_error (dec "a%2Fb"));
  Alcotest.(check (result string string)) "%2e%2e: '..', then refused by the rule" (Ok "..") (dec "%2e%2e");
  Alcotest.(check bool) "%00: refused by the rule" false (stored (Result.get_ok (dec "a%00")));
  Alcotest.(check bool) "an overlong '/': not UTF-8, refused" false (fresh (Result.get_ok (dec "a%C0%AFb")));
  Alcotest.(check (result string string)) "to empty" (Ok "") (dec "")

let () =
  Alcotest.run "coalesce.format"
    [
      ( "task file",
        [ Alcotest.test_case "SPEC example" `Quick test_spec_example;
          Alcotest.test_case "lenient inputs" `Quick test_lenient;
          Alcotest.test_case "errors" `Quick test_errors;
          Alcotest.test_case "told keys and host fields on live data (B4)" `Quick test_told_live;
          Alcotest.test_case "round trip" `Quick test_roundtrip;
          Alcotest.test_case "every flat record of the state" `Quick test_flat_records ] );
      ( "other files",
        [ Alcotest.test_case "entry" `Quick test_entry;
          Alcotest.test_case "project file" `Quick test_project_file;
          Alcotest.test_case "layout" `Quick test_layout ] );
    ]
