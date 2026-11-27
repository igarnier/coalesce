(* The model's tables (g028244k, model.md 1.4), one test per row, named by
   it. *)

open Coalesce_core
module N = Coalesce_api.Host_needs

let hd c = Result.get_ok (Hosted.head_of_string (String.make 40 c))
let r n = Result.get_ok (Hosted.round_of_int n)
let line s = Result.get_ok (Hosted.line_of_string s)
let tip ?head ahead : N.tip = { head; ahead }
let show = function `Same -> "same" | `Export -> "export" | `Update w -> "update to " ^ (Hosted.to_flat (Hosted.with_work w Hosted.empty)).f_work
let result = Alcotest.testable (fun ppf x -> Format.pp_print_string ppf (show x)) ( = )
let k name expected w ~tip ?forge ?round () = Alcotest.check result name expected (N.compare w ~tip ~forge_branch:forge ~round)

(* Every case of the work, for the rows that apply to any. *)
let given_up = Hosted.Refused { head = Some (hd 'a'); refusal = Given_up (Handle.of_string_exn "ilias") }

let all_cases : Hosted.work list =
  [ Unknown; Nothing_to_push { tip = Some (hd 'a') }; Nothing_to_push { tip = None };
    Waiting { head = hd 'a'; round = None; since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" };
    At_forge { head = hd 'a'; round = Some (r 1) }; Refused { head = Some (hd 'a'); refusal = Ours (line "x") };
    Refused { head = None; refusal = Repositorys (line "y") }; given_up ]

let test_k0 () =
  List.iter (fun t -> k "K-0: given up, any tip" `Same given_up ~tip:t ()) [ tip ~head:(hd 'b') 3; tip 0; tip ~head:(hd 'a') 1 ]

let test_k1 () =
  k "K-1: at the forge, at the tip" `Same (At_forge { head = hd 'a'; round = None }) ~tip:(tip ~head:(hd 'a') 2) ();
  k "K-1: waiting, at the tip" `Same
    (Waiting { head = hd 'a'; round = None; since = Timestamp.of_string_exn "2026-11-27T12:00:00Z" })
    ~tip:(tip ~head:(hd 'a') 2) ();
  k "K-1: refused, at the tip" `Same (Refused { head = Some (hd 'a'); refusal = Ours (line "x") }) ~tip:(tip ~head:(hd 'a') 2) ()

let test_k2 () =
  k "K-2: nothing to push, same tip" `Same (Nothing_to_push { tip = Some (hd 'a') }) ~tip:(tip ~head:(hd 'a') 0) ();
  k "K-2: no branch, still none" `Same (Nothing_to_push { tip = None }) ~tip:(tip 0) ()

let test_k3 () =
  (* Any case but a give-up, and but K-1 and K-2's: nothing over the base. *)
  List.iter
    (fun w ->
      if w <> given_up then
        k "K-3: nothing over the base" (`Update (Nothing_to_push { tip = Some (hd 'b') })) w ~tip:(tip ~head:(hd 'b') 0) ())
    all_cases

let test_k4 () =
  k "K-4: unknown, the tip at the forge: adopted for its round"
    (`Update (At_forge { head = hd 'b'; round = Some (r 2) }))
    Unknown ~tip:(tip ~head:(hd 'b') 3) ~forge:(hd 'b') ~round:(r 2) ();
  k "K-4: not when the forge is elsewhere" `Export Unknown ~tip:(tip ~head:(hd 'b') 3) ~forge:(hd 'c') ()

let test_k5 () =
  (* A moved tip, with commits: export, from every case but a give-up. *)
  List.iter (fun w -> if w <> given_up then k "K-5: a moved tip" `Export w ~tip:(tip ~head:(hd 'f') 1) ~forge:(hd 'e') ()) all_cases;
  k "K-5: unknown, no forge branch" `Export Unknown ~tip:(tip ~head:(hd 'b') 1) ()

let () =
  Alcotest.run "coalesce.model"
    [
      ( "compare",
        [ Alcotest.test_case "K-0" `Quick test_k0; Alcotest.test_case "K-1" `Quick test_k1;
          Alcotest.test_case "K-2" `Quick test_k2; Alcotest.test_case "K-3" `Quick test_k3;
          Alcotest.test_case "K-4" `Quick test_k4; Alcotest.test_case "K-5" `Quick test_k5 ] );
    ]
