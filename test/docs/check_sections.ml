(* check_sections SPEC.md PATH…: each section of SPEC that the sources below
   each PATH name is one it has (r2t39tx7). Those after the word SPEC, with
   the ones that follow in the same list ("SPEC §3.2, §3.4 and §4"). A § by
   itself is not looked at: it may be another document's (an RFC's, a design
   note's). *)

let read path = In_channel.with_open_bin path In_channel.input_all

let rec files path =
  if Sys.is_directory path then
    Sys.readdir path |> Array.to_list |> List.sort compare |> List.concat_map (fun n -> files (Filename.concat path n))
  else if List.mem (Filename.extension path) [ ".ml"; ".mli"; ".md"; ".mld" ] then [ path ]
  else []

let num = "[0-9]+\\(\\.[0-9]+\\)*"

(* The matches of [re] in [s], each with its index, [f] read on it. *)
let all re s f =
  let re = Str.regexp re in
  let rec go i acc =
    match Str.search_forward re s i with
    | j ->
        let x = (j, f ()) and e = Str.match_end () in
        go (max e (j + 1)) (x :: acc)
    | exception Not_found -> List.rev acc
  in
  go 0 []

let line s i =
  let n = ref 1 in
  String.iteri (fun j c -> if j < i && c = '\n' then incr n) s;
  !n

let () =
  let spec = read Sys.argv.(1) in
  let sections = List.map snd (all ("^#+ \\(" ^ num ^ "\\)\\.? ") spec (fun () -> Str.matched_group 1 spec)) in
  let seen = ref 0 and bad = ref 0 in
  let paths = List.concat_map files (List.tl (List.tl (Array.to_list Sys.argv))) in
  List.iter
    (fun path ->
      let s = read path in
      let one = "§[ \n]*" ^ num in
      all ("SPEC\\(\\.md\\)?[ \n]+" ^ one ^ "\\(\\(,\\|[ \n]and\\|[ \n]or\\|, and\\)[ \n]+" ^ one ^ "\\)*") s (fun () -> Str.matched_string s)
      |> List.iter (fun (i, refs) ->
             all num refs (fun () -> Str.matched_string refs)
             |> List.iter (fun (j, n) ->
                    incr seen;
                    if not (List.mem n sections) then begin
                      incr bad;
                      Printf.eprintf "%s:%d: SPEC has no §%s\n" path (line s (i + j)) n
                    end)))
    paths;
  if !seen = 0 then prerr_endline "no section of SPEC named: this checks nothing";
  if !bad > 0 || !seen = 0 then exit 1
