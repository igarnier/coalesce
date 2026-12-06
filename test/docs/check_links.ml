(* The links odoc does not check (r2t39tx7): those inside the diagrams of the
   architecture pages (docs/architecture), which are raw HTML to it.

   check_links DIR INDEX LIB: DIR holding the architecture's built pages
   (its own .html files; the libraries' are in directories below),
   - every href inside an <svg> of a page is an id of that page (#id), or is
     also a link of the page's text. odoc made that one from a reference it
     resolved, so it leads somewhere. The pages of the modules are not looked
     at: odoc writes them without dune knowing, so no rule can depend on them;
   - there is at least one such link (or this checks nothing);
   - the page INDEX, which replaces the index odoc would make, links the root
     of each library of LIB (the (name …) of each LIB/*/dune). *)

let read path = In_channel.with_open_bin path In_channel.input_all

let find s ~from sub =
  let n = String.length sub in
  let rec go i = if i + n > String.length s then None else if String.sub s i n = sub then Some i else go (i + 1) in
  go from

(* [s] cut at each [a … b]: what is inside them, and the rest. *)
let cut s a b =
  let rec go from inside rest =
    let last () = String.sub s from (String.length s - from) in
    match find s ~from a with
    | None -> (List.rev inside, String.concat "" (List.rev (last () :: rest)))
    | Some i -> (
        let start = i + String.length a in
        match find s ~from:start b with
        | None -> (List.rev inside, String.concat "" (List.rev (last () :: rest)))
        | Some j -> go (j + String.length b) (String.sub s start (j - start) :: inside) (String.sub s from (i - from) :: rest))
  in
  go 0 [] []

let hrefs html = fst (cut html "href=\"" "\"")

(* The links of a page's diagrams, and those that may lead nowhere, with why. *)
let check_page page =
  let html = read page in
  let diagrams, text = cut html "<svg" "</svg>" in
  let links = List.concat_map hrefs diagrams and checked = hrefs text in
  let broken h =
    if String.starts_with ~prefix:"#" h then
      if find html ~from:0 (Printf.sprintf "id=\"%s\"" (String.sub h 1 (String.length h - 1))) = None then Some "no such id in the page"
      else None
    else if List.mem h checked then None
    else Some "in a diagram, but not a link of the text, which odoc checks"
  in
  (links, List.filter_map (fun h -> Option.map (Printf.sprintf "%s: %s: %s" page h) (broken h)) links)

(* The libraries' root modules, from their dune files. *)
let libraries lib =
  Sys.readdir lib |> Array.to_list |> List.sort compare
  |> List.map (fun d -> Filename.concat (Filename.concat lib d) "dune")
  |> List.filter Sys.file_exists
  |> List.concat_map (fun f -> fst (cut (read f) "(name " ")"))
  |> List.filter (String.starts_with ~prefix:"coalesce_")
  |> List.map String.capitalize_ascii

let () =
  match Array.to_list Sys.argv with
  | [ _; dir; index; lib ] ->
      let libraries = libraries lib in
      let pages =
        Sys.readdir dir |> Array.to_list |> List.sort compare
        |> List.filter (fun n -> Filename.check_suffix n ".html")
        |> List.map (fun n -> check_page (Filename.concat dir n))
      in
      let none = if List.concat_map fst pages = [] then [ dir ^ ": no link in a diagram: nothing was checked" ] else [] in
      let no_library = if libraries = [] then [ lib ^ ": no library found: the index was not checked" ] else [] in
      let index = Filename.concat dir index in
      let listed = hrefs (snd (cut (read index) "<svg" "</svg>")) in
      let missing =
        List.filter_map
          (fun l -> if List.mem (l ^ "/index.html") listed then None else Some (Printf.sprintf "%s: no link to the library %s" index l))
          libraries
      in
      let errors = List.concat_map snd pages @ none @ no_library @ missing in
      List.iter prerr_endline errors;
      if errors <> [] then exit 1
  | _ ->
      prerr_endline "usage: check_links DIR INDEX LIB";
      exit 2
