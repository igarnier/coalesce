(* The sequence diagrams of the architecture pages (r2t39tx7).

   sequence PAGE: the page's source on stdout, each block

     @sequence LABEL
     actor KEY | NAME | SUBTITLE | LINK
     phase TITLE | WHEN
     KEY -> KEY | TEXT | LINK
     KEY --> KEY | TEXT | LINK
     note KEY | TEXT
     back N
     @end

   replaced by the diagram, as raw HTML for odoc. [-->] is dashed: an answer,
   or what a component is told without having asked. [back N]: an
   arrow beside the diagram, from there to the Nth phase, above it. Blank lines in a block
   are skipped. LINK may be absent. It is a reference as the page's text has
   them, a library's module and then a value (Coalesce_agent.Code.push) or a
   type (Coalesce_forge.Forge.type-t, its field type-t.merge), or #ID in the page itself. odoc does
   not read it: test/docs checks that the page's text has the same link. *)

let fail fmt = Printf.ksprintf (fun m -> prerr_endline ("sequence: " ^ m); exit 1) fmt

type actor = { key : string; name : string; sub : string; link : string option }

type row =
  | Phase of { title : string; at : string }
  | Message of { from : string; to_ : string; dashed : bool; text : string; link : string option }
  | Note of { on : string; text : string }
  | Back of { phase : int; at : int }  (** [at]: its line *)

let escape s =
  String.concat "" (List.map (function '&' -> "&amp;" | '<' -> "&lt;" | '>' -> "&gt;" | '"' -> "&quot;" | c -> String.make 1 c) (List.of_seq (String.to_seq s)))

(* The page odoc makes of a reference. *)
let href r =
  if String.starts_with ~prefix:"#" r then r
  else
    let modules, rest = List.partition (fun p -> p <> "" && Char.uppercase_ascii p.[0] = p.[0]) (String.split_on_char '.' r) in
    let anchor = match rest with [] -> "" | v :: _ when String.starts_with ~prefix:"type-" v -> "#" ^ String.concat "." rest | [ v ] -> "#val-" ^ v | _ -> fail "not a reference: %s" r in
    String.concat "/" modules ^ "/index.html" ^ anchor

let fields s = List.map String.trim (String.split_on_char '|' s)
let opt = function "" -> None | s -> Some s

let parse_line ~at (actors, rows) line =
  let bad () = fail "line %d: not understood: %s" at line in
  let after p = String.sub line (String.length p) (String.length line - String.length p) in
  let known k = if List.exists (fun a -> a.key = k) actors then k else fail "line %d: no actor %s" at k in
  if line = "" then (actors, rows)
  else if String.starts_with ~prefix:"actor " line then
    match fields (after "actor ") with
    | [ key; name; sub ] -> (actors @ [ { key; name; sub; link = None } ], rows)
    | [ key; name; sub; link ] -> (actors @ [ { key; name; sub; link = opt link } ], rows)
    | _ -> bad ()
  else if String.starts_with ~prefix:"phase " line then
    match fields (after "phase ") with
    | [ title ] -> (actors, Phase { title; at = "" } :: rows)
    | [ title; at ] -> (actors, Phase { title; at } :: rows)
    | _ -> bad ()
  else if String.starts_with ~prefix:"back " line then
    match int_of_string_opt (after "back ") with Some phase -> (actors, Back { phase; at } :: rows) | None -> bad ()
  else if String.starts_with ~prefix:"note " line then
    match fields (after "note ") with [ on; text ] -> (actors, Note { on = known on; text } :: rows) | _ -> bad ()
  else
    let message ends text link =
      match String.split_on_char ' ' ends with
      | [ a; (("->" | "-->") as arrow); b ] when a <> b ->
          (actors, Message { from = known a; to_ = known b; dashed = arrow = "-->"; text; link } :: rows)
      | _ -> bad ()
    in
    match fields line with [ ends; text ] -> message ends text None | [ ends; text; link ] -> message ends text (opt link) | _ -> bad ()

(* ---------- Drawing ---------- *)

let gap = 120
let margin = 58
let head = 46

(* Beside the diagram, for the arrows back. *)
let lane = 12

let draw ~label ~id actors rows =
  let b = Buffer.create 8192 in
  let p fmt = Printf.bprintf b fmt in
  let x key =
    let rec go i = function [] -> fail "no actor %s" key | a :: r -> if a.key = key then margin + (i * gap) else go (i + 1) r in
    go 0 actors
  in
  let width = (2 * margin) + ((List.length actors - 1) * gap) in
  let height_of = function Phase _ -> 44 | Message _ -> 30 | Note _ -> 26 | Back _ -> 0 in
  let backs = List.length (List.filter (function Back _ -> true | _ -> false) rows) in
  let full = if backs = 0 then width else width + 8 + (backs * lane) in
  let body = List.fold_left (fun h r -> h + height_of r) 0 rows in
  let bottom = head + 14 + body + 16 in
  let height = bottom + head + 4 in
  (* Never under five sixths of its size, so that it can be read: in a narrow
     window, it scrolls in its box, which [contain] keeps from widening the
     page. *)
  p {|<div style="overflow-x:auto;contain:inline-size"><svg viewBox="0 0 %d %d" role="img" aria-label="%s" style="width:100%%;min-width:%dpx;max-width:%dpx;height:auto;display:block;margin:1em auto;font-family:inherit">|} full height (escape label) (full * 5 / 6) full;
  p "\n<defs><marker id=\"%s\" viewBox=\"0 0 8 8\" refX=\"8\" refY=\"4\" markerWidth=\"7\" markerHeight=\"7\" orient=\"auto\"><path d=\"M0 0L8 4L0 8z\" fill=\"currentColor\"/></marker></defs>\n" id;
  List.iter (fun a -> p "<path d=\"M%d %dV%d\" stroke=\"currentColor\" stroke-opacity=\".3\"/>\n" (x a.key) head bottom) actors;
  let linked link s = match link with Some l -> p {|<a href="%s">%s</a>|} (href l) s; p "\n" | None -> p "%s\n" s in
  let colour link = if link = None then "currentColor" else "var(--link-color)" in
  let actor y a =
    linked a.link
      (Printf.sprintf
         {|<rect x="%d" y="%d" width="110" height="%d" rx="5" style="fill:var(--main-background);stroke:%s" stroke-width="1.5"/><text x="%d" y="%d" font-size="14" font-weight="600" text-anchor="middle" style="fill:%s">%s</text><text x="%d" y="%d" font-size="11" text-anchor="middle" fill="currentColor">%s</text>|}
         (x a.key - 55) y (head - 4) (colour a.link) (x a.key) (y + 18) (colour a.link) (escape a.name) (x a.key) (y + 33) (escape a.sub))
  in
  List.iter (actor 2) actors;
  (* Text over the lifelines, which it hides. *)
  let over = {|style="paint-order:stroke;stroke:var(--main-background);stroke-width:5px;fill:|} in
  let y = ref (head + 14) in
  (* Where each phase's band is, for the arrows back to it. *)
  let phases = ref [] and used = ref 0 in
  List.iter
    (fun r ->
      (match r with
      | Phase { title; at } ->
          phases := !phases @ [ !y + 22 ];
          p {|<rect x="2" y="%d" width="%d" height="24" rx="4" style="fill:var(--main-background)"/><rect x="2" y="%d" width="%d" height="24" rx="4" fill="currentColor" fill-opacity=".08"/>|} (!y + 10) (width - 4) (!y + 10) (width - 4);
          p {|<text x="12" y="%d" font-size="14" font-weight="600" fill="currentColor">%s</text>|} (!y + 27) (escape title);
          if at <> "" then p {|<text x="%d" y="%d" font-size="12.5" text-anchor="end" fill="currentColor">%s</text>|} (width - 12) (!y + 26) (escape at);
          p "\n"
      | Message { from; to_; dashed; text; link } ->
          let a = x from and z = x to_ in
          let line = !y + 25 in
          p {|<path d="M%d %dH%d" fill="none" stroke="currentColor" stroke-opacity=".75"%s marker-end="url(#%s)"/>|} a line z (if dashed then {| stroke-dasharray="5 4"|} else "") id;
          linked link (Printf.sprintf {|<text x="%d" y="%d" font-size="13" text-anchor="middle" %s%s">%s</text>|} ((a + z) / 2) (line - 6) over (colour link) (escape text))
      | Note { on; text } ->
          p {|<text x="%d" y="%d" font-size="12.5" font-style="italic" text-anchor="middle" %scurrentColor">%s</text>|} (x on) (!y + 19) over (escape text);
          p "\n"
      | Back { phase; at } ->
          let target =
            match if phase < 1 then None else List.nth_opt !phases (phase - 1) with
            | Some t -> t
            | None -> fail "line %d: back %d: no such phase before it" at phase
          in
          incr used;
          (* Apart where they arrive too. *)
          p {|<path d="M%d %dH%dV%dH%d" fill="none" stroke="currentColor" stroke-opacity=".75" marker-end="url(#%s)"/>|} (width - 2) (!y + 4)
            (width + 2 + (!used * lane)) (target - 10 + (!used * 6)) (width + 1) id;
          p "\n");
      y := !y + height_of r)
    rows;
  List.iter (actor (bottom + 2)) actors;
  p "</svg></div>";
  Buffer.contents b

let () =
  let file = match Sys.argv with [| _; f |] -> f | _ -> fail "usage: sequence PAGE" in
  let lines = String.split_on_char '\n' (In_channel.with_open_bin file In_channel.input_all) in
  let n = ref 0 in
  let block = ref None and start = ref 0 in
  List.iteri
    (fun i line ->
      let at = i + 1 in
      match !block with
      | None when String.starts_with ~prefix:"@sequence " line ->
          incr n;
          start := at;
          block := Some (String.sub line 10 (String.length line - 10), ([], []))
      | None -> print_string (if i = List.length lines - 1 then line else line ^ "\n")
      | Some (label, (actors, rows)) when line = "@end" ->
          if rows = [] then fail "line %d: an empty diagram" at;
          Printf.printf "{%%html:\n%s\n%%}\n" (draw ~label ~id:(Printf.sprintf "seq%d" !n) actors (List.rev rows));
          block := None
      | Some (label, d) -> block := Some (label, parse_line ~at d (String.trim line)))
    lines;
  if !block <> None then fail "line %d: a diagram without its @end" !start
