module K = Control_plane.Problem_kind

type entry = { at : float; told : bool }

(* By sandbox, then kind (their names): two parts, never joined, so no
   character of a sandbox's key or id is reserved. *)
type t = { file : string option; tbl : (string * string, entry) Hashtbl.t; log : string -> unit }

type cause = Problem of K.recreatable | Egress_not_accepted

(* The names in the file: a problem's kind, or "egress-not-accepted"
   (d1pma4vc), which no problem kind is: abscind's are egress-refused,
   egress-refused-more and egress-policy-*; one named so would share its
   entry. *)
let kind = function Problem k -> K.to_string (K.of_recreatable k) | Egress_not_accepted -> "egress-not-accepted"
let day = 86400.

(* The file: {"<sandbox>": {"<kind>": {"at": seconds, "told": bool}}}.
   Missing: empty, silently (none written yet). Unreadable or not of that
   form: empty, said, since what it was there to prevent (a second
   recreate within the hour) may then happen. *)
let load ~log file =
  let tbl = Hashtbl.create 8 in
  let now = Unix.gettimeofday () in
  let entry = function
    | `Assoc f -> (
        let at = match List.assoc_opt "at" f with Some (`Float x) -> Some x | Some (`Int n) -> Some (float n) | _ -> None in
        match at with Some at -> Some { at; told = List.assoc_opt "told" f = Some (`Bool true) } | None -> None)
    | _ -> None
  in
  let bad why = log (Printf.sprintf "the recreates' file %s: %s; read as empty (a sandbox recreated within the hour may be recreated again)" file why) in
  (if Sys.file_exists file then
     match Yojson.Safe.from_file file with
     | `Assoc sandboxes ->
         List.iter
           (fun (sandbox, kinds) ->
             match kinds with
             | `Assoc kinds ->
                 List.iter
                   (fun (k, v) ->
                     match entry v with
                     | Some e when now -. e.at < day -> Hashtbl.replace tbl (sandbox, k) e
                     | Some _ -> ()
                     | None -> bad (Printf.sprintf "an entry of %s is not {at, told}" sandbox))
                   kinds
             | _ -> bad (Printf.sprintf "%s is not an object of kinds" sandbox))
           sandboxes
     | _ -> bad "not an object of sandboxes"
     | exception (Sys_error e | Yojson.Json_error e) -> bad e);
  tbl

let create ~file ~log = { file; tbl = (match file with Some f -> load ~log f | None -> Hashtbl.create 8); log }
let file_for ~state_file = state_file ^ ".recreates"

let save t =
  match t.file with
  | None -> ()
  | Some file -> (
      let by_sandbox = Hashtbl.create 8 in
      Hashtbl.iter
        (fun (s, k) e ->
          let prev = Option.value (Hashtbl.find_opt by_sandbox s) ~default:[] in
          Hashtbl.replace by_sandbox s ((k, `Assoc [ ("at", `Float e.at); ("told", `Bool e.told) ]) :: prev))
        t.tbl;
      let json = `Assoc (Hashtbl.fold (fun s kinds acc -> (s, `Assoc kinds) :: acc) by_sandbox []) in
      let tmp = file ^ ".tmp" in
      try
        (try Sys.mkdir (Filename.dirname file) 0o700 with Sys_error _ -> ());
        Yojson.Safe.to_file tmp json;
        Sys.rename tmp file
      with Sys_error e -> t.log ("saving the recreates: " ^ e))

let find t ~sandbox k = Hashtbl.find_opt t.tbl (sandbox, kind k)

let recreated t ~sandbox k ~at =
  Hashtbl.replace t.tbl (sandbox, kind k) { at; told = false };
  save t

let forget t ~sandbox k =
  if Hashtbl.mem t.tbl (sandbox, kind k) then begin
    Hashtbl.remove t.tbl (sandbox, kind k);
    save t
  end

let told t ~sandbox k =
  match Hashtbl.find_opt t.tbl (sandbox, kind k) with
  | Some e ->
      Hashtbl.replace t.tbl (sandbox, kind k) { e with told = true };
      save t
  | None -> ()
