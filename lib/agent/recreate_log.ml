module K = Control_plane.Problem_kind

type entry = { at : float; told : bool }
type t = { file : string option; tbl : (string, entry) Hashtbl.t; log : string -> unit }

(* "<sandbox>|<kind>": a sandbox's key or id holds no "|". *)
let key sandbox k = sandbox ^ "|" ^ K.to_string (K.of_recreatable k)
let day = 86400.

let load file =
  let tbl = Hashtbl.create 8 in
  let now = Unix.gettimeofday () in
  (match Yojson.Safe.from_file file with
  | `Assoc l ->
      List.iter
        (fun (k, v) ->
          match v with
          | `Assoc f -> (
              let at = match List.assoc_opt "at" f with Some (`Float x) -> Some x | Some (`Int n) -> Some (float n) | _ -> None in
              let told = List.assoc_opt "told" f = Some (`Bool true) in
              match at with Some at when now -. at < day -> Hashtbl.replace tbl k { at; told } | _ -> ())
          | _ -> ())
        l
  | _ -> ()
  | exception (Sys_error _ | Yojson.Json_error _) -> ());
  tbl

let create ~file ~log = { file; tbl = (match file with Some f -> load f | None -> Hashtbl.create 8); log }
let file_for ~state_file = state_file ^ ".recreates"

let save t =
  match t.file with
  | None -> ()
  | Some file -> (
      let json = `Assoc (Hashtbl.fold (fun k e acc -> (k, `Assoc [ ("at", `Float e.at); ("told", `Bool e.told) ]) :: acc) t.tbl []) in
      let tmp = file ^ ".tmp" in
      try
        (try Sys.mkdir (Filename.dirname file) 0o700 with Sys_error _ -> ());
        Yojson.Safe.to_file tmp json;
        Sys.rename tmp file
      with Sys_error e -> t.log ("saving the recreates: " ^ e))

let find t ~sandbox k = Hashtbl.find_opt t.tbl (key sandbox k)

let recreated t ~sandbox k ~at =
  Hashtbl.replace t.tbl (key sandbox k) { at; told = false };
  save t

let told t ~sandbox k =
  match Hashtbl.find_opt t.tbl (key sandbox k) with
  | Some e ->
      Hashtbl.replace t.tbl (key sandbox k) { e with told = true };
      save t
  | None -> ()
