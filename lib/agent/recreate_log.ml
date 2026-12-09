module K = Control_plane.Problem_kind

type entry = { at : float; count : int; last : float; told : bool; persisted : bool }

(* What was said of a recreate not done yet: announced, and perhaps also that its
   deletion failed. *)
type said = { made : string option; not_deleted : bool }

(* By sandbox, then kind (their names): two parts, never joined, so no
   character of a sandbox's key or id is reserved. *)
type t = { file : string option; tbl : (string * string, entry) Hashtbl.t; said : (string * string, said) Hashtbl.t; log : string -> unit }

type cause = Problem of K.recreatable | Egress_not_accepted | Crashed

(* The names in the file: a problem's kind, or "egress-not-accepted"
   (d1pma4vc), which no problem kind is: abscind's are egress-refused,
   egress-refused-more and egress-policy-*; one named so would share its
   entry. *)
let kind = function
  | Problem k -> K.to_string (K.of_recreatable k)
  | Egress_not_accepted -> "egress-not-accepted"
  | Crashed -> "crashed"

(* One rule for every cause (x8bmhnqy): a budget of recreates within a
   period, in one place. A crash may be once in a while (an agent dying
   mid-turn): three within the hour is one that dies as it starts. *)
let period = 3600.
let budget = function Problem _ | Egress_not_accepted -> 1 | Crashed -> 3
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
        let num k = match List.assoc_opt k f with Some (`Float x) -> Some x | Some (`Int n) -> Some (float n) | _ -> None in
        match num "at" with
        | Some at ->
            (* A file from before x8bmhnqy: one recreate, at [at]. *)
            let count = match List.assoc_opt "count" f with Some (`Int n) when n >= 1 -> n | _ -> 1 in
            let last = Option.value (num "last") ~default:at in
            let flag k = List.assoc_opt k f = Some (`Bool true) in
            Some { at; count; last; told = flag "told"; persisted = flag "persisted" || flag "told" }
        | None -> None)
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
                     (* Kept while recreated within the day: a sandbox
                        recreated at least daily stays told. *)
                     | Some e when now -. e.last < day -> Hashtbl.replace tbl (sandbox, k) e
                     | Some _ -> ()
                     | None -> bad (Printf.sprintf "an entry of %s is not {at, told}" sandbox))
                   kinds
             | _ -> bad (Printf.sprintf "%s is not an object of kinds" sandbox))
           sandboxes
     | _ -> bad "not an object of sandboxes"
     | exception (Sys_error e | Yojson.Json_error e) -> bad e);
  tbl

let create ~file ~log = { file; tbl = (match file with Some f -> load ~log f | None -> Hashtbl.create 8); said = Hashtbl.create 8; log }
let file_for ~state_file = state_file ^ ".recreates"

let save t =
  match t.file with
  | None -> ()
  | Some file -> (
      let by_sandbox = Hashtbl.create 8 in
      Hashtbl.iter
        (fun (s, k) e ->
          let prev = Option.value (Hashtbl.find_opt by_sandbox s) ~default:[] in
          Hashtbl.replace by_sandbox s
            ((k, `Assoc [ ("at", `Float e.at); ("count", `Int e.count); ("last", `Float e.last); ("told", `Bool e.told); ("persisted", `Bool e.persisted) ]) :: prev))
        t.tbl;
      let json = `Assoc (Hashtbl.fold (fun s kinds acc -> (s, `Assoc kinds) :: acc) by_sandbox []) in
      let tmp = file ^ ".tmp" in
      try
        (match Coalesce_fsutil.Dirs.make (Filename.dirname file) with Ok () -> () | Error e -> raise (Sys_error e));
        Yojson.Safe.to_file tmp json;
        Sys.rename tmp file
      with Sys_error e -> t.log ("saving the recreates: " ^ e))

let find t ~sandbox k = Hashtbl.find_opt t.tbl (sandbox, kind k)

let allowed t ~sandbox k ~now =
  match find t ~sandbox k with
  | None -> true
  | Some e -> now -. e.at >= period || e.count < budget k

type recorded = { r_sandbox : string; r_cause : cause; r_last : float option  (** [last] before it, put back by [forget] *) }

let recreated t ~sandbox k ~at =
  let prev = find t ~sandbox k in
  let e =
    match prev with
    (* Within the window: one more. *)
    | Some e when at -. e.at < period -> { e with count = e.count + 1; last = at }
    (* A new window: told handed on only while the loop goes on: the
       window just ended was seen persisting (a Persists carried out in
       it) and this one follows it directly (within a period of its end).
       Otherwise the sandbox recovered: told cleared, the next persisting
       said again (coalesce-52: "used its budget" is not "left down", for
       a budget of one). *)
    | Some e ->
        let goes_on = e.persisted && at -. e.at < 2. *. period in
        { at; count = 1; last = at; told = e.told && goes_on; persisted = false }
    | None -> { at; count = 1; last = at; told = false; persisted = false }
  in
  Hashtbl.replace t.tbl (sandbox, kind k) e;
  save t;
  { r_sandbox = sandbox; r_cause = k; r_last = Option.map (fun (e : entry) -> e.last) prev }

let forget t { r_sandbox = sandbox; r_cause = k; r_last } =
  match find t ~sandbox k with
  | Some e when e.count > 1 ->
      Hashtbl.replace t.tbl (sandbox, kind k) { e with count = e.count - 1; last = Option.value r_last ~default:e.last };
      save t
  | Some _ ->
      Hashtbl.remove t.tbl (sandbox, kind k);
      save t
  | None -> ()

let first_said t ~sandbox ~made k =
  match Hashtbl.find_opt t.said (sandbox, kind k) with
  | Some s when s.made = made -> false
  | _ ->
      Hashtbl.replace t.said (sandbox, kind k) { made; not_deleted = false };
      true

let first_not_deleted t { r_sandbox; r_cause; _ } =
  match Hashtbl.find_opt t.said (r_sandbox, kind r_cause) with
  | Some s when not s.not_deleted ->
      Hashtbl.replace t.said (r_sandbox, kind r_cause) { s with not_deleted = true };
      true
  | _ -> false

let deleted t { r_sandbox; r_cause; _ } = Hashtbl.remove t.said (r_sandbox, kind r_cause)

let told t ~sandbox k =
  match Hashtbl.find_opt t.tbl (sandbox, kind k) with
  | Some e ->
      Hashtbl.replace t.tbl (sandbox, kind k) { e with told = true };
      save t
  | None -> ()

let persisted t ~sandbox k =
  match Hashtbl.find_opt t.tbl (sandbox, kind k) with
  | Some e when not e.persisted ->
      Hashtbl.replace t.tbl (sandbox, kind k) { e with persisted = true };
      save t
  | Some _ | None -> ()
