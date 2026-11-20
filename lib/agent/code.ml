(* The project's code on the agent host's side (SPEC §10.4, Code): a mirror
   of the project's repository ([repository] in coalesce.toml), fetched with
   this machine's git environment (its ssh agent, its credential helper);
   bundles made from it to seed and update workstream sandboxes; and the
   bundles a sandbox exports, checked, then fetched and pushed. Neither the
   sandbox nor the control plane ever holds a forge credential. *)

type t = {
  git : string list -> (string, string) result;  (** run git: its output *)
  dir : string;  (** the bare mirror *)
  url : string;
  branch : string;  (** the project's base branch *)
  tmp : string;  (** where bundles are written *)
}

let ( let* ) = Result.bind
let git t args = t.git ("-C" :: t.dir :: args)

(** The mirror in [dir], created if needed, its remote set to [url]. *)
let mirror ~git ~dir ~url ~branch =
  let t = { git; dir; url; branch; tmp = Filename.dirname dir } in
  let* () =
    if Sys.file_exists dir then Result.map ignore (git [ "-C"; dir; "remote"; "set-url"; "origin"; url ])
    else
      let* _ = git [ "init"; "--quiet"; "--bare"; dir ] in
      Result.map ignore (git [ "-C"; dir; "remote"; "add"; "origin"; url ])
  in
  Ok t

(** Fetch every branch of the repository into the mirror (same names). *)
let fetch t = Result.map ignore (git t [ "fetch"; "--quiet"; "--prune"; "origin"; "+refs/heads/*:refs/heads/*" ])

(** The tip of [branch] (default: the base branch) in the mirror. *)
let tip ?branch t =
  let b = Option.value branch ~default:t.branch in
  Result.map String.trim (git t [ "rev-parse"; "--verify"; "--quiet"; "refs/heads/" ^ b ^ "^{commit}" ])

let has t sha = Result.is_ok (git t [ "cat-file"; "-e"; sha ^ "^{commit}" ])

let temp t = Filename.temp_file ~temp_dir:t.tmp "coalesce-" ".bundle"

(** A bundle of the base branch, complete, or since [since] when the
    mirror has it; [None] when there is nothing new. The caller removes the
    file. *)
let bundle t ?since () =
  let* tip = tip t in
  match since with
  | Some s when s = tip -> Ok None
  | _ ->
      let file = temp t in
      let range = match since with Some s when has t s -> s ^ ".." ^ t.branch | _ -> t.branch in
      match git t [ "bundle"; "create"; "--quiet"; file; range ] with
      | Ok _ -> Ok (Some file)
      | Error e ->
          (try Sys.remove file with Sys_error _ -> ());
          Error ("git bundle create: " ^ e)

(** Bring [sandbox]'s copy of the base branch up to date, given its
    upstream refs ([None]: no repository yet, which the first import creates
    on branch [start]). *)
let seed t ~(import : branch:string -> ?start:string -> string -> (unit, string) result) ~upstream ~start =
  let since = Option.bind upstream (List.assoc_opt t.branch) in
  let* file = bundle t ?since () in
  match file with
  | None -> Ok `Up_to_date
  | Some file ->
      let r =
        match upstream with
        | None -> import ~branch:t.branch ~start file
        | Some _ -> import ~branch:t.branch file
      in
      (try Sys.remove file with Sys_error _ -> ());
      Result.map (fun () -> if upstream = None then `Created else `Updated) r
