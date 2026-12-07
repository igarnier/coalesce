(* Thin wrapper over git plumbing commands, run as subprocesses through Eio.

   The server never checks out a working tree: it reads objects and refs,
   builds trees in a temporary index file, and moves the branch with
   compare-and-swap (SPEC §8.2). Every call ignores the user's global and
   system git configuration, so signing settings and hooks cannot interfere. *)

type oid = string

let is_oid = Coalesce_core.Object_id.is_valid

let oid s = if is_oid s then Some s else None

(* An oid from git's own output, checked all the same (coalesce-65): git
   prints none that is not, but our parsing of its output could go wrong;
   an oid is hex of 40 or 64 without exception, which is what lets every
   command line trust one. *)
let of_git ~cmd s =
  if is_oid s then s else invalid_arg (Printf.sprintf "git %s: %S is not an object id (its output misread)" cmd s)

exception Error of { args : string list; status : int; stderr : string }

let () =
  Printexc.register_printer (function
    | Error { args; status; stderr } ->
        Some
          (Printf.sprintf "git %s: exit %d: %s" (String.concat " " args) status
             (String.trim stderr))
    | _ -> None)

type t = {
  git_dir : string;
  run : ?stdin:string -> ?env:(string * string) list -> string list -> int * string * string;
}

(* Variables set by git around a pre-receive hook: the pushed objects live in
   a quarantine directory, visible only through these (githooks(5)). *)
let quarantine_vars = [ "GIT_OBJECT_DIRECTORY"; "GIT_ALTERNATE_OBJECT_DIRECTORIES"; "GIT_QUARANTINE_PATH" ]

let base_env ~quarantine =
  let keep kv =
    (not (String.starts_with ~prefix:"GIT_" kv))
    || quarantine
       && List.exists (fun v -> String.starts_with ~prefix:(v ^ "=") kv) quarantine_vars
  in
  Unix.environment () |> Array.to_list
  |> List.filter keep
  |> Array.of_list
  |> Eio.Process.Env.of_array
  |> Eio.Process.Env.override
       [
         ("GIT_CONFIG_GLOBAL", Some "/dev/null");
         ("GIT_CONFIG_NOSYSTEM", Some "1");
         ("LC_ALL", Some "C");
       ]

let make_runner ?(quarantine = false) mgr =
  let base = base_env ~quarantine in
  fun ?stdin ?(env = []) args ->
    let out = Buffer.create 4096 and err = Buffer.create 256 in
    let env = Eio.Process.Env.override (List.map (fun (k, v) -> (k, Some v)) env) base in
    let status =
      Eio.Switch.run @@ fun sw ->
      let stdin = Eio.Flow.string_source (Option.value stdin ~default:"") in
      let p =
        Eio.Process.spawn ~sw mgr ~stdin ~stdout:(Eio.Flow.buffer_sink out)
          ~stderr:(Eio.Flow.buffer_sink err) ~env ("git" :: args)
      in
      Eio.Process.await p
    in
    let code = match status with `Exited n -> n | `Signaled n -> 128 + n in
    (code, Buffer.contents out, Buffer.contents err)

(** A repository handle. Commands run without any inherited [GIT_*]
    variable, except, with [~quarantine:true], those exposing the objects of
    a push under validation: a pre-receive hook (SPEC §8.4) must see the
    pushed objects, which git keeps in a quarantine directory until the hook
    accepts them. *)
let v ?quarantine mgr ~git_dir = { git_dir; run = make_runner ?quarantine mgr }

(* Run a command; [ok] lists the accepted exit codes. *)
let call ?stdin ?env ?(ok = [ 0 ]) t args =
  let args = ("--git-dir=" ^ t.git_dir) :: args in
  let code, out, err = t.run ?stdin ?env args in
  if List.mem code ok then (code, out) else raise (Error { args; status = code; stderr = err })

let output ?stdin ?env t args = snd (call ?stdin ?env t args)
let trim_nl s = if String.ends_with ~suffix:"\n" s then String.sub s 0 (String.length s - 1) else s
let split_z s = String.split_on_char '\000' s |> List.filter (( <> ) "")

let init_bare mgr ~git_dir ~branch =
  let run = make_runner mgr in
  match run [ "init"; "--quiet"; "--bare"; "--initial-branch=" ^ branch; git_dir ] with
  | 0, _, _ -> v mgr ~git_dir
  | status, _, stderr -> raise (Error { args = [ "init"; git_dir ]; status; stderr })

let rev_parse t rev =
  match call ~ok:[ 0; 1; 128 ] t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; rev ^ "^{commit}" ] with
  | 0, out -> Some (of_git ~cmd:"rev-parse" (trim_nl out))
  | _ -> None

let branch_ref branch = "refs/heads/" ^ branch

type entry = { mode : string; oid : oid; path : string }

(* "<mode> <type> <oid>\t<path>" records. *)
let parse_ls_tree out =
  split_z out
  |> List.filter_map (fun rec_ ->
         match String.index_opt rec_ '\t' with
         | None -> None
         | Some i -> (
             let path = String.sub rec_ (i + 1) (String.length rec_ - i - 1) in
             match String.split_on_char ' ' (String.sub rec_ 0 i) with
             | [ mode; "blob"; oid ] -> Some { mode; oid = of_git ~cmd:"ls-tree" oid; path }
             | _ -> None))

(** Every entry of a commit's tree, whatever its type (blob, commit: a
    gitlink, ...), with its mode: what a push may not bring (ydc9why4). *)
let entries_all t commit =
  split_z (output t [ "ls-tree"; "-r"; "-z"; "--full-tree"; "--end-of-options"; commit ])
  |> List.filter_map (fun rec_ ->
         match String.index_opt rec_ '\t' with
         | None -> None
         | Some i -> (
             let path = String.sub rec_ (i + 1) (String.length rec_ - i - 1) in
             match String.split_on_char ' ' (String.sub rec_ 0 i) with
             | [ mode; kind; _ ] -> Some (mode, kind, path)
             | _ -> None))

(** All blobs of a commit's tree, optionally restricted to a directory. *)
let ls_tree ?dir t commit =
  let paths = match dir with None -> [] | Some d -> [ "--"; d ] in
  parse_ls_tree (output t ([ "ls-tree"; "-r"; "-z"; "--full-tree"; "--end-of-options"; commit ] @ paths))

(** All blobs with their sizes in bytes ([ls-tree -l]): what a reader
    checks before reading one (j8kjmqq1). *)
let ls_tree_sized ?dir t commit =
  let paths = match dir with None -> [] | Some d -> [ "--"; d ] in
  split_z (output t ([ "ls-tree"; "-r"; "-l"; "-z"; "--full-tree"; "--end-of-options"; commit ] @ paths))
  |> List.filter_map (fun rec_ ->
         match String.index_opt rec_ '\t' with
         | None -> None
         | Some i -> (
             let path = String.sub rec_ (i + 1) (String.length rec_ - i - 1) in
             (* "<mode> blob <oid> <size, padded>" *)
             match List.filter (( <> ) "") (String.split_on_char ' ' (String.sub rec_ 0 i)) with
             | [ mode; "blob"; oid; size ] -> (
                 match int_of_string_opt size with Some n -> Some ({ mode; oid = of_git ~cmd:"ls-tree" oid; path }, n) | None -> None)
             | _ -> None))

(** Contents of many blobs, in one [cat-file --batch] process. An object
    that is missing, which git answers with status 0, is an {!Error} too
    (4sh91ayx). *)
let cat_blobs t oids =
  match oids with
  | [] -> []
  | _ ->
      let out = output ~stdin:(String.concat "\n" oids ^ "\n") t [ "cat-file"; "--batch" ] in
      let len = String.length out in
      let fail stderr = raise (Error { args = [ "cat-file"; "--batch" ]; status = 0; stderr }) in
      let rec go pos acc = function
        | [] -> List.rev acc
        | oid :: rest -> (
            let nl =
              match if pos <= len then String.index_from_opt out pos '\n' else None with
              | Some nl -> nl
              | None -> fail "truncated output"
            in
            let header = String.sub out pos (nl - pos) in
            match String.split_on_char ' ' header with
            | [ _; "blob"; size ] ->
                let size = int_of_string size in
                if nl + 1 + size > len then fail "truncated output";
                let content = String.sub out (nl + 1) size in
                go (nl + 1 + size + 1) (content :: acc) rest
            | [ _; "missing" ] -> fail (Printf.sprintf "object %s is missing" oid)
            | _ -> fail (Printf.sprintf "unexpected %S for %s" header oid))
      in
      go 0 [] oids

(** Contents of [path] at [commit], if it exists. *)
let show t commit path =
  match call ~ok:[ 0; 128 ] t [ "cat-file"; "blob"; "--end-of-options"; commit ^ ":" ^ path ] with
  | 0, out -> Some out
  | _ -> None

let hash_object t content =
  of_git ~cmd:"hash-object" (trim_nl (output ~stdin:content t [ "hash-object"; "-w"; "--stdin" ]))

(** A tree equal to [base]'s tree with [changes] applied: [Some content]
    writes a file, [None] removes it. Uses a temporary index file. *)
let write_tree t ~base changes =
  let index =
    Filename.concat t.git_dir (Printf.sprintf "coalesce-index-%d-%d" (Unix.getpid ()) (Random.bits ()))
  in
  let env = [ ("GIT_INDEX_FILE", index) ] in
  Fun.protect
    ~finally:(fun () -> try Sys.remove index with Sys_error _ -> ())
    (fun () ->
      (match base with
      | Some commit -> ignore (output ~env t [ "read-tree"; "--end-of-options"; commit ])
      | None -> ignore (output ~env t [ "read-tree"; "--empty" ]));
      (* NUL-terminated entries (-z): no path can end one and start
         another. And the last line before git: a path with a NUL or a
         newline is a bug wherever it came from (ydc9why4), not an entry. *)
      let info =
        List.map
          (fun (path, content) ->
            if String.contains path '\000' || String.contains path '\n' then
              invalid_arg (Printf.sprintf "Git.write_tree: a NUL or a newline in the path %S" path);
            (* Always a plain file's mode: never a symlink or a gitlink. *)
            match content with
            | Some c -> Printf.sprintf "100644 %s\t%s\000" (hash_object t c) path
            | None -> Printf.sprintf "0 %s\t%s\000" (String.make 40 '0') path)
          changes
      in
      ignore (output ~env ~stdin:(String.concat "" info) t [ "update-index"; "-z"; "--add"; "--remove"; "--index-info" ]);
      of_git ~cmd:"write-tree" (trim_nl (output ~env t [ "write-tree" ])))

type person = { name : string; email : string; date : string }

let commit_tree t ~tree ~parent ~author ~committer ~message =
  let parents = match parent with None -> [] | Some p -> [ "-p"; p ] in
  let env =
    [
      ("GIT_AUTHOR_NAME", author.name); ("GIT_AUTHOR_EMAIL", author.email);
      ("GIT_AUTHOR_DATE", author.date); ("GIT_COMMITTER_NAME", committer.name);
      ("GIT_COMMITTER_EMAIL", committer.email); ("GIT_COMMITTER_DATE", committer.date);
    ]
  in
  of_git ~cmd:"commit-tree" (trim_nl (output ~env ~stdin:message t (([ "commit-tree"; "--no-gpg-sign" ] @ parents) @ [ "--end-of-options"; tree ])))

(** Move [ref_] from [old] (None: must not exist) to [new_]. *)
let update_ref t ~ref_ ~old ~new_ =
  match call ~ok:[ 0; 1; 128 ] t [ "update-ref"; "--end-of-options"; ref_; new_; Option.value old ~default:"" ] with
  | 0, _ -> Ok ()
  | _ ->
      let current = rev_parse t ref_ in
      if Option.equal String.equal current old then
        raise (Error { args = [ "update-ref"; ref_ ]; status = 1; stderr = "update failed" })
      else Error `Conflict

type change = Added | Modified | Deleted

type diff_entry = { change : change; path : string; new_oid : oid }

(** Blob changes between two commits (no rename detection). *)
let diff_tree t old new_ =
  let out = output t [ "diff-tree"; "-r"; "-z"; "--no-renames"; "--no-commit-id"; "--end-of-options"; old; new_ ] in
  (* ":<old mode> <new mode> <old oid> <new oid> <status>" NUL "<path>" NUL *)
  let rec go acc = function
    | meta :: path :: rest when String.length meta > 0 && meta.[0] = ':' -> (
        match String.split_on_char ' ' meta with
        | [ _; _; _; new_oid; status ] ->
            let change =
              match status.[0] with 'A' -> Added | 'D' -> Deleted | _ -> Modified
            in
            go ({ change; path; new_oid = of_git ~cmd:"diff-tree" new_oid } :: acc) rest
        | _ -> go acc rest)
    | _ :: rest -> go acc rest
    | [] -> List.rev acc
  in
  go [] (split_z out)

(** Commits in [(from, to_]], oldest first, following first parents. *)
let rev_list t ~from ~to_ =
  let range = match from with None -> [ to_ ] | Some f -> [ f ^ ".." ^ to_ ] in
  output t ([ "rev-list"; "--reverse"; "--first-parent"; "--end-of-options" ] @ range)
  |> String.split_on_char '\n' |> List.filter (( <> ) "") |> List.map (of_git ~cmd:"rev-list")

let first_parent t commit = rev_parse t (commit ^ "^1")

(** Every commit reachable from [to_] and not from [from] (all parents),
    with its Coalesce-Op trailers' values, those that have one. *)
let op_trailers t ~from ~to_ =
  let range = match from with None -> [ to_ ] | Some f -> [ f ^ ".." ^ to_ ] in
  output t ([ "log"; "--format=%H%x09%(trailers:key=Coalesce-Op,valueonly,unfold,separator=%x2C)"; "--end-of-options" ] @ range)
  |> String.split_on_char '\n'
  |> List.filter_map (fun l ->
         match String.index_opt l '\t' with
         | Some i when i < String.length l - 1 ->
             Some (of_git ~cmd:"log" (String.sub l 0 i), String.split_on_char ',' (String.sub l (i + 1) (String.length l - i - 1)))
         | _ -> None)

(** Author name of a commit. *)
let author_name t commit = trim_nl (output t [ "log"; "-1"; "--format=%an"; "--end-of-options"; commit ])

type log_entry = {
  commit : oid;
  author : string;
  date : string;  (** UTC, YYYY-MM-DDTHH:MM:SSZ *)
  subject : string;
  op : string option;  (** Coalesce-Op trailer *)
  body : string;
}

(** Commits touching [path], newest first, with author dates in UTC. *)
(* Each record ends with NUL (-z): git prints a message only up to a NUL
   it holds (a commit made with one: the record ends there, its trailer
   unread). Inside it, the fields that cannot hold a newline first, one
   per line, then the body, everything after those five newlines: nothing
   in a body or a subject can move a field (ba0yx3ht, coalesce-52). Each,
   checked with git 2.56.0:
   - %H, and %ad in the format given: git's own;
   - the trailer's value with [unfold]: a value may go on over lines that
     start with a space, which [unfold] joins into one; without it, such
     a value would take the author's and the subject's places;
   - %an: commit-tree joins a name's lines, and an author header broken
     over two lines (an object written by hand) reads as an empty name;
   - %s: git folds the subject's paragraph onto one line. *)
let log_path t commit path =
  let fmt = "%H%n%ad%n%(trailers:key=Coalesce-Op,valueonly,unfold,separator=%x2C)%n%an%n%s%n%b" in
  output ~env:[ ("TZ", "UTC") ] t
    [ "log"; "-z"; "--date=format-local:%Y-%m-%dT%H:%M:%SZ"; "--format=" ^ fmt; "--end-of-options"; commit; "--"; path ]
  |> String.split_on_char '\000'
  |> List.filter_map (fun record ->
         let rec fields n acc s =
           if n = 0 then Some (List.rev acc, s)
           else
             match String.index_opt s '\n' with
             | Some i -> fields (n - 1) (String.sub s 0 i :: acc) (String.sub s (i + 1) (String.length s - i - 1))
             | None -> None
         in
         (* A record after the last NUL is empty. *)
         let record = if String.length record > 0 && record.[0] = '\n' then String.sub record 1 (String.length record - 1) else record in
         match fields 5 [] record with
         | Some ([ commit; date; op; author; subject ], body) ->
             let op = String.trim op in
             Some { commit = of_git ~cmd:"log" commit; author; date; subject; op = (if op = "" then None else Some op); body }
         | _ -> None)

(** Whether [ancestor] is an ancestor of (or equal to) [commit]. *)
let is_ancestor t ~ancestor commit =
  match call ~ok:[ 0; 1 ] t [ "merge-base"; "--is-ancestor"; "--end-of-options"; ancestor; commit ] with
  | 0, _ -> true
  | _ -> false

let set_config t key value = ignore (output t [ "config"; "--local"; key; value ])

let get_config t key =
  match call ~ok:[ 0; 1 ] t [ "config"; "--local"; "--get"; key ] with
  | 0, out -> Some (trim_nl out)
  | _ -> None

let git_dir t = t.git_dir

module For_tests = struct
  let run t = t.run
  let call = call
  let output = output
end
