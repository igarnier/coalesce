(* The project's code on the agent host's side (SPEC §10.4, Code): a mirror
   of the project's repository ([repository] in coalesce.toml), fetched with
   this machine's git environment (its ssh agent, its credential helper);
   bundles made from it to seed and update workstream sandboxes; and the
   bundles a sandbox exports, checked, then fetched and pushed. Neither the
   sandbox nor the control plane ever holds a forge credential. *)

type backoff = { now : unit -> float; first : float; longest : float; log : string -> unit }

(* The last fetch failed, so the mirror's branches may be old: its error,
   and the wait before the next, how long and until when. [None]: none, the
   repository has answered a push since, or there is no backoff. *)
type failing = { error : string; wait : (float * float) option }

type t = {
  git : string list -> (string, string) result;  (** run git: its output *)
  isolated : string list -> (string, string) result;
      (** git without the operator's global and system configuration: for
          the commands on what a sandbox sent (dysr9des) *)
  dir : string;  (** the bare mirror *)
  url : string;
  branch : string;  (** the project's base branch *)
  tmp : string;  (** where bundles are written *)
  lock : Eio.Mutex.t;
      (** one operation on the mirror at a time: a pruning fetch must not
          run between a receive's fetch and its push (84jyqfmf §6) *)
  network : string list Lazy.t;  (** git's options for the commands that talk to the forge *)
  backoff : backoff option;
  mutable failing : failing option;  (** read and written under [lock] *)
}

(* A task's branch, coalesce/<task> (dysr9des): made from a task id only,
   by the one function that names it, so that no free string reaches the
   mirror's commands as one. *)
module Task_branch = struct
  type t = string

  let of_task id = "coalesce/" ^ Coalesce_core.Id.to_string id

  let task b =
    match String.split_on_char '/' b with
    | [ "coalesce"; id ] -> (
        match Coalesce_core.Id.of_string id with Ok id when of_task id = b -> Some id | _ -> None)
    | _ -> None
end

(* The operations the host calls hold [lock]; what they call inside
   ([tip], [bundle], [git]) does not take it again. *)
let locked t f = Eio.Mutex.use_ro t.lock f

let url t = t.url
let branch t = t.branch
let ( let* ) = Result.bind
(* Which commands run how. With the operator's git environment (their ssh
   agent, credential helper, configuration): those that talk to the forge
   (fetch from origin, push) and those on the mirror's own data. Without
   the operator's global and system configuration ([isolated]): those that
   read what a sandbox sent, a bundle (verify, list-heads, the fetch from
   it), which need nothing of theirs. *)
let git t args = t.git ("-C" :: t.dir :: args)
let isolated t args = t.isolated ("-C" :: t.dir :: args)

(* A command that talks to the forge (fetch from origin, push): a stalled
   transfer ends in about [stall] (28c7mr40), a slow one goes on. *)
let forge t args = git t (Lazy.force t.network @ args)

(* Git's own instruments for a stall: over http(s), a transfer below 1 KB/s
   for [stall] is aborted (http.lowSpeedLimit/Time); over ssh, the
   connection's keep-alive gives up after [stall] without an answer, unless
   the operator chose the ssh command (GIT_SSH_COMMAND, GIT_SSH,
   core.sshCommand), which is then left as it is. *)
let network_options ~git ~dir ~stall =
  let secs = string_of_int (max 1 (int_of_float stall)) in
  let http = [ "-c"; "http.lowSpeedLimit=1000"; "-c"; "http.lowSpeedTime=" ^ secs ] in
  let operator_ssh =
    Sys.getenv_opt "GIT_SSH_COMMAND" <> None
    || Sys.getenv_opt "GIT_SSH" <> None
    || match git [ "-C"; dir; "config"; "--get"; "core.sshCommand" ] with Ok s -> String.trim s <> "" | Error _ -> false
  in
  if operator_ssh then http
  else
    let interval = max 1 (int_of_float stall / 4) in
    http @ [ "-c"; Printf.sprintf "core.sshCommand=ssh -o ServerAliveInterval=%d -o ServerAliveCountMax=4" interval ]

(* The runner's error, in its own form (t56b6ag3): its first line says how
   git ended ("exited (code N)", "killed (signal N)", "no end within S
   s"), then git's stderr, then, after [stdout_mark], its stdout. Read by
   [ended] and [stdout_of] only: never git's own wording. *)
let stdout_mark = "\n[stdout]\n"

type ended = Exited of int | Killed | Other

let ended e =
  let first = match String.index_opt e '\n' with Some i -> String.sub e 0 i | None -> e in
  match Scanf.sscanf_opt first "exited (code %d), running command:%_s" (fun n -> n) with
  | Some n -> Exited n
  | None -> if String.starts_with ~prefix:"killed (signal " first || String.starts_with ~prefix:"no end within " first then Killed else Other

let stdout_of e =
  match Stringext.find_from e ~pattern:stdout_mark with
  | Some i -> Some (String.sub e (i + String.length stdout_mark) (String.length e - i - String.length stdout_mark))
  | None -> None

(** A process runner for git, with the environment as it is, or
    [isolated]: no global or system configuration. *)
let process_runner ?(ceiling = Coalesce_request.Deadline.git_ceiling) ~process_mgr ~isolated args =
  (* The operator's environment (its ssh agent, its credential helper),
     without coalesce's credentials, which git has no use for; isolated
     (a bundle an agent made), without the operator's git configuration
     either. *)
  (* LC_ALL=C (t56b6ag3): what the host reads of git's output, and the
     errors it quotes, in one language; the machine outputs it parses
     (rev-parse, for-each-ref, rev-list, list-heads, push --porcelain) do
     not depend on the locale anyway. *)
  let env =
    if not isolated then Child_env.make [ ("LC_ALL", "C") ]
    else Child_env.make [ ("GIT_CONFIG_GLOBAL", "/dev/null"); ("GIT_CONFIG_NOSYSTEM", "1"); ("LC_ALL", "C") ]
  in
  (* In a process group of its own (28c7mr40): cancelled, or past the
     ceiling, git goes with its helpers (git-remote-https, ssh). *)
  let command = String.concat " " ("git" :: args) in
  match Coalesce_request.Deadline.within ceiling (fun () -> Process_group.run ~process_mgr ~env ("git" :: args)) with
  | None -> Error (Printf.sprintf "no end within %.0f s, running command: %s" ceiling command)
  | Some (`Exited 0, out, _) -> Ok out
  (* Its output too, when it gave one: a push's status lines
     (--porcelain) are on stdout. *)
  | Some (`Exited n, out, err) ->
      Error
        (Printf.sprintf "exited (code %d), running command: %s\n%s%s" n command err
           (if String.trim out = "" then "" else stdout_mark ^ out))
  | Some (`Signaled n, _, err) -> Error (Printf.sprintf "killed (signal %d), running command: %s\n%s" n command err)

(** The mirror in [dir], created if needed, its remote set to [url]. *)
let mirror ?isolated ?(stall = Coalesce_request.Deadline.stall) ?backoff ~git ~dir ~url ~branch () =
  let isolated = Option.value isolated ~default:git in
  let network = lazy (network_options ~git ~dir ~stall) in
  let t = { git; isolated; dir; url; branch; tmp = Filename.dirname dir; lock = Eio.Mutex.create (); network; backoff; failing = None } in
  let add () = Result.map ignore (git [ "-C"; dir; "remote"; "add"; "--end-of-options"; "origin"; url ]) in
  let* () =
    if not (Sys.file_exists dir) then
      let* _ = git [ "init"; "--quiet"; "--bare"; "--end-of-options"; dir ] in
      add ()
    else
      (* A mirror left half-made (initialized, its remote not added yet:
         the host stopped in between) gets its remote now, instead of
         set-url failing for ever (dysr9des). *)
      match git [ "-C"; dir; "remote"; "get-url"; "--end-of-options"; "origin" ] with
      | Ok _ -> Result.map ignore (git [ "-C"; dir; "remote"; "set-url"; "--end-of-options"; "origin"; url ])
      | Error _ -> add ()
  in
  (* No commit dropped by the gc a fetch runs: a deleted branch's tell
     whether a squash merge had the work (vysgc915), and no ref keeps them.
     In a pack, not loose files (git's own default only since 2.41). At each
     opening: a mirror made before gets it too. *)
  let* _ = git [ "-C"; dir; "config"; "gc.pruneExpire"; "never" ] in
  let* _ = git [ "-C"; dir; "config"; "gc.cruftPacks"; "true" ] in
  Ok t

(* The repository answered a push: the next fetch is tried. The mirror is
   no more up to date for it: the failure stays until a fetch succeeds. *)
let answered t = t.failing <- Option.map (fun f -> { f with wait = None }) t.failing

(* Whether a wait is not over. No longer than it was: a clock set back does
   not lengthen it. *)
let waits b = function
  | Some (wait, until) ->
      let left = until -. b.now () in
      left > 0. && left <= wait
  | None -> false

(* One backoff for every fetch (2yngrpsp), looked at once the lock is held:
   those that waited behind a fetch that hung are answered at once, not
   hanging in turn. The error is given again word for word: a caller may
   put it in what it compares from one pass to the next. A cancelled fetch
   raises, and leaves it as it was.
   refs/heads only: without the empty --refmap, git updates
   refs/remotes/origin too (the remote's own refspec), which --prune leaves
   alone here, so that a stale foo there, once the repository has foo/bar,
   fails every fetch (wzfc8sjc). *)
let fetch_unlocked t =
  match (t.backoff, t.failing) with
  | Some b, Some f when waits b f.wait -> Error f.error
  | _ -> (
      match forge t [ "fetch"; "--quiet"; "--prune"; "--refmap="; "--end-of-options"; "origin"; "+refs/heads/*:refs/heads/*" ] with
      | Ok _ ->
          t.failing <- None;
          Ok ()
      | Error error ->
          let wait =
            Option.map
              (fun b ->
                let wait = match t.failing with Some { wait = Some (w, _); _ } -> Float.min b.longest (w *. 2.) | _ -> b.first in
                b.log (Printf.sprintf "the mirror's fetch failed, not tried again for %.0f s: %s" wait (Log_text.shown ~max:1000 error));
                (wait, b.now () +. wait))
              t.backoff
          in
          t.failing <- Some { error; wait };
          Error error)

let fetch t = locked t @@ fun () -> fetch_unlocked t

let fetch_due t =
  locked t @@ fun () ->
  match (t.backoff, t.failing) with
  | Some b, Some { wait = Some (_, until) as wait; _ } -> Some (if waits b wait then until -. b.now () else 0.)
  | _ -> None

(** The tip of [branch] (default: the base branch) in the mirror. *)
let tip ?branch t =
  let b = match branch with Some (b : Task_branch.t) -> (b :> string) | None -> t.branch in
  Result.map String.trim (git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; "refs/heads/" ^ b ^ "^{commit}" ])

let has t sha = Result.is_ok (git t [ "cat-file"; "-e"; "--end-of-options"; sha ^ "^{commit}" ])

(* A commit's name as it may come from a link an agent can edit: hex, 7 to
   64 characters, before git sees it. *)
let commit_name s = String.length s >= 7 && String.length s <= 64 && String.for_all (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false) s

let has_commit t sha = commit_name sha && has t sha

let full_commit t sha =
  if not (commit_name sha) then None
  else
    match git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; sha ^ "^{commit}" ] with
    | Ok s -> Some (String.trim s)
    | Error _ -> None

let contains t ~ancestor ~descendant =
  commit_name ancestor && commit_name descendant
  && Result.is_ok (git t [ "merge-base"; "--is-ancestor"; "--end-of-options"; ancestor; descendant ])

(* Whether the mirror has [branch], established positively: [Ok false]
   only when git lists the mirror's refs and that one is not among them;
   a mirror git cannot read is an [Error], never taken for its absence
   (d9v64j5b: a branch there but not seen would be started afresh). *)
let has_branch t (branch : Task_branch.t) =
  let full = "refs/heads/" ^ (branch :> string) in
  let* refs = git t [ "for-each-ref"; "--format=%(refname)"; "--end-of-options"; full ] in
  Ok (List.mem full (List.map String.trim (String.split_on_char '\n' refs)))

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
      (* Only an object id is a range's start (the caller's [since] is the
         sandbox's word). *)
      let range =
        (* The base branch qualified: a tag of the same name is not it. *)
        let base = "refs/heads/" ^ t.branch in
        match since with Some s when Coalesce_core.Object_id.is_valid s && has t s -> s ^ ".." ^ base | _ -> base
      in
      match git t [ "bundle"; "create"; "--quiet"; "--end-of-options"; file; range ] with
      | Ok _ -> Ok (Some file)
      | Error e ->
          (try Sys.remove file with Sys_error _ -> ());
          Error ("git bundle create: " ^ e)

(** Bring [sandbox]'s copy of the base branch up to date, given its
    upstream refs ([None]: no repository yet, which the first import creates
    on branch [start]). The refs are the sandbox's own report, so the
    agent's choice: a name is only compared with the base branch's; a tip
    that is not an object id (dysr9des: it would reach [cat-file] and
    [bundle create] as an option, [--all] putting every branch of the
    mirror in the bundle) is no [since], a complete bundle, said in
    [log]. *)
let seed ?(log = ignore) t ~(import : branch:string -> ?start:string -> string -> (unit, string) result) ~upstream ~start =
  let since =
    match Option.bind upstream (List.assoc_opt t.branch) with
    | Some s when Coalesce_core.Object_id.is_valid s -> Some s
    | Some s ->
        log (Printf.sprintf "its reported tip of %s is not an object id (%S): a complete bundle" t.branch s);
        None
    | None -> None
  in
  (* The mirror locked while the bundle is made (its own file), not while
     it is uploaded. *)
  let* file = locked t (fun () -> bundle t ?since ()) in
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

(* A directory this module made, with what is in it; links not followed. *)
let rec remove_dir dir =
  Array.iter
    (fun f ->
      let f = Filename.concat dir f in
      if (Unix.lstat f).st_kind = Unix.S_DIR then remove_dir f else Sys.remove f)
    (Sys.readdir dir);
  Unix.rmdir dir

(* A bundle in [file] of [head], a commit the mirror has, as the branch
   [full], which it doesn't (vqb3pgz0): the import goes by the ref's name.
   From a repository made for it, sharing the mirror's objects: in the
   mirror, the ref would be taken for the repository's branch. *)
let bundle_as t ~full ~head file =
  let dir = Filename.temp_dir ~temp_dir:t.tmp "coalesce-" ".git" in
  Fun.protect ~finally:(fun () -> try remove_dir dir with Sys_error _ | Unix.Unix_error _ -> ()) @@ fun () ->
  let* _ = t.git [ "init"; "--quiet"; "--bare"; "--template="; "--end-of-options"; dir ] in
  let* () =
    try
      Ok
        (Out_channel.with_open_bin (Filename.concat dir "objects/info/alternates") (fun oc ->
             output_string oc (Filename.concat (Unix.realpath t.dir) "objects\n")))
    with Sys_error e -> Error e | Unix.Unix_error (e, _, f) -> Error (f ^ ": " ^ Unix.error_message e)
  in
  let* _ = t.git [ "-C"; dir; "update-ref"; "--end-of-options"; full; head ] in
  t.git [ "-C"; dir; "bundle"; "create"; "--quiet"; "--end-of-options"; file; full ]

(** A review sandbox's code (SPEC §10.4, Reviews): the reviewed branch
    (e.g. coalesce/<task>), checked out as [start], and the base branch
    beside it, to compare. The branch once, when the sandbox is new
    ([upstream] is [None]); then the base only, followed as {!seed} does
    (ckp0nwm0). *)
let seed_branch ?at t ~(import : branch:string -> ?start:string -> string -> (unit, string) result) ~upstream ~(branch : Task_branch.t) ~start =
  let branch = (branch :> string) in
  match upstream with
  (* The base there: brought up to date (an incremental bundle since it),
     the branch left as it is (ckp0nwm0). *)
  | Some u when List.mem_assoc t.branch u -> seed t ~import ~upstream ~start
  (* The branch went in, the base did not (an import that failed after the
     first, 1zqf8d7w): the base now, beside it. *)
  | Some _ -> (
      let* base = locked t (fun () -> bundle t ()) in
      match base with
      | None -> Ok `Up_to_date
      | Some f ->
          let r = import ~branch:t.branch f in
          (try Sys.remove f with Sys_error _ -> ());
          Result.map (fun () -> `Updated) r)
  | None ->
      let full = "refs/heads/" ^ branch in
      let file = temp t in
      let finally () = try Sys.remove file with Sys_error _ -> () in
      Fun.protect ~finally @@ fun () ->
      (* The mirror locked for the git commands only, not the uploads. *)
      let* _ =
        locked t (fun () ->
            match at with
            | Some head -> bundle_as t ~full ~head file
            | None ->
                let* _ =
                  Result.map_error (fun _ -> "the repository has no branch " ^ branch ^ " (deleted, or not pushed yet)")
                    (git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; full ^ "^{commit}" ])
                in
                git t [ "bundle"; "create"; "--quiet"; "--end-of-options"; file; full ])
      in
      let* () = import ~branch ~start file in
      let* base = locked t (fun () -> bundle t ()) in
      match base with
      | None -> Ok `Created
      | Some f ->
          let r = import ~branch:t.branch f in
          (try Sys.remove f with Sys_error _ -> ());
          Result.map (fun () -> `Created) r

(* A branch already pushed, into a new sandbox beside what is checked out
   there (not checked out itself): a workstream member's work (twfe5hap,
   row 8). *)
let import_branch t ~(import : branch:string -> ?start:string -> string -> (unit, string) result) ~(branch : Task_branch.t) =
  let branch = (branch :> string) in
  let full = "refs/heads/" ^ branch in
  let file = temp t in
  let finally () = try Sys.remove file with Sys_error _ -> () in
  Fun.protect ~finally @@ fun () ->
  let* _ =
    locked t (fun () ->
        let* _ = git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; full ^ "^{commit}" ] in
        git t [ "bundle"; "create"; "--quiet"; "--end-of-options"; file; full ])
  in
  import ~branch file

(** Take a bundle a sandbox exported for branch [ref_] (e.g.
    coalesce/<task>), and push it: [git bundle verify] in the mirror (its
    prerequisites, commits the host gave, must be there), its only head must
    be refs/heads/[ref_], then a fetch into the mirror (not forced: the
    agent never rewrites what it exported) and a push to the repository
    (not forced either). The branch's new tip, and how many commits it has
    over the base branch. *)
type failure =
  | Refused of string
  | Rejected of { head : string; error : string }
  | Not_in_mirror of { error : string; cause : [ `Mirror | `Pushed_unknown ] }
  | In_mirror of { head : string; error : string; tried : bool }
  | Not_over_pending of { pending : string; error : string }
  | There of { head : string; commits : int }

let not_in_mirror error = Not_in_mirror { error; cause = `Mirror }

(* Where the mirror keeps a branch moved for a push not done yet: out of
   refs/heads, which [fetch] resets to the forge's and prunes. *)
let pending_ref (ref_ : Task_branch.t) = "refs/coalesce-pending/" ^ (ref_ :> string)

(* Where it keeps a head that the pending ref had to leave, and that no other
   ref has (fkdqv3ck): under the head's own name, so that none replaces
   another. *)
let kept_prefix (ref_ : Task_branch.t) = "refs/coalesce-kept/" ^ (ref_ :> string) ^ "/"

(* The head the mirror keeps for [ref_]'s push not done yet: [Ok None]
   only when its refs are listed and that one is not among them (L1 reads
   "not in the mirror" from it); [Error] when git cannot tell. *)
let pending_head t (ref_ : Task_branch.t) =
  let full = pending_ref ref_ in
  let* out = git t [ "for-each-ref"; "--format=%(refname) %(objectname)"; "--end-of-options"; full ] in
  Ok
    (List.find_map
       (fun line -> match String.split_on_char ' ' (String.trim line) with [ r; h ] when r = full -> Some h | _ -> None)
       (String.split_on_char '\n' out))

(* A commit's parents, in the mirror (B2b-1: the export's own commit has
   the compared head as its only parent). *)
let parents t sha =
  if not (commit_name sha) then Error ("not a commit name: " ^ sha)
  else
    let* out = git t [ "rev-list"; "--parents"; "-n"; "1"; "--end-of-options"; sha ] in
    match String.split_on_char ' ' (String.trim out) with
    | s :: ps when s = sha -> Ok ps
    | _ -> Error ("rev-list --parents: " ^ String.trim out)

(* The pending ref of [ref_] put back as it was before a receive moved it
   to [head] (a push the host decided against: B2b-1's fence), only if it
   is still at [head] (git's compare-and-swap): at [was], the work a
   waiting push still names (coalesce-e8 on 4de3607, F1: deleting it lost
   the mirror's only copy); none, removed. *)
let restore_pending t (ref_ : Task_branch.t) ~was ~head =
  match was with
  | Some prev -> ignore (git t [ "update-ref"; "--end-of-options"; pending_ref ref_; prev; head ])
  | None -> ignore (git t [ "update-ref"; "-d"; "--end-of-options"; pending_ref ref_; head ])

type held = Pending | Kept

let held_ref (ref_ : Task_branch.t) held ~head = match held with Pending -> pending_ref ref_ | Kept -> kept_prefix ref_ ^ head

(* The refs the mirror holds work under, each with its task and head: one
   listing. A ref of another form is left out (and so left alone). *)
let held_refs t =
  locked t @@ fun () ->
  let pending = "refs/coalesce-pending/" and kept = "refs/coalesce-kept/" in
  let* out = git t [ "for-each-ref"; "--format=%(refname) %(objectname)"; "--end-of-options"; pending; kept ] in
  let after prefix r = if String.starts_with ~prefix r then Some (String.sub r (String.length prefix) (String.length r - String.length prefix)) else None in
  Ok
    (List.filter_map
       (fun line ->
         match String.split_on_char ' ' (String.trim line) with
         | [ r; h ] when commit_name h -> (
             match (after pending r, after kept r) with
             | Some b, _ -> Option.map (fun id -> (id, Pending, h)) (Task_branch.task b)
             | None, Some b when String.ends_with ~suffix:("/" ^ h) b ->
                 Option.map (fun id -> (id, Kept, h)) (Task_branch.task (String.sub b 0 (String.length b - String.length h - 1)))
             | None, _ -> None)
         | _ -> None)
       (String.split_on_char '\n' out))

(* [merge-base --is-ancestor], its "no" (exit 1) told from a failure. *)
let is_ancestor t ~ancestor ~descendant =
  match git t [ "merge-base"; "--is-ancestor"; "--end-of-options"; ancestor; descendant ] with
  | Ok _ -> Ok true
  | Error e when ended e = Exited 1 -> Ok false
  | Error e -> Error e

(* Both looked for first, as [merge-base] fails on a commit the mirror
   lacks: without [tip], nothing is known of its history; with it, the
   mirror has all of it, and a commit it lacks is not there. *)
let within t ~head ~tip =
  let there sha =
    match git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; sha ^ "^{commit}" ] with
    | Ok _ -> Ok true
    | Error e when ended e = Exited 1 -> Ok false
    | Error e -> Error e
  in
  if head = tip then Ok true
  else if not (commit_name head && commit_name tip) then Error (Printf.sprintf "not commit names: %s, %s" head tip)
  else
    let* known = there tip in
    if not known then Error ("the mirror has no commit " ^ tip)
    else
      let* here = there head in
      if here then is_ancestor t ~ancestor:head ~descendant:tip else Ok false

let in_pending t (ref_ : Task_branch.t) ~head =
  let* p = pending_head t ref_ in
  match p with None -> Ok false | Some tip -> within t ~head ~tip

(* Under a kept name too: the pending ref moved on, and the host stopped
   before its record, which still waits at [head] (fkdqv3ck). *)
let keeps t (ref_ : Task_branch.t) ~head =
  let* pending = in_pending t ref_ ~head in
  if pending then Ok true
  else
    let* out = git t [ "for-each-ref"; "--format=%(objectname)"; "--end-of-options"; kept_prefix ref_ ] in
    List.fold_left
      (fun acc tip ->
        let* found = acc in
        if found || tip = "" then Ok found else within t ~head ~tip)
      (Ok false)
      (List.map String.trim (String.split_on_char '\n' out))

(* Whether [head] is in another ref of the mirror: the task's branch (as
   fetched from the forge) or the base. [merge-base --is-ancestor]: exit 0
   contained, exit 1 not; a branch the mirror lacks is not containing.
   Any other failure decides nothing: [Error]. *)
let contained_unlocked t (ref_ : Task_branch.t) ~head =
  let in_ref r =
    match git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; r ^ "^{commit}" ] with
    | Error e when ended e = Exited 1 -> Ok false
    | Error e -> Error e
    | Ok _ -> is_ancestor t ~ancestor:head ~descendant:r
  in
  let* in_branch = in_ref ("refs/heads/" ^ (ref_ :> string)) in
  if in_branch then Ok true else in_ref ("refs/heads/" ^ t.branch)

let held_elsewhere t id held ~head =
  locked t @@ fun () ->
  let ref_ = Task_branch.of_task id in
  let* there = contained_unlocked t ref_ ~head in
  (* A kept head in the pending ref (put back there, or under new work). *)
  match held with Kept when not there -> in_pending t ref_ ~head | Kept | Pending -> Ok there

(* Only if still at [head] (git's compare-and-swap): one rewritten since it
   was read is kept. *)
let drop_held t id held ~head =
  locked t @@ fun () ->
  Result.map ignore (git t [ "update-ref"; "-d"; "--end-of-options"; held_ref (Task_branch.of_task id) held ~head; head ])

(* The one way to new work under the pending ref (fkdqv3ck): the head it
   leaves, which may be the last copy of it, is in the new one, in the task's
   branch or in the base, or is kept under a name of its own first. If any of
   that fails, nothing is moved. *)
let move_pending t (ref_ : Task_branch.t) ~head =
  let* was = pending_head t ref_ in
  let* () =
    match was with
    | None -> Ok ()
    | Some p ->
        let* inside = within t ~head:p ~tip:head in
        let* there = if inside then Ok true else contained_unlocked t ref_ ~head:p in
        if there then Ok () else Result.map ignore (git t [ "update-ref"; "--end-of-options"; held_ref ref_ Kept ~head:p; p ])
  in
  Result.map ignore (git t [ "update-ref"; "--end-of-options"; pending_ref ref_; head ])

(* The forge's refusal of [ref_], from git push --porcelain's status
   lines (kept in the error by [process_runner]): a line "!", tab, the
   refspec ending in our ref, tab, the summary. Its flag and ref only,
   never its wording. *)
let refusal ~(ref_ : Task_branch.t) error =
  let dst = ":refs/heads/" ^ (ref_ :> string) in
  match stdout_of error with
  | None -> None
  | Some out ->
      List.find_map
        (fun line ->
          match String.split_on_char '\t' line with
          | "!" :: spec :: rest when String.ends_with ~suffix:dst spec -> Some (String.trim (String.concat "\t" rest))
          | _ -> None)
        (String.split_on_char '\n' out)

let count t head =
  match git t [ "rev-list"; "--count"; "--end-of-options"; "refs/heads/" ^ t.branch ^ ".." ^ head ] with
  | Ok n -> Option.value (int_of_string_opt (String.trim n)) ~default:0
  | Error _ -> 0

(* What was pushed to [ref_], at [tip], that is not in the work exported: said
   to its agent, which finds it under upstream/ (the gate before its next
   prompt brings it in from this mirror, hwxkwtg1). *)
let kept_pushed (ref_ : Task_branch.t) ~tip =
  Printf.sprintf
    "Nothing is pushed and the pushed work (%s) is kept: it is under upstream/%s in the sandbox, as of the next prompt. Merge it into your branch, with new commits on top"
    (String.sub tip 0 (min 12 (String.length tip)))
    (ref_ :> string)

(* The push of [head], which the mirror keeps for [ref_]: not forced. The
   commit itself, not the ref, which may be ahead of it (wjpjt1p1: moved by
   an export stopped before its record); the ref then stays, deleted only
   when it is at [head] (git's compare-and-swap). *)
let push_unlocked t ~(ref_ : Task_branch.t) ~head =
  let full = "refs/heads/" ^ (ref_ :> string) and pending = pending_ref ref_ in
  let drop () = ignore (git t [ "update-ref"; "-d"; "--end-of-options"; pending; head ]) in
  match keeps t ref_ ~head with
  | Ok true -> (
      match forge t [ "push"; "--porcelain"; "--quiet"; "--end-of-options"; "origin"; head ^ ":" ^ full ] with
      | Ok _ ->
          answered t;
          (* Pushed: nothing after it can fail the export. The mirror's
             branch follows (the next fetch sets it anyway). *)
          ignore (git t [ "update-ref"; "--end-of-options"; full; head ]);
          drop ();
          Ok (head, count t head)
      | Error e -> (
          match refusal ~ref_ e with
          | Some why -> (
              answered t;
              (* Perhaps for what another pushed since our last fetch, which
                 the mirror then lacks: fetched, so that the agent is given it
                 (hwxkwtg1), and since [head] may be under it: an earlier push
                 that landed, its answer lost (ch9bsx2z). *)
              match Result.bind (fetch_unlocked t) (fun () -> contained_unlocked t ref_ ~head) with
              (* There. The mirror's branch is as fetched, perhaps ahead of
                 [head]: not set back to it. *)
              | Ok true ->
                  drop ();
                  Ok (head, count t head)
              (* Not there: the pending ref stays, perhaps the last copy
                 (fkdqv3ck); the host's sweep ends it. *)
              | Ok false ->
                  let others =
                    match tip ~branch:ref_ t with
                    | Ok tip when not (contains t ~ancestor:tip ~descendant:head) -> ". Others pushed to the branch. " ^ kept_pushed ref_ ~tip
                    | Ok _ | Error _ -> ""
                  in
                  Error (Rejected { head; error = "the repository refused it: " ^ why ^ others })
              (* Where it is, not known: no refusal, which would be final. *)
              | Error e ->
                  Error
                    (In_mirror
                       { head; error = Printf.sprintf "the repository refused it (%s), and whether it has it already is not known: %s" why e; tried = true }))
          | None -> Error (In_mirror { head; error = "pushing it: " ^ e; tried = true })))
  | Ok false -> Error (not_in_mirror (Printf.sprintf "the mirror no longer keeps %s at %s: exported again" (ref_ :> string) head))
  | Error e -> Error (not_in_mirror (Printf.sprintf "whether the mirror keeps %s at %s: %s" (ref_ :> string) head e))

let push t ~ref_ ~head = locked t @@ fun () -> push_unlocked t ~ref_ ~head
let ahead t ~head = count t head

(* Whether [head] goes back on [pushed]: without it, though the repository
   still has it. One the mirror doesn't have isn't in what it fetched. By the
   objects that the name may stand for, as [--verify] answers the same for none
   and for several. *)
let takes_back t ref_ ~pushed ~head =
  if not (commit_name pushed) then Error ("not a commit name: " ^ pushed)
  else
    let* out = git t [ "rev-parse"; "--disambiguate=" ^ pushed ] in
    match List.filter (( <> ) "") (List.map String.trim (String.split_on_char '\n' out)) with
    | [] -> Ok false
    | [ p ] ->
        let* has = is_ancestor t ~ancestor:p ~descendant:head in
        if has then Ok false else contained_unlocked t ref_ ~head:p
    | _ :: _ :: _ -> Error (pushed ^ " names several objects")

let receive ?(push = true) ?waiting ?pushed:recorded t ~(ref_ : Task_branch.t) file =
  locked t @@ fun () ->
  let full = "refs/heads/" ^ (ref_ :> string) in
  (* Our decisions are refusals, on git's plain answer only (a non-zero
     exit): git killed or cut by the ceiling decided nothing, and may
     pass. Any other step's failure may pass. *)
  let passing r = Result.map_error not_in_mirror r in
  let* _ =
    match isolated t [ "bundle"; "verify"; "--quiet"; "--end-of-options"; file ] with
    | Ok _ as r -> r
    | Error e -> (
        let e' = "the bundle does not check out: " ^ e in
        match ended e with Exited _ -> Error (Refused e') | Killed | Other -> Error (not_in_mirror e'))
  in
  let* heads = passing (isolated t [ "bundle"; "list-heads"; "--end-of-options"; file ]) in
  let heads =
    String.split_on_char '\n' heads
    |> List.filter_map (fun l -> match String.split_on_char ' ' (String.trim l) with [ _; r ] -> Some r | _ -> None)
  in
  let* () =
    if heads = [ full ] then Ok ()
    else Error (Refused (Printf.sprintf "the bundle carries %s, not only %s" (String.concat ", " heads) full))
  in
  (* Its objects checked as they come (fetch.fsckObjects): a malformed one
     never reaches the mirror, nor the forge. *)
  (* Into a ref of the host's own first, so that the branch already
     pushed is compared with it before it moves: a bundle that is not a
     fast-forward of it (the agent rewrote work already pushed: its own,
     or a previous owner's, d9v64j5b) is refused, saying so, and nothing
     is lost. *)
  let incoming = "refs/coalesce-incoming/" ^ (ref_ :> string) in
  let drop () = ignore (git t [ "update-ref"; "-d"; "--end-of-options"; incoming ]) in
  let* _ =
    passing
      (Result.map_error (fun e -> "fetching it: " ^ e)
         (isolated t [ "-c"; "fetch.fsckObjects=true"; "fetch"; "--quiet"; "--end-of-options"; file; "+" ^ full ^ ":" ^ incoming ]))
  in
  let* head, there =
    Fun.protect ~finally:drop @@ fun () ->
    let* head = passing (Result.map String.trim (git t [ "rev-parse"; "--verify"; "--quiet"; "--end-of-options"; incoming ^ "^{commit}" ])) in
    let* pushed = passing (has_branch t ref_) in
    let* old = if pushed then passing (tip ~branch:ref_ t) else Ok "" in
    let* there =
      if not pushed then Ok false
      else
        match git t [ "merge-base"; "--is-ancestor"; "--end-of-options"; old; incoming ] with
        | Ok _ -> Ok false
        (* Its answer "no" is exit 1; anything else decided nothing. *)
        | Error e when ended e <> Exited 1 -> Error (not_in_mirror ("comparing it with what was pushed: " ^ e))
        | Error _ -> (
            let short = String.sub old 0 (min 12 (String.length old)) in
            match t.failing with
            (* The branch may have been deleted or moved at the repository
               since the mirror's last good fetch (2yngrpsp): not final. *)
            | Some { error; _ } ->
                Error
                  (Not_in_mirror
                     {
                       error =
                         Printf.sprintf
                           "not a fast-forward of %s as last fetched (%s), and what is pushed now is not known, the mirror's fetch having failed: %s"
                           (ref_ :> string) short error;
                       cause = `Pushed_unknown;
                     })
            | None -> (
                (* Perhaps there already, under another's push (k6k0dx2k). Not
                   under the task's own work, taken back since: a rewrite. *)
                let there =
                  let* there = contained_unlocked t ref_ ~head in
                  match recorded with
                  | Some pushed when there -> Result.map not (takes_back t ref_ ~pushed ~head)
                  | _ -> Ok there
                in
                match there with
                | Ok true -> Ok true
                | Error e -> Error (not_in_mirror ("looking for it in what was pushed: " ^ e))
                | Ok false ->
                    Error
                      (Refused
                         (Printf.sprintf
                            "not a fast-forward of %s as already pushed (%s): that work was rewritten, or others pushed to the branch. %s"
                            (ref_ :> string) short (kept_pushed ref_ ~tip:old)))))
    in
    (* Over the head waiting in the mirror too (F2 of coalesce-e8's review
       of b9f6750): work taken into the mirror and recorded waiting is
       exported, as pushed work is; a bundle that does not contain it
       would put the mirror's only copy of it out of every ref. Refused,
       nothing moved: the waiting head is pushed as it is. *)
    (* Only the head the typed value says waits ([waiting]; F3 of the
       review of B2b-2's plan): a pending ref without it is stale (a
       refusal, a give-up, a lift, a value moved on), and may be moved
       ([move_pending] keeps what it leaves). One
       ahead of it keeps it too (wjpjt1p1: an export stopped before its
       record): the new head must contain the waiting one, not what
       nothing recorded. *)
    let* () =
      match waiting with
      | None -> Ok ()
      | Some p -> (
          match keeps t ref_ ~head:p with
          | Error e -> Error (not_in_mirror ("reading its pending ref: " ^ e))
          | Ok false -> Ok ()
          | Ok true -> (
              match within t ~head:p ~tip:head with
              | Ok true -> Ok ()
              | Error e -> Error (not_in_mirror ("comparing it with the waiting head: " ^ e))
              | Ok false ->
                  Error
                    (Not_over_pending
                       {
                         pending = p;
                         error =
                           Printf.sprintf
                             "not a fast-forward of %s as already exported (%s, waiting in the mirror for its push): that \
                              work was rewritten. Nothing is moved; the waiting work is pushed as it is, and new commits \
                              go on top of it"
                             (ref_ :> string) (String.sub p 0 (min 12 (String.length p)));
                       })))
    in
    (* Kept for the push out of refs/heads (a fetch resets those), and
       only from the tip just compared. *)
    let* () = if there then Ok () else passing (move_pending t ref_ ~head) in
    Ok (head, there)
  in
  if there then Error (There { head; commits = count t head })
  else if push then push_unlocked t ~ref_ ~head
  else Error (In_mirror { head; error = "not pushed yet: the repository did not answer a moment ago"; tried = false })
