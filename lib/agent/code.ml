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
  lock : Eio.Mutex.t;
      (** one operation on the mirror at a time: a pruning fetch must not
          run between a receive's fetch and its push (84jyqfmf §6) *)
}

(* The operations the host calls hold [lock]; what they call inside
   ([tip], [bundle], [git]) does not take it again. *)
let locked t f = Eio.Mutex.use_ro t.lock f

let url t = t.url
let branch t = t.branch
let ( let* ) = Result.bind
let git t args = t.git ("-C" :: t.dir :: args)

(** The mirror in [dir], created if needed, its remote set to [url]. *)
let mirror ~git ~dir ~url ~branch =
  let t = { git; dir; url; branch; tmp = Filename.dirname dir; lock = Eio.Mutex.create () } in
  let* () =
    if Sys.file_exists dir then Result.map ignore (git [ "-C"; dir; "remote"; "set-url"; "origin"; url ])
    else
      let* _ = git [ "init"; "--quiet"; "--bare"; dir ] in
      Result.map ignore (git [ "-C"; dir; "remote"; "add"; "origin"; url ])
  in
  Ok t

(** Fetch every branch of the repository into the mirror (same names). *)
let fetch t = locked t @@ fun () -> Result.map ignore (git t [ "fetch"; "--quiet"; "--prune"; "origin"; "+refs/heads/*:refs/heads/*" ])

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
      (* Only an object id is a range's start (the caller's [since] is the
         sandbox's word). *)
      let range =
        match since with Some s when Coalesce_core.Object_id.is_valid s && has t s -> s ^ ".." ^ t.branch | _ -> t.branch
      in
      match git t [ "bundle"; "create"; "--quiet"; file; range ] with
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

(** A review sandbox's code (SPEC §10.4, Reviews): the reviewed branch
    (e.g. coalesce/<task>), checked out as [start], and the base branch
    beside it, to compare. Once, when the sandbox is new ([upstream] is
    [None]); then nothing. *)
let seed_review t ~(import : branch:string -> ?start:string -> string -> (unit, string) result) ~upstream ~branch ~start =
  match upstream with
  | Some _ -> Ok `Up_to_date
  | None ->
      let full = "refs/heads/" ^ branch in
      let file = temp t in
      let finally () = try Sys.remove file with Sys_error _ -> () in
      Fun.protect ~finally @@ fun () ->
      (* The mirror locked for the git commands only, not the uploads. *)
      let* _ =
        locked t (fun () ->
            let* _ =
              Result.map_error (fun _ -> branch ^ " is not in the repository (not pushed yet?)")
                (git t [ "rev-parse"; "--verify"; "--quiet"; full ^ "^{commit}" ])
            in
            git t [ "bundle"; "create"; "--quiet"; file; full ])
      in
      let* () = import ~branch ~start file in
      let* base = locked t (fun () -> bundle t ()) in
      match base with
      | None -> Ok `Created
      | Some f ->
          let r = import ~branch:t.branch f in
          (try Sys.remove f with Sys_error _ -> ());
          Result.map (fun () -> `Created) r

(** Take a bundle a sandbox exported for branch [ref_] (e.g.
    coalesce/<task>), and push it: [git bundle verify] in the mirror (its
    prerequisites, commits the host gave, must be there), its only head must
    be refs/heads/[ref_], then a fetch into the mirror (not forced: the
    agent never rewrites what it exported) and a push to the repository
    (not forced either). The branch's new tip, and how many commits it has
    over the base branch. *)
let receive t ~ref_ file =
  locked t @@ fun () ->
  let full = "refs/heads/" ^ ref_ in
  let* _ = Result.map_error (fun e -> "the bundle does not check out: " ^ e) (git t [ "bundle"; "verify"; "--quiet"; file ]) in
  let* heads = git t [ "bundle"; "list-heads"; file ] in
  let heads =
    String.split_on_char '\n' heads
    |> List.filter_map (fun l -> match String.split_on_char ' ' (String.trim l) with [ _; r ] -> Some r | _ -> None)
  in
  let* () =
    if heads = [ full ] then Ok ()
    else Error (Printf.sprintf "the bundle carries %s, not only %s" (String.concat ", " heads) full)
  in
  let* _ = Result.map_error (fun e -> "fetching it: " ^ e) (git t [ "fetch"; "--quiet"; file; full ^ ":" ^ full ]) in
  let* _ = Result.map_error (fun e -> "pushing it: " ^ e) (git t [ "push"; "--quiet"; "origin"; full ^ ":" ^ full ]) in
  let* sha = tip ~branch:ref_ t in
  let* count = git t [ "rev-list"; "--count"; t.branch ^ ".." ^ full ] in
  Ok (sha, Option.value (int_of_string_opt (String.trim count)) ~default:0)
