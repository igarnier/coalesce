(* coalesce.toml at the store root (SPEC §7). *)

open Coalesce_core

let format_version = 1

(** The project's code repository (SPEC §7): git only, for now; [kind]
    leaves room for others. [branch] is the base branch agents start from
    and their work is proposed to. *)
type repository = { kind : [ `Git ]; url : string; branch : string }

type t = {
  id : string;
  name : string;
  repository : repository option;
  reviewers : Handle.t list;
  max_artifacts : int option;  (** asked to review every pull request (SPEC §10.4) *)
}

(* Project ids follow the same rule as handles: [a-z][a-z0-9-]{1,31}. *)
let valid_id s = Result.is_ok (Coalesce_core.Handle.of_string s)

(* A repository URL: anything git accepts (https://, ssh://, scp-like
   user@host:path, a path), within reason: no blanks or control characters,
   and not an option. *)
let valid_url u =
  u <> "" && String.length u <= 1024 && u.[0] <> '-'
  && String.for_all (fun c -> Char.code c > 32 && Char.code c < 127) u

(* A branch name: a conservative subset of git's rules. *)
let valid_branch b =
  b <> "" && String.length b <= 200 && b.[0] <> '-' && b.[0] <> '/' && b.[0] <> '.'
  && String.for_all
       (fun c -> match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '/' | '-' -> true | _ -> false)
       b
  && (let rec dots i = i + 1 < String.length b && ((b.[i] = '.' && b.[i + 1] = '.') || dots (i + 1)) in
      not (dots 0))
  && (not (String.ends_with ~suffix:"/" b))
  && not (String.ends_with ~suffix:".lock" b)

let check_repository r =
  if not (valid_url r.url) then Error ("invalid repository url " ^ r.url)
  else if not (valid_branch r.branch) then Error ("invalid branch name " ^ r.branch)
  else Ok r

let default_max_artifacts = 1000
let max_artifacts p = Option.value p.max_artifacts ~default:default_max_artifacts

let check_max_artifacts n =
  if n >= 1 && n <= 100_000 then Ok n else Error (Printf.sprintf "%d: between 1 and 100000" n)

let print p =
  let open Toml_out in
  let b = create () in
  raw b "format_version" (string_of_int format_version);
  str b "id" p.id;
  str b "name" p.name;
  str_list b "reviewers" (List.map Handle.to_string p.reviewers);
  Option.iter (fun n -> raw b "max_artifacts" (string_of_int n)) p.max_artifacts;
  Option.iter
    (fun r ->
      section b "repository";
      str b "kind" (match r.kind with `Git -> "git");
      str b "url" r.url;
      str b "branch" r.branch)
    p.repository;
  contents b

let parse src =
  let open Toml_in in
  match
    let t = table "coalesce.toml" (parse src) in
    let version =
      req t "format_version" (fun k -> function
        | TomlInteger n -> n
        | v -> fail "%s must be an integer, not %s" k (type_name v))
    in
    if version <> format_version then
      fail "unsupported format_version %d (this version of coalesce reads %d)" version
        format_version;
    let id = string t "id" in
    if not (valid_id id) then fail "id: invalid project id %S" id;
    let name = string t "name" in
    let repository =
      opt t "repository" (fun k v ->
          let r = table k (sub_table k v) in
          let kind =
            match string r "kind" with "git" -> `Git | other -> fail "repository.kind: unknown kind %S" other
          in
          let repo = { kind; url = string r "url"; branch = string r "branch" } in
          finish r;
          match check_repository repo with Ok repo -> repo | Error e -> fail "repository: %s" e)
    in
    let reviewers = list t "reviewers" handle in
    let max_artifacts =
      opt t "max_artifacts" (fun k -> function
        | TomlInteger n -> (match check_max_artifacts n with Ok n -> n | Error e -> fail "%s: %s" k e)
        | v -> fail "%s must be an integer, not %s" k (type_name v))
    in
    finish t;
    { id; name; repository; reviewers; max_artifacts }
  with
  | p -> Ok p
  | exception Toml_in.Error e -> Error e
