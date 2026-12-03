(* The forge interface (SPEC §10.4, Pull requests): what the agent host
   needs from a code-hosting service, in its own vocabulary. A "change" is
   GitHub's pull request, GitLab's merge request.

   An implementation is a record of functions (see Github.make), so that
   the host does not depend on which forge it talks to. *)

type state = Open | Closed | Merged

type change = {
  number : int;
  url : string;  (** its page, for people *)
  title : string;
  branch : string;  (** the branch it proposes *)
  base : string;  (** the branch it targets *)
  head : string;  (** the proposed branch's commit *)
  state : state;
}

type verdict = Approved | Changes_requested | Commented | Dismissed

let verdict_to_string = function
  | Approved -> "approved"
  | Changes_requested -> "changes requested"
  | Commented -> "commented"
  | Dismissed -> "dismissed"

type line_comment = { path : string; line : int option; body : string }

(** What happened on a change, each with the forge's own id (stable, so
    that a client tells what it has seen). *)
type event =
  | Review of { id : string; author : string; verdict : verdict; body : string; comments : line_comment list }
  | Comment of { id : string; author : string; body : string; at : line_comment option }
      (** a comment on the change, or on a line outside any review *)

let event_id = function Review r -> r.id | Comment c -> c.id
let event_author = function Review r -> r.author | Comment c -> c.author

type error =
  | Unauthorized of string  (** the token is missing, wrong or lacks rights *)
  | Not_found of string
  | Conflict of string  (** e.g. not mergeable, the branch moved, already exists *)
  | Rate_limited of float  (** seconds until it may be asked again *)
  | Other of string  (** unreachable, an unexpected answer *)

let error_to_string = function
  | Unauthorized m -> "unauthorized: " ^ m
  | Not_found m -> "not found: " ^ m
  | Conflict m -> "conflict: " ^ m
  | Rate_limited s -> Printf.sprintf "rate limited for %.0f s" s
  | Other m -> m

let state_to_string = function Open -> "open" | Closed -> "closed" | Merged -> "merged"

type t = {
  name : string;  (** "github" *)
  repository : string;  (** "owner/repo" *)
  whoami : unit -> (string, error) result;  (** the token's account *)
  find_change : branch:string -> (change option, error) result;  (** the open change of [branch], if any *)
  changes : branch:string -> (change list, error) result;
  get_change : int -> (change, error) result;  (** by number, whatever its state *)
  change_number : string -> int option;  (** a change's number, from its page's URL ([url]), if it is one of this repository's *)
  events : change -> (event list, error) result;
      (** everything said on it so far, oldest first: reviews (with their
          line comments) and comments *)
  open_change : branch:string -> base:string -> title:string -> body:string -> (change, error) result;
  update_change : change -> ?title:string -> ?body:string -> unit -> (change, error) result;
  merge : change -> title:string -> message:string -> (unit, error) result;
      (** squashed into one commit on its base, with [title] and [message] *)
  delete_branch : string -> (unit, error) result;  (** done when already gone *)
  request_review : change -> logins:string list -> (unit, error) result;
      (** ask these accounts to review it (again) *)
  comment : change -> string -> (unit, error) result;  (** a comment on it, by the token's account *)
}

(** "owner/repo" from a repository's URL on [host]: https://HOST/o/r(.git),
    ssh://git@HOST/o/r(.git), git@HOST:o/r(.git). *)
let repository_of_url ~host url =
  let strip_git s = if String.ends_with ~suffix:".git" s then String.sub s 0 (String.length s - 4) else s in
  let strip_slash s = if String.ends_with ~suffix:"/" s then String.sub s 0 (String.length s - 1) else s in
  let owner_repo path =
    match String.split_on_char '/' (strip_git (strip_slash path)) with
    | [ o; r ] when o <> "" && r <> "" -> Some (o ^ "/" ^ r)
    | _ -> None
  in
  let scp = "git@" ^ host ^ ":" in
  if String.starts_with ~prefix:scp url then
    owner_repo (String.sub url (String.length scp) (String.length url - String.length scp))
  else
    let u = Uri.of_string url in
    match (Uri.scheme u, Uri.host u) with
    | Some ("https" | "http" | "ssh" | "git"), Some h when String.lowercase_ascii h = host ->
        let p = Uri.path u in
        owner_repo (if String.starts_with ~prefix:"/" p then String.sub p 1 (String.length p - 1) else p)
    | _ -> None

(* Text from GitHub (a review's body, a comment, a path, a refusal's
   reason), written by anyone with access to the repository, in a note the
   host posts as itself: quoted as such (pgp27de4), every line in a
   blockquote, introduced as whose words, never run into the host's own
   sentence; at most 16 KiB (a note holds 64 KiB). *)
let quoted text =
  let text = Coalesce_core.Text.cut ~max:16384 ~marker:"\n… (cut)" text in
  (* Every line ending a reader sees ends a line here: \r\n and a lone \r
     too (CommonMark's), or a line after one would start unquoted. *)
  let b = Buffer.create (String.length text) in
  String.iteri
    (fun i c ->
      match c with
      | '\r' when i + 1 < String.length text && text.[i + 1] = '\n' -> ()
      | '\r' -> Buffer.add_char b '\n'
      | c -> Buffer.add_char b c)
    text;
  let text = Buffer.contents b in
  String.concat "\n" (List.map (fun l -> "> " ^ l) (String.split_on_char '\n' text))

(* A one-line value from GitHub (a branch, a path) inside the host's
   sentence: in a code span that it cannot close (its backticks dropped). *)
let code_span s = "`" ^ String.concat "" (String.split_on_char '`' (String.map (function '\n' | '\r' -> ' ' | c -> c) s)) ^ "`"

