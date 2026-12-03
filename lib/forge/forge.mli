(** The forge interface (SPEC §10.4, Pull requests): what the agent host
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

type line_comment = { path : string; line : int option; body : string }

(** What happened on a change, each with the forge's own id (stable, so
    that a client tells what it has seen). *)
type event =
  | Review of { id : string; author : string; verdict : verdict; body : string; comments : line_comment list }
  | Comment of { id : string; author : string; body : string; at : line_comment option }
      (** a comment on the change, or on a line outside any review *)

type error =
  | Unauthorized of string  (** the token is missing, wrong or lacks rights *)
  | Not_found of string
  | Conflict of string  (** e.g. not mergeable, the branch moved, already exists *)
  | Rate_limited of float  (** seconds until it may be asked again *)
  | Other of string  (** unreachable, an unexpected answer *)

type t = {
  name : string;  (** "github" *)
  repository : string;  (** "owner/repo" *)
  whoami : unit -> (string, error) result;  (** the token's account *)
  find_change : branch:string -> (change option, error) result;  (** the open change of [branch], if any *)
  changes : branch:string -> (change list, error) result;
      (** [branch]'s changes in any state, newest first (its first page:
          the newest is what the agent host observes; 80f2dfbq, B3) *)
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

val verdict_to_string : verdict -> string
val state_to_string : state -> string

(** An event's id and author, whatever its kind. *)
val event_id : event -> string

val event_author : event -> string
val error_to_string : error -> string

(** The repository ([owner/name]) of a URL on [host] (https, ssh, or
    scp-like), if it is one. *)
val repository_of_url : host:string -> string -> string option

(** Text from the forge (a review's body, a comment, a refusal's reason),
    written by anyone with access to the repository, for a note the agent
    host posts as itself: every line in a blockquote, at most 16 KiB
    (pgp27de4). The caller introduces it as whose words. *)
val quoted : string -> string

(** A one-line value from the forge (a branch, a path, a login) inside the
    host's own sentence: a code span it cannot close. *)
val code_span : string -> string
