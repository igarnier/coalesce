(** A thin wrapper over git plumbing commands, run as subprocesses through
    Eio (the store's only access to its repository).

    The server never checks out a working tree: it reads objects and refs,
    builds trees in a temporary index file, and moves the branch with
    compare-and-swap (SPEC §8.2). Every command runs without the user's
    global and system git configuration (signing settings and hooks cannot
    interfere), without any inherited [GIT_*] variable (but the
    quarantine's, for a pre-receive hook), and in the C locale. A failed
    command raises {!Error}. *)

(** An object id as git writes one: 40 or 64 lowercase hex digits
    (rgt4g15b). Private: read as a string freely ([(o :> string)]); made
    only by {!val:oid}, which checks it, or by git's own output. So what comes
    from outside (a push's input, a request) is checked before it reaches
    a command line, after [--end-of-options] (git 2.30 or later). *)
type oid = private string

val is_oid : string -> bool

(** [s] as an oid, if it is one. *)
val oid : string -> oid option

(** A git command failed: its arguments, exit status and stderr. *)
exception Error of { args : string list; status : int; stderr : string }

(** A repository handle, built by {!v} or {!init_bare} only, so that every
    command gets the environment above. Abstract (w32dh5ga): nothing
    outside this module builds a command line; every argument that comes
    from a request or a push reaches git through a function below that puts
    it somewhere safe (standard input, the environment, the second half of
    [<commit>:<path>], or an oid checked as hex). *)
type t

(** Its git directory. *)
val git_dir : t -> string

(** A handle on [git_dir]. With [~quarantine:true], commands see the
    objects of a push under validation: a pre-receive hook (SPEC §8.4) must
    see them, and git keeps them in a quarantine directory until the hook
    accepts them. *)
val v : ?quarantine:bool -> [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Resource.t -> git_dir:string -> t

(** Create a bare repository at [git_dir], its first branch [branch]. *)
val init_bare : [> [> `Generic ] Eio.Process.mgr_ty ] Eio.Resource.t -> git_dir:string -> branch:string -> t

(** For tests only: any git command, for clones, pushes and fetches the
    store itself never makes. *)
module For_tests : sig
  (** git with these arguments (no [--git-dir] added), in the handle's
      environment: exit code, stdout, stderr. *)
  val run : t -> ?stdin:string -> ?env:(string * string) list -> string list -> int * string * string

  (** A command in the repository: its exit code and stdout; {!Error}
      unless the code is in [ok] (default [[0]]). *)
  val call : ?stdin:string -> ?env:(string * string) list -> ?ok:int list -> t -> string list -> int * string

  (** A command in the repository; its stdout; {!Error} unless it exits
      with 0. *)
  val output : ?stdin:string -> ?env:(string * string) list -> t -> string list -> string
end

(** {1 Objects and refs} *)

(** The commit [rev] names, if any. *)
val rev_parse : t -> string -> oid option

(** ["refs/heads/" ^ branch]. *)
val branch_ref : string -> string

(** A blob of a tree: its mode, object and path. *)
type entry = { mode : string; oid : oid; path : string }

(** Every entry of a commit's tree, whatever its type (blob, commit: a
    gitlink, ...), with its mode and type: what a push may not bring
    (ydc9why4). *)
val entries_all : t -> oid -> (string * string * string) list

(** All blobs of a commit's tree, optionally restricted to a directory. *)
val ls_tree : ?dir:string -> t -> oid -> entry list

(** The same, with each blob's size in bytes, for a reader that checks it
    before reading. *)
val ls_tree_sized : ?dir:string -> t -> oid -> (entry * int) list

(** Contents of many blobs, in one [cat-file --batch] process, in order.
    {!Error} if one is missing (4sh91ayx). *)
val cat_blobs : t -> oid list -> string list

(** Contents of [path] at [commit], if it exists. *)
val show : t -> oid -> string -> string option

(** Write [content] as a blob; its oid. *)
val hash_object : t -> string -> oid

(** A tree equal to [base]'s tree with [changes] applied: [Some content]
    writes a file (always a plain file's mode), [None] removes it. Uses a
    temporary index file, fed NUL-terminated entries; a path holding a NUL
    or a newline raises [Invalid_argument] before git sees it
    (ydc9why4). *)
val write_tree : t -> base:oid option -> (string * string option) list -> oid

type person = { name : string; email : string; date : string }

val commit_tree : t -> tree:oid -> parent:oid option -> author:person -> committer:person -> message:string -> oid

(** Move [ref_] from [old] ([None]: must not exist) to [new_], or
    [`Conflict] if it is no longer at [old]. *)
val update_ref : t -> ref_:string -> old:oid option -> new_:oid -> (unit, [> `Conflict ]) result

(** {1 History} *)

type change = Added | Modified | Deleted
type diff_entry = { change : change; path : string; new_oid : oid }

(** Blob changes between two commits (no rename detection). *)
val diff_tree : t -> oid -> oid -> diff_entry list

(** The commits after [from] up to [to_], itself included, oldest first,
    following first parents. *)
val rev_list : t -> from:oid option -> to_:oid -> oid list

val first_parent : t -> oid -> oid option

(** Every commit of [from..to_] (all parents; [None]: all of [to_]) that
    has a Coalesce-Op trailer, with its values. *)
val op_trailers : t -> from:oid option -> to_:oid -> (oid * string list) list

(** Author name of a commit. *)
val author_name : t -> oid -> string

type log_entry = {
  commit : oid;
  author : string;
  date : string;
  subject : string;
  op : string option;  (** the commit's [Coalesce-Op] trailer *)
  body : string;  (** the commit's body (after the subject), as written, trailers included *)
}

(** Commits touching [path], newest first, with author dates in UTC. *)
val log_path : t -> oid -> string -> log_entry list

(** Whether [ancestor] is an ancestor of (or equal to) [commit]. *)
val is_ancestor : t -> ancestor:oid -> oid -> bool

(** {1 The repository's own configuration} *)

val set_config : t -> string -> string -> unit
val get_config : t -> string -> string option
