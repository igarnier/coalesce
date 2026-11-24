(** An artifact's path in its task's (or the project's) artifacts
    (ydc9why4, SPEC §5.2): checked once, abstract after.

    A path that may be written ({!Fresh}) follows the strict rule:
    - segments separated by [/], each non-empty, not [.] or [..], at most
      255 bytes; at most 1024 bytes in all;
    - valid UTF-8, with none of the characters {!Shown} escapes (controls,
      newline and tab included, DEL, C1, other line breaks, every
      default-ignorable code point, the invisible format characters), no
      backslash;
    - a legal entry of a git tree that people clone: no segment that is
      [.git] or begins with [.git] in any letter case ([.gitmodules],
      [.gitattributes], [.gitignore]), nor [git~1] (its short name on NTFS),
      none ending in a dot or a space, none
      with leading or trailing blanks.
    Names that differ only in letter case, or only in Unicode normalisation,
    are distinct here and may collide in a checkout on some file systems: a
    known limit (no normalisation is required).

    A path the store already holds ({!t}, by {!stored}) may break that rule
    (written before it): it is listed, read and removed, never written
    again. *)

(** A path the store may hold: read and removed. *)
type t

(** The lenient rule, for what is already stored (and what is asked for, to
    read or remove it): non-empty, segments non-empty and not [.] or [..],
    no NUL, no newline. *)
val stored : string -> (t, string) result

val to_string : t -> string
val equal : t -> t -> bool

(** Its segments. *)
val segments : t -> string list

(** A path that may be written (put, or added by a push). *)
module Fresh : sig
  type path := t
  type t

  (** The strict rule above; [Error] says what is wrong. *)
  val of_string : string -> (t, string) result

  val to_path : t -> path
  val to_string : t -> string
end

(** Percent-decode one URL segment exactly: [Error] for a malformed escape
    ([%zz], a trailing [%]), or one decoding to [/]. *)
val decode_segment : string -> (string, string) result
