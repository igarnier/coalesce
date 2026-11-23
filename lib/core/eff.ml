(** Effective status (SPEC §3.3). Never stored. *)

type t = Todo | In_progress | In_review | Done | Cancelled

let to_string = function
  | Todo -> "todo"
  | In_progress -> "in_progress"
  | In_review -> "in_review"
  | Done -> "done"
  | Cancelled -> "cancelled"

let is_terminal = function Done | Cancelled -> true | Todo | In_progress | In_review -> false
let equal (a : t) b = a = b
let pp ppf t = Format.pp_print_string ppf (to_string t)
