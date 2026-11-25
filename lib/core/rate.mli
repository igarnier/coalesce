(** Token buckets (hyvyfy85, drpj9vnv): each full at first, refilled at a
    steady rate; a charge takes from several at once, all or none. Pure:
    the time is the caller's (seconds). Shared by the tools' per-session
    limits and the server's per-principal ones. *)

type bucket

(** [capacity] a [seconds]: full at [now], refilled at that rate. *)
val bucket : now:float -> capacity:int -> seconds:float -> bucket

(** Why a charge is refused: more than the bucket ever holds ([Over]),
    or not now ([Wait], how long until it would be taken). [what], [limit]
    and [per] name the limit, for the message. *)
type refusal = Over of { what : string; limit : int; per : string } | Wait of { what : string; limit : int; per : string; seconds : float }

(** [n] taken from [from]. *)
type ask = { from : bucket; n : int; what : string; limit : int; per : string }

(** Take every ask (those of [n > 0]), all or none: the first refused
    says why. *)
val charge : now:float -> ask list -> (unit, refusal) result
