(* Token buckets (hyvyfy85, drpj9vnv): each full at first, refilled at a
   steady rate; a charge takes from several at once, all or none. Pure:
   the time is the caller's. *)

type bucket = { capacity : float; per_second : float; mutable level : float; mutable at : float }

let bucket ~now ~capacity ~seconds =
  let capacity = float_of_int capacity in
  { capacity; per_second = capacity /. seconds; level = capacity; at = now }

let refill b now =
  b.level <- Float.min b.capacity (b.level +. ((now -. b.at) *. b.per_second));
  b.at <- now

(* Seconds until [b] holds [n]. *)
let wait b n = if b.level >= n then 0. else (n -. b.level) /. b.per_second

type refusal = Over of { what : string; limit : int; per : string } | Wait of { what : string; limit : int; per : string; seconds : float }

type ask = { from : bucket; n : int; what : string; limit : int; per : string }

let charge ~now asks =
  let asks = List.filter (fun a -> a.n > 0) asks in
  List.iter (fun a -> refill a.from now) asks;
  match List.find_opt (fun a -> a.from.level < float_of_int a.n) asks with
  (* More than the bucket ever holds: no wait would do. *)
  | Some a when float_of_int a.n > a.from.capacity -> Error (Over { what = a.what; limit = a.limit; per = a.per })
  | Some a -> Error (Wait { what = a.what; limit = a.limit; per = a.per; seconds = Float.ceil (wait a.from (float_of_int a.n)) })
  | None ->
      List.iter (fun a -> a.from.level <- a.from.level -. float_of_int a.n) asks;
      Ok ()
