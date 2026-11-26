type t = int
type generator = { now : unit -> float; start : int; mutable last : int option }

let ms now = int_of_float (now () *. 1000.)
let generator ~now = { now; start = ms now; last = None }

let next g =
  let n = ms g.now in
  let e = match g.last with None -> max n g.start | Some l -> max n (l + 1) in
  g.last <- Some e;
  e

let start g = g.start
let to_int e = e
let to_string = string_of_int
