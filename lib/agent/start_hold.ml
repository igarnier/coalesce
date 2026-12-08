type start = Create | Resume of { made : string option }

(* [pause]: the wait it is in, until [until]. *)
type entry = { start : start; count : int; pause : float; until : float; why : string }
type 'slot t = { now : unit -> float; waits : float list; slots : ('slot, entry) Hashtbl.t }

let default_waits = [ 30.; 60.; 300. ]
let max_resumes = 3

let create ~now ~waits =
  if waits = [] then invalid_arg "Start_hold.create: no waits";
  { now; waits; slots = Hashtbl.create 4 }

let find t slot start = match Hashtbl.find_opt t.slots slot with Some e when e.start = start -> Some e | _ -> None
let failures t slot start = match find t slot start with Some e -> e.count | None -> 0
let why t slot start = Option.map (fun e -> e.why) (find t slot start)

let rec nth_or_last n = function [] -> assert false | [ w ] -> w | w :: rest -> if n <= 1 then w else nth_or_last (n - 1) rest

let failed t slot start ~counted why =
  let before = failures t slot start in
  let count = if counted then before + 1 else before in
  let pause = nth_or_last (if counted then count else 1) t.waits in
  Hashtbl.replace t.slots slot { start; count; pause; until = t.now () +. pause; why };
  count

(* A clock set back does not lengthen it. *)
let left t e =
  let l = e.until -. t.now () in
  if l > 0. && l <= e.pause then Some l else None

let waits t slot start = match find t slot start with Some e -> left t e <> None | None -> false

let recreating t slot ~made =
  match find t slot (Resume { made }) with
  | Some e -> Hashtbl.replace t.slots slot { e with start = Create; pause = 0.; until = t.now () }
  | None -> ()

let keep t f = Hashtbl.filter_map_inplace (fun slot e -> if f slot e.start then Some e else None) t.slots

let next t ~since =
  let now = t.now () in
  Hashtbl.fold
    (fun _ e acc ->
      let l = e.until -. now in
      if e.until <= since || l > e.pause then acc else Some (Float.max 0. (match acc with Some a -> Float.min l a | None -> l)))
    t.slots None
