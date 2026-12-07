type known = Held of { since : float; why : string } | Handed_out | Not_known

(* [wait]: the doubled wait reached so far; [pause]: the one it is in, until
   [until]: that one, or the mirror's when it was given ([due]). *)
type hold = { since : float; wait : float; pause : float; until : float; why : string }
type state = Is_held of hold | Is_out

type 'slot t = {
  now : unit -> float;
  first : float;
  longest : float;
  slots : ('slot, string option * state) Hashtbl.t;
}

let create ~now ~first ~longest = { now; first; longest; slots = Hashtbl.create 4 }

let find t slot ~made =
  match Hashtbl.find_opt t.slots slot with Some (m, s) when Option.equal String.equal m made -> Some s | _ -> None

let held t slot ~made ?due why =
  let now = t.now () in
  let since, wait =
    match (find t slot ~made, due) with
    | Some (Is_held h), None -> (h.since, Float.min t.longest (h.wait *. 2.))
    | Some (Is_held h), Some _ -> (h.since, h.wait)
    | (Some Is_out | None), _ -> (now, t.first)
  in
  let pause = Option.value due ~default:wait in
  Hashtbl.replace t.slots slot (made, Is_held { since; wait; pause; until = now +. pause; why })

let handed_out t slot ~made = Hashtbl.replace t.slots slot (made, Is_out)

(* A clock set back does not lengthen it. *)
let waits t slot ~made =
  match find t slot ~made with
  | Some (Is_held h) ->
      let left = h.until -. t.now () in
      left > 0. && left <= h.pause
  | Some Is_out | None -> false

let known t slot ~made =
  match find t slot ~made with Some (Is_held { since; why; _ }) -> Held { since; why } | Some Is_out -> Handed_out | None -> Not_known

let set_aside t slot =
  match Hashtbl.find_opt t.slots slot with Some (_, Is_held _) -> Hashtbl.remove t.slots slot | Some (_, Is_out) | None -> ()
