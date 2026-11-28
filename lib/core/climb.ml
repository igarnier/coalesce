let open_ e = not (Eff.is_terminal e)

let continues ~owner ~start_open ~parent_owner ~parent_open =
  Handle.equal owner parent_owner && (parent_open || not start_open)

type node = { owner : Handle.t; open_ : bool; parent : Id.t option; pin : Id.t option }

let root ~find id =
  match find id with
  | None -> id
  | Some (start : node) ->
      let rec up id (x : node) =
        match x.pin with
        | Some p -> p
        | None -> (
            match x.parent with
            | Some pid -> (
                match find pid with
                | Some (pv : node) when continues ~owner:start.owner ~start_open:start.open_ ~parent_owner:pv.owner ~parent_open:pv.open_ -> up pid pv
                | _ -> id)
            | None -> id)
      in
      up id start
