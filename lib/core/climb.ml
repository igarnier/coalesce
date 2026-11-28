let open_ e = not (Eff.is_terminal e)

let continues ~owner ~start_open ~parent_owner ~parent_open =
  Handle.equal owner parent_owner && (parent_open || not start_open)
