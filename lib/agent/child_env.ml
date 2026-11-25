(* The one place the agent library builds a child process's environment
   (xmtg3j0s): the host's own, without the variables [drop] names, with
   [overrides] replacing any of their names. What keeps a coalesce
   credential out of a process the host starts is [drop] =
   {!coalesce_credentials} at the call that needs it. *)

let name kv = match String.index_opt kv '=' with Some i -> String.sub kv 0 i | None -> kv

let make ?(drop = fun _ -> false) overrides =
  let keys = List.map fst overrides in
  let inherited =
    List.filter
      (fun kv ->
        let n = name kv in
        (not (drop n)) && not (List.mem n keys))
      (Array.to_list (Unix.environment ()))
  in
  Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)

let coalesce_credentials n = String.starts_with ~prefix:"COALESCE_" n
