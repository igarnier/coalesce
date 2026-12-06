(* The one place the agent library builds a child process's environment
   (xmtg3j0s): the host's own, without its coalesce credentials, with
   [overrides] replacing any variable of their names. No caller keeps the
   credentials: what the host starts is not to act as its principal. *)

let name kv = match String.index_opt kv '=' with Some i -> String.sub kv 0 i | None -> kv
let coalesce_credential n = String.starts_with ~prefix:"COALESCE_" n

let make overrides =
  let keys = List.map fst overrides in
  let inherited =
    List.filter
      (fun kv ->
        let n = name kv in
        (not (coalesce_credential n)) && not (List.mem n keys))
      (Array.to_list (Unix.environment ()))
  in
  Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
