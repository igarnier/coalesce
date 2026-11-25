(* The one place the agent library builds a child process's environment
   (xmtg3j0s): the host's own, without its coalesce credentials unless
   asked, with [overrides] replacing any variable of their names. The safe
   answer is the one given by saying nothing (coalesce-df's review): a
   caller that must keep them, the dispatcher's command (SPEC §10.3), says
   so in words. *)

let name kv = match String.index_opt kv '=' with Some i -> String.sub kv 0 i | None -> kv
let coalesce_credential n = String.starts_with ~prefix:"COALESCE_" n

let make ?(keep_credentials = false) overrides =
  let keys = List.map fst overrides in
  let inherited =
    List.filter
      (fun kv ->
        let n = name kv in
        (keep_credentials || not (coalesce_credential n)) && not (List.mem n keys))
      (Array.to_list (Unix.environment ()))
  in
  Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
