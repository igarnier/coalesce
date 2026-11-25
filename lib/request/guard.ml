(* A request's exceptions, sorted (xmtg3j0s): what the peer did (the
   network, a malformed answer, a closed connection) is the request's
   error; anything else is a bug of ours, said as one, with its backtrace,
   before it becomes the request's error too, so that a host's loop stays
   up and a bug is not read as a flaky peer. A cancel, Out_of_memory and
   Stack_overflow are never caught. *)

type failure = Peer of string | Unexpected of string

let run ?(peer = fun _ -> false) ?(unexpected = prerr_endline) f =
  match f () with
  | v -> Ok v
  | exception ((Eio.Cancel.Cancelled _ | Out_of_memory | Stack_overflow) as e) -> raise e
  | exception ((Eio.Io _ | Unix.Unix_error _ | End_of_file | Eio.Buf_read.Buffer_limit_exceeded) as e) ->
      Error (Peer (Printexc.to_string e))
  (* cohttp's word for an answer it cannot parse. *)
  | exception Failure m -> Error (Peer m)
  | exception e when peer e -> Error (Peer (Printexc.to_string e))
  | exception e ->
      let backtrace = Printexc.get_raw_backtrace () in
      let what = Printexc.to_string e in
      unexpected
        (Printf.sprintf "unexpected exception, a bug of ours, not the peer's: %s\n%s" what
           (match Printexc.raw_backtrace_to_string backtrace with "" -> "(no backtrace recorded)" | s -> s));
      Error (Unexpected what)
