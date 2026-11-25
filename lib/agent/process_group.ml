(* A child process in a process group of its own (28c7mr40), so that what
   it starts goes with it: the agent under the operator's [/bin/sh -c]
   (which may not exec it), git's helpers (git-remote-https, ssh). Eio
   ends a spawned process by signalling its pid alone; here, when the
   switch ends, and whenever {!kill} is called, the whole group is sent
   SIGKILL. *)

let kill p = try Unix.kill (-Eio.Process.pid p) Sys.sigkill with Unix.Unix_error _ -> ()

let fd flow =
  match Eio_unix.Resource.fd_opt flow with
  | Some fd -> fd
  | None -> invalid_arg "Process_group.spawn: not a Unix file descriptor"

let spawn ~sw ~process_mgr ?env ~stdin ~stdout ?stderr ?executable argv =
  let stderr =
    match stderr with
    | Some e -> fd e
    | None -> Eio_unix.Fd.of_unix ~sw ~blocking:true ~close_unix:false Unix.stderr
  in
  let p =
    Eio_unix.Process.spawn_unix ~sw process_mgr ~pgid:0
      ~fds:[ (0, fd stdin, `Blocking); (1, fd stdout, `Blocking); (2, stderr, `Blocking) ]
      ?env ?executable argv
  in
  Eio.Switch.on_release sw (fun () -> kill p);
  p

let run ~process_mgr ?env args =
  Eio.Switch.run @@ fun sw ->
  (* Its stdin at its end at once; its outputs read whole. *)
  let in_r, in_w = Eio_unix.pipe sw in
  Eio.Flow.close in_w;
  let out_r, out_w = Eio_unix.pipe sw and err_r, err_w = Eio_unix.pipe sw in
  let p = spawn ~sw ~process_mgr ?env ~stdin:in_r ~stdout:out_w ~stderr:err_w args in
  Eio.Flow.close in_r;
  Eio.Flow.close out_w;
  Eio.Flow.close err_w;
  let out = Buffer.create 64 and err = Buffer.create 64 in
  Eio.Fiber.both
    (fun () -> Eio.Flow.copy out_r (Eio.Flow.buffer_sink out))
    (fun () -> Eio.Flow.copy err_r (Eio.Flow.buffer_sink err));
  (Eio.Process.await p, Buffer.contents out, Buffer.contents err)
