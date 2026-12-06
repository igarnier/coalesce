(* A child process in a process group of its own (28c7mr40), so that what
   it starts goes with it: the agent under the operator's [/bin/sh -c]
   (which may not exec it), git's helpers (git-remote-https, ssh). Eio
   ends a spawned process by signalling its pid alone; here the whole
   group is sent SIGKILL: on {!kill}, when its exit is observed ({!await}:
   a helper that outlived it goes then), or when the switch ends.

   The group's id is the leader's pid, which the system may give to
   another process once the leader is reaped. So a group is signalled at
   most until its end is known, never after: once {!await} has returned
   (or {!run} has read its child's end), [finished] stops every later
   signal, the switch's release included. *)

type t = { proc : Eio_unix.Process.ty Eio.Resource.t; pid : int; mutable finished : bool }

let signal_group t = if not t.finished then try Unix.kill (-t.pid) Sys.sigkill with Unix.Unix_error _ -> ()
let kill = signal_group
let ended t = t.finished
let pid t = t.pid

let await t =
  let status = Eio.Process.await t.proc in
  (* Its helpers, if any outlived it, now, while the group's id is still
     the one it gave; then never again. *)
  signal_group t;
  t.finished <- true;
  status

let fd flow =
  match Eio_unix.Resource.fd_opt flow with
  | Some fd -> fd
  | None -> invalid_arg "Process_group.spawn: not a Unix file descriptor"

let spawn ~sw ~process_mgr ~env ~stdin ~stdout ?stderr ?executable argv =
  let stderr =
    match stderr with
    | Some e -> fd e
    | None -> Eio_unix.Fd.of_unix ~sw ~blocking:true ~close_unix:false Unix.stderr
  in
  let proc =
    Eio_unix.Process.spawn_unix ~sw process_mgr ~pgid:0
      ~fds:[ (0, fd stdin, `Blocking); (1, fd stdout, `Blocking); (2, stderr, `Blocking) ]
      ~env ?executable argv
  in
  let t = { proc; pid = Eio.Process.pid proc; finished = false } in
  Eio.Switch.on_release sw (fun () -> signal_group t);
  t

let run ~process_mgr ~env args =
  Eio.Switch.run @@ fun sw ->
  (* Its stdin at its end at once; its outputs read whole. *)
  let in_r, in_w = Eio_unix.pipe sw in
  Eio.Flow.close in_w;
  let out_r, out_w = Eio_unix.pipe sw and err_r, err_w = Eio_unix.pipe sw in
  let p = spawn ~sw ~process_mgr ~env ~stdin:in_r ~stdout:out_w ~stderr:err_w args in
  Eio.Flow.close in_r;
  Eio.Flow.close out_w;
  Eio.Flow.close err_w;
  let out = Buffer.create 64 and err = Buffer.create 64 in
  Eio.Fiber.both
    (fun () -> Eio.Flow.copy out_r (Eio.Flow.buffer_sink out))
    (fun () -> Eio.Flow.copy err_r (Eio.Flow.buffer_sink err));
  (* Its outputs at their end and its exit observed: nothing of its group
     is left to kill, and the switch's release signals nothing. *)
  let status = await p in
  (status, Buffer.contents out, Buffer.contents err)
