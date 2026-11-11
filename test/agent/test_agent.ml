(* The agent dispatcher (SPEC §10.3) against a real server on a local port:
   dependency order, exactly-once execution, failures, inbox wake-up,
   stopping, and an unreachable server. *)

open Coalesce_core
open Coalesce_api
open Coalesce_server
module C = Coalesce_client.Client
module W = Coalesce_agent.Watch

let h = Handle.of_string_exn
let ilias = h "ilias"
let bob = h "bob"
let env_ref = ref None
let env () = Option.get !env_ref
let clock () = Eio.Stdenv.clock (env ())

let rec rm_rf path =
  match Sys.is_directory path with
  | true ->
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Sys.rmdir path
  | false -> Sys.remove path
  | exception Sys_error _ -> ()

let ok = function Ok x -> x | Error e -> Alcotest.failf "unexpected error: %a" C.pp_error e

let coalesce_exe () =
  match Sys.getenv_opt "COALESCE_EXE" with
  | Some e when Filename.is_relative e -> Filename.concat (Sys.getcwd ()) e
  | Some e -> e
  | None -> Alcotest.fail "COALESCE_EXE is not set"

(* A server on an ephemeral port with project "demo", ilias (admin) and
   bob (agent, member). [f] gets both clients. *)
let with_server f =
  let env = env () in
  let tmp = Filename.temp_dir "coalesce-agent" "" in
  let data = Filename.concat tmp "data" in
  Fun.protect ~finally:(fun () -> rm_rf tmp) @@ fun () ->
  let token = Http_server.admin_init ~data ~handle:ilias ~display_name:"Ilias" in
  Eio.Switch.run @@ fun sw ->
  let dd = Datadir.v data in
  Datadir.lock dd;
  let app = Http_server.make_app env dd ~hook_exe:(coalesce_exe ()) in
  let socket = Http_server.listen env ~sw ~host:"127.0.0.1" ~port:0 in
  let port = match Eio.Net.listening_addr socket with `Tcp (_, p) -> p | `Unix _ -> assert false in
  let server = Printf.sprintf "http://127.0.0.1:%d" port in
  let client token = C.make ~sw ~net:(Eio.Stdenv.net env) ~server ~token () in
  let result =
    Eio.Switch.run @@ fun inner ->
    Eio.Fiber.fork_daemon ~sw:inner (fun () -> Http_server.serve env ~sw:inner app socket);
    let admin = client token in
    ignore (ok (C.create_project admin ~id:"demo" ~name:"Demo"));
    ignore (ok (C.add_principal admin ~handle:bob ~kind:Agent ~display_name:"Bob" ~sponsor:ilias ()));
    let _, bob_token = ok (C.create_token admin bob ~name:"test" ()) in
    ignore (ok (C.set_member admin "demo" bob V1.Role.Member));
    f ~tmp ~admin ~bob:(client bob_token)
  in
  Datadir.unlock dd;
  result

let create c ?parent ?(deps = []) ?owner ?priority title =
  let r =
    ok
      (C.create_task c "demo"
         (Op.create ~id:(Id.of_string_exn "00000000") ~title ~description:("About " ^ title) ?owner ?parent ?priority
            ~depends_on:(Id.Set.of_list deps) ()))
  in
  (Option.get r.task).task.id

let task c id = ok (C.task c "demo" id)
let status c id = Eff.to_string (task c id).effective_status
let quiet _ = ()

let read_lines path =
  if Sys.file_exists path then
    In_channel.with_open_bin path In_channel.input_all |> String.split_on_char '\n' |> List.filter (( <> ) "")
  else []

let position l x =
  let rec go i = function [] -> Alcotest.failf "%s did not run" x | y :: r -> if y = x then i else go (i + 1) r in
  go 0 l

let entries_with c id ~sub =
  List.filter
    (fun (e : Entry.t) ->
      let n = String.length sub and b = e.body in
      let rec at i = i + n <= String.length b && (String.sub b i n = sub || at (i + 1)) in
      at 0)
    (ok (C.entries c "demo" (Entry.Task id)))

(* An in-process runner: records the task and completes it as bob, except
   the tasks in [fail], for which it exits with status 3. *)
let completing bob_c ?(fail = []) log : W.runner =
 fun v ~env ~stop:_ ->
  let id = Id.to_string v.task.id in
  Alcotest.(check (option string)) "COALESCE_TASK" (Some id) (List.assoc_opt "COALESCE_TASK" env);
  Alcotest.(check (option string)) "COALESCE_PROJECT" (Some "demo") (List.assoc_opt "COALESCE_PROJECT" env);
  log := id :: !log;
  if List.mem v.task.title fail then `Exited 3
  else begin
    ignore (ok (C.complete bob_c "demo" v.task.id ~force:false ()));
    `Exited 0
  end

(* End to end: the dispatcher runs the CLI, which completes each task. *)
let test_once_cli () =
  with_server @@ fun ~tmp ~admin ~bob:bob_c ->
  let a = create admin "A" ~owner:bob in
  let b = create admin "B" ~owner:bob ~deps:[ a ] in
  let c = create admin "C" ~owner:bob ~deps:[ b ] in
  let d = create admin "D" ~owner:bob ~priority:P1 in
  let p = create admin "P" ~owner:bob in
  let e = create admin "E" ~owner:bob ~parent:p in
  let f = create admin "F" ~owner:bob ~parent:p ~deps:[ e ] in
  let g = create admin "G (ilias's)" in
  let log = Filename.concat tmp "ran.log" in
  let command =
    Printf.sprintf "echo \"$COALESCE_TASK\" >> %s && %s task done \"$COALESCE_TASK\" >/dev/null"
      (Filename.quote log) (Filename.quote (coalesce_exe ()))
  in
  (* The child must not read a config file: the dispatcher's environment
     carries the server, token and project. *)
  Unix.putenv "COALESCE_CONFIG" (Filename.concat tmp "no-config.toml");
  let runner = W.shell ~process_mgr:(Eio.Stdenv.process_mgr (env ())) ~clock:(clock ()) command in
  let s = ok (W.run ~clock:(clock ()) ~client:bob_c ~log:quiet (W.config ~once:true ~jobs:2 "demo") runner) in
  let ran = read_lines log in
  let ids = List.map Id.to_string in
  Alcotest.(check (list string)) "each of bob's tasks exactly once" (List.sort compare (ids [ a; b; c; d; e; f ]))
    (List.sort compare ran);
  Alcotest.(check int) "summary: ran" 6 s.ran;
  Alcotest.(check int) "summary: failed" 0 s.failed;
  let pos x = position ran (Id.to_string x) in
  Alcotest.(check bool) "A before B before C" true (pos a < pos b && pos b < pos c);
  Alcotest.(check bool) "E before F" true (pos e < pos f);
  Alcotest.(check bool) "D (p1) first" true (pos d = 0);
  List.iter (fun x -> Alcotest.(check string) "done" "done" (status admin x)) [ a; b; c; d; e; f; p ];
  Alcotest.(check string) "ilias's task untouched" "todo" (status admin g);
  (* --any-owner: bob also claims ready todo tasks of others. *)
  let s = ok (W.run ~clock:(clock ()) ~client:bob_c ~log:quiet (W.config ~once:true ~select:Any_owner "demo") runner) in
  Alcotest.(check int) "ran G" 1 s.ran;
  Alcotest.(check string) "G done" "done" (status admin g);
  Alcotest.(check string) "G now bob's" "bob" (Handle.to_string (task admin g).task.owner)

(* A failing command is recorded on the task and not retried; --resume
   runs it again. *)
let test_failure () =
  with_server @@ fun ~tmp:_ ~admin ~bob:bob_c ->
  let x = create admin "Broken" ~owner:bob in
  let y = create admin "After broken" ~owner:bob ~deps:[ x ] in
  let z = create admin "Fine" ~owner:bob in
  let log = ref [] in
  let run ?resume ?(fail = [ "Broken" ]) () =
    ok (W.run ~clock:(clock ()) ~client:bob_c ~log:quiet (W.config ?resume ~once:true "demo") (completing bob_c ~fail log))
  in
  let s = run () in
  Alcotest.(check (list string)) "ran x and z once" (List.sort compare [ Id.to_string x; Id.to_string z ])
    (List.sort compare !log);
  Alcotest.(check int) "failed" 1 s.failed;
  Alcotest.(check string) "x stays in progress" "in_progress" (status admin x);
  Alcotest.(check string) "y still blocked" "todo" (status admin y);
  Alcotest.(check int) "failure recorded" 1 (List.length (entries_with admin x ~sub:"exited with status 3"));
  log := [];
  let s = run () in
  Alcotest.(check int) "not retried" 0 s.ran;
  let s = run ~resume:true ~fail:[] () in
  Alcotest.(check int) "resumed x, then ran y" 2 s.ran;
  Alcotest.(check (list string)) "order" [ Id.to_string x; Id.to_string y ] (List.rev !log);
  Alcotest.(check string) "y done" "done" (status admin y)

(* Long-running mode: woken by task_ready and owner_changed notifications
   (the timer is too slow to matter), which it acknowledges. *)
let test_wakeup () =
  with_server @@ fun ~tmp:_ ~admin ~bob:bob_c ->
  let x = create admin "Prerequisite" in
  let y = create admin "Waits for x" ~owner:bob ~deps:[ x ] in
  let log = ref [] in
  let stop = W.Stop.create () in
  let wait_until what cond =
    let rec go n =
      if cond () then ()
      else if n = 0 then Alcotest.failf "timed out waiting for %s" what
      else begin
        Eio.Time.sleep (clock ()) 0.05;
        go (n - 1)
      end
    in
    go 200
  in
  let s, () =
    Eio.Fiber.pair
      (fun () ->
        ok
          (W.run ~clock:(clock ()) ~client:bob_c ~log:quiet ~stop (W.config ~interval:300. "demo")
             (completing bob_c log)))
      (fun () ->
        Eio.Time.sleep (clock ()) 0.3;
        Alcotest.(check (list string)) "nothing ready yet" [] !log;
        ignore (ok (C.complete admin "demo" x ~force:false ()));
        wait_until "y to run" (fun () -> !log = [ Id.to_string y ]);
        let z = create admin "Assigned later" in
        Eio.Time.sleep (clock ()) 0.3;
        Alcotest.(check int) "not mine yet" 1 (List.length !log);
        ignore (ok (C.assign admin "demo" z ~owner:bob ~steal:false ()));
        wait_until "z to run" (fun () -> List.length !log = 2);
        wait_until "z done" (fun () -> status admin z = "done");
        W.Stop.request stop)
  in
  Alcotest.(check bool) "stopped" true s.stopped;
  Alcotest.(check int) "ran" 2 s.ran;
  let left = List.map (fun (n : V1.Notification.t) -> n.kind) (ok (C.inbox bob_c)) in
  Alcotest.(check (list string)) "consumed notifications acknowledged" [] left

(* A stop request interrupts the running command, which is recorded. *)
let test_stop () =
  with_server @@ fun ~tmp:_ ~admin ~bob:bob_c ->
  let x = create admin "Long" ~owner:bob in
  let stop = W.Stop.create () in
  let runner = W.shell ~process_mgr:(Eio.Stdenv.process_mgr (env ())) ~clock:(clock ()) "exec sleep 30" in
  let t0 = Unix.gettimeofday () in
  let s, () =
    Eio.Fiber.pair
      (fun () -> ok (W.run ~clock:(clock ()) ~client:bob_c ~log:quiet ~stop (W.config "demo") runner))
      (fun () ->
        let rec wait n = if status admin x <> "in_progress" && n > 0 then (Eio.Time.sleep (clock ()) 0.05; wait (n - 1)) in
        wait 200;
        Eio.Time.sleep (clock ()) 0.2;
        W.Stop.request stop)
  in
  Alcotest.(check bool) "stopped quickly" true (Unix.gettimeofday () -. t0 < 10.);
  Alcotest.(check bool) "stopped" true s.stopped;
  Alcotest.(check int) "failed" 1 s.failed;
  Alcotest.(check int) "interruption recorded" 1 (List.length (entries_with admin x ~sub:"interrupted"))

(* An unreachable server: bounded retries in --once mode, then an error. *)
let test_unreachable () =
  Eio.Switch.run @@ fun sw ->
  let client = C.make ~sw ~net:(Eio.Stdenv.net (env ())) ~server:"http://127.0.0.1:1" ~token:"coa_x" () in
  match
    W.run ~clock:(clock ()) ~client ~log:quiet ~retry_delay:0.01 (W.config ~once:true "demo") (fun _ ~env:_ ~stop:_ ->
        Alcotest.fail "nothing to run")
  with
  | Error (C.Transport _) -> ()
  | Error e -> Alcotest.failf "expected a transport error, got %a" C.pp_error e
  | Ok _ -> Alcotest.fail "expected an error"

let () =
  Eio_main.run @@ fun env ->
  env_ref := Some env;
  Alcotest.run ~and_exit:false "coalesce.agent"
    [
      ( "watch",
        [
          Alcotest.test_case "once, through the CLI" `Quick test_once_cli;
          Alcotest.test_case "failing command" `Quick test_failure;
          Alcotest.test_case "inbox wake-up" `Quick test_wakeup;
          Alcotest.test_case "stop" `Quick test_stop;
          Alcotest.test_case "unreachable server" `Quick test_unreachable;
        ] );
    ]
