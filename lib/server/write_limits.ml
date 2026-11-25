(* What an agent principal may write, server-wide (drpj9vnv; SPEC §10.4
   Bounds): writes a minute, tasks created an hour, bytes of artifacts an
   hour, each a token bucket (Coalesce_core.Rate) per principal, in memory
   (a restart resets them; no API lets an agent restart the server).
   People are not limited. *)

open Coalesce_core
module Rate = Coalesce_core.Rate

type config = { writes_per_minute : int; tasks_per_hour : int; artifact_bytes_per_hour : int }

(* Ilias's defaults (drpj9vnv): four times a session's tool limits, above
   every agent this board measured (claude's bulk filing: 54 writes in a
   minute, 43 tasks in an hour). Server options. *)
let default = { writes_per_minute = 120; tasks_per_hour = 200; artifact_bytes_per_hour = 32 * 1024 * 1024 }

type buckets = { writes : Rate.bucket; tasks : Rate.bucket; bytes : Rate.bucket }

type t = { config : config; now : unit -> float; by : (Handle.t, buckets) Hashtbl.t; lock : Mutex.t }

let create ?(now = Unix.gettimeofday) config = { config; now; by = Hashtbl.create 8; lock = Mutex.create () }
let config t = t.config

let buckets t h =
  match Hashtbl.find_opt t.by h with
  | Some b -> b
  | None ->
      let now = t.now () and c = t.config in
      let b =
        {
          writes = Rate.bucket ~now ~capacity:c.writes_per_minute ~seconds:60.;
          tasks = Rate.bucket ~now ~capacity:c.tasks_per_hour ~seconds:3600.;
          bytes = Rate.bucket ~now ~capacity:c.artifact_bytes_per_hour ~seconds:3600.;
        }
      in
      Hashtbl.replace t.by h b;
      b

let charge t h ?(writes = 0) ?(tasks = 0) ?(bytes = 0) () =
  Mutex.protect t.lock @@ fun () ->
  let b = buckets t h and c = t.config in
  Rate.charge ~now:(t.now ())
    [
      { from = b.writes; n = writes; what = "writes"; limit = c.writes_per_minute; per = "a minute" };
      { from = b.tasks; n = tasks; what = "tasks created"; limit = c.tasks_per_hour; per = "an hour" };
      { from = b.bytes; n = bytes; what = "bytes of artifacts"; limit = c.artifact_bytes_per_hour; per = "an hour" };
    ]
