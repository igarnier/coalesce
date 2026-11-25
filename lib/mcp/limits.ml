(* What one session may write through the tools (hyvyfy85, SPEC §10.4
   Bounds), as token buckets (Coalesce_core.Rate): full at first, refilled
   at a steady rate. *)

module Rate = Coalesce_core.Rate

type t = {
  now : unit -> float;
  writes : Rate.bucket;  (** any write *)
  subtasks : Rate.bucket;  (** tasks created *)
  artifact_bytes : Rate.bucket;  (** bytes of artifacts written *)
}

let max_writes_per_minute = 30
let max_subtasks_per_hour = 50
let max_artifact_bytes_per_hour = 8 * 1024 * 1024

let create ~now () =
  let t0 = now () in
  {
    now;
    writes = Rate.bucket ~now:t0 ~capacity:max_writes_per_minute ~seconds:60.;
    subtasks = Rate.bucket ~now:t0 ~capacity:max_subtasks_per_hour ~seconds:3600.;
    artifact_bytes = Rate.bucket ~now:t0 ~capacity:max_artifact_bytes_per_hour ~seconds:3600.;
  }

let charge t ~writes ~subtasks ~bytes =
  match
    Rate.charge ~now:(t.now ())
      [
        { from = t.writes; n = writes; what = "writes"; limit = max_writes_per_minute; per = "a minute" };
        { from = t.subtasks; n = subtasks; what = "tasks created"; limit = max_subtasks_per_hour; per = "an hour" };
        { from = t.artifact_bytes; n = bytes; what = "bytes of artifacts"; limit = max_artifact_bytes_per_hour; per = "an hour" };
      ]
  with
  | Ok () -> Ok ()
  | Error (Over { what; limit; per }) ->
      Error (Printf.sprintf "more than the limit in one write: at most %d %s %s through these tools" limit what per)
  | Error (Wait { what; limit; per; seconds }) ->
      Error (Printf.sprintf "rate limited: at most %d %s %s through these tools; retry in %.0f s" limit what per seconds)
