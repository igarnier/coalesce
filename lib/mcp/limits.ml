(* What one session may write through the tools (hyvyfy85, SPEC §10.4
   Bounds), as token buckets: full at first, refilled at a steady rate. *)

type bucket = { capacity : float; per_second : float; mutable level : float; mutable at : float }

type t = {
  now : unit -> float;
  writes : bucket;  (** any write *)
  subtasks : bucket;  (** tasks created *)
  artifact_bytes : bucket;  (** bytes of artifacts written *)
}

let max_writes_per_minute = 30
let max_subtasks_per_hour = 50
let max_artifact_bytes_per_hour = 8 * 1024 * 1024

let bucket ~now ~capacity ~seconds =
  let capacity = float_of_int capacity in
  { capacity; per_second = capacity /. seconds; level = capacity; at = now }

let create ~now () =
  let t0 = now () in
  {
    now;
    writes = bucket ~now:t0 ~capacity:max_writes_per_minute ~seconds:60.;
    subtasks = bucket ~now:t0 ~capacity:max_subtasks_per_hour ~seconds:3600.;
    artifact_bytes = bucket ~now:t0 ~capacity:max_artifact_bytes_per_hour ~seconds:3600.;
  }

let refill b now =
  b.level <- Float.min b.capacity (b.level +. ((now -. b.at) *. b.per_second));
  b.at <- now

(* Seconds until [b] holds [n]. *)
let wait b n = if b.level >= n then 0. else (n -. b.level) /. b.per_second

let charge t ~writes ~subtasks ~bytes =
  let now = t.now () in
  let asks =
    [ (t.writes, float_of_int writes, "writes", "a minute", max_writes_per_minute);
      (t.subtasks, float_of_int subtasks, "tasks created", "an hour", max_subtasks_per_hour);
      (t.artifact_bytes, float_of_int bytes, "bytes of artifacts", "an hour", max_artifact_bytes_per_hour) ]
    |> List.filter (fun (_, n, _, _, _) -> n > 0.)
  in
  List.iter (fun (b, _, _, _, _) -> refill b now) asks;
  match List.find_opt (fun (b, n, _, _, _) -> b.level < n) asks with
  (* More than the bucket ever holds: no wait would do. *)
  | Some (b, n, what, per, max) when n > b.capacity ->
      Error (Printf.sprintf "more than the limit in one write: at most %d %s %s through these tools" max what per)
  | Some (b, n, what, per, max) ->
      Error (Printf.sprintf "rate limited: at most %d %s %s through these tools; retry in %.0f s" max what per (Float.ceil (wait b n)))
  | None ->
      List.iter (fun (b, n, _, _, _) -> b.level <- b.level -. n) asks;
      Ok ()
