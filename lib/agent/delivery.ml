(* The agent host's notification bookkeeping (SPEC §10.4): which
   notifications are being delivered, which are held to be handled again,
   which a turn of an earlier run delivered, and the answers that are not
   delivered twice. *)

open Coalesce_core
open Coalesce_api
open V1

(* A set that keeps its [limit] most recent members, the oldest forgotten
   first: for facts that matter only a short while (a reply and the
   message it carried arrive together), and that nothing else removes. *)
module Recent = struct
  type 'a t = { limit : int; members : ('a, unit) Hashtbl.t; order : 'a Queue.t }

  let create limit = { limit; members = Hashtbl.create 8; order = Queue.create () }
  let mem t x = Hashtbl.mem t.members x

  let add t x =
    if not (Hashtbl.mem t.members x) then begin
      Hashtbl.replace t.members x ();
      Queue.push x t.order;
      (* Members removed meanwhile are skipped as they come out. One
         removed and added again is queued twice: its older place may
         forget it early, which only shortens what is kept. *)
      while Hashtbl.length t.members > t.limit do
        Hashtbl.remove t.members (Queue.pop t.order)
      done
    end

  let remove t x = Hashtbl.remove t.members x
  let length t = Hashtbl.length t.members
end

let recent_limit = 256

type t = {
  ack_api : string list -> unit;  (** acknowledge on the server *)
  log : string -> unit;
  in_flight : (string, Notification.t) Hashtbl.t;
  mutable held : string list;  (** newest first *)
  failures : (string, int) Hashtbl.t;
  delivered : (string, Id.t) Hashtbl.t;
  answers : (string * Id.t) Recent.t;  (** bounded: needed only until the rest of its commit is handled *)
  answered : (Id.t * string) Recent.t;  (** bounded likewise *)
  retry_now : Eio.Condition.t;
  mutable retry_asked : bool;
}

let create ~ack ~log =
  {
    ack_api = ack;
    log;
    in_flight = Hashtbl.create 16;
    held = [];
    failures = Hashtbl.create 4;
    delivered = Hashtbl.create 8;
    answers = Recent.create recent_limit;
    answered = Recent.create recent_limit;
    retry_now = Eio.Condition.create ();
    retry_asked = false;
  }

let ack t ids =
  if ids <> [] then begin
    t.ack_api ids;
    List.iter (Hashtbl.remove t.in_flight) ids
  end

let hold t id = if not (List.mem id t.held) then t.held <- id :: t.held

let start t (n : Notification.t) =
  if Hashtbl.mem t.in_flight n.id || Hashtbl.mem t.delivered n.id then false
  else begin
    Hashtbl.replace t.in_flight n.id n;
    true
  end

let all_tracked t l = List.for_all (fun (n : Notification.t) -> Hashtbl.mem t.in_flight n.id || Hashtbl.mem t.delivered n.id) l

let take_held t =
  let ids = List.rev t.held in
  t.held <- [];
  List.filter_map (Hashtbl.find_opt t.in_flight) ids

let wake_retry t =
  t.retry_asked <- true;
  Eio.Condition.broadcast t.retry_now

let await_retry t ~clock ~every =
  if not t.retry_asked then ignore (Eio.Time.with_timeout clock every (fun () -> Ok (Eio.Condition.await_no_mutex t.retry_now)));
  t.retry_asked <- false

let note_delivered t id task = Hashtbl.replace t.delivered id task

let settle_delivered t task ~ended =
  let ids = Hashtbl.fold (fun id task' acc -> if Id.equal task task' then id :: acc else acc) t.delivered [] in
  List.iter (Hashtbl.remove t.delivered) ids;
  if ended then ack t ids

(* A notification id is <commit>-<index>: the events of one revision share
   the commit. *)
let commit_of id = match String.rindex_opt id '-' with Some i -> String.sub id 0 i | None -> id

let note_answer t (n : Notification.t) task = Recent.add t.answers (commit_of n.id, task)
let is_answer t (n : Notification.t) task = Recent.mem t.answers (commit_of n.id, task)
let note_answered t task author = Recent.add t.answered (task, author)

let answered t task author = Recent.mem t.answered (task, author)

let remembered t = (Recent.length t.answers, Recent.length t.answered)

let take_answered t task author =
  if Recent.mem t.answered (task, author) then begin
    Recent.remove t.answered (task, author);
    true
  end
  else false

let guarded t ~fatal handle (n : Notification.t) =
  try
    handle n;
    Hashtbl.remove t.failures n.id
  with
  | e when fatal e -> raise e
  | Eio.Cancel.Cancelled _ as e -> raise e
  | e ->
      let k = 1 + Option.value (Hashtbl.find_opt t.failures n.id) ~default:0 in
      t.log (Printf.sprintf "notification %s (%s): %s (failure %d)" n.id n.kind (Printexc.to_string e) k);
      if k >= 3 then begin
        Hashtbl.remove t.failures n.id;
        t.log (Printf.sprintf "notification %s: given up, acknowledged" n.id);
        ack t [ n.id ]
      end
      else begin
        Hashtbl.replace t.failures n.id k;
        hold t n.id
      end
