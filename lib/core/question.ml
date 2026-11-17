(* Questions (SPEC §5.1): how posting an entry changes a task's [waiting]
   state. Pure; the store applies it in the same commit as the entry. *)

(** The task's [waiting] state after [e] is posted on it. A [question] waits
    on the principals it mentions; otherwise on the author's sponsor, when
    the author is an agent ([sponsor]); otherwise on the task's owner. A
    [message] or [question] by a principal the task waits on answers the
    open question (a question replaces it). Other entries change nothing. *)
let waiting_after ?(sponsor = fun _ -> None) (t : Task.t) (e : Entry.t) : (Task.waiting option, string) result =
  let answered =
    match (t.waiting, e.kind) with
    | Some w, (Entry.Message | Entry.Question) when Handle.Set.mem e.author w.on -> None
    | w, _ -> w
  in
  match e.kind with
  | Entry.Question ->
      let on =
        let mentioned = Handle.Set.remove e.author (Entry.mentions e.body) in
        if not (Handle.Set.is_empty mentioned) then mentioned
        else
          match sponsor e.author with
          | Some s when not (Handle.equal s e.author) -> Handle.Set.singleton s
          | _ ->
              if Handle.equal t.owner e.author then Handle.Set.empty else Handle.Set.singleton t.owner
      in
      if Handle.Set.is_empty on then
        Error "a question needs someone to answer it: mention them (@handle)"
      else Ok (Some { Task.on; by = e.author; since = e.at })
  | Entry.Message -> Ok answered
  | Entry.Note | Entry.Decision | Entry.Handoff -> Ok t.waiting
