(** Questions (SPEC §5.1): how posting an entry changes a task's [waiting]
    state. Pure; the store applies it in the same commit as the entry.

    A question opens a discussion, which stays open until it is closed:
    replies pass the turn between the asker and those it waits on, and a
    follow-up question from them is one more reply, not a new question. At
    most one question is open on a task.

    A task's question is open exactly when its [waiting] is there, whatever
    its status (dncsnw0y): whoever asks whether one is open asks that alone.
    The other half is {!Op}'s: a task that ends has its question closed, so
    one that is there on a done task was asked since, and waits for its
    answer as any. *)

(** The choice of the open question [w] that a reply's [body] is (case and
    surrounding blanks aside), if any. *)
val choice : Task.waiting -> string -> string option

(** The task's [waiting] state after [e] is posted on it, whatever its
    status.

    - No open question: a [question] opens one, waiting on the principals
      it mentions; otherwise on those who answer for its author when it is
      an agent ([answerers]: its sponsor, or its project's admins when the
      sponsor cannot answer there); otherwise on the
      task's owner. Never on its author.
    - An open question:
      - an entry that [resolves] closes it, if its author asked it, is one
        of those it waits on, or owns the task;
      - a [question] by the asker replaces it (the discussion goes on, with
        the new question and choices);
      - a [message] or [question] by one of those it waits on passes the
        turn to the asker, or closes it if it is one of the choices;
      - a [message] by the asker passes the turn back to them;
      - a [question] by anyone else is refused: one question at a time;
      - anything else leaves it as it is.

    [key]: [e]'s key in the task's log, which a question it opens (or
    replaces) is known by ({!Task.waiting.entry}); replies keep the
    question's. *)
val waiting_after :
  answerers:(Handle.t -> Handle.Set.t) ->
  key:Entry.Key.t ->
  Task.t ->
  Entry.t ->
  (Task.waiting option, [ `Bad of string | `Question_open of Handle.t ]) result
