(* Questions (SPEC §5.1): how posting an entry changes a task's [waiting]
   state. Pure; the store applies it in the same commit as the entry.

   A question opens a discussion, which stays open until it is closed:
   replies pass the turn between the asker and those it waits on, and a
   follow-up question from them is one more reply, not a new question. At
   most one question is open on a task. *)

(* A reply that is one of the question's choices (case and surrounding
   blanks aside). *)
let choice (w : Task.waiting) body =
  let norm s = String.lowercase_ascii (String.trim s) in
  List.find_opt (fun c -> norm c = norm body) w.choices

let is_choice w body = Option.is_some (choice w body)

(* Whom a new question by [e.author] waits on: the principals it mentions;
   otherwise those who answer for the author, when it is an agent
   ([answerers]: its sponsor, or, when its sponsor cannot answer in the
   project, its admins); otherwise the task's owner. *)
let addressees ~answerers (t : Task.t) (e : Entry.t) =
  let mentioned = Handle.Set.remove e.author (Entry.mentions e.body) in
  if not (Handle.Set.is_empty mentioned) then mentioned
  else
    let a = Handle.Set.remove e.author (answerers e.author) in
    if not (Handle.Set.is_empty a) then a
    else if Handle.equal t.owner e.author then Handle.Set.empty
    else Handle.Set.singleton t.owner

let ask ~answerers t (e : Entry.t) =
  let on = addressees ~answerers t e in
  if Handle.Set.is_empty on then Error (`Bad "a question needs someone to answer it: mention them (@handle)")
  else Ok (Some { Task.on; by = e.author; since = e.at; turn = On; choices = e.choices })

(** The task's [waiting] state after [e] is posted on it ([closed]: the task
    is done or cancelled, which closes its question).

    - No open question: a [question] opens one, waiting on {!addressees}.
    - An open question:
      - an entry that [resolves] closes it, if its author asked it, is one
        of those it waits on, or owns the task;
      - a [question] by the asker replaces it (the discussion goes on,
        with the new question and choices);
      - a [message] or [question] by one of those it waits on passes the
        turn to the asker, or closes it if it is one of the choices;
      - a [message] by the asker passes the turn back to them;
      - a [question] by anyone else is refused: one question at a time;
      - anything else leaves it as it is. *)
let waiting_after ?(sponsor = fun _ -> None) ?answerers ?(closed = false) (t : Task.t) (e : Entry.t) :
    (Task.waiting option, [ `Bad of string | `Question_open of Handle.t ]) result =
  let answerers = match answerers with Some f -> f | None -> fun h -> Handle.Set.of_list (Option.to_list (sponsor h)) in
  let current = if closed then None else t.waiting in
  match current with
  | None ->
      if e.resolves then Error (`Bad "there is no open question to close")
      else if e.kind = Entry.Question then ask ~answerers t e
      else (* A closed task's stale question stays as it was. *)
        Ok t.waiting
  | Some w ->
      let asker = Handle.equal e.author w.by and asked = Handle.Set.mem e.author w.on in
      if e.resolves then
        if asker || asked || Handle.equal e.author t.owner then Ok None
        else Error (`Bad "only the asker, those it waits on, or the task's owner can close its question")
      else (
        match e.kind with
        | Entry.Question when asker -> ask ~answerers t e
        | (Entry.Message | Entry.Question) when asked ->
            if e.kind = Entry.Message && is_choice w e.body then Ok None else Ok (Some { w with turn = By })
        | Entry.Message when asker -> Ok (Some { w with turn = On })
        | Entry.Question -> Error (`Question_open w.by)
        | _ -> Ok (Some w))
