(** The agent host's own state of a task (g028244k's model, SPEC §3.1
    [hosted]): what cannot be observed again, as one typed value. It sits
    beside the [host.] fields until the model's step 5 removes them; until
    a consumer moves to it (step 3), nothing writes it.

    Every rule of the stored form is the types': a head is a full object
    id, a round at least 1, a kind a word, a text one non-blank line, a
    slot's [compared] at most its [turn]. So however a value is made, it
    prints into a table that reads back ({!of_flat} parses strings into
    these types). What depends on the task, its round, is invariant I11
    ({!check}). *)

(** A full git object id ({!Object_id.is_valid}). *)
type head = private string

val head_of_string : string -> (head, string) result
val head_to_string : head -> string

(** A review round: at least 1. *)
type round = private int

val round_of_int : int -> (round, string) result

(** A kind: a word of [a-z0-9_-], 1 to 64 long. *)
type kind = private string

val kind_of_string : string -> (kind, string) result

(** One non-blank line of UTF-8. *)
type line = private string

val line_of_string : string -> (line, string) result

(** A decision that ends the host's attempts on the work: the host's own
    ([Ours]: the bundle does not verify, other refs, not a fast-forward),
    the repository's ([Repositorys]: the forge's "!" status line), or a
    person's ([Given_up]). *)
type refusal =
  | Ours of line
  | Repositorys of line
  | Given_up of Handle.t
  | Lost
      (** the work recorded at a head found in none of the mirror, the
          forge (nor merged there) and its slot's volume (L1, 80f2dfbq's
          seed 659808004): lost, said once; a lift takes it back. Always
          with its [head] (L6): the stored form without one is refused,
          and so is the host's edge into it. *)

(** Where the task's work is, as of its slot's last comparison (model
    1.2): settled cases only. *)
type work =
  | Unknown  (** nothing known: acted on only with evidence *)
  | Nothing_to_push of { tip : head option }  (** no commits over the base at [tip]; [None]: no such branch *)
  | Waiting of { head : head; round : round option; since : Timestamp.t }
      (** exported into the mirror at [head], the push not done yet *)
  | At_forge of { head : head; round : round option }  (** this host pushed [head], for review [round] *)
  | Refused of { head : head option; refusal : refusal }

(** The host's verdict on a pushed round's pull request. *)
type pr_verdict = Wrong_branch | Moved | Conflict

(** The occupants a status read found: the tasks with commits ahead in
    the volume, and the slot's turn [at] which they were read. *)
type occupants = { at : int; tasks : Id.Set.t }

(** A root's work sandbox's mark (model 1.2): [turn] counts the turns
    started in it, [compared] the last turn a comparison covered ([None]:
    none since the mark was made, by a turn or by occupants recorded on no
    mark), [occupants] the last recorded ([None]: never). Dirty while
    [compared] is [None] or below [turn]. Private, its rules kept by
    construction: [0 <= compared <= occupants.at <= turn] (a comparison
    records the occupants at its turn, so a clean mark's are at its turn:
    exact while clean, under A4), and [Being_collected] only on a clean
    mark. [Being_reset]: a person's reset under way, on a mark dirty or
    clean, the rest kept as it was. *)
type phase = Open | Being_collected | Being_reset

type slot = private { turn : int; compared : int option; phase : phase; occupants : occupants option }

(** A mark from its parts, its rules checked. Not collecting. *)
val slot_of_ints : turn:int -> compared:int option -> occupants:occupants option -> (slot, string) result

(** The mark, its volume being collected: [Some] on a clean mark only. *)
val slot_collecting : slot -> slot option

val dirty : slot -> bool

(** Equal marks (the occupants as sets: never compare marks with [=]). *)
val slot_equal : slot -> slot -> bool

(** Its volume being collected (model 2.3): set on a clean mark only, and
    no turn starts while it stands. *)
val collecting : slot -> bool

(** A reset of its volume under way (model 2.3): no turn starts and no
    comparison is written while it stands. *)
val resetting : slot -> bool

(** A said-once mark: what was said, on the thing it is about. *)
module Told : sig
  (** What became of a pull request at the head this host pushed
      (80f2dfbq, B4b): merged by hand, closed, its head moved off the work
      pushed, or not mergeable. A closed set: any other word is refused. *)
  type pr_kind = Merged | Closed | Moved | Conflict

  val pr_kind_to_string : pr_kind -> string

  (** A sandbox's state said once on entering it, taken back when it leaves
      it (80f2dfbq, B4c-2): a closed set; any other word is refused. *)
  type sandbox_state = Refused | Failed | Unreadable | Conflict

  val sandbox_state_to_string : sandbox_state -> string

  (** A sandbox problem's key (its record's, or the host's own, e.g.
      [egress-refused:example.com:443]): text partly the sandbox's, so
      bounded: non-blank, at most {!problem_max} bytes of UTF-8, no
      control character (newlines included). *)
  type problem = private string

  val problem_of_string : string -> (problem, string) result
  val problem_max : int

  (** At most this many [Sandbox_problem] marks on a task: an [Add_told]
      past it is refused (80f2dfbq, B4c-2). *)
  val problems_max : int

  (** At most this many [Stray] marks on a root: an [Add_told] past it is
      refused (kx0m7ttm, S2); the volume's other strays are told as
      [Strays_more]. *)
  val strays_max : int

  type key =
    | Pushed of head
    | Push_waiting of head
    | Pr_failed of head
    | Branch_moved of head
        (** the task's branch at the forge moved by another, to that head.
            Once the agent has taken that head in, it is the work's own, and
            says nothing of the branch being gone: hence its own mark
            (71mfyedm). One of its kind. *)
    | Branch_gone of head  (** the task's branch gone from the forge, its work at that head *)
    | Earlier_work of head
        (** what became of the task's earlier work at that head, told to
            its agent at a start: the session that has it in its history
            was told. A new session is told whatever this says; it spares
            only a session resumed with its history (80f2dfbq, B4b;
            coalesce-e8's point 2 on c5efb575). One of its kind. *)
    | Start_held of kind  (** by its reason's kind *)
    | Lost of head option  (** a dirty slot's volume gone outside the host *)
    | Unsettled_member of head option  (** another owner's member, unsettled in a sandbox *)
    | Sandbox of sandbox_state  (** a sandbox's state said: refused, failed, unreadable, conflict *)
    | Push_awaited of round  (** a review round's push awaited: a visitor's key *)
    | Visit_given_up of round  (** a review or answer given up, by round: a visitor's key *)
    | Work_lost of head  (** the task's work at that head found nowhere (L1): refused, lost *)
    | Pr_outcome of head * pr_kind
        (** what became of the pull request at the head this host pushed
            (80f2dfbq, B4); "pr_outcome:<head>:<kind>". [Merged] and
            [Closed] once per head; [Moved] and [Conflict] once per round
            pushed (pruned when the round recorded changes, B4b). *)
    | Rewritten_under of head
        (** the branch rewritten under the head waiting in the mirror (F2:
            not exported over it; B4); taken back once it is pushed or
            contained again *)
    | Stray of Id.t
        (** on a slot's root: its volume holds a branch of that task, with
            commits over the base and no copy, outside the task's pin (or,
            unpinned, outside the one volume it is a member of): a stray
            (kx0m7ttm, S2). It keeps the volume; said once by the root's
            host, whoever owns the task, one note per stray, taken back on
            a read that shows the branch gone or a copy; "stray:<task>". At
            most {!strays_max} (16) [Stray] marks on a root: a volume with
            16 strays or fewer has one each; with more, 15 [Stray] marks
            and one [Strays_more] for the rest. *)
    | Strays_more
        (** on a slot's root: its volume holds more than {!strays_max}
            strays, the 16th and beyond told by this one mark (S2), its
            note saying how to list them (an attach's [git branch]); taken
            back once they are back to 16 or fewer; "strays_more" *)
    | Sandbox_problem of problem
        (** a sandbox problem said on the task as it appeared, taken back
            (Remove_told) as it cleared; "sandbox_problem:<key>", the key
            after the first colon (80f2dfbq, B4c-2). At most
            {!problems_max} on a task. *)

  val compare_key : key -> key -> int

  (** "pushed:<head>", "start_held:<kind>", "lost", "push_awaited:3", …:
      the stored form. A kind is a word of [a-z0-9_-], 1 to 64 long. *)
  val key_to_string : key -> string

  val key_of_string : string -> (key, string) result

  (** The keys a visitor's host may add (model 1.7). *)
  val visitor_key : key -> bool

  (** The round a key is about, if any. *)
  val round : key -> round option

  type t

  val empty : t
  val is_empty : t -> bool
  val mem : key -> t -> bool
  val add : key -> t -> t
  val elements : t -> key list
  val of_list : key list -> t
end

module Round_map : Map.S with type key = round

(** Private: made from {!empty} with the setters below. *)
type t = private {
  work : work;
  slot : slot option;  (** on a root only: its sandbox's mark; [None]: never compared *)
  verdicts : pr_verdict Round_map.t;  (** by round *)
  session : line option;  (** the agent's session, to resume *)
  pin : Id.t option;  (** the root whose sandbox holds the work *)
  told : Told.t;
}

val empty : t
val with_work : work -> t -> t
val with_slot : slot option -> t -> t
val with_verdict : round -> pr_verdict -> t -> t
val with_verdicts : pr_verdict Round_map.t -> t -> t
val with_session : line option -> t -> t
val with_pin : Id.t option -> t -> t
val with_told : Told.t -> t -> t
val is_empty : t -> bool
val equal : t -> t -> bool

(** {1 The stored form}

    A flat record of strings and integers, the [[hosted]] table of a task
    file (SPEC §7): what {!to_flat} gives and {!of_flat} reads back. *)

type flat = {
  f_work : string;  (** unknown, nothing_to_push, waiting, at_forge, refused *)
  f_head : string option;  (** waiting, at_forge, refused; nothing_to_push's tip *)
  f_round : int option;  (** waiting, at_forge *)
  f_since : Timestamp.t option;  (** waiting *)
  f_refusal : string option;  (** refused: ours, repository, given_up *)
  f_refusal_text : string option;  (** ours, repository: why *)
  f_given_up_by : Handle.t option;  (** given_up: by whom *)
  f_turn : int option;
  f_compared : int option;  (** only with [f_turn]; absent beside it: never compared *)
  f_collecting : bool;  (** only with the slot, clean *)
  f_resetting : bool;  (** only with the slot; never with [f_collecting] *)
  f_occupants : Id.t list option;  (** only with the slot; absent: never recorded, [[]]: recorded empty *)
  f_occupants_at : int option;  (** with [f_occupants] *)
  f_session : string option;
  f_pin : Id.t option;
  f_verdicts : string list;  (** "<round>:<verdict>", verdict wrong_branch, moved, conflict *)
  f_told : string list;  (** {!Told.key_to_string}, sorted *)
}

val to_flat : t -> flat

(** A value, or what is wrong with the record (one message). *)
val of_flat : flat -> (t, string) result

val pr_verdict_to_string : pr_verdict -> string
val pr_verdict_of_string : string -> (pr_verdict, string) result

(** {1 Invariant I11}

    What depends on the task: every round the value names (a waiting or
    pushed round, a verdict's, a told key's) is at most the task's round.
    [Error reason] names the first one past it. *)
val check : round:int -> t -> (unit, string) result

(** {1 Updates (model 1.7)}

    The host's typed writes, applied by [Op.Host] in order, all or none. *)

type update =
  | Set_work of { expected : work; next : work }
      (** a compare-and-set: refused as stale if the work is no longer
          [expected], and refused if [expected -> next] is not a host's
          edge ({!host_edge}) *)
  | Turn of { expected : int option }
      (** a turn about to start in the root's sandbox: [expected] is the
          slot's turn as read ([None]: no mark yet), stale otherwise, and
          stale while the slot is being collected *)
  | Occupants of { turn : int; occupants : Id.Set.t }
      (** the tasks with commits ahead in the volume, as a status read saw
          them with no turn running, recorded at [turn] whether or not the
          slot is then marked clean (model 1.2): stale if a turn started
          since [turn], or while the slot is being collected; on no mark,
          [turn = 0] makes a mark never compared (dirty). It carries a set:
          compare such updates with [Id.Set.equal], never [=]. *)
  | Compared of { turn : int }
      (** a comparison that covered [turn]: stale if a turn started since,
          or while the slot is being collected; refused unless the
          occupants were recorded at [turn] ([Occupants] first, in the same
          batch), on no mark too *)
  | Collecting of { turn : int }
      (** the volume's collection begun: stale unless the mark is clean at
          [turn]; written again by any slot host to finish it. While it
          stands, [Turn] and [Compared] are stale. *)
  | Resetting of { turn : int }
      (** a person's reset begun (coalesce agent reset): stale unless the
          mark is at [turn], dirty or clean; the rest of the mark kept as
          it is. While it stands, [Turn], [Occupants], [Compared] and
          [Collecting] are stale. Ended by [Collected] (the destroy done)
          or [Not_collected] (given up: the mark exactly as it was). *)
  | Collected of { turn : int }
      (** the volume destroyed, known done: its strays' marks ([Stray],
          [Strays_more]) dropped with it (a collection never runs with a
          stray, so in practice after a reset), the mark kept, its turn moved
          on to [turn + 1], clean with no occupants, so that the next turn
          goes on from it, no turn number is reused for a root, and every
          write read before (at [turn]) is stale after it. Stale unless
          collecting or resetting at [turn]. *)
  | Not_collected of { turn : int }
      (** the collection given up (its re-read found a hold), or a reset:
          the mark as it was at [turn] (clean after a collection; dirty or
          clean, its occupants kept, after a reset). Stale unless
          collecting or resetting at [turn]. *)
  | Add_told of Told.key
  | Remove_told of Told.key
      (** a condition's mark taken back when it ended (a start no longer
          held, a sandbox recovered), so that it is said again if it comes
          back; the marks tied to a head or a round go by themselves
          (pruned at a change of work) *)
  | Set_session of line option
  | Set_pin of { expected : Id.t option; next : Id.t option }  (** a compare-and-set: stale unless the pin is [expected] *)
  | Set_verdict of round * pr_verdict

(** The marks' protocol (80f2dfbq, 7b; Ilias's d of 860ef7ac): what an
    agent host says it writes, on its lease and on every host-marked
    request. Not the build's version.
    - 1 (7b1a): the header exists; the typed value is written only under
      the host's [shadow] setting, which production never set.
    - 2 (B1a): the typed value always written, and from B1b the typed
      collector the authority on a work volume. *)
val marks_version : int

(** The server's minimum: a host below it is refused (409 host_too_old)
    at its lease and at every host-marked request. 2 since B1a (80f2dfbq;
    0 before): a host from before the typed value is always written is
    refused. Kept with no switch (no host was live): a later change of
    the stored host state, with hosts live, raises it to refuse an old
    host. *)
val min_host_marks : int

(** Its name, for messages and the rights' refusals. *)
val update_name : update -> string

(** A task with export work (done, or in review): what a comparison
    exports. The one predicate for both the host's edge into [Unknown]
    and the comparison's reading of a member (model 1.4, 2.2). *)
val export_work : Eff.t -> bool

(** The edges a host may fire (model 2.2): from any case but a person's
    give-up, to a settled case of the host's own (nothing to push,
    waiting, at the forge, refused by itself or the repository); and, on
    a task without export work ([export_work] false: open or cancelled),
    from any other case to [Unknown], when its branch left the head its
    value names. Into [Given_up] only a person's operation goes. *)
val host_edge : export_work:bool -> work -> work -> bool

(** One update on a value, for a task at review [round]. A [Set_work]
    that changes the work prunes the told marks about another head
    (pushed, push waiting, pull request failed, forge outcome, pull
    request outcome, rewritten under) and the visitor's marks of earlier
    rounds; one that changes the round the work records (a resubmission
    recorded) also prunes a pull request's [moved] and [conflict], said
    once per round pushed (80f2dfbq, B4b). *)
val update : round:int -> export_work:bool -> t -> update -> (t, [ `Stale of string | `Refused of string ]) result

(** What an owner change leaves (model 2.2): the work unknown; the
    session, verdicts and told marks dropped, the previous owner's; the
    pin and the slot kept, which say where the work is, and the strays
    told on it as a root ([Stray], [Strays_more]: its volume's, kx0m7ttm
    S2). *)
val owner_changed : t -> t

(** O15, a person's give-up: the work refused as given up by [by], at the
    head it was at (from any case; already given up: unchanged). *)
val given_up : by:Handle.t -> t -> t

(** O16, a person's lift of a refusal: back to [Unknown] (the host
    compares again, with evidence). [None]: the work is not refused. *)
val lifted : t -> t option
