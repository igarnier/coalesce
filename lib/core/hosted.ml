let ( let* ) = Result.bind

type head = string

let head_of_string s = if Object_id.is_valid s then Ok s else Error (Printf.sprintf "%S is not a full object id" s)
let head_to_string h = h

type round = int

let round_of_int n = if n >= 1 then Ok n else Error (Printf.sprintf "round %d: at least 1" n)

(* A round written as digits, canonically (no sign, no leading zero). *)
let round_of_digits s =
  match int_of_string_opt s with
  | Some n when n >= 1 && string_of_int n = s -> Ok n
  | _ -> Error (Printf.sprintf "%S: a round of at least 1 is required" s)

type kind = string

let kind_of_string s =
  let n = String.length s in
  if n >= 1 && n <= 64 && String.for_all (function 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true | _ -> false) s then Ok s
  else Error (Printf.sprintf "%S: a kind of [a-z0-9_-], 1 to 64 long, is required" s)

type line = string

let line_of_string s =
  if Text.is_blank s || (not (Text.is_single_line s)) || not (Text.is_valid_utf8 s) then
    Error "must be one non-blank line of UTF-8"
  else Ok s

type refusal = Ours of line | Repositorys of line | Given_up of Handle.t | Lost

type work =
  | Unknown
  | Nothing_to_push of { tip : head option }
  | Waiting of { head : head; round : round option; since : Timestamp.t }
  | At_forge of { head : head; round : round option }
  | Refused of { head : head option; refusal : refusal }

type pr_verdict = Wrong_branch | Moved | Conflict
type occupants = { at : int; tasks : Id.Set.t }
type phase = Open | Being_collected | Being_reset
type slot = { turn : int; compared : int option; phase : phase; occupants : occupants option }

let dirty s = match s.compared with None -> true | Some c -> s.turn > c

(* The mark's rules (R1 of coalesce-61's review of 7586056): a comparison
   at c recorded the occupants at c, so occupants are recorded at or after
   it; a clean mark's are at its turn, so that S1's "exact while clean"
   (A4) is kept by the type, not by its writers. *)
let slot_check s =
  let fail fmt = Printf.ksprintf (fun e -> Error e) fmt in
  if s.turn < 0 then fail "turn %d must be natural" s.turn
  else
    match (s.compared, s.occupants) with
    | Some c, _ when c < 0 || s.turn < c -> fail "compared %d must be natural and at most turn %d" c s.turn
    | _, Some { at; _ } when at < 0 || s.turn < at -> fail "occupants_at %d must be natural and at most turn %d" at s.turn
    | Some c, None -> fail "compared %d needs the occupants recorded at it" c
    | Some c, Some { at; _ } when at < c -> fail "compared %d needs the occupants recorded at it, not at %d" c at
    | _ when s.phase = Being_collected && dirty s -> fail "collecting needs a clean mark"
    | _ -> Ok s

let slot_of_ints ~turn ~compared ~occupants = slot_check { turn; compared; phase = Open; occupants }
let slot_collecting s = if not (dirty s) then Some { s with phase = Being_collected } else None
let slot_resetting s = { s with phase = Being_reset }
let collecting s = s.phase = Being_collected
let resetting s = s.phase = Being_reset

(* While a collection or a reset stands: no turn, no comparison. *)
let settling_stale s = match s.phase with Open -> None | Being_collected -> Some "the slot is being collected" | Being_reset -> Some "the slot is being reset"

module Told = struct
  (* What became of a pull request (80f2dfbq, B4b; coalesce-e8 on cf47207):
     a closed set, so that the prune and its readers match constructors. *)
  type pr_kind = Merged | Closed | Moved | Conflict

  let pr_kind_to_string = function Merged -> "merged" | Closed -> "closed" | Moved -> "moved" | Conflict -> "conflict"

  let pr_kind_of_string = function
    | "merged" -> Ok Merged
    | "closed" -> Ok Closed
    | "moved" -> Ok Moved
    | "conflict" -> Ok Conflict
    | s -> Error (Printf.sprintf "%S is not a pull request's outcome (merged, closed, moved, conflict)" s)

  (* A sandbox's state said once on entering it (80f2dfbq, B4c-2;
     coalesce-e8 on 632bdbb): a closed set, as pr_kind. *)
  type sandbox_state = Refused | Failed | Unreadable | Conflict

  let sandbox_state_to_string = function Refused -> "refused" | Failed -> "failed" | Unreadable -> "unreadable" | Conflict -> "conflict"

  let sandbox_state_of_string = function
    | "refused" -> Ok Refused
    | "failed" -> Ok Failed
    | "unreadable" -> Ok Unreadable
    | "conflict" -> Ok Conflict
    | s -> Error (Printf.sprintf "%S is not a sandbox state said (refused, failed, unreadable, conflict)" s)

  (* A sandbox problem's key, as its record (or the host) names it: text
     partly the sandbox's (an egress host is whatever the agent asked for),
     so bounded by the type (coalesce-e8's condition 1 on f3051c6d). *)
  type problem = string

  let problem_max = 256

  let problem_of_string s =
    if Text.is_blank s then Error "a sandbox problem's key: blank"
    else if String.length s > problem_max then Error (Printf.sprintf "a sandbox problem's key: over %d bytes" problem_max)
    else if not (Text.is_valid_utf8 s) then Error "a sandbox problem's key: not UTF-8"
    else if String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f) s then Error "a sandbox problem's key: a control character"
    else Ok s

  let problems_max = 16
  let strays_max = 16

  type key =
    | Pushed of head
    | Push_waiting of head
    | Pr_failed of head
    | Branch_moved of head
    | Branch_gone of head
    | Earlier_work of head
    | Start_held of kind
    | Lost of head option
    | Unsettled_member of head option
    | Sandbox of sandbox_state
    | Push_awaited of round
    | Visit_given_up of round
    | Work_lost of head
    | Pr_outcome of head * pr_kind
    | Rewritten_under of head
    | Stray of Id.t
    | Strays_more
    | Sandbox_problem of problem

  let compare_key = Stdlib.compare

  let key_to_string = function
    | Pushed h -> "pushed:" ^ h
    | Push_waiting h -> "push_waiting:" ^ h
    | Pr_failed h -> "pr_failed:" ^ h
    | Branch_moved h -> "branch_moved:" ^ h
    | Branch_gone h -> "branch_gone:" ^ h
    | Earlier_work h -> "earlier_work:" ^ h
    | Start_held k -> "start_held:" ^ k
    | Lost None -> "lost"
    | Lost (Some h) -> "lost:" ^ h
    | Unsettled_member None -> "unsettled_member"
    | Unsettled_member (Some h) -> "unsettled_member:" ^ h
    | Sandbox s -> "sandbox:" ^ sandbox_state_to_string s
    | Push_awaited n -> "push_awaited:" ^ string_of_int n
    | Visit_given_up n -> "visit_given_up:" ^ string_of_int n
    | Work_lost h -> "work_lost:" ^ h
    | Pr_outcome (h, k) -> "pr_outcome:" ^ h ^ ":" ^ pr_kind_to_string k
    | Rewritten_under h -> "rewritten_under:" ^ h
    | Stray t -> "stray:" ^ Id.to_string t
    | Strays_more -> "strays_more"
    | Sandbox_problem p -> "sandbox_problem:" ^ p

  let key_of_string s =
    let name, arg =
      match String.index_opt s ':' with
      | None -> (s, None)
      | Some i -> (String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1)))
    in
    let need () = match arg with Some a -> Ok a | None -> Error (name ^ ": an argument is required") in
    let head k = let* a = need () in Result.map k (head_of_string a) in
    let head_opt k = match arg with None -> Ok (k None) | Some a -> Result.map (fun h -> k (Some h)) (head_of_string a) in
    let kind k = let* a = need () in Result.map k (kind_of_string a) in
    let round k = let* a = need () in Result.map k (round_of_digits a) in
    let r =
      match name with
      | "pushed" -> head (fun h -> Pushed h)
      | "push_waiting" -> head (fun h -> Push_waiting h)
      | "pr_failed" -> head (fun h -> Pr_failed h)
      | "branch_moved" -> head (fun h -> Branch_moved h)
      | "branch_gone" -> head (fun h -> Branch_gone h)
      | "earlier_work" -> head (fun h -> Earlier_work h)
      | "start_held" -> kind (fun k -> Start_held k)
      | "lost" -> head_opt (fun h -> Lost h)
      | "unsettled_member" -> head_opt (fun h -> Unsettled_member h)
      | "sandbox" -> let* a = need () in Result.map (fun s -> Sandbox s) (sandbox_state_of_string a)
      | "push_awaited" -> round (fun n -> Push_awaited n)
      | "visit_given_up" -> round (fun n -> Visit_given_up n)
      | "work_lost" -> head (fun h -> Work_lost h)
      | "rewritten_under" -> head (fun h -> Rewritten_under h)
      | "stray" -> let* a = need () in Result.map (fun t -> Stray t) (Id.of_string a)
      | "strays_more" -> ( match arg with None -> Ok Strays_more | Some _ -> Error "strays_more: no argument")
      | "sandbox_problem" -> let* a = need () in Result.map (fun p -> Sandbox_problem p) (problem_of_string a)
      | "pr_outcome" -> (
          let* a = need () in
          match String.index_opt a ':' with
          | None -> Error "pr_outcome: a head and a kind are required"
          | Some i ->
              let* h = head_of_string (String.sub a 0 i) in
              let* k = pr_kind_of_string (String.sub a (i + 1) (String.length a - i - 1)) in
              Ok (Pr_outcome (h, k)))
      | _ -> Error "not a told key"
    in
    Result.map_error (fun e -> Printf.sprintf "told key %S: %s" s e) r

  let visitor_key = function Push_awaited _ | Visit_given_up _ -> true | _ -> false
  let round = function Push_awaited n | Visit_given_up n -> Some n | _ -> None

  module S = Set.Make (struct
    type t = key

    let compare = compare_key
  end)

  type t = S.t

  let empty = S.empty
  let is_empty = S.is_empty
  let mem = S.mem
  let add = S.add
  let elements = S.elements
  let of_list = S.of_list
end

module Round_map = Map.Make (Int)

type t = {
  work : work;
  slot : slot option;
  verdicts : pr_verdict Round_map.t;
  session : line option;
  pin : Id.t option;
  told : Told.t;
}

let empty = { work = Unknown; slot = None; verdicts = Round_map.empty; session = None; pin = None; told = Told.empty }
let with_work work t = { t with work }
let with_slot slot t = { t with slot }
let with_verdict r v t = { t with verdicts = Round_map.add r v t.verdicts }
let with_verdicts verdicts t = { t with verdicts }
let with_session session t = { t with session }
let with_pin pin t = { t with pin }
let with_told told t = { t with told }

let slot_equal a b =
  a.turn = b.turn && a.compared = b.compared && a.phase = b.phase
  && Option.equal (fun x y -> x.at = y.at && Id.Set.equal x.tasks y.tasks) a.occupants b.occupants

let equal a b =
  a.work = b.work && Option.equal slot_equal a.slot b.slot
  && Round_map.equal ( = ) a.verdicts b.verdicts
  && a.session = b.session
  && Option.equal Id.equal a.pin b.pin
  && Told.S.equal a.told b.told

let is_empty t = equal t empty

let pr_verdict_to_string = function Wrong_branch -> "wrong_branch" | Moved -> "moved" | Conflict -> "conflict"

let pr_verdict_of_string = function
  | "wrong_branch" -> Ok Wrong_branch
  | "moved" -> Ok Moved
  | "conflict" -> Ok Conflict
  | s -> Error (Printf.sprintf "%S is not a pull request verdict" s)

type flat = {
  f_work : string;
  f_head : string option;
  f_round : int option;
  f_since : Timestamp.t option;
  f_refusal : string option;
  f_refusal_text : string option;
  f_given_up_by : Handle.t option;
  f_turn : int option;
  f_compared : int option;
  f_collecting : bool;
  f_resetting : bool;
  f_occupants : Id.t list option;
  f_occupants_at : int option;
  f_session : string option;
  f_pin : Id.t option;
  f_verdicts : string list;
  f_told : string list;
}

let to_flat t =
  let none =
    {
      f_work = "unknown";
      f_head = None;
      f_round = None;
      f_since = None;
      f_refusal = None;
      f_refusal_text = None;
      f_given_up_by = None;
      f_turn = None;
      f_compared = None;
      f_collecting = false;
      f_resetting = false;
      f_occupants = None;
      f_occupants_at = None;
      f_session = t.session;
      f_pin = t.pin;
      f_verdicts =
        List.map (fun (r, v) -> string_of_int r ^ ":" ^ pr_verdict_to_string v) (Round_map.bindings t.verdicts);
      f_told = List.map Told.key_to_string (Told.elements t.told);
    }
  in
  let f =
    match t.work with
    | Unknown -> none
    | Nothing_to_push { tip } -> { none with f_work = "nothing_to_push"; f_head = tip }
    | Waiting { head; round; since } ->
        { none with f_work = "waiting"; f_head = Some head; f_round = round; f_since = Some since }
    | At_forge { head; round } -> { none with f_work = "at_forge"; f_head = Some head; f_round = round }
    | Refused { head; refusal } -> (
        let f = { none with f_work = "refused"; f_head = head } in
        match refusal with
        | Ours why -> { f with f_refusal = Some "ours"; f_refusal_text = Some why }
        | Repositorys why -> { f with f_refusal = Some "repository"; f_refusal_text = Some why }
        | Given_up by -> { f with f_refusal = Some "given_up"; f_given_up_by = Some by }
        | Lost -> { f with f_refusal = Some "lost" })
  in
  match t.slot with
  | None -> f
  | Some { turn; compared; phase; occupants } ->
      {
        f with
        f_turn = Some turn;
        f_compared = compared;
        f_collecting = phase = Being_collected;
        f_resetting = phase = Being_reset;
        f_occupants = Option.map (fun o -> Id.Set.elements o.tasks) occupants;
        f_occupants_at = Option.map (fun o -> o.at) occupants;
      }

let of_flat f =
  let fail fmt = Printf.ksprintf (fun s -> Error s) fmt in
  let opt conv = function None -> Ok None | Some x -> Result.map Option.some (conv x) in
  let only what present = if present then fail "%s does not go with work = %S" what f.f_work else Ok () in
  let* head = opt head_of_string f.f_head in
  let* round = opt round_of_int f.f_round in
  let need_head () = match head with Some h -> Ok h | None -> fail "work = %S needs a head" f.f_work in
  let no_refusal () =
    let* () = only "refusal" (f.f_refusal <> None) in
    let* () = only "refusal_text" (f.f_refusal_text <> None) in
    only "given_up_by" (f.f_given_up_by <> None)
  in
  let* work =
    match f.f_work with
    | "unknown" ->
        let* () = only "head" (head <> None) in
        let* () = only "round" (round <> None) in
        let* () = only "since" (f.f_since <> None) in
        let* () = no_refusal () in
        Ok Unknown
    | "nothing_to_push" ->
        let* () = only "round" (round <> None) in
        let* () = only "since" (f.f_since <> None) in
        let* () = no_refusal () in
        Ok (Nothing_to_push { tip = head })
    | "waiting" ->
        let* head = need_head () in
        let* since = match f.f_since with Some s -> Ok s | None -> fail "work = \"waiting\" needs since" in
        let* () = no_refusal () in
        Ok (Waiting { head; round; since })
    | "at_forge" ->
        let* head = need_head () in
        let* () = only "since" (f.f_since <> None) in
        let* () = no_refusal () in
        Ok (At_forge { head; round })
    | "refused" ->
        let* () = only "round" (round <> None) in
        let* () = only "since" (f.f_since <> None) in
        let text () =
          match f.f_refusal_text with
          | Some s -> Result.map_error (fun e -> "refusal_text " ^ e) (line_of_string s)
          | None -> fail "refusal %S needs refusal_text" (Option.value ~default:"" f.f_refusal)
        in
        let* refusal =
          match f.f_refusal with
          | Some "ours" ->
              let* () = only "given_up_by" (f.f_given_up_by <> None) in
              Result.map (fun s -> Ours s) (text ())
          | Some "repository" ->
              let* () = only "given_up_by" (f.f_given_up_by <> None) in
              Result.map (fun s -> Repositorys s) (text ())
          | Some "given_up" -> (
              let* () = only "refusal_text" (f.f_refusal_text <> None) in
              match f.f_given_up_by with Some by -> Ok (Given_up by) | None -> fail "given_up needs given_up_by")
          | Some "lost" ->
              let* () = only "refusal_text" (f.f_refusal_text <> None) in
              let* () = only "given_up_by" (f.f_given_up_by <> None) in
              if head = None then fail "refusal \"lost\" needs a head" else Ok Lost
          | Some r -> fail "%S is not a refusal (ours, repository, given_up, lost)" r
          | None -> fail "work = \"refused\" needs a refusal"
        in
        Ok (Refused { head; refusal })
    | w -> fail "%S is not a work state (unknown, nothing_to_push, waiting, at_forge, refused)" w
  in
  let* slot =
    match f.f_turn with
    | _ when f.f_collecting && f.f_resetting -> fail "collecting and resetting together"
    | None when f.f_collecting -> fail "collecting needs a mark (turn)"
    | None when f.f_resetting -> fail "resetting needs a mark (turn)"
    | None when f.f_compared <> None -> fail "compared needs turn"
    | None when f.f_occupants <> None || f.f_occupants_at <> None -> fail "occupants need turn"
    | None -> Ok None
    | Some turn -> (
        let* occupants =
          match (f.f_occupants, f.f_occupants_at) with
          | None, None -> Ok None
          | Some l, Some at ->
              let tasks = Id.Set.of_list l in
              if Id.Set.cardinal tasks <> List.length l then fail "an occupant twice" else Ok (Some { at; tasks })
          | _ -> fail "occupants and occupants_at go together"
        in
        let* s = slot_of_ints ~turn ~compared:f.f_compared ~occupants in
        if f.f_resetting then Ok (Some (slot_resetting s))
        else if not f.f_collecting then Ok (Some s)
        else
          match slot_collecting s with
          | Some s -> Ok (Some s)
          | None ->
              fail "collecting needs a clean mark, not turn %d compared %s" turn
                (match f.f_compared with Some c -> string_of_int c | None -> "none"))
  in
  let* session = Result.map_error (fun e -> "session " ^ e) (opt line_of_string f.f_session) in
  let* verdicts =
    List.fold_left
      (fun acc s ->
        let* m = acc in
        match String.index_opt s ':' with
        | None -> fail "verdict %S is not <round>:<verdict>" s
        | Some i ->
            let* n = Result.map_error (fun e -> "verdict " ^ e) (round_of_digits (String.sub s 0 i)) in
            let* v = pr_verdict_of_string (String.sub s (i + 1) (String.length s - i - 1)) in
            if Round_map.mem n m then fail "two verdicts for round %d" n else Ok (Round_map.add n v m))
      (Ok Round_map.empty) f.f_verdicts
  in
  let* told =
    List.fold_left
      (fun acc s ->
        let* t = acc in
        let* k = Told.key_of_string s in
        if Told.mem k t then fail "told key %S twice" s else Ok (Told.add k t))
      (Ok Told.empty) f.f_told
  in
  Ok { work; slot; verdicts; session; pin = f.f_pin; told }

let rounds t =
  (match t.work with Waiting { round; _ } | At_forge { round; _ } -> Option.to_list round | _ -> [])
  @ List.map fst (Round_map.bindings t.verdicts)
  @ List.filter_map Told.round (Told.elements t.told)

let check ~round t =
  match List.find_opt (fun r -> r > round) (rounds t) with
  | Some r -> Error (Printf.sprintf "names round %d, past the task's round %d" r round)
  | None -> Ok ()

type update =
  | Set_work of { expected : work; next : work }
  | Turn of { expected : int option }
  | Occupants of { turn : int; occupants : Id.Set.t }
  | Compared of { turn : int }
  | Collecting of { turn : int }
  | Resetting of { turn : int }
  | Collected of { turn : int }
  | Not_collected of { turn : int }
  | Add_told of Told.key
  | Remove_told of Told.key
  | Set_session of line option
  | Set_pin of { expected : Id.t option; next : Id.t option }
  | Set_verdict of round * pr_verdict

let update_name = function
  | Set_work _ -> "set_work"
  | Turn _ -> "turn"
  | Occupants _ -> "occupants"
  | Compared _ -> "compared"
  | Collecting _ -> "collecting"
  | Resetting _ -> "resetting"
  | Collected _ -> "collected"
  | Not_collected _ -> "not_collected"
  | Add_told _ -> "add_told"
  | Remove_told _ -> "remove_told"
  | Set_session _ -> "set_session"
  | Set_pin _ -> "set_pin"
  | Set_verdict _ -> "set_verdict"

let work_name = function
  | Unknown -> "unknown"
  | Nothing_to_push _ -> "nothing_to_push"
  | Waiting _ -> "waiting"
  | At_forge _ -> "at_forge"
  | Refused { refusal = Given_up _; _ } -> "given_up"
  | Refused _ -> "refused"

let export_work : Eff.t -> bool = function Done | In_review -> true | Todo | In_progress | Cancelled -> false

let host_edge ~export_work from next =
  match (from, next) with
  | Refused { refusal = Given_up _; _ }, _ -> false
  (* Its own task without export work, whose branch left the head its
     value names (model 2.2, 2a): known again by its next comparison. *)
  | Unknown, Unknown -> false
  | _, Unknown -> not export_work
  | _, Refused { refusal = Given_up _; _ } -> false
  (* Lost names the head found nowhere: never without one (L6). *)
  | _, Refused { refusal = Lost; head = None } -> false
  | _, (Nothing_to_push _ | Waiting _ | At_forge _ | Refused { refusal = Ours _ | Repositorys _ | Lost; _ }) -> true

let work_head = function
  | Waiting { head; _ } | At_forge { head; _ } -> Some head
  | Nothing_to_push { tip } -> tip
  | Refused { head; _ } -> head
  | Unknown -> None

let work_round = function Waiting { round; _ } | At_forge { round; _ } -> round | Unknown | Nothing_to_push _ | Refused _ -> None

let prune ~round ~prev next told =
  let head = work_head next in
  let keep : Told.key -> bool = function
    (* A pull request's [moved] or [conflict]: said once per round pushed
       at the head (80f2dfbq, B4b; coalesce-e8's point 1 on c5efb575): a
       resubmission recording another round takes them back, so that its
       approval is told again. The follower acts on them only once the
       work records the task's current round (Owed.pushed), so this prune
       comes first. *)
    | Pr_outcome (_, (Moved | Conflict)) when work_round prev <> work_round next -> false
    | Pushed h | Push_waiting h | Pr_failed h | Branch_moved h | Branch_gone h | Work_lost h | Pr_outcome (h, _) | Rewritten_under h -> head = Some h
    | Push_awaited r | Visit_given_up r -> r >= round
    (* Bounded where they are added ([add_told]: one each), or by their
       kinds. *)
    | Earlier_work _ | Start_held _ | Lost _ | Unsettled_member _ | Sandbox _ | Stray _ | Strays_more | Sandbox_problem _ -> true
  in
  Told.S.filter keep told

(* The told set stays bounded (80f2dfbq, B4; coalesce-e8's point 1 on
   32b24088): head-keyed marks are pruned with the work's head ([prune]),
   round-keyed ones with the round; a mark whose head is not the work's
   (an earlier work's, a volume's lost head, another's unsettled tip,
   where another moved the branch) is one of its kind, the new one replacing the old. That is sound only
   if a task is never owed two of a kind at once: else they would replace
   each other and be said again at every pass. [Unsettled_member] is said
   only of a member, and a member is in one slot only, its pin's or its
   rule's (P3), so one slot says it (a branch of it in another volume is
   a stray, said on that volume's root: [Stray], kx0m7ttm's S2);
   [Earlier_work] is said of the one earlier work a start finds; [Lost]
   of the root's own slot; [Branch_moved] of the task's one branch, which
   is at one head at a time (moved back to an earlier one, said again). *)
let add_told k told =
  let one_of_a_kind : Told.key -> Told.key -> bool =
   fun a b ->
    match (a, b) with
    | Earlier_work _, Earlier_work _ | Lost _, Lost _ | Unsettled_member _, Unsettled_member _ | Branch_moved _, Branch_moved _ -> true
    | _ -> false
  in
  Told.S.add k (Told.S.filter (fun x -> not (one_of_a_kind k x)) told)

let update ~round ~export_work t u =
  let stale fmt = Printf.ksprintf (fun s -> Error (`Stale s)) fmt in
  let refused fmt = Printf.ksprintf (fun s -> Error (`Refused s)) fmt in
  match u with
  | Set_work { expected; next } ->
      if expected <> t.work then stale "the work is %s, not %s as read" (work_name t.work) (work_name expected)
      else if not (host_edge ~export_work expected next) then
        refused "%s -> %s is not a host's edge" (work_name expected) (work_name next)
      else if next = t.work then Ok t
      else Ok { t with work = next; told = prune ~round ~prev:t.work next t.told }
  | Turn { expected } -> (
      match (t.slot, expected) with
      (* No mark (never compared): a mark that says no
         comparison covered it. *)
      | None, None -> Ok { t with slot = Some { turn = 1; compared = None; phase = Open; occupants = None } }
      | Some s, _ when settling_stale s <> None -> stale "%s" (Option.get (settling_stale s))
      | Some s, Some n when s.turn = n -> Ok { t with slot = Some { s with turn = s.turn + 1 } }
      | None, Some n -> stale "no mark, not turn %d as read" n
      | Some s, _ -> stale "the slot is at turn %d" s.turn)
  (* The volume's branches with commits ahead, as a status read saw them
     with no turn running: recorded whether or not the slot is then marked
     clean (model 1.2). On no mark, a mark at turn 0 never compared: still
     dirty. *)
  | Occupants { turn; occupants = tasks } -> (
      match t.slot with
      | None when turn = 0 -> Ok { t with slot = Some { turn = 0; compared = None; phase = Open; occupants = Some { at = 0; tasks } } }
      | None -> stale "no mark, not turn %d as read" turn
      | Some s when settling_stale s <> None -> stale "%s" (Option.get (settling_stale s))
      | Some s when s.turn = turn -> Ok { t with slot = Some { s with occupants = Some { at = turn; tasks } } }
      | Some s -> stale "the slot is at turn %d, not %d" s.turn turn)
  (* A clean mark only with the occupants recorded at its turn (written
     first, in the same batch): what S1 reads of a clean mark. *)
  | Compared { turn } -> (
      match t.slot with
      | None when turn = 0 -> refused "compared on no mark: the occupants first, at turn 0"
      | None -> stale "no mark to compare"
      | Some s when settling_stale s <> None -> stale "%s" (Option.get (settling_stale s))
      | Some s when s.turn <> turn -> stale "the slot is at turn %d, not %d" s.turn turn
      | Some { occupants = Some { at; _ }; _ } when at = turn -> Ok { t with slot = Option.map (fun s -> { s with compared = Some turn }) t.slot }
      | Some { occupants = Some { at; _ }; _ } -> refused "compared at turn %d: the occupants were recorded at %d" turn at
      | Some { occupants = None; _ } -> refused "compared at turn %d: no occupants recorded" turn)
  (* The collection (model 2.3): begun on a clean mark at [turn] (again
     by any slot host, to finish it), ended by the destroy (no mark: no
     volume, a fresh slot at the next start) or given up (clean again). *)
  | Collecting { turn } -> (
      match t.slot with
      | Some s when resetting s -> stale "the slot is being reset"
      | Some s when s.turn = turn && s.compared = Some turn -> Ok { t with slot = slot_collecting s }
      | Some s -> stale "the slot is at turn %d%s, not clean at %d" s.turn (if dirty s then " (dirty)" else "") turn
      | None -> stale "no mark: never compared")
  | Collected { turn } -> (
      match t.slot with
      (* The mark kept, its turn moved on, clean with no occupants (no
         volume): the next turn goes on from it, so a turn number is never
         reused for a root, and every write read before the collection is
         stale after it, an Occupants or a Compared at [turn] straight
         after included (T1 and R1 of the reviews of c9861df, 3ba6271). *)
      (* Its strays go with the volume, in the same update (kx0m7ttm,
         S2; coalesce-e8 on 0c18105): no read of a volume that is gone
         would take them back, and a later stray of the same task in the
         next volume would never be said. A collection never runs with a
         stray (SH-4): in practice a reset's. *)
      | Some s when s.phase <> Open && s.turn = turn ->
          let n = turn + 1 in
          Ok
            {
              t with
              slot = Some { turn = n; compared = Some n; phase = Open; occupants = Some { at = n; tasks = Id.Set.empty } };
              told = Told.S.filter (function Told.Stray _ | Strays_more -> false | _ -> true) t.told;
            }
      | _ -> stale "the slot is not being collected or reset at turn %d" turn)
  (* A person's reset (model 2.3; 5b of 80f2dfbq): on a mark at [turn],
     dirty or clean, all else kept as it is, so that a reset given up
     leaves it exactly as it was. *)
  | Resetting { turn } -> (
      match t.slot with
      | Some s when s.turn = turn -> Ok { t with slot = Some (slot_resetting s) }
      | Some s -> stale "the slot is at turn %d, not %d" s.turn turn
      | None -> stale "no mark to reset")
  | Not_collected { turn } -> (
      match t.slot with
      | Some s when s.phase <> Open && s.turn = turn -> Ok { t with slot = Some { s with phase = Open } }
      | _ -> stale "the slot is not being collected or reset at turn %d" turn)
  (* At most [Told.problems_max] sandbox problems on a task (coalesce-e8's
     condition 2 on f3051c6d): the told set's bound for the one key a
     sandbox's own text can multiply. *)
  | Add_told (Told.Sandbox_problem _ as k)
    when (not (Told.S.mem k t.told))
         && List.length (List.filter (function Told.Sandbox_problem _ -> true | _ -> false) (Told.S.elements t.told)) >= Told.problems_max ->
      refused "at most %d sandbox problems are told on a task" Told.problems_max
  (* At most [Told.strays_max] strays told on a root (kx0m7ttm, S2): the
     told set's bound for a volume's strays; past it, [Strays_more]. *)
  | Add_told (Told.Stray _ as k)
    when (not (Told.S.mem k t.told))
         && List.length (List.filter (function Told.Stray _ -> true | _ -> false) (Told.S.elements t.told)) >= Told.strays_max ->
      refused "at most %d strays are told on a root" Told.strays_max
  | Add_told k -> Ok { t with told = add_told k t.told }
  | Remove_told k -> Ok { t with told = Told.S.remove k t.told }
  (* A session that changes drops the earlier work's mark: the session
     now running was told nothing (80f2dfbq, B5b; coalesce-e8's point 2 on
     c5efb575). The same session written again keeps it. *)
  | Set_session session ->
      let told = if session = t.session then t.told else Told.S.filter (function Told.Earlier_work _ -> false | _ -> true) t.told in
      Ok { t with session; told }
  (* A compare-and-set (coalesce-e8's point 1 on 1a5cb56f): the pin's two
     writers in a host (the runner's gate before a turn, the pass from the
     volumes) read at different times; the second is stale, reads again and
     follows the pin written. *)
  | Set_pin { expected; next } ->
      if t.pin <> expected then
        stale "the pin is %s, not %s as read"
          (match t.pin with Some p -> Id.to_string p | None -> "none")
          (match expected with Some p -> Id.to_string p | None -> "none")
      else Ok { t with pin = next }
  | Set_verdict (r, v) -> Ok { t with verdicts = Round_map.add r v t.verdicts }

(* The strays told on a root stay (kx0m7ttm, S2): a fact about its
   volume, as the mark is, not its owner's; dropped, they would go unsaid
   while the slot stays clean (the deep run's seed 2042278: a root
   reassigned after its stray was said). *)
let owner_changed t =
  { empty with pin = t.pin; slot = t.slot; told = Told.S.filter (function Told.Stray _ | Strays_more -> true | _ -> false) t.told }

let given_up ~by t =
  match t.work with
  | Refused { refusal = Given_up _; _ } -> t
  | w -> { t with work = Refused { head = work_head w; refusal = Given_up by } }

let lifted t = match t.work with Refused _ -> Some { t with work = Unknown } | _ -> None

let marks_version = 2
let min_host_marks = 2
