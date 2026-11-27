type head = string

let head_of_string s = if Object_id.is_valid s then Ok s else Error (Printf.sprintf "%S is not a full object id" s)
let head_to_string h = h

type refusal = Ours of string | Repositorys of string | Given_up of Handle.t

type work =
  | Unknown
  | Nothing_to_push of { tip : head option }
  | Waiting of { head : head; round : int option; since : Timestamp.t }
  | At_forge of { head : head; round : int option }
  | Refused of { head : head option; refusal : refusal }

type pr_verdict = Wrong_branch | Moved | Conflict
type slot = { turn : int; compared : int }

let is_kind s =
  let n = String.length s in
  n >= 1 && n <= 64
  && String.for_all (function 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true | _ -> false) s

module Told = struct
  type key =
    | Pushed of head
    | Push_waiting of head
    | Pr_failed of head
    | Forge_outcome of head
    | Earlier_work of head
    | Start_held of string
    | Lost of head option
    | Unsettled_member of head option
    | Sandbox of string
    | Push_awaited of int
    | Visit_given_up of int

  let compare_key = Stdlib.compare

  let key_to_string = function
    | Pushed h -> "pushed:" ^ h
    | Push_waiting h -> "push_waiting:" ^ h
    | Pr_failed h -> "pr_failed:" ^ h
    | Forge_outcome h -> "forge_outcome:" ^ h
    | Earlier_work h -> "earlier_work:" ^ h
    | Start_held k -> "start_held:" ^ k
    | Lost None -> "lost"
    | Lost (Some h) -> "lost:" ^ h
    | Unsettled_member None -> "unsettled_member"
    | Unsettled_member (Some h) -> "unsettled_member:" ^ h
    | Sandbox k -> "sandbox:" ^ k
    | Push_awaited n -> "push_awaited:" ^ string_of_int n
    | Visit_given_up n -> "visit_given_up:" ^ string_of_int n

  let key_of_string s =
    let name, arg =
      match String.index_opt s ':' with
      | None -> (s, None)
      | Some i -> (String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1)))
    in
    let head k = match arg with Some a -> Result.map k (head_of_string a) | None -> Error (name ^ ": a head is required") in
    let head_opt k = match arg with None -> Ok (k None) | Some a -> Result.map (fun h -> k (Some h)) (head_of_string a) in
    let kind k =
      match arg with
      | Some a when is_kind a -> Ok (k a)
      | _ -> Error (name ^ ": a kind of [a-z0-9_-] is required")
    in
    let round k =
      match Option.bind arg int_of_string_opt with
      | Some n when n >= 1 && arg = Some (string_of_int n) -> Ok (k n)
      | _ -> Error (name ^ ": a round of at least 1 is required")
    in
    match name with
    | "pushed" -> head (fun h -> Pushed h)
    | "push_waiting" -> head (fun h -> Push_waiting h)
    | "pr_failed" -> head (fun h -> Pr_failed h)
    | "forge_outcome" -> head (fun h -> Forge_outcome h)
    | "earlier_work" -> head (fun h -> Earlier_work h)
    | "start_held" -> kind (fun k -> Start_held k)
    | "lost" -> head_opt (fun h -> Lost h)
    | "unsettled_member" -> head_opt (fun h -> Unsettled_member h)
    | "sandbox" -> kind (fun k -> Sandbox k)
    | "push_awaited" -> round (fun n -> Push_awaited n)
    | "visit_given_up" -> round (fun n -> Visit_given_up n)
    | _ -> Error (Printf.sprintf "%S is not a told key" s)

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

module Int_map = Map.Make (Int)

type t = {
  work : work;
  slot : slot option;
  verdicts : pr_verdict Int_map.t;
  session : string option;
  pin : Id.t option;
  told : Told.t;
}

let empty = { work = Unknown; slot = None; verdicts = Int_map.empty; session = None; pin = None; told = Told.empty }

let equal a b =
  a.work = b.work && a.slot = b.slot
  && Int_map.equal ( = ) a.verdicts b.verdicts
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
      f_session = t.session;
      f_pin = t.pin;
      f_verdicts =
        List.map (fun (r, v) -> string_of_int r ^ ":" ^ pr_verdict_to_string v) (Int_map.bindings t.verdicts);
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
        | Given_up by -> { f with f_refusal = Some "given_up"; f_given_up_by = Some by })
  in
  match t.slot with
  | None -> f
  | Some { turn; compared } -> { f with f_turn = Some turn; f_compared = Some compared }

let ( let* ) = Result.bind

let of_flat f =
  let fail fmt = Printf.ksprintf (fun s -> Error s) fmt in
  let head_opt = function None -> Ok None | Some h -> Result.map Option.some (head_of_string h) in
  let only what present = if present then fail "%s does not go with work = %S" what f.f_work else Ok () in
  let* head = head_opt f.f_head in
  let need_head () = match head with Some h -> Ok h | None -> fail "work = %S needs a head" f.f_work in
  let* () =
    match f.f_round with Some n when n < 1 -> fail "round must be at least 1" | _ -> Ok ()
  in
  let no_refusal () =
    let* () = only "refusal" (f.f_refusal <> None) in
    let* () = only "refusal_text" (f.f_refusal_text <> None) in
    only "given_up_by" (f.f_given_up_by <> None)
  in
  let* work =
    match f.f_work with
    | "unknown" ->
        let* () = only "head" (head <> None) in
        let* () = only "round" (f.f_round <> None) in
        let* () = only "since" (f.f_since <> None) in
        let* () = no_refusal () in
        Ok Unknown
    | "nothing_to_push" ->
        let* () = only "round" (f.f_round <> None) in
        let* () = only "since" (f.f_since <> None) in
        let* () = no_refusal () in
        Ok (Nothing_to_push { tip = head })
    | "waiting" ->
        let* head = need_head () in
        let* since = match f.f_since with Some s -> Ok s | None -> fail "work = \"waiting\" needs since" in
        let* () = no_refusal () in
        Ok (Waiting { head; round = f.f_round; since })
    | "at_forge" ->
        let* head = need_head () in
        let* () = only "since" (f.f_since <> None) in
        let* () = no_refusal () in
        Ok (At_forge { head; round = f.f_round })
    | "refused" ->
        let* () = only "round" (f.f_round <> None) in
        let* () = only "since" (f.f_since <> None) in
        let text () =
          match f.f_refusal_text with
          | Some s when Text.is_valid_utf8 s && not (Text.is_blank s) -> Ok s
          | Some _ -> fail "refusal_text must be valid UTF-8, not blank"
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
          | Some r -> fail "%S is not a refusal (ours, repository, given_up)" r
          | None -> fail "work = \"refused\" needs a refusal"
        in
        Ok (Refused { head; refusal })
    | w -> fail "%S is not a work state (unknown, nothing_to_push, waiting, at_forge, refused)" w
  in
  let* slot =
    match (f.f_turn, f.f_compared) with
    | None, None -> Ok None
    | Some turn, Some compared -> Ok (Some { turn; compared })
    | _ -> fail "turn and compared go together"
  in
  let* () =
    match f.f_session with
    | Some s when Text.is_blank s || (not (Text.is_single_line s)) || not (Text.is_valid_utf8 s) ->
        fail "session must be one non-blank line of UTF-8"
    | _ -> Ok ()
  in
  let* verdicts =
    List.fold_left
      (fun acc s ->
        let* m = acc in
        match String.index_opt s ':' with
        | None -> fail "verdict %S is not <round>:<verdict>" s
        | Some i -> (
            let r = String.sub s 0 i and v = String.sub s (i + 1) (String.length s - i - 1) in
            match int_of_string_opt r with
            | Some n when n >= 1 && string_of_int n = r ->
                let* v = pr_verdict_of_string v in
                if Int_map.mem n m then fail "two verdicts for round %d" n else Ok (Int_map.add n v m)
            | _ -> fail "verdict %S: a round of at least 1 is required" s))
      (Ok Int_map.empty) f.f_verdicts
  in
  let* told =
    List.fold_left
      (fun acc s ->
        let* t = acc in
        let* k = Told.key_of_string s in
        if Told.mem k t then fail "told key %S twice" s else Ok (Told.add k t))
      (Ok Told.empty) f.f_told
  in
  Ok { work; slot; verdicts; session = f.f_session; pin = f.f_pin; told }

let rounds t =
  (match t.work with Waiting { round; _ } | At_forge { round; _ } -> Option.to_list round | _ -> [])
  @ List.map fst (Int_map.bindings t.verdicts)
  @ List.filter_map Told.round (Told.elements t.told)

let check ~round t =
  match List.find_opt (fun r -> r > round) (rounds t) with
  | Some r -> Error (Printf.sprintf "names round %d, past the task's round %d" r round)
  | None -> (
      match t.slot with
      | Some { turn; compared } when compared < 0 || turn < compared ->
          Error (Printf.sprintf "slot: compared %d must be natural and at most turn %d" compared turn)
      | _ -> Ok ())
