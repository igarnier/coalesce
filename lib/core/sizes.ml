(* How much one write may hold (hyvyfy85; vebfwbj9). See sizes.mli. *)

type setting = Body | Artifact | Request | Labels | Label | Fields | Field_key | Field_value | Links | Link | Dependencies

let all = [ Body; Artifact; Request; Labels; Label; Fields; Field_key; Field_value; Links; Link; Dependencies ]

let name = function
  | Body -> "body"
  | Artifact -> "artifact"
  | Request -> "request"
  | Labels -> "labels"
  | Label -> "label"
  | Fields -> "fields"
  | Field_key -> "field-key"
  | Field_value -> "field-value"
  | Links -> "links"
  | Link -> "link"
  | Dependencies -> "dependencies"

let of_name n = List.find_opt (fun s -> name s = n) all
let kib_ = 1024
let mib = 1024 * 1024

let default_value = function
  | Body -> 64 * kib_
  | Artifact -> 10 * mib
  | Request -> 16 * mib
  | Labels -> 32
  | Label -> 64
  | Fields -> 64
  | Field_key -> 64
  | Field_value -> 4 * kib_
  | Links -> 64
  | Link -> 2 * kib_
  | Dependencies -> 256

(* Each bound's reason (SPEC §10.4, Bounds):
   - body: a question with its context and choices, a reason with a link
     or two; at most 96 KiB, for the agents' context bundle to stay under
     1 MiB (SPEC §5.3: five bodies in full, the description, acceptance and
     three pinned entries, beside some 450 KiB of the rest);
   - artifact: the tools' 1 MiB must always pass; at most 64 MiB, a blob in
     the store's git, read whole into memory per request and per check;
   - request: an artifact travels raw as a whole body (see make); at most
     128 MiB, read into memory whole, per request in flight;
   - labels, a label: a few tags, a word like "needs-review"; shown in every
     list of tasks, a tag not text;
   - fields, a key, a value: the host keeps up to 9 fields of its own on a
     task, its longest key 21 bytes, its problems field a list of keys;
     every field is in every task view, served with each listing: their
     count times a value's size at most 1 MiB a task (see make);
   - links, a link: a commit, a pull request, an issue, a forge URL with a
     query; shown with the task: 128 of 8 KiB at most, 1 MiB;
   - dependencies: a few prerequisites; readiness is computed over them on
     every view. *)
let bounds = function
  | Body -> (kib_, Entry.max_body)
  | Artifact -> (mib, 64 * mib)
  | Request -> (mib + (64 * kib_), 128 * mib)
  | Labels -> (4, 256)
  | Label -> (16, 256)
  | Fields -> (16, 128)
  | Field_key -> (32, 256)
  | Field_value -> (kib_, 16 * kib_)
  | Links -> (4, 128)
  | Link -> (256, 8 * kib_)
  | Dependencies -> (4, 4096)

let kib n =
  if n mod mib = 0 then Printf.sprintf "%d MiB" (n / mib)
  else if n mod kib_ = 0 then Printf.sprintf "%d KiB" (n / kib_)
  else Printf.sprintf "%d bytes" n

let is_count = function Labels | Fields | Links | Dependencies -> true | _ -> false
let shown s n = if is_count s then string_of_int n else kib n

type t = (setting * int) list  (* every setting, once *)

let default = List.map (fun s -> (s, default_value s)) all
let get t s = List.assoc s t

let make given =
  let rec dup = function [] -> None | (s, _) :: rest -> if List.mem_assoc s rest then Some s else dup rest in
  match dup given with
  | Some s -> Error (Printf.sprintf "%s: given twice" (name s))
  | None -> (
      let t = List.map (fun s -> (s, Option.value (List.assoc_opt s given) ~default:(default_value s))) all in
      let out =
        List.find_map
          (fun (s, v) ->
            let lo, hi = bounds s in
            if v < lo || v > hi then Some (Printf.sprintf "%s: %s is out of its bounds (%s to %s)" (name s) (shown s v) (shown s lo) (shown s hi))
            else None)
          t
      in
      match out with
      | Some m -> Error m
      | None ->
          let need = get t Artifact + (64 * kib_) in
          if get t Request < need then
            Error
              (Printf.sprintf "request: %s is less than an artifact needs (artifact %s + 64 KiB = %s)" (kib (get t Request)) (kib (get t Artifact))
                 (kib need))
          else if get t Fields * get t Field_value > mib then
            Error
              (Printf.sprintf "fields: %d of %s is more than 1 MiB a task (every field is in every task view)" (get t Fields)
                 (kib (get t Field_value)))
          else Ok t)

let to_assoc t = List.map (fun s -> (name s, get t s)) all

let of_assoc l =
  let rec go acc = function
    | [] -> make (List.rev acc)
    | (n, v) :: rest -> ( match of_name n with Some s -> go ((s, v) :: acc) rest | None -> Error (Printf.sprintf "%s: no such size" n))
  in
  go [] l

let to_arg t = String.concat "," (List.map (fun (n, v) -> Printf.sprintf "%s=%d" n v) (to_assoc t))

let of_arg s =
  let parts = List.filter (( <> ) "") (String.split_on_char ',' s) in
  let rec go acc = function
    | [] -> of_assoc (List.rev acc)
    | p :: rest -> (
        match String.index_opt p '=' with
        | Some i -> (
            let n = String.sub p 0 i and v = String.sub p (i + 1) (String.length p - i - 1) in
            match int_of_string_opt v with Some v -> go ((n, v) :: acc) rest | None -> Error (Printf.sprintf "%s: not a number" n))
        | None -> Error (Printf.sprintf "%S: expected name=value" p))
  in
  go [] parts

let too_long what max s = if String.length s > max then Some (Printf.sprintf "%s: longer than %s" what (kib max)) else None
let too_many what max n = if n > max then Some (Printf.sprintf "%s: more than %d" what max) else None

let task_changes t ~before (task : Task.t) =
  let max_body = get t Body in
  (* A value is checked when it changed (or the task is new); a count when
     it went up past the bound (vebfwbj9: one already over it, after a
     bound was lowered, may come down or stay). *)
  let changed get eq = match before with None -> true | Some b -> not (eq (get b) (get task)) in
  let count_up what max get =
    let n = get task in
    match before with Some b when n <= get b -> None | _ -> too_many what max n
  in
  let before_labels = match before with Some b -> b.labels | None -> Task.String_set.empty in
  let before_fields = match before with Some b -> b.fields | None -> Task.String_map.empty in
  let before_links = match before with Some b -> b.links | None -> [] in
  List.filter_map Fun.id
    [
      (if changed (fun (x : Task.t) -> x.description) String.equal then too_long "description" max_body task.description else None);
      (if changed (fun (x : Task.t) -> x.acceptance) (Option.equal String.equal) then Option.bind task.acceptance (too_long "acceptance" max_body)
       else None);
      (match count_up "labels" (get t Labels) (fun (x : Task.t) -> Task.String_set.cardinal x.labels) with
      | Some m -> Some m
      | None ->
          List.find_map (too_long "a label" (get t Label))
            (List.filter (fun l -> not (Task.String_set.mem l before_labels)) (Task.String_set.elements task.labels)));
      (match count_up "fields" (get t Fields) (fun (x : Task.t) -> Task.String_map.cardinal x.fields) with
      | Some m -> Some m
      | None ->
          List.find_map
            (fun (k, v) ->
              if Task.String_map.find_opt k before_fields = Some v then None
              else
                match too_long "a field's key" (get t Field_key) k with
                | Some m when not (Task.String_map.mem k before_fields) -> Some m
                | _ -> too_long (Printf.sprintf "field %S" k) (get t Field_value) v)
            (Task.String_map.bindings task.fields));
      (match count_up "links" (get t Links) (fun (x : Task.t) -> List.length x.links) with
      | Some m -> Some m
      | None ->
          List.find_map
            (fun (l : Task.link) -> if List.mem l before_links then None else too_long "a link's target" (get t Link) l.target)
            task.links);
      (if changed Task.close_reason (Option.equal String.equal) then Option.bind (Task.close_reason task) (too_long "the reason" max_body) else None);
      count_up "dependencies" (get t Dependencies) (fun (x : Task.t) -> Id.Set.cardinal x.depends_on);
      (* The host's value (I11's table): its texts as field values, its
         marks and verdicts as fields, when it changed. *)
      (if changed (fun (x : Task.t) -> x.hosted) Hosted.equal then
         let f = Hosted.to_flat task.hosted in
         match List.find_map (fun (k, v) -> Option.bind v (too_long ("hosted " ^ k) (get t Field_value))) [ ("refusal_text", f.f_refusal_text); ("session", f.f_session) ] with
         | Some m -> Some m
         | None -> too_many "hosted marks and verdicts" (get t Fields) (List.length f.f_told + List.length f.f_verdicts)
       else None);
    ]

let body t s = match too_long "the entry" (get t Body) s with Some m -> Error m | None -> Ok ()
let artifact t s = match too_long "the artifact" (get t Artifact) s with Some m -> Error m | None -> Ok ()
