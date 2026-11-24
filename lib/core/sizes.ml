(* How much one write may hold (hyvyfy85). See sizes.mli. *)

let max_body = Entry.max_body
let max_artifact = 10 * 1024 * 1024
let max_labels = 32
let max_label = 64
let max_fields = 64
let max_field_key = 64
let max_field_value = 4 * 1024
let max_links = 64
let max_link = 2 * 1024
let max_dependencies = 256

let kib n =
  if n mod (1024 * 1024) = 0 then Printf.sprintf "%d MiB" (n / (1024 * 1024))
  else if n mod 1024 = 0 then Printf.sprintf "%d KiB" (n / 1024)
  else Printf.sprintf "%d bytes" n
let too_long what max s = if String.length s > max then Some (Printf.sprintf "%s: longer than %s" what (kib max)) else None
let too_many what max n = if n > max then Some (Printf.sprintf "%s: more than %d" what max) else None

let task_changes ~before (t : Task.t) =
  (* A field is checked when it changed (or the task is new). *)
  let changed get eq = match before with None -> true | Some b -> not (eq (get b) (get t)) in
  List.filter_map Fun.id
    [
      (if changed (fun (x : Task.t) -> x.description) String.equal then too_long "description" max_body t.description else None);
      (if changed (fun (x : Task.t) -> x.acceptance) (Option.equal String.equal) then
         Option.bind t.acceptance (too_long "acceptance" max_body)
       else None);
      (if changed (fun (x : Task.t) -> x.labels) Task.String_set.equal then
         match too_many "labels" max_labels (Task.String_set.cardinal t.labels) with
         | Some m -> Some m
         | None -> List.find_map (too_long "a label" max_label) (Task.String_set.elements t.labels)
       else None);
      (if changed (fun (x : Task.t) -> x.fields) (Task.String_map.equal String.equal) then
         match too_many "fields" max_fields (Task.String_map.cardinal t.fields) with
         | Some m -> Some m
         | None ->
             List.find_map
               (fun (k, v) ->
                 match too_long "a field's key" max_field_key k with
                 | Some m -> Some m
                 | None -> too_long (Printf.sprintf "field %S" k) max_field_value v)
               (Task.String_map.bindings t.fields)
       else None);
      (if changed (fun (x : Task.t) -> x.links) ( = ) then
         match too_many "links" max_links (List.length t.links) with
         | Some m -> Some m
         | None -> List.find_map (fun (l : Task.link) -> too_long "a link's target" max_link l.target) t.links
       else None);
      (if changed (fun (x : Task.t) -> x.close_reason) (Option.equal String.equal) then
         Option.bind t.close_reason (too_long "the reason" max_body)
       else None);
      (if changed (fun (x : Task.t) -> x.depends_on) Id.Set.equal then
         too_many "dependencies" max_dependencies (Id.Set.cardinal t.depends_on)
       else None);
    ]

let body s = match too_long "the entry" max_body s with Some m -> Error m | None -> Ok ()
let artifact s = match too_long "the artifact" max_artifact s with Some m -> Error m | None -> Ok ()
