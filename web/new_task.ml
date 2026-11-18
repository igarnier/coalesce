(* The new-task page (SPEC §10.2): a form for O1 create, at the root of a
   project or under a parent task. Pure, like task_page.ml: writes are Api
   commands that app.ml lifts. Once the task exists, [created] holds its id
   and app.ml goes to its page. *)

open Coalesce_core
open Coalesce_api

type field = Title | Description | Acceptance | Priority | Owner

type t = {
  project : string;
  parent : Id.t option;
  parent_title : string option;  (** once fetched *)
  title : string;
  description : string;
  acceptance : string;
  priority : string;
  owner : string;  (** "" : the creator *)
  candidates : Handle.t list option;  (** possible owners: members and admins, once fetched *)
  busy : bool;
  error : string option;
  created : Id.t option;
}

type msg =
  | Got_parent of (V1.Task_view.t, Api.error) result
  | Got_members of (V1.Member.t list, Api.error) result
  | Set of field * string
  | Submit
  | Created of (V1.Write_result.t, Api.error) result

let init ~project parent =
  ( {
      project;
      parent;
      parent_title = None;
      title = "";
      description = "";
      acceptance = "";
      priority = "p2";
      owner = "";
      candidates = None;
      busy = false;
      error = None;
      created = None;
    },
    Api.Http (Api.members project, fun r -> Got_members (Api.decode (J.get_list V1.Member.of_json) r))
    ::
    (match parent with
    | None -> []
    | Some id -> [ Api.Http (Api.task project id, fun r -> Got_parent (Api.decode V1.Task_view.of_json r)) ]) )

(** The body of POST /projects/{p}/tasks, or what is missing. *)
let request m =
  let title = String.trim m.title and description = String.trim m.description in
  if title = "" then Error "A title is required."
  else if description = "" then Error "A description is required."
  else
    let opt k v = if String.trim v = "" then [] else [ (k, `String (String.trim v)) ] in
    Ok
      (Api.request Api.POST [ "projects"; m.project; "tasks" ]
         ~body:
           (Api.Json
              (`Assoc
                 (List.concat
                    [
                      [ ("title", `String title); ("description", `String description); ("priority", `String m.priority) ];
                      (match m.parent with Some p -> [ ("parent", `String (Id.to_string p)) ] | None -> []);
                      opt "acceptance" m.acceptance;
                      opt "owner" m.owner;
                    ]))))

let update m = function
  | Got_parent (Ok v) -> ({ m with parent_title = Some v.task.title }, [])
  | Got_parent (Error e) -> ({ m with error = Some ("Cannot load the parent: " ^ Api.describe e) }, [])
  | Got_members (Ok l) ->
      (* Viewers cannot own tasks (SPEC §1.3). *)
      let candidates =
        List.filter_map (fun (x : V1.Member.t) -> if x.role = V1.Role.Viewer then None else Some x.handle) l
        |> List.sort Handle.compare
      in
      ({ m with candidates = Some candidates }, [])
  | Got_members (Error _) -> (m, []) (* keep the free-text field *)
  | Set (f, v) -> (
      ( (match f with
        | Title -> { m with title = v }
        | Description -> { m with description = v }
        | Acceptance -> { m with acceptance = v }
        | Priority -> { m with priority = v }
        | Owner -> { m with owner = v }),
        [] ))
  | Submit when m.busy -> (m, [])
  | Submit -> (
      match request m with
      | Error e -> ({ m with error = Some e }, [])
      | Ok req ->
          ({ m with busy = true; error = None }, [ Api.Http (req, fun r -> Created (Api.decode V1.Write_result.of_json r)) ]))
  | Created (Ok { task = Some v; _ }) -> ({ m with busy = false; created = Some v.task.id }, [])
  | Created (Ok { task = None; _ }) -> ({ m with busy = false; error = Some "The server did not return the new task." }, [])
  | Created (Error e) -> ({ m with busy = false; error = Some ("Cannot create the task: " ^ Api.describe e) }, [])

(* ---------- View ---------- *)

let field ?(tag = "input") ~cls ~label ?(placeholder = "") value f =
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.elt tag
        ~a:[ Vdom.class_ cls; Vdom.value value; Vdom.attr "placeholder" placeholder; Vdom.oninput (fun s -> Set (f, s)) ]
        [];
    ]

let view ~(me : Handle.t) m =
  let heading, back =
    match m.parent with
    | None -> ("New task", Route.Tree m.project)
    | Some p -> ("New subtask", Route.Task (m.project, p))
  in
  Vdom.div
    ~a:[ Vdom.class_ "new-task" ]
    [
      Vdom.elt "h2" [ Vdom.text heading ];
      (match m.parent with
      | None -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text ("At the root of " ^ m.project ^ ".") ]
      | Some p ->
          Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
            [
              Vdom.text "Under ";
              Common.link (Common.task_href m.project p)
                [ Vdom.text (match m.parent_title with Some t -> t | None -> Id.to_string p) ];
              Vdom.text ".";
            ]);
      Vdom.elt "form"
        ~a:[ Vdom.class_ "edit"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Submit)) ]
        [
          field ~cls:"edit-title" ~label:"Title" m.title Title;
          field ~tag:"textarea" ~cls:"edit-description" ~label:"Description (markdown)" m.description Description;
          field ~tag:"textarea" ~cls:"edit-acceptance" ~label:"Acceptance criteria (optional)" m.acceptance Acceptance;
          Vdom.div
            ~a:[ Vdom.class_ "row-fields" ]
            [
              Vdom.elt "label"
                ~a:[ Vdom.class_ "field" ]
                [
                  Vdom.txt_span "Priority";
                  Vdom.elt "select"
                    ~a:[ Vdom.class_ "edit-priority"; Vdom.onchange (fun s -> Set (Priority, s)) ]
                    (List.map
                       (fun p ->
                         Vdom.elt "option" ~a:[ Vdom.value p; Vdom.bool_prop "selected" (p = m.priority) ] [ Vdom.text p ])
                       [ "p0"; "p1"; "p2"; "p3" ]);
                ];
              (match m.candidates with
              | Some (_ :: _ as handles) ->
                  let me_s = Handle.to_string me in
                  let option value label =
                    Vdom.elt "option" ~a:[ Vdom.value value; Vdom.bool_prop "selected" (value = m.owner) ] [ Vdom.text label ]
                  in
                  Vdom.elt "label"
                    ~a:[ Vdom.class_ "field" ]
                    [
                      Vdom.txt_span "Owner";
                      Vdom.elt "select"
                        ~a:[ Vdom.class_ "edit-owner"; Vdom.onchange (fun s -> Set (Owner, s)) ]
                        (option "" (me_s ^ " (you)")
                        :: List.filter_map
                             (fun h ->
                               let h = Handle.to_string h in
                               if h = me_s then None else Some (option h h))
                             handles);
                    ]
              | _ -> field ~cls:"edit-owner" ~label:"Owner" ~placeholder:(Handle.to_string me) m.owner Owner);
            ];
          Vdom.div
            ~a:[ Vdom.class_ "buttons" ]
            [
              Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Create" ];
              Common.link (Route.to_hash back) [ Vdom.text "Cancel" ];
            ];
        ];
      Common.error_line m.error;
    ]
