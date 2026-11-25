(* A project's members (SPEC §1.3, §10.2), on its settings page: who may
   see and work on the project, with their role. Project admins (and server
   admins) add any principal, change roles and remove members (PUT and
   DELETE /projects/{p}/members/{h}); others see the list. Pure: writes are
   Api commands that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type t = {
  project : string;
  refused : int;
      (** refusals and cancels so far: the key of the role selects, so that
          after one they are made again from the stored role, not left at
          the value the server refused (frpf4jfv; the DOM keeps a select's
          choice when its virtual value does not change) *)
  admin : bool;  (** the caller may change members *)
  members : V1.Member.t list option;
  principals : V1.Principal.t list;  (** to add from *)
  add_handle : string;
  add_role : string;
  busy : bool;
  error : string option;
  leaving : (Handle.t * string * string) option;
      (** removing someone ("remove") or making them a viewer: whom, how, and
          who takes their open tasks (SPEC §1.3) *)
}

type msg =
  | Got_members of (V1.Member.t list, Api.error) result
  | Got_principals of (V1.Principal.t list, Api.error) result
  | Refresh
  | Set_add_handle of string
  | Set_add_role of string
  | Add
  | Set_role of Handle.t * string  (** "remove" removes *)
  | Done of (unit, Api.error) result
  | Leaving_input of string
  | Leaving_confirm
  | Leaving_cancel

let roles = [ "viewer"; "member"; "admin" ]

let fetch project =
  [
    Api.read (Api.members project) (fun r -> Got_members r);
    Api.read Api.principals (fun r -> Got_principals r);
  ]

(* Whether the caller may change members, once known (the project list
   came after the page was opened). *)
let set_admin m admin = { m with admin }

let init ~project ~admin =
  ( {
      project;
      refused = 0;
      admin;
      members = None;
      principals = [];
      add_handle = "";
      add_role = "member";
      busy = false;
      error = None;
      leaving = None;
    },
    fetch project )

let status_only (r : Api.response) = if Api.ok r then Ok () else Error (Api.error_of_response r)

let put ?reassign_to m h role = Api.Http (Api.set_role ?reassign_to m.project h role, fun r -> Done (status_only r))

let update m = function
  | Got_members (Ok l) -> ({ m with members = Some l }, [])
  | Got_members (Error e) -> ({ m with error = Some (Api.describe e) }, [])
  | Got_principals (Ok l) -> ({ m with principals = l }, [])
  | Got_principals (Error _) -> (m, [])
  | Refresh -> (m, fetch m.project)
  | Set_add_handle add_handle -> ({ m with add_handle }, [])
  | Set_add_role add_role -> ({ m with add_role }, [])
  | (Add | Set_role _) when m.busy -> (m, [])
  | Add -> (
      match Handle.of_string m.add_handle with
      | Error _ -> ({ m with error = Some "Choose a principal to add." }, [])
      | Ok h -> ({ m with busy = true; error = None; add_handle = "" }, [ put m h m.add_role ]))
  (* Leaving the project, or made a viewer: who takes their open tasks. *)
  | Set_role (h, ("remove" | "viewer" as how)) -> ({ m with leaving = Some (h, how, ""); error = None }, [])
  | Set_role (h, role) -> ({ m with busy = true; error = None }, [ put m h role ])
  | Leaving_input k -> ({ m with leaving = Option.map (fun (h, how, _) -> (h, how, k)) m.leaving }, [])
  | Leaving_cancel -> ({ m with leaving = None; refused = m.refused + 1 }, [ fetch m.project |> List.hd ])
  | Leaving_confirm when m.busy -> (m, [])
  | Leaving_confirm -> (
      match m.leaving with
      | None -> (m, [])
      | Some (h, how, k) ->
          let k = String.trim k in
          let cmd =
            if how = "viewer" then put ~reassign_to:k m h "viewer"
            else
              Api.Http (Api.remove_member ~reassign_to:k m.project h, fun r -> Done (status_only r))
          in
          ({ m with busy = true; error = None }, [ cmd ]))
  | Done (Ok ()) -> ({ m with busy = false; leaving = None }, fetch m.project)
  | Done (Error e) -> ({ m with busy = false; error = Some (Api.describe e); refused = m.refused + 1 }, fetch m.project)

(* ---------- View ---------- *)

let role_select ?key ~cls ~selected ?(remove = false) msg =
  Dom.elt "select" ?key
    ~a:[ Dom.class_ cls; Dom.onchange msg ]
    (List.map (fun r -> Dom.elt "option" ~a:[ Dom.value r; Dom.bool_prop "selected" (r = selected) ] [ Dom.text r ]) roles
    @ if remove then [ Dom.elt "option" ~a:[ Dom.value "remove" ] [ Dom.text "remove from the project" ] ] else [])

let view m =
  Dom.div
    ~a:[ Dom.class_ "members" ]
    [
      Dom.elt "h3" [ Dom.text "Members" ];
      Dom.elt "p" ~a:[ Dom.class_ "muted" ]
        [ Dom.text "Viewers read everything; members work on tasks; admins also manage members and settings." ];
      (match m.members with
      | None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
      | Some l ->
          Dom.elt "table"
            ~a:[ Dom.class_ "member-list" ]
            [
              Dom.elt "tbody"
                (List.map
                   (fun (x : V1.Member.t) ->
                     let role = V1.Role.to_string x.role in
                     Dom.elt "tr" ~key:(Handle.to_string x.handle)
                       ~a:[ Dom.class_ "member-row"; Dom.attr "data-handle" (Handle.to_string x.handle) ]
                       [
                         Dom.elt "td" [ Dom.elt "strong" [ Dom.text (Handle.to_string x.handle) ] ];
                         Dom.elt "td"
                           [
                             (if m.admin then
                                role_select
                                  ~key:(Printf.sprintf "role-%s-%d" (Handle.to_string x.handle) m.refused)
                                  ~cls:"member-role" ~selected:role
                                  (fun v -> Set_role (x.handle, v))
                              else Dom.txt_span ~a:[ Dom.class_ "muted" ] role);
                           ];
                         Dom.elt "td"
                           [
                             (if m.admin then
                                Dom.elt "button"
                                  ~a:[ Dom.type_button; Dom.class_ "link remove-member"; Dom.disabled m.busy; Dom.onclick (fun _ -> Set_role (x.handle, "remove")) ]
                                  [ Dom.text "Remove" ]
                              else Dom.text "");
                           ];
                       ])
                   (List.sort (fun (a : V1.Member.t) (b : V1.Member.t) -> Handle.compare a.handle b.handle) l));
            ]);
      (if m.admin then
         let known = match m.members with Some l -> List.map (fun (x : V1.Member.t) -> x.handle) l | None -> [] in
         let candidates =
           List.filter (fun (p : V1.Principal.t) -> (not p.disabled) && not (List.exists (Handle.equal p.handle) known)) m.principals
         in
         Dom.elt "form"
           ~a:[ Dom.class_ "edit add-member"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Add)) ]
           [
             Dom.div
               ~a:[ Dom.class_ "row-fields" ]
               [
                 Dom.elt "select"
                   ~a:[ Dom.class_ "add-member-handle"; Dom.onchange (fun s -> Set_add_handle s) ]
                   (Dom.elt "option" ~a:[ Dom.value ""; Dom.bool_prop "selected" (m.add_handle = "") ] [ Dom.text "Add a principal…" ]
                   :: List.map
                        (fun (p : V1.Principal.t) ->
                          let h = Handle.to_string p.handle in
                          Dom.elt "option"
                            ~a:[ Dom.value h; Dom.bool_prop "selected" (h = m.add_handle) ]
                            [ Dom.text (h ^ " (" ^ V1.Principal.kind_to_string p.kind ^ ")") ])
                        candidates);
                 role_select ~cls:"add-member-role" ~selected:m.add_role (fun s -> Set_add_role s);
                 Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Add" ];
               ];
           ]
       else Dom.text "");
      (match m.leaving with
      | None -> Dom.text ""
      | Some (h, how, k) ->
          Dom.elt "form"
            ~a:[ Dom.class_ "leaving-prompt"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Leaving_confirm)) ]
            [
              Dom.txt_span
                (Printf.sprintf
                   "%s %s: they stop watching and reviewing its tasks, their questions go back to their askers. Who \
                    takes their open tasks (a member's handle; empty if they have none)?"
                   (Handle.to_string h)
                   (if how = "viewer" then "becomes a viewer" else "leaves the project"));
              Dom.input ~a:[ Dom.class_ "reassign-to"; Dom.value k; Dom.oninput (fun s -> Leaving_input s) ] [];
              Dom.elt "button"
                ~a:[ Dom.type_ "submit"; Dom.class_ "primary danger"; Dom.disabled m.busy ]
                [ Dom.text (if how = "viewer" then "Make a viewer" else "Remove") ];
              Dom.elt "button" ~a:[ Dom.type_button; Dom.onclick (fun _ -> Leaving_cancel) ] [ Dom.text "Back" ];
            ]);
      Common.error_line m.error;
    ]
