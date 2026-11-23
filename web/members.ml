(* A project's members (SPEC §1.3, §10.2), on its settings page: who may
   see and work on the project, with their role. Project admins (and server
   admins) add any principal, change roles and remove members (PUT and
   DELETE /projects/{p}/members/{h}); others see the list. Pure: writes are
   Api commands that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type t = {
  project : string;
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
    Api.Http (Api.members project, fun r -> Got_members (Api.decode (J.get_list V1.Member.of_json) r));
    Api.Http (Api.get [ "principals" ], fun r -> Got_principals (Api.decode (J.get_list V1.Principal.of_json) r));
  ]

(* Whether the caller may change members, once known (the project list
   came after the page was opened). *)
let set_admin m admin = { m with admin }

let init ~project ~admin =
  ( {
      project;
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

let put ?(reassign_to = "") m h role =
  let fields = [ ("role", `String role) ] @ if reassign_to = "" then [] else [ ("reassign_to", `String reassign_to) ] in
  Api.Http
    ( Api.request Api.PUT [ "projects"; m.project; "members"; Handle.to_string h ] ~body:(Api.Json (`Assoc fields)),
      fun r -> Done (status_only r) )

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
  | Leaving_cancel -> ({ m with leaving = None }, [ fetch m.project |> List.hd ])
  | Leaving_confirm when m.busy -> (m, [])
  | Leaving_confirm -> (
      match m.leaving with
      | None -> (m, [])
      | Some (h, how, k) ->
          let k = String.trim k in
          let cmd =
            if how = "viewer" then put ~reassign_to:k m h "viewer"
            else
              Api.Http
                ( Api.request Api.DELETE
                    [ "projects"; m.project; "members"; Handle.to_string h ]
                    ~query:(if k = "" then [] else [ ("reassign_to", k) ]),
                  fun r -> Done (status_only r) )
          in
          ({ m with busy = true; error = None }, [ cmd ]))
  | Done (Ok ()) -> ({ m with busy = false; leaving = None }, fetch m.project)
  | Done (Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, fetch m.project)

(* ---------- View ---------- *)

let role_select ~cls ~selected ?(remove = false) msg =
  Vdom.elt "select"
    ~a:[ Vdom.class_ cls; Vdom.onchange msg ]
    (List.map (fun r -> Vdom.elt "option" ~a:[ Vdom.value r; Vdom.bool_prop "selected" (r = selected) ] [ Vdom.text r ]) roles
    @ if remove then [ Vdom.elt "option" ~a:[ Vdom.value "remove" ] [ Vdom.text "remove from the project" ] ] else [])

let view m =
  Vdom.div
    ~a:[ Vdom.class_ "members" ]
    [
      Vdom.elt "h3" [ Vdom.text "Members" ];
      Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
        [ Vdom.text "Viewers read everything; members work on tasks; admins also manage members and settings." ];
      (match m.members with
      | None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some l ->
          Vdom.elt "table"
            ~a:[ Vdom.class_ "member-list" ]
            [
              Vdom.elt "tbody"
                (List.map
                   (fun (x : V1.Member.t) ->
                     let role = V1.Role.to_string x.role in
                     Vdom.elt "tr" ~key:(Handle.to_string x.handle)
                       ~a:[ Vdom.class_ "member-row"; Vdom.attr "data-handle" (Handle.to_string x.handle) ]
                       [
                         Vdom.elt "td" [ Vdom.elt "strong" [ Vdom.text (Handle.to_string x.handle) ] ];
                         Vdom.elt "td"
                           [
                             (if m.admin then role_select ~cls:"member-role" ~selected:role (fun v -> Set_role (x.handle, v))
                              else Vdom.txt_span ~a:[ Vdom.class_ "muted" ] role);
                           ];
                         Vdom.elt "td"
                           [
                             (if m.admin then
                                Vdom.elt "button"
                                  ~a:[ Vdom.type_button; Vdom.class_ "link remove-member"; Vdom.disabled m.busy; Vdom.onclick (fun _ -> Set_role (x.handle, "remove")) ]
                                  [ Vdom.text "Remove" ]
                              else Vdom.text "");
                           ];
                       ])
                   (List.sort (fun (a : V1.Member.t) (b : V1.Member.t) -> Handle.compare a.handle b.handle) l));
            ]);
      (if m.admin then
         let known = match m.members with Some l -> List.map (fun (x : V1.Member.t) -> x.handle) l | None -> [] in
         let candidates =
           List.filter (fun (p : V1.Principal.t) -> (not p.disabled) && not (List.exists (Handle.equal p.handle) known)) m.principals
         in
         Vdom.elt "form"
           ~a:[ Vdom.class_ "edit add-member"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Add)) ]
           [
             Vdom.div
               ~a:[ Vdom.class_ "row-fields" ]
               [
                 Vdom.elt "select"
                   ~a:[ Vdom.class_ "add-member-handle"; Vdom.onchange (fun s -> Set_add_handle s) ]
                   (Vdom.elt "option" ~a:[ Vdom.value ""; Vdom.bool_prop "selected" (m.add_handle = "") ] [ Vdom.text "Add a principal…" ]
                   :: List.map
                        (fun (p : V1.Principal.t) ->
                          let h = Handle.to_string p.handle in
                          Vdom.elt "option"
                            ~a:[ Vdom.value h; Vdom.bool_prop "selected" (h = m.add_handle) ]
                            [ Vdom.text (h ^ " (" ^ V1.Principal.kind_to_string p.kind ^ ")") ])
                        candidates);
                 role_select ~cls:"add-member-role" ~selected:m.add_role (fun s -> Set_add_role s);
                 Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Add" ];
               ];
           ]
       else Vdom.text "");
      (match m.leaving with
      | None -> Vdom.text ""
      | Some (h, how, k) ->
          Vdom.elt "form"
            ~a:[ Vdom.class_ "leaving-prompt"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Leaving_confirm)) ]
            [
              Vdom.txt_span
                (Printf.sprintf
                   "%s %s: they stop watching and reviewing its tasks, their questions go back to their askers. Who \
                    takes their open tasks (a member's handle; empty if they have none)?"
                   (Handle.to_string h)
                   (if how = "viewer" then "becomes a viewer" else "leaves the project"));
              Vdom.input ~a:[ Vdom.class_ "reassign-to"; Vdom.value k; Vdom.oninput (fun s -> Leaving_input s) ] [];
              Vdom.elt "button"
                ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary danger"; Vdom.disabled m.busy ]
                [ Vdom.text (if how = "viewer" then "Make a viewer" else "Remove") ];
              Vdom.elt "button" ~a:[ Vdom.type_button; Vdom.onclick (fun _ -> Leaving_cancel) ] [ Vdom.text "Back" ];
            ]);
      Common.error_line m.error;
    ]
