(* Browser entry point of the web UI (SPEC §10.2): runs App in #app and
   performs its commands (HTTP through Transport, storage, navigation). *)

open Coalesce_web

let element id =
  match Js_browser.Document.get_element_by_id Js_browser.document id with
  | Some e -> e
  | None -> failwith ("missing element #" ^ id)

let handler =
  {
    Vdom_blit.Cmd.f =
      (fun ctx cmd ->
        match cmd with
        | Api.Http (req, k) ->
            Transport.fetch req (fun r -> Vdom_blit.Cmd.send_msg ctx (k r));
            true
        | Api.Download (req, filename, k) ->
            Transport.download req filename (fun r -> Vdom_blit.Cmd.send_msg ctx (k r));
            true
        | Effects.Save_token t ->
            Transport.set_token t;
            true
        | Effects.Remember_project p ->
            Transport.set_item Transport.project_key (Some p);
            true
        | Effects.Set_route r ->
            Transport.set_hash (Route.to_hash r);
            true
        | _ -> false);
  }

let () =
  let flags =
    {
      App.has_token = Transport.token () <> None;
      last_project = Transport.get_item Transport.project_key;
      hash = Transport.hash ();
    }
  in
  let container = element "app" in
  Js_browser.Element.remove_all_children container (* the "Loading" placeholder *);
  let app = Vdom_blit.run ~env:(Vdom_blit.cmd handler) ~container (App.app flags) in
  Transport.on_hashchange (fun h -> Vdom_blit.process app (App.Route_changed (Route.of_hash h)))
