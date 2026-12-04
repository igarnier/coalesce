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
        | Effects.Live_open { on_event; on_closed } ->
            Transport.live_open
              ~on_event:(fun e -> Vdom_blit.Cmd.send_msg ctx (on_event e))
              ~on_closed:(fun r -> Vdom_blit.Cmd.send_msg ctx (on_closed r));
            true
        | Effects.Live_close ->
            Transport.live_close ();
            true
        | Effects.Set_page_token p ->
            Transport.set_page_token p;
            true
        | Effects.Copy text ->
            Transport.copy text;
            true
        | Effects.Set_caret { selector; caret } ->
            (* After the render that sets the value (a timeout of 0 runs
               after it), or the value's update would move the caret. *)
            Transport.after 0 (fun () -> Transport.set_caret selector caret);
            true
        | Effects.After (ms, msg) ->
            Transport.after ms (fun () -> Vdom_blit.Cmd.send_msg ctx msg);
            true
        | _ -> false);
  }

let () =
  let flags =
    {
      App.has_token = Transport.token () <> None;
      token_kept = Transport.storage_writable ();
      last_project = Transport.get_item Transport.project_key;
      hash = Transport.hash ();
      origin = Transport.origin ();
    }
  in
  let container = element "app" in
  Js_browser.Element.remove_all_children container (* the "Loading" placeholder *);
  let app = Vdom_blit.run ~env:(Vdom_blit.cmd handler) ~container (App.app flags) in
  Transport.on_hashchange (fun h -> Vdom_blit.process app (App.Route_changed (Route.of_hash h)))
