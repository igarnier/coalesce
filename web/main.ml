(* Browser entry point of the vdom spike (task yr0x6yak).

   Reads a JSON array of API v1 tasks from the element #sample-tasks,
   decodes it with coalesce.api and runs Task_list in #app. Also calls the
   API of the server that served the page (same origin, GET /api) and shows
   its version in #server. *)

open Js_browser
open Coalesce_api

let now () =
  (* toISOString gives milliseconds; Timestamp has second precision. *)
  let date = Ojs.new_obj (Ojs.get_prop_ascii Ojs.global "Date") [||] in
  let iso = Ojs.string_of_js (Ojs.call date "toISOString" [||]) in
  Coalesce_core.Timestamp.of_string_exn (String.sub iso 0 19 ^ "Z")

let element id =
  match Document.get_element_by_id document id with
  | Some e -> e
  | None -> failwith ("missing element #" ^ id)

(* GET /api needs no authentication (SPEC §9.2). *)
let show_server () =
  let el = element "server" in
  let xhr = XHR.create () in
  XHR.open_ xhr "GET" "/api";
  XHR.set_onreadystatechange xhr (fun () ->
      if XHR.ready_state xhr = Done then
        Element.set_text_content el
          (match XHR.status xhr with
          | 200 -> (
              match J.decode (J.req "server" J.get_string) (XHR.response_text xhr) with
              | Ok v -> "Connected to the coalesce server " ^ v ^ "."
              | Error e -> "Unexpected answer from GET /api: " ^ e)
          | 0 -> "Cannot reach the coalesce server."
          | n -> Printf.sprintf "GET /api failed: HTTP %d." n));
  XHR.send xhr Ojs.null

let () =
  show_server ();
  let container = element "app" in
  let json = Ojs.string_of_js (Ojs.get_prop_ascii (Element.t_to_js (element "sample-tasks")) "textContent") in
  match J.decode (J.get_list V1.Task_view.of_json) json with
  | Error e -> Element.set_text_content container ("Cannot decode the sample tasks: " ^ e)
  | Ok tasks -> ignore (Vdom_blit.run ~container (Coalesce_web.Task_list.app ~now tasks))
