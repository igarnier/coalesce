(* The caller's inbox (SPEC §6.3, §10.2): unread notifications of every
   project, kept up to date by the live stream (app.ml). Acknowledging one
   deletes it on the server. Pure. *)

open Coalesce_api

type msg = Ack of string list | Ack_all

(** Oldest first, as the server sends them; at most once per id (the
    stream sends the unread ones again on every reconnection). *)
let add (l : V1.Notification.t list) (n : V1.Notification.t) =
  if List.exists (fun (x : V1.Notification.t) -> x.id = n.id) l then l else l @ [ n ]

let remove l ids = List.filter (fun (n : V1.Notification.t) -> not (List.mem n.id ids)) l

(** Keep the notifications of [old] that are still in [fresh], physically. *)
let merge (old : V1.Notification.t list) (fresh : V1.Notification.t list) =
  List.map
    (fun (n : V1.Notification.t) ->
      match List.find_opt (fun (o : V1.Notification.t) -> o.id = n.id) old with Some o when o = n -> o | _ -> n)
    fresh

let request_ack ids =
  Api.request Api.POST [ "inbox"; "ack" ]
    ~body:
      (Api.Json
         (match ids with
         | None -> `Assoc [ ("all", `Bool true) ]
         | Some ids -> `Assoc [ ("ids", `List (List.map (fun i -> `String i) ids)) ]))

(* ---------- View ---------- *)

let item (n : V1.Notification.t) =
  let field k = List.assoc_opt k n.fields in
  Vdom.elt "li" ~key:n.id
    ~a:[ Vdom.class_ ("notification kind-" ^ n.kind); Vdom.attr "data-id" n.id ]
    [
      Vdom.txt_span ~a:[ Vdom.class_ "badge kind" ] (String.map (function '_' -> ' ' | c -> c) n.kind);
      (match Option.bind (field "task") (fun t -> Result.to_option (Coalesce_core.Id.of_string t)) with
      | Some id -> Common.link ~cls:"message" (Common.task_href n.project id) [ Vdom.text n.message ]
      | None -> Vdom.txt_span ~a:[ Vdom.class_ "message" ] n.message);
      Vdom.txt_span ~a:[ Vdom.class_ "project" ] n.project;
      Vdom.txt_span ~a:[ Vdom.class_ "at" ] (Common.time n.at);
      Vdom.elt "button"
        ~a:[ Vdom.type_button; Vdom.class_ "ack"; Vdom.attr "title" "Mark as read (removes it)"; Vdom.onclick (fun _ -> Ack [ n.id ]) ]
        [ Vdom.text "Mark read" ];
    ]

let view ?error (l : V1.Notification.t list) =
  Vdom.div
    ~a:[ Vdom.class_ "inbox" ]
    [
      Vdom.elt "h2"
        [
          Vdom.text "Inbox";
          (if l = [] then Vdom.text ""
           else Vdom.elt "button" ~a:[ Vdom.type_button; Vdom.class_ "ack-all"; Vdom.onclick (fun _ -> Ack_all) ] [ Vdom.text "Mark all read" ]);
        ];
      Common.error_line error;
      (match l with
      | [] -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "No unread notifications." ]
      | l -> Vdom.elt "ul" ~a:[ Vdom.class_ "notifications" ] (List.rev_map (fun n -> Vdom.memo ~key:n.V1.Notification.id item n) l));
    ]
