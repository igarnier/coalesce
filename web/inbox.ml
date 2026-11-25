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

(** The inbox as [fresh] (the server's answer) has it, keeping the
    notifications of [old] that are still in it, physically; and those that
    came on the live stream since that answer was asked ([live]) and are
    not in it yet (frpf4jfv: one arriving while the GET was in flight was
    dropped until the next fetch). *)
let merge ?(live = []) (old : V1.Notification.t list) (fresh : V1.Notification.t list) =
  let kept =
    List.map
      (fun (n : V1.Notification.t) ->
        match List.find_opt (fun (o : V1.Notification.t) -> o.id = n.id) old with Some o when o = n -> o | _ -> n)
      fresh
  in
  kept @ List.filter (fun (n : V1.Notification.t) -> not (List.exists (fun (f : V1.Notification.t) -> f.id = n.id) fresh)) live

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
  Dom.elt "li" ~key:n.id
    ~a:[ Dom.class_ ("notification kind-" ^ V1.Notification.kind_to_string n.kind); Dom.attr "data-id" n.id ]
    [
      Dom.txt_span ~a:[ Dom.class_ "badge kind" ] (String.map (function '_' -> ' ' | c -> c) (V1.Notification.kind_to_string n.kind));
      (match Option.bind (field "task") (fun t -> Result.to_option (Coalesce_core.Id.of_string t)) with
      | Some id -> Common.link ~cls:"message" (Common.task_href n.project id) [ Dom.text n.message ]
      | None -> Dom.txt_span ~a:[ Dom.class_ "message" ] n.message);
      Dom.txt_span ~a:[ Dom.class_ "project" ] n.project;
      Dom.txt_span ~a:[ Dom.class_ "at" ] (Common.time n.at);
      Dom.elt "button"
        ~a:[ Dom.type_button; Dom.class_ "ack"; Dom.attr "title" "Mark as read (removes it)"; Dom.onclick (fun _ -> Ack [ n.id ]) ]
        [ Dom.text "Mark read" ];
    ]

let view ?error (l : V1.Notification.t list) =
  Dom.div
    ~a:[ Dom.class_ "inbox" ]
    [
      Dom.elt "h2"
        [
          Dom.text "Inbox";
          (if l = [] then Dom.text ""
           else Dom.elt "button" ~a:[ Dom.type_button; Dom.class_ "ack-all"; Dom.onclick (fun _ -> Ack_all) ] [ Dom.text "Mark all read" ]);
        ];
      Common.error_line error;
      (match l with
      | [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "No unread notifications." ]
      | l -> Dom.elt "ul" ~a:[ Dom.class_ "notifications" ] (List.rev_map (fun n -> Dom.memo ~key:n.V1.Notification.id item n) l));
    ]
