(* The project's own log (SPEC §5.1: entries whose target is the project,
   not a task): what concerns the whole project, e.g. the agent host's
   sandbox problems, or an agent announcing an edit to a shared file. Read
   (GET .../project/entries) and appended to (POST). Pure: writes are Api
   commands that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type t = {
  project : string;
  entries : Entry.t list option;  (** oldest first; [None] while loading *)
  composer : string;
  mentions : Mentions.state;  (** the composer's caret and the members a mention notifies (e6mqzxka) *)
  kind : string;  (** note, decision or message *)
  busy : bool;
  error : string option;
}

type msg =
  | Loaded of (Entry.t list, Api.error) result
  | Refresh
  | Composer_input of string * int  (** the composer's text, and its caret in UTF-16 units *)
  | Got_mention_members of (V1.Member.t list, Api.error) result
  | Got_mention_principals of V1.Member.t list * (V1.Principal.t list, Api.error) result
  | Pick_mention of Handle.t
  | Composer_kind of string
  | Post
  | Posted of (unit, Api.error) result

let path p = [ "projects"; p; "project"; "entries" ]
let fetch p = Api.Http (Api.get (path p), fun r -> Loaded (Api.decode (J.get_list V1.Entry_json.of_json) r))
let init ~project = ({ project; entries = None; composer = ""; mentions = Mentions.init; kind = "message"; busy = false; error = None }, [ fetch project ])

let update m = function
  | Loaded (Ok l) -> ({ m with entries = Some l; error = None }, [])
  | Loaded (Error e) -> ({ m with error = Some ("Cannot load the project's log: " ^ Api.describe e) }, [])
  | Refresh -> (m, [ fetch m.project ])
  | Composer_input (s, caret) ->
      let mentions, load = Mentions.typed m.mentions ~text:s ~caret_utf16:caret in
      ({ m with composer = s; mentions }, if load then [ Api.read (Api.members m.project) (fun r -> Got_mention_members r) ] else [])
  (* As the task page's composer (Mentions.notified). *)
  | Got_mention_members (Ok l) -> (m, [ Api.read Api.principals (fun r -> Got_mention_principals (l, r)) ])
  | Got_mention_members (Error _) -> ({ m with mentions = Mentions.loaded m.mentions [] }, [])
  | Got_mention_principals (l, r) ->
      ({ m with mentions = Mentions.loaded m.mentions (Mentions.notified l (match r with Ok p -> p | Error _ -> [])) }, [])
  | Pick_mention h -> (
      match Mentions.token ~text:m.composer ~caret:(Mentions.caret m.mentions) with
      | None -> (m, [])
      | Some t ->
          let text, caret = Mentions.insert ~text:m.composer t h in
          let caret16 = Mentions.byte_to_utf16 text caret in
          let mentions, _ = Mentions.typed m.mentions ~text ~caret_utf16:caret16 in
          ({ m with composer = text; mentions }, [ Effects.Set_caret { selector = "textarea.composer-input"; caret = caret16 } ]))
  | Composer_kind k -> ({ m with kind = k }, [])
  | Post when m.busy || String.trim m.composer = "" -> (m, [])
  | Post ->
      ( { m with busy = true; error = None },
        [
          Api.Http
            ( Api.request Api.POST (path m.project)
                ~body:(Api.Json (`Assoc [ ("kind", `String m.kind); ("body", `String m.composer) ])),
              fun r -> Posted (if Api.ok r then Ok () else Error (Api.error_of_response r)) );
        ] )
  | Posted (Ok ()) -> ({ m with busy = false; composer = ""; mentions = Mentions.reset m.mentions }, [ fetch m.project ])
  | Posted (Error e) -> ({ m with busy = false; error = Some ("Cannot post: " ^ Api.describe e) }, [])

let entry project (e : Entry.t) =
  let kind = Entry.kind_to_string e.kind in
  Dom.elt "li"
    ~a:[ Dom.class_ ("entry kind-" ^ kind) ]
    [
      Dom.div
        ~a:[ Dom.class_ "entry-head" ]
        [
          Dom.txt_span ~a:[ Dom.class_ "author" ] (Handle.to_string e.author);
          Dom.txt_span ~a:[ Dom.class_ "badge kind" ] kind;
          (* Written by the author's agent host as itself (SPEC §5.1). *)
          (if e.via_host then Dom.txt_span ~a:[ Dom.class_ "badge host"; Dom.attr "title" "Written by its agent host, not by the agent" ] "agent host"
           else Dom.text "");
          Dom.txt_span ~a:[ Dom.class_ "at" ] (Common.time e.at);
        ];
      Dom.elt "div" ~a:[ Dom.class_ "text md body"; Dom.attr "dir" "auto" ] (Markdown.render ~text:(Common.linkify project) e.body);
    ]

let view m =
  Dom.div
    ~a:[ Dom.class_ "project-log" ]
    [
      Dom.elt "h2" [ Dom.text "Project log" ];
      Dom.elt "p" ~a:[ Dom.class_ "muted" ]
        [ Dom.text "What concerns the whole project rather than one task: announcements, decisions, the agent hosts' reports." ];
      Common.error_line m.error;
      (match m.entries with
      | None -> Dom.elt "p" ~a:[ Dom.class_ "loading" ] [ Dom.text "Loading…" ]
      | Some [] -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "Nothing yet." ]
      (* Latest first. *)
      | Some l -> Dom.elt "ul" ~a:[ Dom.class_ "timeline" ] (List.rev_map (entry m.project) l));
      Dom.elt "form"
        ~a:[ Dom.class_ "composer project-composer"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Post)) ]
        [
          Dom.elt "textarea"
            ~a:
              [
                Dom.class_ "composer-input";
                Dom.attr "placeholder" "Write to the whole project (markdown)";
                Dom.value m.composer;
                Dom.on "input" (Mentions.decoder (fun s c -> Composer_input (s, c)));
                Dom.on "keyup" (Mentions.decoder (fun s c -> Composer_input (s, c)));
                Dom.on "click" (Mentions.decoder (fun s c -> Composer_input (s, c)));
              ]
            [];
          Mentions.view m.mentions ~text:m.composer ~pick:(fun h -> Pick_mention h);
          Dom.div
            ~a:[ Dom.class_ "buttons" ]
            [
              Dom.elt "select"
                ~a:[ Dom.class_ "composer-kind"; Dom.onchange (fun s -> Composer_kind s) ]
                (List.map
                   (fun k -> Dom.elt "option" ~a:[ Dom.value k; Dom.bool_prop "selected" (k = m.kind) ] [ Dom.text k ])
                   [ "message"; "note"; "decision" ]);
              Dom.elt "button"
                ~a:[ Dom.type_ "submit"; Dom.class_ "primary post"; Dom.disabled (m.busy || String.trim m.composer = "") ]
                [ Dom.text "Post" ];
            ];
        ];
    ]
