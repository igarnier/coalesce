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
  kind : string;  (** note, decision or message *)
  busy : bool;
  error : string option;
}

type msg =
  | Loaded of (Entry.t list, Api.error) result
  | Refresh
  | Composer_input of string
  | Composer_kind of string
  | Post
  | Posted of (unit, Api.error) result

let path p = [ "projects"; p; "project"; "entries" ]
let fetch p = Api.Http (Api.get (path p), fun r -> Loaded (Api.decode (J.get_list V1.Entry_json.of_json) r))
let init ~project = ({ project; entries = None; composer = ""; kind = "message"; busy = false; error = None }, [ fetch project ])

let update m = function
  | Loaded (Ok l) -> ({ m with entries = Some l; error = None }, [])
  | Loaded (Error e) -> ({ m with error = Some ("Cannot load the project's log: " ^ Api.describe e) }, [])
  | Refresh -> (m, [ fetch m.project ])
  | Composer_input s -> ({ m with composer = s }, [])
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
  | Posted (Ok ()) -> ({ m with busy = false; composer = "" }, [ fetch m.project ])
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
                Dom.oninput (fun s -> Composer_input s);
              ]
            [];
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
