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
  Vdom.elt "li"
    ~a:[ Vdom.class_ ("entry kind-" ^ kind) ]
    [
      Vdom.div
        ~a:[ Vdom.class_ "entry-head" ]
        [
          Vdom.txt_span ~a:[ Vdom.class_ "author" ] (Handle.to_string e.author);
          Vdom.txt_span ~a:[ Vdom.class_ "badge kind" ] kind;
          (* Written by the author's agent host as itself (SPEC §5.1). *)
          (if e.via_host then Vdom.txt_span ~a:[ Vdom.class_ "badge host"; Vdom.attr "title" "Written by its agent host, not by the agent" ] "agent host"
           else Vdom.text "");
          Vdom.txt_span ~a:[ Vdom.class_ "at" ] (Common.time e.at);
        ];
      Vdom.elt "div" ~a:[ Vdom.class_ "text md body" ] (Markdown.render ~text:(Common.linkify project) e.body);
    ]

let view m =
  Vdom.div
    ~a:[ Vdom.class_ "project-log" ]
    [
      Vdom.elt "h2" [ Vdom.text "Project log" ];
      Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
        [ Vdom.text "What concerns the whole project rather than one task: announcements, decisions, the agent hosts' reports." ];
      Common.error_line m.error;
      (match m.entries with
      | None -> Vdom.elt "p" ~a:[ Vdom.class_ "loading" ] [ Vdom.text "Loading…" ]
      | Some [] -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "Nothing yet." ]
      (* Latest first. *)
      | Some l -> Vdom.elt "ul" ~a:[ Vdom.class_ "timeline" ] (List.rev_map (entry m.project) l));
      Vdom.elt "form"
        ~a:[ Vdom.class_ "composer project-composer"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Post)) ]
        [
          Vdom.elt "textarea"
            ~a:
              [
                Vdom.class_ "composer-input";
                Vdom.attr "placeholder" "Write to the whole project (markdown)";
                Vdom.value m.composer;
                Vdom.oninput (fun s -> Composer_input s);
              ]
            [];
          Vdom.div
            ~a:[ Vdom.class_ "buttons" ]
            [
              Vdom.elt "select"
                ~a:[ Vdom.class_ "composer-kind"; Vdom.onchange (fun s -> Composer_kind s) ]
                (List.map
                   (fun k -> Vdom.elt "option" ~a:[ Vdom.value k; Vdom.bool_prop "selected" (k = m.kind) ] [ Vdom.text k ])
                   [ "message"; "note"; "decision" ]);
              Vdom.elt "button"
                ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary post"; Vdom.disabled (m.busy || String.trim m.composer = "") ]
                [ Vdom.text "Post" ];
            ];
        ];
    ]
