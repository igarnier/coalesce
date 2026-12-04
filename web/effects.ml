(* Browser effects other than HTTP requests (api.ml), as commands. Pure
   declarations: main.ml performs them. *)

open Coalesce_api

type 'msg Dom.Cmd.t +=
  | Save_token of string option
        (** Store the API token used by every request (None: forget it). Temporary,
            until the web login and session cookies exist (SPEC §1.2). *)
  | Remember_project of string  (** the project that [#/] opens next time *)
  | Set_route of Route.t  (** go to this route (changes the URL fragment) *)
  | Live_open of { on_event : V1.Live.t -> 'msg; on_closed : Api.response -> 'msg }
        (** Open the live-updates stream (GET /api/v1/events, every project of
            the caller), closing the previous one. [on_closed] gets the HTTP status
            and body when the server refuses the stream, status 200 when it ends,
            0 when the connection fails. *)
  | Live_close  (** close the stream; its [on_closed] is not called *)
  | After of int * 'msg  (** send the message after this many milliseconds *)
  | Copy of string  (** put this text on the clipboard *)
  | Set_caret of { selector : string; caret : int }
        (** After the page is drawn: focus the first element matching
            [selector] (a textarea) and put its caret at [caret], in UTF-16
            code units, as the browser counts them (e6mqzxka: after a
            mention is picked; the DOM's diff alone does not move a
            caret). *)
  | Set_page_token of string option
        (** The web session's page token, sent with every request (SPEC
            §9.2, Web sessions; jttk1nm8): kept in this origin's storage;
            None when signed out. *)
