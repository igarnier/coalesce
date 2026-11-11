(* Browser effects other than HTTP requests (api.ml), as commands. Pure
   declarations: main.ml performs them. *)

type 'msg Vdom.Cmd.t +=
  | Save_token of string option
        (** Store the API token used by every request (None: forget it). Temporary,
            until the web login and session cookies exist (SPEC §1.2). *)
  | Remember_project of string  (** the project that [#/] opens next time *)
  | Set_route of Route.t  (** go to this route (changes the URL fragment) *)
