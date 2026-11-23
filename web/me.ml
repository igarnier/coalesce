(* The caller's own page (#/me, SPEC §10.2): who they are, how they are
   signed in, and, for a human, setting their password (PUT
   /principals/{h}/password). From a web session the current password is
   required; signed in with a token (a first password, or a forgotten
   one), it is not. Changing it ends the caller's other sessions (§9.2).
   Pure: the write is an Api command that app.ml lifts. *)

open Coalesce_core
open Coalesce_api

type via = Token | Session

type field = Current | New | Again

type t = {
  me : V1.Principal.t;
  via : via;
  current : string;
  password : string;
  again : string;
  busy : bool;
  error : string option;
  done_ : bool;
  github : string;  (** the GitHub login field *)
  github_saved : bool;
}

type msg =
  | Set of field * string
  | Submit
  | Changed of (unit, Api.error) result
  | Set_github of string
  | Save_github
  | Github_saved of (V1.Principal.t, Api.error) result

let init ~me ~via =
  {
    me;
    via;
    current = "";
    password = "";
    again = "";
    busy = false;
    error = None;
    done_ = false;
    github = Option.value me.V1.Principal.github ~default:"";
    github_saved = false;
  }

let update m = function
  | Set (f, v) ->
      ( (match f with
        | Current -> { m with current = v }
        | New -> { m with password = v }
        | Again -> { m with again = v }),
        [] )
  | Submit when m.busy -> (m, [])
  | Submit ->
      if m.via = Session && m.current = "" then ({ m with error = Some "Your current password is required."; done_ = false }, [])
      else if m.password <> m.again then ({ m with error = Some "The two new passwords differ."; done_ = false }, [])
      else
        (* The server checks the length (8 to 1024 bytes). *)
        let body =
          `Assoc
            ([ ("password", `String m.password) ] @ if m.current = "" then [] else [ ("current_password", `String m.current) ])
        in
        ( { m with busy = true; error = None; done_ = false },
          [
            Api.Http
              ( Api.request Api.PUT [ "principals"; Handle.to_string m.me.handle; "password" ] ~body:(Api.Json body),
                fun r -> Changed (if Api.ok r then Ok () else Error (Api.error_of_response r)) );
          ] )
  | Set_github s -> ({ m with github = s; github_saved = false }, [])
  | Save_github when m.busy -> (m, [])
  | Save_github -> (
      let s = String.trim m.github in
      let check = if s = "" then Ok None else Result.map Option.some (V1.Principal.check_github s) in
      match check with
      | Error e -> ({ m with error = Some e }, [])
      | Ok login ->
          ( { m with busy = true; error = None; github_saved = false },
            [
              Api.Http
                ( Api.request Api.PATCH [ "principals"; Handle.to_string m.me.handle ]
                    ~body:(Api.Json (`Assoc [ ("github", match login with Some l -> `String l | None -> `Null) ])),
                  fun r -> Github_saved (Api.decode V1.Principal.of_json r) );
            ] ))
  | Github_saved (Ok p) ->
      ({ m with busy = false; me = p; github = Option.value p.github ~default:""; github_saved = true }, [])
  | Github_saved (Error e) -> ({ m with busy = false; error = Some (Api.describe e) }, [])
  | Changed (Ok ()) -> ({ m with busy = false; done_ = true; current = ""; password = ""; again = "" }, [])
  | Changed (Error e) ->
      let error =
        match List.assoc_opt "reason" e.details with
        | Some (`String "current_password") -> "Your current password is wrong."
        | _ -> Api.describe e
      in
      ({ m with busy = false; error = Some error }, [])

(* ---------- View ---------- *)

let field ~cls ~label value f =
  Vdom.elt "label"
    ~a:[ Vdom.class_ "field" ]
    [
      Vdom.txt_span label;
      Vdom.input
        ~a:[ Vdom.class_ cls; Vdom.type_ "password"; Vdom.attr "autocomplete" "off"; Vdom.value value; Vdom.oninput (fun s -> Set (f, s)) ]
        [];
    ]

let view m =
  let p = m.me in
  Vdom.div
    ~a:[ Vdom.class_ "me-page" ]
    [
      Vdom.elt "h2" [ Vdom.text (Handle.to_string p.handle) ];
      Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
        [
          Vdom.text
            (String.concat ""
               [
                 (if p.display_name = "" then "" else p.display_name ^ ", ");
                 V1.Principal.kind_to_string p.kind;
                 (match p.sponsor with Some s -> ", sponsored by " ^ Handle.to_string s | None -> "");
                 (if p.server_admin then ", server admin" else "");
                 ". Signed in ";
                 (match m.via with Session -> "with your password" | Token -> "with an API token");
                 ".";
               ]);
        ];
      Vdom.elt "h3" [ Vdom.text "GitHub" ];
      Vdom.elt "form"
        ~a:[ Vdom.class_ "edit github-form"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Save_github)) ]
        [
          Vdom.elt "label"
            ~a:[ Vdom.class_ "field" ]
            [
              Vdom.txt_span "Your GitHub login: your reviews on pull requests are known as yours, and reviews are asked of you there";
              Vdom.input ~a:[ Vdom.class_ "github-login"; Vdom.value m.github; Vdom.oninput (fun s -> Set_github s) ] [];
            ];
          Vdom.div
            ~a:[ Vdom.class_ "buttons" ]
            ([ Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Save" ] ]
            @ if m.github_saved then [ Vdom.txt_span ~a:[ Vdom.class_ "saved muted" ] "Saved." ] else []);
        ];
      (match p.kind with
      | V1.Principal.Agent -> Vdom.elt "p" ~a:[ Vdom.class_ "muted" ] [ Vdom.text "Agents sign in with API tokens only." ]
      | V1.Principal.Human ->
          Vdom.div
            [
              Vdom.elt "h3" [ Vdom.text "Password" ];
              Vdom.elt "form"
                ~a:[ Vdom.class_ "edit password-form"; Vdom.on ~prevent_default:() "submit" (Vdom.Decoder.const (Some Submit)) ]
                [
                  (match m.via with
                  | Session -> field ~cls:"current-password" ~label:"Current password" m.current Current
                  | Token ->
                      Vdom.elt "p" ~a:[ Vdom.class_ "muted" ]
                        [ Vdom.text "Signed in with a token: no current password needed (to set a first one, or a forgotten one)." ]);
                  Vdom.div
                    ~a:[ Vdom.class_ "row-fields" ]
                    [
                      field ~cls:"new-password" ~label:"New password (8 characters or more)" m.password New;
                      field ~cls:"new-password-again" ~label:"Again" m.again Again;
                    ];
                  Vdom.div
                    ~a:[ Vdom.class_ "buttons" ]
                    ([ Vdom.elt "button" ~a:[ Vdom.type_ "submit"; Vdom.class_ "primary"; Vdom.disabled m.busy ] [ Vdom.text "Set the password" ] ]
                    @
                    if m.done_ then [ Vdom.txt_span ~a:[ Vdom.class_ "saved muted" ] "Password set. Your other sessions have ended." ]
                    else []);
                ];
              Common.error_line m.error;
            ]);
    ]
