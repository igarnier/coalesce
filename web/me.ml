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
  Dom.elt "label"
    ~a:[ Dom.class_ "field" ]
    [
      Dom.txt_span label;
      Dom.input
        ~a:[ Dom.class_ cls; Dom.type_ "password"; Dom.attr "autocomplete" "off"; Dom.value value; Dom.oninput (fun s -> Set (f, s)) ]
        [];
    ]

let view m =
  let p = m.me in
  Dom.div
    ~a:[ Dom.class_ "me-page" ]
    [
      Dom.elt "h2" [ Dom.text (Handle.to_string p.handle) ];
      Dom.elt "p" ~a:[ Dom.class_ "muted" ]
        [
          Dom.text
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
      Dom.elt "h3" [ Dom.text "GitHub" ];
      Dom.elt "form"
        ~a:[ Dom.class_ "edit github-form"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Save_github)) ]
        [
          Dom.elt "label"
            ~a:[ Dom.class_ "field" ]
            [
              Dom.txt_span "Your GitHub login: your reviews on pull requests are known as yours, and reviews are asked of you there";
              Dom.input ~a:[ Dom.class_ "github-login"; Dom.value m.github; Dom.oninput (fun s -> Set_github s) ] [];
            ];
          Dom.div
            ~a:[ Dom.class_ "buttons" ]
            ([ Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Save" ] ]
            @ if m.github_saved then [ Dom.txt_span ~a:[ Dom.class_ "saved muted" ] "Saved." ] else []);
        ];
      (match p.kind with
      | V1.Principal.Agent -> Dom.elt "p" ~a:[ Dom.class_ "muted" ] [ Dom.text "Agents sign in with API tokens only." ]
      | V1.Principal.Human ->
          Dom.div
            [
              Dom.elt "h3" [ Dom.text "Password" ];
              Dom.elt "form"
                ~a:[ Dom.class_ "edit password-form"; Dom.on ~prevent_default:() "submit" (Dom.Decoder.const (Some Submit)) ]
                [
                  (match m.via with
                  | Session -> field ~cls:"current-password" ~label:"Current password" m.current Current
                  | Token ->
                      Dom.elt "p" ~a:[ Dom.class_ "muted" ]
                        [ Dom.text "Signed in with a token: no current password needed (to set a first one, or a forgotten one)." ]);
                  Dom.div
                    ~a:[ Dom.class_ "row-fields" ]
                    [
                      field ~cls:"new-password" ~label:"New password (8 characters or more)" m.password New;
                      field ~cls:"new-password-again" ~label:"Again" m.again Again;
                    ];
                  Dom.div
                    ~a:[ Dom.class_ "buttons" ]
                    ([ Dom.elt "button" ~a:[ Dom.type_ "submit"; Dom.class_ "primary"; Dom.disabled m.busy ] [ Dom.text "Set the password" ] ]
                    @
                    if m.done_ then [ Dom.txt_span ~a:[ Dom.class_ "saved muted" ] "Password set. Your other sessions have ended." ]
                    else []);
                ];
              Common.error_line m.error;
            ]);
    ]
