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
}

type msg = Set of field * string | Submit | Changed of (unit, Api.error) result

let init ~me ~via = { me; via; current = ""; password = ""; again = ""; busy = false; error = None; done_ = false }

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
