(* The coalesce command-line interface (SPEC §10.1). Never interactive;
   [--json] prints API v1 representations; exit codes are those of §10.1. *)

open Cmdliner
open Cmdliner.Term.Syntax
open Coalesce_core
open Coalesce_api
open V1
module C = Coalesce_client.Client

(* ---------- The terminal (n230e9a9) ---------- *)

(* What this program writes goes through Shown: [say] to stdout, [err] to
   stderr, [raw_for_scripts] only for what a script reads as it is (a
   token, a file to a pipe). The standard printers are shadowed below by
   uncallable stubs, so that a print of a string from the board, or from
   outside, does not compile. *)
let say t = Stdlib.print_string (Shown.to_string t)
let err t = Stdlib.prerr_string (Shown.to_string t)
let raw_for_scripts s = Stdlib.print_string s
let lit = Shown.literal
let esc = Shown.inline
let nl = lit "\n"
let line parts = say (Shown.concat Shown.empty (parts @ [ nl ]))
let eline parts = err (Shown.concat Shown.empty (parts @ [ nl ]))

type use_say = Use_say_err_or_raw_for_scripts

let print_string (_ : use_say) = ()
let print_endline (_ : use_say) = ()
let print_newline (_ : use_say) = ()
let prerr_string (_ : use_say) = ()
let prerr_endline (_ : use_say) = ()

module Printf = struct
  include Stdlib.Printf

  let printf (_ : use_say) = ()
  let eprintf (_ : use_say) = ()
end

module Format = struct
  include Stdlib.Format

  let printf (_ : use_say) = ()
  let eprintf (_ : use_say) = ()
end

(* ---------- Errors and exit codes ---------- *)

exception Exit_with of int

let die code fmt =
  Printf.ksprintf
    (fun s ->
      eline [ lit "coalesce: "; esc s ];
      raise (Exit_with code))
    fmt

let usage fmt = die 2 fmt

let exit_code = function
  | C.Api e -> (
      match e.status with
      | 400 -> 2
      | 401 | 403 -> 6
      | 404 -> 3
      | 409 | 412 | 423 -> 4
      | 422 -> 5
      | _ -> 1)
  | C.Transport _ -> 7
  | C.Decode _ -> 1

let error_details = function
  | C.Api { details; _ } ->
      List.concat_map
        (fun (k, v) ->
          match (k, v) with
          | "violations", `List vs ->
              List.filter_map (fun v -> match J.member "message" v with Some (`String m) -> Some ("  " ^ m) | _ -> None) vs
          | "problems", `List ps -> List.filter_map (function `String p -> Some ("  " ^ p) | _ -> None) ps
          | _ -> [])
        details
  | _ -> []

let ok = function
  | Ok x -> x
  | Error e ->
      let summary = Format.asprintf "coalesce: %a" C.pp_error e in
      eline [ esc summary ];
      (* Details already quoted in the summary line add nothing. *)
      let contains line = Option.is_some (Stringext.find_from summary ~pattern:(String.trim line)) in
      List.iter (fun l -> if not (contains l) then eline [ esc l ]) (error_details e);
      raise (Exit_with (exit_code e))

let run f =
  match f () with
  | () -> 0
  | exception Exit_with n -> n
  | exception Failure m ->
      eline [ lit "coalesce: "; esc m ];
      1
  | exception Sys_error m ->
      eline [ lit "coalesce: "; esc m ];
      1

(* ---------- Common options ---------- *)

(* A token read from a file, or from standard input ("-"), so that it is
   in no process's arguments nor the shell's history (f9zafw5z). From a
   terminal, the echo is off while it is read, so that a pasted token is
   not on the screen either (and on again after, an interrupt included);
   one line on stderr says so. The content, less one final newline, is the
   token. *)
let read_token_file f =
  let trim s =
    let s = if String.ends_with ~suffix:"\n" s then String.sub s 0 (String.length s - 1) else s in
    if String.ends_with ~suffix:"\r" s then String.sub s 0 (String.length s - 1) else s
  in
  let without_echo read =
    let fd = Unix.stdin in
    let saved = Unix.tcgetattr fd in
    let restore () = try Unix.tcsetattr fd Unix.TCSANOW saved with Unix.Unix_error _ -> () in
    (* Every signal that ends the process restores the echo first: an
       interrupt, and a kill, a closed terminal or a quit (128 + the
       signal's number, as a shell reports it). *)
    let ending = [ (Sys.sigint, 2); (Sys.sigterm, 15); (Sys.sighup, 1); (Sys.sigquit, 3) ] in
    let previous =
      List.map
        (fun (s, n) -> (s, Sys.signal s (Sys.Signal_handle (fun _ -> restore (); Stdlib.prerr_newline (); Stdlib.exit (128 + n)))))
        ending
    in
    Unix.tcsetattr fd Unix.TCSANOW { saved with Unix.c_echo = false };
    Fun.protect
      ~finally:(fun () ->
        restore ();
        List.iter (fun (s, h) -> Sys.set_signal s h) previous;
        Stdlib.prerr_newline ())
      read
  in
  match
    if f = "-" then
      if Unix.isatty Unix.stdin then (
        Stdlib.prerr_string "coalesce: reading the token from standard input (not shown): ";
        Stdlib.flush Stdlib.stderr;
        without_echo (fun () -> Option.value (In_channel.input_line Stdlib.stdin) ~default:""))
      else In_channel.input_all Stdlib.stdin
    else In_channel.with_open_bin f In_channel.input_all
  with
  | exception Sys_error m -> Error m
  | s -> ( match trim s with "" -> Error ("no token in " ^ if f = "-" then "standard input" else f) | t -> Ok t)

type common = { conf : Conf.t; json : bool; token_error : string option }

(* Where a token is needed: a --token-file that gave none is a usage
   error there (not while the options are parsed, which cmdliner would
   report as an internal error). *)
let need_token c = Option.iter (fun m -> usage "--token-file: %s" m) c.token_error

let common =
  let docs = Manpage.s_common_options in
  let+ server =
    Arg.(value & opt (some string) None & info [ "server" ] ~docs ~docv:"URL" ~doc:"Server URL (or $(b,COALESCE_SERVER)).")
  and+ token =
    Arg.(
      value
      & opt (some string) None
      & info [ "token" ] ~docs ~docv:"TOKEN"
          ~doc:
            "API token. Prefer $(b,--token-file) or $(b,COALESCE_TOKEN): a token here is visible to other local users \
             (in the process list) and kept in your shell's history.")
  and+ token_file =
    Arg.(
      value
      & opt (some string) None
      & info [ "token-file" ] ~docs ~docv:"FILE"
          ~doc:
            "Read the API token from $(docv), or from standard input when $(docv) is $(b,-) (from a terminal, without \
             echoing it): in no process's arguments nor your shell's history.")
  and+ project =
    Arg.(value & opt (some string) None & info [ "p"; "project" ] ~docs ~docv:"PROJECT" ~doc:"Project id (or $(b,COALESCE_PROJECT)).")
  and+ json =
    Arg.(value & flag & info [ "json" ] ~docs ~doc:"Print API v1 JSON representations (or $(b,COALESCE_OUTPUT=json)).")
  in
  let token, token_error =
    match (token, token_file) with
    | Some _, Some _ -> (None, Some "give either --token or --token-file, not both")
    | Some t, None ->
        eline
          [
            lit
              "coalesce: warning: a token on the command line is visible to other local users and kept in your \
               shell's history; use --token-file or COALESCE_TOKEN";
          ];
        (Some t, None)
    | None, Some f -> ( match read_token_file f with Ok t -> (Some t, None) | Error m -> (None, Some m))
    | None, None -> (None, None)
  in
  { conf = Conf.resolve ~server ~token ~project; json = json || Sys.getenv_opt "COALESCE_OUTPUT" = Some "json"; token_error }

let with_client c f =
  need_token c;
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let server =
    match c.conf.server with
    | Some s -> s
    | None -> usage "no server configured: use --server, COALESCE_SERVER or `coalesce login`"
  in
  f (C.make ~sw ~net:(Eio.Stdenv.net env) ~server ?token:c.conf.token ())

let project c =
  match c.conf.project with
  | Some p -> p
  | None -> usage "no project selected: use --project, COALESCE_PROJECT or `coalesce login --project`"

(* Scripts pipe it to terminals too: escaped (Shown.json), the same JSON. *)
let print_json j = line [ lit (Shown.json (J.to_pretty_string j)) ]



let read_text = function
  | "-" -> In_channel.input_all stdin
  | path -> In_channel.with_open_bin path In_channel.input_all

let text_arg ~name ~doc =
  let+ inline = Arg.(value & opt (some string) None & info [ name ] ~docv:"TEXT" ~doc)
  and+ file =
    Arg.(value & opt (some string) None & info [ name ^ "-file" ] ~docv:"FILE" ~doc:(doc ^ " Read from $(docv) ($(b,-) for stdin)."))
  in
  match (inline, file) with
  | Some _, Some _ -> Some (Error (Printf.sprintf "--%s and --%s-file are exclusive" name name))
  | Some s, None -> Some (Ok s)
  | None, Some f -> Some (Ok (read_text f))
  | None, None -> None

let get_text = function Some (Error e) -> usage "%s" e | Some (Ok s) -> Some s | None -> None

let task_arg ?(pos = 0) ?(docv = "TASK") () =
  let n = pos in
  Arg.(required & pos n (some string) None & info [] ~docv ~doc:"Task id or unique prefix (at least 4 characters).")

let etag_arg =
  Arg.(value & opt (some string) None & info [ "if-match" ] ~docv:"ETAG" ~doc:"Only apply if the task's etag is $(docv).")

let parse_handle s = match Handle.of_string s with Ok h -> h | Error e -> usage "%s" e
let parse_date s = match Date.of_string s with Ok d -> d | Error e -> usage "%s" e

let parse_priority s =
  match Task.priority_of_string s with Ok p -> p | Error e -> usage "%s" e

let parse_kv s =
  match String.index_opt s '=' with
  | Some i -> (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))
  | None -> usage "expected KEY=VALUE, got %S" s

let parse_link s =
  let rel, target = parse_kv s in
  match Task.link_rel_of_string rel with
  | Ok rel -> { Task.rel; target }
  | Error e -> usage "%s" e

let split_commas s = List.filter (( <> ) "") (List.map String.trim (String.split_on_char ',' s))

let me client = (ok (C.whoami client)).handle

let owner_of client = function
  | None -> None
  | Some "me" -> Some (me client)
  | Some h -> Some (parse_handle h)

let print_write c (r : Write_result.t) =
  if c.json then print_json (Write_result.to_json r)
  else
    match (r.revision, r.task) with
    | None, Some v -> Render.out (Shown.( ^ ) (Shown.literal "no change: ") (Shown.( ^ ) (Render.task_line v) Render.nl))
    | None, None -> line [ lit "no change" ]
    | Some rev, Some v -> Render.out (Shown.concat (Shown.literal " ") [ Shown.inline (String.sub rev 0 8); Shown.( ^ ) (Render.task_line v) Render.nl ])
    | Some rev, None -> line [ lit (Printf.sprintf "%s deleted" (String.sub rev 0 8)) ]

let print_revision c rev =
  if c.json then print_json (J.obj J.[ "revision" @: (match rev with Some r -> string r | None -> `Null) ])
  else line [ lit (match rev with Some r -> String.sub r 0 8 | None -> "no change") ]

(* A log target: a task, or the word "project" (never a valid id). *)
let target_arg ?(pos = 0) () =
  let n = pos in
  Arg.(required & pos n (some string) None & info [] ~docv:"TARGET" ~doc:"A task id or prefix, or $(b,project).")

let resolve_target client p = function
  | "project" -> Entry.Project
  | s -> Entry.Task (ok (C.resolve client p s))

let cmd name ~doc term = Cmd.v (Cmd.info name ~doc) term

(* ---------- login, whoami ---------- *)

let login =
  cmd "login" ~doc:"Check and save the server, token and default project to the config file."
  @@ let+ c = common in
     run @@ fun () ->
     let server = match c.conf.server with Some s -> s | None -> usage "--server is required" in
     need_token c;
     let token = match c.conf.token with Some t -> t | None -> usage "--token-file (or --token) is required" in
     with_client c (fun client ->
         let versions = ok (C.versions client) in
         if not (List.mem V1.version versions) then die 1 "the server does not support API %s" V1.version;
         let p = ok (C.whoami client) in
         Option.iter (fun pid -> ignore (ok (C.project client pid))) c.conf.project;
         Conf.save { server = Some server; token = Some token; project = c.conf.project };
         line [ lit "logged in to "; esc server; lit (" as " ^ Handle.to_string p.handle ^ "; saved to "); esc (Conf.path ()) ])

let whoami =
  cmd "whoami" ~doc:"Show the authenticated principal."
  @@ let+ c = common in
     run @@ fun () ->
     with_client c (fun client ->
         let p = ok (C.whoami client) in
         if c.json then print_json (Principal.to_json p)
         else
           line
             [
               lit
                 (Printf.sprintf "%s (%s%s) " (Handle.to_string p.handle) (Principal.kind_to_string p.kind)
                    (if p.server_admin then ", server admin" else ""));
               esc p.display_name;
             ])

(* ---------- projects, members, principals, tokens ---------- *)

let project_cmds =
  let ls =
    cmd "ls" ~doc:"List your projects."
    @@ let+ c = common in
       run @@ fun () ->
       with_client c (fun client ->
           let l = ok (C.projects client) in
           if c.json then
             print_json
               (J.list
                  (fun (p : C.project_entry) ->
                    J.obj J.[ "id" @: string p.id; "name" @: string p.name; "role" @: Role.to_json p.role ])
                  l)
           else
             List.iter (fun (p : C.project_entry) -> line [ lit (Printf.sprintf "%-20s %-8s " p.id (Role.to_string p.role)); esc p.name ]) l)
  in
  let create =
    cmd "create" ~doc:"Create a project (server admins)."
    @@ let+ c = common
       and+ pid = Arg.(required & pos 0 (some string) None & info [] ~docv:"ID")
       and+ name = Arg.(required & opt (some string) None & info [ "name" ] ~docv:"NAME") in
       run @@ fun () ->
       with_client c (fun client ->
           let p = ok (C.create_project client ~id:pid ~name) in
           line [ lit "created project "; esc p.id ])
  in
  let show =
    cmd "show" ~doc:"Show the current project."
    @@ let+ c = common
       and+ warnings =
         Arg.(value & flag & info [ "warnings" ] ~doc:"Also its warnings (SPEC §3.6, W1–W5): allowed, but worth a look.")
       in
       run @@ fun () ->
       with_client c (fun client ->
           let p = ok (C.project ~warnings client (project c)) in
           if c.json then print_json (Project_info.to_json p)
           else begin
             line
               [
                 lit (p.id ^ " (");
                 esc p.name;
                 lit (Printf.sprintf "), your role: %s, revision %s" (Role.to_string p.role) (Option.value p.revision ~default:"-"));
               ];
             Option.iter
               (fun (r : Project_info.repository) ->
                 line [ lit "repository: "; esc r.url; lit " ("; esc r.kind; lit "), branch "; esc r.branch ])
               p.repository;
             if p.reviewers <> [] then
               line [ lit ("reviewers: " ^ String.concat ", " (List.map Handle.to_string p.reviewers)) ];
             if p.problems <> [] then begin
               line [ lit "The store is read-only until these problems are fixed:" ];
               List.iter (fun s -> line [ lit "  "; esc s ]) p.problems
             end;
             if warnings then
               match p.warnings with
               | [] -> line [ lit "no warnings" ]
               | l ->
                   line [ lit "Warnings (allowed, worth a look):" ];
                   List.iter (fun s -> line [ lit "  "; esc s ]) l
           end)
  in
  let set =
    cmd "set"
      ~doc:
        "Set the current project's settings (project admins): its code repository (SPEC §7), its reviewers (§10.4), \
         its artifact limit (§5.2)."
    @@ let+ c = common
       and+ url =
         Arg.(
           value
           & opt (some string) None
           & info [ "repository" ] ~docv:"URL" ~doc:"The project's git repository, as git accepts it (https, ssh, scp-like).")
       and+ branch =
         Arg.(value & opt string "main" & info [ "branch" ] ~docv:"BRANCH" ~doc:"Its base branch (with $(b,--repository)).")
       and+ none = Arg.(value & flag & info [ "no-repository" ] ~doc:"Remove the project's repository.")
       and+ reviewers =
         Arg.(
           value
           & opt (some (list string)) None
           & info [ "reviewers" ] ~docv:"H1,H2"
               ~doc:"The principals asked to review every pull request (members of the project).")
       and+ no_reviewers = Arg.(value & flag & info [ "no-reviewers" ] ~doc:"No reviewers.")
       and+ max_artifacts =
         Arg.(
           value
           & opt (some int) None
           & info [ "max-artifacts" ] ~docv:"N"
               ~doc:"Artifacts a task (or the project) may have at most, 1 to 100000 (default 1000).") in
       run @@ fun () ->
       let r =
         match (url, none) with
         | Some _, true -> usage "--repository and --no-repository exclude each other"
         | Some url, false -> Some (Some { Project_info.kind = "git"; url; branch })
         | None, true -> Some None
         | None, false -> None
       in
       let rv =
         match (reviewers, no_reviewers) with
         | Some _, true -> usage "--reviewers and --no-reviewers exclude each other"
         | Some l, false -> Some (List.map parse_handle l)
         | None, true -> Some []
         | None, false -> None
       in
       if r = None && rv = None && max_artifacts = None then
         usage
           "nothing to set: give --repository URL [--branch B], --no-repository, --reviewers, --no-reviewers or \
            --max-artifacts N";
       with_client c (fun client ->
           let last = ref None in
           Option.iter (fun r -> last := Some (ok (C.set_repository client (project c) r))) r;
           Option.iter (fun l -> last := Some (ok (C.set_reviewers client (project c) l))) rv;
           Option.iter (fun n -> last := Some (ok (C.set_max_artifacts client (project c) n))) max_artifacts;
           Option.iter
             (fun (p : Project_info.t) ->
               if c.json then print_json (Project_info.to_json p)
               else (
                 (match p.repository with
                 | Some r -> line [ lit (p.id ^ ": repository "); esc r.url; lit ", branch "; esc r.branch ]
                 | None -> line [ esc p.id; lit ": no repository" ]);
                 Printf.ksprintf (fun s -> line [ lit s ]) "reviewers: %s"
                   (match p.reviewers with [] -> "none" | l -> String.concat ", " (List.map Handle.to_string l));
                 Printf.ksprintf (fun s -> line [ lit s ]) "max artifacts: %d" p.max_artifacts))
             !last)
  in
  (ls, create, show, set)

(* Who takes the open tasks of someone leaving a project (SPEC §1.3). *)
let reassign_to_arg =
  Arg.(
    value
    & opt (some string) None
    & info [ "reassign-to" ] ~docv:"HANDLE"
        ~doc:"Who takes the open tasks of the principal leaving (removed, made a viewer, disabled).")

let member_cmds =
  let ls =
    cmd "ls" ~doc:"List the members of the project."
    @@ let+ c = common in
       run @@ fun () ->
       with_client c (fun client ->
           let l = ok (C.members client (project c)) in
           if c.json then print_json (J.list Member.to_json l)
           else List.iter (fun (m : Member.t) -> line [ lit (Printf.sprintf "%-20s %s" (Handle.to_string m.handle) (Role.to_string m.role)) ]) l)
  in
  let set =
    cmd "set" ~doc:"Add a member or change their role (project admins)."
    @@ let+ c = common
       and+ h = Arg.(required & pos 0 (some string) None & info [] ~docv:"HANDLE")
       and+ role = Arg.(required & pos 1 (some (enum [ ("viewer", Role.Viewer); ("member", Role.Member); ("admin", Role.Admin) ])) None & info [] ~docv:"ROLE")
       and+ reassign_to = reassign_to_arg in
       run @@ fun () ->
       with_client c (fun client ->
           ignore (ok (C.set_member ?reassign_to:(Option.map parse_handle reassign_to) client (project c) (parse_handle h) role)))
  in
  let rm =
    cmd "rm"
      ~doc:
        "Remove a member (project admins). It stops watching and reviewing, its questions go back to their askers; \
         its open tasks need someone to take them ($(b,--reassign-to))."
    @@ let+ c = common and+ h = Arg.(required & pos 0 (some string) None & info [] ~docv:"HANDLE") and+ reassign_to = reassign_to_arg in
       run @@ fun () ->
       with_client c (fun client ->
           ok (C.remove_member ?reassign_to:(Option.map parse_handle reassign_to) client (project c) (parse_handle h)))
  in
  (ls, set, rm)

let principal_cmds =
  let ls =
    cmd "ls" ~doc:"List principals."
    @@ let+ c = common in
       run @@ fun () ->
       with_client c (fun client ->
           let l = ok (C.principals client) in
           if c.json then print_json (J.list Principal.to_json l)
           else
             (* With presence (§9.2): which agent hosts run, where. *)
             let presence = match C.presence client with Ok l -> l | Error _ -> [] in
             List.iter
               (fun (p : Principal.t) ->
                 let where =
                   match List.find_opt (fun (x : Presence.t) -> Handle.equal x.handle p.handle) presence with
                   | Some x when x.online -> Printf.sprintf " [online: %s]" x.host
                   | Some x -> Printf.sprintf " [offline since %s]" (Timestamp.to_string x.last_seen)
                   | None -> ""
                 in
                 line
                   [
                     lit (Printf.sprintf "%-20s %-6s " (Handle.to_string p.handle) (Principal.kind_to_string p.kind));
                     esc p.display_name;
                     (match p.github with Some g -> Shown.concat Shown.empty [ lit " (GitHub "; esc g; lit ")" ] | None -> Shown.empty);
                     lit (if p.disabled then " (disabled)" else "");
                     esc where;
                   ])
               l)
  in
  let add =
    cmd "add" ~doc:"Add a principal (server admins)."
    @@ let+ c = common
       and+ h = Arg.(required & pos 0 (some string) None & info [] ~docv:"HANDLE")
       and+ kind = Arg.(value & opt (enum [ ("human", Principal.Human); ("agent", Principal.Agent) ]) Principal.Human & info [ "kind" ] ~doc:"$(b,human) or $(b,agent).")
       and+ name = Arg.(value & opt (some string) None & info [ "name" ] ~docv:"NAME" ~doc:"Display name.")
       and+ sponsor = Arg.(value & opt (some string) None & info [ "sponsor" ] ~docv:"HANDLE" ~doc:"Human accountable for an agent.")
       and+ profile = Arg.(value & opt (some string) None & info [ "profile" ] ~docv:"PROFILE" ~doc:"An agent's profile: how it runs (see $(b,coalesce profile)).") in
       run @@ fun () ->
       with_client c (fun client ->
           let p =
            ok (C.add_principal client ~handle:(parse_handle h) ~kind ?display_name:name ?sponsor:(Option.map parse_handle sponsor) ?profile ())
           in
           line [ lit ("added " ^ Handle.to_string p.handle) ])
  in
  let set =
    cmd "set"
      ~doc:
        "Set or remove an agent's profile (server admins, or the agent's sponsor), or a principal's GitHub login (also \
         the principal itself)."
    @@ let+ c = common
       and+ h = Arg.(required & pos 0 (some string) None & info [] ~docv:"HANDLE")
       and+ profile = Arg.(value & opt (some string) None & info [ "profile" ] ~docv:"PROFILE" ~doc:"The profile.")
       and+ none = Arg.(value & flag & info [ "no-profile" ] ~doc:"Remove its profile.")
       and+ github =
         Arg.(value & opt (some string) None & info [ "github" ] ~docv:"LOGIN" ~doc:"Its GitHub login (reviews, SPEC §9.2).")
       and+ no_github = Arg.(value & flag & info [ "no-github" ] ~doc:"Remove its GitHub login.")
       and+ disable =
         Arg.(
           value & flag
           & info [ "disable" ]
               ~doc:
                 "Disable it (server admins): it leaves every project at once (its open tasks need someone to take \
                  them: $(b,--reassign-to)), and its tokens and sessions stop working.")
       and+ enable = Arg.(value & flag & info [ "enable" ] ~doc:"Enable it again (server admins).")
       and+ sponsor =
         Arg.(
           value
           & opt (some string) None
           & info [ "sponsor" ] ~docv:"HANDLE"
               ~doc:"An agent's sponsor (server admins): an existing, enabled human, accountable for it.")
       and+ reassign_to = reassign_to_arg in
       run @@ fun () ->
       with_client c (fun client ->
           let h = parse_handle h in
           let show (p : Principal.t) =
             line
               [
                 lit (Handle.to_string p.handle ^ ": ");
                 (match p.profile with Some x -> Shown.( ^ ) (lit "profile ") (esc x) | None -> lit "no profile");
                 lit ", ";
                 (match p.github with Some g -> Shown.( ^ ) (lit "GitHub ") (esc g) | None -> lit "no GitHub login");
               ]
           in
           let github =
             match (github, no_github) with
             | Some _, true -> usage "--github and --no-github exclude each other"
             | Some g, false -> Some (Some g)
             | None, true -> Some None
             | None, false -> None
           in
           let profile =
             match (profile, none) with
             | Some _, true -> usage "--profile and --no-profile exclude each other"
             | Some p, false -> Some (Some p)
             | None, true -> Some None
             | None, false -> None
           in
           let disabled =
             match (disable, enable) with
             | true, true -> usage "--disable and --enable exclude each other"
             | true, false -> Some true
             | false, true -> Some false
             | false, false -> None
           in
           if github = None && profile = None && disabled = None && sponsor = None then
             usage "nothing to set: give --profile, --no-profile, --github, --no-github, --sponsor, --disable or --enable";
           let last = ref None and left = ref [] in
           Option.iter
             (fun d ->
               let p, l, unsponsored = ok (C.set_disabled ?reassign_to:(Option.map parse_handle reassign_to) client h d) in
               if not c.json then begin
                 List.iter (fun l -> eline [ lit "left: "; esc (V1.Principal.describe_left l) ]) l;
                 Option.iter (fun m -> eline [ esc m ]) (V1.Principal.describe_unsponsored unsponsored)
               end;
               left := l;
               last := Some p)
             disabled;
           Option.iter (fun p -> last := Some (ok (C.set_profile client h p))) profile;
           Option.iter (fun g -> last := Some (ok (C.set_github client h g))) github;
           Option.iter (fun s -> last := Some (ok (C.set_sponsor client h (Some (parse_handle s))))) sponsor;
           (* --json: the answer as the API gives it (with what disabling
              left, SPEC §1.3). *)
           Option.iter
             (fun p ->
               if c.json then
                 print_json
                   (match (Principal.to_json p, !left) with
                   | `Assoc l, (_ :: _ as r) -> `Assoc (l @ [ ("disabling", `List (List.map V1.Principal.left_to_json r)) ])
                   | j, _ -> j)
               else show p)
             !last)
  in
  (ls, add, set)

let profile_cmds =
  let show_profile (p : Profile.t) =
    let row k v = line [ lit (Printf.sprintf "%-14s" (k ^ ":")); esc v ] in
    row "name" p.name;
    row "runtime" (Profile.runtime_to_string p.runtime);
    row "agent" p.agent;
    row "image" (Option.value p.image ~default:"(the control plane's)");
    row "command" (Option.value p.command ~default:"-");
    row "permissions" (Profile.policy_to_string p.permissions);
    row "egress allow" (match p.egress_allow with [] -> "-" | l -> String.concat " " l);
    row "open egress" (if p.open_egress then "accepted" else "refused");
    row "model" (Option.value p.model ~default:"(the agent's default)")
  in
  let ls =
    cmd "ls" ~doc:"List agent profiles."
    @@ let+ c = common in
       run @@ fun () ->
       with_client c (fun client ->
           let l = ok (C.profiles client) in
           if c.json then print_json (J.list Profile.entry_to_json l)
           else
             List.iter
               (fun (e : Profile.entry) ->
                 match e.profile with
                 | Ok p ->
                     line
                       [
                         esc
                           (Printf.sprintf "%-20s %-8s %-8s permissions %s" p.name (Profile.runtime_to_string p.runtime) p.agent
                              (Profile.policy_to_string p.permissions));
                       ]
                 | Error why -> line [ esc (Printf.sprintf "%-20s invalid: %s" e.entry_name why) ])
               l)
  in
  let show =
    cmd "show" ~doc:"Show an agent profile."
    @@ let+ c = common and+ name = Arg.(required & pos 0 (some string) None & info [] ~docv:"PROFILE") in
       run @@ fun () ->
       with_client c (fun client ->
           let p = ok (C.profile client name) in
           if c.json then print_json (Profile.to_json p) else show_profile p)
  in
  let set =
    cmd "set" ~doc:"Create or replace an agent profile, whole (server admins)."
    @@ let+ c = common
       and+ name = Arg.(required & pos 0 (some string) None & info [] ~docv:"PROFILE")
       and+ runtime = Arg.(value & opt (enum [ ("sandbox", Profile.Sandbox); ("local", Profile.Local) ]) Profile.Sandbox & info [ "runtime" ] ~doc:"$(b,sandbox) (the default) or $(b,local).")
       and+ agent = Arg.(value & opt string "claude" & info [ "agent" ] ~docv:"KIND" ~doc:"The agent kind in a sandbox (default: claude).")
       and+ image = Arg.(value & opt (some string) None & info [ "image" ] ~docv:"IMAGE" ~doc:"The sandbox image (default: the control plane's).")
       and+ command = Arg.(value & opt (some string) None & info [ "command" ] ~docv:"COMMAND" ~doc:"A local agent's ACP command (runtime local).")
       and+ permissions =
         Arg.(value & opt (enum Profile.policies) `Auto & info [ "permissions" ] ~docv:"POLICY" ~doc:("auto (the default), ask, allow or deny (SPEC §10.4). " ^ Profile.permissions_courtesy))
       and+ egress_allow = Arg.(value & opt_all string [] & info [ "egress-allow" ] ~docv:"PATTERN" ~doc:"A host its sandboxes may reach besides the model API (repeatable): host[:port] or *.domain[:port].")
       and+ open_egress = Arg.(value & flag & info [ "open-egress" ] ~doc:"Accept sandboxes whose egress is not an allow-list (the model API reachable with any credential).")
       and+ model = Arg.(value & opt (some string) None & info [ "model" ] ~docv:"MODEL" ~doc:"The model its sessions run on (as its agent names them: see the control plane's offers); default: the agent's own.") in
       run @@ fun () ->
       with_client c (fun client ->
           let p =
             match Profile.make ~name ~runtime ~agent ?image ?command ~permissions ~egress_allow ~open_egress ?model () with
             | Ok p -> ok (C.put_profile client p)
             | Error e -> usage "%s" e
           in
           if c.json then print_json (Profile.to_json p) else show_profile p)
  in
  let rm =
    cmd "rm" ~doc:"Delete an agent profile no principal uses (server admins)."
    @@ let+ c = common and+ name = Arg.(required & pos 0 (some string) None & info [] ~docv:"PROFILE") in
       run @@ fun () -> with_client c (fun client -> ok (C.delete_profile client name))
  in
  (ls, show, set, rm)

let token_cmds =
  let for_ = Arg.(value & opt (some string) None & info [ "for" ] ~docv:"HANDLE" ~doc:"Principal (default: yourself).") in
  let who client = function Some h -> parse_handle h | None -> me client in
  let ls =
    cmd "ls" ~doc:"List API tokens."
    @@ let+ c = common and+ h = for_ in
       run @@ fun () ->
       with_client c (fun client ->
           let l = ok (C.tokens client (who client h)) in
           if c.json then print_json (J.list Token_info.to_json l)
           else
             List.iter
               (fun (t : Token_info.t) ->
                 line
                   [
                     lit (Printf.sprintf "%s  %s  " t.id (Timestamp.to_string t.created_at));
                     esc t.name;
                     lit (match t.expires_at with Some e -> " (expires " ^ Timestamp.to_string e ^ ")" | None -> "");
                     lit (match t.issued_by with Some h -> ", issued by " ^ Handle.to_string h | None -> ", issuer unknown");
                     (* Its restriction (wq8n4gkc): a restricted and an
                        unrestricted token are never shown alike. *)
                     esc (match Token_info.restriction t with Some r -> ", " ^ r | None -> "");
                   ])
               l)
  in
  let create =
    cmd "create" ~doc:"Create an API token; it is printed once."
    @@ let+ c = common
       and+ h = for_
       and+ name = Arg.(value & opt (some string) None & info [ "name" ] ~docv:"NAME")
       and+ projects =
         Arg.(
           value & opt_all string []
           & info [ "restrict-to" ] ~docv:"PROJECT"
               ~doc:
                 "Restrict the token to this project (repeatable): elsewhere it sees nothing, and at server level it \
                  does only what an agent host needs (SPEC §1.2).")
       and+ role_cap =
         Arg.(
           value
           & opt (some (enum [ ("viewer", Role.Viewer); ("member", Role.Member); ("admin", Role.Admin) ])) None
           & info [ "role-cap" ] ~docv:"ROLE" ~doc:"Its role in a project at most (a restricted token too).")
       in
       run @@ fun () ->
       with_client c (fun client ->
           let projects = match projects with [] -> None | l -> Some l in
           let tid, secret = ok (C.create_token client (who client h) ?name ?projects ?role_cap ()) in
           if c.json then print_json (J.obj J.[ "id" @: string tid; "token" @: string secret ]) else raw_for_scripts (secret ^ "\n"))
  in
  let revoke =
    cmd "revoke" ~doc:"Revoke an API token."
    @@ let+ c = common and+ h = for_ and+ tid = Arg.(required & pos 0 (some string) None & info [] ~docv:"TOKEN_ID") in
       run @@ fun () -> with_client c (fun client -> ok (C.revoke_token client (who client h) tid))
  in
  (ls, create, revoke)

(* A password is never an argument (argv is visible to other users): it is
   read from a file or stdin, without one trailing newline. *)
let read_password file =
  let s = read_text file in
  let drop n = String.sub s 0 (String.length s - n) in
  if String.ends_with ~suffix:"\r\n" s then drop 2 else if String.ends_with ~suffix:"\n" s then drop 1 else s

let password_file_t ~required =
  let doc = "Read the password from $(docv) ($(b,-) for stdin); one trailing newline is ignored." in
  let i = Arg.info [ "password-file" ] ~docv:"FILE" ~doc in
  if required then Term.map Option.some Arg.(required & opt (some string) None i)
  else Arg.(value & opt (some string) None i)

let password_cmds =
  let set =
    cmd "set" ~doc:"Set your password for the web UI, or another human's (server admins)."
    @@ let+ c = common
       and+ h = Arg.(value & opt (some string) None & info [ "for" ] ~docv:"HANDLE" ~doc:"Principal (default: yourself).")
       and+ file = password_file_t ~required:true in
       run @@ fun () ->
       let password = read_password (Option.get file) in
       with_client c (fun client ->
           let who = match h with Some h -> parse_handle h | None -> me client in
           ok (C.set_password client who password))
  in
  set

(* ---------- tasks ---------- *)

let task_new =
  cmd "new" ~doc:"Create a task (O1)."
  @@ let+ c = common
     and+ title = Arg.(required & opt (some string) None & info [ "t"; "title" ] ~docv:"TITLE")
     and+ description = text_arg ~name:"description" ~doc:"Description (markdown, required)."
     and+ owner = Arg.(value & opt (some string) None & info [ "owner" ] ~docv:"HANDLE" ~doc:"Owner (default: yourself).")
     and+ parent = Arg.(value & opt (some string) None & info [ "parent" ] ~docv:"TASK")
     and+ deps = Arg.(value & opt_all string [] & info [ "dep" ] ~docv:"TASK" ~doc:"Prerequisite (repeatable).")
     and+ priority = Arg.(value & opt (some string) None & info [ "priority" ] ~docv:"P" ~doc:"p0 to p3.")
     and+ labels = Arg.(value & opt_all string [] & info [ "label" ] ~docv:"LABEL")
     and+ due = Arg.(value & opt (some string) None & info [ "due" ] ~docv:"DATE")
     and+ acceptance = text_arg ~name:"acceptance" ~doc:"Acceptance criteria."
     and+ watchers = Arg.(value & opt_all string [] & info [ "watcher" ] ~docv:"HANDLE")
     and+ links = Arg.(value & opt_all string [] & info [ "link" ] ~docv:"REL=TARGET")
     and+ fields = Arg.(value & opt_all string [] & info [ "set" ] ~docv:"KEY=VALUE") in
     run @@ fun () ->
     let description = match get_text description with Some d -> d | None -> usage "--description or --description-file is required" in
     let acceptance = get_text acceptance in
     List.iter
       (fun s -> let k = fst (parse_kv s) in if Task.Host.is_key k then usage "%s: host. fields are the agent host's state" k)
       fields;
     with_client c (fun client ->
         let p = project c in
         let res s = ok (C.resolve client p s) in
         let create =
           Op.create ~title ~description ?owner:(owner_of client owner)
             ?parent:(Option.map res parent)
             ~depends_on:(Id.Set.of_list (List.map res deps))
             ?priority:(Option.map parse_priority priority)
             ~labels:(Task.String_set.of_list labels) ?due:(Option.map parse_date due)
             ~links:(List.map parse_link links) ?acceptance
             ~watchers:(Handle.Set.of_list (List.map parse_handle watchers))
             ~fields:(Task.String_map.of_seq (List.to_seq (List.map parse_kv fields)))
             ()
         in
         let r = ok (C.create_task client p create) in
         if c.json then print_write c r
         else match r.task with Some v -> line [ lit (Id.to_string v.task.id) ] | None -> ())

let task_show =
  cmd "show" ~doc:"Show a task."
  @@ let+ c = common and+ t = task_arg () in
     run @@ fun () ->
     with_client c (fun client ->
         let p = project c in
         let v = ok (C.task client p (ok (C.resolve client p t))) in
         if c.json then print_json (Task_view.to_json v) else Render.show v)

let list_filter_t =
  let+ under = Arg.(value & opt (some string) None & info [ "under" ] ~docv:"TASK" ~doc:"Only tasks below $(docv).")
  and+ owner = Arg.(value & opt (some string) None & info [ "owner" ] ~docv:"HANDLE" ~doc:"Only tasks owned by $(docv) ($(b,me) for yourself).")
  and+ status =
    (* Every effective status, from the type's own list (Eff.all): in
       review included, and a new one offered by construction (frpf4jfv). *)
    let statuses = List.map (fun s -> let v = Eff.to_string s in (v, v)) Eff.all in
    Arg.(value & opt (some (enum statuses)) None & info [ "status" ] ~doc:"Effective status.")
  and+ label = Arg.(value & opt (some string) None & info [ "label" ] ~docv:"LABEL")
  and+ readiness =
    Arg.(value & vflag None [ (Some State.Readiness.Ready, info [ "ready" ] ~doc:"Only ready leaves."); (Some State.Readiness.Blocked, info [ "blocked" ] ~doc:"Only blocked leaves."); (Some State.Readiness.Broken, info [ "broken" ] ~doc:"Only leaves with a cancelled prerequisite.") ])
  and+ leaf = Arg.(value & flag & info [ "leaves" ] ~doc:"Only leaf tasks.")
  and+ open_ = Arg.(value & flag & info [ "open" ] ~doc:"Hide done and cancelled tasks.") in
  fun client p ->
    let f =
      {
        C.under = Option.map (fun s -> ok (C.resolve client p s)) under;
        owner = owner_of client owner;
        status;
        label;
        readiness;
        leaf = (if leaf then Some true else None);
        prefix = None;
        waiting_on = None;
      }
    in
    let l = ok (C.tasks client p f) in
    if open_ then List.filter (fun (v : Task_view.t) -> not (Eff.is_terminal v.effective_status)) l else l

let task_ls =
  cmd "ls" ~doc:"List tasks, sorted by priority."
  @@ let+ c = common and+ filter = list_filter_t and+ tree = Arg.(value & flag & info [ "tree" ] ~doc:"Show as a tree.") in
     run @@ fun () ->
     with_client c (fun client ->
         let l = filter client (project c) in
         if c.json then print_json (J.list Task_view.to_json l) else if tree then Render.tree l else Render.tasks l)

let ready =
  cmd "ready" ~doc:"List ready leaf tasks: by default, yours."
  @@ let+ c = common
     and+ owner = Arg.(value & opt (some string) None & info [ "owner" ] ~docv:"HANDLE")
     and+ all = Arg.(value & flag & info [ "all" ] ~doc:"Whatever the owner.") in
     run @@ fun () ->
     with_client c (fun client ->
         let owner = if all then None else match owner_of client owner with Some h -> Some h | None -> Some (me client) in
         let l = ok (C.tasks client (project c) { C.no_filter with readiness = Some State.Readiness.Ready; owner }) in
         if c.json then print_json (J.list Task_view.to_json l) else Render.tasks l)

let waiting =
  cmd "waiting"
    ~doc:
      "List the open questions whose turn is yours (SPEC §5.1): asked of you, or yours and replied to; in the current \
       project or in all of yours."
  @@ let+ c = common
     and+ who = Arg.(value & opt (some string) None & info [ "for" ] ~docv:"HANDLE" ~doc:"Waiting on $(docv) instead.")
     and+ all = Arg.(value & flag & info [ "all-projects" ] ~doc:"In every project of yours.") in
     run @@ fun () ->
     with_client c (fun client ->
         let who = match owner_of client who with Some h -> h | None -> me client in
         let projects =
           if all then List.map (fun (p : C.project_entry) -> p.id) (ok (C.projects client)) else [ project c ]
         in
         let l =
           List.concat_map
             (fun p -> List.map (fun v -> (p, v)) (ok (C.tasks client p { C.no_filter with waiting_on = Some who })))
             projects
         in
         if c.json then print_json (J.list (fun (_, v) -> Task_view.to_json v) l)
         else
           List.iter
             (fun (p, (v : Task_view.t)) ->
               let by, since, replied =
                 match v.task.waiting with
                 | Some w -> (Handle.to_string w.by, Timestamp.to_string w.since, w.turn = Task.By)
                 | None -> ("?", "", false)
               in
               line
                 [
                   lit
                     (Printf.sprintf "%s  %-12s question by %-10s %s%s  " (Id.to_string v.task.id) p by since
                        (if replied then " (replied)" else ""));
                   esc v.task.title;
                 ])
             l)

let task_edit =
  cmd "edit" ~doc:"Edit a task's fields (O2)."
  @@ let+ c = common
     and+ t = task_arg ()
     and+ etag = etag_arg
     and+ title = Arg.(value & opt (some string) None & info [ "t"; "title" ] ~docv:"TITLE")
     and+ description = text_arg ~name:"description" ~doc:"New description."
     and+ priority = Arg.(value & opt (some string) None & info [ "priority" ] ~docv:"P")
     and+ labels = Arg.(value & opt (some string) None & info [ "labels" ] ~docv:"L1,L2" ~doc:"Replace the labels.")
     and+ due = Arg.(value & opt (some string) None & info [ "due" ] ~docv:"DATE")
     and+ no_due = Arg.(value & flag & info [ "no-due" ] ~doc:"Clear the due date.")
     and+ acceptance = text_arg ~name:"acceptance" ~doc:"New acceptance criteria."
     and+ no_acceptance = Arg.(value & flag & info [ "no-acceptance" ])
     and+ watchers = Arg.(value & opt (some string) None & info [ "watchers" ] ~docv:"H1,H2" ~doc:"Replace the watchers.")
     and+ reviewers =
       Arg.(
         value
         & opt (some string) None
         & info [ "reviewers" ] ~docv:"H1,H2"
             ~doc:"Replace the reviewers (project admins): done once they all approve (an empty value: none).")
     and+ links = Arg.(value & opt_all string [] & info [ "link" ] ~docv:"REL=TARGET" ~doc:"Replace the links (repeatable).")
     and+ no_links = Arg.(value & flag & info [ "no-links" ])
     and+ set = Arg.(value & opt_all string [] & info [ "set" ] ~docv:"KEY=VALUE")
     and+ unset = Arg.(value & opt_all string [] & info [ "unset" ] ~docv:"KEY")
     and+ as_host =
       Arg.(
         value & flag
         & info [ "as-host" ]
             ~doc:
               "Write as the agent's host (vsvf20m2): only to repair the host's own fields (host.*), e.g. \
                $(b,--unset host.export) to have the work exported again. With the agent's token (one its \
                sponsor makes): the server takes an agent's host. fields from its host only.")
     in
     run @@ fun () ->
     (* The agent host's fields are its own (SPEC §10.4): said here, rather
        than a patch the server refuses; repaired only with --as-host. *)
     let keys = List.map (fun s -> fst (parse_kv s)) set @ unset in
     if not as_host then
       List.iter
         (fun k ->
           if Task.Host.is_key k then
             usage "%s: host. fields are the agent host's state (to repair one, with the agent's token: --as-host)" k)
         keys
     (* The mark only on what it is for (67tkx5t5): a repair of the host's
        own fields, nothing else. *)
     else if not (List.exists Task.Host.is_key keys) then
       usage "--as-host is only to repair the host's own fields: set or unset a host. key with it";
     let patch =
       {
         Op.title;
         description = get_text description;
         priority = Option.map parse_priority priority;
         labels = Option.map (fun s -> Task.String_set.of_list (split_commas s)) labels;
         due = (if no_due then Some None else Option.map (fun d -> Some (parse_date d)) due);
         links = (if no_links then Some [] else if links = [] then None else Some (List.map parse_link links));
         acceptance = (if no_acceptance then Some None else Option.map Option.some (get_text acceptance));
         watchers = Option.map (fun s -> Handle.Set.of_list (List.map parse_handle (split_commas s))) watchers;
         reviewers = Option.map (fun s -> Handle.Set.of_list (List.map parse_handle (split_commas s))) reviewers;
         set_fields = List.map parse_kv set;
         unset_fields = unset;
       }
     in
     with_client c (fun client ->
         let p = project c in
         let id = ok (C.resolve client p t) in
         let edit = if as_host then C.As_host.edit_task ?etag (C.As_host.of_client client) else C.edit_task ?etag client in
         print_write c (ok (edit p id patch)))

(* Commands of the form [coalesce task VERB TASK ...] producing a write. *)
let task_write name ~doc extra f =
  cmd name ~doc
  @@ let+ c = common and+ t = task_arg () and+ etag = etag_arg and+ x = extra in
     run @@ fun () ->
     with_client c (fun client ->
         let p = project c in
         let id = ok (C.resolve client p t) in
         print_write c (ok (f client p ?etag id x)))

let unit_t = Term.const ()

(* The server's sizes (vebfwbj9): [--max-<name>] for each, at its default
   when not given; made (and so checked) by Sizes.make. *)
let sizes_t =
  let module S = Coalesce_core.Sizes in
  let one s =
    let lo, hi = S.bounds s in
    let shown = S.shown s in
    Arg.(
      value
      & opt (some int) None
      & info [ "max-" ^ S.name s ] ~docv:(match s with S.Labels | Fields | Links | Dependencies -> "N" | _ -> "BYTES")
          ~doc:
            (Printf.sprintf "At most this %s in one write (SPEC §10.4, Bounds): default %s, from %s to %s."
               (match s with
               | S.Body -> "many bytes in an entry, a description, acceptance criteria or a reason"
               | Artifact -> "many bytes in an artifact"
               | Request -> "many bytes in a request's body (read into memory whole; at least an artifact's and 64 KiB more)"
               | Labels -> "many labels on a task"
               | Label -> "many bytes in a label"
               | Fields -> "many fields on a task"
               | Field_key -> "many bytes in a field's key"
               | Field_value -> "many bytes in a field's value"
               | Links -> "many links on a task"
               | Link -> "many bytes in a link's target"
               | Dependencies -> "many dependencies on a task")
               (shown (S.default_value s)) (shown lo) (shown hi)))
    |> Term.map (Option.map (fun v -> (s, v)))
  in
  List.fold_right (fun s acc -> Term.(const (fun a l -> match a with Some x -> x :: l | None -> l) $ one s $ acc)) S.all (Term.const [])
let steal_t = Arg.(value & flag & info [ "steal" ] ~doc:"Take the task over even if someone else has it in progress.")
let reason_t ~required =
  if required then Arg.(required & opt (some string) None & info [ "reason" ] ~docv:"TEXT")
  else Arg.(value & opt (some string) None & info [ "reason" ] ~docv:"TEXT") |> Term.map (fun x -> Option.value x ~default:"")

let task_take = task_write "take" ~doc:"Become the owner of a task (O6)." steal_t (fun client p ?etag id steal -> C.assign ?etag client p id ~steal ())

let task_assign =
  task_write "assign" ~doc:"Assign a task to someone (O6)."
    (let+ h = Arg.(required & pos 1 (some string) None & info [] ~docv:"HANDLE") and+ steal = steal_t in (h, steal))
    (fun client p ?etag id (h, steal) -> C.assign ?etag client p id ~owner:(parse_handle h) ~steal ())

let task_start = task_write "start" ~doc:"Start a task you own (O5)." unit_t (fun client p ?etag id () -> C.start ?etag client p id)

let task_release =
  task_write "release" ~doc:"Give back a task you have in progress: back to todo, still yours (O5c)." unit_t
    (fun client p ?etag id () -> C.release ?etag client p id)

let task_claim =
  task_write "claim" ~doc:"Become the owner of a task and start it, in one operation (O5b)." steal_t
    (fun client p ?etag id steal -> C.claim ?etag client p id ~steal)

let task_done =
  task_write "done" ~doc:"Complete a task you own (O7)."
    (let+ force = Arg.(value & flag & info [ "force" ] ~doc:"Complete even if prerequisites are not done (requires --reason).")
     and+ reason = Arg.(value & opt (some string) None & info [ "reason" ] ~docv:"TEXT") in
     (force, reason))
    (fun client p ?etag id (force, reason) -> C.complete ?etag client p id ~force ?reason ())

let task_reopen =
  task_write "reopen" ~doc:"Reopen a done task (O8)." (reason_t ~required:true) (fun client p ?etag id reason -> C.reopen ?etag client p id ~reason)

let task_review =
  task_write "review" ~doc:"Give your verdict on a task you review, once submitted (O13, SPEC §3.2)."
    (let+ approve = Arg.(value & flag & info [ "approve" ] ~doc:"Approve it.")
     and+ changes = Arg.(value & flag & info [ "request-changes" ] ~doc:"Send it back to its owner.")
     and+ body = Arg.(value & opt (some string) None & info [ "body"; "m" ] ~docv:"TEXT" ~doc:"What you found (markdown).") in
     match (approve, changes) with
     | true, false -> (true, body)
     | false, true -> (false, body)
     | _ -> usage "give exactly one of --approve and --request-changes")
    (fun client p ?etag:_ id (approve, body) -> C.review client p id ~approve ?body ())

let task_cancel =
  task_write "cancel" ~doc:"Cancel a task and everything below it (O9)." (reason_t ~required:true)
    (fun client p ?etag id reason -> C.cancel ?etag client p id ~reason)

let task_delete = task_write "delete" ~doc:"Delete a task created by mistake (O10)." unit_t (fun client p ?etag id () -> C.delete_task ?etag client p id)

let task_give_up =
  task_write "give-up"
    ~doc:"Give the agent host's work on a task up, saying why: it stops trying to push it until lifted (O15; a person: the task's owner, an agent's sponsor, or a project admin)."
    (reason_t ~required:true) (fun client p ?etag id reason -> C.give_up ?etag client p id ~reason)

let task_lift =
  task_write "lift"
    ~doc:"Lift a refusal of the agent host's work on a task (given up, or refused by the host or the repository): it is compared and tried again (O16)."
    unit_t (fun client p ?etag id () -> C.lift ?etag client p id)

let task_move =
  task_write "move" ~doc:"Move a task under another one, or to the root (O3)."
    (let+ parent = Arg.(value & opt (some string) None & info [ "parent" ] ~docv:"TASK")
     and+ root = Arg.(value & flag & info [ "root" ]) in
     (parent, root))
    (fun client p ?etag id (parent, root) ->
      match (parent, root) with
      | Some s, false -> C.move ?etag client p id (Some (ok (C.resolve client p s)))
      | None, true -> C.move ?etag client p id None
      | _ -> usage "give exactly one of --parent and --root")

let task_context =
  cmd "context" ~doc:"Everything needed to take over a task, as one markdown document (SPEC §5.3)."
  @@ let+ c = common and+ t = task_arg () and+ inline = Arg.(value & flag & info [ "inline" ] ~doc:"Inline small text artifacts.") in
     run @@ fun () ->
     with_client c (fun client ->
         let p = project c in
         let ctx = ok (C.context ~inline client p (ok (C.resolve client p t))) in
         if c.json then print_json (Context.to_json ctx) else Render.context ctx)

let dep_cmds =
  let mk name ~doc f =
    cmd name ~doc
    @@ let+ c = common and+ d = task_arg ~docv:"DEPENDENT" () and+ q = task_arg ~pos:1 ~docv:"PREREQUISITE" () in
       run @@ fun () ->
       with_client c (fun client ->
           let p = project c in
           print_write c (ok (f client p ~dependent:(ok (C.resolve client p d)) ~prereq:(ok (C.resolve client p q)))))
  in
  (mk "add" ~doc:"DEPENDENT can only complete after PREREQUISITE." C.dep_add, mk "rm" ~doc:"Remove a dependency." C.dep_rm)

(* ---------- log ---------- *)

let log =
  cmd "log" ~doc:"Show a task's timeline (entries and changes), or the project's entries."
  @@ let+ c = common and+ t = target_arg () in
     run @@ fun () ->
     with_client c (fun client ->
         let p = project c in
         match resolve_target client p t with
         | Entry.Task id ->
             let l = ok (C.timeline client p id) in
             if c.json then print_json (J.list Timeline.to_json l) else List.iter Render.timeline_item l
         | Entry.Project ->
             let l = ok (C.entries client p Entry.Project) in
             if c.json then print_json (J.list Entry_json.to_json l) else List.iter Render.entry l)

let post =
  cmd "post" ~doc:"Append an entry to a task's or the project's log (SPEC §5.1)."
  @@ let+ c = common
     and+ t = target_arg ()
     and+ kind =
       Arg.(value & opt (enum [ ("note", Entry.Note); ("decision", Entry.Decision); ("handoff", Entry.Handoff); ("message", Entry.Message); ("question", Entry.Question) ]) Entry.Note & info [ "k"; "kind" ] ~doc:"$(b,note) (default): a working log, which notifies no one. $(b,decision): a choice that constrains later work, with its reasons. $(b,handoff): a self-contained State / Next steps / Pitfalls summary for whoever takes over. $(b,message): dialogue, which notifies the owner and watchers, and anyone $(i,@mentioned). $(b,question): opens a discussion that waits on the principals it mentions (else the agent author's sponsor, else the task's owner); replies pass the turn between them and the asker until one of its choices is picked or its asker or the task's owner closes it ($(b,--resolve)). See SPEC §5.1.")
     and+ body = text_arg ~name:"body" ~doc:"Entry text (markdown)."
     and+ choices =
       Arg.(
         value & opt_all string []
         & info [ "choice" ] ~docv:"ANSWER"
             ~doc:"A suggested answer to a $(b,question) (repeatable): the web UI offers each as a button.")
     and+ resolve =
       Arg.(
         value & flag
         & info [ "resolve" ]
             ~doc:
               "Close the task's open question with this entry (SPEC §5.1): only its asker or the task's owner can.                 Picking one of its choices closes it too.") in
     run @@ fun () ->
     let body = match get_text body with Some b -> b | None -> usage "--body or --body-file is required" in
     with_client c (fun client ->
         let p = project c in
         print_revision c (ok (C.post ~choices ~resolve client p (resolve_target client p t) kind body)))

let artifact_cmds =
  let path_t = Arg.(required & pos 1 (some string) None & info [] ~docv:"PATH") in
  let ls =
    cmd "ls" ~doc:"List artifacts."
    @@ let+ c = common and+ t = target_arg () in
       run @@ fun () ->
       with_client c (fun client ->
           let p = project c in
           let l = ok (C.artifacts client p (resolve_target client p t)) in
           if c.json then print_json (J.list J.string l) else List.iter (fun path -> line [ esc path ]) l)
  in
  let get =
    cmd "get"
      ~doc:
        "Print an artifact (or save it with -o). To a terminal, control and invisible characters are shown as \
         ⟨U+XXXX⟩; to a pipe or a file (-o), the file is written as it is."
    @@ let+ c = common and+ t = target_arg () and+ path = path_t
       and+ out = Arg.(value & opt (some string) None & info [ "o"; "output" ] ~docv:"FILE") in
       run @@ fun () ->
       with_client c (fun client ->
           let p = project c in
           let content = ok (C.artifact client p (resolve_target client p t) path) in
           match out with
           | Some f -> Out_channel.with_open_bin f (fun oc -> Out_channel.output_string oc content)
           (* The file itself to a pipe or a file; to a terminal, escaped. *)
           | None -> if Unix.isatty Unix.stdout then say (Shown.block content) else raw_for_scripts content)
  in
  let put =
    cmd "put" ~doc:"Create or replace an artifact from FILE ($(b,-) or nothing: stdin)."
    @@ let+ c = common and+ t = target_arg () and+ path = path_t
       and+ file = Arg.(value & pos 2 string "-" & info [] ~docv:"FILE") in
       run @@ fun () ->
       let content = read_text file in
       with_client c (fun client ->
           let p = project c in
           print_revision c (ok (C.put_artifact client p (resolve_target client p t) path content)))
  in
  let rm =
    cmd "rm" ~doc:"Remove an artifact."
    @@ let+ c = common and+ t = target_arg () and+ path = path_t in
       run @@ fun () ->
       with_client c (fun client ->
           let p = project c in
           print_revision c (ok (C.remove_artifact client p (resolve_target client p t) path)))
  in
  (ls, get, put, rm)

(* ---------- inbox ---------- *)

let inbox_list =
  let+ c = common
  and+ wait = Arg.(value & opt (some int) None & info [ "wait" ] ~docv:"SECONDS" ~doc:"Wait up to $(docv) (at most 300) for a notification.")
  and+ all = Arg.(value & flag & info [ "all-projects" ] ~doc:"Do not restrict to the current project.") in
  run @@ fun () ->
  with_client c (fun client ->
      let project = if all then None else c.conf.project in
      let l = ok (C.inbox ?project ?wait client) in
      if c.json then print_json (J.list Notification.to_json l) else List.iter Render.notification l)

let inbox_cmds =
  let ack =
    cmd "ack" ~doc:"Acknowledge (and delete) notifications."
    @@ let+ c = common
       and+ ids = Arg.(value & pos_all string [] & info [] ~docv:"ID")
       and+ all = Arg.(value & flag & info [ "all" ]) in
       run @@ fun () ->
       let which = match (ids, all) with [], true -> `All | _ :: _, false -> `Ids ids | _ -> usage "give notification ids or --all" in
       with_client c (fun client ->
           let n = ok (C.ack client which) in
           if c.json then print_json (J.obj J.[ "acked" @: int n ]) else line [ lit (Printf.sprintf "%d acknowledged" n) ])
  in
  Cmd.group ~default:inbox_list (Cmd.info "inbox" ~doc:"List your notifications (and acknowledge them).") [ ack ]

(* ---------- watch: the agent dispatcher (SPEC §10.3) ---------- *)

let watch =
  let module W = Coalesce_agent.Watch in
  cmd "watch"
    ~doc:
      "Agent dispatcher: claim each of your ready tasks in turn and run a command for it, with \
       $(b,COALESCE_TASK) set; wait for more on the inbox (SPEC §10.3)."
  @@ let+ c = common
     and+ exec =
       Arg.(
         required
         & opt (some string) None
         & info [ "exec" ] ~docv:"COMMAND"
             ~doc:
               "Shell command to run for each claimed task. It gets $(b,COALESCE_TASK), \
                $(b,COALESCE_PROJECT), $(b,COALESCE_SERVER) and $(b,COALESCE_TOKEN), and is expected to \
                complete the task.")
     and+ once = Arg.(value & flag & info [ "once" ] ~doc:"Work until nothing is ready or running, then exit.")
     and+ jobs = Arg.(value & opt int 1 & info [ "j"; "jobs" ] ~docv:"N" ~doc:"Run up to $(docv) commands at once.")
     and+ any_owner =
       Arg.(value & flag & info [ "any-owner" ] ~doc:"Also claim ready todo tasks owned by other principals.")
     and+ resume =
       Arg.(
         value & flag
         & info [ "resume" ] ~doc:"Also run, once, the ready tasks you already have in progress (e.g. after a failure).")
     and+ interval =
       Arg.(
         value & opt float 60.
         & info [ "interval" ] ~docv:"SECONDS" ~doc:"Look for ready tasks at least every $(docv) seconds.")
     in
     run @@ fun () ->
     if jobs < 1 then usage "--jobs must be at least 1";
     let p = project c in
     let server =
       match c.conf.server with
       | Some s -> s
       | None -> usage "no server configured: use --server, COALESCE_SERVER or `coalesce login`"
     in
     let stop = W.Stop.create () in
     let on_signal s =
       Sys.set_signal s
         (Signal_handle
            (fun _ ->
              (* A second signal kills the dispatcher at once. *)
              Sys.set_signal Sys.sigint Signal_default;
              Sys.set_signal Sys.sigterm Signal_default;
              W.Stop.request stop))
     in
     let result =
       Eio_main.run @@ fun env ->
       Eio.Switch.run @@ fun sw ->
       on_signal Sys.sigint;
       on_signal Sys.sigterm;
       let client = C.make ~sw ~net:(Eio.Stdenv.net env) ~server ?token:c.conf.token () in
       let clock = Eio.Stdenv.clock env in
       let runner = W.shell ~process_mgr:(Eio.Stdenv.process_mgr env) ~clock exec in
       W.run ~clock ~client ~stop
         (W.config ~select:(if any_owner then Any_owner else Mine) ~jobs ~once ~resume ~interval p)
         runner
     in
     match result with
     | Error e -> ignore (ok (Error e))
     | Ok { stopped = true; _ } -> raise (Exit_with 130)
     | Ok { failed; _ } when failed > 0 && once -> raise (Exit_with 1)
     | Ok _ -> ()

let mcp =
  cmd "mcp"
    ~doc:
      "Serve the coalesce tools to an agent as an MCP server over stdio (SPEC §10.5), with your credentials: for \
       agents run outside an agent host, e.g. in Claude Code's MCP configuration."
  @@ let+ c = common
     and+ task =
       Arg.(
         value
         & opt (some string) None
         & info [ "task" ] ~docv:"TASK" ~doc:"Default task of the tools; writes are confined to its subtree.") in
     run @@ fun () ->
     let p = project c in
     let server = match c.conf.server with Some s -> s | None -> usage "no server configured" in
     Eio_main.run @@ fun env ->
     Eio.Switch.run @@ fun sw ->
     let client = C.make ~sw ~net:(Eio.Stdenv.net env) ~server ?token:c.conf.token () in
     let scope = Option.map (fun t -> ok (C.resolve client p t)) task in
     (* Limited as the host's tools are (SPEC §10.4 Bounds): an agent using
        it writes at the same rate. *)
     let tools =
       Coalesce_mcp.Tools.server ~limits:(Coalesce_mcp.Limits.create ~now:Unix.gettimeofday ())
         { client; project = p; scope; on_event = (fun _ -> ()) }
     in
     Coalesce_mcp.Mcp.serve_stdio tools ~stdin:(Eio.Stdenv.stdin env) ~stdout:(Eio.Stdenv.stdout env)

(* The sandbox control plane (abscind's control): its URL, and its token,
   read when needed. *)
let control_plane =
  let+ control =
    Arg.(
      value
      & opt string "http://127.0.0.1:8100"
      & info [ "control" ] ~docv:"URL" ~doc:"The control plane's base URL (abscind's control).")
  and+ token_file =
    Arg.(
      value
      & opt (some string) None
      & info [ "control-token-file" ] ~docv:"FILE"
          ~doc:"File holding the control plane's token (default: ~/.local/state/abscind/control/token).")
  in
  let token () =
    let file =
      match token_file with
      | Some f -> f
      | None -> Filename.concat (Sys.getenv "HOME") ".local/state/abscind/control/token"
    in
    match In_channel.with_open_bin file In_channel.input_all with
    | s -> String.trim s
    | exception Sys_error e -> usage "control plane token: %s" e
  in
  (control, token)

(* Pull requests (SPEC §10.4): the forge's token, read at start (kept in
   the host's memory, never passed on), its API, and the repository when
   it cannot be told from the project's URL. Without a token, none. *)
let forge_options =
  let+ token_file =
    Arg.(
      value
      & opt (some string) None
      & info [ "forge-token-file" ] ~docv:"FILE"
          ~doc:
            "File holding a GitHub token (the bot account's): the host then opens a pull request for each branch it \
             pushes. Without it, branches are only pushed.")
  and+ api =
    Arg.(
      value
      & opt string Coalesce_forge.Github.default_api
      & info [ "forge-api" ] ~docv:"URL" ~doc:"GitHub's API (GitHub Enterprise: https://HOST/api/v3).")
  and+ repository =
    Arg.(
      value
      & opt (some string) None
      & info [ "forge-repository" ] ~docv:"OWNER/REPO"
          ~doc:"The repository on GitHub (default: from the project's repository URL).")
  in
  fun ~net ~clock ->
    match token_file with
    | None -> None
    | Some file ->
        let token =
          match In_channel.with_open_bin file In_channel.input_all with
          | s when String.trim s <> "" -> String.trim s
          | _ -> usage "forge token: %s is empty" file
          | exception Sys_error e -> usage "forge token: %s" e
        in
        (* The web host the repository URLs name: github.com for GitHub's
           API, the API's own host for GitHub Enterprise. *)
        let host =
          if api = Coalesce_forge.Github.default_api then "github.com"
          else Option.value (Uri.host (Uri.of_string api)) ~default:"github.com"
        in
        let clients = Hashtbl.create 2 in
        Some
          (fun ~url ->
            match
              match repository with Some r -> Some r | None -> Coalesce_forge.Forge.repository_of_url ~host url
            with
            | None -> Error (Printf.sprintf "%s is not a repository on %s (give --forge-repository)" url host)
            | Some r -> (
                match Hashtbl.find_opt clients r with
                | Some f -> Ok f
                | None ->
                    match Coalesce_forge.Github.make ~api ~net ~clock ~token r with
                    | f ->
                        Hashtbl.replace clients r f;
                        Ok f
                    | exception Invalid_argument m -> Error m))

(* What goes into each sandbox: the agent kind, image, credentials, and
   whether open egress is accepted. *)
let sandbox_options =
  let+ agent =
    Arg.(value & opt (some string) None & info [ "agent" ] ~docv:"KIND" ~doc:"Agent kind in the sandboxes: claude (the default) or mock.")
  and+ image =
    Arg.(value & opt (some string) None & info [ "image" ] ~docv:"IMAGE" ~doc:"Image (default: the control plane's).")
  and+ credentials =
    Arg.(
      value
      & opt_all string []
      & info [ "credential" ] ~docv:"VAR"
          ~doc:
            "A credential the control plane supplies to each sandbox from its own environment (repeatable; \
             default for the claude agent: CLAUDE_CODE_OAUTH_TOKEN).")
  and+ allow_open_egress =
    Arg.(
      value & flag
      & info [ "allow-open-egress" ] ~doc:"Accept sandboxes whose network egress is open (not limited to an allow-list).")
  and+ collect_volumes =
    Arg.(
      value & flag
      & info [ "collect-volumes" ]
          ~doc:
            "With $(b,--sandboxes): destroy the kept volumes of this server's finished workstreams (done, all their \
             work exported), of tasks deleted, and of visits over, after the reason has held ten minutes. Without \
             it, they are only reported in the log (what would be destroyed, and why).")
  and+ interval =
    Arg.(
      value & opt float 300.
      & info [ "interval" ] ~docv:"SECONDS"
          ~doc:"Seconds between passes without events (a safety net: passes also follow the board's and the control plane's events).")
  in
  (* The flags given that an agent's profile also decides (SPEC §9.2,
     Profiles); the flags the ceilings judge (image, open egress); and the
     settings, given those the ceilings made (Ceiling.settings,
     d1pma4vc). *)
  ( List.filter_map
      (fun (flag, given) -> if given then Some flag else None)
      [ ("--agent", agent <> None); ("--image", image <> None); ("--allow-open-egress", allow_open_egress) ],
    (image, allow_open_egress),
    fun ~project ~relay ~settings ->
      let agent = Option.value agent ~default:"claude" in
      let credentials = match (credentials, agent) with [], "claude" -> [ "CLAUDE_CODE_OAUTH_TOKEN" ] | l, _ -> l in
      { Coalesce_agent.Sandbox.project; agent; credentials; settings; model = None; interval; relay; collect_volumes } )

(* The operator's ceilings over what a profile decides on this host
   (d1pma4vc, SPEC §10.4, Profile). *)
let ceiling_options =
  let+ max_permissions =
    Arg.(
      value
      & opt (some (enum [ ("deny", `Deny); ("ask", `Ask); ("auto", `Auto); ("allow", `Allow) ])) None
      & info [ "max-permissions" ] ~docv:"POLICY"
          ~doc:
            "The most permissive tool-call policy this host applies (deny < ask < auto < allow): a profile's \
             policy above it is applied as it.")
  and+ no_open_egress =
    Arg.(
      value & flag
      & info [ "no-open-egress" ] ~doc:"Never accept sandboxes whose egress is open, whatever the profile says.")
  and+ egress_within =
    Arg.(
      value & opt_all string []
      & info [ "egress-allow-within" ] ~docv:"PATTERN"
          ~doc:
            "A host pattern (host[:port] or *.domain[:port], port 443 unless given; repeatable): of a profile's \
             egress hosts, only those these patterns cover are kept. $(b,-) alone: none (the model API only).")
  and+ allowed_images =
    Arg.(
      value & opt_all string []
      & info [ "allowed-image" ] ~docv:"IMAGE"
          ~doc:
            "An image a profile may run here (repeatable; $(b,-): the control plane's default). While the profile \
             names another, this host creates no sandbox, and says so.")
  in
  (* Checked in [run], for the usage message. *)
  Coalesce_agent.Ceiling.make ?max_permissions ~no_open_egress ~egress_within ~allowed_images ()

let agent_cmds =
  let host =
    cmd "host"
      ~doc:
        "Agent host (SPEC §10.4): run an ACP agent for your principal and drive it from your notifications. \
         Assigning a ready task to you starts a session for it; messages, answers and edits reach the session \
         as prompts; cancelling or reassigning the task ends it."
    @@ let+ c = common
       and+ sandboxes =
         Arg.(
           value & flag
           & info [ "sandboxes" ]
               ~doc:
                 "Run each task's session in its own sandbox on the control plane ($(b,--control)), reached over \
                  the attach transport, instead of one local agent ($(b,--exec)); the host also keeps the \
                  sandboxes, as $(b,coalesce agent sandboxes) does, in relay mode.")
       and+ control, control_token = control_plane
       and+ forge_options = forge_options
       and+ profile_decided, (own_image, own_open_egress), sandbox_options = sandbox_options
       and+ ceiling = ceiling_options
       and+ exec =
         Arg.(
           value
           & opt (some string) None
           & info [ "exec" ] ~docv:"COMMAND"
               ~doc:
                 "Shell command starting the ACP agent, e.g. $(b,npx -y @agentclientprotocol/claude-agent-acp). It \
                  gets no coalesce credential: every $(b,COALESCE_)* variable, $(b,COALESCE_TOKEN) among them, is \
                  removed from its environment, and it acts on the board only through the tools the host serves \
                  it, as the host's principal.")
       and+ trust_profile_command =
         Arg.(
           value & flag
           & info [ "trust-profile-command" ]
               ~doc:
                 "Run the command the principal's profile names for a local agent, instead of one given with \
                  $(b,--exec) (csdm1w1t). A profile is written by the server's admins: with this option, they \
                  decide what runs on this machine, as this user, and any later command they set runs at the \
                  host's next restart (a supervisor restarting it included), with no one here looking.")
       and+ repo =
         Arg.(
           value
           & opt (some string) None
           & info [ "repo" ] ~docv:"DIR"
               ~doc:"Code repository: each session works in its own git worktree of it, on branch coalesce/TASK.")
       and+ worktrees =
         Arg.(value & opt (some string) None & info [ "worktrees" ] ~docv:"DIR" ~doc:"Where the worktrees go (default: REPO.worktrees).")
       and+ git_timeout =
         Arg.(
           value
           & opt (some float) None
           & info [ "git-timeout" ] ~docv:"SECONDS"
               ~doc:
                 "The longest any git command of the project's mirror may run (default 3600: an hour), as a last \
                  resort for a transfer that trickles for ever; a stalled one (nothing for 60 s) ends sooner, by \
                  git's own low-speed limit and ssh's keep-alive (28c7mr40).")
       and+ permissions =
         Arg.(
           value
           & opt (some (enum [ ("auto", `Auto); ("ask", `Ask); ("allow", `Allow); ("deny", `Deny) ])) None
           & info [ "permissions" ] ~docv:"POLICY"
               ~doc:
                 ("How to answer the tool calls the agent asks permission for (its own allow-list applies first): \
                  $(b,ask) posts a question with the options as choices on the task, for your sponsor to answer \
                  on the board; $(b,allow) and $(b,deny) answer at once; $(b,auto) (the default) allows them in \
                  a sandbox whose egress is an allow-list (nothing leaves it but through the host) and asks \
                  otherwise. " ^ V1.Profile.permissions_courtesy))
       in
       run @@ fun () ->
       let ceiling = match ceiling with Ok c -> c | Error e -> usage "%s" e in
       let p = project c in
       let server = match c.conf.server with Some s -> s | None -> usage "no server configured" in
       let token = match c.conf.token with Some t -> t | None -> usage "no token configured" in
       let absolute d = if Filename.is_relative d then Filename.concat (Sys.getcwd ()) d else d in
       let repo = Option.map absolute repo in
       let worktrees =
         match (worktrees, repo) with
         | Some w, _ -> absolute w
         | None, Some r -> r ^ ".worktrees"
         | None, None -> Sys.getcwd ()
       in
       Eio_main.run @@ fun env ->
       Eio.Switch.run @@ fun sw ->
       let client = C.make ~sw ~net:(Eio.Stdenv.net env) ~server ~token () in
       (* How the agent runs: its principal's profile, if it names one (SPEC
          §9.2, Profiles), which then decides, but for what this machine
          executes: a local agent's command is the operator's, its --exec
          (csdm1w1t), unless --trust-profile-command; otherwise the flags. *)
       let me = ok (C.whoami client) in
       let profile =
         match me.profile with
         | Some name -> Some (ok (C.profile client name))
         | None -> None
       in
       let sandboxes, exec, permissions, sandbox_spec =
         match profile with
         | Some (prof : Profile.t) ->
             let local = prof.runtime = Profile.Local in
             let given =
               profile_decided
               @ (if sandboxes then [ "--sandboxes" ] else [])
               @ (if exec <> None && not local then [ "--exec" ] else [])
               @ (if trust_profile_command && not local then [ "--trust-profile-command" ] else [])
               @ if permissions <> None then [ "--permissions" ] else []
             in
             if given <> [] then
               usage "the profile %s decides how the agent runs: remove %s (see coalesce profile show %s)" prof.name
                 (String.concat ", " given) prof.name;
             (* The profile's settings, under the ceilings: what they
                lowered is said by the host's watch of the profile, at
                start (its log, on stderr, and the board). *)
             let settings, _ = Coalesce_agent.Ceiling.of_profile ceiling prof in
             let spec ~project ~relay =
               let s = sandbox_options ~project ~relay ~settings in
               { s with agent = prof.agent; model = prof.model }
             in
             (* A local agent's command: the operator's. *)
             let exec =
               if not local then None
               else
                 match Coalesce_agent.Local_command.choose ~exec ~trust_profile:trust_profile_command ~profile_command:prof.command with
                 | Both -> usage "give --exec or --trust-profile-command, not both"
                 | Run { command; from_profile = false } -> Some command
                 | Run { command = c; from_profile = true } ->
                     (* Said, with the command, before it runs. *)
                     eline
                       [ lit "coalesce agent host: running the profile "; esc prof.name; lit "'s command (--trust-profile-command):" ];
                     eline [ lit "  "; esc c ];
                     Some c
                 | No_command -> usage "the profile %s names no command for a local agent: give it with --exec" prof.name
                 | Refused { suggestion } ->
                     (* The profile's command is an admin's text: shown,
                        escaped and on its own line, as a suggestion to
                        review, never run. *)
                     eline
                       [
                         lit "coalesce: the profile ";
                         esc prof.name;
                         lit " runs a local agent: give its command with --exec (what this machine runs is yours to say).";
                       ];
                     Option.iter
                       (fun c ->
                         eline [ lit "The profile suggests this command, written by the server's admins: review it before using it." ];
                         eline [ lit "  "; esc c ])
                       suggestion;
                     raise (Exit_with 2)
             in
             (prof.runtime = Profile.Sandbox, exec, Coalesce_agent.Ceiling.permissions settings, spec)
         | None ->
             if trust_profile_command then usage "--trust-profile-command: the principal has no profile";
             if (not sandboxes) && exec = None then usage "give the agent with --exec, or run sessions in --sandboxes";
             (* The host's own flags, under its ceilings: one past its
                own ceiling is a usage error; the default policy lowered
                is said. *)
             let settings =
               match Coalesce_agent.Ceiling.of_flags ceiling ?permissions ~open_egress:own_open_egress ?image:own_image () with
               | Error e -> usage "%s" e
               | Ok (settings, lowered) ->
                   List.iter
                     (fun l -> eline [ lit "coalesce agent host: under this host's ceilings: "; esc (Coalesce_agent.Ceiling.lowered_to_string l) ])
                     lowered;
                   settings
             in
             (sandboxes, exec, Coalesce_agent.Ceiling.permissions settings, fun ~project ~relay -> sandbox_options ~project ~relay ~settings)
       in
       (* One state file (and mirror) per server, principal and project
          (6wfv0g6f: by handle, so that a new token of the same principal
          keeps its turns in flight and its mirror). Two hosts of one
          principal on one machine now share them: the lease lets only one
          run, and nothing reads or writes either before it is taken
          (Host.run: whoami, the lease, then the state). [state_file token]
          is the name before, renamed once by the host. *)
       let state_file who =
         Coalesce_agent.Host.state_file_name ~server ~who ~project:p
           ~dir:
             (match Sys.getenv_opt "XDG_STATE_HOME" with
             | Some d when d <> "" -> d
             | _ -> Filename.concat (Sys.getenv "HOME") ".local/state")
       in
       (* SIGINT and SIGTERM stop the host cleanly: its own switch ends, which
          releases its lease (§9.2), so that its principal shows offline at
          once rather than when the lease lapses. *)
       let interrupted = Eio.Condition.create () in
       let on_signal = Sys.Signal_handle (fun _ -> Eio.Condition.broadcast interrupted) in
       Sys.set_signal Sys.sigint on_signal;
       Sys.set_signal Sys.sigterm on_signal;
       Eio.Fiber.first (fun () -> Eio.Condition.await_no_mutex interrupted) @@ fun () ->
       Eio.Switch.run @@ fun hsw ->
       Coalesce_agent.Host.run ~legacy_state_file:(state_file token) ?git_ceiling:git_timeout ~sw:hsw ~net:(Eio.Stdenv.net env) ~fs:(Eio.Stdenv.fs env) ~process_mgr:(Eio.Stdenv.process_mgr env)
         ~clock:(Eio.Stdenv.clock env) ~client ~server
         {
           project = p;
           argv = (match exec with Some e -> [ "/bin/sh"; "-c"; e ] | None -> []);
           sandboxes =
             (if sandboxes then
                Some
                  {
                    control = Coalesce_agent.Control_plane.control ~sw ~net:(Eio.Stdenv.net env) ~base:control ~token:(control_token ()) ();
                    forge = forge_options ~net:(Eio.Stdenv.net env) ~clock:(Eio.Stdenv.clock env);
                    spec = sandbox_spec ~project:p ~relay:true;
                    follow = 120.;
                    state_file = state_file (Handle.to_string me.handle);
                  }
              else None);
           repo;
           worktrees;
           permissions;
           ceiling;
           env = [];
           profile = Option.map (fun (p : Profile.t) -> p.name) profile;
           model = Option.bind profile (fun (p : Profile.t) -> p.model);
         }
  in
  let sandboxes =
    cmd "sandboxes"
      ~doc:
        "Keep one sandbox per ready task of yours on a sandbox control plane (SPEC §10.4, Sandboxes): created \
         when the task is ready, suspended while its question waits on someone else, removed once it is \
         closed, blocked or no longer yours. Lifecycle only: nothing drives their agents (see $(b,agent host \
         --sandboxes), which keeps the sandboxes itself). Recreating a sandbox for a problem only a recreate \
         fixes is the host's alone (it keeps when it did, across its runs); $(b,--dry-run) says what the host \
         would do."
    @@ let+ c = common
       and+ control, control_token = control_plane
       and+ _, (image, open_egress), sandbox_options = sandbox_options
       and+ relay =
         Arg.(
           value & flag
           & info [ "relay" ]
               ~doc:"Create the sandboxes in relay mode, for an agent host attaching to them (see $(b,agent host --sandboxes)).")
       and+ once = Arg.(value & flag & info [ "once" ] ~doc:"Run a single pass, then exit.")
       and+ dry_run = Arg.(value & flag & info [ "dry-run" ] ~doc:"Only say what a pass would do.") in
       run @@ fun () ->
       let p = project c in
       let server = match c.conf.server with Some s -> s | None -> usage "no server configured" in
       let token = match c.conf.token with Some t -> t | None -> usage "no token configured" in
       let control_token = control_token () in
       Eio_main.run @@ fun env ->
       Eio.Switch.run @@ fun sw ->
       let net = Eio.Stdenv.net env in
       let client = C.make ~sw ~net ~server ~token () in
       let control = Coalesce_agent.Control_plane.control ~sw ~net ~base:control ~token:control_token () in
       Coalesce_agent.Sandbox.run ~once ~dry_run ~sw ~clock:(Eio.Stdenv.clock env) ~client ~control
         (sandbox_options ~project:p ~relay
            ~settings:
              (match Coalesce_agent.Ceiling.of_flags Coalesce_agent.Ceiling.none ~open_egress ?image () with
              | Ok (s, _) -> s
              | Error e -> usage "%s" e))
  in
  let attach =
    cmd "attach"
      ~doc:
        "Attach to the agent of a relay-mode sandbox (SPEC §10.4, Attach) and run one prompt in a new session, \
         printing the agent's reply: a check of the attach transport. Exits with the agent's status if it exits."
    @@ let+ control, control_token = control_plane
       and+ sandbox = Arg.(required & pos 0 (some string) None & info [] ~docv:"SANDBOX" ~doc:"Sandbox id or key.")
       and+ prompt = Arg.(value & opt string "Hello." & info [ "prompt" ] ~docv:"TEXT" ~doc:"The prompt.")
       and+ cwd = Arg.(value & opt string "/workspace" & info [ "cwd" ] ~docv:"DIR" ~doc:"The session's directory, in the sandbox.")
       and+ allow =
         Arg.(value & flag & info [ "allow" ] ~doc:"Allow what the agent asks permission for (default: reject).")
       in
       run @@ fun () ->
       let token = control_token () in
       Eio_main.run @@ fun env ->
       Eio.Switch.run @@ fun sw ->
       let clock = Eio.Stdenv.clock env in
       (* The host's log: it carries what agents and the board say. *)
       let log m = eline [ lit "coalesce: "; Shown.block m ] in
       let config =
         {
           Coalesce_agent.Attach.base = Uri.of_string control;
           token;
           sandbox;
           epoch = Coalesce_agent.Epoch.(next (generator ~now:(fun () -> Eio.Time.now clock)));
         }
       in
       match Coalesce_agent.Attach.connect ~log ~sw ~net:(Eio.Stdenv.net env) ~clock ~state:(Coalesce_agent.Attach.State.create ()) config with
       | Error (Coalesce_agent.Attach.Lost why) -> die 1 "%s" why
       | Error (Exited status) ->
           die 1 "the agent has exited: %s" (Coalesce_agent.Exit_status.describe status)
       | Ok link ->
           let module A = Coalesce_agent.Acp in
           let acp =
             A.over ~id_prefix:(Coalesce_agent.Epoch.to_string config.epoch) ~sw ~send:(Coalesce_agent.Attach.send link)
               ~receive:(fun () -> Coalesce_agent.Attach.receive link)
               ~on_update:(fun ~session:_ -> function
                 | A.Message_chunk s -> Render.out (Shown.block s); flush stdout
                 | A.Other _ -> ())
               ~on_permission:(fun ~session:_ (p : A.permission) ->
                 let pick kinds = List.find_opt (fun (o : A.option_) -> List.mem o.kind kinds) p.options in
                 let choice = if allow then pick [ A.Option_kind.Allow_once; Allow_always ] else pick [ Reject_once; Reject_always ] in
                 log (Printf.sprintf "permission: %s: %s" p.title (match choice with Some o -> o.name | None -> "cancelled"));
                 Option.map (fun (o : A.option_) -> o.option_id) choice)
               ~log ()
           in
           let outcome =
             try
               ignore (A.initialize acp);
               let session = A.new_session acp ~cwd in
               `Stopped (A.prompt acp ~session prompt)
             with A.Rpc_error { message; _ } -> `Failed message
           in
           say nl;
           (* As a shell reports it, a signal by name included (khq0yr4b:
              abscind sends "SIGKILL"). *)
           let status_code = function Some e -> Coalesce_agent.Exit_status.exit_code e | None -> 1 in
           match outcome with
           | `Stopped reason -> log ("stop reason: " ^ A.Stop_reason.to_string reason)
           | `Failed m -> (
               match Eio.Promise.peek (Coalesce_agent.Attach.ending link) with
               | Some (Exited status) ->
                   log ("the agent exited: " ^ Coalesce_agent.Exit_status.describe status);
                   raise (Exit_with (status_code status))
               | Some (Lost why) -> die 1 "%s" why
               | None -> die 1 "%s" m)
  in
  (* By hand, by whoever runs the host (xjqryv5a): the volumes, and a reset. *)
  let with_control c (control, control_token) f =
    let p = project c in
    let server = match c.conf.server with Some s -> s | None -> usage "no server configured" in
    let token = match c.conf.token with Some t -> t | None -> usage "no token configured" in
    let control_token = control_token () in
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let net = Eio.Stdenv.net env in
    let client = C.make ~sw ~net ~server ~token () in
    f ~project:p ~client ~control:(Coalesce_agent.Control_plane.control ~sw ~net ~base:control ~token:control_token ())
  in
  let volumes =
    cmd "volumes"
      ~doc:
        "List your sandboxes' volumes on the control plane, in use or kept, with what automatic collection does with \
         each and why (SPEC §10.4, Sandboxes). Read-only."
    @@ let+ c = common and+ cp = control_plane in
       run @@ fun () ->
       with_control c cp (fun ~project ~client ~control ->
           match Coalesce_agent.Sandbox_admin.volumes ~client ~control ~project with
           | Error e -> die 1 "%s" e
           | Ok [] -> line [ lit "No volume." ]
           | Ok l ->
               List.iter
                 (fun (x : Coalesce_agent.Sandbox_admin.line) ->
                   line
                     [
                       esc x.volume.vkey;
                       lit (if x.volume.in_use then "  in use  " else "  kept  ");
                       esc (Coalesce_agent.Sandbox_admin.status_to_string x.status);
                     ])
                 l)
  in
  let switch_check =
    cmd "switch-check"
      ~doc:
        "Print the switch's counts for this agent principal (g028244k's model, step 4): the sandboxes the switch would \
         make once and the unlabelled ones (its conditions), and previews of later moves' conditions. Read-only. Run \
         it as each agent principal of the project."
    @@ let+ c = common
       and+ cp = control_plane
       and+ forge =
         Arg.(value & flag & info [ "with-forge" ] ~doc:"The agent host opens pull requests (it runs with --forge-token-file): count the tasks at the forge without one.")
       in
       run @@ fun () ->
       with_control c cp (fun ~project ~client ~control ->
           match Coalesce_agent.Sandbox_admin.switch_check ~client ~control ~project ~forge with
           | Error e -> die 1 "%s" e
           | Ok chk -> List.iter (fun l -> line [ esc l ]) (Coalesce_agent.Sandbox_admin.check_lines chk))
  in
  let wipe_hosted =
    cmd "wipe-hosted"
      ~doc:
        "Empty every task's agent-host typed value in the project, in one commit with a note on the project: the \
         hosts compare each task again from its sandbox and the forge (C1's wipe, g028244k's model §6), for a switch \
         after going back. A project admin's, a person's; refused while an agent host of a project member holds its \
         lease (stop them first)."
    @@ let+ c = common in
       run @@ fun () ->
       with_client c (fun client ->
           let n = ok (C.wipe_hosted client (project c)) in
           if c.json then print_json (J.obj J.[ "wiped" @: int n ])
           else line [ lit (Printf.sprintf "%d typed value%s wiped" n (if n = 1 then "" else "s")) ])
  in
  let reset =
    cmd "reset"
      ~doc:
        "Reset a task's workstream sandbox: delete it with its volumes, so that the next one starts from scratch \
         (SPEC §10.4, Sandboxes). The agent's session in it is always lost. Refused while an agent host runs for \
         you (stop it first), and, unless $(b,--force), when the workspace holds work not pushed, or cannot be \
         inspected."
    @@ let+ c = common
       and+ cp = control_plane
       and+ t = Arg.(required & pos 0 (some string) None & info [] ~docv:"TASK")
       and+ force = Arg.(value & flag & info [ "force" ] ~doc:"Reset even if work would be lost (it is listed).") in
       run @@ fun () ->
       with_control c cp (fun ~project ~client ~control ->
           let task = ok (C.resolve client project t) in
           match Coalesce_agent.Sandbox_admin.reset ~client ~control ~project ~force ~log:(fun m -> Stdlib.prerr_endline m) task with
           | Error e -> die 1 "%s" e
           | Ok (risk, unrecorded) ->
               line [ lit "Reset: its sandbox and volumes are deleted; the agent's session in it is lost." ];
               if not (Coalesce_agent.Sandbox_admin.nothing_at_risk risk) then
                 line [ lit "Lost (forced): "; esc (Coalesce_agent.Sandbox_admin.at_risk_to_string risk) ];
               List.iter (fun m -> line [ lit "Reset done, but "; esc m ]) unrecorded)
  in
  Cmd.group (Cmd.info "agent" ~doc:"Run agents for your principal (SPEC §10.4).") [ host; sandboxes; attach; volumes; switch_check; wipe_hosted; reset ]

(* ---------- serve, admin ---------- *)

let data_t = Arg.(required & opt (some string) None & info [ "data" ] ~docv:"DIR" ~doc:"Server data directory.")

let serve =
  cmd "serve" ~doc:"Run the server."
  @@ let+ data = data_t
     and+ listen = Arg.(value & opt string "127.0.0.1:7777" & info [ "listen" ] ~docv:"HOST:PORT")
     and+ secure_cookies =
       Arg.(
         value & flag
         & info [ "secure-cookies" ]
             ~doc:
               "Always mark the session cookie $(b,Secure), for a server reached over https (by default, only \
                when the request says $(b,X-Forwarded-Proto: https)).")
     and+ allowed_hosts =
       Arg.(
         value & opt_all string []
         & info [ "allowed-host" ] ~docv:"NAME"
             ~doc:
               "Answer only requests addressed to $(docv) (the $(b,Host) header's name, any port, without case; \
                repeatable): any other gets $(b,421). Off by default. For a server on loopback reached without a \
                proxy, e.g. $(b,--allowed-host coalesce.localhost --allowed-host localhost): the guard against DNS \
                rebinding, and the board opened only by its own name.")
     and+ writes_per_minute =
       Arg.(
         value
         & opt int Coalesce_server.Write_limits.default.writes_per_minute
         & info [ "agent-writes-per-minute" ] ~docv:"N"
             ~doc:"The writes an agent principal may make a minute, all its projects together (drpj9vnv); past it, 429 with Retry-After. People are not limited.")
     and+ tasks_per_hour =
       Arg.(
         value
         & opt int Coalesce_server.Write_limits.default.tasks_per_hour
         & info [ "agent-tasks-per-hour" ] ~docv:"N" ~doc:"The tasks an agent principal may create an hour.")
     and+ artifact_bytes_per_hour =
       Arg.(
         value
         & opt int Coalesce_server.Write_limits.default.artifact_bytes_per_hour
         & info [ "agent-artifact-bytes-per-hour" ] ~docv:"BYTES" ~doc:"The bytes of artifacts an agent principal may write an hour.")
     and+ sizes = sizes_t in
     run @@ fun () ->
     let sizes = match Coalesce_core.Sizes.make sizes with Ok s -> s | Error e -> usage "%s" e in
     let limits = { Coalesce_server.Write_limits.writes_per_minute; tasks_per_hour; artifact_bytes_per_hour } in
     if writes_per_minute < 1 || tasks_per_hour < 1 || artifact_bytes_per_hour < 1 then usage "the agents' limits must be at least 1";
     let host, port =
       match String.rindex_opt listen ':' with
       | Some i -> (
           ( String.sub listen 0 i,
             match int_of_string_opt (String.sub listen (i + 1) (String.length listen - i - 1)) with
             | Some p -> p
             | None -> usage "invalid port in %s" listen ))
       | None -> usage "expected HOST:PORT"
     in
     try Eio_main.run (fun env -> Coalesce_server.Http_server.run ~secure_cookies ~allowed_hosts ~limits ~sizes env ~data ~host ~port)
     with Coalesce_server.Datadir.Locked m -> die 1 "%s" m

let admin_cmds =
  let init =
    cmd "init" ~doc:"Create a data directory and its first server admin; prints an API token."
    @@ let+ data = data_t
       and+ h = Arg.(required & opt (some string) None & info [ "handle" ] ~docv:"HANDLE")
       and+ name = Arg.(value & opt string "" & info [ "name" ] ~docv:"NAME")
       and+ file = password_file_t ~required:false in
       run @@ fun () ->
       let handle = parse_handle h in
       let password = Option.map read_password file in
       Option.iter
         (fun p -> match Coalesce_server.Password.check p with Ok () -> () | Error e -> usage "%s" e)
         password;
       let secret = Coalesce_server.Http_server.admin_init ~data ~handle ~display_name:name in
       Option.iter (Coalesce_server.Http_server.admin_set_password ~data ~handle) password;
       raw_for_scripts (secret ^ "\n")
  in
  let password =
    cmd "password"
      ~doc:
        "Set a human principal's web UI password directly in the data directory, and end its web sessions (to \
         recover a lost password; the server must be stopped)."
    @@ let+ data = data_t
       and+ h = Arg.(required & opt (some string) None & info [ "handle" ] ~docv:"HANDLE")
       and+ file = password_file_t ~required:true in
       run @@ fun () ->
       Coalesce_server.Http_server.admin_set_password ~data ~handle:(parse_handle h) (read_password (Option.get file))
  in
  let new_identity =
    cmd "new-identity"
      ~doc:
        "Give this data directory a new server identity, and print it (the server must be stopped). For a copy of \
         another data directory: until then it is the same server to a sandbox control plane, and its agent hosts \
         would take the original's sandboxes for their own."
    @@ let+ data = data_t in
       run @@ fun () -> line [ lit (Coalesce_server.Http_server.admin_new_identity ~data) ]
  in
  let validate =
    cmd "validate" ~doc:"Check a project's store for problems (SPEC §8.4); exit code 5 if any."
    @@ let+ data = data_t and+ pid = Arg.(required & opt (some string) None & info [ "project" ] ~docv:"PROJECT") in
       run @@ fun () ->
       Eio_main.run @@ fun env ->
       let dd = Coalesce_server.Datadir.v data in
       let git = Coalesce_store.Git.v (Eio.Stdenv.process_mgr env) ~git_dir:(Coalesce_server.Datadir.store_dir dd pid) in
       (* Read-only: no principals needed. *)
       (* Read-only: the sizes bound writes, of which there are none here. *)
       let store = Coalesce_store.Store.open_ ~sizes:Coalesce_core.Sizes.default ~principals:Coalesce_store.Store.anyone git ~branch:"coalesce" in
       let snap = Coalesce_store.Store.snapshot store in
       (* The warnings too (W1–W4, without the registry: membership and known
          principals are the server's): said, not failing. *)
       List.iter
         (fun w -> line [ lit "warning: "; esc (Format.asprintf "%a" Validate.pp_warning w) ])
         (Validate.warnings snap.state);
       match Coalesce_store.Store.problems snap with
       | [] -> line [ lit "ok" ]
       | ps ->
           List.iter (fun p -> line [ esc p ]) ps;
           raise (Exit_with 5)
  in
  let pre_receive =
    cmd "pre-receive"
      ~doc:
        "Validate the ref updates of a push, read from standard input (SPEC §8.4); exits non-zero to \
         reject the push. Run by the pre-receive hook the server installs in each store."
    @@ let+ branch = Arg.(value & opt string "coalesce" & info [ "branch" ] ~docv:"BRANCH")
       and+ git_dir =
         Arg.(value & opt (some string) None & info [ "git-dir" ] ~docv:"DIR" ~doc:"Repository (default: $(b,GIT_DIR), or the current directory).")
       and+ sizes =
         Arg.(
           value
           & opt (some string) None
           & info [ "sizes" ] ~docv:"SIZES"
               ~doc:"The server's sizes (name=value,…), written into the hook by the server; the defaults without it (an older hook).")
       in
       run @@ fun () ->
       (* Not readable: the push refused (fail closed), saying why. *)
       (* The one place that chooses the defaults: a hook written before
          the sizes were settings (an older server's) carries none, and its
          server then had these. *)
       let sizes =
         match Option.map Coalesce_core.Sizes.of_arg sizes with
         | None -> Coalesce_core.Sizes.default
         | Some (Ok s) -> s
         | Some (Error e) ->
             eline [ lit "coalesce: push rejected: the hook's sizes do not read: "; esc e ];
             raise (Exit_with 5)
       in
       let git_dir = match git_dir with Some d -> d | None -> Option.value (Sys.getenv_opt "GIT_DIR") ~default:"." in
       let updates = Coalesce_store.Store.parse_push_input (In_channel.input_all stdin) in
       Eio_main.run @@ fun env ->
       let git = Coalesce_store.Git.v ~quarantine:true (Eio.Stdenv.process_mgr env) ~git_dir in
       match Coalesce_store.Store.check_push ~sizes git ~branch updates with
       | [] -> ()
       | reasons ->
           (* To the terminal of whoever pushed: what the pushed files hold
              (names, contents) escaped. *)
           eline [ lit "coalesce: push rejected (SPEC §8.4):" ];
           List.iter (fun r -> eline [ lit "  "; esc r ]) reasons;
           raise (Exit_with 5)
  in
  Cmd.group (Cmd.info "admin" ~doc:"Local administration of a data directory.") [ init; password; new_identity; validate; pre_receive ]

(* ---------- The command tree, from the operations (24k5vpe0) ----------

   The CLI addresses every operation of the API (Coalesce_api.Operations):
   a field missing here fails to compile, and the command groups are built
   from this record, so a command it doesn't list isn't reachable. The
   commands that are no operation of the API (login, agent, mcp, watch,
   serve, admin) are added after. *)

type group = Project | Member | Principal | Profile | Token | Password | Task | Dep | Artifact

let group_info = function
  | Project -> Cmd.info "project" ~doc:"Manage projects."
  | Member -> Cmd.info "member" ~doc:"Manage project members."
  | Principal -> Cmd.info "principal" ~doc:"Manage principals."
  | Profile -> Cmd.info "profile" ~doc:"Manage agent profiles: how agents run (SPEC §9.2)."
  | Token -> Cmd.info "token" ~doc:"Manage API tokens."
  | Password -> Cmd.info "password" ~doc:"Manage web UI passwords (SPEC §1.2)."
  | Task -> Cmd.info "task" ~doc:"Create, inspect and update tasks."
  | Dep -> Cmd.info "dep" ~doc:"Manage dependencies (O4)."
  | Artifact -> Cmd.info "artifact" ~doc:"Manage artifacts (SPEC §5.2)."

let groups = [ Project; Member; Principal; Profile; Token; Password; Task; Dep; Artifact ]

let surface : (group option * int Cmd.t) list Operations.offer Operations.t =
  let project_ls, project_create, project_show, project_set = project_cmds in
  let member_ls, member_set, member_rm = member_cmds in
  let principal_ls, principal_add, principal_set = principal_cmds in
  let profile_ls, profile_show, profile_set, profile_rm = profile_cmds in
  let token_ls, token_create, token_revoke = token_cmds in
  let dep_add, dep_rm = dep_cmds in
  let artifact_ls, artifact_get, artifact_put, artifact_rm = artifact_cmds in
  let in_ g cmds = Operations.Offered (List.map (fun c -> (Some g, c)) cmds) in
  let top cmds = Operations.Offered (List.map (fun c -> (None, c)) cmds) in
  {
    Operations.task_create = in_ Task [ task_new ];
    task_edit = in_ Task [ task_edit ];
    task_links = Via "task_edit";
    task_fields = Via "task_edit";
    task_watchers = Via "task_edit";
    task_move = in_ Task [ task_move ];
    dep_add = in_ Dep [ dep_add ];
    dep_rm = in_ Dep [ dep_rm ];
    task_start = in_ Task [ task_start ];
    task_claim = in_ Task [ task_claim ];
    task_release = in_ Task [ task_release ];
    task_take = in_ Task [ task_take ];
    task_assign = in_ Task [ task_assign ];
    task_complete = in_ Task [ task_done ];
    task_review = in_ Task [ task_review ];
    task_reopen = in_ Task [ task_reopen ];
    task_cancel = in_ Task [ task_cancel ];
    task_delete = in_ Task [ task_delete ];
    task_give_up = in_ Task [ task_give_up ];
    task_lift = in_ Task [ task_lift ];
    task_read = Offered [ (Some Task, task_show); (Some Task, task_context); (None, log) ];
    task_list = in_ Task [ task_ls ];
    post = top [ post ];
    ask = Via "post";
    resolve = Via "post";
    project_log_read = Via "task_read";
    project_log_post = Via "post";
    artifact_put = in_ Artifact [ artifact_put ];
    artifact_get = in_ Artifact [ artifact_get ];
    artifact_list = in_ Artifact [ artifact_ls ];
    artifact_rm = in_ Artifact [ artifact_rm ];
    project_create = in_ Project [ project_create ];
    project_read = in_ Project [ project_ls; project_show ];
    project_settings = in_ Project [ project_set ];
    members_read = in_ Member [ member_ls ];
    member_set = in_ Member [ member_set ];
    member_rm = in_ Member [ member_rm ];
    principals_read = in_ Principal [ principal_ls ];
    principal_add = in_ Principal [ principal_add ];
    principal_edit = in_ Principal [ principal_set ];
    principal_disable = Via "principal_edit";
    tokens_read = in_ Token [ token_ls ];
    token_create = in_ Token [ token_create ];
    token_revoke = in_ Token [ token_revoke ];
    password_set = in_ Password [ password_cmds ];
    profiles_read = in_ Profile [ profile_ls; profile_show ];
    profile_set = in_ Profile [ profile_set ];
    profile_rm = in_ Profile [ profile_rm ];
    whoami = top [ whoami ];
    inbox_read = top [ inbox_cmds ];
    inbox_ack = Via "inbox_read";
    waiting_read = top [ waiting ];
    ready_read = top [ ready ];
    presence_read = Via "principals_read";
  }

(* The CLI's column of docs/operations.md (test/operations): one line per
   operation, "NAME<TAB>how". *)
let operations =
  cmd "operations" ~doc:"Show how this CLI offers each operation of the API (docs/operations.md)."
  @@ let+ () = Term.const () in
     List.iter
       (fun (name, o) ->
         let how =
           match o with
           | Operations.Offered l ->
               String.concat ", "
                 (List.map
                    (fun (g, c) ->
                      "`"
                      ^ (match g with Some g -> Cmd.name (Cmd.v (group_info g) (Term.const ())) ^ " " | None -> "")
                      ^ Cmd.name c ^ "`")
                    l)
           | Via other -> "via " ^ other
           | Withheld why -> "withheld: " ^ why
         in
         line [ lit (name ^ "\t" ^ how) ])
       (Operations.to_list surface);
     0

let main =
  let entries = List.concat (Operations.offered surface) in
  let in_group g = List.filter_map (fun (g', c) -> if g' = Some g then Some c else None) entries in
  let top = List.filter_map (fun (g, c) -> if g = None then Some c else None) entries in
  Cmd.group
    (Cmd.info "coalesce" ~version:Coalesce_server.App.server_version
       ~doc:"Hierarchical task tracking with dependencies, versioned in git.")
    ((login :: top) @ List.map (fun g -> Cmd.group (group_info g) (in_group g)) groups @ [ agent_cmds; mcp; watch; serve; admin_cmds; operations ])

(* cmdliner only accepts a command's options after the command, so the common
   options given before the subcommand (`coalesce -p P task ls`) are moved to
   the end of the command line (before any `--`). *)
let hoist_common argv =
  let valued a = List.mem a [ "--server"; "--token"; "--token-file"; "-p"; "--project" ] in
  let has_prefix p a = String.length a > String.length p && String.sub a 0 (String.length p) = p in
  let attached a =
    has_prefix "--server=" a || has_prefix "--token=" a || has_prefix "--token-file=" a || has_prefix "--project=" a || has_prefix "-p" a && not (has_prefix "--" a) in
  let n = Array.length argv in
  let rec lead i acc =
    if i >= n then (List.rev acc, i)
    else
      let a = argv.(i) in
      if a = "--json" || attached a then lead (i + 1) (a :: acc)
      else if valued a && i + 1 < n then lead (i + 2) (argv.(i + 1) :: a :: acc)
      else (List.rev acc, i)
  in
  let moved, rest_start = lead 1 [] in
  if moved = [] then argv
  else
    let rest = Array.to_list (Array.sub argv rest_start (n - rest_start)) in
    let rec split before = function
      | "--" :: _ as after -> (List.rev before, after)
      | x :: tl -> split (x :: before) tl
      | [] -> (List.rev before, [])
    in
    let before, after = split [] rest in
    Array.of_list ((argv.(0) :: before) @ moved @ after)

(* Backtraces recorded (xmtg3j0s): an unexpected exception a request's
   guard catches is said with its backtrace, a bug told from a flaky
   peer. *)
let () = Printexc.record_backtrace true

let () =
  (* Each Via names an offered operation (checked here, where every test
     running the CLI sees it). *)
  (match Operations.check surface with
  | [] -> ()
  | l ->
      eline [ lit ("coalesce: inconsistent CLI surface: " ^ String.concat "; " l) ];
      exit 125);
  exit (Cmd.eval' ~argv:(hoist_common Sys.argv) main)
