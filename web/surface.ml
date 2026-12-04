(* The web UI against the operations (Coalesce_api.Operations, task
   24k5vpe0): for every operation, where people do it, and a scenario that
   shows it works: the page to open, the messages a person's clicks and
   typing send, and the request that must then go out. A missing operation
   fails to compile; test/web replays every scenario. *)

open Coalesce_core
open Coalesce_api

(** Names the scenarios use, supplied by whoever replays them. *)
type example = {
  project : string;
  task : Id.t;  (** a leaf task, with a direct prerequisite and an artifact *)
  prereq : Id.t;  (** [task]'s direct prerequisite *)
  other : Id.t;  (** another task of the project *)
  artifact : string;  (** [task]'s artifact *)
  me : Handle.t;
  agent : Handle.t;  (** an agent principal the caller sponsors *)
  profile : string;
  token_id : string;  (** one of [agent]'s tokens *)
  notification : string;
  file : Dom.js_object;  (** a file picked for upload (a browser File) *)
}

type offer = {
  where : string;  (** for people: where the UI offers it *)
  route : example -> Route.t;  (** the page to open *)
  steps : example -> App.msg list;  (** then, what the person does *)
  request : example -> string;  (** a request it must send: "METHOD /api/v1/PATH" (without the query), or "download …" *)
}

let api path = "/api/v1/" ^ String.concat "/" path
let get path = "GET " ^ api path
let t e = Id.to_string e.task
let task_path e rest = [ "projects"; e.project; "tasks"; t e ] @ rest
let on_task e = Route.Task (e.project, e.task)
let tm m = App.Task_msg m

let offered where route steps request = Operations.Offered { where; route; steps; request }

let surface : offer Operations.offer Operations.t =
  let edit e f v = [ tm Task_page.Edit; tm (Task_page.Set_form (f, v)); tm Task_page.Save ] in
  let act a e = [ tm (Task_page.Act a) ] in
  let action name e = "POST " ^ api (task_path e [ name ]) in
  let patch e = "PATCH " ^ api (task_path e []) in
  {
    Operations.task_create =
      offered "the tree's New task, a task's Add subtask"
        (fun e -> Route.New_task (e.project, Some e.task))
        (fun _ ->
          [
            App.New_task_msg (New_task.Set (Title, "A subtask"));
            App.New_task_msg (New_task.Set (Description, "Why."));
            App.New_task_msg New_task.Submit;
          ])
        (fun e -> "POST " ^ api [ "projects"; e.project; "tasks" ]);
    task_edit = offered "a task's Edit form" on_task (fun e -> edit e Title "New title") patch;
    task_links = offered "a task's Edit form: Links" on_task (fun e -> edit e Links "pr https://example.com/pr/1") patch;
    task_fields = offered "a task's Edit form: Custom fields" on_task (fun e -> edit e Fields "size=big") patch;
    task_watchers =
      offered "a task's Watch button, and the Edit form's Watchers" on_task
        (fun e -> [ tm (Task_page.Set_watching (e.me, true)) ])
        patch;
    task_move =
      offered "a task's Move… button" on_task
        (fun e -> [ tm Task_page.Ask_move; tm (Task_page.Move_input (Id.to_string e.other)); tm Task_page.Move_confirm ])
        (action "move");
    dep_add =
      offered "a task's Prerequisites: the add field" on_task
        (fun e -> [ tm (Task_page.Prereq_input (Id.to_string e.other)); tm Task_page.Add_prereq ])
        (fun e -> "PUT " ^ api (task_path e [ "deps"; Id.to_string e.other ]));
    dep_rm =
      offered "a task's Prerequisites: Remove" on_task
        (fun e -> [ tm (Task_page.Remove_prereq e.prereq) ])
        (fun e -> "DELETE " ^ api (task_path e [ "deps"; Id.to_string e.prereq ]));
    task_start = offered "a task's Start button" on_task (act Task_page.Start) (action "start");
    task_claim = offered "a task's Claim (and Steal) button" on_task (act Task_page.Claim) (action "claim");
    task_release = offered "a task's Give back button" on_task (act Task_page.Release) (action "release");
    task_take = offered "a task's Take button" on_task (act Task_page.Take) (action "assign");
    task_assign =
      offered "a task's Assign… prompt" on_task
        (fun e ->
          [ tm Task_page.Ask_assign; tm (Task_page.Assign_pick (Handle.to_string e.agent)); tm Task_page.Assign_confirm ])
        (action "assign");
    task_complete = offered "a task's Done button (forced: with a reason)" on_task (act Task_page.Done) (action "complete");
    task_review =
      offered "a task in review: Approve, Request changes… (for its reviewers)" on_task
        (fun _ -> [ tm (Task_page.Ask_reason Request_changes); tm (Task_page.Reason_input "Darker."); tm Task_page.Reason_confirm ])
        (action "review");
    task_reopen =
      offered "a done task's Reopen… prompt" on_task
        (fun _ -> [ tm (Task_page.Ask_reason Reopen); tm (Task_page.Reason_input "Not finished."); tm Task_page.Reason_confirm ])
        (action "reopen");
    task_cancel =
      offered "a task's Cancel… prompt" on_task
        (fun _ -> [ tm (Task_page.Ask_reason Cancel); tm (Task_page.Reason_input "Not needed."); tm Task_page.Reason_confirm ])
        (action "cancel");
    task_delete =
      offered "a leaf's Delete… button, nothing depending on it" on_task
        (fun _ -> [ tm Task_page.Ask_delete; tm Task_page.Delete_confirm ])
        (fun e -> "DELETE " ^ api (task_path e []));
    task_give_up = Withheld "no button until the agent host reads its typed value (g028244k's step 3); the CLI offers it";
    task_lift = Withheld "no button until the agent host reads its typed value (g028244k's step 3); the CLI offers it";
    task_read = offered "a task's page" on_task (fun _ -> []) (fun e -> get (task_path e [ "context" ]));
    task_list = offered "the project's tree" (fun e -> Route.Tree e.project) (fun _ -> []) (fun e -> get [ "projects"; e.project; "tasks" ]);
    post =
      offered "a task's composer" on_task
        (fun _ -> [ tm (Task_page.Composer_input ("Done with the walls.", 20)); tm (Task_page.Composer_kind "note"); tm Task_page.Post ])
        (fun e -> "POST " ^ api (task_path e [ "entries" ]));
    ask =
      offered "a task's composer, kind question" on_task
        (fun _ -> [ tm (Task_page.Composer_input ("Which colour?", 13)); tm (Task_page.Composer_kind "question"); tm Task_page.Post ])
        (fun e -> "POST " ^ api (task_path e [ "entries" ]));
    resolve = Via "post";
    project_log_read =
      offered "the project's Log" (fun e -> Route.Project_log e.project) (fun _ -> []) (fun e -> get [ "projects"; e.project; "project"; "entries" ]);
    project_log_post =
      offered "the project's Log: its composer"
        (fun e -> Route.Project_log e.project)
        (fun _ -> [ App.Project_log_msg (Project_log.Composer_input ("Editing SPEC.md.", 16)); App.Project_log_msg Project_log.Post ])
        (fun e -> "POST " ^ api [ "projects"; e.project; "project"; "entries" ]);
    artifact_put =
      offered "a task's Artifacts: Upload a file" on_task
        (fun e -> [ tm (Task_page.Upload ("plan.md", e.file)) ])
        (fun e -> "PUT " ^ api (task_path e [ "artifacts"; "plan.md" ]));
    artifact_get =
      offered "a task's Artifacts: a file's name" on_task
        (fun e -> [ tm (Task_page.Download e.artifact) ])
        (fun e -> "download " ^ api (task_path e [ "artifacts"; e.artifact ]));
    artifact_list = Via "task_read";
    artifact_rm =
      offered "a task's Artifacts: Remove" on_task
        (fun e -> [ tm (Task_page.Remove_artifact e.artifact) ])
        (fun e -> "DELETE " ^ api (task_path e [ "artifacts"; e.artifact ]));
    project_create =
      offered "the project list's New project"
        (fun _ -> Route.Home)
        (fun _ -> [ App.New_project `Open; App.New_project (`Id "shed"); App.New_project (`Name "Shed"); App.New_project `Submit ])
        (fun _ -> "POST " ^ api [ "projects" ]);
    project_read = offered "the project list" (fun _ -> Route.Home) (fun _ -> []) (fun _ -> get [ "projects" ]);
    project_settings =
      offered "the project's Settings: its repository"
        (fun e -> Route.Settings e.project)
        (fun _ ->
          [ App.Settings_msg (Settings.Set_url "https://github.com/o/r"); App.Settings_msg (Settings.Set_branch "main"); App.Settings_msg Settings.Save ])
        (fun e -> "PATCH " ^ api [ "projects"; e.project ]);
    members_read =
      offered "the project's Settings: Members" (fun e -> Route.Settings e.project) (fun _ -> []) (fun e -> get [ "projects"; e.project; "members" ]);
    member_set =
      offered "the project's Settings: Members, a role or Add"
        (fun e -> Route.Settings e.project)
        (fun e ->
          [
            App.Members_msg (Members.Set_role (e.agent, "viewer"));
            App.Members_msg (Members.Leaving_input (Handle.to_string e.me));
            App.Members_msg Members.Leaving_confirm;
          ])
        (fun e -> "PUT " ^ api [ "projects"; e.project; "members"; Handle.to_string e.agent ]);
    member_rm =
      offered "the project's Settings: Members, Remove"
        (fun e -> Route.Settings e.project)
        (fun e ->
          [
            App.Members_msg (Members.Set_role (e.agent, "remove"));
            App.Members_msg (Members.Leaving_input (Handle.to_string e.me));
            App.Members_msg Members.Leaving_confirm;
          ])
        (fun e -> "DELETE " ^ api [ "projects"; e.project; "members"; Handle.to_string e.agent ]);
    principals_read = offered "Agents: Principals" (fun _ -> Route.Principals) (fun _ -> []) (fun _ -> get [ "principals" ]);
    principal_add =
      offered "Agents: Principals, Add"
        (fun _ -> Route.Principals)
        (fun _ ->
          [
            App.Principals_msg Principals.Open_add;
            App.Principals_msg (Principals.Set (Handle, "helper"));
            App.Principals_msg Principals.Add;
          ])
        (fun _ -> "POST " ^ api [ "principals" ]);
    principal_edit =
      offered "Agents: Principals, an agent's profile"
        (fun _ -> Route.Principals)
        (fun e -> [ App.Principals_msg (Principals.Set_profile (e.agent, e.profile)) ])
        (fun e -> "PATCH " ^ api [ "principals"; Handle.to_string e.agent ]);
    principal_disable =
      offered "Agents: Principals, Disable… (server admins; asks who takes its open tasks)"
        (fun _ -> Route.Principals)
        (fun e ->
          [
            App.Principals_msg (Principals.Ask_disable e.agent);
            App.Principals_msg (Principals.Disable_input (Handle.to_string e.me));
            App.Principals_msg Principals.Disable_confirm;
          ])
        (fun e -> "PATCH " ^ api [ "principals"; Handle.to_string e.agent ]);
    tokens_read =
      offered "Agents: Principals, an agent's Tokens"
        (fun _ -> Route.Principals)
        (fun e -> [ App.Principals_msg (Principals.Show_tokens e.agent) ])
        (fun e -> get [ "principals"; Handle.to_string e.agent; "tokens" ]);
    token_create =
      offered "Agents: Principals, an agent's Tokens: New token"
        (fun _ -> Route.Principals)
        (fun e -> [ App.Principals_msg (Principals.Create_token e.agent) ])
        (fun e -> "POST " ^ api [ "principals"; Handle.to_string e.agent; "tokens" ]);
    token_revoke =
      offered "Agents: Principals, an agent's Tokens: Revoke"
        (fun _ -> Route.Principals)
        (fun e -> [ App.Principals_msg (Principals.Revoke (e.agent, e.token_id)) ])
        (fun e -> "DELETE " ^ api [ "principals"; Handle.to_string e.agent; "tokens"; e.token_id ]);
    password_set =
      offered "Me: Password"
        (fun _ -> Route.Me)
        (fun _ ->
          [
            App.Me_msg (Me.Set (Current, "old secret"));
            App.Me_msg (Me.Set (New, "a new long secret"));
            App.Me_msg (Me.Set (Again, "a new long secret"));
            App.Me_msg Me.Submit;
          ])
        (fun e -> "PUT " ^ api [ "principals"; Handle.to_string e.me; "password" ]);
    profiles_read = offered "Agents: Profiles" (fun _ -> Route.Profiles) (fun _ -> []) (fun _ -> get [ "profiles" ]);
    profile_set =
      offered "Agents: Profiles, New or Edit"
        (fun _ -> Route.Profiles)
        (fun _ -> [ App.Profiles_msg Profiles.New; App.Profiles_msg (Profiles.Set (Name, "fast")); App.Profiles_msg Profiles.Save ])
        (fun _ -> "PUT " ^ api [ "profiles"; "fast" ]);
    profile_rm =
      offered "Agents: Profiles, Delete"
        (fun _ -> Route.Profiles)
        (fun e -> [ App.Profiles_msg (Profiles.Delete e.profile) ])
        (fun e -> "DELETE " ^ api [ "profiles"; e.profile ]);
    whoami = offered "every page (who is signed in)" (fun _ -> Route.Home) (fun _ -> []) (fun _ -> get [ "whoami" ]);
    inbox_read = offered "Inbox" (fun _ -> Route.Inbox) (fun _ -> []) (fun _ -> get [ "inbox" ]);
    inbox_ack =
      offered "Inbox: Acknowledge" (fun _ -> Route.Inbox) (fun e -> [ App.Inbox_msg (Inbox.Ack [ e.notification ]) ]) (fun _ -> "POST " ^ api [ "inbox"; "ack" ]);
    waiting_read = offered "Waiting on you" (fun _ -> Route.Waiting) (fun _ -> []) (fun e -> get [ "projects"; e.project; "tasks" ]);
    ready_read = offered "the project's Ready" (fun e -> Route.Ready e.project) (fun _ -> []) (fun e -> get [ "projects"; e.project; "tasks" ]);
    presence_read = offered "Agents (online), and offline badges" (fun _ -> Route.Agents) (fun _ -> []) (fun _ -> get [ "presence" ]);
  }
