# Operations, and how each surface offers them

Generated from the surfaces' records over `Coalesce_api.Operations` by
test/operations (`dune build @runtest`, then `dune promote`): do not edit.
A surface that doesn't address an operation fails to compile.

| Operation | CLI | Web UI | MCP (agents) |
|---|---|---|---|
| `task_create` | `task new` | the tree's New task, a task's Add subtask | `create_subtask`, `create_task` |
| `task_edit` | `task edit` | a task's Edit form | `edit` |
| `task_links` | via task_edit | a task's Edit form: Links | via task_edit |
| `task_fields` | via task_edit | a task's Edit form: Custom fields | via task_edit |
| `task_watchers` | via task_edit | a task's Watch button, and the Edit form's Watchers | via task_edit |
| `task_move` | `task move` | a task's Move… button | `move` |
| `dep_add` | `dep add` | a task's Prerequisites: the add field | `add_dependency` |
| `dep_rm` | `dep rm` | a task's Prerequisites: Remove | `remove_dependency` |
| `task_start` | `task start` | a task's Start button | via task_claim |
| `task_claim` | `task claim` | a task's Claim (and Steal) button | `claim` |
| `task_release` | `task release` | a task's Give back button | `release` |
| `task_take` | `task take` | a task's Take button | via task_claim |
| `task_assign` | `task assign` | a task's Assign… prompt | withheld: a human operation: giving work to someone else is the sponsor's call (an agent hands off with release) |
| `task_complete` | `task done` | a task's Done button (forced: with a reason) | `complete` |
| `task_review` | `task review` | a task in review: Approve, Request changes… (for its reviewers) | `review` |
| `task_reopen` | `task reopen` | a done task's Reopen… prompt | withheld: a human operation: reopening done work is a review decision |
| `task_cancel` | `task cancel` | a task's Cancel… prompt | `cancel` |
| `task_delete` | `task delete` | a leaf's Delete… button, nothing depending on it | withheld: a human operation: deleting erases history; agents cancel instead |
| `task_give_up` | `task give-up` | withheld: no button until the agent host reads its typed value (g028244k's step 3); the CLI offers it | withheld: a human operation: giving the host's work up is a person's decision about it |
| `task_lift` | `task lift` | withheld: no button until the agent host reads its typed value (g028244k's step 3); the CLI offers it | withheld: a human operation: lifting a refusal of the host's work is a person's decision |
| `task_read` | `task show`, `task context`, `log` | a task's page | `context` |
| `task_list` | `task ls` | the project's tree | `list` |
| `post` | `post` | a task's composer | `post` |
| `ask` | via post | a task's composer, kind question | `ask` |
| `resolve` | via post | via post | `resolve` |
| `project_log_read` | via task_read | the project's Log | `project_log` |
| `project_log_post` | via post | the project's Log: its composer | `post_to_project` |
| `artifact_put` | `artifact put` | a task's Artifacts: Upload a file | `put_artifact` |
| `artifact_get` | `artifact get` | a task's Artifacts: a file's name | `get_artifact` |
| `artifact_list` | `artifact ls` | via task_read | `list_artifacts` |
| `artifact_rm` | `artifact rm` | a task's Artifacts: Remove | `remove_artifact` |
| `project_create` | `project create` | the project list's New project | withheld: a human operation: projects are set up by people |
| `project_read` | `project ls`, `project show` | the project list | withheld: a session works in the one project its host chose |
| `project_settings` | `project set` | the project's Settings: its repository | withheld: a human operation: a project's settings belong to its admins |
| `members_read` | `member ls` | the project's Settings: Members | withheld: a human operation: membership is administration |
| `member_set` | `member set` | the project's Settings: Members, a role or Add | withheld: a human operation: membership is administration |
| `member_rm` | `member rm` | the project's Settings: Members, Remove | withheld: a human operation: membership is administration |
| `principals_read` | `principal ls` | Agents: Principals | withheld: a human operation: the registry is administration |
| `principal_add` | `principal add` | Agents: Principals, Add | withheld: a human operation: the registry is administration |
| `principal_edit` | `principal set` | Agents: Principals, an agent's profile | withheld: a human operation: the registry is administration |
| `principal_disable` | via principal_edit | Agents: Principals, Disable… (server admins; asks who takes its open tasks) | withheld: a human operation: the registry is administration |
| `tokens_read` | `token ls` | Agents: Principals, an agent's Tokens | withheld: a human operation: credentials never go through an agent |
| `token_create` | `token create` | Agents: Principals, an agent's Tokens: New token | withheld: a human operation: credentials never go through an agent |
| `token_revoke` | `token revoke` | Agents: Principals, an agent's Tokens: Revoke | withheld: a human operation: credentials never go through an agent |
| `password_set` | `password set` | Me: Password | withheld: a human operation: credentials never go through an agent |
| `profiles_read` | `profile ls`, `profile show` | Agents: Profiles | withheld: a human operation: profiles configure agents; agents don't configure themselves |
| `profile_set` | `profile set` | Agents: Profiles, New or Edit | withheld: a human operation: profiles configure agents; agents don't configure themselves |
| `profile_rm` | `profile rm` | Agents: Profiles, Delete | withheld: a human operation: profiles configure agents; agents don't configure themselves |
| `whoami` | `whoami` | every page (who is signed in) | withheld: the session knows its principal: the host tells the agent who it is |
| `inbox_read` | `inbox` | Inbox | withheld: the host delivers the agent's notifications as prompts |
| `inbox_ack` | via inbox_read | Inbox: Acknowledge | withheld: the host acknowledges what it delivered |
| `waiting_read` | `waiting` | Waiting on you | via task_read |
| `ready_read` | `ready` | the project's Ready | withheld: the host decides what the agent works on |
| `presence_read` | via principals_read | Agents (online), and offline badges | withheld: the host's own business |
