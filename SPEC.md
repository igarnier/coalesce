# Coalesce — Specification

Status: draft v0.6 (2026-11-11)

Coalesce is a server that tracks the work of software and other engineering
projects. Work is a hierarchy of tasks, plus dependency constraints between
tasks. People use it through a web UI. Agents and scripts use it through a
non-interactive CLI. All project state is stored as plain files in git.

Sections marked *(non-normative)* are suggestions. Everything else is a
requirement.

---

## 0. Terminology

| Term | Meaning |
|---|---|
| **Principal** | An authenticated identity: a human or an agent. |
| **Project** | A unit of work hosted by the server. It has its own store, members and tasks. |
| **Store** | The versioned state of one project: a git branch holding the files described in §7. |
| **Revision** | A commit on the store branch. A revision is the whole project state at one point in time. |
| **Task** | A node in a project's task forest (§3). |
| **Leaf / internal task** | A task with no children / with at least one child. |
| **Prerequisite / dependent** | If `B ∈ depends_on(A)`, then B is a prerequisite of A and A is a dependent of B. |
| **Entry** | An append-only item in a task's or project's log (§5). |
| **Artifact** | A mutable file attached to a task or project (§5). |
| **Event** | A fact computed from the difference between two revisions (§6). |
| **Notification** | An event delivered to one principal's inbox (§6). |

---

## 1. Principals, authentication, authorization

The design supports several users from the start. A single-user deployment is
just a server with one human principal.

### 1.1 Principals
Principals belong to the server, not to a project. A principal has:
- `handle`: matches `[a-z][a-z0-9-]{1,31}`. It is unique, immutable, and never reused, even after the principal is disabled.
- `kind`: `human` or `agent`.
- `display_name`.
- `sponsor`: agents only. The human principal accountable for the agent.
  An agent has one, an existing, enabled human (a human has none), checked when the agent is
  created and when its sponsor changes (`400`, field `sponsor`). A sponsor
  disabled later leaves its agents as they are, named (below).
- `disabled`: boolean.

### 1.2 Credentials
- **Humans:** password, hashed with argon2id. A login creates a web session: a cookie that is HttpOnly and SameSite=Strict, and a page token the page sends with every request: the cookie alone, which the browser sends to every server on the host name whatever its port, opens nothing (§9.2, *Web sessions*). Humans may also use API tokens, for the CLI. OIDC/SSO is planned for later; see §11.
- **API tokens:**
  - 256 random bits, shown once at creation and stored hashed.
  - Each token belongs to one principal.
  - Optional: an expiry, a restriction to a set of projects, and a role cap.
  - **A restricted token** (restricted to some projects, or capped at a
    role, or both; wq8n4gkc). A web session is never restricted.
    - In its projects: its principal's role there, at most the cap. A
      server admin's token restricted to projects keeps the admin's role
      (Admin) inside them, member or not, unless capped; outside them, and
      at server level, it is no admin at all.
    - Outside them: nothing. Those projects answer as if they did not exist
      (404).
    - At server level, only what an agent host needs: `whoami`, the
      project list, its principal's own lease, the principals and the
      presence, the inbox (and acknowledging), the live stream, and its
      principal's own profile. Every other server-level route answers `403
      restricted_token`: server-admin operations even for an admin's token,
      creating, listing or revoking tokens, a password, principals,
      profiles, projects. An allow-list: a route nobody classified is
      refused.
    - Never a server admin, whatever its principal is. It manages no token
      (creating, listing, revoking: 403), so it cannot undo its own
      restriction.
    - `whoami` says its restriction (`restriction: {projects, role_cap}`),
      so a client can tell why it sees less.
    - What it reads at server level is of its projects only: the project
      list, its inbox (and what acknowledging it reaches: another
      project's notification is as if absent), the live stream's hello,
      revisions and notifications. The principals and the presence are
      not filtered.
    - Its idempotency keys (§9.2) are its own: a key used by its
      principal's other tokens or sessions never replays for it, nor the
      reverse.
    - Created with `projects` (existing ones, at least one) and `role_cap`
      (`coalesce token create --restrict-to P … --role-cap R`); listed
      with both, by `coalesce token ls` and the web's token list alike
      (a restricted token never looks like an unrestricted one). The web
      does not create one yet.
  - Agents authenticate with tokens only.
  - **Who manages a principal's tokens.** Listing and revoking: the
    principal itself, a server admin, or, for an agent, its sponsor.
    Creating: a server admin, an agent's sponsor, or a human for itself;
    never an agent for itself, server admin or not. An agent's tokens are
    thus always issued by a person, and revoking them cuts the agent off.
    Each token records who issued it (`issued_by`, the caller that
    created it; for `admin init`'s, the admin itself), shown to whoever
    may list it.
    No API makes a principal a server admin: the only one is the human
    that `admin init` creates.
- **TLS:** multi-user deployments are expected to run behind TLS. The server terminates TLS itself or sits behind a reverse proxy.
- **Bootstrap:** `coalesce admin init` creates the first server-admin principal and prints a token. With `--password-file`, it also sets that principal's password.

### 1.3 Authorization
- A principal holds one **project role**: `viewer < member < admin`.
  - `viewer`: read everything in the project, including its inbox-relevant data. Read-only: a viewer posts nothing, so no question may wait on one (§5.1).
  - `member`: every task, entry and artifact operation (§4).
  - `admin`: member rights, plus managing project membership, project configuration, and `revert` (§8.5, not implemented yet).
- A **server admin** flag allows managing principals and projects.
- **Membership is explicit, for taking part** (4j87x21y). A project's
  *members* are the principals it lists at role `member` or `admin`, not
  disabled. Only they own, watch or review its tasks, are asked its
  questions, and are notified of it. A server admin not listed may still
  read, write and administer the project (its members, its settings), with
  an admin's access, but takes no part in it: nobody can ask him a question
  there, nor make him a reviewer, and he is not notified. To take part, he
  adds himself as a member. The one definition is `Registry.is_member`;
  the role decides access and administration only.
- Every principal named in a task (`owner`, `watchers`, `reviewers`) must be a member or admin of the project when the write happens.
- **Leaving** (bsterhc5). When a principal H may no longer work on a project
  (removed from it, made a viewer, or disabled), the same request cleans
  up after it, by the admin making the change. One revision (`leave: H`)
  does the following, with a note on each task changed:
  - H's open tasks go to the principal the request names (`reassign_to`, a
    member other than H). Without one, the request is refused (409,
    reason `holds_tasks`, listing them), so nothing is orphaned silently.
  - H is no longer a watcher, nor a reviewer. A task in review settles
    (§3.2): every remaining reviewer approving, it is done; none left, it
    goes back to its owner.
  - A question waiting only on H turns back to its asker, who asks someone
    else or closes it. One that also waits on others no longer waits on H.
  - Then the rules every operation goes through (jarb2423): a task that
    ends (done by the settling above) has its open question closed, its
    asker told (`closed`), said in the task's note; the export state of a
    task no longer done is dropped (a leave never takes a task out of
    done today: it only settles tasks into done).

  H also leaves the project's `reviewers` setting, and its notifications of
  the project are dropped. An agent whose sponsor cannot answer in a
  project has its questions go to the project's admins instead (§5.1).
- **The last admin** of a project can be neither removed nor demoted (409,
  reason `last_admin`).
- **Disabling** (server admins: `PATCH /api/v1/principals/{h}`
  `{"disabled": true, "reassign_to"?}`, `coalesce principal set H
  --disable [--reassign-to K]|--enable`, the Principals tab) is **revoke
  first, clean up after** (it is also the answer to a leaked token): H is
  disabled at once, its tokens and sessions stop working, whatever its
  projects hold. Then, in each project (a read-only one is skipped, logged),
  it leaves as above: its open tasks go to `reassign_to` where that one is
  a member, otherwise they stay H's, each with a note asking to assign it
  to someone (removing H from the project later, with `reassign_to`, hands
  them over). A project's failure (read-only, or any other) skips it, and
  the others go on. Disabling is the one exception to "a project keeps an
  admin": H's access must stop even if it is the last one. The answer says
  what was left (`"disabling"`: per project, `kept_tasks`, `skipped` and
  why, `no_admin`), and the CLI and the Principals tab show it. The agents
  H sponsored stay enabled, without an enabled sponsor: the answer names
  them (`"agents_without_sponsor"`), the Principals tab marks them, and a
  server admin gives each another (`PATCH /api/v1/principals/{h}`
  `{"sponsor": handle}`, `coalesce principal set H --sponsor K`). Enabling
  restores access, not memberships' side effects.
- **An agent host cut off** from its project (401, 403 or 404) suspends
  every sandbox it runs there, a turn in progress included: its own (its
  server's label), and also those under the project's keys that carry no
  server label, which it cannot check against tasks (the board refuses it).
  This can suspend another server's sandbox made before the label, of a
  project with the same id: deliberately (a principal cut off must have
  its agents stopped, and a suspension keeps everything); it lasts only
  while such unlabelled sandboxes remain, and it never removes one. The
  suspend is forced (abscind's `force=1`: without it, a sandbox in a turn is
  refused); no other suspend is. One recorded as suspended that may still run is
  suspended too, and one whose creation didn't finish is deleted, its volumes
  kept, if it is this server's (§10.4, *Actions*). Several are sent at once, and each is tried on
  its own, so that one that hangs holds no other. With its token
  revoked or its principal disabled (401 on its inbox), the host ends the pass
  it is in, does this, and then stops (pxeh5qns): once nothing may run any
  more, or after 5 minutes of trying each again every 5 seconds. A create or a
  resume without an answer may go on at the control plane for some time (10
  minutes are counted): its sandbox is
  suspended too, though it reads as suspended or isn't listed yet. Its log says
  which sandboxes may still run, as the board refuses it.
  A host **started** when its access is already gone (a 401 to its first
  request: pe3bcmze) does the same before it stops, as its sandboxes may run on
  from its last run. The board doesn't tell it which are its own, so a good
  start with sandboxes keeps that in a file beside its state file (`.access`,
  mode 0600): the principal, the server's identity, the project, and the SHA-256
  of the token. Only a start with that token uses it, and only if the server at
  the address still has that identity (`GET /api`, which needs no token).
  - **Once:** when nothing may run any more, the file is removed, by a running
    host's cut-off too. A supervisor that starts the host over and over then
    suspends nothing that another host runs by then. Until then, the next start
    goes on. A file that a host with a new token wrote meanwhile is left.
  - **A token replaced:** a good start with the new one replaces the file, so the
    old one's 401, which says nothing of the agent's access, stops nothing. On
    another machine, or under another address of the server, the file stays: a
    host started there with the old token ends the turns of the new one's
    agents, once.
  - **Not covered:** a create or a resume that was under way when the last run
    died isn't known to the next one. What it starts after the listing goes on.

---

## 2. Projects and stores

- One server hosts any number of projects.
- A project has:
  - `id`: a slug, unique on the server.
  - `name`.
  - members with roles.
  - a store.
- **Authoritative store:** a bare git repository managed by the server, plus a branch (default `coalesce`). The server never checks out a working tree. It reads and writes git objects and refs directly (§8).
- **Single source of truth:** the server's repository is the only authoritative copy. No other repository is ever merged back into it automatically; the only way in is a validated push to it (§8.4).
- **Optional read-only mirror** (*not implemented yet*, §13): after each new revision, the server pushes the branch to a configured remote. A diverging mirror is overwritten, never merged. This supports two layouts:
  - a separate repository dedicated to the task store;
  - an orphan branch (e.g. `coalesce`) in the project's code repository's remote.
- **Cross-project dependencies:** not supported in v1.

---

## 3. Task model

### 3.1 Fields

| Field | Type | Required | Set by | Notes |
|---|---|---|---|---|
| `id` | 8-char lowercase Crockford base32 | yes | server | Immutable. Generated at random, not sequentially, so tasks created on different branches don't collide. Stored as the task's directory name (§7). |
| `title` | string, one line, 1–200 chars | yes | user | |
| `description` | markdown, non-empty | yes | user | Stored as the body of `task.md`. |
| `owner` | principal handle | yes | user | The principal working on the task, or who will. Defaults to the creator. Any member can take ownership (O6). |
| `parent` | task id | no | user | Absent means the task is a root. |
| `depends_on` | set of task ids | no | user | Prerequisites. Siblings have no other order; use dependencies to express one. |
| `status` | see §3.2 | yes | server (via ops) | |
| `priority` | `p0`…`p3` | no | user | Default `p2`. |
| `labels` | set of strings `[a-z0-9:/._-]+` | no | user | |
| `due` | ISO-8601 date | no | user | |
| `links` | list of `{rel, target}` | no | user | `rel` is one of `commit`, `pr`, `issue`, `file`, `url`, `other`. A request (create, edit) with any other `rel` is refused with `400`, nothing stored, as a push is; `other` is one a request may send. A client reading a response takes a `rel` it does not know for `other` (a newer server may add some). |
| `acceptance` | markdown | no | user | Completion criteria. |
| `watchers` | set of principal handles | no | user | |
| `fields` | map string → string | no | user | Free key-value pairs. Keys match `[a-z0-9_.-]+`. |
| `created_at`, `created_by` | timestamp, handle | yes | server | Immutable. |
| `closed_at`, `closed_by` | timestamp, handle | iff closed | server | |
| `close_reason` | string | if cancelled, or completed with force; or completed (or submitted) with a reason given | user | |
| `cancelled_via` | task id | no | server | Set on descendants that were cancelled because an ancestor was cancelled. |
| `forced_over` | set of task ids | no | server | Prerequisites that were unsatisfied when the task was force-completed. |
| `reviewers` | set of principal handles | no | project admins | Who must approve the task's work before it is done (*Review*, §3.2). A new task takes its parent's reviewers as they are when it is created, or, at the top level, the project's `reviewers` setting (§10.4), unless a project admin gives others; only project admins change them, never through the owner alone. So splitting a task does not escape its review. A move under another task adds to the open leaves moved the reviewers of their new ancestors that they lack (adding needs no admin). W4 says when an open leaf still lacks an ancestor's (an admin's choice, or reviewers added to a parent later); the warnings are shown by `project show --warnings`, `admin validate` and the settings page. |
| `verdicts` | list of `{reviewer, approve: bool, at}` | no | server (via O13) | The reviewers' verdicts in the current round, one per reviewer at most. Stored as `[[verdicts]]` tables. |
| `round` | natural number | no | server (via O7) | How many times the task was submitted for review. Absent: 0. |
| `hosted` | the agent host's typed value (below) | no | agent host | The host's own state of the task: what it cannot observe again (g028244k's model, the artifact `model.md`). Stored as a `[hosted]` table, absent when empty, read strictly: a value that does not read is its file's problem (as I1's closed-state rules below). It sits beside the `host.` fields (§9.2) until they are removed; nothing writes it yet. |
| `waiting` | `{on: set of handles (non-empty), by: handle, since: timestamp, entry: entry key, turn: on\|by, choices: list of strings}` | no | server (via entries) | The open question on the task (§5.1): asked by `by` at `since`, in its entry `entry` (its key in the task's log, §7: the question's identity), of `on`, offering `choices`; `turn` says whether it waits on `on` (`on`) or on its asker (`by`, after a reply). Stored as `waiting_on`, `waiting_by`, `waiting_since`, `waiting_entry`, `waiting_turn` (absent: `on`), `waiting_choices`. A task file written before `waiting_entry` existed has none: the store finds the question (by `by`, at `since`) when it reads the file; a `waiting_entry` that names no question of the task by `by`, or none found, is a problem of the store. The JSON adds `waiting_for`, the principals whose turn it is. Information only: it does not affect readiness. |

Timestamps are UTC, RFC 3339.

The `[hosted]` table's keys:
- `work`: where the task's work is, as of its sandbox's last comparison. One of:
  - `unknown`: nothing known;
  - `nothing_to_push`: with `head`, the sandbox branch's tip it was judged at (absent: no such branch);
  - `waiting`: exported into the host's mirror, the push not done yet, with `head`, `since`, and `round` for a review round;
  - `at_forge`: this host pushed `head`, for review `round` if any;
  - `refused`: with `refusal` (`ours` or `repository`, with `refusal_text`; or `given_up`, with `given_up_by`; or `lost`, alone: the work waiting at `head` found in none of the mirror, the repository (the task's branch, the base, what was merged) and its sandbox's volume, at a tip or in its history, said once as `work_lost:<head>`), and the `head` refused if any.
- `turn`, on a workstream's root only: the turns started in its sandbox; with it, `compared`, the last turn a comparison covered (at most `turn`; absent: none since the mark was made, which reads as dirty), and `occupants`, the tasks with commits ahead in its volume as the last status read saw them, copies left out (a branch of a task pinned to another root whose tip is reachable from the host mirror's ref for its waiting or pushed work: the pending ref, or the task's branch as fetched from the forge after a fetch that answered; a checkout to read it, whose commits that ref keeps; kx0m7ttm, S1) (absent: never recorded; `[]`: recorded empty), with `occupants_at`, the turn they were read at. `compared` needs the occupants, read at or after it, so a clean mark's (`compared = turn`) were read at its turn. With them, `collecting = true` while the sandbox's volume is being collected, only when `compared = turn` (absent otherwise), or `resetting = true` while a person's reset of it is under way (`coalesce agent reset`), on a mark dirty or clean (absent otherwise); never both.
- `session`: the agent's session, to resume.
- `pin`: the root whose sandbox holds the work.
- `verdicts`: the host's verdicts on pushed rounds' pull requests, as `<round>:<verdict>`, with verdict `wrong_branch`, `moved` or `conflict`; at most one per round.
- `told`: what was said once, each as `<kind>[:<argument>]`. A head argument is a full object id; a round is at least 1; another argument is a word of `[a-z0-9_-]`. The kinds: `pushed:<head>`, `push_waiting:<head>`, `pr_failed:<head>`, `branch_moved:<head>` (the task's branch at the forge moved to that head, not by a push the host recorded) and `branch_gone:<head>` (the branch gone, its work at that head; the two replace `forge_outcome`, which no store held, 71mfyedm), `earlier_work:<head>`, `start_held:<word>`, `lost[:<head>]`, `unsettled_member[:<head>]`, `sandbox:<state>` (`refused`, `failed`, `unreadable` or `conflict`: any other word refused, 80f2dfbq B4c-2), `push_awaited:<round>`, `visit_given_up:<round>`, `work_lost:<head>`, and since 80f2dfbq's B4 `pr_outcome:<head>:<word>` (what became of the pull request at the head the host pushed: `merged`, `closed`, `moved` or `conflict`; `moved` and `conflict` are said once per round pushed: a `set_work` that records another round takes them back) and `rewritten_under:<head>` (the branch rewritten under the head waiting in the host's mirror), and since kx0m7ttm's S2, on a slot's root, `stray:<task>` (its volume holds a stray of that task: a branch with commits over the base and no copy, of a task pinned to another root, or unpinned and recorded in another volume too, this not its root by the rule; one note per stray; at most 16 `stray` marks on a root, an `add_told` past that refused: a volume with 16 strays or fewer has one each, with more 15) and `strays_more` (the 16th stray and beyond, one mark, its note saying how to list them), both taken back on a read of the sandbox that no longer finds them (they replace `held_across`, which no store held), and `sandbox_problem:<key>` (a sandbox problem told, the key after the first colon: at most 256 bytes of UTF-8, no control character; at most 16 on a task, an `add_told` past that refused, 80f2dfbq B4c-2). The set stays bounded: a work's change drops the marks about another head, and a round's the visitors' of earlier rounds (O14); `earlier_work`, `lost`, `unsettled_member` and `branch_moved` are one each, a new one replacing the old.

A key a state does not use (a `since` with `at_forge`, say) is an error. So is a head that is not a full object id.

### 3.2 Stored status

- **Leaf:** `todo | in_progress | in_review | done | cancelled`.
- **Internal task:** `open | cancelled`. An internal task's completion is never stored; it is derived (§3.3).

When the shape of the tree changes, stored statuses convert as follows:
- **A leaf gains its first child:**
  - from `todo` or `in_progress`, it becomes `open`;
  - from `in_review`, the operation is rejected;
  - from `done` or `cancelled`, the operation is rejected. A `done` leaf must be reopened first.
- **An internal task loses its last child:**
  - from `open`, it becomes `todo`;
  - from `cancelled`, it stays `cancelled`.

### 3.3 Effective status `eff(X)`

1. If X's stored status is `cancelled`, then `cancelled`.
2. Otherwise, if X is a leaf, its stored status.
3. Otherwise X is internal and not cancelled. Look at the effective statuses of its children:
   - all `done` or `cancelled`, with at least one `done` → `done`;
   - all `cancelled` → `cancelled`;
   - at least one `in_progress` or `done` → `in_progress`;
   - otherwise → `todo`.

An internal task counts an `in_review` child like an `in_progress` one.
`done` and `cancelled` are **terminal**. Effective status is never written to the store.

#### Review

A task with `reviewers` is done only once they all approve its work:
- **Submitting:** its owner's `complete` (O7) moves it to `in_review` and
  starts a new round (`round` + 1, `verdicts` cleared): approvals are of
  what was submitted. Each reviewer is notified (`review_requested`), and
  the task shows on their Waiting page until they give a verdict.
- **Verdicts** (O13): a reviewer approves, or requests changes, which sends
  the task back to `in_progress`, to its owner. Each verdict comes with a
  `message` saying it (and why), which notifies the owner. It may say its
  round (4dpmaecz): if another is under review, it is refused, as it is not
  about what was submitted since.
- **Done** once every reviewer's latest verdict in the round approves. A task
  with a pull request (field `host.pr`, §10.4) then waits for its merge: its
  owner (the agent host) completes it once merged (O7 from `in_review` with
  every approval). `host.pr` is written by the owner's host when it finds
  or opens the change (F-2); it is read by core alone, to hold an approved
  task in review until its host merges it; it is dropped on an owner change
  and on leaving done. It is the server's one fact that a pull request
  exists: the forge is host configuration the server can't see, and the
  typed value says where the work is, not that a change awaits a merge
  (80f2dfbq, B6a; coalesce-e8 on eb607deb).
- **Withdrawing:** the owner's `start` (O5) takes it back to `in_progress`,
  ending the round (its verdicts, and a forced submission's force).
- **The owner is never a reviewer** of its own task, even when listed (e.g.
  the project's reviewers copied to a task one of them owns): it is not
  counted, and gives no verdict. A task whose only listed reviewer is its
  owner has none.
- **Once in review,** `complete` is refused until every reviewer approves:
  withdraw it to change it and submit it again (a new round). An agent
  retrying `complete` cannot erase the verdicts given.
- **A forced submission** (unsatisfied prerequisites, with a reason) keeps
  its `forced_over` and reason through the review, to the completion.
- `in_review` is not terminal: dependents keep waiting.

### 3.4 Effective prerequisites and readiness

A dependency attached to a task applies to everything below it:
```
prereqs(L) = ⋃ { depends_on(A) | A ∈ ancestors_or_self(L) }
```

Each `P ∈ prereqs(L)` is in one of three states:
- **satisfied** if `eff(P) = done`;
- **broken** if `eff(P) = cancelled`;
- **pending** otherwise.

A non-terminal leaf has a **readiness**, which is independent of its status:
- **ready**: every prerequisite is satisfied;
- **broken**: at least one prerequisite is broken. A broken edge blocks until the owner rewires the edge, removes it, cancels the dependent, or force-completes it;
- **blocked**: otherwise.

A dependency on an internal task P is satisfied exactly when P's derived status is `done`. That is, it waits on every leaf under P.

### 3.5 Constraint graph

Each task X becomes two nodes:
- `gate(X)`: "every prerequisite of X and of its ancestors is satisfied";
- `end(X)`: "X is complete".

An edge `u → v` reads "u cannot happen before v". The edges are:
- `end(L) → gate(L)` for every leaf L;
- `end(X) → end(c)` for every child c of X;
- `gate(c) → gate(X)` for every child c of X;
- `gate(X) → end(Y)` for every `Y ∈ depends_on(X)`.

The graph is built over **all** tasks, terminal ones included. Its size is
linear in the number of tasks plus the number of edges.

### 3.6 Invariants

The store must satisfy these at every revision. Writes that would break them
are rejected (§8.4).

- **I1** — Every task has the required fields, well-formed per §3.1. Every text is valid UTF-8 (description, acceptance, close reason, field values, link targets). An open question waits on someone other than its asker, and its choices follow §5.1. `forced_over` and `close_reason` are only on a task in review, done or cancelled.
- **I2** — Every `parent` and `depends_on` reference resolves to an existing task in the same project. No task depends on itself.
- **I3** — The parent relation is acyclic, so the tasks form a forest.
- **I4** — The constraint graph (§3.5) is acyclic. Consequence: a dependency between a task and one of its ancestors or descendants is always rejected. The server reports this case with its own error code, `dep_ancestry`.
- **I5** — The stored status matches the task's kind (§3.2).
- **I6** — Every task below a task stored `cancelled` is effectively terminal (`done` or `cancelled`, §3.3).
- **I7** — `closed_at` and `closed_by` are present exactly when the stored status is `done` or `cancelled`.
- **I8** — Every stored-`cancelled` task has a `close_reason`. So does every task with a non-empty `forced_over`.
- **I9** — Review state (§3.2): `round` is never negative. A task `in_review` has reviewers other than its owner and has been submitted (`round` ≥ 1), and its verdicts are by its reviewers. No reviewer has two verdicts.
- **I10** — `cancelled_via` is set only on a stored-`cancelled` task. It names the ancestor whose cancellation cascaded, as it was then; the task may have moved since, or that ancestor been deleted.
- **I11** — The host's value (`hosted`) names no round past the task's `round`: not a waiting or pushed round, a verdict's, or a told mark's. No operation breaks it, since only the host's own writes change the value and the round only grows. What an operation can break (the pin's target deleted, a root moved under a parent) is checked when the host writes, not here.

Four of these rules are on the fields of a task's closed state: I1's last sentence, I7, I8 and I10. They are enforced when a task file is read, not checked afterwards. A file that breaks one is reported as its file's problem, with the same invariant, code and text, and its task is left out of the state. A dangling parent or prerequisite naming that task is not reported again, since its file's problem is the cause. A reference to a task that never existed is still I2. Either way the store is read-only until the file is repaired (§8.4).

These conditions are allowed but reported as **warnings**:
- **W1** — `owner`, a watcher, or `created_by` names a principal unknown to this server. This can happen when the store is imported.
- **W2** — A `done` leaf has a prerequisite that is not satisfied and not listed in `forced_over`. This can happen after a prerequisite is reopened (§4, O8).
- **W3** — The owner, a watcher or a reviewer of a task that is not terminal, or someone a question waits on (whatever its task's status), is not a member of the project. This can happen through a push, or when the store is imported.
- **W4** — An open leaf lacks a reviewer of one of its ancestors (other than its own owner): its completion, and so its ancestor's, escapes that reviewer. This can happen after a move, or for subtasks created before they took their parent's reviewers.
- **W5** — A task not effectively done, without reviewers and never submitted (`round` 0), carries `host.pr`, the merge gate of its work as it was when done (§9.2; since 80f2dfbq's B6, the one export key a host writes, the others inert): every operation that leaves done drops it, and a push may not, so it comes from a road not foreseen (or from before 22he4gt9). Its pull request's merge would close the task. The warning says how to remove it.

The warnings are listed in the project's representation (`warnings`, beside `problems`) when asked for (`GET /api/v1/projects/{p}?warnings=true`; at most 50, then their count). W3's membership is the operations' (a role of member or admin, not disabled).

---

## 4. Operations

Each operation:
- is performed by an authenticated principal with the `member` role or above;
- is atomic: it produces exactly one revision (§8.1);
- is rejected, with no effect, if any precondition fails or if the result would break an invariant.

Mutating operations accept an optional `if_match` etag (§8.3).

| Op | Preconditions | Effect |
|---|---|---|
| **O1 create**(title, description, owner, parent?, depends_on?, metadata…) | If a parent is given, it is not effectively cancelled and is not a `done` leaf nor a leaf `in_review` (§3.2). | New leaf with status `todo`. The parent converts per §3.2. |
| **O2 edit**(id, patch) | The patch touches only `title`, `description`, `priority`, `labels`, `due`, `links`, `acceptance`, `watchers`, `fields`, and `reviewers` (a project admin's only, else `403`). | Fields updated. |
| **O3 move**(id, parent \| root) | The new parent is not effectively cancelled and is not a `done` leaf nor a leaf `in_review` (§3.2). | `parent` changes. The old and new parents convert per §3.2. |
| **O4 dep_add**(x, y) / **dep_rm**(x, y) | For `dep_add`: `eff(x)` is not terminal. | `depends_on(x)` updated. |
| **O5 start**(id) | Leaf, status `todo`, or `in_review` (withdrawing it). Actor is the owner. | Becomes `in_progress`. Readiness is not required. |
| **O5b claim**(id, steal?) | Leaf, status `todo` or `in_progress`. Actor is a project member. If the task is `in_progress` and owned by someone other than the actor, `steal` is required. | `owner := actor` and status `in_progress`, in one revision: `take` then `start` as a single operation. Readiness is not required. A no-op if the actor already has it in progress, or in review (a claim does not withdraw it: `start` does, O5). Of several concurrent claims of a `todo` task, exactly one succeeds; the others fail with `steal_required` (§8.2). |
| **O5c release**(id) | Leaf, status `in_progress`. Actor is the owner. | Back to `todo`; the owner stays. For giving up work, so that the task returns to its owner's ready tasks. To hand it to someone else, assign it instead (O6). |
| **O6 assign**(id, handle, steal?) / **take**(id, steal?) | `eff(id)` is not terminal. `handle` is a project member. If the task is an `in_progress` leaf owned by someone other than the actor, `steal` is required. | `owner := handle`. An owner change withdraws a task in review (its verdicts cleared) and drops its `host.` fields and the owner-bound parts of the host's value (§3.1). `take` is `assign` to the actor itself. |
| **O7 complete**(id, force?, reason?) | Leaf, not terminal. Actor is the owner. Must be **ready**, unless `force` (or forced when submitted). `force` requires `reason`. `in_review` only once every reviewer approves. | Without reviewers, or `in_review` with every reviewer approving: becomes `done`, sets `closed_*`; with `force`, records the unsatisfied prerequisites in `forced_over` and the reason. A reason given with nothing to force past is kept as the `close_reason` all the same (7qc1qcd7: it was dropped); a blank one is absent (§9.2). Otherwise (reviewers): submits it, becoming `in_review` (*Review*, §3.2), a forced submission keeping both, a reason given at the submission standing unless the completion gives one. A forced submission whose prerequisites are all done by its completion forces past nothing (`forced_over` empty) and keeps its reason as the `close_reason`. |
| **O13 review**(id, approve, round?) | Leaf, status `in_review`. Actor is one of its `reviewers`, not its owner. `round`, if given, is the task's. | Records the actor's verdict for the round (replacing an earlier one). A request for changes makes it `in_progress`; the last approval makes it `done`, unless it has a `host.pr` field. |
| **O8 reopen**(id, reason) | Leaf, status `done`. | Becomes `todo`. Clears `closed_*`, `forced_over` and `close_reason`; the reason is recorded in the commit message, shown on the timeline with its revision (§8, *Timeline item*). Like any exit from done, it drops the agent host's export state, the task's and that of its ancestors no longer done (§9.2). Dependents are notified (§6) but not reopened. Their completion may now raise W2. |
| **O9 cancel**(id, reason) | `eff(id)` is not terminal. | X and every non-terminal descendant are stored `cancelled`, with `closed_*` and `close_reason`. Descendants also get `cancelled_via = X`. `done` descendants are left unchanged. Cancellation spreads down the hierarchy only, never along dependency edges. It can be undone only with `revert` (§8.5, not implemented yet: until then, not at all). |
| **O10 delete**(id) | Leaf. No task lists it in `depends_on`. | Removes the task's directory. Meant for tasks created by mistake; use `cancel` for anything else. Git history keeps the content. |
| **O11 post**(target, kind, body) | `target` is a task or the project. | Appends an entry (§5.1). |
| **O12 artifact_put**(target, path, content) / **artifact_rm** | Size within the server's artifact size, 10 MiB by default (§10.4, Bounds; a push too). | Creates, replaces or removes an artifact (§5.2). |
| **O14 host**(id, updates) | Only through an agent host's marked client (`X-Coalesce-Via: host`): a person has no host (`403 forbidden`, `reason: hosted`), an agent unmarked gets `reason: host_fields`. Each update is the actor's to write (below), else `403`, `reason: hosted`. A sandbox's mark goes on the task its volume is keyed by. Only `turn` needs a slot's root, since it makes a sandbox: a tree root, a task others are pinned to, or a task where §10.4's rule stops a climb (its parent is another principal's, or it is open and its parent is closed); else `409 precondition`. `occupants` goes on any task (a volume that exists is compared wherever its task now sits, moved), and `compared`, `collecting`, `resetting`, `collected` and `not_collected` on any task that has a mark (or gets one from `occupants` in the same write), else `409 precondition`. `occupants` comes from a status read of a running sandbox, but for one: a new work volume's first mark, written on a root with no mark before the volume is made, in one batch (`turn` from none, `occupants` empty at 1, `compared` at 1): clean, true because no turn has run there (every prompt writes its own `turn` first). A mark left without a volume needs nothing when clean, and when dirty says the volume lost (SH-3), as any slot's. A pin names an existing task, else `409 precondition`. | Applies the agent host's typed writes of `hosted` (§3.1) in order, all or none: `set_work` (a compare-and-set of the work, from what was read to the next case: stale, `409`, `reason: stale`, when the work changed since; refused, `409 precondition`, when it is not a host's edge: from any case but a person's give-up, into nothing to push, waiting, at the forge, or refused by the host or the repository; and into unknown on a task without export work, open or cancelled, when its branch left the head its value names), `turn` (the root's sandbox starts a turn: a compare-and-set of the turn read; stale while its volume is being collected or reset; on no mark, a mark never compared), `occupants` (the tasks with commits ahead in the volume, from a status read with no turn running, written whether or not the slot is then marked clean: stale if a turn started since that turn, or while collecting or resetting; on no mark, from turn 0, a mark never compared, still dirty), `compared` (a comparison covered that turn: stale if one started since, or while collecting or resetting; refused, `409 precondition`, unless the occupants were recorded at that turn, `occupants` first in the same batch, on no mark too), `collecting` (the volume's collection begun: stale unless the mark is clean at that turn, or while resetting; written again by any slot host to finish it), `resetting` (a person's reset begun: stale unless the mark is at that turn, dirty or clean; the rest of the mark is kept as it is), `collected` (the volume destroyed, after a collection or a reset: its `stray` and `strays_more` marks go with it (kx0m7ttm, S2), the mark stays, its turn moved on by one, clean with no occupants, and the next turn goes on from it, so a turn number is never reused for a root and every write read before the collection is stale after it), `not_collected` (the collection or the reset given up: the mark as it was, clean after a collection, dirty or clean with its occupants after a reset), `add_told`, `remove_told`, `set_session`, `set_pin` (a compare-and-set from the pin as read: stale unless the task's pin is `expected`; 80f2dfbq, B5a), `set_verdict`. A `set_work` that changes the work drops the told marks about another head (`pushed`, `push_waiting`, `pr_failed`, `branch_moved`, `branch_gone`, `work_lost`, `pr_outcome`, `rewritten_under`) and the visitors' marks of earlier rounds, and one that changes the round the work records drops `pr_outcome`'s `moved` and `conflict` (80f2dfbq, B4b: told again at the next approval); adding an `earlier_work`, `lost` or `unsettled_member` mark replaces the one of its kind (80f2dfbq, B4: the told set bounded). The marks of a condition that ends and may come back (`start_held`, `sandbox`, `lost`, `unsettled_member`, `earlier_work`, `stray`, `strays_more`) are taken back with `remove_told` when it ends, so that it is said again if it returns. |
| **O15 give_up**(id, reason) | A person's, never an agent's (its own task's included: an agent ending its own attempt is its host's refusal, O14): the person behind the task's owner (the owner, for a person's task; its sponsor, for an agent's) or a project admin. `reason` is required, recorded in the commit message and shown on the timeline with its revision. | The agent host's work on it is refused, given up by the actor, at the head it was at (already given up: nothing). The host stops trying to push it until a lift (model 2.2); its sandbox's volume is kept until a reset (`coalesce agent reset`). |
| **O16 lift**(id) | As O15. The work is refused (given up, or by the host or the repository). | The work becomes `unknown`: the host compares its sandbox again and acts on what it finds. It is also how a person has a refused export made again (§10.4, Code). |

**Who writes what of `hosted`** (O14): the task's owner's host, any update; the host of one of the task's reviewers, or of someone its open question waits on (a visitor), only adding the told marks `push_awaited` and `visit_given_up`; on a slot's root, the host of a principal who owns the root, or a task under it or pinned to it, or a task the stored mark records as an occupant (whoever runs its sandbox: its key is the root's), only the mark's updates (`turn`, `occupants`, `compared`, `collecting`, `resetting`, `collected`, `not_collected`). An occupant's host has that right only once an entitled host has recorded it. Those same hosts of a root with a mark (the slot's hosts) may also add and remove the told mark `unsettled_member` on a member of that slot (a task under the root's tree top, pinned to it, or recorded on its mark): another owner's member they find unsettled is said once; and the told marks `stray` and `strays_more` on the root itself, whoever owns the stray's task (S2: a fact about the volume, not the task). An owner change (O6, a steal, a reassignment on leaving) sets the work to `unknown` and drops the session, the verdicts and the told marks, the previous owner's; it keeps the pin and the mark, which say where the work is, not whose, and the `stray` and `strays_more` marks, which are about the root's volume (kx0m7ttm, S2). Leaving done drops nothing of it.

An operation that changes nothing (e.g. assigning a task to its current owner)
succeeds without creating a revision.

**Ownership rule.** Ownership says who works on a task, not who may touch it.
Only the owner may start or complete a leaf. Anyone else who wants to work on it
takes it first (O6), or claims it (O5b) to take and start it at once. Claiming
is the safe way for agents to pick up work: with `take` then `start`, another
principal can take the task between the two operations. Taking a task that someone else has in progress requires
`steal`, which notifies the previous owner (`owner_changed`). This is how a task
held by an agent that died is recovered. Every other operation is open to any
member, within the rights below.

**Rights** (qcx8sb59, Ilias's rule set 2). A person may do any operation, as
above. An agent changes only its own work: the tasks of a subtree it owns
(the task, or one of its ancestors, is its own). The rule is on the task an
operation names; refused, `403 forbidden`, `reason: not_yours`.

| Operation | An agent may |
|---|---|
| O1 create | under a task of its own, or at the root (the new task's owner may be anyone) |
| O2 edit | edit a task of its own; on any task, add or remove itself as a watcher (any other change to watchers or reviewers is an edit) |
| O3 move | move a task of its own, under one of its own or to the root |
| O4 dep_add, dep_rm | make a task of its own depend on any task, or stop |
| O5 start, O5c release, O7 complete | as before: the owner's only |
| O5b claim | claim a task of its own; another's only when nobody has started it (`todo`, ready, without `steal`). Another's started task gets `steal_required` without `steal`, as for anyone (of concurrent claims, the losers get it, §8.2); with `steal`, `not_yours` |
| O6 assign, take | give a task of its own to someone |
| O8 reopen, O9 cancel, O10 delete | a task of its own |
| O11 post | anywhere, as before; a question's closing, as before (its asker, those it waits on, the task's owner) |
| O12 artifact_put, artifact_rm | on a task of its own, anything; on another's, add a new artifact (as posting: a review visit's transcript) but neither replace nor remove one; on the project, anything |
| O13 review | as before: a reviewer's |
| O14 host | as above (its own rights, through its host only) |
| O15 give_up, O16 lift | never: a person's decision about the host's work |

What an operation on its own task changes on others' is allowed: a
parent's derived status, `host.pr` dropped from an ancestor no
longer done (§9.2), notifications, a dependent's readiness. Three
properties, said so that they are known:
- **Claiming makes a task one's own.** An agent can make any ready `todo`
  task its own by claiming it (how an agent takes up work nobody is on),
  and then has an owner's rights over it. What the rule protects is work
  somebody has started, and every task that is not ready.
- **A subtree includes others' tasks.** An agent that owns a task may edit,
  cancel or delete a subtask a person owns inside it: whoever owns a parent
  runs its breakdown.
- **Roles grant nothing here.** An agent that is a project's admin is
  bound all the same: an admin's powers are over membership and settings.

The rule composes with the others by narrowing only: a restricted token
(§9.2) narrows what its holder may do further, an agent session's tools
keep to its task's subtree (§10.5), inside its principal's own, and the
agent host's mark (§5.1) grants nothing past the rule. A push (§8.4) is not
an agent's: the store takes pushes only through its files, never with a
token.

---

## 5. Log: entries and artifacts

The log holds everything another principal would need to take over a task. It
has two parts: entries, which are append-only, and artifacts, which are
mutable files. Both exist per task and per project, and both are versioned in
the store.

### 5.1 Entries
- **Kinds.** The kind says what the entry is for and who should read it.
  `message` and `question` are the only kinds that notify anyone (§6.2). The others are
  read when someone looks at the task, mostly through its context bundle
  (§5.3). The default kind is `note`.

  | Kind | What it records | Who it is written for | Notifies |
  |---|---|---|---|
  | `note` | A working log: progress, findings, commands run, dead ends. It can be terse. | The author, and anyone auditing the work later. | No one |
  | `decision` | A choice that constrains later work, with the alternatives considered and the reasons. It holds until a later `decision` overrides it. | Anyone working on the task or its subtree, now or later. | No one |
  | `handoff` | A snapshot of the task, meant to be read on its own without the rest of the log. Recommended sections: *State*, *Next steps*, *Pitfalls*. | Whoever takes over: posted before stopping mid-task, giving the task back, or reassigning it. The latest one supersedes earlier ones. | No one |
  | `message` | Dialogue: an answer, a request, a status ping. | Other principals, who should react. | The owner and watchers; the sponsor of an agent author; `@handle` mentions |
  | `question` | A message that waits for an answer: the author needs input or a confirmation before going on. Tasks only. | The principals it waits on (below). | As `message` |

  When choosing a kind:
  - Use `decision` rather than `note` if a later reader should not reopen
    the question.
  - Use `message` rather than `note` if someone should see it now rather
    than when they next read the task.
  - A `handoff` restates what matters from earlier entries instead of
    pointing at them.
- **Questions open discussions.** Posting a `question` on a task with no
  open question sets its `waiting` (§3.1) in the same revision. It waits on
  the principals the question mentions; without mentions, on the author's
  sponsor if the author is an agent; otherwise on the task's owner. A
  question that would wait on nobody (the owner asking without mentions) is
  rejected with `400`, and so is one that would wait on someone who cannot
  answer it: a principal whose role in the project is below `member` (a
  viewer, §1.3), a disabled one, or a mentioned handle that is no
  principal; the error names them. The question stays open until it is closed: replies
  do not close it, so a follow-up question ("what do you mean by X?") is
  part of the same discussion.
- **Turns.** While a question is open, a `message` or `question` by one of
  the principals it waits on passes the turn to the asker (`turn = by`), and
  the asker gets `replied` (§6.2); a `message` by the asker passes it back
  (`turn = on`). A `question` by the asker replaces the open one (new text,
  choices and addressees; the turn goes to them). At most one question is
  open on a task: a `question` by anyone else is rejected with `409`
  (`reason = question_open`, `details.asker`). Entries by others, and
  notes, decisions and handoffs, leave it as it is.
- **Closing.** A question is closed (`waiting` cleared) when:
  - one of those it waits on replies with a `message` that is one of its
    choices (case and surrounding blanks aside); a `question` by them
    whose body is one of the choices does not close it: it passes the
    turn as any question by them does (*Turns*), since asking back is not
    answering (85c6z24k);
  - its asker, one of those it waits on, or the task's owner posts an
    entry with `resolve` (any kind; stored as `resolves = true`; anyone
    else gets `400`, and so does `resolve` with no open question). For one
    of those asked, this is answering in their own words: the entry is the
    decision, recorded as theirs;
  - the task becomes done or cancelled (itself, or by an ancestor's
    cancel): its question is closed, `waiting` cleared (1berpftx), and its
    asker gets `closed`; those it waited on no longer find it in their
    waiting lists, without a notice: "a question you had not answered was
    closed" is noise more often than news. A question may still be asked
    on a done or cancelled task, and is open until closed, as on any: a
    question is open exactly when the task's `waiting` is there, whatever
    its status (dncsnw0y). It is in the waiting list of whoever has the
    turn, replies pass the turn, and no second one is asked. A reopen
    clears a question asked before the task was closed (kept by stores from
    before), not one asked since; one asked in the close's own second
    counts as before.

  The asker gets `closed` when someone else closes it. The rights (§4,
  qcx8sb59) leave this as it is, for agents too.
- **Choices:** a question may suggest answers (`choices`: up to 10
  distinct one-line strings, at most 100 bytes each; only questions have
  them). They are stored in the entry (`choices = [...]` in its front
  matter) and in the task's `waiting`, and offered as buttons by the web
  UI; any other reply keeps the discussion going.
- **Fields:** `author`, `at`, `kind`, a markdown `body`, for a question its `choices`, `resolves` when it closed the task's question, and `via_host` when its author's agent host wrote it as itself.
- **The host's mark (`via_host`):** an agent's own posts and those its agent host (§10.4) writes as itself share the agent's principal; the mark tells them apart. The host writes its own (its permission questions, its notes on visits, sandboxes, exports and forge events) with `X-Coalesce-Via: host` (§9.2), and `X-Coalesce-Marks: N`, the version of the typed marks it writes (absent: 0; not an integer, `400`, as an unknown `X-Coalesce-Via`; below the server's minimum, `409 conflict`, `reason = host_too_old`); the tools it serves its agent never send it. Only an entry's post carries it: the message an operation posts with it (a verdict's, `say`, §4) is never marked. The server stores `via_host = true` in the entry and serves it; a push cannot set it (refused). The web UI shows it as an "agent host" badge, the CLI and the MCP tools as "`<agent>` (its agent host)".
- **The host's fields** (vsvf20m2): the same mark is the only way an agent's `host.` fields are written (its export, its review round, its sandbox's state, its pull request, its session; and the names from before the prefix, `export`, `pr`, …). A write that sets or unsets one is accepted only from the task's owner (as before) and, when the owner is an agent, only with `X-Coalesce-Via: host`; otherwise `403 forbidden`, `reason: host_fields`. The owner at the time of the write decides. A human's own tasks need no mark (a human has no host). **Whom it stops:** the agent itself, its tools, and a plain client with its token; not a person holding that token (the mark is a header), and not the project's people: a person can take the task (O6), and as its human owner write the fields unmarked, or delete the task. Another agent cannot (§4, Rights: it changes only its own subtrees). The mark protects the host's fields from its own agent, not from the project's people, who are trusted with its sandboxes by more than one road.
  - **The host's question:** while the open question on a task is one its agent host asked (marked), the agent's own writes (unmarked) cannot replace it with another question, nor close it with `resolve`: `409` (`reason = host_question`, `details.agent`). The host's own writes can; those it asks answer it as any question; the agent may still post beside it (notes, messages), and closing the task closes it as any question. Its agent cannot, then, swap a question of its own in for the host's (a permission request, §10.4) before it is answered.
  - **Its limits:** it holds against an agent that only reaches the server through its host's tools (in a sandbox, the host holds the token). An agent that holds its principal's token (a local agent with the token in its environment, or its sponsor's own scripts) can send the header itself: the mark then says the host's client wrote it, not who drove it.
- **Mentions:** `@handle` in a `message` or `question` body creates a mention (§6), except in code: code spans (a run of backticks closed by a run of the same length, possibly across the lines of a paragraph), fenced code blocks (```` ``` ```` or `~~~`) and indented code blocks (four spaces, not continuing a paragraph), as in CommonMark. Mentions are parsed when the entry is read and are not stored separately.
- **Append-only:** entries are immutable. To correct one, post a new entry.
- **Order:** entries are ordered by `at`, then by filename. Discussion is one linear stream per task and one for the project. There are no replies or threads in v1.
- **Timeline:** when a timeline is read, the server merges the entries with system events taken from the git history (status changes, edits, dependency changes) into a single chronological view.

### 5.2 Artifacts
- An artifact is any file under a task's or the project's `artifacts/` directory. Nested paths are allowed. Typical uses: memory files, design documents, diagrams, transcripts.
- **Its path** (ydc9why4), when written (the API, or a push adding or changing it): segments separated by `/`, each non-empty, not `.` or `..`, at most 255 bytes, at most 1024 in all; valid UTF-8 with no control or invisible character (those `Shown` escapes, §10.1), newline and tab included, and no backslash; and a legal entry of a git tree people clone: no segment `.git` or beginning with `.git` in any letter case, nor `git~1` (its NTFS short name), none ending in a dot or a space, none with leading or trailing blanks. A file and a directory of one name cannot both be (`409 path_conflict`). Only plain files (no symlink, no gitlink) among what a push adds or changes; an entry already there does not block later pushes. Names already stored that break the rule are still listed, read and removed. Names that differ only in letter case or in Unicode normalisation are distinct in the store and may collide in a checkout on some file systems: a known limit.
- In the API, each segment of `…/artifacts/<path>` is percent-decoded exactly once (a malformed escape, or one decoding to `/`, is refused): `my file.md` is stored as `my file.md`. Clients encode each segment.
- Artifacts are mutable. Their history is the git history.
- Binary files are allowed, within the size limit. LFS is out of scope for v1.

### 5.3 Context bundle
`task context <id>` returns one deterministic document that brings a new
principal up to speed on a task. It contains:
1. The task's fields, effective status and readiness.
2. Its ancestors, from the root down: title and description of each.
3. Its effective prerequisites with their states, and its direct dependents.
4. Its children, each with title, effective status and owner.
5. The full timeline (§5.1).
6. The list of artifacts. Text artifacts under a size threshold are inlined, if requested.

**The agents' bundle is bounded** (j8kjmqq1): what the `context` tool gives
an agent session, its own, a review's or an answer's alike, so that what
one agent writes cannot fill another's context window (or its own, after a
resume). It is bounded where it is built: the server's context route, with
`bounded=true` (§9.2), sends each section bounded, with the totals of what
it left out, so that nothing unbounded crosses the wire to the host either;
the tool says what is left out from those totals. Each section has its
rule, and says what it leaves out, with how to read it (the program's own
words, with numbers and a cursor):
- the task's own description and acceptance, in full (the server's body size each at most, 64 KiB by default);
- the enclosing tasks: the nearest 20 by title, the rest counted; their
  descriptions, nearest first while they fit in 64 KiB, the others "not
  shown";
- prerequisites, dependents and subtasks: the first 50 of each, by title
  (sent without their descriptions), the rest counted (subtasks: list them
  with `list`);
- the log: its latest 100 items within 192 KiB of text (one item always),
  and, kept whatever their age when older, the latest handoff, the latest
  decision and the open question's entry (three entries more, of the
  server's body size each at most: with the default 64 KiB, the log is
  384 KiB at most); then "N earlier items not shown,
  of M: call context with `before=<cursor>`". The tool's `before` pages back
  (a read, for every kind of session);
- the artifacts: the first 100 by name, the rest counted; text ones
  inlined, in order, while they fit in 64 KiB in all (each 64 KiB at most).

Each task in it is what the tool shows, in a shape of its own (vebfwbj9):
a listed or enclosing task by its line (id, title, owner, effective status,
readiness, whether a leaf, priority), an enclosing one with its
description while they fit; the task itself by its line, its description,
acceptance criteria and open question. Its labels, fields, links,
dependencies, watchers, reviewers, verdicts and the reasons of its state
are not in a bounded bundle at all (omitted, not empty: read them in the
task's view, or with `list`); the tool shows none of them, so the
agent's context reads the same.

The whole is under 1 MiB by measure, not by a sum: the server counts the
encoded size and, past it, cuts the log from its oldest end (down to its
one item; the kept entries recomputed for the page that remains, whose
first item is then the cursor), then the inlined artifacts, the last
first. A bundle that still would not fit is an error (500,
`bundle_too_large`, naming its largest section), never one over 1 MiB;
at the largest settings (§10.4 Bounds) every section at its bound fits,
the log cut, and at the defaults nothing is cut. Without `bounded`, the
route sends everything
(the web and the CLI's `task context`, for a person, through `Shown`).

---

## 6. Events and notifications

### 6.1 Computation
The server computes events by **diffing the derived state of two consecutive
revisions**. It does not compute them inside operation handlers. As a result,
changes that come from outside the API, such as a pushed git commit (§8.4),
produce exactly the same events as changes made through the API.

When a project's store is loaded for the first time, its head becomes the
baseline and no past events are emitted.

### 6.2 Kinds and recipients

The "dependent recipients" of an edge from D to P are `owner(D)` and `watchers(D)`.

| Event | Trigger | Recipients |
|---|---|---|
| `prereq_done` | `eff(P)` becomes `done` | Dependent recipients, for each non-terminal D with `P ∈ depends_on(D)` |
| `prereq_cancelled` | `eff(P)` becomes `cancelled` | Dependent recipients, for each non-terminal D |
| `prereq_reopened` | `eff(P)` stops being `done` | Dependent recipients, for every D (a done D may now raise W2) |
| `task_done` | `eff(X)` becomes `done` (a leaf completed, or the last open task below an internal one) | Owner, watchers, and the owner's sponsor if the owner is an agent |
| `task_cancelled` | `eff(X)` becomes `cancelled`, directly or because an ancestor was cancelled | Owner, watchers. A principal interested in several tasks of one cancelled subtree hears only about the topmost of them. Fields: `task`, `via` (the ancestor whose cancellation reached it) |
| `task_edited` | `title`, `description`, `acceptance`, `priority`, `due` or `labels` change | Owner, watchers. Field `fields`: the changed field names, comma-separated |
| `task_ready` | A task that existed in the previous revision is now a ready leaf and was not one before (unblocked, reopened, or lost its last child). Creating a task never triggers it. | Owner, watchers |
| `owner_changed` | `owner` changes, or a task is created with an owner | New owner and previous owner (if any) |
| `review_requested` | a task enters `in_review`, or a new round of it starts | Its reviewers (not its owner) |
| `review_task_changed` | a task's `description` or `acceptance` changes (compared as stored, normalized: the same text again is no change) while it is in review, or once a round of it was submitted: what its reviewers review against (qcx8sb59). Before any round, none: its reviewers have seen nothing yet | Its reviewers. Field `fields`: the changed field names, comma-separated. New on the wire: a client that does not know the kind shows its `message`, the server's own sentence ("X: what you review it against changed (description)") |
| `asked` | a question waits on a principal who neither follows the task nor was mentioned (e.g. routed to the project's admins, §5.1) | Those it waits on |
| `message_posted` | A `message` or `question` entry is posted on a task, or by an agent on the project log | Owner and watchers of the task, watchers of its ancestors (watching a task follows the conversation of its whole subtree), and the author's sponsor if the author is an agent; except those mentioned (they get `mentioned`) |
| `mentioned` | `@handle` appears in a message | The mentioned principal |
| `replied` | A reply to the task's open question passes the turn back to its asker; the question is still open and nothing is decided (§5.1) | The asker. Field `author`: who replied |
| `closed` | Someone other than its asker closes the task's open question (§5.1) | The asker. Fields `author`: who closed it; `choice`: the choice picked, when the closing reply was one (otherwise the closing entry, by `author`, says what was decided) |

**The entry it is about** (shmahnv3): `message_posted`, `mentioned`, `asked`,
`replied` and `closed` name it in the field `entry`, its key in its log
(§7). For `replied` and `closed`, it is one of those that the revision's
actor added on that task, of any kind: the last one, or for `closed` the last
that closes the question (marked so, or a message that is one of its
choices), if there is one. No such entry (a task closed with nothing said):
no field.

The principal who caused an event doesn't receive it, except for `task_ready`.

### 6.3 Delivery
- Each notification is stored per recipient with the state `unread` or `acked`. Notifications live in the server database (§9.3), not in the store.
- Delivery channels:
  - listing the inbox;
  - long-polling (`inbox --wait [--timeout]`);
  - server-sent events (SSE) for the web UI and the agent host (its sandboxes' wake-ups, §10.4): `GET /api/v1/events` streams new notifications and the projects' new revisions (§9.2, *Live updates*).
- A notification is kept until its recipient acknowledges it, and deleted then. There is no time-based expiry.
- **Stale `task_ready`:** a `task_ready` notification is deleted without acknowledgement once its task is no longer a ready leaf in the sense of §3.4 (done, cancelled, blocked again, or given children). The server checks after each processed revision of the project, and at startup.

---

## 7. Store format

```
<store root>/
  coalesce.toml                         # format_version, project id, name, [repository]
  project/
    entries/<ts>-<rand>.md
    artifacts/**
  tasks/<id[0..2]>/<id>/
    task.md
    entries/<ts>-<rand>.md
    artifacts/**
```

- **`coalesce.toml`** holds the project's own settings:
  - `format_version`, `id`, `name`;
  - optionally `max_artifacts` (ydc9why4): how many artifacts a task, or
    the project, may have at most, 1 to 100000; absent, 1000. Past it, a
    new artifact is refused (`409 too_many_artifacts`, with the `limit`),
    through the API and in a push; existing ones are still read, replaced
    and removed. Project admins change it through the API only
    (`PATCH /api/v1/projects/{p}`, `coalesce project set --max-artifacts`):
    a push may not change it (the hook does not know who pushes, §8.4),
    and a push is judged by the limit in force before it.
  - optionally a `[repository]` table, the project's code repository:
    - `kind`: `"git"`, the only kind for now;
    - `url`: anything git accepts (https, ssh, scp-like, a path), with no
      blanks or control characters and not starting with `-`;
    - `branch`: the base branch agents start from and propose their work
      to. It must be a valid branch name: no `..`, no leading `-`, `/` or
      `.`, no trailing `/` or `.lock`.

  Project admins set it (`PATCH /api/v1/projects/{p}`, `coalesce project
  set`); each change is a revision (`Coalesce-Op: project_edit`). The
  agent host uses it to get the code into an agent's sandbox and to
  propose its work (§10.4, not yet).
- Task directories are grouped by the first two characters of the id. This keeps any one directory to a few thousand entries.
- `<ts>` is a compact UTC timestamp (`20261111T153700Z`). `<rand>` is 4 base32 characters, random but greater than the suffix of any entry already posted in the same second. Sorting filenames lexicographically therefore gives posting order.
- An entry's file name without `.md` is its **key** (`<ts>-<rand>`): its identity in its log, unique within that log (a task's, or the project's), not across the project. `<ts>` is the entry's `at` (a push adding an entry named for another time is refused); an entry file is never renamed, modified or deleted (append-only), but for a repair. **An entry the store cannot read** (xqx4jqjp: its content does not parse, or its name is not a key named after its time) is reported as a problem of the store when the server opens it, and when a commit brings one; like any problem, it makes the store read-only (§8.4). A push may repair it: delete it, or replace it with a readable entry. That is the one exception to append-only, decided by the file as it stands before the push, by those two rules only (frozen: a rule added to entries later goes in the push's checks, never here, or valid entries would become deletable).
- **Only the child or dependent side stores an edge** (`parent`, `depends_on`). Creating a subtask or a dependent therefore never modifies another task's file, which keeps merge conflicts local. Reverse indexes are built in memory.
- **Derived state is never stored.**

`task.md` is TOML front matter between `+++` lines, followed by the
description:

```markdown
+++
title = "Implement constraint-graph cycle check"
owner = "ilias"
parent = "k3m9x2qa"
depends_on = [
  "p7d1zz0c",
]
status = "todo"
priority = "p1"
labels = [
  "core",
]
created_at = 2026-11-11T15:37:00Z
created_by = "ilias"

[fields]
component = "graph"
+++

Build the gate/end graph of SPEC §3.5 and reject writes that introduce a cycle.
```

Entry files use the same layout. Their front matter holds `author`, `at` and
`kind`, and the body is the entry text.

**Canonical form:** the server always writes files the same way:
- keys in a fixed order;
- sets sorted;
- arrays with one element per line;
- LF line endings and a trailing newline.

The parser accepts any valid input. A hand-edited file is normalized the next
time the server writes it.

---

## 8. Versioning, concurrency, external changes

### 8.1 Revisions
Every operation (§4) creates **exactly one commit**
on the store branch:
- **Author:** the acting principal: name = handle, email = configured address or `<handle>@coalesce.invalid`.
- **Committer:** the server.
- **Message:** `<op>: <id> <title>`, followed by the trailers `Coalesce-Op: <op>` and `Coalesce-Actor: <handle>`.

### 8.2 Writing
- The server builds commits with git plumbing: blobs, trees, commit objects.
- It updates the branch ref with compare-and-swap against the expected old head.
- If the CAS fails because of a concurrent push, the server reloads the store and re-applies the **operation**, not a diff, re-checking every precondition.

### 8.3 Optimistic concurrency
- A task's etag is a digest of its `task.md` printed without the host's value (`[hosted]`, O14), so that an agent host's writes (a turn's mark, twice a turn) do not fail the `if_match` of people's and agents' edits. A file that does not parse has its blob hash. The etag is opaque: clients compare it, never compute it. O14 itself takes no `if_match` (its compare-and-sets are its guard).
- If a request carries `if_match` and the etag no longer matches, it fails with `conflict`.

### 8.4 External changes
- **The store is the server's** (2gc4wbak, Ilias's choice): people and agents read and write it only through the API (the web, the CLI, the agent host's tools, all built on it), and the server's own writes are its only commits in normal use. What keeps it so is how the server is run (z7eb4sz9). As a Unix user of its own, owner of its data directory, with a binary and a unit that are root's (README, *As a service*; `dev/server`), no other user's process can write the store, by push or by hand (`git update-ref`, which no hook sees). As a person's own user, any process of that user can, interactive sessions and local agent hosts included.
- **A push is a repair**, by whoever operates the server (as its user): a broken head (below), or an entry that cannot be read (§7). Pushes must be fast-forward.
- A `pre-receive` hook installed by the server validates the new head and **rejects the push if any invariant I1–I11 fails**, listing the violations. Unparseable files fail validation too, the entries the push adds included (the server parses them). Entries are append-only: a push that modifies or deletes an entry file is rejected, unless the push deletes its task too, or the file is unreadable before the push (a repair, §7); an entry it adds, or puts in place of an unreadable one, is checked as any added entry (valid UTF-8, as through the API). A push that repairs one entry and touches a readable one is rejected whole. What has an operation of its own, with its roles checked there, a push may not change: a task's reviewers, verdicts and round, the agent host's `host.` fields and its value (`[hosted]`, O14), and the project's `max_artifacts` (a task created by a push has none of these). Nor the two ways the host's fields would go stale, which the API's operations drop them on (§9.2, 22he4gt9): a push that changes the owner of a task with `host.` fields, or with a host's value, is refused ("X: its owner changes through the API only while it has `host.*` fields (assign drops them)", "… while it has a host's value (assign resets it)"), and so is one that takes a task with the export state out of done, itself or through its descendants ("X: done with its work exported (host.export): taken back to work through the API only (reopen drops the export)"). Nor may a pushed commit carry the trailer `Coalesce-Op: host`: it is the server's to write, for an agent host's own writes (O14), which the timeline skips, so a pushed commit carrying it would hide itself from every task's history ("C: \"Coalesce-Op: host\" is the server's to write"). Nor may a push create a subtask of a task with reviewers: through the API it takes them. Nor may it move a task with reviewers into or out of review, or to done: the review is not bypassed by a push. An operation's other rules are not checked (2gc4wbak, Ilias's choice: no more checks, the store being out of reach instead), so a push can do what no operation can: take a task out of cancelled; move a status without its operation (done without a start, back to todo without a reason); write `created_*`, `closed_*`, `forced_over` or `close_reason` as it likes; make a task done over a prerequisite neither satisfied nor in `forced_over`; change an owner without the rights, or to a non-member; set or clear `waiting` with no question or reply. The pusher is not authenticated by the hook: the commit's author is recorded as the actor of its events, so pushes are for the server's operator. Warnings (W1–W5) do not reject a push.
- **Pushable refs:** only `refs/heads/<branch>`. A push to any other ref (another branch, a tag) is rejected: the authoritative repository holds only the store branch, and nothing else would read it. Deleting the branch and non-fast-forward updates are rejected too. git applies a pre-receive verdict to the whole push, so one bad ref rejects every ref of it.
- **The hook:** `hooks/pre-receive` in the bare repository, a short generated shell script, `exec <coalesce> admin pre-receive --branch <branch> --sizes <sizes>`, the server's sizes (§10.4, Bounds) carried by the script, so that a push is checked with the server's own. It passes git's ref updates (stdin) to that command, which validates each with the same code as the server. `<coalesce>` is the absolute path of the executable that runs the server (`coalesce serve`); embedders of the server library pass it explicitly. The server writes the hook when it creates a store and rewrites it whenever it opens one at startup. This upgrades older stores, follows the executable if it moves, and gives every store's hook the server's sizes at its start (every store is opened then). An older script, without `--sizes`, checks with the defaults: under a server with higher bounds, it refuses what the API takes, until the store is next opened (the server's restart). It also sets `core.hooksPath = hooks` in the repository's own config, so a `core.hooksPath` in the pushing user's global config cannot disable the hook. If the executable is missing, the hook fails and the push is rejected (fail closed).
- **Quarantine:** while the hook runs, the pushed objects are only visible through the variables git sets for it (`GIT_OBJECT_DIRECTORY`, `GIT_ALTERNATE_OBJECT_DIRECTORIES`, `GIT_QUARANTINE_PATH`). The validation keeps these variables for the git commands it runs; everywhere else the server strips every `GIT_*` variable.
- The server's own writes move the branch with `git update-ref` (§8.2), which runs no hook. They are validated before the commit is made.
- Once a push is accepted, the server notices the new head, updates its index incrementally from the tree diff, and emits events (§6).
- If an invalid head is observed anyway, for example because the hook was bypassed:
  - the project becomes read-only: every write is refused with `423`
    (`read_only`), the problems listed, and the project's representation
    lists them (`problems`);
  - the project stays read-only until a valid head is pushed.

  No event is sent (736js4aq): a broken head can only come from someone
  with access to the store's files, and the refusal answers the next
  write, whoever makes it.

### 8.5 Undo
*Not implemented yet (bfetkra8).* `revert <revision>` (admin only) creates
a revert commit. The result is validated like any other write. This is the
only way to un-cancel a task: until it exists, a cancelled task stays so.

---

## 9. Server

### 9.1 Scale targets
- Per server: about 10⁴ open tasks and about 10⁵ closed tasks across all projects.
- Task metadata (`task.md`) for every project is held in an in-memory index. Entries and artifacts are loaded on demand.
- At startup, the index is rebuilt by parsing the head tree. An on-disk cache keyed by head commit can be added later if startup becomes slow.
- Updates are incremental: only the files changed between revisions are re-parsed.
- Target: `ls` and `ready` queries under 100 ms with 10⁵ tasks in one project.

### 9.2 HTTP API, version 1

#### Versioning
- Every endpoint lives under a version prefix: `/api/v1/…`. `GET /api` (no
  authentication) returns the versions the server supports and its own
  version, its identity, and what one write may hold there: `{"versions":
  ["v1"], "server": "0.1.0", "id": "…", "sizes": {"body": 65536, …}}`
  (each size by its name, §10.4 Bounds; a server older than them gives
  none, and a client then takes the defaults). The identity (bcne8w4x) is random, made by `admin init` or on
  the first start of an older data directory, kept in `registry.json`; its
  agent hosts label their sandboxes with it (§10.4, Sandboxes). A copy of a
  data directory has the same identity, so it is the same server to a
  sandbox control plane: it must not run agent hosts beside the original
  until `coalesce admin new-identity --data DIR` gives it one of its own.
- **Within a version, changes are additive only:** new endpoints, new
  optional request fields, new response fields, new values of enumerations
  marked *extensible* below. Nothing is removed, renamed or retyped.
  One exception, made before any client but this repository's own used
  them (84jyqfmf §3.1): the agent host's fields left a task's `fields` for
  a `host` object of their own (§10.4). They are read there, keys without
  the `host.` prefix, and written by the task's owner as ordinary fields
  with the prefix (`PATCH …/tasks/{id} {"fields": {"host.pr": "…"}}`,
  `null` to remove one); an agent's, only with its host's mark (§5.1). By
  hand, to repair one (a person holding the agent's token, e.g. one its
  sponsor makes): `coalesce task edit TASK --unset host.sandbox --as-host`
  (Ilias's choice, vsvf20m2); without `--as-host`, the CLI refuses the
  write, saying how. A client that
  sends back the `fields` it read leaves them untouched.
- **Clients must ignore unknown response fields** and handle unknown values
  of extensible enumerations (e.g. show them verbatim).
- A breaking change creates `/api/v2`. The server keeps serving `v1`
  alongside it for at least one release.
- The CLI's `--json` output (§10.1) is made of these v1 representations and
  follows the same rules.

#### Conventions
- Request and response bodies are JSON (`Content-Type: application/json`),
  except artifact contents, which are raw bytes.
- **Authentication:** `Authorization: Bearer <token>` on every request except
  `GET /api` and `POST /api/v1/session`. Missing or unknown token:
  `401 unauthenticated`. Tokens are never accepted in the URL, not even for
  the event stream (*Live updates*). A web session cookie is accepted
  instead of the token, with the session's page token on every request
  (*Web sessions*).
- **Absent vs null:** optional fields are omitted when absent in responses;
  requests accept either omission or `null`.
- `{p}` is a project id, `{id}` a full task id, `{h}` a handle.
- **Etags:** task responses carry the task's etag (§8.3) in the `etag` field
  and the `ETag` header. Mutating task requests accept `If-Match`.
- **Writes** return `{"revision": <commit or null>, "task": <task or null>}`:
  the new revision (`null` for a no-op, §4) and the subject task after the
  operation (`null` once deleted). Entry and artifact writes return
  `{"revision": …}`.
- **Idempotency:** a write under `/api/v1/projects/{p}/` (`POST`, `PUT`,
  `PATCH`, `DELETE`) may carry `Idempotency-Key: <key>` (1 to 255 visible
  ASCII characters; otherwise `400`).
  - A repeat of the same request (method, path, body and `X-Coalesce-Via`) with the same key
    by the same principal on the same project does not act again: it gets
    the first response, with the header `Idempotent-Replayed: true`.
  - A repeat that arrives while the first attempt is still running waits
    for it.
  - The same key with another request gets `422 idempotency_key_reused`.
  - Server errors (`5xx`) are not recorded, so a repeat runs again.
  - Keys are kept in memory for 24 hours, at most 100,000 of them, so not
    across server restarts.
  - The agent host derives keys for the writes of each MCP tool call
    (§10.4) from the agent's connection, the `serverId` and the
    `requestId`, numbering the call's writes. A tool call the relay
    replays to the host therefore writes nothing twice.

#### Errors
Errors are `{"error": {"code": …, "message": …, "details": {…}}}`. `code`
is extensible. A request's optional text that is blank (only spaces and
line breaks, as I1 judges it) is taken as absent: an agent's tool call
fills an optional parameter with `""` as a matter of course (7qc1qcd7).

| HTTP | `code` | When | `details` |
|---|---|---|---|
| 400 | `bad_request` | Malformed request, invalid field, not a member (§1.3); a text the request supplies that breaks I1's rules for its field (§3.6: a blank or multi-line title, a blank description, a link's target, …); a required text missing or blank (cancel's and reopen's `reason`) | `field` |
| 401 | `unauthenticated` | Missing, unknown, expired or disabled token | |
| 403 | `forbidden` | Role too low (§1.3); a session cookie without its page token, or with a wrong one; wrong current password (*Web sessions*) | `required_role`; `reason`: `page_token`, `current_password` |
| 404 | `not_found` | Unknown project, task, entry target, artifact, principal | `what`: `task` (no such task in a project the caller can read), `project` (no such project, or not the caller's) |
| 409 | `conflict` | Operation precondition failed (§4); a question open (§5.1) | `reason`: `not_owner`, `steal_required`, `not_ready`, `already_exists`, `precondition`, `question_open`, `host_question`; `owner`, `unsatisfied: [{id, state}]`, `asker`, `agent`; `field` (a precondition about a field of the request: a forced completion past unsatisfied prerequisites without a reason) |
| 412 | `precondition_failed` | `If-Match` does not match | `etag` (current) |
| 422 | `invariant_violation` | The write would break an invariant (§3.6), other than a field the request supplied (that is a `400`): a cycle, a dangling reference, or a field already malformed in the stored task | `violations: [{invariant, code, message}]` |
| 422 | `idempotency_key_reused` | The `Idempotency-Key` went with another request (*Conventions*) | |
| 423 | `read_only` | The store has problems (§8.4) | `problems: [string]` |
| 429 | `rate_limited` | Too many failed password checks (*Web sessions*); also a `Retry-After` header | `retry_after` (seconds) |
| 503 | `busy` | Lost the compare-and-swap race repeatedly (§8.2) | |

#### Representations
**Task**:
```json
{
  "id": "k3m9x2qa", "title": "…", "description": "…", "owner": "ilias",
  "parent": "p7d1zz0c", "depends_on": ["…"],
  "status": "todo",                // stored status, §3.2
  "effective_status": "todo",      // §3.3
  "readiness": "blocked",          // §3.4; only for non-terminal leaves
  "leaf": true,
  "prerequisites": [{"id": "…", "state": "pending"}],  // effective, §3.4
  "children": ["…"], "dependents": ["…"],
  "priority": "p2", "labels": ["…"], "due": "2026-12-01",
  "links": [{"rel": "pr", "target": "…"}], "acceptance": "…",
  "watchers": ["…"], "fields": {"key": "value"},
  "created_at": "2026-11-11T15:37:00Z", "created_by": "ilias",
  "closed_at": "…", "closed_by": "…", "close_reason": "…",
  "cancelled_via": "…", "forced_over": ["…"],
  "etag": "…"
}
```
`links[].rel` and `prerequisites[].state` are extensible.

**Entry**: `{"key", "author", "at", "kind", "body"}`, with `choices`, `resolves` and `via_host` (§5.1) when set. `key` is its key in its log (§7). `kind` is extensible.

**Timeline item** (an agent host's own writes of its value, `op` `host`, are not items: they are its bookkeeping, on no one's timeline or context): either `{"type": "entry", "entry": Entry}` or
`{"type": "revision", "revision", "at", "actor", "op", "summary"}`, with
`reason` (ba0yx3ht, Ilias's choice) for a revision of `complete`,
`reopen`, `cancel` or `give_up` given one: the reason in the revision's author's
words, as the operation recorded it (or as pushed with the store's
`Coalesce-Op` trailer, cut at the body's bound, marked), its surrounding
whitespace trimmed. It stays on the timeline after a reopen, when the
task's own `close_reason` goes. Shown under its revision on the task's
page, in `coalesce task context` and in the agents' context. In
chronological order.

**Notification**: `{"id": "<commit>-<n>", "project", "revision", "at",
"kind", "message", …}`, where `kind` is an event kind of §6.2 (extensible),
`message` a human-readable sentence, and the other fields depend on the kind:
`task`, `prereq`, `dependent`, `owner`, `previous`, `target`, `author`.

**Principal**: `{"handle", "kind", "display_name", "sponsor", "disabled",
"server_admin"}`. **Member**: `{"handle", "role"}`.

**Session**: `{"principal": Principal, "page_token"?, "expires_at"}` (*Web
sessions*; `page_token` in the login's answer only).

#### Live updates (SSE)
`GET /api/v1/events` answers `200` with `Content-Type: text/event-stream`
and keeps the response open: a stream of server-sent events (the WHATWG
`text/event-stream` format) for the caller.
- **Query:** `project`, one or more project ids separated by commas. Without
  it, the stream covers every project the caller belongs to (any role). An
  unknown project, or one the caller does not belong to, fails the request
  with `404 not_found` before the stream starts.
- **Authentication:** the `Authorization` header or the session cookie, as
  everywhere. A token in the query string is not accepted: URLs end up in
  access logs, proxy logs and browser history. The browser's `EventSource`
  sends the cookie but cannot send headers, so not the page token a
  session's request needs (jttk1nm8): the web UI reads the stream with
  `fetch()` instead, its body as it comes, sending the page token (or its
  pasted API token). Other clients do likewise; the framing
  decoder is in `coalesce.api` (§12.2). It follows the format's
  interpretation (a single leading BOM ignored; a `data:` line with an
  empty value dispatches an event with empty data, a block without one
  nothing), and bounds what it holds: a line, and an event's data, at most
  1 MiB, past which the stream is given up with an error (bgpv2ctd).
- **Events.** Each has an `event:` name and one `data:` line holding a JSON
  object. Event names are *extensible*: clients ignore names they do not
  know. No `id:` is sent and `Last-Event-ID` is ignored.

  | Event | When | Data |
  |---|---|---|
  | `hello` | First event of every stream | `{"projects": [{"project", "revision"}]}`: the current head of each project in scope |
  | `notification` | After `hello`: one per unread notification of the caller (oldest first). Then each notification as it is delivered | Notification, as in the inbox |
  | `revision` | A project in scope has a new revision (an operation, or an accepted push) | `{"project", "revision", "actor", "op"?, "tasks": [id], "project_changed"}`: `op`, the server's operation, absent for a push; an agent host skips its own principal's `host` revisions (O14) |

  In a `revision` event, `actor` is the commit author's handle (absent if
  it is not a handle). `tasks` lists, sorted, the tasks whose files changed
  in that commit (`task.md`, entries or artifacts; created and deleted tasks
  included). Derived fields of other tasks (effective status, readiness) may
  change too. `project_changed` is true when `coalesce.toml` or the project's
  own log changed. The `revision` event of a commit precedes its
  notifications.
- **Filtering:** only notifications addressed to the caller, and only
  revisions of projects in scope that the caller belongs to at the time of
  the event. If the token is revoked or expires, the session ends (logout,
  expiry, password change), or the principal is disabled, the server ends
  the stream (at the latest at the next keep-alive).
- **Keep-alive:** after 15 seconds without an event, the server sends a
  comment line (`: keep-alive`). Clients and proxies must not time out
  sooner.
- **Reconnecting:** events are not replayed. A reconnecting client gets the
  unread notifications again (deduplicate by `id`) and compares the heads in
  `hello` with the revisions it has seen to decide what to refetch. The
  server may also end a stream that falls too far behind; the client then
  reconnects.

#### Leases and presence

An agent host (§10.4) holds a **lease** on its principal while it runs, so
that one host at a time drives a principal's agents. The principal is
**online** while its lease is held.

- **Taking it:** `POST /api/v1/principals/{h}/lease`, with
  `{holder, host, ttl?, force?, marks?}`. Only `h` itself may take its lease.
  - `holder` is the host's own random id; `host` describes it as
    `<machine> (pid <n>)`.
  - `ttl` is the lease's lifetime in seconds: 60 by default, from 10 to
    300.
  - The same call by the same holder renews it.
  - While another holder's lease is live, the call gets
    `409 conflict` (`reason = lease_held`, `details.host`,
    `details.since`). `force` takes it anyway; the host does this only for
    a holder on its own machine whose process is gone.
  - `marks` is the version of the typed marks the host writes (O14,
    §10.4; absent: 0). Below the server's minimum, the call gets
    `409 conflict` (`reason = host_too_old`, `details.marks`,
    `details.needed`), a renewal too: a host reads that as its lease lost
    and stops, within a third of its lease. The same version goes on every
    host-marked request (`X-Coalesce-Marks`, below), with the same
    refusal, so that an old agent command fails at its first write to the
    board. The versions: 1, the header exists (the typed value written
    only under a host setting production never set); 2, the typed value
    always written, and the typed collector the authority on a work
    volume (80f2dfbq's B1). The minimum is 2: a host from before is
    refused. There is no switch (no agent host was live); the version is
    kept for a later change of the stored host state with hosts live, so
    that an old host is refused.
- **Releasing it:** `DELETE /api/v1/principals/{h}/lease` with
  `{holder}`. The principal goes offline at once.
- **Presence:** `GET /api/v1/presence` lists every principal that has had
  a lease since the server started: `[{handle, online, host, since,
  last_seen}]`.
- **In memory:** a server restart forgets leases, and hosts take them
  again at their next renewal.

- **Offers:** a host with sandboxes reports with each lease request what
  its control plane offers (`offers`: the default `image`, the `images`
  available, and the `agents` with their `models`, `default_model`,
  `models_source` and the `injectable` credentials), read from the control
  plane's `GET /v1/info` and `GET /v1/images`. `GET /api/v1/presence`
  returns it for online hosts: the profile editor (§10.2) offers those as
  lists.

#### Profiles
An agent profile says how an agent runs: an agent principal names one
(`profile`), and its host follows it (§10.4). Profiles are server-wide,
like principals, and stored in the registry (§9.3).

- **Fields:** `name` (1 to 40 lowercase letters, digits and dashes),
  `runtime` (`sandbox`, the default, or `local`), `agent` (the agent kind
  in a sandbox, default `claude`), `image` (the sandbox image; default the
  control plane's), `command` (with `local`, required: the ACP command it
  suggests to a local host's operator, which a host runs only when started
  with `--trust-profile-command`, §10.4), `permissions` (`auto`, the default, `ask`, `allow` or `deny`,
  §10.4), `egress_allow` (hosts its sandboxes may reach besides the model
  API: `host[:port]` or `*.domain[:port]`), `open_egress` (accept
  sandboxes whose egress is not an allow-list; default false), `model`
  (the model its sessions run on, as the agent names it; absent or
  `default`: the agent's own; no spaces, not starting with `-`). Credentials
  are not part of it: they stay with the control plane. A host's operator
  can cap `permissions`, `open_egress`, `egress_allow` and `image` on that
  host (§10.4, *Ceilings*).
- **API:** `GET /api/v1/profiles` and `GET /api/v1/profiles/{name}` (any
  principal); `PUT /api/v1/profiles/{name}` creates (`201`) or replaces
  (`200`) a profile whole, and `DELETE` removes one, both for server admins
  only; a profile a principal names cannot be deleted (`409`, reason
  `in_use`). An invalid profile is a `400`.
- **Checked by type** (csdm1w1t): a profile is made only through its check,
  on the server, by the CLI, by the web's form, and when a client or a
  host decodes one, so a host never acts on a profile that has not passed
  it. The check: the name (1 to 40 lowercase letters, digits and dashes);
  the agent, image and model, one-line identifier-like values (no blank or
  control character, not starting with `-`, at most 200 bytes: they go
  into a sandbox's JSON spec); a local runtime's command, required and on
  one line (it runs as `/bin/sh -c` on the host's machine, so no form
  check says more of it); the egress patterns; `permissions`, one of
  `auto`, `ask`, `allow`, `deny` (one type with the host's own policy: an
  unknown value is no longer taken as `auto`, it makes the profile
  invalid).
- **A stored profile that breaks a rule made since** is kept as it is and
  saved back unchanged. `GET /api/v1/profiles` lists it as `{name,
  invalid: why}`, and `GET /api/v1/profiles/{name}` answers `409`, reason
  `invalid_profile` (with `why`), so no host is handed it. A host whose
  principal's profile is invalid refuses to start, saying why; one already
  running keeps its settings and says why once. A server admin fixes it
  (`PUT`) or deletes it.
- **On principals:** `POST /api/v1/principals` takes an optional
  `profile` (agents only; it must exist). `PATCH /api/v1/principals/{h}`
  with `{"profile": name | null}` changes it: server admins, or the agent's
  sponsor, who chooses among the existing profiles.
- CLI: `coalesce profile ls|show|set|rm`, `coalesce principal add
  --profile`, `coalesce principal set H --profile P|--no-profile`.

#### GitHub logins
A principal may have a GitHub login (`github`), so that reviews on pull
requests (§10.4, *Pull requests*) are known as whose, and reviews are asked
of the right accounts. `PATCH /api/v1/principals/{h}` with `{"github":
login | null}` sets or removes it: the principal itself, the agent's
sponsor, or a server admin (a principal changing only its own login needs
no other right). A login follows GitHub's rule (1 to 39 letters, digits and
single hyphens, neither first nor last: else `400`) and belongs to one
principal, case aside (`409`). CLI: `coalesce principal set H --github
LOGIN|--no-github`; `principal ls` shows it. Web UI: set on `#/me`, shown
on the Principals tab.

#### Web sessions
Humans use the web UI with a password (§1.2) and a session cookie instead of
an API token. The CLI and agents keep using tokens. The contract for the
page, served from the same origin (*Web UI* below):

1. **At load,** `GET /api/v1/session`, with the page token the page kept:
   `200` with a Session (without its page token) if the browser holds a
   live session cookie and the page its token; `401` without a live
   session, `403` (`reason: page_token`) without the token (show the login
   form either way).
2. **Login:** `POST /api/v1/session` with `{"handle", "password"}` (no
   authentication). On success: `201`, a Session with its **page token**,
   and
   `Set-Cookie: coalesce_session=<id>; Path=/api; Max-Age=<lifetime>; HttpOnly; SameSite=Strict`
   (plus `; Secure`, see below). Every failure (unknown handle, agent,
   disabled principal, no password set, wrong password) is the same
   `401 unauthenticated`. A login that carries a session cookie ends that
   older session.
3. **Requests:** the browser sends the cookie by itself on same-origin
   requests under `/api` (`fetch()`'s default `credentials: "same-origin"`;
   the event stream too is read with `fetch()`). Every endpoint accepts it
   in place of the bearer token. If a request has an `Authorization:
   Bearer` header, the cookie is ignored. An unknown or expired session:
   `401 unauthenticated`, after which the page shows the login form again.
4. **The page token** (jttk1nm8): every cookie-authenticated request,
   whatever its method (reads, the event stream, downloads, `GET` and
   `DELETE` of the session), must carry `X-Coalesce-Page-Token: <page_token>`;
   otherwise `403 forbidden` with `reason: page_token`, and the page shows
   the login form again. The token is 256 random bits, made at login with
   the session and bound to it (another session's token is refused), given
   only in the login's answer (`Cache-Control: no-store` on the session
   routes), stored by the server only as its hash, and never derived from
   the cookie. The page keeps it in its origin's local storage (per origin,
   port included), so that a reload or another tab has it. **Why:**
   browsers do not separate cookies by port; the cookie is sent to every
   server on the same host name, whatever its port, for any path under
   `/api` (abscind's control on 127.0.0.1, or any local web server). Such
   a server, or a link on the board to `http://<our name>:<another
   port>/api/…`, gets the cookie, and the cookie alone opens nothing.
   **What still holds:** a script running on our own origin can read the
   token from storage, as it could already act through the page; the
   content security policy and the rendering through `Shown` and `Dom`
   (no raw HTML from the board) are what stand against that. Bearer
   requests need none. SameSite=Strict and no CORS headers remain: another
   origin cannot send the header without a preflight, which fails.
5. **Logout:** `DELETE /api/v1/session` (cookie and page token): `200 {}`,
   with a `Set-Cookie` that clears the cookie (`Max-Age=0`). The session's
   event streams end (*Live updates*).

- **Reached by its own name** (jttk1nm8): `coalesce serve --allowed-host
  NAME` (repeatable) answers only requests whose `Host` header names one of
  them (the name, any port, without case); any other, or none, gets `421`,
  on every path (the web UI's and the API's). Off by default: a server
  behind a reverse proxy is reached under the proxy's name. For one on
  loopback reached directly, it is the guard against DNS rebinding (a page
  of another site whose name was made to resolve to 127.0.0.1), and makes
  "open the board by its own name" the server's rule.
- **Beside other local web servers:** give each its own host name, so that
  each one's cookies stay its own: the board on `coalesce.localhost` (any
  `*.localhost` resolves to the machine, with no setup) or `localhost`, and
  abscind's control on `127.0.0.1` (it accepts only `127.0.0.1`,
  `localhost` and `::1`). The names stop accidents; the page token is what
  holds against a server that wants the cookie.
- **Lifetime:** 7 days from login, not extended by use.
- **`Secure`:** the cookie is `Secure` when the login request has
  `X-Forwarded-Proto: https` or `Forwarded: proto=https` (set by a
  TLS-terminating proxy, §1.2), and always with `coalesce serve
  --secure-cookies`. Over plain http (localhost) it is not, as the browser
  would then never send it back. Trusting the header is safe: it can only
  add the flag.
- **Passwords:** `PUT /api/v1/principals/{h}/password` with
  `{"password", "current_password"}` sets a human's password (agents: `400`;
  8 to 1024 bytes). The principal itself may set its own, a server admin
  anyone's. From a web session, changing one's own password requires
  `current_password` (otherwise `403 forbidden`, `reason: current_password`);
  with a token it is not needed. A new password ends the principal's other
  sessions (every session, when set with a token or by someone else).
  Locally, with the server stopped: `coalesce admin password` (§10.1).
  Hashes are argon2id PHC strings (`$argon2id$v=19$m=19456,t=2,p=1$…`, a
  16-byte random salt), kept in `registry.json` (§9.3); the parameters can
  be raised later without invalidating stored hashes.
- **Failed attempts:** at most 5 failed password checks (logins and
  `current_password` checks) per handle within 15 minutes. Beyond that, the
  attempt fails with `429 rate_limited` without the password being checked,
  until the oldest failure is 15 minutes old; a success resets the count.
  The counts are kept in memory (a restart forgets them) and per handle
  only: there is no per-address limit, and anyone can lock a handle out of
  password login for 15 minutes (its tokens still work). An unknown handle
  costs a hash verification too, so timing does not reveal which handles
  exist. At most 4 hash computations run at once.
- **At rest:** a session id is 256 random bits, its page token 256 more.
  `sessions.json` (§9.3, version 2) holds, per session, the BLAKE2b-256
  hashes of its id and of its page token (as for tokens), the principal,
  `created_at` and `expires_at`; expired sessions are dropped whenever the
  file is written. A file of version 1 (from before page tokens) gives no
  session: everyone signs in again once; a version 2 session without its
  page hash makes the file refused.

#### Endpoints

| Method and path | Role | Body / query | Response |
|---|---|---|---|
| `GET /api` | none | | versions |
| `GET /api/v1/whoami` | any | | Principal |
| **Web sessions** | | | |
| `POST /api/v1/session` | none | `{handle, password}` | `201` Session, and the cookie (*Web sessions*) |
| `GET /api/v1/session` | session cookie | | Session |
| `DELETE /api/v1/session` | session cookie | | `{}`; clears the cookie |
| **Projects** | | | |
| `GET /api/v1/projects` | any | | `[{id, name, role}]`, projects the caller belongs to |
| `POST /api/v1/projects` | server admin | `{id, name}` | `{id, name, role}`; the caller becomes its admin |
| `GET /api/v1/projects/{p}` | viewer | | `{id, name, role, revision, problems: [string], repository?: {kind, url, branch}}` |
| `PATCH /api/v1/projects/{p}` | admin | `{repository: {kind, url, branch} \| null, reviewers, max_artifacts}`, each optional (`null` removes the repository; §7) | the project, as for `GET` (with `max_artifacts`, the limit in force) |
| `GET /api/v1/projects/{p}/members` | viewer | | `[Member]` |
| `PUT /api/v1/projects/{p}/members/{h}` | admin | `{role, reassign_to?}` | Member |
| `DELETE /api/v1/projects/{p}/members/{h}[?reassign_to=K]` | admin | | `{}` |
| **Tasks** | | | |
| `GET /api/v1/projects/{p}/tasks` | viewer | query: `under`, `owner`, `status` (effective), `label`, `readiness` (`ready`, `blocked` or `broken`; another value is a `400`), `leaf` (`true`/`false`), `prefix` (id prefix), `waiting_on` (a handle: tasks whose open question it has the turn in, whatever their status, and those whose review it owes) | `[Task]`, sorted by priority then id |
| `POST /api/v1/projects/{p}/tasks` | member | O1 fields: `title`, `description`, optional `owner`, `parent`, `depends_on`, `priority`, `labels`, `due`, `links`, `acceptance`, `watchers`, `fields` | write result |
| `GET /api/v1/projects/{p}/tasks/{id}` | viewer | | Task |
| `PATCH /api/v1/projects/{p}/tasks/{id}` | member | O2 patch: any of `title`, `description`, `priority`, `labels`, `due`, `links`, `acceptance`, `watchers` (replace; `null` clears `due`/`acceptance`), `fields` (merge; a `null` value removes the key), `reviewers` (a project admin's only, else `403`) | write result |
| `DELETE /api/v1/projects/{p}/tasks/{id}` | member | | write result (O10) |
| `POST /api/v1/projects/{p}/tasks/{id}/move` | member | `{parent}` (`null`: root) | write result (O3) |
| `PUT /api/v1/projects/{p}/tasks/{id}/deps/{prereq}` | member | | write result (O4 add) |
| `DELETE /api/v1/projects/{p}/tasks/{id}/deps/{prereq}` | member | | write result (O4 remove) |
| `POST /api/v1/projects/{p}/tasks/{id}/start` | member | | write result (O5) |
| `POST /api/v1/projects/{p}/tasks/{id}/release` | member | | write result (O5c) |
| `POST /api/v1/projects/{p}/tasks/{id}/claim` | member | `{steal}` | write result (O5b) |
| `POST /api/v1/projects/{p}/tasks/{id}/assign` | member | `{owner, steal}`; `owner` defaults to the caller (take) | write result (O6) |
| `POST /api/v1/projects/{p}/tasks/{id}/complete` | member | `{force, reason}` | write result (O7) |
| `POST /api/v1/projects/{p}/tasks/{id}/reopen` | member | `{reason}` | write result (O8) |
| `POST /api/v1/projects/{p}/tasks/{id}/cancel` | member | `{reason}` | write result (O9) |
| `POST /api/v1/projects/{p}/tasks/{id}/review` | member (a reviewer) | `{verdict: approve\|request_changes, body?, round?}` | write result (O13); then posts the verdict's message. `round`: the one the verdict is on; another under review: `409`, `reason: precondition`, `field: round`, and nothing is written. The web UI sends the one it showed |
| `POST /api/v1/projects/{p}/tasks/{id}/hosted` | an agent, through its host's marked client (`X-Coalesce-Via: host`) | `{updates: [{op, …}]}`: `set_work` (`expected`, `next`: each a work as in the task's `hosted`), `turn` (`expected`, absent for no mark), `occupants` (`turn`, `occupants`: task ids), `compared`, `collecting`, `resetting`, `collected`, `not_collected` (`turn`), `add_told`, `remove_told` (`key`), `set_session` (`session`, absent to clear), `set_pin` (`expected`, the pin as read, absent for none; `pin`, absent to clear), `set_verdict` (`round`, `verdict`) | write result (O14). No `If-Match`: the updates' compare-and-sets are its guard (one sent is `400`); a stale one is `409`, `reason: stale`. The task's representation shows the value as `hosted`, read-only, absent when empty. |
| `POST /api/v1/projects/{p}/tasks/{id}/give_up`, `…/lift` | a person: the one behind the task (its owner, or an agent's sponsor), or a project admin | give_up: `{reason}`; lift: `{}` | write result (O15, O16); an agent, or another person who is not an admin: `403` |
| `GET /api/v1/projects/{p}/tasks/{id}/context` | viewer | query: `inline` (inline text artifacts ≤ 64 KiB); `limit` (1 to 1000), `max_bytes` (1 KiB to 16 MiB of text) and `before` (a cursor): a page of the timeline, as below; `pinned`: the latest handoff, decision and open question's entry when older than the page; `bounded`: the agents' bundle, every section bounded (§5.3; the page's defaults 100 items and 192 KiB, and `pinned`) | context bundle (§5.3): `{task, ancestors: [Task], ancestors_total, ancestors_described, prerequisites: [Task], prerequisites_total, dependents: [Task], dependents_total, children: [Task], children_total, timeline: [Timeline item], timeline_total, timeline_earlier?, timeline_pinned?, artifacts: [{path, content?}], artifacts_total}`; each `*_total`: how many there are (more than given with `bounded`); `ancestors_described`: the nearest ones given with their description; `timeline_earlier`: when items come before those given, the cursor to pass as `before` for the page before them. With `bounded`, the agents' bundle in its own shape (vebfwbj9): `{task: {id, title, owner, effective_status, readiness?, leaf, priority, description, acceptance?, waiting?}, ancestors: [Line with description?], ancestors_total, prerequisites: [Line], …_total, timeline…, artifacts…}`, a Line being `{id, title, owner, effective_status, readiness?, leaf, priority}`; what it leaves out is absent (§5.3), and a bundle that cannot fit 1 MiB is a 500 `bundle_too_large` |
| `GET /api/v1/projects/{p}/tasks/{id}/timeline` | viewer | query: `limit`, `before`, as for the context | `[Timeline item]` |

A timeline's **page** (j8kjmqq1): the latest `limit` items before the item
named by `before` (all of them, without either). A cursor is opaque and
names an item (an entry by its key, a history item by its commit), not a
position: the timeline is ordered by time and a push may add an entry
earlier than others, so an item added since, earlier than the cursor,
comes in the next page, once, and nothing is skipped. An unknown cursor is
a `400`.

| Method and path | Role | Body / query | Response |
|---|---|---|---|
| **Log** (`{t}` is `tasks/{id}` or `project`) | | | |
| `GET /api/v1/projects/{p}/{t}/entries` | viewer | | `[Entry]` |
| `POST /api/v1/projects/{p}/{t}/entries` | member | `{kind, body, choices?, resolve?}` (`choices`: questions only; `resolve`: closes the task's open question; §5.1). Header `X-Coalesce-Via: host`: written by the agent's host as itself, stored as `via_host` (§5.1); an agent principal's only (else `400`), any other value `400`; on a task's edit or creation, it is what lets an agent write its `host.` fields (§5.1), with the same rules; ignored on other routes | `{revision, entry, asks?}`: `entry`, the new entry's key in its log (§7); `asks`, for a question it opens, whom it waits on (§5.1) (O11) |
| `GET /api/v1/projects/{p}/{t}/artifacts` | viewer | | `[string]` paths |
| `GET /api/v1/projects/{p}/{t}/artifacts/{path…}` | viewer | | raw bytes |
| `PUT /api/v1/projects/{p}/{t}/artifacts/{path…}` | member | raw bytes | `{revision}` (O12) |
| `DELETE /api/v1/projects/{p}/{t}/artifacts/{path…}` | member | | `{revision}` (O12) |
| **Inbox** | | | |
| `GET /api/v1/inbox` | any | query: `project`, `wait` (seconds, ≤ 300: long-poll until at least one notification exists) | `[Notification]`, oldest first |
| `POST /api/v1/inbox/ack` | any | `{ids: [string]}` or `{all: true}` | `{acked: n}` |
| `GET /api/v1/events` | any | query: `project` (comma-separated ids) | `text/event-stream` (*Live updates* above) |
| **Principals and tokens** | | | |
| `GET /api/v1/principals` | any | | `[Principal]` |
| `GET /api/v1/presence` | any | | `[{handle, online, host, since, last_seen}]` (*Leases and presence*) |
| `POST /api/v1/principals/{h}/lease` | `h` itself | `{holder, host, ttl?, force?}` | `{ttl}`; `409` while another host holds it |
| `DELETE /api/v1/principals/{h}/lease` | `h` itself | `{holder}` | `{}` |
| `POST /api/v1/principals` | server admin | `{handle, kind, display_name, sponsor}` | Principal |
| `POST /api/v1/principals/{h}/tokens` | server admin, the agent's sponsor, or a human for itself (never an agent for itself, §1.2); never with a restricted token | `{name, expires_at, projects, role_cap}`, each optional (`projects`: existing ones, at least one; §1.2) | `{id, token}`; the token is shown only here |
| `GET /api/v1/principals/{h}/tokens` | self, server admin, or the agent's sponsor; never with a restricted token | | `[{id, name, created_at, expires_at, issued_by, projects, role_cap}]`; `issued_by`: who created it (absent for a token from before it was recorded) |
| `DELETE /api/v1/principals/{h}/tokens/{token_id}` | self, server admin, or the agent's sponsor | | `{}`; only a token of `{h}`'s (else `404`) |
| `PUT /api/v1/principals/{h}/password` | self or server admin | `{password, current_password}` | `{}` (*Web sessions*) |
| `PATCH /api/v1/principals/{h}` | server admin (`disabled`, `sponsor`), the agent's sponsor (`profile`, `github`), or self (`github`) | `{disabled, reassign_to, sponsor, profile, github}`, each optional (§1.3, *Profiles*, *Reviews*) | Principal (with what disabling left) |
| `GET /api/v1/profiles` | any | | `[Profile]` (*Profiles*) |
| `GET /api/v1/profiles/{name}` | any | | Profile |
| `PUT /api/v1/profiles/{name}` | server admin | Profile | `201` or `200`, Profile |
| `DELETE /api/v1/profiles/{name}` | server admin | | `{}`; `409 in_use` if a principal names it |

Reads first pick up any commits pushed to the store since the last request
(§8.4), so they always reflect the branch head.

#### Web UI (non-API routes)
The server also serves the web UI (§10.2), so that the page calls the API
from the same origin (the API sends no CORS headers). Its files are embedded
in the server binary at build time. Every path outside `/api` belongs to it:

| Method and path | Response |
|---|---|
| `GET /` | the page (`text/html; charset=utf-8`) |
| `GET /assets/main.js` | the compiled UI (`text/javascript; charset=utf-8`) |

- No authentication. The responses carry an `ETag` and `Cache-Control:
  no-cache`; `If-None-Match` gives `304`.
- Other paths: `404` with a plain-text body (under `/api`, the JSON `not_found`
  error). Other methods on these paths: `405`. The UI routes within the page
  with the URL fragment (`/#…`), so the server needs no catch-all route.

### 9.3 Server data directory
State that is not versioned lives in the server's data directory, as plain
files. Each file is replaced atomically: write a temporary file, fsync it,
rename it over the old one.

```
<data dir>/
  lock                      # held by the running server: one process per data dir
  registry.json             # the server's identity, principals, token and password hashes, projects, memberships, roles
  sessions.json             # web sessions: hashed ids, principal, expiry (§9.2, Web sessions)
  inbox/<handle>.json       # unread notifications of one principal
  projects/<id>/store.git   # the authoritative bare repository (§2)
  projects/<id>/cursor      # last revision processed for events
```

- `registry.json` is small and changes rarely. It is always rewritten whole, which makes every change to it atomic: written to a temporary file in the same directory (mode 600), synced, then renamed over it.
- **Its own format** (p1b90ps1): defined field by field by the server (`Registry_file`), not borrowed from the API's representations, so that a change to the API does not change the file. Its `version` is 1. The reader is strict, since a field lost quietly here (a token's restriction, a `disabled`) would be a security change: another `version` (a newer server's file) is refused; an unknown field, at any level, is refused rather than dropped at the next save; a field that is present must decode, `null` included (a token's `projects` or `role_cap` that does not is an error for the whole file, never "unrestricted"); `disabled` and `server_admin` are required booleans. The server does not start on a refused file, and says what and where. A stored profile that breaks a rule made since is kept as it is (§9.2, *Profiles*).
- **Notification ids are deterministic:** `<commit>-<n>`, where `<n>` is the event's index within that commit. Processing a revision first adds its notifications to the inboxes, skipping ids already present, and only then advances `cursor`. After a crash between the two steps, reprocessing the revision creates no duplicates.
- **The start** (4sh91ayx, Ilias's choice): the server opens every project's
  store, then publishes the revisions after each cursor, then serves. Stores
  that cannot be opened (an invalid `coalesce.toml`, no branch, git failing
  in the repository, an object missing, files not readable) stop it, before
  anything is published: `coalesce serve` names every one, with what is wrong
  with it and the command that checks it again (`coalesce admin validate`),
  and exits with 5. It may have written the stores' hooks (§8.4) by then.
  A cursor that cannot be started from does not stop it (not an object id,
  not a commit of the store, or a revision whose `coalesce.toml` is invalid:
  a store broken while the server runs has its cursor there, and is repaired
  by a later revision): the cursor restarts from the head, said on stderr,
  since notifications may be skipped. Git failing there otherwise (an object
  of those revisions missing) stops the start with 5, the cursor kept:
  `coalesce serve` names its file, which, moved away, lets the server start
  from the head, and says that notifications may then be skipped.
- There is no index cache in v1. The index is rebuilt from the store at startup.
- All access goes through one storage interface, so SQLite can replace these files if the volume of notifications ever requires it.

---

## 10. Clients

### 10.1 CLI (`coalesce`)
- There is one binary. `coalesce serve` runs the server; `coalesce admin …` runs local administration directly on the data directory.
- Every other command talks to a server over HTTP. Configuration comes from flags, or from `COALESCE_SERVER`, `COALESCE_TOKEN` and `COALESCE_PROJECT`, or from a config file.
- A token is given with `--token-file FILE`, or `--token-file -` to read it from standard input. From a terminal, the read doesn't echo, and one line on stderr says the token is being read: that is not a question asked (see below). The content, less one final newline, is the token. `--token TOKEN` still works but prints a warning, since a token in a process's arguments is visible to other local users and kept in the shell's history. Giving both is a usage error. Nothing the CLI prints shows a token, except `token create`, which prints the new one once.
- The config file (`COALESCE_CONFIG`, else `$XDG_CONFIG_HOME/coalesce/config.toml`) is TOML with `server`, `token` and `project`. `coalesce login` writes it private and whole: a new file of mode 600, renamed over the old one, through a link to its target.
- **Never interactive.**
  - The CLI never asks a question.
  - Long text comes from `--description <s>`, `--description-file <path>`, or `-` for stdin.
  - Passwords come only from `--password-file <path>` or `-` for stdin (never from an argument, which other users can see); one trailing newline is dropped.
- **Output:**
  - human-readable by default, with text from the board made safe for a
    terminal (n230e9a9): control characters, line breaks other than
    newline, and every default-ignorable code point (bidi controls,
    zero-width characters, variation selectors, Unicode tag characters)
    are shown as `⟨U+XXXX⟩`, bytes that are not UTF-8 as `⟨xNN⟩`; bodies
    (entries, descriptions, acceptance, artifacts in a context) are framed,
    each line prefixed with `│ `, so that none can pass for the output
    around it; an artifact fetched to a terminal is escaped, to a pipe or a
    file written as it is;
  - `--json`, or `COALESCE_OUTPUT=json`, emits the API v1 representations (§9.2), under the same compatibility rules; the characters escaped above are written as `\u` escapes inside its strings (the same JSON value).
  - The store's commit messages (read with `git log`) have titles and artifact paths escaped the same way (from n230e9a9 on: earlier ones are as they were; history is not rewritten).
- **IDs:** full ids are always accepted. Unique prefixes of at least 4 characters are accepted for convenience. Scripts should use full ids.
- **Exit codes:**

  | Code | Meaning |
  |---|---|
  | 0 | ok |
  | 1 | error |
  | 2 | usage |
  | 3 | not found |
  | 4 | conflict (etag, ownership or precondition) |
  | 5 | invariant violation |
  | 6 | authentication or permission |
  | 7 | server unreachable |

Commands. Options such as `--project`, `--server`, `--token` and `--json`
follow the subcommand. A log `TARGET` is a task id or prefix, or the word
`project`, which can never be an id because ids contain no `o`.
```
coalesce login --server URL --token-file FILE [--project P]   # check and save to the config file
coalesce whoami
coalesce project ls | create ID --name NAME | show | set (--repository URL [--branch B] | --no-repository)
coalesce member ls | set HANDLE ROLE | rm HANDLE
coalesce principal ls | add HANDLE [--kind human|agent] [--name N] [--sponsor H]
coalesce token ls | create [--name N] | revoke ID          # [--for HANDLE]
coalesce password set --password-file F|- [--for HANDLE]   # web UI password (§9.2, Web sessions)
coalesce task new -t TITLE (--description S | --description-file F|-) [--owner H] [--parent T]
                  [--dep T]… [--priority P] [--label L]… [--due DATE] [--acceptance S]
                  [--watcher H]… [--link REL=TARGET]… [--set K=V]…
coalesce task show T | context T [--inline]
coalesce task ls [--tree] [--under T] [--owner H|me] [--status S] [--label L]
                 [--ready|--blocked|--broken] [--leaves] [--open]
coalesce task edit T [--title] [--description…] [--priority] [--labels L1,L2] [--due D|--no-due]
                 [--acceptance…|--no-acceptance] [--watchers H1,H2] [--link…|--no-links]
                 [--set K=V]… [--unset K]…
coalesce task move T (--parent T | --root)
coalesce task take T [--steal] | assign T HANDLE [--steal] | start T | release T
coalesce task claim T [--steal]                            # take and start in one operation (O5b)
coalesce task done T [--force --reason R] | reopen T --reason R | cancel T --reason R | delete T
coalesce task review T --approve|--request-changes [--round N] [--body TEXT]
coalesce dep add DEPENDENT PREREQ | dep rm DEPENDENT PREREQ
coalesce ready [--owner H | --all]                         # ready leaves, yours by default
coalesce waiting [--for H] [--all-projects]                # open questions whose turn is yours (§5.1)
coalesce log TARGET                                        # timeline of a task, or project entries
coalesce post TARGET [--kind note|decision|handoff|message|question] [--choice ANSWER]… [--resolve] (--body S | --body-file F|-)
coalesce artifact ls TARGET | get TARGET PATH [-o FILE] | put TARGET PATH [FILE|-] | rm TARGET PATH
coalesce inbox [--wait SECONDS] [--all-projects] | inbox ack (ID… | --all)
coalesce serve --data DIR [--listen HOST:PORT] [--secure-cookies] [--allowed-host NAME]... [--max-<size> N]...  # port 0 picks a free port; sizes: §10.4, Bounds
coalesce admin init --data DIR --handle H [--name N] [--password-file F|-]  # prints the first admin's token
coalesce admin password --data DIR --handle H --password-file F|-  # server stopped; ends H's sessions
coalesce admin new-identity --data DIR                    # server stopped; a copy of a data directory: a new identity (§9.2)
coalesce admin validate --data DIR --project P             # exit code 5 if the store has problems, or cannot be opened
coalesce admin pre-receive [--branch B] [--git-dir DIR]    # run by the pre-receive hook (§8.4)
```
Write commands accept `--if-match ETAG`.

### 10.2 Web UI (v1)
Served by `coalesce serve` at `/` (§9.2, Web UI): open the server's URL in a
browser. The page uses API v1 from the same origin.

- Login and project list.
- Tree view showing effective status and readiness, with filters.
- Task page:
  - editing of fields;
  - prerequisites, dependents and children;
  - timeline with a message composer: its latest 300 items at first (only
    those are fetched: the context's `limit`, §9.2), with a button that
    fetches the earlier ones (kept while the page is open); the rest of the
    page (enclosing tasks, lists, artifacts) in full, not `bounded`: a
    person may want every subtask;
  - mentions completed in a composer (the task page's and the project
    log's; e6mqzxka): typing `@` offers, by the prefix typed, the members a
    mention notifies (those who work in the project, not disabled; the
    server's delivery rule), as buttons under the text, at most 8; a pick
    puts `@handle ` in place of the token at the caret. A token counts only
    where core's mention parser reads one (not in code), so a picked
    suggestion notifies;
  - browsing and uploading artifacts.
- Ready view and inbox.
- Live updates over SSE.
- **Untrusted text** (n230e9a9): every text node goes through `Shown`
  (web/dom.ml; no module renders text otherwise):
  - in bodies (rendered markdown, escaped after parsing, code included):
    control and invisible characters as `⟨U+XXXX⟩`, except what is
    ordinary in people's text (joiners, bidi marks and controls, the
    zero-width space, emoji presentation selectors); tag characters and
    the rest escaped. Bodies get `dir="auto"`, and user text is isolated
    (`unicode-bidi: isolate`), so that a bidi control cannot reach past
    it; long words wrap;
  - one-line values (titles, labels, fields, link targets, a link's text):
    every such character escaped, bidi controls and joiners included;
  - an external link whose text is not its own address shows, after the
    text and isolated from it (left to right), the host the browser
    connects to (without userinfo or port); links (in bodies, a task's links, its fields) go only
    to http(s) and the page's own routes; an input's value is left as it
    is, so that editing gives back what was there.


As built *(non-normative)*: a single page that never reloads; it routes with
the URL fragment, and project-scoped routes name the project so that a URL
means the same thing to everyone.

Signing in: at load the page asks for the browser's session (§9.2, *Web
sessions*); without one it shows a login form (handle, password), with one
message for every failure ("Wrong handle or password", or how long to wait
when rate limited), and, behind a link, a form to paste an API token
instead (kept in the browser's local storage). The session's page token is
kept in the browser's local storage too (per origin) and sent with every
request; a refusal for it (`403`, `reason: page_token`) shows the login form
again, as a `401` does. Signing out ends the session on the server and
forgets the token. After signing in, the page shows the route it was opened on.

| Fragment | View |
|---|---|
| `#/` | the caller's projects: each with the caller's role, its open tasks, the questions waiting on the caller there, and links to its tree, ready tasks and settings; server admins create a project there (id and name; the id checked before sending, the server's error shown as is) and land in its tree. A revision of a project the page does not know (one just created, or that the caller was just added to) makes it fetch the project list again |
| `#/me` | the caller, linked from their handle in the header: how they are signed in, their GitHub login (set there), and for a human, setting their password (the current one required from a web session, not with a token: a first password, or a forgotten one) |
| `#/p/{p}` | the task tree of project `p`. Siblings follow the dependencies: when a task in one sibling's subtree depends on a task in another's, that other comes first (each dependency orders the two children of the tasks' deepest common ancestor that contain them), so that reading top-down follows a feasible schedule; otherwise, and within a cycle, the server's order (priority, then id), the earliest task free to come next first. A task in progress by an agent whose host is not running (§9.2, *Leases and presence*; fetched at sign-in and every 30 seconds) shows its owner as "offline", and so does its page, so that taking it over is an informed decision |
| `#/p/{p}/tasks/{id}` | a task page. Besides its actions (start, claim, assign, complete, reopen, cancel…; with reviewers, "Submit for review", and for its reviewers once in review, Approve and Request changes…, which asks what to change; its owner withdraws it), it edits the task (title, description, priority, labels, due, acceptance, links as `REL TARGET` lines, custom fields as `KEY=VALUE` lines, watchers), watches or unwatches it for the caller, moves it (a new parent by id or prefix, or the root), deletes it (a leaf nothing depends on, after a confirmation; then the tree), adds and removes direct prerequisites (by id or unique prefix; inherited ones are removed on their ancestor), and uploads, downloads and removes its artifacts |
| `#/p/{p}/log` | the project's own log (entries on the project, not a task: e.g. the agent hosts' sandbox reports), latest first, with a composer (message, note or decision); linked from the header as "Log" |
| `#/p/{p}/new`, `#/p/{p}/tasks/{id}/new` | a form creating a task at the root, or a subtask of `id` (O1: title, description, acceptance, priority, owner, which defaults to the caller); then the new task's page. The tree links to the first ("New task"), a task page to the second ("Add subtask") unless the task is effectively cancelled or a `done` leaf |
| `#/p/{p}/ready` | the caller's ready tasks |
| `#/agents` | the Agents area, linked from the header, with three tabs: Activity (here), Profiles and Principals. Activity: what the agents are doing, read-only. It lists every agent principal, those the caller sponsors first. For each: its presence (online with its host, or offline since when: §9.2), then its workstreams (§10.4) in every project. Each workstream shows its root task, its sandbox state (field `host.sandbox`), and the tasks in it, with their status, open questions and the work pushed (its typed work: pushed at a head, waiting to push, nothing to push, or refused; 80f2dfbq B6a) |
| `#/p/P/settings` | P's settings, linked from the header: for now its code repository (§7: url and branch). Project admins set, change or remove it (`PATCH /api/v1/projects/P`); the server's errors are shown as is. Others see it read-only. A revision of P refetches it without losing what is being typed. Below, its members with their roles (§1.3): project admins (and server admins) add any principal with a role, change roles and remove members; others see the list |
| `#/agents/principals` | the Principals tab (also `#/principals`): every principal, with kind, display name, sponsor, GitHub login, profile (agents: changed on its row by server admins and its sponsor), server admin, presence (§9.2). Server admins add one (handle, kind, display name, and for an agent its sponsor and profile), then create its first token: shown once, with the config file that uses it (`server`, `token`, `project`) and buttons copying either; tokens are listed by id and name only, and revoked. Server admins manage anyone's tokens, others their own (§9.2). Each principal's projects and roles are listed on its row, changed or removed in the projects the caller administers, and added to those. The server's errors are shown as is |
| `#/agents/profiles` | the Profiles tab: agent profiles (§9.2) with their settings and the agents using each; server admins create, edit and delete them (one in use cannot be deleted). The form says what a change does to running agents: a new tool-call policy at once, sandbox settings for new sandboxes only, another runtime after a host restart. The agent kind, image and model are chosen from what the online hosts' control planes offer (*Offers*, §9.2): the models of the chosen agent kind, the control plane's default image named; a value no host offers now stays selectable, marked; with no report yet, text fields |
| `#/waiting` | the open questions whose turn is the caller's, in every project (§5.1), grouped by project (each headed by its name, linking to its tree, with its count; the oldest question first), linked from the header with their count; tasks with an open question also show a "waiting on" badge (whose turn it is) in the tree and on their page. On the task page, an open question says who asked it, since when and whose turn it is; if it was asked of the caller, its choices are buttons, each posting that choice as the closing reply; its asker, those it was asked of, and the task's owner also get "Post and close" next to the composer's "Post" |
| `#/inbox` | the caller's notifications, all projects |

- **Sign-in:** a web session (§1.2, §9.2 *Web sessions*): the page asks for
  a handle and a password, the server answers with the session cookie and
  its page token, which the page keeps per origin and sends with every
  request. An API token may be pasted instead (the form offers it), kept in
  the browser's local storage and sent as `Authorization: Bearer`. A `401`
  brings the sign-in screen back.
- **Tree:** every task of the project, children indented under their parent
  (expand and collapse), with effective status, readiness, priority, owner
  and labels. Filters: title or id prefix, effective status (default: not
  terminal), readiness, owner, label. A task is shown if it matches or if a
  descendant does; ancestors shown only for context are dimmed.
- **Task page:** from `GET …/context`: ancestors as a breadcrumb, the
  fields, prerequisites (with their state; inherited ones marked),
  dependents and children as links, artifacts (download; upload a file
  under its name) and the timeline with a composer (any entry kind). The
  operations offered follow §4 for the caller (claim, steal, take, start,
  give back, done, done with force, reopen, cancel; the last three ask for
  a reason). Descriptions, acceptance criteria and entry bodies render a
  small markdown subset (paragraphs and line breaks, headings, lists,
  quotes, fenced code, GitHub-style tables with column alignment, inline
  code, bold, italic, http(s) links and bare URLs), never raw HTML; task ids in their text link to the tasks.
  Assign, offered while the task is not terminal, lets the caller choose
  the new owner among the project's members and admins (not viewers); for
  an `in_progress` leaf it says that its owner will be notified and sets
  `steal`;
  the server's error, with its `409` reason, is shown as is. Editing
  covers title, description, priority, labels, due and acceptance, and
  sends only the changed fields with `If-Match`; on `412` the page reloads
  the task and keeps the user's edits on top of the new values. The page
  reloads the context after each write.
- **Ready view:** the ready leaves of the project, the caller's by default
  (as `coalesce ready`), or everyone's.
- **Inbox:** the caller's unread notifications, newest first, linked to
  their task; "Mark read" acknowledges one (or all), which deletes it.
  The header shows the unread count.
- **Live updates:** once signed in, the page keeps one `GET /api/v1/events`
  stream open (every project of the caller), read with `fetch()`.
  Notifications go to the inbox (deduplicated by id). A `revision` of the
  project on screen refetches what the view shows (the tree, the task's
  context, the ready list), once per burst of revisions. On each `hello`
  the page refetches the inbox and the views of the projects whose head
  moved while it was disconnected. A stream that fails or ends is reopened
  after 1 s, doubling up to 30 s; a `401` returns to the sign-in screen.

---

### 10.3 (removed)

The agent dispatcher, `coalesce watch`, which ran a command for each ready
task, was described here. It was removed on 2026-12-06 (75yvwh9n, Ilias's
choice): the agent host (§10.4) runs agents, and a script that takes its
principal's ready tasks needs only the CLI (README has one).

### 10.4 Agent host (`coalesce agent host`)

`coalesce agent host (--exec CMD [--repo DIR] [--worktrees DIR] | --sandboxes [--control URL] [--control-token-file F] [--agent KIND] [--image I] [--credential VAR]… [--allow-open-egress] [--interval S]) [--permissions auto|ask|allow|deny] [--max-permissions P] [--no-open-egress] [--egress-allow-within PATTERN]… [--allowed-image IMAGE]…`
runs one agent process for the caller (or, with `--sandboxes`, one per
task, each in its sandbox: *Sessions in sandboxes* below) (an agent principal) and drives it
from the caller's notifications in the selected project. With it, a human
works with an agent only through coalesce: assigning a task is the
instruction to work on it; questions and answers go through the board
(§5.1).

- **Protocol:** the host is an Agent Client Protocol client
  (agentclientprotocol.com, v1: JSON-RPC 2.0, one message per line, over
  the agent's stdio). `CMD` starts the agent, e.g. Claude Code's ACP
  adapter (`npx -y @agentclientprotocol/claude-agent-acp`). The client
  declares no file-system or terminal capability: the agent uses its own
  tools for the code.
- **Coalesce tools:** the agent acts on coalesce only through the MCP
  toolset (§10.5), which the host serves to each session, scoped to the
  session's task, and declares in `session/new`, `session/resume` and `session/load`:
  - as a server of type `acp` (`serverId` `coalesce:<task>`), whose MCP
    messages travel over the ACP connection as `mcp/message` (ACP RFD "MCP
    over ACP": https://agentclientprotocol.com/rfds/mcp-over-acp), when the
    agent advertises `mcpCapabilities.acp`:
    - the agent's request carries `serverId`, `requestId` (the inner MCP
      message's id), `method` and `params`;
    - the answer is a successful ACP response holding the MCP outcome,
      `{"result": …}` or `{"error": …}`. An MCP error is never an ACP
      error;
    - ACP errors are the binding's own: `-32602` for a malformed envelope or
      a duplicate active (`serverId`, `requestId`), `-33001` for an unknown
      `serverId`, `-33002` when there is no MCP outcome;
    - the binding speaks MCP 2026-07-28 only (§10.5): a request without its
      `_meta` is refused inside the carrier;
    - server ids are fixed per task, so that a host attaching again to the
      same agent (§10.4, Attach) serves the ids the agent already holds;
  - otherwise as an `http` server at a secret URL on 127.0.0.1
    (`/mcp/<secret>`, a POSTed message answered with JSON), when the agent
    advertises `mcpCapabilities.http`;
  - otherwise not at all (logged): the agent can then only report through
    its transcript.

  The tools run in the host with its credentials. The agent's environment
  holds no `COALESCE_*` variable (they are removed from what it inherits)
  except `COALESCE_CONFIG=/dev/null`, so that the CLI cannot fall back to
  the default configuration file. This does not isolate the agent from
  files of the Unix user running the host: run the host as a dedicated
  user, or the agent in a sandbox, for that.
  It gets `GIT_AUTHOR_NAME`/`EMAIL` and `GIT_COMMITTER_NAME`/`EMAIL` set to
  the caller (`<handle>`, `<handle>@coalesce`), so its commits are its own.
- **Sessions:** one ACP session per task. It works in a git worktree of
  `--repo` on branch `coalesce/<task>` (default location `<repo>.worktrees/<task>`),
  or in the host's directory without `--repo`. What is already at that
  path is used only if it is a worktree of `--repo`, at its top, on that
  branch or with a detached `HEAD` (a rebase cut off by the host's stop).
  Otherwise (another repository's worktree, another branch, a plain
  directory, also one inside the repository), or if the worktree cannot be
  made, the host changes nothing there, says why on the task (once for each
  reason while it runs, until the path is accepted) and tries again: the
  session starts once the path is right. The session id is recorded
  in the task's typed value, its `session` (`set_session`, O14; 80f2dfbq
  B5b: the field `host.acp.session`, the record until then, is read for
  nothing, so a task carrying only it is not resumed from it), before the
  first prompt is queued and before what the session is told is marked.
  Without sandboxes, the agent's exit (or its failure to initialize)
  stops the host, said in its log, for its supervisor to start it again.
  A session that changes drops the `earlier_work` mark: the session now
  running was told nothing. The first prompt is the agent protocol
  (docs/agent-protocol.md, with the task, project, principal and sponsor
  filled in).
- **Notifications to prompts:**

  | Notification (to the caller) | The host |
  |---|---|
  | `owner_changed` (to the caller), the task ready or in progress | claims it if todo, starts a session (*One opening at a time*, below) |
  | `owner_changed` (to the caller), the task blocked | nothing yet; `task_ready` starts it |
  | `task_ready` for a task without a session | the same |
  | either of them, on a task whose session is about to end (told to stop, or a visit's) | held until it has ended, then decided again (*A session about to end*, below) |
  | `owner_changed` away from the caller, `task_cancelled` | `session/cancel`, then a last prompt asking for a handoff; the session ends |
  | anything else about the task or a task below it | a prompt describing it; messages, mentions and answers quote the entry the notification names (§6.2), never another by its author; none named, or not found: nothing quoted |
  | a kind the host does not know (a newer server's) | its message (the server's own sentence) told to the session that has the context, or the earlier session owning the task resumed with it; otherwise acknowledged. Never a session started for it (no answer visit). The host says it in its log, once per kind. A newer server's kind is thus not lost to an older host's working session (e.g. a new kind about a question) |

  The host decides on the kind as a type, every kind named (rgt4g15b): a
  kind added to §6.2 is not taken by any of these rows until the host is
  told what to do with it.

- **One opening at a time** (qehtqj3c): a task's session is started or
  resumed by one part of the host at a time (the inbox, the retries, the
  visits). Another that comes to the same task meanwhile does not wait for
  it, an opening having no deadline: what it brings is held, and
  handled again as soon as the session is there, or at the next retry (15 s)
  if it did not open.
  - **An opening that takes long** (416jscq6). The part that opens a session
    waits 30 s for it, then goes on with the other tasks. The opening goes on
    too, with what it was given to tell. If it then fails, its notifications
    are held, or its resume is asked for again. An agent that never answers
    keeps only its own task waiting, until its connection ends.
  - **News while a session is being opened** (416jscq6). What would be told to
    that session, or stop it, is held until it is there, on its task or on one
    below it: a message, the task reassigned or cancelled, a subtask ready.
    What would start a session on that task is turned away, and held.
  - **A start on a task that has a session** (the board names it) resumes
    that session, unless the task is todo.
  - **A todo task** gets a new session. One recorded from before (the task
    was reopened) is first cleared, then the task claimed; if the clearing
    fails, nothing is claimed and the start is tried again.
  - **The first prompt leads** (bn0saf2x): it is made before the session
    can be told anything else. What comes as the session opens (a message,
    feedback) follows it, in the same turn. If it cannot be made, the session
    is not there, and the start or the resume is tried again.
- **Delivery:** one turn at a time per session; notifications arriving
  during a turn are delivered together as the next prompt. A notification
  is acknowledged once the turn that delivered it ends (at least once).
  - **A session that does not open** (17sz80q9). Its agent gone meanwhile
    (its sandbox suspended or stopped, its channel lost) is as no agent: for
    a session on the principal's own task, the notifications stay unacknowledged
    and the feedback waiting for it is kept, for the next session, tried
    again every 15 s or as soon as an agent is reachable; a review or an
    answer is started again while it is owed. An error the agent answers is
    final: they are acknowledged, since a session refused every time would
    be tried for ever. A session waiting to be resumed is dropped, with its
    feedback, once its task is closed, gone or another's.
  - **An agent that goes in a turn** (zjpf72g9). On the principal's own
    task, what the turn and the queue behind it were delivering is kept for
    the next session: the notifications, handled again; the feedback, in
    its order; and a prompt that delivered neither ("continue where you left
    off"), by a resume. A session whose agent showed nothing of its first
    prompt is given it again, not told to continue. An idle session whose
    agent goes (its sandbox suspended while its question waits) is not
    resumed until something comes for it. At least once, as all delivery: an
    agent whose connection alone was lost for good may still be in that turn
    when it is told the same again. Feedback waits in memory: a host
    that stops loses it, and it is on the task's log.
  - **Told to a session as it ends** (b33sn9wx): what is queued for a session
    no longer there is kept, as what it did not deliver. Its notifications
    are held, and handled again at the next retry. Feedback goes to the
    task's own session if one is there, its agent reachable or not; otherwise
    it waits, and a resume is asked for.
  - **A session about to end** (42dfjdsj) does not count as one that works on
    its task. The session that does is the one the board names, on a task that
    is the principal's and open: a change of owner clears it. A task given back
    while its session is stopping, or assigned during a visit, gets a new
    session once that one has ended: what is held is handled again as soon as a
    session closes, not at the next retry.
    - What is still queued when a session closes is kept as above. A task
      reopened as its work is integrated is so started again: todo, by a new
      session, its feedback with it.
    - A stop goes alone in its prompt. One decided late, on the session the
      board names by then, is acknowledged, and that session goes on.
    - A visit has the context of its own task only: news of a task below it
      goes past it.
  - **One answer, one delivery.** A reply to the agent's question, or its
    closing, comes as `replied` or `closed` plus the entry's
    `message_posted` (and `mentioned`), all from the same commit. Only the
    first is delivered; it quotes the entry. The others are acknowledged.
    The same for the answer to a permission question, given to the agent as
    its request's result: what its author writes next is told as any message
    (shmahnv3).
  - **A restart in a turn.** With sandboxes, the notifications a turn
    delivers are recorded with its prompt in flight (*Sessions in
    sandboxes*). If the host restarts during that turn, the new host does
    not deliver them again. It acknowledges them when that turn ends, and
    handles them again only if the turn was lost (another agent, the
    timeout, or no response to come, below).
    The new host awaits that turn whether or not a session for its task
    resumes. It attaches to the sandbox, also when the task is done or in
    review by then: the agent's coalesce tools go through the host, so a
    call it made meanwhile is answered only then, and its turn can end. It
    asks for the link again while it has none and the sandbox runs, keeps
    that sandbox meanwhile, and gives the turn up once its agent has not
    been known to be in a turn for 30 minutes (below). With no session on such
    a task, a permission request the policy does not simply allow is
    rejected. Once the turn has ended, the host forgets its prompt, so a
    later restart does not await it again.
    The response may never come: the earlier host received it and stopped
    before recording it, or stopped before sending the prompt it had
    recorded. So the new host also asks the control plane, every 15
    seconds, what became of that prompt (*busy*; 0pfknnrn), while it is
    connected to the agent the prompt went to. If the prompt is not among
    those the agent has not answered (`activity.prompts`), and the host has
    handled every message up to the last one the relay had numbered by then
    (`activity.lastSeq`), no response will come, and the wait ends, whatever
    the agent's other sessions do. An image that does not name the prompts
    says only whether anything of the agent runs (a turn waiting for a
    permission does): there, two answers in a row that nothing does, on one
    connection, end the wait. The session is then resumed as after any restart: its first prompt if it
    was never prompted, else told to continue, unless its own question
    waits on someone. Only then are the turn's notifications handled again,
    so the agent may be told something twice, and nothing is lost. An
    answer that cannot tell ends nothing, nor does a process the agent left
    running: the 30 minutes remain.
    The same answer says whether the agent is in a turn
    (its prompt among `activity.prompts`, or without them
    `activity.turnInProgress`: a prompt its relay forwarded and has not seen
    answered). While it does, on that connection, the 30 minutes start again
    (6wgzqw9w): a long turn, or one that waits for a permission, is not given
    up, as no ordinary turn is. They are for an agent out of reach, or of
    which nothing is known. With the prompts named, it is that very turn's.
    Without them it is the agent's, not a session's: a turn whose response is
    lost may be found over only after those of the other tasks in its sandbox.
- **Integration** (local mode; with sandboxes, *Code out* below): after
  each turn the host looks at the session's task.
  Once it is done (`eff = done`, including through subtasks), the host
  commits whatever is left in the worktree on `coalesce/<task>`, under the
  agent's name (trailer `Coalesce-Task: <task>`), links the branch's head
  from the task (`links`, `rel = commit`, target `coalesce/<task>@<sha>`,
  the head's full name; one written before with a short name still reads
  as linking the head it names),
  posts a note saying how to review and merge it, and ends the session.
  Merging stays with humans. Without `--repo`, nothing is committed. Nor is
  anything unless the path is that worktree with `coalesce/<task>` checked
  out: another branch, or a detached `HEAD`, is a failure, said as below. A
  clean worktree switched elsewhere once the branch's head is linked is not.
  **A done task of the host's with no session open has its worktree
  committed and its branch head linked, or its failure said once per
  run, as of the sweep's last look at it** (vaz0thbc; that look is at the
  host's start and whenever the task changes): a task done without a later turn (completed by a
  person, or through its subtasks) is integrated by the host's sweep,
  every 60 s, when its worktree is not clean or its branch has commits to
  merge at a head the task does not link; the sweep's commit and note say
  it made them (no turn ended there, nobody reviewed it). A worktree is
  committed by its session's turn end or by the sweep while no session is
  registered on its task, never both at once (a lock per task, which a
  session's registration takes too). A task found settled is looked at
  again when it changes, or at the host's next start. A failure (git's
  error, bounded) is a note on the task, once while the host runs. What
  is left to merge counts the commits on `coalesce/<task>` that none of
  the repository's other local branches holds, whatever is checked out.
- **Transcript:** the agent's messages are kept as the task artifact
  `transcripts/<session>.md` (the last 256 KiB), updated after each turn.
- **Profile:** when the host's principal names a profile (§9.2,
  *Profiles*), the profile decides how the agent runs: runtime (`sandbox`
  is `--sandboxes`), agent kind, image, permission policy, extra egress
  hosts (the sandbox spec's `egress.allow`) and open egress; giving
  `--sandboxes`, `--agent`, `--image`, `--permissions` or
  `--allow-open-egress` too is a usage error, as is `--exec` with a sandbox
  profile. **What a local host's machine executes is its operator's**
  (csdm1w1t, Ilias's choice): with a `local` profile, the host runs the
  command given with `--exec`, and the profile's `command` is only shown
  (escaped, on its own line) as a suggestion to review, when `--exec` is
  missing and the host refuses to start. `--trust-profile-command` runs the
  profile's command instead, said at start with the command: a profile is
  written by the server's admins, so with it they decide what runs on that
  machine as that user, and any command they set later runs at the host's
  next restart (a supervisor's included), with no one looking. A change of
  a profile's command while the host runs is only logged. The host keeps only where it runs (server, token, control
  plane, credentials). The profile's `model`: new sandboxes start on it
  (the spec's `model`), and each session the host opens or reopens whose
  agent offers a model option (ACP Session Config Options, category
  `model`) and is on another gets it with `session/set_config_option`,
  from its next turn; none means the agent's default. It reads the profile again every 30 seconds: a new
  permission policy applies at once; new sandbox settings apply to the
  sandboxes created from then on (the control plane fixes them at
  creation), and each workstream with a running session gets a note that
  its sandbox keeps the old ones until recreated; a new model goes to the
  running sessions at once (from their next turn) and to new sandboxes; another runtime, or
  another profile named, is logged and needs a restart. Without a profile,
  the flags apply.
- **Ceilings** (d1pma4vc, Ilias's choice): the host's operator can cap
  four of the settings a profile decides, each optional (none given: no
  ceiling, as before); a profile can then tighten them but never loosen
  them past the ceiling, at start and while it is followed:
  - `--max-permissions deny|ask|auto|allow`: the most permissive policy
    applied, in the order deny < ask < auto < allow; a profile's policy
    above it is applied as it (`allow` under `ask` as `ask`).
  - `--no-open-egress`: a profile's `open_egress` is not accepted.
  - `--egress-allow-within PATTERN` (repeatable): of a profile's
    `egress_allow`, only the patterns one of these covers are kept, the
    others left out. Patterns are read as abscind's egress proxy reads
    them (lowercased, a final dot dropped, port 443 unless given;
    `*.domain`: its subdomains at any depth, never the domain itself); `a`
    covers `b` when everything `b` lets through on its port `a` lets
    through. `-` alone: no extra host at all (the model API only); `-`
    with patterns is a usage error.
  - `--allowed-image IMAGE` (repeatable; `-`: the control plane's
    default, a profile without `image`): while the profile names another
    image, the host creates no sandbox (each task that should have one
    gets the field `refused` and one note saying why), and the rest of
    the profile's settings still apply; once the image is allowed again,
    sandboxes are created from the profile's current settings.

  Not capped, and still the profile's: `agent`, `model` and `runtime`
  (a local agent's command stays its operator's, above). What a ceiling
  lowered or refused is said in the host's log (at start, then at each
  change), and on the board: one message on the project log mentioning the agent's sponsor,
  naming the host (its principal and machine, as hosts with other
  ceilings may follow one profile), the profile and each setting, posted
  once for each distinct set (at start, then at each change of it).
  Sandboxes made before a ceiling or a change keep their image and
  allow-list until recreated (suspended and resumed, or removed;
  ge9p8t1w); one whose egress is open is recreated at once (*Sandboxes*,
  Egress). Without a profile, a flag past its own ceiling is a usage
  error (e.g. `--permissions allow --max-permissions ask`), and the
  default `auto` above `--max-permissions` is lowered and said.
- **Permissions** (`--permissions auto|ask|allow|deny`, default `auto`): a
  permission request from the agent (`session/request_permission`, for
  tool calls its own allow-list does not cover) becomes, with `ask`, a
  `question` on the session's task, asked of the agent's sponsor, whose
  choices are the request's options (by name). Its body shows what the
  tool call would do: the full command when the request carries one
  (`toolCall.rawInput.command`, for shell tools), otherwise the tool call's
  title, which Claude cuts short for long commands, in a fenced code block
  (so `dune build @runtest` mentions no one). A request with neither (Vibe's
  have the tool call's id alone, 45tjqnpy) is shown as that call was last
  said in the session's updates (`tool_call`, `tool_call_update`) when the
  request came: its command, or its title and whole `rawInput`. Such a text
  is shown whole or not at all: past its bound (Bounds below), the question
  says that it is too long, and of a command shows no part, nor its title.
  Where nothing is known of the call (the host restarted since its update),
  it says that, with the call's id. Where the host itself allows or rejects,
  it takes the option for once before a lasting one, whatever their order.
  A person's answer goes back to
  the agent as the option of that name (picking it closes the question);
  any other reply rejects, and the host then closes the question with a
  note (`resolve`), unless the reply closed it already. The end of the
  wait without a reply rejects too, and the question stays open only
  while a request can still be answered through it (5cwtj0p0): its
  session waits on it, or, for a sandboxed host, the relay may resend the
  request to the next attach (a link lost, a sandbox suspended or
  stopped, the host restarted). Its final ends close it with a note, if
  it is still open: the session stopped (its task reassigned; a cancelled
  or done task's question the server closes, §5.1), or failed with its
  link alive (its agent, answered cancelled, does not ask again); the
  agent's exit (an attach ending with an exit frame), or the agent gone
  without it (a new channel within an attach, its sandbox not there any
  more), found so at the end of a link or when one is asked for; another
  agent found at the attach (its sandbox remade: the earlier agent's request cannot
  come into it), before the earlier run's turn is ended, so that the
  sandbox is not suspended for the stale question (17sz80q9); a new
  session's start on the task (an earlier session's request cannot come
  into it);
  a local host's start (no relay: a local agent's requests are never
  resent). That is decided from the board, whatever ended the wait first:
  the task's open question is closed if it is this host's permission
  question (a `question` by the host's principal, marked as the host's,
  with choices, its body starting "The agent asks permission to run:",
  the one text both its post and this rule use), but never one a live
  session of this host awaits or is posting (a newer session's question
  on the task has the same author and text): a closing and a question's
  post on one task never overlap. Only a reply to that very question answers
  it: the host knows it by its entry (the key the post returns, §9.2), and
  takes a reply only if the question it follows (the latest asked before
  it) is that entry, marked as the host's (§5.1), and its author is one of
  those the question was put to (the waiting's `on`, which the post
  returns with the entry's key, §9.2). A reply to another
  question (one its agent asked, or an answer given before, seen late)
  rejects, said in a note that closes the permission's question if still
  open. A request sent again after a restart (the relay resends it) finds
  its question by the entry the host saved with the request's id once
  posted, with whom it was put to (its state file): still open, it is
  awaited; answered, the first reply after it by one of those (before any
  other question) is taken, by the same rule. A request saved without
  them (the host stopped between its post and saving its state, a window
  the host cannot close), or another, is asked anew, its new question
  replacing its own old one: never
  matched to a question that only looks like it. With the server's rule (§5.1, the host's question), its agent
  cannot swap a question of its own in. The answer is not also delivered to
  the session as a prompt. There is no timeout: the question waits. `allow`
  and `deny` answer at once. `auto` allows at once in a sandbox whose
  egress is an allow-list (its record says `allowlist`: nothing leaves it
  but through the host, which exports only what the task produced, for
  review, and the model API is reached only with the control plane's
  credential), and asks otherwise: local agents, and sandboxes with
  another egress (accepted with `--allow-open-egress`). Requests for the coalesce tools themselves
  are always allowed: the tools enforce their own scope. They are
  recognised by what the adapter reports, never by a prefix of text the
  agent writes: a tool call of kind `other` whose title is exactly
  `mcp__<server>__<tool>` for a tool the host serves to the session
  asking, `<server>` being the name it gave that session's tools' server
  (`coalesce_<random>`, new at each session/new, load and resume, kept
  across a restart of the host while the agent holds the session). No
  server of the agent's own configuration can pass for it: not one
  written before (a repository's `.mcp.json`), nor one an agent plants
  for a later session. A shell command, titled by the command itself
  (kind `execute`), is asked about whatever it starts with. An allow rule
  in the agent's own settings for `mcp__coalesce__*` matches nothing: the
  calls come to the host, which allows them at once. The title and the kind
  are the request's own, never from the call's updates.

  That is the rule for Claude. Vibe's requests have neither, only the
  call's id, so Vibe's sessions have their own (ye1r8bv2): the call's
  start, the `tool_call` the host saw in that session, of kind `other`,
  whose `_meta` has `effect_kind` `tool` and `tool_name` exactly
  `mcp_<server>.<tool>`, the same `<server>` and `<tool>` as above. Vibe's
  own `search_tool_functions` has that kind and effect too: only the exact
  name tells it from ours. A call started by an update (the host attached
  in its middle) is not one of ours. Nor is one whose kind, `tool_name` or
  `effect_kind` another value has replaced since, in an update or in the
  request's own `toolCall`; the same value repeated changes nothing.

  The rule is the session's agent's, never chosen by what a request looks
  like, so that neither can be applied to the other's session: Vibe's
  where the control plane's record of the sandbox says its agent is
  `vibe`, and Claude's everywhere else. A local agent always has Claude's:
  it is only a command, and what it says of itself (at `initialize`) is
  the word of the party the rule judges, so a local Vibe's coalesce tools
  go by the policy. A local Vibe would need the host's configuration to
  name the agent beside its command.
- **What a policy is worth** (dcx2smsd): permission questions are a
  courtesy, not a boundary.
  - **The agent's own software asks them:** its adapter, inside the
    sandbox as its `agent` user. An agent steered into it can stop asking.
    For instance, with Claude Code, an allowed command that edits
    `~/.claude/settings.json` to allow everything; the file persists on
    the agent's volume, for every later session. What holds is the
    sandbox: its egress, no access to the host, its own volumes.
  - **A local agent** (a host without sandboxes) runs as the host's own
    user, with that user's files and the host's token within reach. There
    the questions are the only thing between the agent and the machine,
    and still only a courtesy, for the same reason. `ask` on a local host
    is weaker than `auto` in an allow-list sandbox.
  - **`allow`** gives up the courtesy; **`auto`** allows in an allow-list
    sandbox because there the questions would protect nothing the sandbox
    does not.
  - **What `auto` trusts:** the record's `egress`, the control plane's own
    statement, settled when the sandbox is created and kept until it is
    recreated. Since abscind a2144b0, `allowlist` means the sandbox holds
    no real model credential besides the one control keeps, and reaches no
    model host but through the proxy on 443. Before that commit, a record
    could say `allowlist` wrongly: a mock agent given a credential, claude
    given another credential variable, or an `egress.allow` reaching a
    model host on another port. Such sandboxes keep their label until
    recreated. coalesce's own specs give the claude agent only
    `CLAUDE_CODE_OAUTH_TOKEN` by default, and its profiles no credentials.
  - **The host checks that an answer is to the question it asked**
    (ymjr1x7s, above). That protects the person answering from being shown
    one thing and granting another; it does nothing about an agent that
    never asks.
  - **Undoing planted settings:** only deleting the sandbox's volumes:
    `coalesce agent reset TASK` (§10.4, Sandboxes), by whoever runs the
    agent host; the next sandbox for the task starts from scratch.
- **Restarts:** sessions outlive the host through the task's typed
  `session`. At startup, and when a notification concerns a task
  with no live session, the host resumes the session of the nearest task
  among it and its ancestors that the caller owns, is not closed and has
  a session recorded.
  - **With `session/resume`** when the agent advertises it
    (`agentCapabilities.sessionCapabilities.resume`): the conversation
    continues without being replayed. This is preferred: the host keeps its
    own record, the transcript artifact, which continues too.
  - **Else with `session/load`** when the agent supports it. The agent
    replays the conversation as updates before answering. The host
    registers the session only afterwards, so the replay is not recorded a
    second time.
  - **Else with a new session** told to take over from the task's log.

  A resumed session is told the host restarted and to carry on, unless its
  task waits for an answer to the agent's question: then the answer resumes
  it. One the host has no record of (any session of a local host, which
  keeps no state file; with sandboxes, an earlier run's when the file was
  lost, not one whose record was dropped when it ended with nothing
  undelivered) may have been prompted or not: it is given the protocol and
  its task, and told to continue if it had begun, else to begin, with what
  came with the resume after it (5ebk0g4g). A session the host's state file
  says was never prompted is given its first prompt instead (the protocol
  and its task), with what came with the resume after it (e9qa1d9t). The
  file records a session as soon as `session/new` answers, before the board
  does, as not prompted, until the first evidence that the agent took a
  prompt: an update of its own work (its message, thought, a tool call, a
  plan) while the prompt is in flight, or the prompt's response. A stop
  between a session's opening and its first prompt so leaves no session told
  to carry on without its protocol; the cost is a first prompt sent twice to
  an agent that took it and died before showing it. What became of the
  task's earlier work leads that first prompt (*Earlier work*).
- **One host per principal:** the host takes its principal's lease (§9.2,
  *Leases and presence*) before anything else, with a lifetime of 60 s,
  renewed every 20 s, and released when it stops.
  - A second host for the same principal fails to start, naming the host
    that holds the lease.
  - A host killed without releasing it leaves its principal offline within
    a minute.
  - A host of the same machine whose process is gone, after a crash, is
    taken over at once.
  - A host that loses its lease (it lapsed, and another host took it)
    stops.
  - SIGINT and SIGTERM stop the host cleanly, releasing its lease.
- **An agent's token may be restricted** to its projects, or capped at a
  role (§1.2, wq8n4gkc): what the host does needs only the server-level
  routes a restricted token keeps (`whoami`, its own lease and profile,
  the principals, the presence, its inbox and live stream).
- **Text to the agent** (n230e9a9): whatever comes from the board, or from
  outside coalesce, reaches an agent through `Shown` (as the CLI's output,
  §10.1): one-line values escaped, bodies framed (each line prefixed with
  `│ `, so that no line of one passes for the host's own words, an entry's
  header or the host's mark). The paths, and how each is shown:
  - the tools' results (§10.5): the context and the project log (titles
    escaped, bodies framed), lists (titles escaped), an artifact fetched
    alone (escaped, not framed: nothing around it to forge), the names of
    artifacts and tasks echoed back (escaped), errors (escaped);
  - a notification as a prompt: its message escaped, the entry it is about
    quoted framed;
  - a session's first prompt and a resumed one: the task's title escaped;
  - an answer visit: the question quoted framed;
  - a session stopped: the reason escaped;
  - feedback from the forge (written outside coalesce altogether): the
    pull request's URL and base escaped, each review and comment framed,
    the forge's reason for a refused merge framed;
  - the host's own texts (the protocol, with the project's id and
    principals' handles, which are validated; the review prompt; the
    prompts that end a visit; a failed push): its own words.
- **Bounds** (hyvyfy85): what one agent can grow, in the host and on the
  board, and its bound. An agent that reaches the server only through its
  host's tools (in a sandbox) meets all of them; one holding its
  principal's token (a local agent) meets only the server's.

  | Input | Where | Bound | Constant |
  |---|---|---|---|
  | Permission requests in flight | host (ACP), per session the agent names, and per connection | 4 a session, 32 a connection; past either, answered `cancelled` at once (not allowed) | `Acp.max_permissions_in_flight`, `Acp.max_permissions_per_connection` |
  | Work refused or rewritten before it was pushed | host (its mirror), per task | no number: one ref for each such head that nothing else has, as each may be the last copy; ended by its push, or the task's cancel (fkdqv3ck) | `Code.held` |
  | Open tool calls remembered, for the requests that only name one | host (ACP), per connection | 64, the one longest without news forgotten first; a title, and a command or input as shown, 16 KiB each: past it, only that it was too long; an id or a session's name over 256 bytes: not remembered; of its start, a kind, `tool_name` or `effect_kind` over 256 bytes: none (no name of the host's tools is that long) | `Tool_calls.max_calls`, `Tool_calls.max_text`, `Tool_calls.max_id` |
  | Tool calls in flight | host (each session's tools server, over ACP or HTTP) | 8; past it, an MCP error at once | `Session_open.max_tool_calls` |
  | Messages from the relay, queued | host | 64 MiB (one message always admitted); past it the host reads nothing more from the relay, which keeps what is not acknowledged (the relay sends no pings, so none is missed) | `Attach.default_max_queued` |
  | One message on the wire | host (WebSocket, ACP stdio) | 16 MiB | `Websocket.default_max_message` |
  | An event on a live stream (SSE) | clients (the CLI, the agent host, the web UI) | 1 MiB per line and per event's data; past it, the stream ends with an error (bgpv2ctd) | `Sse.max_line` |
  | One message on MCP's stdio | `coalesce mcp` | 64 MiB (one line): past it, answered `-32700` and skipped (c3cq15ma) | `Mcp.max_line` |
  | A git command of the project's mirror | host (Code) | a stalled transfer with the forge (fetch, push) ends after 60 s without progress, by git's own instruments: over http(s) its low-speed limit (below 1 KB/s for 60 s), over ssh the connection's keep-alive, unless the operator chose the ssh command (`GIT_SSH_COMMAND`, `GIT_SSH`, `core.sshCommand`); a slow transfer goes on. Any command at most an hour, a last resort (`agent host --git-timeout`). Each in a process group of its own, so that its end takes git's helpers (git-remote-https, ssh) with it (28c7mr40) | `Deadline.stall`, `Deadline.git_ceiling` |
  | Fetches of the project's mirror while they fail | host (Code) | one wait for all of them: 30 s after a failure, doubled after each in a row, 5 minutes at most; ended by a fetch or a push that the repository answers (2yngrpsp) | `Host.run`'s `fetch_retry` |
  | Attaches to a sandbox whose code cannot be given | host (Seed_hold) | 15 s after one held, doubled after each in a row, 5 minutes at most; due when the mirror's wait ends if its fetch is what failed; said on the board after 10 minutes (53fz0s4n) | `Host.run`'s `held_wait`, `held_said` |
  | A prompt held (a branch owed, its earlier work not read, a volume being collected or reset) | host (Runner) | tried again after 5 s, doubled after each in a row, 1 minute at most | constant |
  | A line to a local agent's stdin | host (ACP stdio) | bounded by progress: the agent reading nothing of it for 10 minutes is stuck, and its whole process group is killed (the client then ends as for an agent that exited); a slow agent, reading late, goes on. The agent runs in a process group of its own, so that this and the host's stop end what the operator's `/bin/sh -c` started, exec'd or not (28c7mr40) | `Acp.start ?stall` (`Deadline.file`), `Process_group` |
  | One frame's write to the relay | host | 60 s; past it, or on any failed write, the socket is broken (never written to again), the connection dropped, and the attach reattaches, sending again what is unconfirmed. No write is protected from cancellation: a stop always ends one (3ezk3hn1; a protected write on a closed peer was the agent tests' stall, 19d5msdz). A sender waits behind a blocked one for up to that long | `Deadline.request` (`Websocket.connect ?write_deadline`) |
  | Our frames to the relay, unconfirmed | host | 16 MiB sent since the last hello and not acked: then a reattach, whose hello confirms them; nothing confirmed since (by an ack or that hello) while frames wait ends the attach (nyr516cx). Against a relay that acks (9kp0ym67), never reached. Whatever the progress, 64 MiB unconfirmed (4 × the bound, plus one frame) ends it ("the relay confirms too little") | `Attach.default_max_unconfirmed`, `Attach.ceiling` |
  | `session/update` notifications | host | not counted (not requests): each is read in turn, behind the relay's queue; what it adds goes to the transcript, bounded below |  |
  | The session's transcript, in memory | host | 512 KiB (cut from its start, marked "…"); saved: its last 256 KiB | `Sessions.Transcript.max` |
  | Review sessions started per round | host | 3 (failed prompts included), then given up with a note; answers: 3 per question | `Visits.max_starts` |
  | Writes through the tools, per session (the host's, and `coalesce mcp`'s) | board | 30 a minute, 50 tasks created an hour, 8 MiB of artifacts an hour (token buckets, refilled steadily), one budget per task, kept across its sessions' toolsets (an attach, a resume, a reopen) and reset only by a restart of the host (they are in memory); reads free; past one, refused, saying when to retry. An agent holding its token goes around them: the server's limit below holds for it | `Limits.max_writes_per_minute`, `Limits.max_subtasks_per_hour`, `Limits.max_artifact_bytes_per_hour` |
  | An agent principal's writes, server-wide | server | 120 writes a minute, 200 tasks created an hour, 32 MiB of artifacts an hour, per agent principal, all its projects together (drpj9vnv; server options `--agent-writes-per-minute`, `--agent-tasks-per-hour`, `--agent-artifact-bytes-per-hour`, printed at start). Token buckets in memory: a restart resets them, and no API lets an agent cause one. Charged where write access to a project is granted, so every write to a project counts once (its tasks, posts and questions, artifacts, settings), the host's marked writes included (the mark is a header its agent could send); tasks created and artifact bytes at their operations. Not charged, being bounded by their nature and destroying nothing: the host's lease (take, renew, release) and acknowledging notifications, so that an agent cannot make its host lose its lease; reads. People are not limited. Past one, `429 rate_limited` with `Retry-After` and `details.retry_after`; more than a limit in one write, `413` | `Write_limits.default`, `Auth.charge` |
  | Artifact size | board | 10 MiB (`--max-artifact`, 1 to 64 MiB: a blob in the store's git, read whole into memory per request and per check), for everyone, on a write and a push; 1 MiB through the tools, within every setting | `Sizes.Artifact`; `Tools.max_artifact` |
  | Entry body, description, acceptance, a close reason (cancel, forced completion, reopen) | board | 64 KiB each (`--max-body`, 1 KiB to 96 KiB, so that the agents' context bundle stays under 1 MiB, §5.3), for everyone, on a write and a push; 96 KiB for anything that makes an entry | `Sizes.Body`; `Entry.max_body` |
  | Title | board | 200 characters | `Task.max_title_length` |
  | A question's choices | board | 10, of at most 100 bytes each | `Entry.max_choices`, `Entry.max_choice_length` |
  | A task's labels | board | 32 (`--max-labels`, 4 to 256), each at most 64 bytes (`--max-label`, 16 to 256) | `Sizes.Labels`, `Sizes.Label` |
  | A task's fields | board | 64 (`--max-fields`, 16 to 128: the host keeps up to 9 of its own), keys at most 64 bytes (`--max-field-key`, 32 to 256: the host's longest is 21), values at most 4 KiB (`--max-field-value`, 1 KiB to 16 KiB; the agent host reads the server's at each pass); the count times a value at most 1 MiB, since every field is in every task view | `Sizes.Fields`, `Sizes.Field_key`, `Sizes.Field_value` |
  | A task's links | board | 64 (`--max-links`, 4 to 128), each at most 2 KiB (`--max-link`, 256 bytes to 8 KiB) | `Sizes.Links`, `Sizes.Link` |
  | A task's dependencies | board | 256 (`--max-dependencies`, 4 to 4096: readiness is computed over them on every view) | `Sizes.Dependencies` |
  | Subtasks, and their depth | board | through the tools: 50 created an hour per session (above); otherwise none: a person's or a pushed tree is the project's own | |
  | A request from the host (to the server, the control plane, GitHub) | host | 60 s; one that makes, deletes, suspends or resumes a sandbox 5 minutes (n2epk78x: the control plane may need four, and goes on with one given up); a long poll its wait and 30 s; a bundle's upload or download 10 minutes; its lease's release when it stops 5 s (the lease lapses by itself otherwise), so a stop is prompt; then an error, never a block for ever (pgp27de4). Streams (the live events) excepted, long-lived by design | `Coalesce_request.Deadline` |
  | Waiting for a session to open | host | 30 s, then its caller goes on, and the opening too (416jscq6); the opening itself has no deadline: it ends with the agent's answer or its connection | `Starts.opening_wait` |
  | An agent's answer to `initialize`, and to the setting of a session's model | host (ACP) | 2 minutes, for the answer, not the sending (416jscq6). Past it: the connection to a sandbox's agent is closed and tried again, a local host stops; the session goes on with the model it has. A turn has none | `Coalesce_request.Deadline.agent` |
  | A sandbox's exported bundle | host (Code) | 256 MiB, refused past it before git sees it (dysr9des) | `Control_plane.max_export_bundle` |
  | A line of the host's log (and the sandboxes', the control plane client's, `agent reset`'s) | host | every line through one sink, `Log_text.sink`: escaped in abscind's form (C0, newline included, DEL, C1, U+2028/2029 and the bidi overrides and isolates as `\xNN` or `\u{XXXX}`, invalid bytes `\xNN`; a backslash kept, so not injective, by agreement with abscind) and bounded at 4000 bytes; a peer's text in it bounded where it enters, 200 bytes (an agent's), 1000 (the control plane's, the forge's, git's errors), cut between characters (a837m2e8) | `Log_text.sink_max` |
  | A task's artifacts (count, names) | board | through the tools: their bytes, 8 MiB an hour per session (above); a name: 255 bytes a segment, 1024 in all; their count: `max_artifacts`, a project setting (1000 by default, §7) | `Artifact_path`, `Project_file.max_artifacts` |
  | A task's `host.*` fields (the host's own state) | board | each value within 4 KiB by construction (a URL, a hash, a round, a session id, a state); the one list, `host.sandbox.problems`, shows the problems told; what was told is the told marks `sandbox_problem:<key>` (80f2dfbq, B4c-2), each key at most 256 bytes with no control character, at most 16 on a task (the 17th refused by core), the blocking ones first: a flood of refused hosts is neither said nor recorded beyond that, so nothing is said twice | `Sizes.max_field_value` |
  | A request's body | server, before anything is parsed | 16 MiB (`--max-request`, at least the artifact's bound and 64 KiB more, at most 128 MiB: the body is read into memory whole, so up to that much per request in flight; an artifact is sent as raw bytes): a declared `Content-Length` past it refused before reading, a body found past it while reading refused there; 413, and the connection closed (what is left of the body is never read as a next request) | `Sizes.Request` |
  | A lease's holder and host (kept in memory, shown with presence) | server | 256 bytes each | |
  | A task's entries (their number) | board | none; the API pages them (`limit`, `before`, §9.2); the web shows the latest 300 (§10.2) | `Task_page.shown_at_first` |
  | The agents' context bundle | server (`bounded=true`) | under 1 MiB by measure, its sections bounded (§5.3): the log's latest 100 items within 192 KiB, and the kept handoff, decision and question; 20 enclosing tasks by their line, their descriptions within 64 KiB; 50 lines a list; inlined artifacts within 64 KiB, 100 named; past 1 MiB the log cut from its oldest end, then the inlined artifacts, else an error | `Tasks_api.Bundle`, `Tasks_api.max_bundle`, `V1.Bundle` |
  | Watchers; mentions in a body | board | the project's members: a mention of anyone else notifies no one, and each member is notified once per entry |  |

  **The board's sizes are the server's settings** (vebfwbj9), the
  `--max-<name>` options of `coalesce serve` (`body`, `artifact`,
  `request`, `labels`, `label`, `fields`, `field-key`, `field-value`,
  `links`, `link`, `dependencies`), at their defaults when not given and
  printed at start. Each has bounds, so that none can switch off what it
  protects: a value out of them, or a request too small for the largest
  artifact, is a usage error before the server starts. A write and a push
  are checked against what they change: a size only for a value written
  (new, or changed: an edit leaving an over-long description alone
  passes); a count only when it goes up past the bound (a label removed
  from a task that has too many passes). So a lowered bound leaves what
  the store holds as it is. `GET /api` gives them; the push hook carries
  them; no client checks before sending (the CLI, the web UI), but the
  tools keep their own 1 MiB for an artifact, within every setting.

#### Sandboxes

`coalesce agent sandboxes [--control URL] [--control-token-file F] [--agent KIND] [--image I] [--credential VAR]… [--allow-open-egress] [--interval S] [--once] [--dry-run]`
keeps one sandbox per workstream of the caller's on a sandbox control plane
(abscind's API v1: `PUT`/`GET`/`DELETE /v1/sandboxes`), lifecycle only:
nothing drives their agents. They are created in relay mode, always
(the agent host attaches to them, and only relay mode lets the control
plane say whether a sandbox is busy: 80f2dfbq, B1b). The
agent host with `--sandboxes` runs the same reconciler itself (*Sessions
in sandboxes*), and then this command is not needed. Without `--dry-run`
it holds the caller's lease (§9.2) while it runs, renewed as a host's:
refused while an agent host holds it ("stop it first, or use
--dry-run"). A work sandbox that makes a new volume (none under its key)
on a root with no mark first writes its first mark, clean (O14), as a
prompt does, so that no work volume of the
caller's is without a mark (g028244k's model, A11): a create that then
fails leaves a clean mark and no volume, which needs nothing. On a root
being collected or reset nothing is made that pass; a root with another
mark, and a sandbox made on an existing volume (recreated, or a volume
with no mark left from before), get no write. The agent host's
reconciler does the same when it writes the typed value (`shadow`).

- **Kept volumes** (xjqryv5a): a workstream's sandbox is deleted with its
  volumes kept, so that its work survives until pushed. The agent host
  (only it: the standalone `coalesce agent sandboxes` does not look at
  volumes) collects them after each pass's plan is carried out, on a
  fresh listing:
  - only this server's (its label), not in use, and of no task the pass
    acted on or with a session or a turn;
  - a workstream's volume, its root a task that exists: by the typed
    rules alone (80f2dfbq, B1b; g028244k's model 2.3), never by
    `host.export`. Its slot must be collectable as the host's comparison
    reads it: the mark clean at its turn, every member settled (its
    head in the forge's branch or merged, others' commits on top or not,
    vysgc915, or nothing to push), nothing not known. Then `collecting` on the mark, a fresh re-read (a sandbox on
    the volume, or a member unsettled, gives the collection up:
    `not_collected`), the destroy, and `collected`. An open, cancelled or
    refused member holds the volume, as a task pinned there and moved away
    does (twfe5hap). What collection costs is what the volume held beside
    the pushed heads: the files the agent never committed and its own
    session (the conversation its typed `session` names); a task reopened
    later starts in a fresh sandbox from its branch, with a new session
    reading the log. In a project with no repository no task has a
    branch: a done one is nothing to push, and its volume goes once its
    session is over;
  - when its task no longer exists: the server answers 404 with
    `details.what` = `task` for it, asked for itself in a pass that has
    just read the project's tasks (a project the principal cannot read
    says `project`; a 404 without the detail, from an older server,
    collects nothing);
  - when it is a visit's (a review's or an answer's) and nothing is owed
    there any more;
  - never another principal's, nor another server's (by its labels).
    The hand-off (80f2dfbq, between B1 and B2): another principal's kept
    volume of this server's, with no sandbox on its key, under a root
    where the caller has a member, is the caller's host's to make its own
    sandbox on (no first mark: the volume exists) and to work and compare
    there; it stays its maker's to collect. Nothing is made on a volume
    being collected or reset, whoever's it is. A volume whose maker's host
    never runs again stays kept (`agent volumes` as that principal lists
    it, a reset removes it).

  Slowly: its reason must have held 10 minutes, over two passes at least,
  the time starting again if the reason changes or fails once; a pass with a failed read changes nothing; at most 3 a pass.
  In memory: a restart of the host starts the time again. Each is logged
  with its key and reason before it acts. Without `--collect-volumes` the
  host only reports what it would collect, and why (Ilias on xjqryv5a:
  report only for now).
- **Read only when not busy** (80f2dfbq, B1b): the host compares a
  running sandbox's work (its git status) only after the control plane
  says nothing of its agent's runs (`GET /v1/sandboxes/ID/busy` answers
  `false`), read after the mark and before the status, so that a turn the
  host does not know of (a person's attach, a lost channel) is never read
  half done. `true`, `null` (paused, http mode, or a read that did not
  settle) or a failed read: not compared that pass; `null` is said once
  in the log. Sandboxes are made in relay mode only, the one mode that
  can answer. A 404 for a sandbox a fresh listing still shows running is
  a control plane without that route (abscind before pt6w50dr): the host
  stops, saying so, rather than never compare.
- **By hand** (xjqryv5a), by whoever runs the agent host, with the agent's
  configuration and the control plane's token:
  - `coalesce agent volumes` lists the principal's volumes in the project,
    in use or kept, each with its status: this server's, with the
    collector's own verdict (collectable, and why; or kept, and why; a
    workstream's volume of an existing root said to be the typed
    collector's, which this listing does not judge); made
    before the label under one of its tasks' keys (never collected; a reset
    removes it); another server's (never touched); or unlabelled, of no
    task of ours (its task gone, or another server's from before the label:
    neither collected nor reset; only the control plane's own `DELETE
    /v1/sandboxes/<id>` without `keepVolume` removes it). Read-only: no
    lease taken, nothing changed, the collector's memory included.
  - `coalesce agent reset TASK [--force]` deletes the sandbox of TASK's
    workstream (its root's) with its volumes (`destroy`, reason
    `Reset_by`), forgets the sessions recorded on its tasks
    (`set_session` to none), and says so on the root in a note marked as the
    host's. The agent's session in it is always lost. It holds the
    principal's lease while it acts (renewed), so it is refused while an agent host
    runs (stop it first; no `--force` for this), and a host started
    meanwhile cannot take the lease. Unless `--force`, it is refused when
    the workspace holds what was not pushed, as the sandbox's git endpoint
    shows it (erring towards refusing): uncommitted or untracked files, or
    a local branch whose tip is neither a head pushed for one of the
    workstream's tasks (its typed work at the forge) nor an upstream tip; and when that
    cannot be told (the sandbox not running, no repository, the endpoint
    failing). Stashes are not shown by the endpoint, so not checked. With
    `--force`, the note lists what was lost as the check saw it. Where
    the root has a mark (O14), the reset says itself on it before the
    destroy (`resetting` at the turn read: a turn started since refuses
    the reset, nothing destroyed) and records it after (`collected`: the
    mark clean at the next turn, no occupants, never read as a volume
    lost). Its destroy answered 500 (its container is still there, no
    volume touched) or a `4xx`, `not_collected` gives the mark back as it
    was. Any other answer, or none, and the outcome is not known
    (n2epk78x): the mark stays resetting, and the command says so, and to
    run it again. While a mark is resetting no turn starts, no sandbox is made,
    resumed or recreated there (by a host that took the lease, too), nothing is
    compared, and the prompts held are said once on the task, naming this
    command. A reset left so, or by a stop, is finished by the next one,
    without `--force` and without looking at the workspace again: its loss
    was accepted when it began, and no turn has started since. It destroys
    what is left, or, all found gone, records it, the sessions and the note
    as for any other. It is never given up: a read that fails, or a
    destroy answered 500 or a `4xx` (which says nothing of the first one),
    leaves the mark. A host that finds everything gone before that (its pass,
    SH-0b) ends the reset in the same way: the sessions forgotten first, then
    the mark, then the note. Another
    server's sandbox, or an unlabelled one under a key not ours, is never
    reset; one made before the label under its own task's key is (the only
    way such a sandbox is destroyed), and the next is made with the label.

  Cancelled workstreams' volumes are kept until a reset or the task's
  deletion (Ilias on xjqryv5a).
- **Its log** (a837m2e8): every line the host writes (and the
  sandboxes' reconciler, the control plane client, `agent reset`) goes
  through one sink that escapes and bounds it (Bounds table), so that a
  peer's text (an agent's line, an attach's refusal, the control plane's,
  ACP's, the forge's or git's errors) cannot put escape sequences in the
  terminal of whoever reads it, nor forge a line of the host's own. The
  agent's output is logged line by line, each under the prefix that says
  it is the agent's.
- **Level-triggered:** a pass reads the board (the project's tasks) and the
  control plane (the sandboxes labelled `coalesce.project` = the project and
  `coalesce.principal` = the caller), and acts on the difference.
- **Whose sandboxes** (bcne8w4x): each is also labelled `coalesce.server`
  with the server's identity (§9.2) when it is created. A listed sandbox is
  this server's when it carries its identity; *adoptable* when it carries
  none (made before the label) and its key is one of the server's own
  tasks' (a workstream's, or the caller's visit's); otherwise not this
  server's. Only this server's sandboxes are ever suspended, recreated or
  removed. An adoptable one is used (attached to, seeded, exported from,
  resumed when wanted) and never stopped or removed; another server's is not
  seen at all. A host whose server gives no identity (an older server)
  owns nothing, and stops or removes nothing. A sandbox's volumes carry
  the labels of the sandbox that first made them, for good (abscind labels
  a volume when it creates it, and reuses it as it is): those made before
  the label stay unlabelled even once their sandbox is recreated, and are
  never collected automatically. Keys stay
  `<project>/<task>`: two independent servers do not share task ids, but a
  copy of a data directory does (§9.2). A pass
  runs at startup, after every revision of the project, after every event
  of the control plane's stream (`GET /v1/events`, filtered by those
  labels; used as a wake-up only), and every `--interval` seconds (default
  300): a missed event delays convergence, never loses it.
- **Workstreams:** a workstream is a task assigned to the caller, plus the
  part of its subtree that stays the caller's. One sandbox and one agent
  session serve it.
  - **Its root** is the topmost task, among a task and its ancestors, that
    is the caller's and open, reached through tasks that are the caller's
    and open.
  - **Splitting:** an agent that splits its task into subtasks keeps its
    sandbox.
  - **Leaving:** a subtask given to someone else leaves the workstream.
  - **Its own:** a task of the caller's below someone else's task is a
    workstream of its own.
  - **Where its work is** (twfe5hap, Ilias's choice): a task's work stays
    in the sandbox where it began; the tree decides only for tasks not yet
    worked. Where it began is the task's pin, the typed value's `pin`
    (§3.1; 80f2dfbq, B5a: the field `host.workspace`, the pin until
    then, is read for nothing): written by its owner's host before its
    first turn, by occupancy first (model 1.4): recorded as an occupant
    on one mark, pinned there; otherwise (none, or two or more) the root
    by the rule, the sandbox its session is opened in, its branches in
    other volumes strays there (kx0m7ttm, S2). The host's pass
    also pins an unpinned task of its own recorded on exactly one mark,
    the durable form of its membership. The pin is a compare-and-set
    from the pin as read (`set_pin`'s `expected`): of the two writers,
    the second is stale and follows the pin written. A pinned task's
    turns go to its pin's sandbox only, so its work never moves with the
    tree. If the write fails, no prompt is sent, and what it was given
    waits for the next try. Only the owner's host writes it (O14). It is
    kept when the task leaves done, and by an owner change, which keeps
    where the work is.
  - **Its root, with pins:** climbing from a task through the caller's own
    tasks, the first with a pin gives the pin, as it is, never followed
    (a pinned root may itself pin elsewhere, its own work having begun
    there: both are true); otherwise the topmost reached. So
    a pinned task moved under another root keeps its sandbox, its export
    and its kept volume, and a task created under it follows it. One
    relation (`Workstreams`, built once per pass from that pass's views)
    answers it for the host's rules, its exporter, its collector, and the
    web's Agents page.
  - **A root reassigned under a pinned task** (Ilias's choice): a
    sandbox's key is its root's, with no principal in it, so the root's
    new owner gets no sandbox for it while a task of the former owner's is
    pinned there and not done and exported. Both sides say it once,
    naming who: the new owner's host on the root ("Sandbox in use: … by
    `<owner>`'s task `<id>`, worked there before it moved"); the former
    owner's on its task ("Root reassigned", and "Root reassignment over"
    when it ends; kx0m7ttm's S3: "held" names a held start only)
    and to its sponsor on the project log, as a problem of its own
    (the told mark `sandbox_problem:root-reassigned:<root>`, shown in
    `host.sandbox.problems`), said when it
    appears and again when it ends (the task done, cancelled or given to
    another, or the root back). The new owner's sandbox is made at its
    host's next pass after that, once the former owner's host has let its
    own go; that success clears the `conflict` mark.
  - **One task, two sandboxes** (row 11): a root the host works in (a task
    of its own pinned there) may also be one it visits (it reviews it, or
    owes an answer on it). Each is its own sandbox, under its own key,
    with its own link, its own sessions and its own code (the workstream's
    branches, or the reviewed branch): the host keys every sandbox by its
    purpose and its task, and a session's sandbox by the session's own
    kind, never by what its root is for the host. `host.sandbox` on a task
    speaks of its workstream's sandbox only.
- **Desired state** of a workstream's sandbox:
  - *running* while some member is workable: a ready leaf, `in_progress`
    included, not in review;
  - *suspended* while some member's open question (§5.1) waits on someone
    other than the caller, or, when nothing is workable, while some member
    is `in_review` with its round pushed (*Pull requests*), or its round's
    push waiting from the host's mirror (its typed work waiting for that
    round, t56b6ag3: its work is out of the sandbox),
    even with its session open;
  - *absent* when nothing in it is workable.

  With the agent host, a turn in progress prevents suspension, and an open
  session prevents removal (*Sessions in sandboxes*). And when the project has a
  repository, the typed value decides (80f2dfbq, B2b): an existing
  workstream sandbox of the host's is kept running by its hold (SH-1)
  while its slot's last comparison found something of the host's due
  there (an export, a write, a mark), whatever the workstream would
  otherwise be (absent, suspended, a done root). One that is suspended or
  exited (qvrt4rt7) is started again for it only when there is something to
  read there: a task's export, a comparison of a task not made with its values
  as they are, or a slot written in since it was last read, unless that read
  left only another owner's task unsettled and nothing of it has changed.
  Nor is it started while it could not be read: the project's mirror not
  ready, or its status not read three times since its last turn (a new turn,
  or a restart of the host, tries again).
  Otherwise it stays as it is, for as long as a question waits; a host just
  started leaves a suspended one as it is until it has judged it. And
  a task's work that must be read or exported again from its kept volume
  (the task rows U-2 and W-3: unknown, or waiting with the mirror having
  lost it) has its root's sandbox made again on that volume by the
  sweep, one at a time, though done: the one case where a sandbox is
  created for work that is not a session's. A push waiting in the host's
  mirror holds nothing: its work is out of the sandbox, whose volume is
  kept. Running for this starts no session (sessions start from ready
  tasks and notifications); meanwhile the task's `host.sandbox` reads
  `running`. No `host.export` field (none written since 80f2dfbq's B6a)
  decides any of it.
- **Actions:** a missing sandbox that should run is created
  (`PUT /v1/sandboxes/<project>/<root task>`, idempotent; labels
  `coalesce.task` = the root too; `GIT_AUTHOR_*` and `GIT_COMMITTER_*` set to the caller; the
  `--credential` variables, by default `CLAUDE_CODE_OAUTH_TOKEN` for the
  `claude` agent, supplied by the control plane). Suspending uses the
  control plane's suspend (`POST /v1/sandboxes/ID/suspend?mode=stop`: the
  container stopped, kept with its volumes, surviving restarts; the record
  says `suspended`), and a suspended sandbox wanted again is resumed
  (`POST …/resume`, the same container), not recreated. **Suspended, and
  running** (n2epk78x): a record that says `suspended` with the state
  `running`, `creating` or one not known is read as not suspended, since its
  container runs, or may. A suspend answered 409 with the reason
  `creation_unfinished` can't be done: that sandbox is deleted, its volumes
  kept (a review's or an answer's too). A control plane
  without these endpoints gets the earlier behaviour: suspending deletes
  the sandbox keeping its volumes, which a recreated one reuses. One that
  stopped by itself (`exited`, not `suspended`) while it should run is
  deleted and recreated, with a note on the task saying how it ended
  (its exit status and detail: a crash, a signal, or exit 0; without an exit
  status, its detail only, as its creation may not have finished). At most
  three times within an hour (x8bmhnqy: one rule for every recreate,
  each recorded before its deletion, a budget per cause: a problem or an
  egress, once an hour; ending by itself, three times); past it, it is
  left down until the hour is over, its task's field `failed`, and said
  once (a note and a message to the sponsor). That is said once for as
  long as the loop goes on: a new hour right after one in which it was
  left down is not said again; any other new hour (the one before was
  never left down, or a whole hour went by between them) means it
  recovered, and the next time it is left down is said again. Problems
  follow the same rule, "left down" read as "came back after its
  recreate". Meanwhile a session wanted there waits for a running sandbox.
  `coalesce agent sandboxes`, which keeps no
  record, recreates it each time, without bound. So is a running one
  carrying a problem the host recreates it for (*Problems* below). A
  recreate always keeps the volumes (`?keepVolume=1`), a visit's too, so
  the agent's work and its session state survive. The agent's process is
  a new one: its sessions are resumed only as far as the agent can
  reload them, and a turn in progress is over. Its note goes before its
  deletion, and once for that sandbox and cause, however often the deletion
  must be tried (n2epk78x; a host started again may say it once more). A
  deletion that fails is said once too, for the same recreate
  (`**Sandbox not recreated:**`, the task's field `failed`), whatever was said of
  its starts, and tried again at each pass.
  **A start that fails** (6qbky6sc), a resume's or a create's, is not
  tried again at once: 30 s later, then a minute, then every 5 minutes,
  whatever wakes the reconciler meanwhile. Only a start that the control
  plane tried counts (a `5xx`: the container did not start, or its agent
  was not ready). With no answer, a 504 (what it did is not known:
  n2epk78x), or a resume refused (a `4xx`), the next
  try comes 30 s later and nothing is counted; a create refused as asked
  (a `400`: an unknown image or agent) starts nothing, and has no wait.
  After three failed resumes in a row, a sandbox whose record is `exited`
  is recreated on its volumes, from its image as it is now, with a note
  saying control's last error: one more of the three recreates within the
  hour, then left down, as above. A create that fails then goes on with
  the same count. A sandbox in another state (paused: its processes are
  there), an adoptable one, or any while nothing can be created, is
  resumed again every 5 minutes, said once, its task's field `failed`
  until it runs, or is no longer wanted. The count is in the host's
  memory, by sandbox: it starts again once the sandbox runs, is no longer
  wanted, or is gone (a reset: the new one is made at once). `coalesce
  agent sandboxes` recreates none for its failed resumes: it resumes each
  again after its wait.
  A sandbox that should be absent, or whose task is unknown, is deleted,
  also keeping its volumes: they hold the agent's work until it is pushed
  (not yet). A sandbox being deleted is left alone, and a `409` (a sandbox
  of the key with another spec) is left to a person.
  **Left alone** (rgt4g15b): a sandbox `paused` without being `suspended`
  (paused outside the control plane, or a resume in progress: never
  broken, abscind says) and one in a state the host does not know
  (Podman's `unknown`, or a later one). Recreating is the one action that
  deletes, and such a state is no evidence of a crash. It counts as
  present (no second sandbox for its task), is not running (an attach waits
  for it, an export does not use it, a reset cannot tell what it holds), is
  never recreated nor suspended, and is removed only when its task is
  absent; the host says it once. The one exception: when the principal is
  cut off from the project, every sandbox of its but one being deleted is
  suspended, a state not known included (it may be running the agent).
  **A record the host cannot read** (a field in a form it does not know)
  is skipped, the rest of the listing kept, and said once in its log: one
  sandbox never blinds the host to the others. If its task wants a
  sandbox, the creation finds the one there (control answers that it
  exists), and the host leaves it as it is, saying once on the task that
  its record cannot be read, which is no failed creation; nothing is
  deleted, and no second sandbox made. A record's `exitStatus` is read in
  any form control may give (an exit code, a signal by name or number), as
  an attach's exit frame is.
- **Egress** (an open set: any value but `allowlist` counts as open, so
  one the host does not know is never taken for an allow-list: neither
  confined nor accepted where one is required):
  unless `--allow-open-egress`, every sandbox must have an allow-list
  (abscind's `allowlist`: only the listed hosts, and the model API only
  with the control plane's credential, which never enters the sandbox).
  - The spec says `egress: {"require": "allowlist"}`: the control plane
    creates the sandbox with it, or refuses (`400`, reason
    `egress_not_allowlist`) before creating anything, saying why (e.g. a
    credential it cannot keep out of the sandbox). The task then gets the
    field `refused` and one note with that reason.
  - `GET /v1/info` gives the least any sandbox gets: `hosts` (abscind's
    host-name proxy) is then no reason to create nothing, since each
    sandbox is checked by `require`; another open value is (checked on
    every pass, each task that should have a sandbox refused with one
    note). A control plane without that route (`404`) announces nothing,
    as one without the field: sandboxes are created, each spec requiring
    `allowlist` (g9sbk5yf). Any other failure to read it (a `5xx`, a
    timeout, an unreadable answer) creates nothing on that pass, logged,
    the tasks told nothing; and each outage the host sees (a streak of
    failing passes) is told to its sponsor once, at most once an hour (a
    flapping control plane is told once an hour at most), by a message on
    the project log, with its end ("readable again"). That memory is the
    run's.
  - A sandbox whose record still says something else than `allowlist` is
    deleted at once; a control plane that does not announce its egress is
    learnt from it, and the command creates no more sandboxes until
    restarted.
  - A sandbox of ours wanted running, of any slot (a workstream's, a
    review's or an answer's), live or suspended (judged before it is
    resumed, so never resumed then), whose record is found by the listing with an egress
    the host does not accept (made before the proxy, before a ceiling, or
    under other settings: d1pma4vc) is recreated by the agent host at
    once, on its volumes, with `require: allowlist`, whatever runs on it:
    the agent's process is a new one and a turn in progress is lost, which
    the note on the task says. It is logged with the recreates for
    problems (*Problems*, kind `egress-not-accepted`), outside their bound
    of two a pass. Found so again within the hour after that recreate, it
    is deleted (volumes kept), its task gets `refused` and one note, and
    the host creates no more sandboxes until restarted, as above: never a
    recreate each pass. No recreate of any kind happens while nothing can
    be created (another refusal, or a refused image under
    `--allowed-image`), since the sandbox could not be made again: such a
    sandbox is then only deleted (volumes kept), never used, with one
    note on its task (a turn in progress lost), and made again from the
    current settings once the refusal lifts. A deletion that fails leaves
    it as it is, tried again at the next pass. Another server's
    sandbox is not seen at all. An *adoptable* one (no server label,
    made before it, under one of our keys: *Whose sandboxes* below) is
    the exception: never stopped, recreated or removed by the
    reconciler, it is still resumed when wanted and used (attached to,
    worked in) whatever its egress, `--no-open-egress` included. Its way
    out is `coalesce agent reset TASK`, which destroys it with its
    volumes (after its work is pushed); not using it is y23mgevm. `coalesce agent sandboxes` does not
    act on an egress not accepted (recreating is the host's alone).
  - With `--allow-open-egress`, nothing is required.
- **State on the task:** field `host.sandbox` = `running`, `suspended`,
  `refused`, `conflict`, `failed` or `unreadable`, unset once the sandbox
  is gone. A creation the control plane refuses (e.g. an agent kind or
  image it does not know) sets `failed` and posts one note with its
  reason; the host keeps retrying. `failed` also says a sandbox left
  down after ending by itself more than its budget allows (x8bmhnqy,
  above), until it is recreated. `unreadable` (its record cannot be
  read, above) ends when the listing reads the record again: the field
  then follows its state (`running`, `suspended`, or unset for a state
  the next pass acts on). `running` and `suspended` are the record's: an
  action writes them only from its outcome (a suspend or a deletion the
  control plane refused leaves the field as it was), and every pass
  rewrites them from the listing when they differ, so that a sandbox
  paused or resumed outside the host is shown as it is (1dqpgk8y). A display field (80f2dfbq, B6; Ilias's 2(a)):
  the board's only view of the sandbox's state, since the server never
  talks to the control plane; no host decision reads it, and what was
  said of a state is its told mark (below).

#### Attach

The transport by which the agent host drives the agent of a sandbox
created in relay mode (`"mode": "relay"` in its spec): ACP's JSON-RPC
messages over the control plane's WebSocket
`GET /v1/sandboxes/<id>/attach?epoch=N[&after=S&channel=C]` (bearer
token), one frame per text message. A frame that breaks RFC 6455 (an RSV
bit, a masked frame from the relay, a control frame over 125 bytes or
fragmented, a continuation out of place, a reserved opcode or close code)
ends the connection with a close 1002, a message over its bound (Bounds above)
with 1009, and the attach reconnects as after any drop (va1c7n15).
The control plane's URL is `http` or `https` (TLS, the certificate
checked against the system's CA certificates and the host's name; a host
that is not a name is refused): for its API and for Attach alike. No
other scheme is used, and the token is never sent in clear to an `https`
URL. A channel that ends, even before its first hello, ends the attach,
and an ACP request made after the agent is gone fails at once.

- **Frames from the relay:** `{"hello": {"channel", "lastHostSeq"}}`
  first, then `{"seq", "msg"}` numbered from 1 within the channel (one
  channel per agent process), and `{"exit": {"status"}}` once the agent
  has exited (`{"exitCode": n}`, or `{"signal": "SIGKILL"}`: a signal
  by name; an older relay's number is kept as its text), after which the
  connection closes. And `{"ack": n}` (9kp0ym67; abscind eczscha9): the
  relay has our frames up to `n` and keeps them, so that no later hello
  of the channel names a lower `lastHostSeq`. The host forgets them, as
  it does for a hello. An ack before a connection's hello is ignored,
  silently; one above our highest seq or below what was confirmed is
  ignored, said once a connection (one equal to the last, silently). A
  hello outside what was confirmed and what we sent ends the attach:
  below, those frames are gone from the host; above, the relay would drop
  ours as seen; either way requests among them would wait for ever.
- **Frames to it:** `{"seq", "msg"}` numbered from 1 within the
  attach's epoch, and `{"ack": n}` after each message received (the relay
  may then forget it).
- **Epochs:** each attach takes a higher epoch than any earlier one, this
  host's or an earlier host's: the first of a run is its start time in
  milliseconds, each later one that of its attach, or one more than the
  last when that is higher. A lower one is refused (reported as such:
  attach refused, stale epoch). A higher one takes over from an earlier
  connection, and the relay numbers our frames from 1 again (it drops a
  frame whose seq it has, and the host never leaves a gap in its own).
  JSON-RPC request ids are strings `"<epoch>:<n>"`, with the attach's
  epoch, so that answers to an earlier attach's or host's requests, which
  the relay still delivers, are never taken for the current one's.
- **A later attach of the same run** (a link given up or ended, attached
  again) resumes the agent's channel with `after` and `channel`, like a
  reattach. The host's frames still unconfirmed when a link ends are
  dropped: the requests among them failed for their callers, and must
  not reach the agent later; the agent's requests answered among them are
  sent again by the relay, and answered again. At the attach's first
  hello, another channel (another agent process) is followed from its
  start, and the attach goes on; within an attach, it ends the link (see
  below). One attach of a sandbox is live at a time. Answers to an
  earlier attach's requests are logged as unknown; updates for sessions
  this link has not opened are dropped.
- **Reattaching:** when the connection drops, the host attaches again with
  the same epoch, `after` = the highest seq it received and `channel`; the
  relay then replays only what follows (another channel gets everything).
  A message is delivered once: the relay sends the agent's unanswered
  requests again on every attach, with their seq (even below `after`),
  and those this attach already delivered are dropped (a later attach,
  another client, gets them). The host keeps its own frames until a hello's
  `lastHostSeq` covers them, and sends the rest again, in order, before
  anything new. A frame whose write fails, or takes longer than 60 s (a
  relay that stops reading), drops the connection, and the host attaches
  again (3ezk3hn1). Since a hello comes only on an attach, past 16 MiB of
  frames sent since the last one (Bounds above) the host drops the
  connection and attaches again, to have them confirmed; if that hello
  confirms none of them, the relay keeps nothing it receives, and the
  attach ends. Failures to connect are retried with backoff for two
  minutes; so are connections that drop soon after they open (within ten
  seconds) or whose relay says no hello within thirty, while one that
  lasted is reattached at once. A hello for another channel than the
  link's (the agent process restarted) ends the link: its sessions went
  with the earlier process, and the host starts again with the new one.
- **Ending:** the exit frame ends the channel with the agent's status. A
  refusal before the upgrade with the sandbox's record ends it too: with
  its `exitStatus` when the agent has exited and agentd is gone; as gone,
  its agent with it, for an unknown sandbox; as lost for a stale epoch or a
  sandbox not in relay mode. A new channel within an attach is gone too.

`coalesce agent attach SANDBOX [--control URL] [--control-token-file F] [--prompt TEXT] [--cwd DIR] [--allow]`
checks the transport: it attaches to a relay-mode sandbox (by id or
key), runs one prompt in a new session, prints the agent's reply, and
answers its permission requests (rejecting them unless `--allow`). It
exits with the agent's status if the agent exits. Before anything is
relayed into a work sandbox, it writes its root's `turn` (O14) through
the host-marked client, so as the sandbox's agent principal: it runs
with that principal's configuration (`COALESCE_CONFIG`, or
`--token-file`), and takes no lease (a person attaching beside the host
is what it is for). Refused, nothing is relayed and it exits 1: a
person's token, the volume being collected or reset, or a work volume
with no mark (g028244k's model, A11: left to the host's comparison). A
visit's sandbox writes nothing (A6).

#### Sessions in sandboxes

With `--sandboxes`, the agent host runs each task's session in its own
relay-mode sandbox on the control plane (`--control`, with the options of
`agent sandboxes`), instead of one local agent (`--exec`).

- **Sandboxes:** the host runs the reconciler of *Sandboxes* itself, in
  relay mode, with two exceptions, because it knows its sessions:
  - a sandbox with a session in a turn is not suspended (its agent may be
    waiting for a permission answered on the board);
  - a sandbox with an open session is not removed, so that the last turn
    runs: the handoff asked for when a task is cancelled or reassigned.
    When the session closes, a pass follows.
  - Sessions are matched to their workstream's sandbox: the host attaches
    to the sandbox of the session's workstream root, and sessions in the
    same workstream share its agent.
- **Agents:** a session's agent is its sandbox's, reached over *Attach*:
  - The host attaches when it starts or resumes the session, once the
    sandbox runs, waiting two minutes or more for the reconciler to create
    it (a listing every 2 s, 61 in all).
    It does not wait when the task's sandbox should not run (suspended,
    absent).
  - **Attaching runs in the background,** one at a time per workstream:
    waiting for the sandbox, connecting, initializing, seeding the code.
    Meanwhile that workstream's notifications are held, and the earlier
    run's sessions wait for it. Both are handled again as soon as the
    agent is reachable, and otherwise every 15 seconds, held notifications
    oldest first. Other workstreams' notifications are not held up. No
    session starts in a sandbox before its code is seeded.
  - Each attach's epoch is higher than any earlier one (*Epochs* above).
    JSON-RPC ids are `"<epoch>:<n>"`, with the attach's epoch.
  - The host sends `initialize` on every attach, including to an agent
    that an earlier host already initialized.
  - The task's coalesce tools are registered under `coalesce:<task>`
    before attaching, because the relay replays the agent's unanswered tool
    calls at once.
  - The relay's channel is the idempotency connection of its tool calls
    (§9.2).
  - Coalesce tools are offered only over ACP. A sandbox cannot reach the
    host's HTTP endpoint.
- **When the agent goes** (exit frame, refusal, or the sandbox suspended
  or removed; a link only lost is below): its session ends. Notifications
  for the task that come meanwhile are held, without being acknowledged, and
  handled again every 15 seconds.
  - Once the sandbox runs again, the session resumes, as after a restart
    (*Restarts*): `session/resume` or else `session/load` when the agent
    supports them, otherwise a new session told to read the task's log.
  - A restarted host reattaches with a higher epoch, which takes over from
    the earlier host's connection.
- **A restart of the host in the middle of a turn:** the agent carries on,
  but the new host does not know it, since ACP cannot tell. So the host
  keeps a state file (in `$XDG_STATE_HOME/coalesce/`, one per server,
  principal and project) holding, for each task, the relay's channel, the
  session, and the id of the `session/prompt` in flight. It is named after
  the principal's handle, not its token, so a new token keeps it, with the
  project's mirror beside it (6wfv0g6f). The host reads it only once it
  holds the principal's lease, so two hosts of one principal never share
  it at once. The name it had before (after the token) is renamed once, if
  the host runs with that same token; a token changed at the same upgrade
  leaves the old file and mirror where they are (turns in flight
  forgotten, the mirror cloned again).
  - On the next run, a task whose agent is reached on the same channel
    still holds its session: it is registered as it is, without
    `session/load` or a new session.
  - If its prompt was in flight, nothing is prompted, and the sandbox is
    not suspended, until that turn ends. This holds from the host's start,
    before it has even attached. Otherwise a permission question of that
    turn, waiting on the sponsor, would get the sandbox suspended and the
    agent killed mid-turn.
  - **A permission request the relay sends again** (same JSON-RPC id,
    recorded in the state file when its question was asked) does not get
    a second question. If the question is still open, the host waits for
    the answer there. If it was already answered by one of its choices,
    that answer is used. A new request, with another id, always gets its
    own question, even with the same choices. The end comes as the response to
    the earlier host's prompt, an id of an earlier epoch, which the relay
    delivers to the new host. It also ends if the agent goes, if no
    response will come, or if the agent has not been known to be in a turn
    for 30 minutes (*A restart in a turn*, above).
  - Then the session goes on as after any turn.
  - Another channel means another agent: the recorded turn is over.
- **A link lost in the middle of a turn:** the agent goes when it exits,
  when another is found in its place (a new channel), or when its sandbox is
  not there any more: every turn on its channel is over. A link lost
  otherwise (the two minutes of *Reattaching* over, an attach refused, the
  channel closed by the host, its seed held) says nothing of the agent, which
  may still be in its turn. So the turn is awaited as after a restart, whether
  an earlier run started it (fgrk1yre) or this one (tdqbpbdv).
  - The link is asked for again. The 30 minutes are counted from the loss, or
    from the host's start for an earlier run's turn, and from the last time
    the agent was known to be in a turn since.
  - Its session ends with the link, its transcript saved, but nothing is
    recorded as over: its prompt stays in the state file, what it delivered
    stays out of the inbox, and on the next link the session is registered in
    that turn again. A visit (a review, an answer) is not: none is started on
    its task until that turn is over, then another if it is still owed.
  - Its response acknowledges what the turn delivered. If it ends without
    one, what this run told it is told again: its notifications, feedback, or
    a prompt that delivered neither. So is a prompt sent while the connection
    was down, which never reached the agent: it is found not to have it.
- **Working directory:** `/workspace`, the sandbox's workspace volume,
  where the code is. `--repo` and `--worktrees` do not apply.
- **Problems:** what goes wrong for a sandbox, as the control plane
  reports it (abscind's `problems` on each record: a `key`, its kind and
  subject, stable while it lasts, and a message for a person; an event
  when one appears or disappears). On each reconciliation the host
  compares a workstream sandbox's keys with those it reported, kept as
  told marks `sandbox_problem:<key>` on the workstream's carrier (its
  root if the host's own, else its first open member in task-id order;
  80f2dfbq, B4c-2: posted, then marked; taken back as it clears), so each
  problem is said once, across restarts; at most 15 of the record's (one more is the
  host's own `root-reassigned`), the blocking ones first, and a key a mark
  cannot hold (over 256 bytes, a control character) is logged, not said.
  The field `host.sandbox.problems` (space-separated) shows them, written
  after, and is read for no decision of what was said. The sandbox's
  states said once on entering them (`refused`, `failed`, `unreadable`,
  `conflict`, in `host.sandbox`) are told marks `sandbox:<state>`, taken
  back when the field leaves that state, so said again if it returns.
  **Every problem of a sandbox the host runs is said on one task**
  (fzjz78pg): a work sandbox's on its workstream's carrier, with its marks
  there; a task that carries no more (its root its own again, or itself
  closed or moved) has its marks taken back without a "cleared" note (the
  problem moved, it was not fixed), and the new carrier says it once. A
  visit's (a review or an answer) on the visited task, once per host run
  and round, kept in memory: the host holds no mark on another's task; a
  restart may say a standing one again, and its clearing is not said (the
  visit ends with its round). A sandbox under a workstream's key with
  another spec (`conflict`) is said on the carrier, naming the tasks
  pinned to it when there are, else as a sandbox left to a person (an
  earlier configuration's, or not this host's). One classification decides both
  who is told and what the host does:
  - **Needing a person**, since the work stops until someone acts:
    `not-seeded` (the host's own, in no record, and counted among the
    record's 15, the first of them: its code could not be given for 10
    minutes, so no session can start in it, 53fz0s4n; once said it stands
    until the code is in, a restart or a suspension clearing nothing),
    `proxy-down`, `proxy-detached` (the proxy runs but is not attached to
    the sandbox's network, so the agent reaches no host; control tries again
    every minute), `proxy-dns` (the proxy runs but cannot resolve names:
    this machine is offline, or Podman's DNS does not work; said only once
    it has lasted some four minutes, by the problem's `count`, 5 or more,
    and then it stands until control clears it),
    `egress-policy-unread` (the proxy, from an image older
    than control, cannot read its policy: the image is to be rebuilt),
    `model-credential-rejected`, `model-quota`. A note on the root task,
    and a message on the project log, which reaches the agent's sponsor
    (§6.2). Not a message on the task: from the agent, that would pass
    the turn of an open question back to the sponsor (§5.1). When it
    clears, the same again, saying so.
  - **Recreated by the host**, which fixes it:
    `proxy-token-lost` (control's copy of the proxy token lost in a
    crash), `ca-replaced` (control's CA replaced since the sandbox
    started, so that the agent's calls to its model fail) and
    `egress-policy-invalid` (control's files make no valid
    policy entry), all stopping the work, so recreated at once, also in a
    turn, or in one that waits for a permission (its next call to the
    model would fail); and
    `log-unbounded` (a sandbox made before control bounded its log),
    harmless, so recreated only when the sandbox is idle: no turn running
    and no session open on it. The recreate's note on the task says it,
    with what it costs the agent (above). At most one recreate per
    sandbox and kind within an hour, whatever the record shows in
    between (control re-raises a problem when it next checks, so a cause
    still there would otherwise mean a recreate at every check); the
    record is kept across the host's restarts, in a file beside its
    state file. If the problem comes back within the hour, the sponsor
    is told once (a note and a message on the project log), and it is
    not recreated again before; told once for as long as it keeps coming
    back hour after hour, as for a sandbox ending by itself (above). At most two recreates for problems in a
    pass (a kind may be raised on every sandbox at once), the urgent ones
    first; the rest at the next passes. A deletion that fails is not
    counted as a recreate: the next pass tries again. Only a running
    sandbox, wanted running, is recreated for a problem: a suspended one
    is resumed first, one no longer wanted is deleted as usual. While the
    host creates no sandboxes (an egress it does not accept, *Egress*
    above), an urgent one is said in a note on the root task instead. Only the agent host recreates for
    problems: `coalesce agent sandboxes` keeps no record across its runs,
    so it does not (its `--dry-run` says what the host would do).
  - **Notes only**: `egress-refused` for a host outside the sandbox's
    allow-list, `egress-refused-more` beyond 64 of them,
    `egress-policy-stale` (control could not write the policy, raised on
    every sandbox at once, retried each minute), kinds not known yet. A
    note on the root task, with the control plane's message, and one when
    it clears; nothing when a refused host goes (it expires after an
    hour).

  The control plane keeps problems in memory only: after its restart, a
  problem still there is reported again when it recurs.
- **Code in:** when the project names a repository (§7), the host keeps a
  bare mirror of it in its state directory (`mirrors/`). It fetches the
  mirror with this machine's git environment (its ssh agent, its
  credential helper); the sandbox and the control plane never hold a forge
  credential. The mirror has the repository's branches as they are now, and
  keeps the commits of those deleted or overwritten (`gc.pruneExpire=never`):
  whether a merge had a task's work is told from them (wzfc8sjc).
  - **Seeding:** when the host attaches to a workstream's sandbox, before
    any session starts there, it brings the sandbox's copy of the base
    branch up to date (abscind A3 import). It sends a complete bundle of
    the base branch to a sandbox without a repository, which then starts
    on branch `coalesce/<root task>`: as pushed, if the repository has
    that branch (work taken over from a previous owner, a task reopened, a
    sandbox made again; d9v64j5b), the base branch beside it; else a new
    one from the base branch. The branch is taken as absent only when the
    mirror, fetched just before, lists its refs without it: when that
    cannot be told, the sandbox waits for the next attach. The root's
    branch is checked out only if the root is the caller's; a workstream
    whose root is not (deleted, or another's: twfe5hap) checks out its
    first member's. Beside it, under `upstream/coalesce/<id>` (an import
    only ever updates upstream refs): the other members' pushed branches
    (a pinned task reopened in a sandbox made again finds its work there,
    and the agent protocol says to start from it), and the pushed branches
    of the tasks the members depend on, whatever their owner (the protocol
    says a subtask may start from one), and of the caller's closed tasks of
    that root whose push was refused, by the host or by the repository (their
    agent is told to merge what was pushed). Each is imported when missing and
    brought to the mirror's head when it differs, at each attach, each
    follow (below) and before each prompt (below), so that
    such a ref absent means not pushed, or merged into the base and its
    branch deleted (the agent protocol says to start from the base then),
    or that the sandbox's own branch of that name has it.
    The sandbox is the source of such a branch only as far as it holds what
    was pushed (hwxkwtg1): another owner, or a person by hand, may have
    pushed it further. The mirror compares the two heads, but for a head the
    typed work of a task of ours records at the forge (our own push, from
    there: a change of owner empties it). The sandbox's branch holds the
    pushed head: nothing is brought in. It is behind it, or neither holds the
    other, or the mirror lacks the sandbox's head (commits never exported):
    the pushed branch is brought in under `upstream/`, and the sandbox's own
    is never moved. The root's branch is owed in the same way, if the root is
    ours. A ref once in follows the mirror, whatever the sandbox has, since a
    task that depends on that work starts from it. A branch owed that
    cannot be brought in holds the link: the attach seeds again up to 3
    times, 2 s apart (for any reason that holds it), then the session does
    not start without it, and the next attach tries again. So does a sandbox that
    cannot be given its code (1zqf8d7w): one holds its code when the branch
    its session works on is checked out (a local branch: `coalesce/<task>`,
    `review/<task>`, `answer/<task>`, or the base when there is nothing
    else) and the base is under `upstream/`, a repository alone not being
    it. A step of the seed that fails (an import, the sandbox's git state
    unreadable) holds the link unless the sandbox held its code already;
    then it is handed out as it is, and the failure is logged. A review's
    or an answer's sandbox whose branch went in and whose base did not gets
    the base at its next seed. The mirror's fetch failing (the repository
    down) holds nothing by itself: the sandbox is seeded from the mirror as
    it is, and the failure is logged. Except a sandbox without code whose
    branch (the one it would work on, or read) the board says was pushed at
    a commit the mirror lacks (2yngrpsp): it is held until a fetch answers.
    Started from the base or an older head, its export would be no
    fast-forward of that work. The head is the typed work's, at the forge,
    else the task's last commit link's (`coalesce/<task>@<head>`), which a
    change of owner leaves. So is a sandbox without code while the project's
    tasks cannot be read: they say which branch it starts on. Another
    branch, pushed meanwhile, is absent from the mirror, and so not owed,
    until a fetch brings it (but see each prompt, below). A branch owed
    beside the code that cannot be brought in does not hold the link: the
    session opens, and its prompts are held (below). Otherwise it sends an incremental bundle since the
    sandbox's `upstream/<base>`, or a complete one if the mirror does not
    have that commit.
  - **A link that is held** (53fz0s4n) is tried again, by another attach,
    15 seconds later, then twice as long after each one held in a row, 5
    minutes at most; when the mirror's fetch is what failed, as soon as the
    mirror's own wait (below) is over. The reason is logged each time. A
    sandbox made again (another `createdAt`: its id is the same) does not
    wait, nor does one that was suspended meanwhile. Held for 10 minutes, it
    is a problem of the sandbox, `not-seeded` (*Problems*, above), said on
    the board, and cleared once the code is in. An attach that fails before
    its seed says nothing of the code, and changes neither.
  - **Following:** every 120 seconds each live sandbox is seeded again:
    the mirror fetched for it, its `upstream/<base>` and the branches owed
    to it brought to the mirror's heads. A review's or an answer's sandbox
    follows its `upstream/<base>` too, its checked-out branch left as it
    is (ckp0nwm0). An import only changes
    upstream refs, never the agent's branches or working tree.
  - **While the mirror's fetch fails** (2yngrpsp, Ilias's choice of 5
    minutes), every fetch of it waits, whatever asks for it (a seed, a
    prompt, an export, the pass over the typed values): the mirror is one,
    and a forge that hangs holds it for the whole fetch. 30 seconds after
    the first failure, then twice as long after each one in a row, 5
    minutes at most, counted from the end of the fetch that failed. Until
    then the fetch answers the same error at once, and each caller does
    what it does on a failure. A fetch that succeeds ends it, and so does a
    push the repository took or refused (but only a fetch that succeeds
    says that the mirror is up to date). So after an outage the host may
    take 5 minutes to see the forge again: the prompts and new sandboxes
    held, a collection begun, and the pushes waiting in the mirror (tried
    once a fetch has answered, by their own backoff too) wait that long.
    Each failed fetch is logged once, by the mirror.
  - **Before each prompt** (ckp0nwm0, Ilias's choice "every prompt") of
    a session of the workstream's own work (not a review's or an
    answer's, which are owed no branch), the host reads the sandbox's git
    state and brings in every branch owed that is missing or at another
    head, by the sandbox's own refs (its local branches, the checkout among
    them, compared as above). What is owed is the mirror's; the board
    only decides a fetch first: a member or prerequisite whose work it
    records pushed by a host (`at_forge`) at a head the mirror's branch
    lacks (none, or one not containing it: pushed after the mirror's last
    fetch), or, once a change of owner has emptied that record, whose last
    commit link (`coalesce/<task>@<head>`) names a commit the mirror lacks
    (rtfvdnq5). The host fetches once then. A fetch that answered decides: a
    branch gone from the forge (merged and deleted, or deleted) is not
    owed, and that task's head is not fetched for again in this run of
    the host (a new head is). A fetch that fails or waits (the mirror's
    backoff, above), an import refused, or a git state or the project's
    tasks unreadable holds the prompt: kept unacknowledged,
    prompted again in front of what arrived meanwhile (after 5 seconds,
    then twice as long after each one held in a row, a minute at most),
    and said once on the task (the told mark `start_held:owed`, "Prompt
    held", with why), the mark taken back without a note once the prompt
    goes. The cost of the rule: while the forge cannot be fetched, a
    prompt whose member or prerequisite the board records pushed at a
    head the mirror lacks is held, a merged prerequisite's too right
    after the host starts (nothing remembered yet), until a fetch
    answers. A push by hand, which the board does not record, is owed
    once a fetch (an attach's, a follow's) brings it into the mirror.
    The attach, the follow and this check change a sandbox's code one at
    a time.
  - **What leads a prompt** (rtfvdnq5). A task's first prompt, and the
    first of a session resumed, starts with what became of its earlier work
    (*Earlier work*, below) and, when its sandbox was made again with its
    pushed branch beside the checkout (`upstream/coalesce/<task>` there,
    and no local branch of that name), with where that branch is. When there
    is a local branch, and work pushed on it that it lacks or may lack
    (hwxkwtg1, above), it starts with the commands that take that work in: a
    fast-forward if the branch is behind; else a look at what it lacks, and a
    merge if that lists commits. Work pushed by another in the middle of a
    session is brought in before its next prompt, and said at the next
    resume, or by the refusal of the push. The host
    makes it as the prompt goes, once the branches owed are in, and once
    for a prompt that delivers several things; a prompt tried or told again
    has it made again. What cannot be read for it (the task, the sandbox or
    its git state, or the mirror's fetch, when it is needed) holds the
    prompt as above, with no turn recorded for it, said once on the task
    (`start_held:earlier`): without it, the agent may start again from the
    base. So does a mirror that is not there yet, for a task whose work the
    board says was pushed. A project without a repository has none of this.
- **Code out:** each task's work goes on its own branch,
  `coalesce/<task>`. The agent instructions' sandbox variant says so:
  create a subtask's branch from `upstream/<base>` or from a prerequisite's
  branch, commit before `complete`, and never rewrite completed work.

  What is exported is the host's comparison's decision (80f2dfbq, B2b):
  after each turn, and at each pass, a slot whose mark is dirty is
  compared once no turn runs, and each of the principal's tasks with
  export work there (done, or a round in review) whose typed work
  (§3.1) is not settled at its branch's tip in the sandbox is exported
  at that tip `h`, the mark's turn `n` (a value at the forge, waiting or
  refused at that head is settled; no commits over the base records
  nothing to push; a moved tip, a refusal that named no head, or work
  never recorded, exports). A refusal at a head (the host's or the
  repository's) stays until the branch moves past it; to have the work
  exported again as it is, a person lifts the refusal (`coalesce task
  lift`, O16): the work is then unknown, and the next comparison exports
  what the sandbox holds (Ilias's (a) on 2b03870e, 80f2dfbq B5: lift is
  "export again", no verb of its own; unsetting `host.export` no longer
  makes an export). `host.export` is no longer written (80f2dfbq B6a),
  and was read for no decision since B2b. The mark stays dirty until a comparison finds
  every member settled, so a decision not carried out is made again.
  Each export is fenced (S2, never a head the comparison did not
  decide): one at a time per workstream, each task read again in that
  lock (its typed work changed since the comparison, a stale decision:
  nothing done); busy read false and the branch's tip still `h` just
  before the export, or nothing done; the bundle goes into the mirror
  unpushed, and before any push, the sandbox's tip read just after the
  export must be the bundle's head, that head `h`, or a single commit
  whose only parent is `h` (step 1's `commitDirty` commit, made on the
  sandbox's branch), and the root's mark still at turn `n`, neither
  collecting nor resetting. Every way to prompt an agent writes `turn`
  first and commits happen only in a turn, so with the turn still `n`
  that commit can only be the export's own. Otherwise the mirror's
  pending ref is put back as it was before the export (read first, and
  moved back only if still at the bundle's head; none, removed), so
  that a waiting push keeps the work it names; nothing is recorded, and
  it is logged (a head that is neither, as a finding); the next
  comparison decides.
  Exporting again is safe: a tip already pushed pushes nothing and is
  recorded again, and a rewrite is refused (step 3):
  1. It exports `<upstream base>..coalesce/<task>` (abscind A3), committing
     the tracked files' changes left uncommitted when HEAD is on that
     branch (`commitDirty=tracked`: `git add -u`). The commit message is
     the task's title plus a `Coalesce-Task:` trailer, under the agent's
     identity. New files the agent did not commit are left out: they may
     be scratch files or outputs the project does not ignore, and the
     host cannot tell. Their names, from the sandbox's git state read
     just before (`untracked`, at most 20 shown), are listed in the note
     of step 4, or in the "no work to push" note.
  2. In the mirror, it checks the bundle: at most 256 MiB, refused past it
     before git sees it (the download stops there, the file removed;
     dysr9des); `git bundle verify` (its prerequisites are commits the host
     gave), and its only head must be `refs/heads/coalesce/<task>`.
  3. It fetches the bundle into the mirror, its objects checked as they
     come (`fetch.fsckObjects`: a malformed one is refused), and pushes the
     branch to the repository, neither forced. What holds the agent
     instructions' "never rewrite" is this: a bundle that is not a
     fast-forward of the branch as already pushed (its own work, or a
     previous owner's) is refused, the note saying so, and the pushed work
     is kept: the note names its place under `upstream/`, where it is as of
     the agent's next prompt (hwxkwtg1). Nor of a head the mirror keeps waiting for its push (taken
     into the mirror and recorded waiting, it is exported as far as the
     agent is concerned; 80f2dfbq, F2 of b9f6750's review): then nothing
     moves, the task's typed value stays waiting at that head, which is
     pushed as it is once the repository answers, and the rewrite is said
     once on the task (`**Branch rewritten**`, then the told mark
     `rewritten_under:<head>`; 80f2dfbq, B4c-1), tried again after the
     task's own wait. The mark goes with that head (pushed, or new work on
     top of it exported), and is taken back once the branch is back at it
     (a comparison sees its tip there, the task still waiting there), so
     that a later rewrite under it is said again. A bundle whose head the
     repository has already, under another's push to the branch or in the
     base, is no rewrite (k6k0dx2k): nothing is pushed or moved, and it is
     recorded as pushed, if the fence's checks pass and it contains the waiting
     head, if there is one. One that goes back on the task's own pushed work is
     a rewrite, and refused: it lacks the commit last recorded as pushed (the
     typed value's, or the task's commit link), which the repository still
     has. The commands on the bundle
     (verify, list its heads, the fetch from it) run without the
     operator's global and system git configuration: only those that talk
     to the repository (fetch from it, push) use the operator's git
     environment (ssh agent, credential helper). The base branch's tip a
     sandbox reports, the start of an update's bundle, is used only if it
     is an object id: otherwise the bundle is complete.
  4. It links `coalesce/<task>@<sha>` from the task (`commit`) and records
     the typed work at the forge at that head (the field `host.export` no
     longer written, 80f2dfbq B6a); what was left out, if anything, is
     said then. The note on how to review it ("The work is pushed") is the
     task rows' (F-1, 80f2dfbq B4a): said once per head, at the pass after
     the push.
  5. With a forge (below), it opens the branch's pull request, or finds
     the one already open.

  Other outcomes:
  - the control plane's answer to the export, parsed once into a closed
    type (`Control_plane.Export_answer`, every answer abscind documents
    and `Unknown` for any other; 6v1cmcg2), so that no answer gives work
    up by a default:
    | Answer | What the host does |
    |---|---|
    | 409 `turn_in_progress` | nothing now: after the turn |
    | 409 `not_on_ref` | exported again without committing what is not |
    | 409 `nothing_to_export` | nothing to push, said (below) |
    | 409 `not_running` or `transfer_in_progress`; 504 (`sandbox_timeout` or a gateway's); 502; 404; no answer | tried again at the next turn's end or pass, never refused |
    | 413 (or the bundle past the host's bound); 400 | refused, said: the same sandbox answers it again |
    | 500 (git failing in the sandbox: an `index.lock` left, a disk full) or any other answer | tried again, counted per task in a row; at the third in one run, refused and said, naming the answer. A host restarted in between tries afresh (the count is in memory): nothing is lost while it retries |
  - *nothing to export*: `export = none`, and a note;
  - a refusal: `export = failed`, and a note with the error (**Push
    failed**). A refusal is a decision, ours (the bundle does not
    verify, carries other refs, or is not a fast-forward of what was
    pushed, as a fetch that succeeded says), on git's plain answer only (a non-zero exit: git killed, or
    cut by its ceiling, decided nothing), or the repository's (its status
    line `!` for the branch in `git push --porcelain`: rejected, a hook's
    refusal, someone else's push), which trying again does not change. The
    mirror is fetched after the repository's refusal: if others pushed to the
    branch, the note says so, and where that work is (hwxkwtg1). If the
    task's branch or the base then has the refused commit, it was pushed
    before, its answer lost, and another pushed on top: recorded as pushed,
    at that commit (ch9bsx2z). If that fetch fails, or git can't tell, it is
    not a refusal but a failure that may pass, below;
  - a failure that may pass (t56b6ag3; every other one: the repository
    unreachable, an authentication, the forge's server, git's ceiling or
    stall, a fetch from the bundle, the mirror's own git; or a bundle that
    is not a fast-forward of the branch as the mirror has it, when the
    mirror's last fetch failed, 2yngrpsp: the branch may have been deleted
    or moved at the repository since; the work then stays in the sandbox,
    which is kept until the task's own wait is over after the repository
    is back, and the note past the delay names the repository, not the
    mirror): the typed work
    waits once the mirror keeps the work (under
    `refs/coalesce-pending/coalesce/<task>`, which the mirror's pruning
    fetch leaves alone; deleted only when its push lands,
    its head is in another ref of the mirror (the task's branch, the
    base), or its task is cancelled or gone, by the host's sweep once a
    follow period: never while it may be the last copy of a live task's
    commits, whoever owns the task, xg1zbkm4; a refusal deletes nothing, and
    its note names the commit and whose host's mirror has it, fkdqv3ck. A
    later export moves that ref: if its new head lacks the one left, and
    neither the task's branch nor the base has it, that one is first kept as
    `refs/coalesce-kept/coalesce/<task>/<commit>`, deleted by the same rule,
    or once the pending ref has it), since when it first waited; before it (the
    mirror's own failure), the host keeps since when in memory, and says
    it once a run past the notice's delay (80f2dfbq B6a: the field
    `host.export_pending`, read for no decision since B2b-2a, no longer
    written). Once a run, not once for good, by decision: the work is not
    yet in the mirror, so it has no head to key a told mark on, and a host
    restarted during a long outage on the sandbox's side says it once
    more (coalesce-e8 on 5a6e6a6). What is retried is the task
    rows' decision, on the typed value (§3.1):
    - waiting, the mirror keeping it and the repository not having it,
      the repository answering (W-1):
      pushed again from there alone, no sandbox needed, and recorded as
      exactly that head and round (a task whose branch moved past the
      waiting head meanwhile, a new round say, is exported again by the
      comparison, K-5: into the mirror over the waiting one, its head
      carrying the old one's commits, so one push records the new
      round);
    - waiting, the mirror no longer keeping it (made again, say), the
      repository answering (W-3): exported again at that head
      from its sandbox, made again on its kept volume by the sweep
      (*Sandboxes*) when it has none; at a tip that no longer contains it,
      nothing (lost, by L1, once its volume is gone too);
    - waiting, in neither the mirror nor the repository, its volume gone
      (W-6): refused as lost, said once (R-2: the note **Work lost**; a
      person's lift takes it back);
    - waiting, the repository having it: the push landed with its record
      lost (W-5): recorded, nothing pushed.

    The mirror keeps a head when its ref for that push is at it or
    contains it: a stop between an export's move of the ref and its record
    leaves the ref ahead. The head recorded is then pushed, and the ref
    stays. The repository has a head when the task's branch, the base
    branch or the head its pull request was merged at is that head or
    contains it: someone may have pushed on top of it. A merge that can't
    tell (the pull request not read, or merged at a commit the mirror
    lacks) keeps the work from being called lost, and from nothing else
    (wjpjt1p1).

    Two waits, in memory: the repository's, one for every push (a forge
    down fails them all), grown by a push that could not reach it and
    reset by one that did (pushed, or rejected); and a task's own, grown
    by a failure of its own before the mirror kept its work, which holds
    up no other task. Each is 1 minute, doubled each time, at most 30
    minutes, and starts again at the host's start, which tries at once.
    While the repository is waited for, an export still goes into the
    mirror (`stage=mirror`, not pushed), so its sandbox is not kept for
    it. A push waiting past 20 minutes (W-2) is said once, at the head
    waiting, by a note on the task (git's last error, bounded, or "not
    known" after a restart; what to fix: the repository, the network, the
    credential in the host's git environment; that the host goes on
    trying; how to try at once, restart the host; where the mirror no longer
    keeps the work, that instead, and that it is exported again from its
    sandbox if that still has it, vysgc915), posted before the typed
    value's told mark is added (a crash between them says it twice, never
    not at all), and one message on the project log to the sponsor for
    the outage (remembered in memory: a host restart may say it once
    more). A failure before the mirror kept the work (`stage=sandbox`)
    is said as before, on the field's own told mark. A person gives the
    work up with the give-up operation (§3.1, K-0), not by editing these
    fields. Git runs with `LC_ALL=C`, and the errors notes quote are
    bounded;
  - a turn in progress: tried again after the next turn.

  A refusal is final at its head: the typed value refused at the
  branch's tip is settled, and the work is exported again once the
  branch moves past it (a later turn's commits); a refusal that named no
  head is tried again after each turn. Removing `host.export` no longer
  makes an export (80f2dfbq, B2b: the field is read for no decision).

- **Pull requests** (design: task z3zamx3c). With `--forge-token-file`
  (a GitHub token, the bot account's: read at start, kept in the host's
  memory, never logged nor passed into sandboxes), each push of step 3 is
  followed by its pull request:
  - the repository on GitHub is `--forge-repository OWNER/REPO`, else read
    from the project's repository URL (`https://github.com/o/r(.git)`,
    `git@github.com:o/r(.git)`, `ssh://git@github.com/o/r(.git)`); for
    GitHub Enterprise, `--forge-api https://HOST/api/v3` and that host;
    neither: no pull request, said in the host's log;
  - the branch's open pull request, if any, is the task's; otherwise one
    is opened against the project's branch, titled with the task's title,
    its body the task's description and a link to the task's page;
  - a task's pull request is observed at the forge, never stored
    (80f2dfbq, B3; model 1.1): the newest change of its branch in any
    state (open, merged, closed), at the head its typed value names. It is
    read only for a task waiting or at the forge, and the reads are
    bounded per host run: a merged one once per head (read again only
    after new work is pushed); an open one, a closed one (a person may
    reopen it), or none, again after two minutes, so that a person's merge
    is seen, and once more as soon as the task's branch is first seen gone
    at the forge (a read kept from before that is not taken for its
    outcome, 03c21c6: a merge whose branch the forge deleted must not be
    told as a deletion); a failed read is
    not kept, and is read again next time. At a host's start that is one
    read per such task, a burst under GitHub's rate limit (one paginated
    listing of the repository's pull requests is a later option). What
    the comparison's holds (SH-4), the watch over the branch and the
    lost-work check (L1) take for merged is that observation's merged head,
    it or a commit that contains the work, or the base containing it
    (vysgc915), not the fields `host.pr` and `host.pr_outcome`;
  - when it is found or opened is the task rows' (F-2, 80f2dfbq B3b): a
    task of the principal's at the forge (its typed value) whose branch
    the mirror's fetch shows at the repository, with a forge configured,
    and whose observed pull request is none, or one closed or merged at
    an older head with new work pushed since (as after each push before):
    found, else opened, at the pass after the push. One closed at the
    task's very head is a person's decision, never reopened. Never for a
    branch gone or moved by another (F-4, F-3), nor while the forge's
    branch is not known (the repository away). Once per task and head a
    host run; a failure already said at that head (the told mark
    `pr_failed:<head>`, written after the note: 80f2dfbq, B4b) is logged,
    not said again, and withdraws nothing from review (its round is recorded
    pushed). The change found or opened is kept as the observation, so
    the next pass reads it open. A forge configured whose client cannot be
    made: no pull request, said, and a submitted round withdrawn, at the
    push;
  - the task's field `host.pr` is set to its URL, and a note says it was
    opened; a failure is said in a note (`**Pull request failed**`), with
    the forge's reason; rate limits are waited out (twice, up to 120 s);
  - the client (`coalesce.forge`: a forge-neutral interface, GitHub its
    first implementation) speaks HTTPS in process (tls-eio, the system's
    CA certificates); merging is squashing, only the head that was
    reviewed.

- **Reviewers** (7hdvh66n): a project setting, `reviewers` in
  `coalesce.toml` (handles of the project's members or admins), set by its
  admins with `PATCH /api/v1/projects/P` `{"reviewers": [...]}`, `coalesce
  project set --reviewers H1,H2|--no-reviewers`, or the web Settings page.
  They are asked to review every pull request (below).
- **In review** (a8x8dbhw, d5dp01pc). A task with reviewers goes to
  `in_review` on its agent's `complete` (*Review*, §3.2). After the turn,
  the host exports and pushes its work as above, once per round (its typed
  value, at the forge for that round, records the round pushed; the field
  `host.export_round`, read for nothing since 80f2dfbq's B3c, is no longer
  written since B6a), and opens or finds its pull request. A failure is said in a note; the host then withdraws the task
  from review (O5) and tells its agent. While a workstream's member is in
  review, pushed, and no turn runs, its sandbox is suspended (*Desired
  state*), its session kept. Once every reviewer approves, the task waits
  for its merge (5znzzjq8). A task without reviewers completes, and its
  work is pushed once, as before.

- **Reviews** (7hdvh66n). Asking a round's reviewers, and agent
  reviewers' work:
  - When a round's pull request is opened or updated, the host asks, on
    GitHub, the task's human reviewers who have a GitHub login (§9.2).
    Agents give their verdicts in coalesce.
  - An agent's host runs a **review sandbox** for each task it owes a
    verdict on (in review, the agent one of its reviewers, not its owner,
    with no verdict this round): key
    `<project>/<task>/review/<agent>/<round>`, label `coalesce.review` = the
    task. One per round (s1f4mb1t): a sandbox or a volume left from an
    earlier one (the host down since, its deletion failed) is never this
    one's, which is made beside it; the earlier one goes, with its volumes,
    once no session of its own is open and no turn left running on the task
    is awaited. So does one made before the key had the round. An agent's
    tool calls are answered by the tools registered for its own sandbox, so
    an earlier round's agent, still running, gives no verdict on this one. It is seeded with the task's branch
    (`coalesce/<task>`, from the repository) checked out as
    `review/<task>`, and the base branch beside it. The branch gone from
    the repository (merged by hand and deleted, say: vqb3pgz0), it is the
    commit the round was pushed at, if the mirror has it, its fetch answered
    or not; else, once a fetch answered, the base alone, where a squash merge
    has the work. The prompt says how to find the work in both cases, and
    never to approve code it could not read. Once the verdict is
    given (or the task leaves review), it is removed with its volumes.
  - **When** (e576j2md): once the round's work is pushed (the owner's
    typed value at the forge for that round, the only signal for an
    agent's round; since 80f2dfbq's B3c, not `host.export_round`), or its
    push is waiting in the mirror for that round; or at once when no host will push it: the owner is a
    person, or the project has no repository (read from the server by
    the reconciler each pass; until known, a push is expected). Such a
    review is seeded with `coalesce/<task>` if someone pushed it by hand,
    else with the base branch only, and its prompt says which: without
    code, the task, its log, artifacts and links are what it reviews, and
    it never approves code it could not read (if the task is about code
    and neither a branch nor a link gives it, it requests changes saying
    where the code should be).
  - **A push expected and not made** (an agent's round, in a project with
    a repository; Ilias on e576j2md: tell and wait): no review starts. Once
    30 minutes have passed since the reviewer's host first saw the verdict
    owed (a host started later waits its own 30 minutes), the host says so
    on the task, once a round: a message marked as its host's, beginning
    `**Waiting for the push** (round N)`, to the owner's sponsor (who can
    restart the owner's host, or withdraw and resubmit), or to the owner
    without one, about its reviewers (not one of them). Its told mark
    `push_awaited:<round>` (a reviewer's host may write it; 80f2dfbq,
    B4c-1, which replaced a search of the log for that message) keeps it
    from being said again, by another reviewer's host or after a restart
    either; two reviewers' hosts may both say it before either marks. The review starts when the push arrives, however late.
  - Its **review session** (on `review_requested`, or as soon as the
    sandbox runs) is told what to review and how (the task's acceptance
    criteria, the diff against the base branch; not to change the code),
    with only the read tools, `post` and `review` (nothing that changes
    the task). Reviews need sandboxes: a host without them says so on the
    task, in a note marked as its host's, once a round (the visits'
    give-up and its bound), and is asked again the next round. Its session is not recorded
    on the task, which is someone else's, nor is the sandbox's state. It
    closes once the verdict is given. It is of one round (4dpmaecz): its
    verdict is sent with the round it was started for, so one that comes
    after another round was submitted is refused; and a turn that ends then
    ends the session, counting no turn of the new round, whose review starts
    by itself. A turn left running, by an earlier run or on an earlier link,
    has its sandbox's round; attaching to a later round's ends it. If a turn ends without it, the
    session is prompted once more; if the next turn ends without it too,
    the host ends the session and says so on the task in a note, and the
    agent is not asked again until the next round. The note is said once a
    round (the told mark `visit_given_up:<round>`, after it; 80f2dfbq,
    B4c-1), across the host's restarts.
  - The agent's verdict, given with `review`, is also posted on the task's
    pull request as a comment by the bot account. GitHub refuses approvals
    from a pull request's author, which the bot is; and the author's host
    does not mirror the bot's own comments back.
  - A task's owner gives no verdict on its own task (O13).

- **Questions on others' tasks** (7rda5b1p). A question can wait on an
  agent on a task that is not its own (someone mentions it, or asks it):
  - **Who answers.** Whoever has the context: a session of the agent on
    the task or on a task above it is told, as any notification; else an
    earlier run's session that owns it (a task of its own, open, at or
    above it, with a session recorded) is resumed with it. Only otherwise
    does the agent owe the answer itself: the task not its own (done or
    cancelled too, §5.1), not one it reviews (that review covers it; before
    the round is pushed, an answer visit may come first), its question
    waiting on the agent, and no recorded session of its own above it.
  - **On its own done task,** nothing starts: a question put to the agent
    there waits until someone closes it, and the reply to one it asked
    there resumes no session, unless a task of its own above it is open
    with a session recorded. The `ask` tool says so when the task is done.
    A turn still running there is told, and gets its permissions' answers.
  - **An answer session**, on such a notification or from the host's
    follow loop (which also catches a question that outlived a review):
    told the task, who asked, and the question, quoted as data and not as
    instructions; with only the read tools and `post` (not `review`, nor
    anything that changes the task). Not recorded on the task. It ends
    once the question no longer waits on the agent. Bounded like a review:
    a turn that ends with the question still waiting on it gets one more
    prompt; after the next, the host turns the question back to its asker
    by a message from the agent saying, first, that it is the host
    speaking. A question gets at most three answer sessions; then it is
    turned back the same way. A message from one of those asked passes the
    turn back: the asker is told, and it no longer waits on the agent. A
    turn whose prompt failed (the agent answered an error, or went) is not
    counted as the agent's: the visit ends and is started again, and the
    three-session caps count such failures: a question's three answer
    sessions, and a review's three sessions a round (hyvyfy85), after
    which the round's review is given up with its note, as after two turns
    without a verdict. What the host posts about one thing owed
    (turning a question back, a review's note) is bounded by the host
    itself: three posts at most, whatever the server does with the turn.
  - **Its sandbox** (an answer sandbox), like a review's: key
    `<project>/<task>/answer/<agent>`, label `coalesce.answer` = the task;
    seeded with the task's branch (`coalesce/<task>`) if it was pushed,
    else the base branch, checked out as `answer/<task>`; kept while the
    question waits on the agent (or a turn runs there), then removed with
    its volumes. A visit the host gave up (a review, an answer) has no
    sandbox until something new is owed there.
  - **One visit sandbox per task at a time.** A task's review sandbox and
    its answer sandbox are distinct, and one never stands in for the
    other: a review is not started while the task's answer sandbox is
    there, nor an answer while its review sandbox is. Once the other
    kind's session ends, its sandbox goes, and the wanted one is made and
    seeded for what it is (asked before the round is pushed, then pushed:
    the answer visit, then the review).
  - **When others are asked too** (the question mentions others, or went
    to a project's admins), turning it back would take it from them: the
    host posts a note instead, saying the agent cannot answer, and the
    question stays waiting on the others (and on the agent, as the board
    shows). Said once: the host does not post about it again. The asker
    is not notified (a note notifies no one): if every other one asked
    gives up too, the question waits for ever (declining a question,
    syf7kp3y, would end that).
  - **Without sandboxes**, the host does not answer in someone's
    checkout (its local agent has a shell there): notified, it turns the
    question back at once, by such a message.
  - The counts (turns, sessions, what was given up) are the host's, in
    memory: a restart gives a fresh allowance.

- **Merging** (5znzzjq8). Only a pull request whose branch is the task's
  own (`coalesce/<task>`) is acted on, and merged only at the head this
  host pushed (its typed work at the forge for the round, 80f2dfbq B3c):
  otherwise a note says why, once.
- **The host's fields** (`host.pr`, `host.workspace`, `host.sandbox`,
  `host.sandbox.problems`) are its state between runs, under the
  reserved prefix `host.`. Since 80f2dfbq's move the typed value (§3.1)
  holds the host's state, and of these only `host.pr` (the merge gate,
  §3.2), `host.sandbox` and `host.sandbox.problems` (shown to people,
  read for no decision but their own display) are still written. The
  fields of before (`host.export`, `host.export_round`,
  `host.export_pending`, `host.pr_outcome`, `host.earlier_work`,
  `host.acp.session`) are written by no host and read by nothing: four
  tasks of the sandbox project keep `host.acp.session`, inert (Ilias's
  (b) on a69ea220). All of them:
  - only the task's owner writes them (the host acts as it), by PATCH or at
    creation; others get `not_owner`;
  - they are dropped whenever the owner changes (assign, steal,
    reassignment on leaving), and a task in review is then withdrawn from
    review in the same operation (its verdicts and force cleared): the new
    owner submits again, its host records its own push and pull request;
  - the export state, `host.pr` alone since 80f2dfbq's B6 (the merge
    gate), true of the work as it was when done, is dropped whenever a
    task's effective status was done before an operation and is not
    after it, whatever the operation (22he4gt9): a reopen (O8), a reopen
    below it, a new child (O1), a move in or out (O3), a deletion (O10).
    Kept, a merged pull request's merge would close the reopened task
    again. What was told of earlier work is the told mark
    `earlier_work`, kept across a reopen. The sandbox's own state
    (`host.sandbox`, `host.sandbox.problems`, `host.workspace`) stays. The host's next push finds the branch's open
    pull request, or opens one. The other ways a task moves:

    | From | To | The host's fields |
    |---|---|---|
    | done | not done (any operation) | `host.pr` dropped |
    | any | another owner | all dropped |
    | in review | in progress (changes requested, withdrawn) | kept: the round says what was pushed (the typed work's round), and a resubmission starts a new round, pushed again |
    | cancelled | any | only by `revert` (§8.5), validated as a push |
    | under one root | under another (O3) | kept: the work stays in the old root's sandbox (a gap: twfe5hap) |

  - a push may not change them, nor create a task with any (§8.4);
  - the JSON shows them apart from the user's fields, as `host`, keys
    without the prefix; the web form shows them read-only and the CLI
    refuses them;
  - the agent's `edit` tool refuses them (and their names before the
    prefix);
  - the names before the prefix (`pr`, `export`, …) were renamed once in
    the live stores at the upgrade (2026-11-23); an agent writes them only
    with its host's mark, as the `host.` fields (§5.1: the server refuses
    them otherwise), and its edit tool refuses them (for sessions that
    learned them before).

  The merging, on each look at a pull request:
  - **open, its task in review with every reviewer approving:** the host
    squash-merges it (one commit on the base branch, titled with the
    task's title and id, its message naming the task and the pull request;
    only the head that was reviewed: GitHub refuses it if the branch moved),
    completes the task (O7 from `in_review`, approved), deletes the branch,
    and says so in a note. Not mergeable (a conflict): a note, the task
    withdrawn from review, and its agent prompted to merge the base branch
    into its own (new commits, never a rewrite) and submit again;
  - **open, approved, its head not the one pushed for review:** a note,
    the task withdrawn from review, and its agent told to check its branch
    and submit again (marked once per round, `pr_outcome:<head>:moved`);
  - **merged by hand** on GitHub: once every reviewer approved, the task is
    completed; before, a note says it is done once they do;
  - **closed without merging:** the task is given back (`todo`, still its
    agent's), and its agent's question asks its sponsor what to do (cancel
    it, redo it differently, reopen the pull request).

  What was said is the told mark `pr_outcome:<head>:<kind>` (80f2dfbq,
  B4b), at the head the host pushed (the follower acts only on a task at
  the forge), written after the note, so a stop between says it twice,
  never not at all; the note (or the sponsor's question) is posted before
  the task is withdrawn or given back, since the follower does not come
  back to a task out of review (coalesce-e8 on cf47207); and the mark is
  written only once the task is withdrawn or given back (by the host, or
  meanwhile by someone else): a change that fails is logged, unmarked, so
  the next follow posts again and tries again (coalesce-e8 on 81c6d33). The kind is one
  of the four; any other word is refused. `merged` and `closed` are said once per head; `moved`
  and `conflict` once per round pushed, taken back when a resubmission
  records another round (the follower acts on them only once the work
  records the task's current round, so the take-back comes first). The
  field `host.pr_outcome` is no longer read nor written. The outcome
  itself is the observed pull request's, and the head merged is the typed
  value's at the forge for the round (80f2dfbq B3c).
  Every reviewer approving is the agreement: a human reviewer's approval is
  needed like anyone's.
- **Earlier work** (76bc52rg). The pull request is recorded twice: the
  field `host.pr`, and a `pr` link on the task, which a reopen keeps. A
  task of the host's principal, not done, whose last `commit` link to its
  own branch (`coalesce/<task>@<head>`, the export's) names a head, while
  the mirror says the branch is gone from the repository, had its
  earlier work pushed, then merged (squashed, as the host merges) or
  dropped; its sandbox may still hold the old commits. Only a mirror that
  can tell is believed: one that has that commit (it saw the push), or one
  fetched for this (rtfvdnq5); if that fetch fails, the prompt is held.
  Before the first prompt of the task's next session (a start or a
  resume), the host tells its agent which, from the forge's answer about
  the task's last `pr` link:
  - **merged:** start new work from the current base, and do not propose
    again what was merged; the branch may be rewritten, being no longer
    pushed;
  - **closed without merging:** that work now exists only in the sandbox:
    keep it, and continue on it;
  - **unknown** (no forge, no answer, or one not believed): it may have
    been squash-merged or dropped: compare the branch with the base, and
    start from the base only if it holds the changes. Without a believed
    answer, a base holding the earlier head (a merge commit) says merged.

  Links are the task's, which its agent may edit: the forge's answer is
  believed only when its pull request's branch is `coalesce/<task>` and
  its head is the earlier head (a short one, from before, as a prefix) or
  contains it in the mirror; otherwise the case is unknown, never merged.
  A head not in the mirror is unknown too.
  The told mark `earlier_work:<head>` (the full name the mirror gives the
  link's short head; 80f2dfbq, B4b) keeps the head told, set once the
  agent has taken the prompt (k55p5xwm): at the first update of its own work
  in that turn, or at its response, and before the steps after the turn. An
  agent that goes before that, or answers with an error, was not told: its
  session is told at the next resume. So is one whose host stopped before
  that: the turn carries on unmarked, the message may be said twice, and a
  pull request opened from that turn does not name the earlier work
  (accepted). A session never prompted is told as a new one (e9qa1d9t). A
  new session (a start, or a resume whose session was lost) is told
  whatever the mark says; a resumed session with its history is not told
  that head again. A head the mirror lacks is not marked, and is told
  again at the next start. The field `host.earlier_work` is no longer
  read nor written. The next pull request's
  body names that earlier work, with its pull request only when believed.
  A last link whose head is no commit's hex name is no earlier work:
  nothing is told nor marked, and its text never reaches the agent. The
  mirror is as of its last fetch (an attach's seeding, an export, the base
  branch's following of a live sandbox, every `follow` seconds): a branch
  deleted since is still seen, so nothing is told at that resume, and it
  is at the next start. Only a host with sandboxes tells this: a local
  host's work stays in worktrees of its principal's repository, committed
  and linked, never pushed, so no branch of it goes from a forge.
- **What is said, once** (80f2dfbq, B4a). Each notice the typed rules
  decide is posted on its task, then recorded as a told mark (§3.1), so a
  stop between the two says it twice, never not at all; one whose
  condition ends is taken back, and said again if it returns (a
  comparison's take-back that fails leaves its slot dirty, not marked
  compared, so the next pass takes it back: 80f2dfbq, B4c-2):
  - the work pushed (F-1), once per head;
  - the forge's branch moved by another (F-3), or gone (F-4). F-4 is
    decided on the pull request read after the branch was seen gone:
    closed, none, or merged without the work, told as deleted, its work
    not merged; merged at a commit the mirror lacks (pushed on top and
    squash-merged between two fetches, say), told as gone, with no claim
    about the work, that its volume, if any, is kept, and that `coalesce
    agent reset` lets it go (vysgc915), also where the host already said it
    merged by hand; still open, not known, or merged at
    a head not read, nothing yet; with no forge
    configured, told as gone, with no claim about a merge (03c21c6,
    coalesce-e8's point 1). The watch ends once the work is merged, at
    the head pushed or with others' commits on top (vysgc915), or F-4 said
    (Ilias's answer 1 to d6aeafe2): a later
    move or deletion of a merged task's branch is not said, nor a later
    push to one said gone. Merged, a review round submitted since the push
    is still recorded (F-5), so that its review may start. F-3 said does not end it, also once the agent
    has taken the other's head in and the work is recorded there
    (71mfyedm);
  - a push waiting past 20 minutes (W-2), the work lost (R-2);
  - a workstream's volume gone outside the host (SH-3), on its root;
  - another owner's work unsettled in this sandbox; a stray in this
    sandbox's volume, on its root (kx0m7ttm, S2: a branch of a task
    pinned elsewhere, or unpinned and in another volume too, with commits
    of its own: judged by no rule here, the volume kept, not the sandbox
    running, but an unpinned task's, which keeps its slot read each pass; it names the two ends, a deletion of the branch through
    `coalesce agent attach` or `coalesce agent reset` of the root); a
    member's judgement held while a markless volume may hold its work.

- **Feedback** (437pj1ya). Every `follow` seconds (120), the host looks
  at the pull request (the newest change of its branch, observed: 80f2dfbq
  B3c, not the field `host.pr`) of each of its principal's tasks
  `in_review` or `in_progress` at the forge (its typed value): its reviews (with their line
  comments), line comments outside reviews, and comments, oldest first
  (conditional requests: an unchanged answer costs no rate limit).
  - Each new one is mirrored on the task as a note (`**Review** by LOGIN:
    VERDICT`, its body and line comments as `path:line`; `**Comment** by
    LOGIN`), ending with the forge's id in an HTML comment: the task's log
    is the record of what was seen, across restarts. The forge account the
    host uses is not mirrored (its own comments).
  - A review asking for changes or commenting, or a comment, makes the task
    the agent's to work on again (withdrawn from review if it was: its
    sandbox resumes) and reaches its session as a prompt (the feedback,
    then: commit the fixes, call `complete`). Without a live session, the
    prompt waits and the session is reopened as soon as its sandbox runs.
  - Approvals and dismissals are mirrored only. Merging, and a pull request
    closed without merging, come with 5znzzjq8; asking reviews again after
    fixes, with the reviewers (7hdvh66n).

  Following reviews and merging come with the rest of task 5k2s6f31.
- **Not yet:** telling the agent that upstream moved.

### 10.5 MCP toolset

Agents act on coalesce through Model Context Protocol tools. The agent host
serves them to each session (§10.4), so the agent holds no coalesce
credential (design: task 86m0ak55, artifact `design.md`). The library
`coalesce.mcp` provides the protocol, independent of the transport, and the
toolset over the typed client. The toolset's server instructions (MCP's
`instructions`, in `initialize` and `server/discover`) tell the client's
model what the tools act on and that a task mentioned to a person, other
than on the board, is a markdown link to its web page,
`<server>/#/p/<project>/tasks/<id>` (§10.2): a bare id cannot be
clicked. Tool results give tasks as such links. It serves two eras of MCP:

- **Legacy** (2025-06-18, 2025-03-26, 2024-11-05): an `initialize`
  handshake, then `ping`, `tools/list` and `tools/call`.
- **Modern** (2026-07-28, stateless): no handshake. Every request carries
  `_meta` with `io.modelcontextprotocol/protocolVersion` and
  `io.modelcontextprotocol/clientCapabilities`. A missing field gets
  `-32602`; another version gets `-32022` with `data.supported`.
  `server/discover` reports the supported versions, the `tools` capability
  and the server's identity. Every result carries `resultType: "complete"`
  and `_meta.io.modelcontextprotocol/serverInfo`. `tools/list` and
  `server/discover` carry `ttlMs` and `cacheScope: "private"`, since the
  tools depend on the caller's scope.

In both, a message that is neither a request nor a notification (not an
object; an `id` other than a string, a number or null; an object with
neither a `method` nor a `result` or `error`) is answered `-32600`, its id
null when it has no valid one, and so is an empty batch (one error, not a
list); a batch's elements are answered each on its own. A client's response
(a `result` or `error`, no `method`) is ignored: the server sends no
requests. `"jsonrpc"` is not checked (c3cq15ma).

Which era a transport serves:

- **stdio** (one message per line) serves both, chosen per request: a
  request with the modern `_meta` is served statelessly. Serially: one
  message at a time, each answered before the next line is read, so a long
  tool call delays the next request (concurrency is HTTP's, each POST on
  its own). A line over 64 MiB (Bounds, §10.4) is answered `-32700`, id
  null, and skipped without being held whole; serving goes on.
- **HTTP** (a POSTed message answered in the body) serves legacy only. The
  modern HTTP binding's required headers are not implemented.
- **MCP over ACP** (§10.4) serves modern only.

- **Scope:** a toolset has a scope task, the session's task. Tools default
  to it. Writes to tasks outside its subtree (the task and its
  descendants) are refused as tool errors; reads are allowed in the whole
  project. Without a scope, the whole project is allowed.
- **Tools:**

  | Tool | Arguments | Does |
  |---|---|---|
  | `context` | `task?` | the context bundle (§5.3) as markdown, artifacts inlined |
  | `post` | `kind` (note, decision, message, handoff), `body`, `task?` | appends an entry |
  | `ask` | `body`, `choices?`, `mention?`, `task?` | posts a `question` (§5.1); the result names whom it waits on and tells the agent to end its turn: it is resumed on `replied` (still open) and `closed` (decided), and closes the question itself with `resolve` once settled. On a done or cancelled task the result says that the agent may not be resumed (§10.4, Questions on others' tasks), and to ask on an open task if it needs the reply |
  | `resolve` | `body`, `task?` | closes the task's open question (§5.1) with a `decision` saying what was settled |
  | `create_subtask` | `title`, `description`, `acceptance?`, `depends_on?`, `parent?` | creates a task owned by the caller |
  | `claim` | `task?` | takes the task and starts it (O5b claim: it becomes the caller's, in progress), in the toolset's scope; a task with subtasks, which has no status of its own, is taken (O6) instead, the answer saying to claim a subtask |
  | `create_task` | `title`, `description`, `acceptance?`, `depends_on?`, `parent?` | creates a task owned by the caller: at the project's root without `parent`, which only a toolset with no task of its own allows (`coalesce mcp` without `--task`); with one, only in its subtree |
  | `complete` | `task?`, `force?`, `reason?` | O7: with reviewers, submits it for review (§3.2) |
  | `review` | `task`, `verdict` (approve, request_changes), `body?` | O13, on any task the caller reviews (not confined to the scope). In a review's session, the host sends its round with a verdict on its own task (§10.4, Reviews) |
  | `edit` | `task?`, `title?`, `description?`, `acceptance?`, `priority?`, `labels?`, `due?`, `links?` (`REL:TARGET`), `set_fields?` (`KEY=VALUE`), `unset_fields?`, `watchers?` | O2 |
  | `move` | `task`, `parent` | O3, both in the toolset's scope; not the scope task itself |
  | `release` | `task?` | O5c: gives the task back (todo) |
  | `cancel` | `task`, `reason` | O9, below the scope task (not the scope task itself: release or complete it) |
  | `add_dependency` | `dependent`, `prerequisite` | O4; the prerequisite may be anywhere |
  | `remove_dependency` | `dependent`, `prerequisite` | O4 (dep_rm); the dependent in the toolset's scope |
  | `put_artifact` | `path`, `content` (text, at most 1 MiB), `task?` | creates or replaces an artifact (§5.2) |
  | `get_artifact` | `path`, `task?` | reads an artifact, anywhere in the project (text only) |
  | `list_artifacts` | `task?` | the task's artifacts |
  | `list` | `under?`, `status?` | the tasks below the scope (or `under`) |
  | `remove_artifact` | `path`, `task?` | O12 rm |
  | `project_log` | `limit?` | the project's own entries, latest first |
  | `post_to_project` | `kind` (note, decision, message), `body` | O11 on the project |

  The toolset is built from a record over every operation of the API
  (`Coalesce_api.Operations`): each operation is offered by tools, covered
  by another entry (`Via`), or withheld with its reason in the code
  (assigning to others, reopening, deleting tasks, the registry, members,
  profiles, tokens, project settings: human operations; whoami, the inbox,
  ready tasks and presence: the host's business). A new operation fails to
  compile until the toolset addresses it; the CLI and the web UI are built
  the same way (task 24k5vpe0): the CLI's command groups come from its
  record (`coalesce operations` prints it), and the web UI's record gives,
  for each operation, where it is and a scenario its tests replay (the page,
  the clicks, the request that must go out). `docs/operations.md`, the
  table of all three, is generated from the records and checked by the
  tests.

  Tasks are named by id or unique prefix. API errors are returned as tool
  errors (`isError`) with the error's message.
- **Events:** the toolset reports `ask`, `complete` and `review` (the
  verdict and its body) to its user (the
  agent host), which reacts without waiting for notifications.
- **Standalone:** `coalesce mcp [--task T]` serves the toolset over stdio
  with the caller's own credentials, scoped to `T` when given, for agents
  run outside an agent host (e.g. as a stdio MCP server in Claude Code's
  configuration). Unlike in a host, the agent then has the caller's
  rights, with the scope as its only limit.

## 11. Out of scope for v1
- Interactive human TUI
- Threaded or nested discussions
- OIDC/SSO
- Webhooks and e-mail notifications
- Cross-project dependencies
- Ordering between siblings
- Typed per-project custom schemas (the free key-value `fields` cover this for now)
- Git LFS
- Time tracking
- Dependency-graph visualization (a candidate for v1.1)

---

## 12. Implementation architecture

### 12.1 Constraint: the code runs in JavaScript
The web UI is written in OCaml and compiled to JavaScript with js_of_ocaml
(wasm_of_ocaml possible later). The model code must be **the same code** on the
server and in the browser, so the UI computes effective status, readiness and
validation exactly like the server does.

### 12.2 Libraries
| Library | Contents | IO / effects | Targets |
|---|---|---|---|
| `coalesce.core` | Task model, effective status, readiness, constraint graph, invariants, event diffing (§3, §6.1) | none: pure | native + JS |
| `coalesce.api` | JSON API types and codecs, SSE framing (§9.2) | none: pure | native + JS |
| `coalesce.format` | TOML store format (§7): parsing and canonical printing | none: pure | native + JS |
| `coalesce.store` | Git object/ref access, index cache | Eio | native |
| `coalesce.server` | HTTP API, auth (argon2id password hashes through the system libargon2), web sessions, data directory (§9.3), notifications, SSE; serves the web UI, embedded at build time | Eio, libargon2 | native |
| `coalesce.client` | Typed HTTP client for the API, over cohttp-eio (the CLI, the agent host, the tests). The web UI has its own transport over `fetch()` (`web/transport.ml`), sharing the API's types and codecs | Eio | native |
| `coalesce.request` | The shared request layer of the host's clients (the coalesce client, the control plane's, GitHub's): `Deadline`, deadlines on waits for a peer (pgp27de4) and the bounds of §10.4 | Eio | native |
| `coalesce.mcp` | MCP server and the coalesce toolset (§10.5), its per-session limits | Eio | native |
| `coalesce.fsutil` | Small helpers on the file system, one copy for the server, the CLI and the agent host: `Dirs`, directories made with their missing parents, each 0700, and why one can't be (5bmqx0tx) | Unix | native |
| `coalesce.forge` | The forge interface for the agent host (pull requests on GitHub): HTTPS in process through tls-eio | Eio, TLS | native |
| `coalesce.agent` | The agent host (§10.4): sessions locally or in sandboxes, attach, code, exports, the forge loop | Eio, processes | native |
| `bin/coalesce` | CLI and `serve` | Eio | native |
| `web/` | Web UI | ocaml-vdom and its `Js_browser` bindings | JS |

Rule: **nothing under `core`, `format` or `api` depends on Eio, Unix or any IO
library.** This is enforced by `test/js`, which links them into a js_of_ocaml
executable and runs it under node as part of `dune test`.

### 12.3 Choices *(non-normative)*
- OCaml 5, Eio on the server side.
- HTTP server: cohttp-eio. The alternatives are piaf and Dream; Dream is Lwt-based, which would mean bridging with lwt_eio.
- CLI: cmdliner. TOML: otoml (keeps dates as text, pure OCaml). JSON: yojson.
- git: drive the `git` binary's plumbing commands (`hash-object`, `mktree`, `commit-tree`, `update-ref`) as subprocesses. This is simpler and more robust than irmin or ocaml-git for this use.
- Web UI: js_of_ocaml + ocaml-vdom (LexiFi, opam `vdom`), Elm-style. Pure update/view
  modules run natively in the tests; vdom's own `Js_browser` bindings cover the DOM.

## 13. Open items
1. Revert (§8.5) and mirroring (§2) endpoints, to be added to v1 when implemented.
