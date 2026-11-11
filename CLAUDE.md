# Working on coalesce

Work on this repository is tracked in coalesce itself: project `coalesce` on
the local server `http://127.0.0.1:7777` (systemd user service
`coalesce.service`, data in `~/.local/share/coalesce`). There is no roadmap
file: the tasks are the roadmap.

## As an agent

Act as the `claude` principal, never with the human's token: prefix every
command with `COALESCE_CONFIG=.coalesce/agent.toml` (gitignored, holds the
token, server and project). The binary is `_opam/bin/coalesce`.

1. `coalesce ready` lists your ready tasks; `coalesce inbox` your notifications.
   If `COALESCE_TASK` is set, a dispatcher (`coalesce watch`, SPEC §10.3)
   started you for that task and has already claimed it: work on it, and
   finish with `coalesce task done $COALESCE_TASK` (or a handoff entry).
2. Before working on a task, read `coalesce task context ID --inline`.
   Then `coalesce task claim ID`: it takes the task and starts it in one
   operation, so two agents can never both pick it up (prefer it over
   `task take` + `task start`). It fails with a conflict if someone else
   already has the task in progress; pick another task, or `--steal` only to
   recover a task whose owner is gone.
3. Log as you go: `coalesce post ID --kind note|decision --body …`, and use
   `--kind message` (optionally with `@handle`) when someone must react; only
   messages notify (SPEC §5.1 explains the kinds).
   Before stopping mid-task, post a `--kind handoff` entry (State / Next steps /
   Pitfalls) so anyone can take over.
4. `coalesce task done ID` once the acceptance criteria hold. Record follow-ups
   as tasks (`task new --parent … --dep …`) rather than in prose.
5. Option values that start with `-` (markdown lists) need the `--opt=value`
   form.

## Development

- Setup and tests: see README.md (`scripts/bootstrap.sh`, `dune build @runtest`).
- SPEC.md is the source of truth: change it together with the code.
- After changing the server or CLI: `dune install`, then
  `systemctl --user restart coalesce`.
