# Working on coalesce

Work on this repository is tracked in coalesce itself: project `coalesce` on
the local server `http://127.0.0.1:7777` (systemd user service
`coalesce.service`, data in `~/.local/share/coalesce`). There is no roadmap
file: the tasks are the roadmap.

## As an agent

Act as the `claude` principal, never with the human's token: prefix every
command with `COALESCE_CONFIG=.coalesce/agent.toml` (gitignored, holds the
token, server and project). The binary is `_opam/bin/coalesce`.

How to work through coalesce (scope, asking with questions, logging,
finishing) is in docs/agent-protocol.md, the instructions the agent host
gives every agent: it names MCP tools, and its CLI equivalents are
`coalesce task context`, `post --kind …` (`question` with `--choice`),
`task new --parent`, and `task done`. In this repository, in addition:

- `coalesce ready` lists your ready tasks; `coalesce inbox` your
  notifications; `coalesce waiting --for ilias` what waits on the human.
- If `COALESCE_TASK` is set, a dispatcher (`coalesce watch`, SPEC §10.3)
  started you for that task and has already claimed it.
- Otherwise, take a task with `coalesce task claim ID` (take and start in
  one operation, so two agents never both pick it up). It fails with a
  conflict if someone else has it in progress; pick another task, or
  `--steal` only to recover a task whose owner is gone.
- Work in a git worktree when other agents work in parallel, and announce
  edits to shared files (SPEC.md, tests) in `coalesce log project`.

## Development

- Setup and tests: see README.md (`scripts/bootstrap.sh`, `dune build @runtest`).
- SPEC.md is the source of truth: change it together with the code.
- After changing the server or CLI: `dune install`, then
  `systemctl --user restart coalesce`.
