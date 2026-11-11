# Roadmap to a dogfoodable MVP

This file is temporary. Once M4 is done, its remaining items become tasks in
a `coalesce` project hosted by coalesce itself, and the file is deleted.

| | Milestone | Contents | Status |
|---|---|---|---|
| M1 | `coalesce.core` | Task model, effective status, readiness, constraint graph, invariants, operations, event diffing. Pure OCaml, also tested under JS. | done |
| M2 | `coalesce.format` | TOML task, entry and project files with a canonical printer; store paths (§7). Also tested under JS. | done |
| M3 | `coalesce.store` | Git plumbing: read a tree at a ref, write one commit per operation with compare-and-swap on the ref, index loading, entries, artifacts, events per commit (§8). Tested against real git, including concurrent writers. | done |
| M4 | `coalesce.api`, server, CLI | JSON API types and endpoints (§9.2), HTTP server (cohttp-eio), API tokens, principals, projects, members and notifications in the data directory (§9.3), `admin init`, the CLI of §10.1 incl. `ready`, `inbox --wait`, `task context`. | done |
| — | **Dogfood** | Create the `coalesce` project and move the rest of this roadmap into it. | next |
| M5 | Web UI | js_of_ocaml + Brr; tree, task page, ready view, inbox. | |

Deliberately left out of the MVP, to be tracked as tasks once dogfooding:
pre-receive validation hook (§8.4), mirror push (§2), SSE, `revert`, password
login for the web UI (tokens only until M5), incremental validation (writes
currently re-validate the whole project: about 0.3 s at 10⁵ tasks).
