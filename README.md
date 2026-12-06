# coalesce

Hierarchical task tracking with dependencies, for software and other
engineering projects. All state is versioned in git. See [SPEC.md](SPEC.md)
for the specification. The architecture pages (`docs/architecture`) describe
how the code is organised; `dune build @doc` builds them (see below).

This project is tracked in coalesce itself (project `coalesce`): run
`coalesce task ls --tree --open` to see what is left. Agents: see
[CLAUDE.md](CLAUDE.md).

## Development setup

Requirements: git ≥ 2.30 (the server passes `--end-of-options`), opam ≥ 2.1 (tested with 2.6: `scripts/bootstrap.sh` refuses
older than 2.1 and warns below 2.6; upgrade opam if an install fails), git,
node (to run the JavaScript tests), and the
argon2 C library, which hashes web UI passwords (Arch: `argon2`; Debian and
Ubuntu: `libargon2-dev`; Fedora: `libargon2-devel`; macOS: `brew install
argon2 pkg-config gmp`; GMP is for the TLS stack the agent host uses to
reach GitHub, and opam may install it for you). The build takes its flags from pkg-config when it
knows the library (needed where it is off the compiler's default paths, as
with Homebrew on Apple Silicon), else uses `-largon2`. The server binary
links it dynamically, so a deployment needs it too.

```sh
scripts/bootstrap.sh                     # local switch in ./_opam, deps, build, tests
eval $(opam env --switch=. --set-switch) # enter the environment
dune build @runtest                      # build and test
```

`dune build @doc` builds the documentation with odoc: the architecture
(`docs/architecture/*.mld`), the specification (a page made from `SPEC.md`,
which stays its only source) and the API (the `.mli` files) that they link to.
Open `_build/default/_doc/_html/coalesce/index.html`. `dune build @runtest`
builds it too, and a reference that does not resolve fails it (where odoc is
not installed, it says that the documentation was not checked).

To link to a section of SPEC from a page: `{{!page-spec.s10_4}§10.4}`, or
`{!page-spec.s10_4_attach}` for a heading without a number. The markdown SPEC
may use is in `docs/spec_page/spec_page.ml`; the tests, also without odoc, say
the line of anything else, and of a "SPEC §…" in the sources that names no
section.

`test/cli` holds end-to-end tests of the CLI as dune cram tests: each `.t`
file starts its own server on a free port and drives the `coalesce` binary.
After an intended change of output, review the diff and run `dune promote`.

The web UI (`web/`, js_of_ocaml + ocaml-vdom) is built by `dune build` and
embedded in the `coalesce` binary; `coalesce serve` serves it at `/` (SPEC
§10.2). Its tests: `test/web` (natively, and the compiled page under node).

Dependency versions are pinned in `coalesce.opam.locked`. After changing
dependencies in `dune-project`, run `UNLOCKED=1 scripts/bootstrap.sh`, then
`scripts/lock.sh`, and commit both opam files. The lock works on Linux and
macOS: `scripts/lock.sh` leaves out the Linux-only packages (eio_main's
io_uring backend, `eio_linux` and `uring`), which `opam lock` alone would
pin unconditionally; `eio_main`, pinned, brings `eio_linux` of its own
version on Linux.

## Running a server

```sh
dune install                                          # puts coalesce in ./_opam/bin
coalesce admin init --data ~/.local/share/coalesce --handle you --name "You" > you.token   # its token, in a file
chmod 600 you.token
coalesce serve --data ~/.local/share/coalesce --listen 127.0.0.1:7777
coalesce login --server http://127.0.0.1:7777 --token-file you.token
coalesce project create myproject --name "My project"
coalesce login --server http://127.0.0.1:7777 --token-file you.token --project myproject
coalesce task new -t "First task" --description "What to do"
coalesce ready
```

A token is read from a file with `--token-file FILE`, or pasted on standard
input with `--token-file -` (not echoed from a terminal): never give it with
`--token`, where it is visible to other local users and kept in your shell's
history. `login` saves it to the config file (mode 600).

The web UI is at the server's URL: http://127.0.0.1:7777/. Sign in with your
password, or paste an API token (e.g. one from `coalesce token create`).

A web session is a cookie plus a page token the page keeps in the browser's
storage for that address, and sends with every request (SPEC §9.2, *Web
sessions*): browsers send cookies to every server on the same host name,
whatever its port, so the cookie alone opens nothing. Clearing the site's
data, or opening the board under another address, means signing in again;
so does the upgrade that brought page tokens (sessions from before it are
dropped).

**Beside other local web servers** (abscind's control, a dev server): give
each its own host name, so that each one's cookies stay its own. Open the
board as `http://coalesce.localhost:7777/` (any `*.localhost` name reaches
your machine, with no setup), keep abscind's control on `127.0.0.1`, and
have the server answer only by its names:

```sh
coalesce serve --data ~/.local/share/coalesce --allowed-host coalesce.localhost --allowed-host localhost
```

A request under any other name then gets `421` (the usual guard against DNS
rebinding). Leave the option off behind a reverse proxy, whose name the
server is reached by.

Give yourself a password (read from a file or stdin, never from an
argument), or pass `--password-file` to `admin init`:

```sh
coalesce password set --password-file -       # type it, then Ctrl-D
```

Behind a TLS-terminating proxy, have it send `X-Forwarded-Proto: https` or
run `coalesce serve --secure-cookies`, so the session cookie is `Secure`.

### As a service, with a Unix user of its own

Run as your own user, the server's data can be written by any process of
yours, agents included, past the API and its rules (SPEC §8.4). For a server
that lasts, give it a user of its own. It owns its data, `/var/lib/coalesce`.
Its binary and its unit are root's: whoever can replace either one acts as the
server. The commands below are for Linux with systemd.

```sh
sudo useradd --system --home-dir /var/lib/coalesce --shell /usr/bin/nologin coalesce
sudo install -m 755 _opam/bin/coalesce /usr/local/bin/coalesce
sudo install -m 755 dev/server/update.sh /usr/local/sbin/coalesce-update
sudo install -m 644 dev/server/coalesce.service /etc/systemd/system/coalesce.service
sudo systemctl daemon-reload
```

**A new server:** create its data, then start it.

```sh
sudo install -d -o coalesce -g coalesce -m 700 /var/lib/coalesce
sudo -u coalesce /usr/local/bin/coalesce admin init --data /var/lib/coalesce --handle you --name "You" > you.token
chmod 600 you.token
sudo systemctl enable --now coalesce
```

**A server you already run as yourself** (here, from a user unit with its data
in `~/.local/share/coalesce`): stop it, then move its data. The server's URL,
its identity and the tokens stay the same, so nothing changes for the CLI and
the agents.

```sh
systemctl --user disable --now coalesce
sudo dev/server/move.sh ~/.local/share/coalesce
coalesce whoami
```

The script copies the data, checks every project's store in the copy, renames
the old directory `~/.local/share/coalesce.old`, starts the new server and waits
for it to answer. If a step fails before the renaming, it says so and nothing has
changed. The old directory is renamed so that the old unit cannot serve it by
mistake: it refuses to start without it. Keep it as a backup, and delete it once
all is well.

To go back (what was written since the move is only in `/var/lib/coalesce`):

```sh
sudo systemctl disable --now coalesce
mv ~/.local/share/coalesce.old ~/.local/share/coalesce
systemctl --user enable --now coalesce
```

**A new version:** `dune install` updates your own CLI, in `_opam/bin`; the
server's binary is installed apart.

```sh
sudo coalesce-update _opam/bin/coalesce
```

It has the new binary check every project's store first (a store that is broken
for the current one too is only a warning), then restarts the server with it, and
puts the previous one back if the server does not answer.
Until then, a newer CLI may ask the older server for what it does not have.

**What needs the data directory** is run as the server's user:

- The `admin` commands: `sudo -u coalesce /usr/local/bin/coalesce admin … --data /var/lib/coalesce`.
- The logs: `journalctl -u coalesce`.
- A copy of the stores to read (to check stored data before changing a
  format, say), without the registry, the sessions and the inboxes:
  `mkdir stores && sudo tar -C /var/lib/coalesce -c projects | tar -C stores -x`.
- A repair by push (SPEC §8.4), from a clone made as that user:

  ```sh
  sudo -u coalesce sh       # then, as the server's user:
  cd /var/lib/coalesce && git clone -b coalesce projects/ID/store.git repair && cd repair
  # edit the files, then:
  git -c user.name=you -c user.email=you@coalesce.invalid commit -a -m "Repair …" && git push
  cd .. && rm -rf repair    # or the next repair's clone fails
  ```

**What it does not protect from:**

- Your own token, in `~/.config/coalesce/config.toml`, can be read by any
  process of yours. With it, a process acts as you through the API. The first
  principal is a server admin, so that includes creating tokens and changing
  principals and members, which no store's history records.
- The binary you install was built in a directory that any process of yours
  can write. Root's copy protects what runs between updates, not what an
  update brings. So this stops mistakes, and an agent working around a
  refusal, not a process set on getting in.
- While the server is stopped, any local process can listen on its port and be
  sent tokens (however the server is run).

Agents in sandboxes, or run as another user, have none of your files
(SPEC §10.4).

### The data directory

`registry.json` in the data directory (principals, tokens, projects,
profiles) is the server's to write: change it through the CLI or the web UI.
Its reader is strict (SPEC §9.3): a hand edit that leaves an unknown field,
a mistyped value or a `null` where a value belongs stops the server from
starting, rather than being read as something else (a token's restriction
lost, a principal enabled). The server then exits at once with a message
naming the file, the field and what is wrong; under systemd, read it with
`journalctl -u coalesce` (`journalctl --user -u coalesce` for a user unit). Restore the file from a backup, or undo the
edit, and start the server again.

A copy of a data directory (a backup restored elsewhere, a test copy) has
the same server identity as the original, so to a sandbox control plane it
is the same server: don't run agent hosts against both. Give the copy its
own identity first, with the server stopped:
`coalesce admin new-identity --data DIR`.

### Agents

Agents get their own principal and token:

```sh
coalesce principal add some-agent --kind agent --sponsor you
coalesce member set some-agent member
coalesce token create --for some-agent    # give this to the agent (COALESCE_TOKEN)
```

An agent's tokens are issued by a person: its sponsor (without being a
server admin) or a server admin. An agent cannot create one for itself, so
revoking its tokens cuts it off. To rotate one, as its sponsor:

```sh
coalesce token create --for some-agent --name rotated   # the new one, for the agent's config
coalesce token ls --for some-agent                      # find the old one's id
coalesce token revoke --for some-agent OLD_TOKEN_ID
```

To let an agent work through its tasks on its own, run an agent host for its
principal, with the agent's token (SPEC §10.4). Assigning a ready task to the
agent starts a session for it, and what you write on the task reaches the
agent. On your machine, with each task in a git worktree of `--repo`:

```sh
coalesce --token-file agent.token agent host --repo ~/src/myproject \
  --exec 'npx -y @agentclientprotocol/claude-agent-acp'
```

With `--sandboxes`, each agent runs in a sandbox instead (SPEC §10.4).

Work that comes back regularly can be a line of your crontab that creates a
task for the agent, in your name (it uses your configuration). Cron has a
short `PATH`: give the command's own.

```
0 7 * * 1  /path/to/coalesce task new -t "Update the dependencies" --description "To their latest versions, with the tests passing." --owner some-agent
```

A step of the plan that is a script, not an agent (a benchmark that needs one
particular machine, say), gets a principal of its own, and a loop there that
takes its ready tasks:

```sh
#!/bin/sh
# Run bench.sh for each task of this principal that becomes ready. A task
# whose run failed stays in progress, with the output on it: put it back to
# todo (coalesce task release) to run it again.
while :; do
  for t in $(coalesce ready | awk '$2 == "todo" { print $1 }'); do
    coalesce task claim "$t" || continue
    ./bench.sh "$t" > result.md 2>&1
    status=$?
    echo "Exit status: $status" >> result.md
    coalesce post "$t" --kind note --body-file=result.md && [ $status -eq 0 ] && coalesce task done "$t"
  done
  sleep 10
done
```

## Agents and permissions

An agent host answers the permission requests of its agents by a policy
(`--permissions`, or a profile's: `auto`, `ask`, `allow`, `deny`; SPEC
§10.4). Permission questions are a courtesy, not a boundary: the agent's
own software asks them, and an agent steered into it can stop asking (with
Claude Code, by editing its own settings file, which persists on the
sandbox's volume until the volume is deleted: `coalesce agent reset
TASK`, SPEC §10.4). What holds is the sandbox (its
egress, its volumes). A local agent runs as the host's user, with nothing
but these questions in its way: prefer `auto` in a sandbox to `ask` on a
local host.

What a local host runs is yours, not the server's: give the agent's command
with `--exec`, even when the agent's profile names one (the host then shows
the profile's as a suggestion, and refuses to start without `--exec`). A
profile still decides the permissions and the model. `--trust-profile-command`
runs the profile's command instead: only for a server whose admins you trust
to choose what runs on your machine, since any command they set later runs
at the host's next restart.

## License

Coalesce is licensed under the Apache License 2.0: see [LICENSE](LICENSE) and [NOTICE](NOTICE).
