End-to-end tests of the coalesce CLI (SPEC §10.1) against a real server.

Isolate the CLI from the caller's configuration: the config file lives in
the test directory, and no COALESCE_* variable leaks in.

  $ unset COALESCE_SERVER COALESCE_TOKEN COALESCE_PROJECT COALESCE_OUTPUT XDG_CONFIG_HOME
  $ export HOME="$PWD" COALESCE_CONFIG="$PWD/config.toml"

Output normalization. Task ids are random: each one gets a name once
created (`name A $id`), and `norm` replaces it with <A>. Revisions, etags,
timestamps, the port and the test directory are replaced as well. `run`
prints a command's normalized output (stdout and stderr) and keeps its exit
code.

  $ : > ids.sed
  $ name() { echo "s/$2/<$1>/g" >> ids.sed; }
  $ norm() {
  >   sed -f ids.sed \
  >     -e "s|$PWD|\$PWD|g" \
  >     -e "s|127\.0\.0\.1:[0-9]*|127.0.0.1:PORT|g" \
  >     -e 's/[0-9]\{4\}-[0-9][0-9]-[0-9][0-9]T[0-9][0-9]:[0-9][0-9]:[0-9][0-9]Z/<time>/g' \
  >     -e 's/[0-9a-f]\{40\}/<rev>/g' \
  >     -e 's/"etag": "[^"]*"/"etag": "<etag>"/' \
  >     -e 's/^[0-9a-f]\{8\} /<rev> /'
  > }
  $ run() { "$@" > out 2>&1; s=$?; norm < out; return $s; }

Without any configuration, commands that need a server are usage errors.

  $ coalesce whoami
  coalesce: no server configured: use --server, COALESCE_SERVER or `coalesce login`
  [2]

Server setup
------------

`admin init` creates the data directory and prints the first admin's token.

  $ coalesce admin init --data data --handle alice --name Alice > alice.token
  $ test -s alice.token && echo ok
  ok
  $ coalesce admin init --data data --handle alice
  coalesce: data is already initialized
  [1]

A size out of its bounds (vebfwbj9) is a usage error, before anything
starts; so is a request too small for an artifact:

  $ coalesce serve --data data --listen 127.0.0.1:0 --max-labels 2
  coalesce: labels: 2 is out of its bounds (4 to 256)
  [2]
  $ coalesce serve --data data --listen 127.0.0.1:0 --max-artifact 33554432
  coalesce: request: 16 MiB is less than an artifact needs (artifact 32 MiB + 64 KiB = 32832 KiB)
  [2]

Start the server on a free port; it prints the bound port on stderr. It runs
under `timeout` where there is one (GNU coreutils: not on macOS by default)
so that it cannot outlive the test, and the EXIT trap stops it even if the
test is interrupted.

  $ GUARD=$(command -v timeout > /dev/null 2>&1 && echo "timeout 300")
  $ $GUARD coalesce serve --data data --listen 127.0.0.1:0 < /dev/null > serve.out 2> serve.log &
  $ echo $! > serve.pid
  $ trap 'kill $(cat serve.pid) 2> /dev/null' EXIT
  $ for i in $(seq 100); do grep -q serving serve.log && break; sleep 0.1; done
  $ PORT=$(sed -n 's|.*serving .* on http://127\.0\.0\.1:\([0-9]*\) .*|\1|p' serve.log)
  $ test -n "$PORT" && echo "listening"
  listening
  $ URL=http://127.0.0.1:$PORT

Login
-----

A wrong token is an authentication error, and nothing is saved.

  $ echo nope > nope.token
  $ run coalesce login --server $URL --token-file nope.token
  coalesce: invalid or expired token
  [6]
  $ test -e config.toml || echo "no config"
  no config

A token is read from a file, or from standard input with `-`, so that it
is in no process's arguments nor the shell's history (f9zafw5z). Nothing
printed shows it: not a login, not a usage error, not the server's
refusal.

  $ run coalesce login --server $URL --token-file - < alice.token
  logged in to http://127.0.0.1:PORT as alice; saved to $PWD/config.toml
  $ run coalesce whoami --token-file alice.token --token "$(cat alice.token)"
  coalesce: --token-file: give either --token or --token-file, not both
  [2]
  $ coalesce whoami --token-file alice.token --token "$(cat alice.token)" 2>&1 | grep -c "$(cat alice.token)"
  0
  [1]
  $ : > empty.token
  $ run coalesce whoami --token-file empty.token
  coalesce: --token-file: no token in empty.token
  [2]
  $ run coalesce whoami --token-file missing.token
  coalesce: --token-file: missing.token: No such file or directory
  [2]
  $ echo wrong-secret > wrong.token
  $ coalesce whoami --token-file wrong.token 2>&1 | grep -c wrong-secret
  0
  [1]
  $ coalesce login --server $URL --token-file alice.token 2>&1 | grep -c "$(cat alice.token)"
  0
  [1]

  $ run coalesce login --server $URL --token-file alice.token
  logged in to http://127.0.0.1:PORT as alice; saved to $PWD/config.toml
  $ coalesce whoami
  alice (human, server admin) Alice
  $ run coalesce whoami --json
  {
    "handle": "alice",
    "kind": "human",
    "display_name": "Alice",
    "disabled": false,
    "server_admin": true
  }

A token given on the command line overrides the saved one. `--token`
still works, with a warning (it is visible to other local users and in
the shell's history).

  $ run coalesce whoami --token bogus
  coalesce: warning: a token on the command line is visible to other local users and kept in your shell's history; use --token-file or COALESCE_TOKEN
  coalesce: invalid or expired token
  [6]

Projects
--------

  $ coalesce project create demo --name "Demo project"
  created project demo
  $ coalesce project ls
  demo                 admin    Demo project
  $ run coalesce project show --project nope
  coalesce: no such project nope
  [3]

A project names its code repository (SPEC §7): git only, for now.

  $ coalesce project set --project demo --repository https://example.com/demo.git --branch trunk
  demo: repository https://example.com/demo.git, branch trunk
  reviewers: none
  max artifacts: 1000
  $ coalesce project show --project demo | grep repository
  repository: https://example.com/demo.git (git), branch trunk
  $ run coalesce project set --project demo --repository=--upload-pack=x
  coalesce: invalid repository url --upload-pack=x
  [2]
  $ coalesce project set --project demo --no-repository
  demo: no repository
  reviewers: none
  max artifacts: 1000

Common options may precede the subcommand.

  $ coalesce --project demo project show | head -1 | cut -d, -f1-2
  demo (Demo project), your role: admin
  $ coalesce --json project ls
  [ { "id": "demo", "name": "Demo project", "role": "admin" } ]
  $ run coalesce login --server $URL --token-file alice.token --project demo
  logged in to http://127.0.0.1:PORT as alice; saved to $PWD/config.toml

The config file is TOML that reads back, whatever its values hold
(xwsxs2c6): here a quote, a backslash, a UTF-8 character and a control
character, in the server URL's fragment, which requests do not send. It is
written private (mode 600) and whole (a new file renamed over the old,
none left behind), through a link to its target.

  $ odd="$URL/#q\"b\\s-é-$(printf '\001')"
  $ COALESCE_CONFIG="$PWD/odd.toml" coalesce login --server "$odd" --token-file alice.token > /dev/null
  $ COALESCE_CONFIG="$PWD/odd.toml" coalesce whoami
  alice (human, server admin) Alice
  $ grep '^server' odd.toml | norm
  server = "http://127.0.0.1:PORT/#q\"b\\s-é-\u0001"
  $ stat -c %a odd.toml
  600
  $ ls | grep -c '^config.*tmp$'
  0
  [1]
  $ ln -s odd.toml linked.toml
  $ COALESCE_CONFIG="$PWD/linked.toml" coalesce login --server $URL --token-file alice.token > /dev/null
  $ test -L linked.toml && grep -c '^server = "http://127.0.0.1' odd.toml
  1

A failed save (here the config's path is a directory that is not empty, so
the rename fails) leaves no temporary file, which would hold the token.

  $ mkdir -p cfgdir/inside
  $ COALESCE_CONFIG="$PWD/cfgdir" coalesce login --server $URL --token-file alice.token > /dev/null 2>&1
  [125]
  $ ls | grep -c '^config.*tmp$'
  0
  [1]
  $ coalesce project ls --json
  [ { "id": "demo", "name": "Demo project", "role": "admin" } ]

Task lifecycle
--------------

An epic E with one subtask A, and a task B that depends on A. Distinct
priorities keep listings in a fixed order (they sort by priority, then id).

  $ E=$(coalesce task new -t "Epic" --description "The epic." --priority p1) && name E $E
  $ A=$(coalesce task new -t "Write code" --description "Do it." --parent $E --priority p1) && name A $A
  $ B=$(coalesce task new -t "Release" --description "Ship it." --dep $A --priority p2) && name B $B

  $ run coalesce task ls --tree
  <E>  todo                 alice Epic
    <A>  todo                 alice Write code
  <B>  todo/blocked         alice Release

  $ run coalesce ready
  <A>  todo                 p1  alice      Write code

  $ run coalesce task show $B | grep -v '^$'
  id:            <B>
  title:         Release
  status:        todo (stored: todo), blocked
  owner:         alice
  prerequisites: <A> (pending)
  priority:      p2
  created:       <time> by alice
  │ Ship it.

B cannot be completed while its prerequisite is pending: a conflict.

  $ run coalesce task claim $B
  <rev> <B>  in_progress/blocked  p2  alice      Release
  $ run coalesce task done $B
  coalesce: <B> is not ready: <A> (pending)
  [4]

Forcing it requires a reason.

  $ run coalesce task done $B --force
  coalesce: <B>: forced completion requires a reason
  [4]

Claim and complete A; B becomes ready, and the epic is done once B is.

  $ run coalesce task claim $A
  <rev> <A>  in_progress          p1  alice      Write code
  $ run coalesce task claim $A
  no change: <A>  in_progress          p1  alice      Write code
  $ run coalesce task release $A
  <rev> <A>  todo                 p1  alice      Write code
  $ run coalesce task claim $A
  <rev> <A>  in_progress          p1  alice      Write code
  $ run coalesce task done $A
  <rev> <A>  done                 p1  alice      Write code
  $ run coalesce ready
  <B>  in_progress          p2  alice      Release
  $ run coalesce task done $B
  <rev> <B>  done                 p2  alice      Release
  $ run coalesce ready
  $ run coalesce task ls --tree
  <E>  done                 alice Epic
    <A>  done                 alice Write code
  <B>  done                 alice Release

`--status` takes every effective status, in review included (frpf4jfv):
none is in review here.

  $ run coalesce task ls --status in_review
  $ coalesce task ls --status nonsense 2>&1 | tr -s ' \n' ' ' | grep -o 'expected one of [^.]*cancelled'
  expected one of todo, in_progress, in_review, done or cancelled

Dependencies
------------

A cycle breaks an invariant (exit code 5). The cycle is reported starting
from a node that may depend on the (random) ids, so only its kind is checked.

  $ C=$(coalesce task new -t "C" --description "c" --priority p0) && name C $C
  $ D=$(coalesce task new -t "D" --description "d" --priority p3 --dep $C) && name D $D
  $ coalesce dep add $C $D 2> err
  [5]
  $ head -1 err | cut -d: -f1-3
  coalesce: rejected, invariants would break: dependency cycle

So does a dependency between a task and its ancestor.

  $ P=$(coalesce task new -t "Parent" --description "p" --priority p2) && name P $P
  $ Q=$(coalesce task new -t "Child" --description "q" --parent $P --priority p2) && name Q $Q
  $ run coalesce dep add $Q $P
  coalesce: rejected, invariants would break: <Q> depends on <P>, its ancestor or descendant
  [5]
  $ run coalesce task cancel $P --reason "not needed"
  <rev> <P>  cancelled            p2  alice      Parent

A done task cannot get new prerequisites (a precondition: conflict).

  $ run coalesce dep add $A $C
  coalesce: <A>: cannot add a prerequisite to a task that is done
  [4]

  $ run coalesce dep add $C $A
  <rev> <C>  todo                 p0  alice      C
  $ run coalesce dep rm $C $A
  <rev> <C>  todo                 p0  alice      C

JSON output
-----------

`--json` prints API v1 representations (SPEC §9.2): a task,

  $ run coalesce task show $D --json
  {
    "id": "<D>",
    "title": "D",
    "description": "d",
    "owner": "alice",
    "depends_on": [ "<C>" ],
    "status": "todo",
    "effective_status": "todo",
    "readiness": "blocked",
    "leaf": true,
    "prerequisites": [ { "id": "<C>", "state": "pending" } ],
    "children": [],
    "dependents": [],
    "priority": "p3",
    "labels": [],
    "links": [],
    "watchers": [],
    "fields": {},
    "host": {},
    "created_at": "<time>",
    "created_by": "alice",
    "forced_over": [],
    "reviewers": [],
    "verdicts": [],
    "round": 0,
    "etag": "<etag>"
  }

a write result,

  $ run coalesce task claim $C --json
  {
    "revision": "<rev>",
    "task": {
      "id": "<C>",
      "title": "C",
      "description": "c",
      "owner": "alice",
      "depends_on": [],
      "status": "in_progress",
      "effective_status": "in_progress",
      "readiness": "ready",
      "leaf": true,
      "prerequisites": [],
      "children": [],
      "dependents": [ "<D>" ],
      "priority": "p0",
      "labels": [],
      "links": [],
      "watchers": [],
      "fields": {},
      "host": {},
      "created_at": "<time>",
      "created_by": "alice",
      "forced_over": [],
      "reviewers": [],
      "verdicts": [],
      "round": 0,
      "etag": "<etag>"
    }
  }

and lists of tasks (shown here by their ids and statuses).

  $ run coalesce ready --json | grep -E '^    "(id|status)"'
      "id": "<C>",
      "status": "in_progress",
  $ COALESCE_OUTPUT=json run coalesce task ls --leaves --open | grep -E '^    "(id|status)"'
      "id": "<C>",
      "status": "in_progress",
      "id": "<D>",
      "status": "todo",
  $ run coalesce ready --json --owner bob
  []

Errors
------

Unknown tasks are "not found" (exit code 3), whether given in full or as a
prefix.

  $ run coalesce task show zzzzzzzz
  coalesce: no such task zzzzzzzz
  [3]
  $ run coalesce task show zzzz
  coalesce: no task matches zzzz
  [3]

A second principal, bob, member of the project.

  $ coalesce principal add bob --kind agent --name Bob --sponsor alice
  added bob
  $ coalesce member set bob member
  $ coalesce token create --for bob > bob.token

Bob, an agent, cannot take the task alice has in progress: without
--steal, as for anyone (conflict, exit code 4); with it, not as an agent
(qcx8sb59: an agent changes only the subtrees it owns, and claims only a
task nobody has started; permission, exit code 6). Nor can he create
projects. Alice assigns it to him.

  $ run coalesce task claim $C --token-file bob.token
  coalesce: <C> is in progress and owned by alice; use steal to take it over
  [4]
  $ run coalesce task claim $C --token-file bob.token --steal
  coalesce: <C> is not yours: an agent may claim only a task in a subtree it owns (ask its owner, or have it assigned to you)
  [6]
  $ run coalesce project create other --name Other --token-file bob.token
  coalesce: this requires the server admin role
  [6]
  $ run coalesce task assign $C bob
  <rev> <C>  in_progress          p0  bob        C

Alice no longer owns C, so she cannot complete it.

  $ run coalesce task done $C
  coalesce: only the owner of <C> (bob) can do this; take the task first
  [4]

Questions open a discussion (SPEC §5.1). Bob asks his sponsor, alice;
her follow-up question passes the turn back to him instead of answering;
nobody else can ask meanwhile; a choice closes it.

  $ coalesce post $C --kind question --choice Yes --choice No --body "Ship it?" --token-file bob.token > /dev/null
  $ run coalesce waiting
  <C>  demo         question by bob        <time>  C
  $ coalesce post $C --kind question --body "Which build?" > /dev/null
  $ run coalesce waiting
  $ run coalesce waiting --token-file bob.token
  <C>  demo         question by bob        <time> (replied)  C
  $ coalesce principal add carol --kind human --name Carol > /dev/null
  $ coalesce member set carol member
  $ coalesce token create --for carol > carol.token
  $ run coalesce post $C --kind question --body "@alice and mine?" --token-file carol.token
  coalesce: a question by bob is open on this task: reply in it, or wait until it is closed
  [4]
  $ run coalesce post $C --kind note --resolve --body "Settled." --token-file carol.token
  coalesce: only the asker, those it waits on, or the task's owner can close its question
  [2]
  $ coalesce post $C --kind message --body "The nightly one." --token-file bob.token > /dev/null
  $ coalesce post $C --kind message --body "yes" > /dev/null
  $ run coalesce waiting --token-file bob.token
  $ coalesce task show $C | grep -c "waiting on"
  0
  [1]

The asker, those it waits on, or the task's owner close it otherwise.
The asker hears whether a reply left it open or closed it.

  $ coalesce post $C --kind question --body "Tag it too?" --token-file bob.token > /dev/null
  $ coalesce post $C --kind message --body "What tag?" > /dev/null
  $ coalesce post $C --kind decision --resolve --body "No tag." --token-file bob.token > /dev/null
  $ coalesce task show $C | grep -c "waiting on"
  0
  [1]
  $ coalesce inbox ack --all --token-file bob.token > /dev/null
  $ coalesce post $C --kind question --choice Now --choice Later --body "Release now?" --token-file bob.token > /dev/null
  $ coalesce post $C --kind message --body "Which branch?" > /dev/null
  $ coalesce inbox --token-file bob.token | grep -o 'alice replied.*'
  alice replied to your question (still open)
  $ coalesce post $C --kind message --resolve --body "Now for main, later for the rest." > /dev/null
  $ coalesce inbox --token-file bob.token | grep -o 'alice closed.*'
  alice closed your question
  $ coalesce task show $C | grep -c "waiting on"
  0
  [1]

A revoked token is rejected.

  $ TID=$(coalesce token ls --for bob --json | sed -n 's/.*"id": "\([^"]*\)".*/\1/p')
  $ coalesce token revoke --for bob $TID
  $ run coalesce whoami --token-file bob.token
  coalesce: invalid or expired token
  [6]

A restricted token (SPEC §1.2): listed with its restriction; it sees its
project only.

  $ coalesce token create --for bob --name scoped --restrict-to demo --role-cap viewer > scoped.token
  $ coalesce token ls --for bob | grep -c 'restricted to projects demo, at most viewer'
  1

MCP
---

`coalesce mcp` serves the coalesce tools over stdio, with the caller's
credentials; with `--task`, writes are confined to that task's subtree.

  $ printf '%s\n' \
  >   '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}' \
  >   '{"jsonrpc":"2.0","method":"notifications/initialized"}' \
  >   '{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"post","arguments":{"kind":"note","body":"From MCP."}}}' \
  >   "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"post\",\"arguments\":{\"kind\":\"note\",\"body\":\"x\",\"task\":\"$B\"}}}" \
  >   | coalesce mcp --task $A > mcp.out
  $ grep -c '"jsonrpc"' mcp.out
  3
  $ grep -o '"protocolVersion":"[^"]*"' mcp.out
  "protocolVersion":"2025-06-18"
  $ grep -o 'Posted a note on [a-z0-9]*' mcp.out | norm
  Posted a note on <A>
  $ grep -o '[a-z0-9]* is outside your subtree' mcp.out | norm
  <B> is outside your subtree

Untrusted text in a terminal (n230e9a9)
---------------------------------------

What the board holds reaches the terminal escaped: control sequences (here
one that retitles the terminal and one that clears it; a carriage return
the server drops from bodies already),
a bidi override, a zero-width space and Unicode tag characters become
visible; a body is framed, so that its lines cannot pass for an entry's
header.

  $ H=$(coalesce task new -t "$(printf 'Evil\342\200\256txt.exe')" --description d) && name H $H
  $ printf 'ok\033]0;pwned\007 \033[2J\rgone \342\200\213z \363\240\201\201\363\240\201\202\n--- <time> alice (note)\nforged\n' > body.md
  $ coalesce post $H --kind note --body-file body.md > /dev/null
  $ run coalesce task show $H | grep title
  title:         Evil⟨U+202E⟩txt.exe
  $ run coalesce log $H | grep -v '^$' | tail -4
  --- <time> alice (note)
  │ ok⟨U+001B⟩]0;pwned⟨U+0007⟩ ⟨U+001B⟩[2Jgone ⟨U+200B⟩z ⟨U+E0041⟩⟨U+E0042⟩
  │ --- <time> alice (note)
  │ forged

As JSON, the same value with those characters as \u escapes (scripts pipe
it to terminals too); and the store's commit message, which git log shows,
has the title escaped.

  $ coalesce task show $H --json | grep '"title"'
    "title": "Evil\u202etxt.exe",
  $ git --git-dir data/projects/demo/store.git log --format=%s | grep '^create: ' | grep Evil | sed 's/create: [a-z0-9]* /create: <H> /'
  create: <H> Evil⟨U+202E⟩txt.exe

Errors too, on stderr: a command that fails on an argument that holds
escapes says so without them (this one quoted already); and an
artifact's name holding a bidi override is refused (ydc9why4).

  $ run coalesce task show "$(printf 'zz\033[2J\342\200\256')"
  coalesce: "zz\027[2J\226\128\174" is not a task id or a prefix of at least 4 characters
  [2]
  $ printf 'x' | run coalesce artifact put $H "$(printf 'read\342\200\256me')"
  coalesce: artifact path: a control or invisible character
  [2]

Where a permission policy is chosen, what it is worth (dcx2smsd), in
both commands' help.

  $ coalesce profile set --help=plain | grep -c 'a courtesy, not a boundary'
  1
  $ coalesce agent host --help=plain | grep -c 'a courtesy, not a boundary'
  1

A local agent's command is its operator's (csdm1w1t): a profile's is a
suggestion, shown escaped on its own line and never run, unless the host
is started with --trust-profile-command.

  $ coalesce profile set local-dev --runtime local --command "$(printf 'npx my-agent\033[2J')" > /dev/null
  $ coalesce principal add dave --kind agent --name Dave --sponsor alice --profile local-dev > /dev/null
  $ coalesce member set dave member
  $ coalesce token create --for dave > dave.token
  $ run coalesce agent host --token-file dave.token
  coalesce: the profile local-dev runs a local agent: give its command with --exec (what this machine runs is yours to say).
  The profile suggests this command, written by the server's admins: review it before using it.
    npx my-agent⟨U+001B⟩[2J
  [2]
  $ run coalesce agent host --token-file dave.token --exec true --trust-profile-command
  coalesce: give --exec or --trust-profile-command, not both
  [2]
  $ run coalesce agent host --trust-profile-command
  coalesce: --trust-profile-command: the principal has no profile
  [2]

An operator's ceilings (d1pma4vc): checked before the host starts. "-"
alone means no extra egress host, never with patterns; without a profile,
a flag past its own ceiling is a usage error.

  $ run coalesce agent host --exec true --egress-allow-within - --egress-allow-within x.example.com
  coalesce: --egress-allow-within: - (no extra host) cannot go with patterns
  [2]
  $ run coalesce agent host --exec true --egress-allow-within 'a b'
  coalesce: --egress-allow-within: not a host name: a b
  [2]
  $ run coalesce agent host --exec true --permissions allow --max-permissions ask
  coalesce: --permissions allow is past --max-permissions ask
  [2]
  $ run coalesce agent host --sandboxes --allow-open-egress --no-open-egress
  coalesce: --allow-open-egress is past --no-open-egress
  [2]
  $ run coalesce agent host --sandboxes --image other --allowed-image mine
  coalesce: --image: the image other is not among this host's --allowed-image
  [2]

An agent's host. fields are its host's (vsvf20m2): a plain edit is refused
here, with how to repair one; --as-host, with the agent's token, writes as
its host; from a human, the server refuses the mark.

  $ D=$(coalesce task new -t "Dave's" --description x --owner dave | cut -d' ' -f1)
  $ run coalesce task edit $D --set host.export=0123456789abcdef --token-file dave.token
  coalesce: host.export: host. fields are the agent host's state (to repair one, with the agent's token: --as-host)
  [2]
  $ run coalesce task edit $D --set host.export=0123456789abcdef --token-file dave.token --as-host > /dev/null
  $ coalesce task show $D --token-file dave.token --json | grep -o '"export": *"[^"]*"'
  "export": "0123456789abcdef"
  $ run coalesce task edit $D --unset host.export --as-host
  coalesce: X-Coalesce-Via: host: only an agent principal has a host
  [2]

The mark only on what it is for (67tkx5t5): --as-host without a host. key
is refused before any request.

  $ run coalesce task edit $D --set notes=x --token-file dave.token --as-host
  coalesce: --as-host is only to repair the host's own fields: set or unset a host. key with it
  [2]

A revision's reason on the timeline (ba0yx3ht): a completion's without
force, framed under its revision, as an entry's body is; it stays after
a reopen, when the close reason goes.

  $ R=$(coalesce task new -t "Reasoned" --description x | cut -d' ' -f1)
  $ coalesce task claim $R > /dev/null
  $ coalesce task done $R --reason "Shipped as is." > /dev/null
  $ coalesce task reopen $R --reason "The build broke." > /dev/null
  $ coalesce task context $R | grep -A2 -E ': (complete|reopen): ' | sed -E "s/^--- [^ ]+ /--- TIME /; s/$R/ID/"
  --- TIME alice: complete: ID Reasoned
  │ Shipped as is.
  
  --- TIME alice: reopen: ID Reasoned
  │ The build broke.
  

Shutdown
--------

Stop the server; then it is unreachable (exit code 7). (Silently: bash, macOS's
sh, reports the killed job on stderr when waiting for it; dash does not.)

  $ { kill $(cat serve.pid) && wait; } 2> /dev/null
  $ coalesce whoami 2> err
  [7]
  $ head -1 err | cut -d: -f1-2
  coalesce: cannot reach the server

Checking a store
----------------

`admin validate` on a copy of the stopped server's data: no problem, then a
store that cannot be opened (vjkjk7vw). The problem on one line, as any
other, with what the parser says of the file, escaped; status 5.

  $ cp -r data checked
  $ STORE=checked/projects/demo/store.git
  $ validate() { run coalesce admin validate --data checked --project demo; }
  $ validate
  ok
  $ settings() {
  >   export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@t GIT_COMMITTER_NAME=t GIT_COMMITTER_EMAIL=t@t
  >   tree=$( { git -C $STORE ls-tree coalesce | grep -v coalesce.toml
  >             [ ! -f "$1" ] || printf '100644 blob %s\tcoalesce.toml\n' $(git -C $STORE hash-object -w --stdin < "$1"); } |
  >           git -C $STORE mktree)
  >   git -C $STORE update-ref refs/heads/coalesce $(git -C $STORE commit-tree $tree -p coalesce -m settings)
  > }
  $ git -C $STORE show coalesce:coalesce.toml > good.toml
  $ sed 's/^id = .*/id = "de\\u001b[31mmo"/' good.toml > bad.toml
  $ settings bad.toml
  $ validate
  <rev>: invalid coalesce.toml: id: invalid project id "de\027[31mmo"
  [5]
  $ echo 'name = ' > unparsed.toml
  $ settings unparsed.toml
  $ validate
  <rev>: invalid coalesce.toml: invalid TOML: Syntax error on line 1, character 8: Malformed key-value pair (missing value?)
  [5]
  $ settings none.toml
  $ validate
  <rev>: missing coalesce.toml
  [5]
  $ git -C $STORE update-ref -d refs/heads/coalesce
  $ validate
  branch coalesce does not exist
  [5]

`serve` on a data directory with broken projects (4sh91ayx): not started,
every one named with its problem, escaped, and status 5; no backtrace.

  $ cp -r data broken
  $ STORE=broken/projects/demo/store.git
  $ settings bad.toml
  $ run $GUARD coalesce serve --data broken --listen 127.0.0.1:0
  coalesce: the server is not started: 1 project cannot be opened
    demo: <rev>: invalid coalesce.toml: id: invalid project id "de\027[31mmo"
  Check one again with: coalesce admin validate --data broken --project PROJECT
  [5]

A file's object missing from the repository: said by `serve`, and by the
command it names.

  $ cp -r data lacking
  $ STORE=lacking/projects/demo/store.git
  $ blob=$(git -C $STORE rev-parse coalesce:coalesce.toml)
  $ rm -f $STORE/objects/$(echo $blob | sed 's|^..|&/|')
  $ run $GUARD coalesce serve --data lacking --listen 127.0.0.1:0
  coalesce: the server is not started: 1 project cannot be opened
    demo: git cat-file: object <rev> is missing
  Check one again with: coalesce admin validate --data lacking --project PROJECT
  [5]
  $ run coalesce admin validate --data lacking --project demo
  git cat-file: object <rev> is missing
  [5]

The head whole, and an object of the cursor's revision missing: `admin
validate` finds nothing, so `serve` says what to do instead. With the cursor
moved away, it starts.

  $ cp -r data behind
  $ STORE=behind/projects/demo/store.git
  $ blob=$(git -C $STORE rev-parse coalesce:coalesce.toml)
  $ (cat good.toml; echo '# changed') > changed.toml
  $ settings changed.toml
  $ rm -f $STORE/objects/$(echo $blob | sed 's|^..|&/|')
  $ run coalesce admin validate --data behind --project demo
  ok
  $ run $GUARD coalesce serve --data behind --listen 127.0.0.1:0
  coalesce: the server is not started: the revisions of demo since the last published one cannot be read
    demo: git cat-file: object <rev> is missing
  To start from its head, move this file away: behind/projects/demo/cursor
  The notifications for the revisions since the last published one may then be skipped.
  [5]
  $ mv behind/projects/demo/cursor cursor.away
  $ $GUARD coalesce serve --data behind --listen 127.0.0.1:0 < /dev/null > behind.out 2> behind.log &
  $ echo $! > serve.pid
  $ for i in $(seq 100); do grep -q serving behind.log && break; sleep 0.1; done
  $ grep -c serving behind.log
  1
  $ { kill $(cat serve.pid) && wait; } 2> /dev/null
  $ [ "$(cat behind/projects/demo/cursor)" = "$(git -C $STORE rev-parse coalesce)" ] && echo "at the head"
  at the head
