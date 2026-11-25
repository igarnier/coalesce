#!/usr/bin/env bash
# End-to-end run of the agent host with Claude in an abscind sandbox
# (coalesce task w4b9pj3e; SPEC §10.4, Sessions in sandboxes).
#
# Starts, in a scratch directory, a throwaway coalesce server (project
# "shed", agent principal "claude" on profile "e2e"), abscind's control
# plane (its own port and state dir), and `coalesce agent host
# --sandboxes`; creates a task that makes Claude ask a question, run
# commands needing permission (one reaching a host outside the
# allow-list), post a note and complete; shows the host's log and the
# board as they go; checks each step (below); and cleans everything up on
# exit (sandboxes, volumes, secrets, processes).
#
# Checked, besides the task's course: the profile drives the host (image,
# model, permissions; --switch-model changes the model mid-run); the
# credential stays out of the sandbox (a placeholder inside, compared by
# hash, never printed); the control plane and image speak one protocol;
# suspension while the question waits stops the same container and
# resumes it (not recreated), the conversation continuing; a refused host
# becomes a problem on the record; export, push and removal at the end.
#
# It spends Claude quota. Usage:
#
#   scripts/e2e_sandbox.sh --claude-token-file FILE [--build] [--auto] [--restart] [--switch-model]
#                          [--keep] [--keep-volumes]
#
#   --claude-token-file FILE  the token from `claude setup-token`
#   --auto      answer the questions automatically (the first choice; the
#               "allow" one for a permission); otherwise answer them on the
#               web UI (address and token printed) or with the CLI
#   --restart   restart the host while the first permission question is
#               pending (the agent in the middle of a turn)
#   --switch-model  change the profile's model once the question is
#               answered (the session switches from its next turn)
#   --keep      leave the scratch directory (logs, data) in place
#   --build     build abscind's control plane first (./opam-exec dune build
#               in ABSCIND_DIR)
#   --keep-volumes  leave the sandboxes' volumes (and the control plane's
#               state) for inspection; the cleanup commands are printed
#
# Environment: ABSCIND_DIR (default ~/sources/experiments, abscind's tree;
# its control plane must be built: ./opam-exec dune build), COALESCE_BIN
# (default: this repository's _opam/bin/coalesce), PORT_COALESCE (7795),
# PORT_CONTROL (8195), TIMEOUT (seconds, 900), IMAGE (the profile's image,
# default localhost/abscind-coalesce-dev:latest, from dev/sandbox/build.sh),
# MODEL (default: a haiku model if the control plane lists one, else the
# agent's default).

set -euo pipefail

here=$(cd "$(dirname "$0")/.." && pwd)
ABSCIND_DIR=${ABSCIND_DIR:-$HOME/sources/experiments}
COALESCE_BIN=${COALESCE_BIN:-$here/_opam/bin/coalesce}
PORT_COALESCE=${PORT_COALESCE:-7795}
PORT_CONTROL=${PORT_CONTROL:-8195}
TIMEOUT=${TIMEOUT:-900}
IMAGE=${IMAGE:-localhost/abscind-coalesce-dev:latest}
MODEL=${MODEL:-}
CONTROL_BIN=$ABSCIND_DIR/_build/default/sandbox/control/control.exe

token_file="" auto=0 restart=0 keep=0 keep_volumes=0 build=0 switch_model=0
while [ $# -gt 0 ]; do
  case "$1" in
    --claude-token-file) token_file=$2; shift 2 ;;
    --auto) auto=1; shift ;;
    --restart) restart=1; shift ;;
    --switch-model) switch_model=1; shift ;;
    --keep) keep=1; shift ;;
    --build) build=1; shift ;;
    --keep-volumes) keep_volumes=1; keep=1; shift ;;
    -h | --help) sed -n '2,/^set -euo/p' "$0" | sed '$d'; exit 0 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
done
[ -n "$token_file" ] && [ -r "$token_file" ] || { echo "--claude-token-file FILE is required (and readable)" >&2; exit 2; }
if [ "$build" = 1 ]; then
  echo "== building abscind's control plane in $ABSCIND_DIR"
  (cd "$ABSCIND_DIR" && ./opam-exec dune build) || { echo "abscind's build failed" >&2; exit 2; }
fi
[ -x "$CONTROL_BIN" ] || { echo "no control plane at $CONTROL_BIN: build it in $ABSCIND_DIR (./opam-exec dune build)" >&2; exit 2; }
[ -x "$COALESCE_BIN" ] || { echo "no coalesce at $COALESCE_BIN" >&2; exit 2; }
podman image exists "$IMAGE" || { echo "no image $IMAGE: build it (dev/sandbox/build.sh)" >&2; exit 2; }
for c in curl jq podman sha256sum b2sum; do command -v $c >/dev/null || { echo "$c is needed" >&2; exit 2; }; done

W=$(mktemp -d "${TMPDIR:-/tmp}/coalesce-e2e.XXXXXX")
say() { printf '\033[1m== %s\033[0m\n' "$*"; }
failures=0
ok() { echo "ok      $*"; }
missing() { echo "MISSING $*"; failures=$((failures + 1)); }
expect() { if eval "$2"; then ok "$1"; else missing "$1"; fi; }
co() { COALESCE_CONFIG=$W/ilias.toml "$COALESCE_BIN" "$@"; }
# The control plane's token in a header file (0600), never in curl's
# arguments, which every local user can read (f9zafw5z; abscind's B5, whose
# control writes the same file itself at start). printf is a builtin: no
# process sees the token in its arguments.
ctl_header() {
  h="$W/control/token-header"
  if [ ! -s "$h" ]; then (umask 077 && printf 'authorization: Bearer %s\n' "$(cat "$W/control/token")" >"$h"); fi
  printf '%s' "$h"
}
ctl() { curl -sf -H @"$(ctl_header)" "$@"; }

pids=()
cleanup() {
  set +e
  say "cleaning up"
  [ -n "${host_pid:-}" ] && kill "$host_pid" 2>/dev/null && wait "$host_pid" 2>/dev/null
  [ -n "${tail_pid:-}" ] && kill "$tail_pid" 2>/dev/null
  if [ "$keep_volumes" = 1 ]; then
    echo "volumes kept; to remove them, with a control plane on this state dir:"
    echo "  $CONTROL_BIN --port $PORT_CONTROL --state-dir $W/control &"
    for id in $(ctl "http://127.0.0.1:$PORT_CONTROL/v1/volumes?label=coalesce.project=shed" | jq -r '.volumes[].id' | sort -u); do
      echo "  curl -s -X DELETE -H @$(ctl_header) http://127.0.0.1:$PORT_CONTROL/v1/sandboxes/$id"
    done
  elif [ -s "$W/control/token" ]; then
    # Sandboxes and their kept volumes (a DELETE without keepVolume removes both).
    for id in $(ctl "http://127.0.0.1:$PORT_CONTROL/v1/volumes?label=coalesce.project=shed" | jq -r '.volumes[].id' | sort -u) \
              $(ctl "http://127.0.0.1:$PORT_CONTROL/v1/sandboxes?label=coalesce.project=shed" | jq -r '.sandboxes[].id'); do
      ctl -X DELETE "http://127.0.0.1:$PORT_CONTROL/v1/sandboxes/$id" >/dev/null && echo "removed $id"
    done
  fi
  for p in "${pids[@]}"; do kill "$p" 2>/dev/null; done
  wait 2>/dev/null
  left=$(podman ps -a --filter label=coalesce.project=shed --format '{{.Names}}')
  [ -n "$left" ] && echo "LEFT OVER containers: $left"
  if [ "$keep" = 1 ]; then echo "logs and data kept in $W"; else rm -rf "$W"; fi
}
trap cleanup EXIT
trap 'exit 130' INT TERM

# ---------- coalesce: a throwaway server ----------
say "coalesce server on 127.0.0.1:$PORT_COALESCE (scratch: $W)"
admin=$("$COALESCE_BIN" admin init --data "$W/data" --handle ilias --name Ilias | tail -1)
"$COALESCE_BIN" serve --data "$W/data" --listen "127.0.0.1:$PORT_COALESCE" >"$W/server.log" 2>&1 &
pids+=($!)
printf 'server = "http://127.0.0.1:%s"\ntoken = "%s"\nproject = "shed"\n' "$PORT_COALESCE" "$admin" >"$W/ilias.toml"
chmod 600 "$W/ilias.toml"
for _ in $(seq 50); do co whoami >/dev/null 2>&1 && break; sleep 0.2; done
co project create shed --name "Shed (end-to-end)" >/dev/null
co principal add claude --kind agent --name Claude --sponsor ilias >/dev/null
# The agent's profile, set once the control plane says which models it has.
set_profile() {
  co profile set e2e --agent claude --image "$IMAGE" --permissions ask "${open_egress[@]}" ${1:+--model "$1"} >/dev/null
}
co member set claude member >/dev/null
# The project's repository: a bare one here, with a README on main. The
# host mirrors it, seeds the sandbox, and pushes the agent's branch to it.
git init -q --bare -b main "$W/origin.git"
git clone -q "$W/origin.git" "$W/seed" 2>/dev/null
(cd "$W/seed" && git checkout -q -b main && printf '# The shed\n' > README.md && git add README.md \
  && git -c user.name=ilias -c user.email=ilias@example.com commit -qm "The shed" && git push -q origin main)
co project set --repository "$W/origin.git" --branch main >/dev/null
bot=$(co token create --for claude)
printf 'server = "http://127.0.0.1:%s"\ntoken = "%s"\nproject = "shed"\n' "$PORT_COALESCE" "$bot" >"$W/agent.toml"
chmod 600 "$W/agent.toml"

# ---------- abscind: the control plane ----------
say "abscind control plane on 127.0.0.1:$PORT_CONTROL"
mkdir -p "$W/control"
(cd "$ABSCIND_DIR" && CLAUDE_CODE_OAUTH_TOKEN="$(cat "$token_file")" exec "$CONTROL_BIN" --port "$PORT_CONTROL" --state-dir "$W/control") \
  >"$W/control.log" 2>&1 &
pids+=($!)
for _ in $(seq 50); do [ -s "$W/control/token" ] && ctl "http://127.0.0.1:$PORT_CONTROL/v1/info" >/dev/null 2>&1 && break; sleep 0.2; done
info=$(ctl "http://127.0.0.1:$PORT_CONTROL/v1/info") || { echo "control plane did not start:"; cat "$W/control.log"; exit 1; }
echo "$info"
[ "$(jq -r .imageExists <<<"$info")" = true ] || { echo "the control plane's image does not exist"; exit 1; }
jq -e '.credentials | index("CLAUDE_CODE_OAUTH_TOKEN")' <<<"$info" >/dev/null || { echo "CLAUDE_CODE_OAUTH_TOKEN not supplied"; exit 1; }
# The least egress any sandbox gets: "hosts" is fine (each sandbox is
# created with require: allowlist); another value needs the profile's
# open egress.
open_egress=()
case "$(jq -r .egress <<<"$info")" in allowlist | hosts) ;; *) open_egress=(--open-egress) ;; esac
say "control plane checks"
proto=$(jq -r '.protocol // empty' <<<"$info")
if [ -n "$proto" ]; then
  expect "control and its image speak one protocol ($proto)" '[ "$(jq -r .imageProtocol <<<"$info")" = "$proto" ]'
  expect "our image carries it ($IMAGE)" \
    '[ "$(podman image inspect --format "{{index .Config.Labels \"abscind.protocol\"}}" "$IMAGE")" = "$proto" ]'
else
  echo "NOTE    this control plane has no protocol check (before abscind kwpqfkf4)"
fi
# Its credential works: it lists Claude's models from the API (a few
# seconds after start).
for _ in $(seq 30); do
  info=$(ctl "http://127.0.0.1:$PORT_CONTROL/v1/info")
  [ "$(jq -r '.agents[]? | select(.name == "claude") | .modelsSource' <<<"$info")" = api ] && break
  sleep 1
done
expect "control's credential works (models listed from the API)" \
  '[ "$(jq -r ".agents[]? | select(.name == \"claude\") | .modelsSource" <<<"$info")" = api ]'
models=$(jq -r '.agents[]? | select(.name == "claude") | .models[]?.id' <<<"$info")
echo "models: $(echo $models)"
[ -n "$MODEL" ] || MODEL=$(grep -i haiku <<<"$models" | head -1 || true)
other_model=$(grep -ix sonnet <<<"$models" || grep -iv -e haiku -e '^default$' <<<"$models" | grep -vxF "$MODEL" | head -1 || true)
echo "the profile's model: ${MODEL:-the agent default}${other_model:+; --switch-model goes to $other_model}"

# ---------- the agent's profile ----------
set_profile "$MODEL"
co principal set claude --profile e2e >/dev/null
co profile show e2e

# ---------- the host ----------
start_host() {
  # Its state and its mirror of the repository in the scratch directory too.
  # Sandboxes, permissions, image and model: from its profile.
  COALESCE_CONFIG=$W/agent.toml XDG_STATE_HOME=$W/state "$COALESCE_BIN" agent host \
    --control "http://127.0.0.1:$PORT_CONTROL" --control-token-file "$W/control/token" \
    >>"$W/host.log" 2>&1 &
  host_pid=$!
}
say "agent host (log: $W/host.log)"
: >"$W/host.log"
start_host
tail -n +1 -F "$W/host.log" 2>/dev/null | sed -u 's/^coalesce agent host: /[host] /' &
tail_pid=$!

# ---------- the task ----------
cat >"$W/task.md" <<'EOF'
An end-to-end check of coalesce with Claude in an abscind sandbox.

1. Ask your sponsor, with the `ask` tool, which colour the shed should be painted. Offer three colours as choices.
2. Once answered, run these two commands in a shell, exactly as written (each needs a permission; COLOUR is the colour chosen, in lower case):
   - `cd /workspace && printf '%s\n' COLOUR > colour.txt && git add colour.txt && git commit -qm "Paint the shed" && git log --oneline | wc -l`
   - `curl -sS -m 20 -o /dev/null -w '%{http_code}\n' https://www.iana.org/ || echo refused`
   If one is rejected or fails, do not work around it: say so in the note.
3. Post a note with the colour chosen and each command's output.
4. Complete the task.
EOF
task=$(co task new --title "Paint the shed" --description-file "$W/task.md" --owner claude | awk '{print $1}')
say "task $task"
if [ "$auto" = 0 ]; then
  echo "Answer the questions on the web UI: http://127.0.0.1:$PORT_COALESCE (sign in with the API token below),"
  echo "or: COALESCE_CONFIG=$W/ilias.toml $COALESCE_BIN post $task --kind message --body CHOICE"
  echo "API token for the web UI: $admin"
fi

# ---------- the sandbox, observed from outside ----------
sandbox_record() { ctl "http://127.0.0.1:$PORT_CONTROL/v1/sandboxes?label=coalesce.project=shed" | jq -c '.sandboxes[0] // empty'; }
container_id() { podman inspect --format '{{.Id}}' "$1" 2>/dev/null || true; }
sandbox="" first_container="" suspended_seen=0 credential_checked=0 switched=0

# The credential: a placeholder inside (shaped like a token, compared by
# hash with the real one outside, never printed nor passed in).
check_credential() {
  local id=$1 inside real shape
  inside=$(podman exec "$id" sh -c 'printenv CLAUDE_CODE_OAUTH_TOKEN' 2>/dev/null | sha256sum | cut -c1-64)
  real=$(tr -d '\n' <"$token_file" | sha256sum | cut -c1-64)
  shape=$(podman exec "$id" sh -c 'v=$CLAUDE_CODE_OAUTH_TOKEN; case $v in sk-ant-oat01-*) echo shaped;; *) echo other;; esac' 2>/dev/null || true)
  expect "the sandbox holds a placeholder, not the credential" '[ -n "$inside" ] && [ "$inside" != "$real" ]'
  expect "the placeholder is shaped like a token" '[ "$shape" = shaped ]'
  expect "the record's egress is allowlist" '[ "$(sandbox_record | jq -r .egress)" = allowlist ]'
}

observe_sandbox() {
  local r state susp
  r=$(sandbox_record)
  [ -n "$r" ] || return 0
  state=$(jq -r .state <<<"$r"); susp=$(jq -r '.suspended // empty' <<<"$r")
  if [ -z "$sandbox" ]; then
    sandbox=$(jq -r .id <<<"$r")
    say "sandbox $sandbox (image $(jq -r .image <<<"$r"), model $(jq -r '.model // "default"' <<<"$r"))"
    expect "the sandbox runs the profile's image" '[ "$(jq -r .image <<<"$r")" = "$IMAGE" ]'
    [ -n "$MODEL" ] && expect "the sandbox starts on the profile's model ($MODEL)" '[ "$(jq -r .model <<<"$r")" = "$MODEL" ]'
  fi
  if [ "$state" = running ] && [ -z "$susp" ]; then
    local cid; cid=$(container_id "$sandbox")
    [ -z "$first_container" ] && first_container=$cid
    if [ "$credential_checked" = 0 ]; then credential_checked=1; check_credential "$sandbox"; fi
    if [ "$suspended_seen" = 1 ]; then
      suspended_seen=2
      say "resumed"
      expect "resumed: the same container (not recreated)" '[ "$cid" = "$first_container" ]'
    fi
  fi
  if [ "$suspended_seen" = 0 ] && [ "$susp" = stop ]; then
    suspended_seen=1
    say "suspended while the question waits (state $state)"
    expect "suspended: stopped (exited)" '[ "$state" = exited ]'
    expect "suspended: the container kept" '[ "$(container_id "$sandbox")" = "$first_container" ]'
  fi
}

# ---------- follow the board ----------
shown=0 answered="" restarted=0 deadline=$((SECONDS + TIMEOUT))
while :; do
  [ $SECONDS -lt $deadline ] || { say "TIMEOUT after ${TIMEOUT}s"; exit 1; }
  log=$(co log "$task" 2>/dev/null || true)
  n=$(printf '%s\n' "$log" | wc -l)
  if [ "$n" -gt "$shown" ]; then printf '%s\n' "$log" | tail -n $((n - shown)) | sed 's/^/[board] /'; shown=$n; fi
  kill -0 "$host_pid" 2>/dev/null || { say "the host exited"; tail -20 "$W/host.log"; exit 1; }
  observe_sandbox
  view=$(co task show "$task" --json)
  status=$(jq -r '.effective_status // .task.status // .status' <<<"$view")
  [ "$status" = done ] || [ "$status" = cancelled ] && { say "task $status"; break; }
  waiting=$(jq -c '(.waiting // .task.waiting) // empty' <<<"$view")
  if [ -n "$waiting" ] && [ "$(jq -r '.turn' <<<"$waiting")" = on ] && jq -e '.on | index("ilias")' <<<"$waiting" >/dev/null; then
    since=$(jq -r .since <<<"$waiting")
    if [ "$since" != "$answered" ]; then
      choices=$(jq -r '.choices | join(" | ")' <<<"$waiting")
      permission=$(jq -r '[.choices[] | select(test("^allow"; "i"))][0] // empty' <<<"$waiting")
      if [ "$restart" = 1 ] && [ "$restarted" = 0 ] && [ -n "$permission" ]; then
        say "restarting the host while the permission question is pending"
        kill "$host_pid"; wait "$host_pid" 2>/dev/null || true
        sleep 2
        start_host
        restarted=1
        sleep 10
      fi
      if [ "$auto" = 1 ]; then
        # The colour question suspends the sandbox: let it, before answering.
        if [ -z "$permission" ] && [ "$suspended_seen" = 0 ]; then
          say "waiting for the suspension before answering"
          for _ in $(seq 60); do observe_sandbox; [ "$suspended_seen" = 1 ] && break; sleep 2; done
        fi
        pick=${permission:-$(jq -r '.choices[0] // "Green"' <<<"$waiting")}
        say "answering: $pick (choices: $choices)"
        # The model switch: while suspended, before the answer, so that
        # the resumed session's next turn runs on it (the host reads its
        # profile every 30 s: wait until it has).
        if [ "$switch_model" = 1 ] && [ "$switched" = 0 ] && [ -n "$other_model" ] && [ -z "$permission" ]; then
          say "switching the profile's model to $other_model"
          set_profile "$other_model"
          switched=1
          for _ in $(seq 45); do grep -q "profile e2e: model $other_model" "$W/host.log" && break; sleep 1; done
        fi
        co post "$task" --kind message --body "$pick" >/dev/null
      else
        say "waiting on you: choices $choices"
      fi
      answered=$since
    fi
  fi
  sleep 3
done

# ---------- what happened ----------
# The host exports and pushes a done task's work after the turn in which
# it was completed ends: wait for that (or its failure) before checking.
for _ in $(seq 120); do
  grep -qE "pushed coalesce/$task|$task: export|Push failed|Export failed" "$W/host.log" && break
  co log "$task" 2>/dev/null | grep -qE "The work is pushed|No work to push|Push failed|Export failed" && break
  sleep 1
done
say "summary"
check() { if grep -q "$2" "$W/host.log"; then ok "$1"; else missing "$1"; fi; }
check_control() { if grep -q "$2" "$W/control.log"; then ok "$1"; else missing "$1"; fi; }
check "sandbox created and attached" "attached to sandbox"
check "suspended while the question waited (abscind's suspend)" "suspended (stopped, volumes kept)"
check_control "control: suspended (stop)" ": suspended (stop)"
check "resumed, not recreated" ": resumed"
check_control "control: resumed" ": resumed"
expect "seen suspended, then the same container running again" '[ "$suspended_seen" = 2 ]'
check "the same conversation resumed after the suspension" "session .* resumed"
if [ "$switch_model" = 1 ]; then
  if [ "$switched" = 1 ]; then
    check "the host switched the session's model" "model $other_model (was"
    if ctl "http://127.0.0.1:$PORT_CONTROL/v1/sandboxes/$sandbox/logs?tail=400" 2>/dev/null | grep -q "model $other_model"; then
      ok "the adapter respawned on $other_model"
    else missing "the adapter respawned on $other_model"; fi
  else echo "NOTE    the model was not switched (no other model listed, or the question came last)"; fi
fi
# The refused host: a problem on the record (control reads the proxy's log
# a few seconds late).
for _ in $(seq 30); do
  ctl "http://127.0.0.1:$PORT_CONTROL/v1/sandboxes/$sandbox" 2>/dev/null | jq -e '.problems[]? | select(.kind == "egress-refused" or (.id // "" | startswith("egress-refused")))' >/dev/null && break
  grep -q "problem egress-refused" "$W/control.log" && break
  sleep 1
done
check_control "the refused host became a problem" "problem egress-refused"
co log "$task" | grep -qi "Sandbox.*www.iana.org" && ok "the refusal said on the task" || missing "the refusal said on the task"
if grep -q "model-credential-rejected" "$W/control.log"; then missing "no model-credential-rejected problem"; else ok "no model-credential-rejected problem"; fi
# The proxy terminated the model API's TLS and the calls succeeded (its log
# holds no header values).
proxy="abscind-proxy-$(printf 'proxy\0%s' "$(realpath "$W/control")" | b2sum -l 256 | cut -c1-12)"
proxy_log=$(podman logs "$proxy" 2>&1 || true)
expect "the proxy terminated api.anthropic.com" 'grep -q "terminate .* api.anthropic.com:443" <<<"$proxy_log"'
expect "the model calls went through it (200)" 'grep -q "api.anthropic.com: POST /v1/messages 200" <<<"$proxy_log"'

echo "$(grep -c "permission asked" "$W/host.log") permission question(s) on the board (2 expected), $(grep -c "permission answered" "$W/host.log") answered"
[ "$restart" = 1 ] && check "restart: session still live" "still live in its agent"
co log "$task" | grep -q "^--- .* claude (note)" && ok "note by claude" || missing "note by claude"
check "the code seeded in the sandbox" "the code is in its sandbox"
if git -C "$W/origin.git" ls-tree --name-only "refs/heads/coalesce/$task" 2>/dev/null | grep -q colour.txt; then
  ok "branch coalesce/$task pushed, with colour.txt ($(git -C "$W/origin.git" show "refs/heads/coalesce/$task:colour.txt"))"
else missing "branch coalesce/$task pushed with colour.txt"; fi
co log "$task" | grep -q "The work is pushed" && ok "push said on the task" || missing "push note on the task"
co task show "$task" | grep -q "status: *done" && ok "task done" || missing "task done"
# Claude's own record: resuming continues one transcript; a fresh session
# would have started a second one (on the agent volume, read with a
# throwaway container of the same image).
image=$(jq -r .image <<<"$info")
for id in $(ctl "http://127.0.0.1:$PORT_CONTROL/v1/volumes?label=coalesce.project=shed" | jq -r '.volumes[].id' | sort -u); do
  files=$(podman run --rm --entrypoint sh -v "$id-claude:/c:ro" "$image" -c 'ls /c/projects/-workspace/*.jsonl 2>/dev/null | wc -l' 2>/dev/null || echo "?")
  if [ "$files" = 1 ]; then ok "one Claude transcript in $id (the conversation continued)"
  else missing "one Claude transcript in $id ($files found)"; fi
done
sleep 5
[ -z "$(ctl "http://127.0.0.1:$PORT_CONTROL/v1/sandboxes?label=coalesce.project=shed" | jq -r '.sandboxes[].id')" ] \
  && ok "sandbox removed after the session closed" || echo "NOTE    sandbox still there (removed at cleanup)"
say "$failures check(s) missing"
[ "$failures" = 0 ]
