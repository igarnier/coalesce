#!/bin/sh
# Install a new coalesce binary for the server run by coalesce.service, as
# root: sudo coalesce-update BINARY (README, "As a service").
#
# The new binary first reads every project's store, as the server's user. Then
# it replaces the current one and the server is restarted. If the server does
# not answer, the previous binary is put back. The binary is never run as root.
set -eu

bin=/usr/local/bin/coalesce
data=/var/lib/coalesce
url=http://127.0.0.1:7777/api

die() { echo "coalesce-update: $*" >&2; exit 1; }

# Start the server anew. A binary that crashes at once uses up the starts that
# systemd allows in a while, and the next start would be refused: the count is
# cleared first.
restart() {
  systemctl stop coalesce || true
  systemctl reset-failed coalesce 2>/dev/null || true
  systemctl start coalesce || true
}

# Whether the server answers, within 30 s.
answers() {
  end=$(($(date +%s) + 30))
  while [ "$(date +%s)" -lt "$end" ]; do
    if systemctl is-active --quiet coalesce && curl -fs --max-time 2 -o /dev/null "$url"; then return 0; fi
    sleep 1
  done
  return 1
}

validate() { runuser -u coalesce -- "$1" admin validate --data "$data" --project "$2" 2>&1; }

[ $# -eq 1 ] || die "usage: coalesce-update BINARY"
[ "$(id -u)" -eq 0 ] || die "run it as root (sudo)"
[ -f "$1" ] || die "no such file: $1"
[ -f "$bin" ] || die "$bin is not there: see README for the first installation"

# A copy where the server's user can run it (not in a home directory).
install -o root -g root -m 755 "$1" "$bin.new"
cd / # the server's user cannot enter the operator's directory

for project in "$data"/projects/*/; do
  [ -d "$project" ] || continue # no project yet
  id=$(basename "$project")
  if out=$(validate "$bin.new" "$id"); then continue; fi
  printf '%s\n' "$out" >&2
  # A store that is broken already must not stop the update that may mend it.
  if validate "$bin" "$id" >/dev/null; then
    rm -f "$bin.new"
    die "the new binary does not accept the store of $id, which the current one does: nothing changed"
  fi
  echo "coalesce-update: warning: the store of $id is broken for the current binary too: going on" >&2
done

cp -p "$bin" "$bin.old"
mv "$bin.new" "$bin"
restart
if answers; then
  echo "updated; the previous binary is $bin.old"
else
  mv "$bin.old" "$bin"
  restart
  if answers; then die "the server did not answer with the new binary: the previous one is back (see journalctl -u coalesce)"
  else die "the server answers with neither binary, and the previous one is in place: see journalctl -u coalesce"; fi
fi
