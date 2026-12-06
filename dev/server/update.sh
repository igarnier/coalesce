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

# Whether the server answers, within 30 s.
answers() {
  for _ in $(seq 30); do
    if systemctl is-active --quiet coalesce && curl -fsS -o /dev/null "$url" 2>/dev/null; then return 0; fi
    sleep 1
  done
  return 1
}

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
  if ! out=$(runuser -u coalesce -- "$bin.new" admin validate --data "$data" --project "$id" 2>&1); then
    printf '%s\n' "$out" >&2
    rm -f "$bin.new"
    die "the new binary does not accept the store of $id: nothing changed"
  fi
done

cp -p "$bin" "$bin.old"
mv "$bin.new" "$bin"
systemctl restart coalesce || true
if answers; then
  echo "updated; the previous binary is $bin.old"
else
  mv "$bin.old" "$bin"
  systemctl restart coalesce || true
  if answers; then die "the server did not answer with the new binary: the previous one is back (see journalctl -u coalesce)"
  else die "the server answers with neither binary: see journalctl -u coalesce"; fi
fi
