#!/bin/sh
# Move the data of a server run as a person's own user to the server run by
# coalesce.service, as root, once that person's server is stopped:
# sudo dev/server/move.sh DIR (README, "As a service").
#
# DIR is copied and the copy checked before anything else changes. Then DIR is
# renamed DIR.old, so that the earlier server cannot serve it by mistake, and
# the new server is started.
set -eu

bin=/usr/local/bin/coalesce
data=/var/lib/coalesce
unit=/etc/systemd/system/coalesce.service
url=http://127.0.0.1:7777/api

die() { echo "move.sh: $*" >&2; exit 1; }

[ $# -eq 1 ] || die "usage: move.sh DIR"
[ "$(id -u)" -eq 0 ] || die "run it as root (sudo)"
[ -f "$1/registry.json" ] || die "$1 is not a server's data directory"
old=$(realpath "$1")
[ -x "$bin" ] && [ -f "$unit" ] && id coalesce >/dev/null 2>&1 || die "the user, $bin or $unit is not there: see README for the setup"
[ ! -e "$data" ] || die "$data exists already: nothing done"
[ ! -e "$old.old" ] || die "$old.old exists already: nothing done"
if lslocks -n -o PATH | grep -qxF "$old/lock"; then die "a server is running on $old: stop it first (systemctl --user disable --now coalesce)"; fi
if curl -s --max-time 2 -o /dev/null "$url"; then die "something answers at $url: stop it first"; fi

# Until the rename below, a failure leaves the earlier server as it was.
[ ! -e "$data.new" ] || die "$data.new exists, from something else: nothing done"
trap 'rm -rf /var/lib/coalesce.new; echo "move.sh: failed, nothing changed: the earlier server can be started again (systemctl --user enable --now coalesce)" >&2' EXIT
cp -a "$old" "$data.new"
chown -R coalesce:coalesce "$data.new"
cd / # the server's user cannot enter the operator's directory
for project in "$data.new"/projects/*/; do
  [ -d "$project" ] || continue # no project
  id=$(basename "$project")
  if out=$(runuser -u coalesce -- "$bin" admin validate --data "$data.new" --project "$id" 2>&1); then echo "$id: ok"
  else printf '%s: %s\n' "$id" "$out" >&2; exit 1; fi
done
mv "$data.new" "$data"
mv "$old" "$old.old" || { mv "$data" "$data.new"; exit 1; }
trap - EXIT

systemctl enable --now coalesce || true
end=$(($(date +%s) + 30))
while [ "$(date +%s)" -lt "$end" ]; do
  if systemctl is-active --quiet coalesce && curl -fs --max-time 2 -o /dev/null "$url"; then
    echo "moved to $data, and the server answers; the earlier data is in $old.old"
    exit 0
  fi
  sleep 1
done
die "the data is in $data, but the server does not answer: see journalctl -u coalesce, or README for going back"
