#!/bin/sh
# What an image of dev/sandbox holds (3abqfb18): its inputs (the labels),
# then its Debian and opam packages with their versions. Two builds from
# one commit must print the same (diff them). Warns when its Debian
# snapshot is older than MAX_AGE_DAYS (default 60): no security update
# reaches the image until the snapshot is bumped. Stops if a control plane
# given (CONTROL, below) speaks another interface than the image.
set -eu
image=${1:-localhost/abscind-coalesce-dev:latest}
label() { podman image inspect --format "{{index .Config.Labels \"$1\"}}" "$image"; }
for l in coalesce.sandbox.base coalesce.sandbox.apt-snapshot coalesce.sandbox.opam-repository coalesce.sandbox.lock abscind.protocol abscind.agents; do
  echo "label $l=$(label "$l")"
done
# With CONTROL (a control plane's URL) and CONTROL_TOKEN_FILE: its interface
# against this image's, which must be equal for it to take the image.
if [ -n "${CONTROL:-}" ]; then
  [ -r "${CONTROL_TOKEN_FILE:?CONTROL_TOKEN_FILE is needed with CONTROL}" ] || { echo "cannot read $CONTROL_TOKEN_FILE" >&2; exit 1; }
  token=$(cat "$CONTROL_TOKEN_FILE")
  # The header on stdin: never in curl's arguments, which any user can read.
  info=$(printf 'authorization: Bearer %s\n' "$token" | curl -sf -H @- "$CONTROL/v1/info") \
    || { echo "control plane at $CONTROL: no answer, or refused" >&2; exit 1; }
  theirs=$(printf '%s' "$info" | jq -r '.protocol // "none"')
  echo "control $CONTROL protocol=$theirs"
  [ "$theirs" = "$(label abscind.protocol)" ] || { echo "the control plane speaks $theirs, this image $(label abscind.protocol): it would be refused" >&2; exit 1; }
fi
snapshot=$(label coalesce.sandbox.apt-snapshot)
case $snapshot in
  [0-9]*T*Z)
    d=$(echo "$snapshot" | sed -E 's/^([0-9]{4})([0-9]{2})([0-9]{2})T.*/\1-\2-\3/')
    age=$(( ($(date +%s) - $(date -d "$d" +%s)) / 86400 ))
    if [ "$age" -gt "${MAX_AGE_DAYS:-60}" ]; then
      echo "warning: Debian snapshot $snapshot is $age days old: bump APT_SNAPSHOT in dev/sandbox/build.sh" >&2
    fi ;;
  *) echo "warning: no Debian snapshot label: built before 3abqfb18?" >&2 ;;
esac
podman run --rm --entrypoint sh "$image" -c \
  'dpkg-query -W -f "deb \${Package} \${Version}\n" | sort; opam list --columns=name,version --color=never 2>/dev/null | grep -v "^#" | sed -E "s/^/opam /; s/ +/ /g"'
