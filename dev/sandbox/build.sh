#!/bin/sh
# Build localhost/abscind-coalesce-dev:latest (dev/sandbox/Containerfile) on
# abscind's current agent image, pinned by its image id, with every other
# input pinned here (3abqfb18; dev/sandbox/README.md says how to bump them).
# TAG overrides the tag (e.g. to compare two builds); NO_CACHE=1 builds
# afresh.
#
# abscind's control refuses an image whose abscind.protocol label (the
# interface between control and the image's agentd) is not its own; ours
# inherits the label from abscind's image. So rebuild this image after
# each new abscind image, at least when its protocol changes.
set -eu
cd "$(dirname "$0")/../.."

# Debian's archive at this date (snapshot.debian.org): when the base's
# packages were last installed, when last bumped (README.md says how to
# find it).
APT_SNAPSHOT=20261208T200320Z
# opam-repository at this commit, and its GitHub tarball's sha256.
OPAM_REPO_COMMIT=d7820b76e9e4359f87fecaf673192ee4da296b54
OPAM_REPO_SHA256=75e03fbf4213bb5b7c348bf5142525249d6119481aae34e38bead7b669eff58a

tag=${TAG:-localhost/abscind-coalesce-dev:latest}
# abscind's image with Claude (one image per agent since its yp755r7g).
from=localhost/abscind-agent-claude:latest
base=$(podman image inspect --format '{{.Id}}' "$from")
protocol=$(podman image inspect --format '{{index .Config.Labels "abscind.protocol"}}' "$base" 2>/dev/null || true)
agents=$(podman image inspect --format '{{index .Config.Labels "abscind.agents"}}' "$base" 2>/dev/null || true)
echo "base: $from = $base (protocol ${protocol:-none}, agents ${agents:-none})"
case ",$agents," in
  *,claude,*) ;;
  *) echo "$from has no claude (abscind.agents: ${agents:-none}): control would refuse a sandbox of this image for it" >&2; exit 1 ;;
esac
if [ -z "$protocol" ] || [ "$protocol" = "<no value>" ]; then
  echo "warning: abscind's image has no abscind.protocol label: a control plane with version checks will refuse this image; rebuild abscind's image first" >&2
fi
# The base's own snapshot: ours older or newer mixes two archives' states.
base_snapshot=$(podman run --rm --entrypoint sh "$base" -c \
  "sed -n 's|^# http://snapshot.debian.org/archive/debian/\([0-9TZ]*\)\$|\\1|p' /etc/apt/sources.list.d/debian.sources" 2>/dev/null | head -n 1 || true)
if [ -n "$base_snapshot" ] && [ "$base_snapshot" != "$APT_SNAPSHOT" ]; then
  echo "warning: the base was built from Debian's snapshot $base_snapshot, this image pins $APT_SNAPSHOT: bump APT_SNAPSHOT in $0" >&2
fi
lock=$(sha256sum coalesce.opam.locked | cut -d ' ' -f 1)
podman build ${NO_CACHE:+--no-cache} \
  --build-arg BASE="$base" \
  --build-arg APT_SNAPSHOT="$APT_SNAPSHOT" \
  --build-arg OPAM_REPO_COMMIT="$OPAM_REPO_COMMIT" \
  --build-arg OPAM_REPO_SHA256="$OPAM_REPO_SHA256" \
  --build-arg LOCK_SHA256="$lock" \
  -t "$tag" -f dev/sandbox/Containerfile .
echo "built $tag, protocol ${protocol:-none}"
