#!/bin/sh
# Build localhost/abscind-coalesce-dev:latest (dev/sandbox/Containerfile) on
# abscind's current agent image, pinned by its image id.
#
# abscind's control refuses an image whose abscind.protocol label (the
# interface between control and the image's agentd) is not its own; ours
# inherits the label from abscind's image. So rebuild this image after
# each new abscind image, at least when its protocol changes.
set -eu
cd "$(dirname "$0")/../.."
base=$(podman image inspect --format '{{.Id}}' localhost/abscind-agent:latest)
protocol=$(podman image inspect --format '{{index .Config.Labels "abscind.protocol"}}' "$base" 2>/dev/null || true)
echo "base: localhost/abscind-agent:latest = $base (protocol ${protocol:-none})"
if [ -z "$protocol" ] || [ "$protocol" = "<no value>" ]; then
  echo "warning: abscind's image has no abscind.protocol label: a control plane with version checks will refuse this image; rebuild abscind's image first" >&2
fi
podman build --build-arg BASE="$base" -t localhost/abscind-coalesce-dev:latest -f dev/sandbox/Containerfile .
echo "built localhost/abscind-coalesce-dev:latest, protocol ${protocol:-none}"
