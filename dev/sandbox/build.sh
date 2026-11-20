#!/bin/sh
# Build localhost/abscind-coalesce-dev:latest (dev/sandbox/Containerfile) on
# abscind's current agent image, pinned by its image id.
set -eu
cd "$(dirname "$0")/../.."
base=$(podman image inspect --format '{{.Id}}' localhost/abscind-agent:latest)
echo "base: localhost/abscind-agent:latest = $base"
podman build --build-arg BASE="$base" -t localhost/abscind-coalesce-dev:latest -f dev/sandbox/Containerfile .
