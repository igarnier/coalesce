#!/bin/sh
# Record the exact versions installed in the local switch into
# coalesce.opam.locked, which scripts/bootstrap.sh then reproduces.
set -eu
cd "$(dirname "$0")/.."
eval "$(opam env --switch=. --set-switch)"
opam lock . --yes
echo "==> Wrote coalesce.opam.locked"
