#!/bin/sh
# Record the exact versions installed in the local switch into
# coalesce.opam.locked, which scripts/bootstrap.sh then reproduces.
#
# opam lock flattens the dependencies of the switch it runs in, dropping
# their platform filters: locked on Linux, it pins Linux-only packages
# (eio_main's io_uring backend) unconditionally, and the lock cannot be
# installed elsewhere (macOS). Those are left out of the lock: eio_main,
# pinned, requires eio_linux of its own version on Linux anyway, and uring
# follows eio_linux's bounds. (Keeping them with `os = "linux"` filters
# fails with some opam versions: "Undefined boolean filter value".)
set -eu
cd "$(dirname "$0")/.."
eval "$(opam env --switch=. --set-switch)"
opam lock . --yes
LINUX_ONLY="eio_linux uring"
for p in $LINUX_ONLY; do
  sed -i.bak "/^  \"$p\" {/d" coalesce.opam.locked
done
rm -f coalesce.opam.locked.bak
echo "==> Wrote coalesce.opam.locked"
