#!/bin/sh
# Record the exact versions installed in the local switch into
# coalesce.opam.locked, which scripts/bootstrap.sh then reproduces.
#
# opam lock flattens the dependencies of the switch it runs in, dropping
# their platform filters: locked on Linux, it pins Linux-only packages
# (eio_main's io_uring backend) unconditionally, and the lock cannot be
# installed elsewhere (macOS). Those get their filter back here.
set -eu
cd "$(dirname "$0")/.."
eval "$(opam env --switch=. --set-switch)"
opam lock . --yes
# Linux-only: eio_main uses eio_linux (io_uring, through uring) on Linux
# and eio_posix elsewhere.
LINUX_ONLY="eio_linux uring"
for p in $LINUX_ONLY; do
  sed -i.bak -E "s/^(  \"$p\" \{= \"[^\"]*\")\}/\1 \& os = \"linux\"}/" coalesce.opam.locked
done
rm -f coalesce.opam.locked.bak
echo "==> Wrote coalesce.opam.locked"
