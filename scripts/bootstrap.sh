#!/bin/sh
# Build the development environment from scratch: a local opam switch in
# ./_opam with every dependency of coalesce.opam, then build and test.
#
# Idempotent: re-run it after dependencies change.
#
#   scripts/bootstrap.sh            # versions from coalesce.opam.locked if present
#   UNLOCKED=1 scripts/bootstrap.sh # latest versions allowed by coalesce.opam
#
# System requirements: opam >= 2.1 (tested with 2.6), git, node (JS tests), libargon2 (with
# its headers: Debian libargon2-dev, Arch argon2).
set -eu

cd "$(dirname "$0")/.."

OCAML_VERSION=${OCAML_VERSION:-5.3.0}

for tool in opam git node; do
  command -v "$tool" >/dev/null 2>&1 || { echo "error: $tool not found" >&2; exit 1; }
done

# opam: 2.1 at least (local switches with --locked and --working-dir);
# tested with 2.6. Older versions refuse; versions below the tested one
# only warn, since their behaviour may differ (it did for lock files).
OPAM_MIN=2.1
OPAM_TESTED=2.6
opam_version=$(opam --version 2>/dev/null | sed 's/[~+-].*//')
version_lt() { # $1 < $2, comparing major.minor
  a_major=${1%%.*}; a_rest=${1#*.}; a_minor=${a_rest%%.*}
  b_major=${2%%.*}; b_rest=${2#*.}; b_minor=${b_rest%%.*}
  [ "$a_major" -lt "$b_major" ] || { [ "$a_major" -eq "$b_major" ] && [ "$a_minor" -lt "$b_minor" ]; }
}
if version_lt "$opam_version" "$OPAM_MIN"; then
  echo "error: opam $opam_version is too old: coalesce needs opam >= $OPAM_MIN (tested with $OPAM_TESTED)" >&2
  exit 1
elif version_lt "$opam_version" "$OPAM_TESTED"; then
  echo "warning: opam $opam_version is older than the version tested ($OPAM_TESTED); if the install fails, upgrade opam first" >&2
fi

if [ ! -d _opam ]; then
  echo "==> Creating local switch with OCaml $OCAML_VERSION"
  opam switch create . "ocaml-base-compiler.$OCAML_VERSION" --no-install --yes
fi

eval "$(opam env --switch=. --set-switch)"

# coalesce.opam is generated from dune-project; regenerate it first so that
# opam sees dependency changes (needs dune, so not on the very first run).
if [ -n "${UNLOCKED:-}" ] && command -v dune >/dev/null 2>&1; then
  dune build @install >/dev/null 2>&1 || true
  dune promote >/dev/null 2>&1 || true
fi

if [ -f coalesce.opam.locked ] && [ -z "${UNLOCKED:-}" ]; then
  echo "==> Installing locked dependencies"
  opam install . --deps-only --with-test --with-doc --locked --working-dir --yes
else
  echo "==> Installing dependencies"
  opam install . --deps-only --with-test --with-doc --working-dir --yes
fi

echo "==> Building and testing"
dune build @install @runtest

echo "==> Done. Enter the environment with: eval \$(opam env --switch=. --set-switch)"
