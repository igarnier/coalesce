# The coalesce development sandbox image

`localhost/abscind-coalesce-dev:latest`: abscind's agent image plus the
toolchain coalesce builds and tests with (OCaml 5.3, the locked opam
dependencies, node, the build tools), for agents working on coalesce in a
sandbox. A sandbox's egress does not reach opam's repositories, so all of
it is installed when the image is built. Build it with
`dev/sandbox/build.sh`, then run the host with
`--image localhost/abscind-coalesce-dev:latest`.

## The sandbox is the boundary, not the image

A pinned image is about knowing what is in it, not about containing the
agent. What contains the agent is the sandbox: its egress, its own
volumes, no access to the host (abscind's guarantees). The image is inside
that boundary, like any image a sandbox runs.

The egress proxy, part of the boundary, runs from an image of its own,
`localhost/abscind-proxy:latest` (control's `--proxy-image`), never from a
sandbox's: don't point that option at this image or any other derived one.
Control's `--image` stays abscind's own too. This image is for the
sandboxes' spec (the host's `--image`, or a profile's).

## What the image trusts

Every input is pinned in `build.sh` and recorded as a label on the image
(`coalesce.sandbox.*`). `dev/sandbox/check.sh [IMAGE]` prints the labels,
then every Debian and opam package with its version. Two builds from one
commit, on one base, print the same.

The base is the exception: it is an input the build records, not one the
repository fixes. `build.sh` takes whatever `localhost/abscind-agent-claude:latest`
is on the machine at build time. Rebuilding on another base gives another
image, and the label says which.

- **abscind's agent image** (`coalesce.sandbox.base`, also `abscind.base`):
  the one tagged `localhost/abscind-agent-claude:latest` when `build.sh` ran
  (abscind's image with Claude: it has one per agent), recorded by its image
  id. Its label `abscind.agents` must name `claude`, and this image inherits
  it. It brings Debian bookworm, the agent itself
  (agentd, the adapters, `claude`, in `/opt/agent`), git and the CA
  certificates. What is in it is abscind's to pin. This image adds no agent
  software of its own.
- **Debian's archive at a date** (`coalesce.sandbox.apt-snapshot`):
  `https://snapshot.debian.org`, at `APT_SNAPSHOT`, for the build tools,
  opam, node and the libraries. Packages are checked by the archive's
  signatures, against the keys in the base image, not by hashes kept here.
- **opam-repository at a commit** (`coalesce.sandbox.opam-repository`):
  its GitHub tarball at `OPAM_REPO_COMMIT`, checked against
  `OPAM_REPO_SHA256`. It gives the packages' build instructions and the
  checksums their sources are checked against when downloaded. A source
  without a checksum fails the build (`OPAMREQUIRECHECKSUMS`). At that
  commit, every locked package with a source has one, and 15 have no
  source.
- **The lock** (`coalesce.sandbox.lock`, the sha256 of
  `coalesce.opam.locked`, checked during the build): which version of each
  opam package is installed, the compiler's (ocaml-base-compiler 5.3.0)
  included.
- **Nothing at run time**: the image fetches nothing once built.

The only other fetches are the packages' own sources: Debian's from the
snapshot, opam's from their upstream URLs, each checked as above.

## Bumping

The image gets **no security update** until `APT_SNAPSHOT` is bumped.
That is the price of a reproducible image. `check.sh` warns once the
snapshot is older than 60 days (`MAX_AGE_DAYS`).

Whoever rebuilds the image bumps what has moved:

- **after a new abscind image:** rebuild, with `APT_SNAPSHOT` at the time
  the base's packages were last installed, since mixing two archives' states
  is what to avoid (`apt` then refuses the build tools, whose `libc6` differs
  from the base's). abscind upgrades its base from the live archive, and
  records what it read in `/opt/agent/apt-updated`: per suite, its Release's
  `Date:`. Take a timestamp at which snapshot.debian.org has those dates
  (the line's clock is a good first try), and check each suite:
  `curl -sL https://snapshot.debian.org/archive/ARCHIVE/TIMESTAMP/dists/SUITE/InRelease | grep -m1 '^Date:'`,
  for `debian` with `bookworm` and `bookworm-updates`, and `debian-security`
  with `bookworm-security`. The versions to match
  are the base's own: abscind records them in `/opt/agent/apt-versions`, as
  `dpkg-query -W` gives them. The build's last step checks that it changed
  none of them, and fails naming those it did, or if the base has no such
  record;
- **at least every two months, or for a security fix:** a newer
  `APT_SNAPSHOT` (a `YYYYMMDDTHHMMSSZ` timestamp
  snapshot.debian.org has), preferably by rebuilding abscind's image first;
- **after `scripts/lock.sh`:** nothing to edit, since the lock's hash is
  computed. If a locked version is newer than `OPAM_REPO_COMMIT`'s
  repository, bump the commit (`git ls-remote
  https://github.com/ocaml/opam-repository refs/heads/master`) and its
  tarball's `sha256sum`;
- **if the tarball's check fails at an unchanged commit:** GitHub generates
  those archives and does not promise they stay byte-identical. Don't just
  paste the new hash. Clone opam-repository, check out `OPAM_REPO_COMMIT`,
  compare its tree with the new tarball's contents (`diff -r`), and only
  then update `OPAM_REPO_SHA256`.

To compare two builds: `TAG=localhost/abscind-coalesce-dev:a NO_CACHE=1
dev/sandbox/build.sh`, the same with `:b`, then `diff <(dev/sandbox/check.sh
…:a) <(dev/sandbox/check.sh …:b)`.

snapshot.debian.org is slower than the usual mirrors and sometimes
unavailable: a build failing in `apt-get update` may be the service, not
the Containerfile. Try again later.
