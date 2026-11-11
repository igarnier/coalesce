# coalesce

Hierarchical task tracking with dependencies, for software and other
engineering projects. All state is versioned in git. See [SPEC.md](SPEC.md)
for the specification and [ROADMAP.md](ROADMAP.md) for progress.

## Development setup

Requirements: opam ≥ 2.1, git, node (to run the JavaScript tests).

```sh
scripts/bootstrap.sh                     # local switch in ./_opam, deps, build, tests
eval $(opam env --switch=. --set-switch) # enter the environment
dune build @runtest                      # build and test
```

Dependency versions are pinned in `coalesce.opam.locked`. After changing
dependencies in `dune-project`, run `UNLOCKED=1 scripts/bootstrap.sh`, then
`scripts/lock.sh`, and commit both opam files.
