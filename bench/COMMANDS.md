# Commands

Run from the repository root. Prefix with `opam exec --` if dune isn't on the
`PATH`. Details are in `README.md`.

## Benchmarks

```sh
dune build @bench                                          # every workload, 1s each
dune exec bench/bench.exe -- -list                         # the workloads and their sizes
dune exec bench/bench.exe -- -only traverse                # names containing "traverse"
dune exec bench/bench.exe -- -only adj/build -sizes 1000,100000
dune exec bench/bench.exe -- -only acyclic -quota 5s       # longer runs, steadier numbers
dune exec bench/bench.exe -- -only heap/sort               # Fibheap, binary heap, legacy Heap
dune exec bench/bench.exe -- -only uf/                     # Disjoint, legacy Unionfind
dune exec bench/bench.exe -- -ci-absolute                  # with confidence intervals
dune exec bench/bench.exe -- -csv > bench.csv              # CSV output
dune exec bench/bench.exe -- -help                         # every core_bench flag
```

## Profiles (written to `_profile/`)

```sh
scripts/profile.py --list                                  # the workloads
scripts/profile.py traverse/bfs                            # call tree: time and allocation flame graphs
scripts/profile.py traverse/bfs --size 100000 --seconds 10
scripts/profile.py traverse/bfs --sampler                  # Instruments: no overhead, flat stacks
scripts/profile.py traverse/bfs --out /tmp/prof            # another folder
scripts/profile.py traverse/bfs --trace                    # Perfetto timeline of the runs and the GC
scripts/profile.py traverse/bfs,traverse/dfs --trace       # several, side by side, with a table

scripts/flamegraph.py FILE.folded -o FILE.svg --unit cycles   # draw any folded stacks
```

Open the `.svg` files in a browser, `.txt` for the call tree with call counts,
`.trace` in Instruments, and `.perfetto.json` at https://ui.perfetto.dev.

## Coverage

```sh
scripts/coverage.sh                                        # all tests, then _coverage/index.html
open _coverage/index.html
```
