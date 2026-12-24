# Benchmarks, profiles and coverage

For the OCaml code extracted from the Rocq theory: the graphs
(`src/applic/internals`), the algorithms (`src/applic/algorithms`), through
the modules that wrap them, the Fibonacci heap (`src/applic/support`),
against other heaps, the union-find, against the legacy one, and the minimum
spanning trees, the maximal cliques and the Eulerian circuits, against the
legacy ones. The older benchmarks of `Graph` and the heap are in
`test/bench`.

Run everything from the repository, with dune on the `PATH` (`opam exec --` if
needed).

## The workloads

`workloads.ml` lists what is measured: building each kind of graph, removing
vertices, the conversions, the matrix, the Laplacian, finding cycles, each
traversal, and writing and reading DOT. Each workload builds its input once,
outside what is measured, from a random graph that is the same on every run.
To measure something new, add a workload there: the benchmarks and the
profiles both pick it up.

The `heap/` workloads do the same work with three priority queues, named by
their last part: `fibheap`, the verified `Fibheap`; `binary`, `Binheap`, a binary
heap in an array (imperative and unverified), the usual priority queue;
and `legacy`, the older `Heap.MakeFibHeap` that `Fibheap` follows. Each
inserts random integers one at a time:

| Workload | What it does |
|---|---|
| `heap/insert-*` | inserts n elements |
| `heap/sort-*` | inserts n elements, then takes out the least until none is left |
| `heap/merge-*` | merges 16 heaps of n/16 elements, built beforehand, then takes out the least once, which is when `Fibheap` links its roots |
| `heap/decrease-*` | inserts n elements, decreases a tenth of them, then takes out each; every heap finds the element to decrease by a linear search, as none has handles to its nodes |

```sh
dune exec bench/bench.exe -- -only heap/sort      # the three heaps side by side
dune exec bench/bench.exe -- -only heap/          # every heap workload
```

The `uf/` workloads do the same work with two union-finds: `disjoint`, the
verified `Disjoint` (persistent, over `Map.Make (Int)` and `Parray`, union by
rank, path compression in `union`), and `legacy`, the older `Unionfind.MakeDisjointSet` (imperative,
a hash table and arrays, union by size, path compression). The elements are
0 to n - 1, and the pairs random but the same on every run:

| Workload | What it does |
|---|---|
| `uf/build-*` | makes the n elements, each its own class: `Disjoint` adds them one at a time, the legacy one is created at its size |
| `uf/union-*` | makes the n elements, then joins n random pairs |
| `uf/mixed-*` | makes the n elements, then for n random pairs asks whether they are in the same class and joins them if not, as Kruskal's algorithm does |
| `uf/count-*` | the number of classes after n random unions, built beforehand: `Disjoint` counts its roots, the legacy one keeps a field |

```sh
dune exec bench/bench.exe -- -only uf/union       # the two side by side
dune exec bench/bench.exe -- -only uf/            # every union-find workload
```

The `toposort/` workloads sort a graph topologically: `dag-verified`,
`Toposort.Make (Adj)`, and `dag-legacy`, `Graph.toposort`, on the same DAG of
n vertices, with about 2n edges, each from a vertex to a greater one; and
`cyclic-verified`, on a random graph with cycles, where the sort stops at the
first edge back to its path, with the cycle it closes. The legacy one
has no such workload: it assumes that there is no cycle. On one run
(`-quota 1s`) at 10000 vertices, the verified sort took 8.2 ms on the DAG
and the legacy one 7.5 ms; on the graph with cycles, the verified sort took
0.15 ms.

```sh
dune exec bench/bench.exe -- -only toposort/
```

The `clique/` workloads list the maximal cliques of an undirected graph:
`verified` and `pivot`, `Clique.Make (Uadj)` without and with Tomita's pivot,
and `legacy` and `legacy-pivot`, `Graph.Cluster.bronkerbosch` and
`bronkerbosch2`, which picks the smallest vertex as its pivot. The `sparse`
graphs are the random graphs of n vertices with about 4n edges; the `dense`
ones join each pair of their n vertices with probability 1/2, so they have
many more cliques. On one run (`-quota 1s`):

| workload | verified | pivot | legacy | legacy-pivot |
|---|---|---|---|---|
| sparse, 1000 vertices | 5.1 ms | 7.9 ms | 3.8 ms | 4.3 ms |
| sparse, 10000 vertices | 66 ms | 102 ms | 49 ms | 54 ms |
| dense, 30 vertices | 0.32 ms | 0.22 ms | 0.48 ms | 0.29 ms |
| dense, 50 vertices | 3.1 ms | 2.5 ms | 5.2 ms | 3.2 ms |

On the sparse graphs, picking a pivot costs more than it saves, and the
verified search is about a third slower than the legacy one. On the dense
ones, the pivot saves a fifth to a third of the time, and the verified search
is the faster, with or without it.

```sh
dune exec bench/bench.exe -- -only clique/
```

The `euler/` workloads find an Eulerian circuit: `verified`, `Euler.Make (Adj)`
and `Euler.Make (Uadj)`, and `legacy`, `Graph.Path.hierholzer` (with
`~undirected:true` for the undirected one). The graph has its n vertices in
a random order, each joined to the four after it, round the end: 4n edges,
with a circuit. On one run (`-quota 1s`):

| workload | directed, verified | directed, legacy | undirected, verified | undirected, legacy |
|---|---|---|---|---|
| 1000 vertices | 3.3 ms | 0.53 ms | 4.6 ms | 4.5 ms |
| 10000 vertices | 62 ms | 8.1 ms | 75 ms | 58 ms |

Since its fix (see the CHANGELOG), the legacy walk keeps the edges left in a
mutable hash table: directed, it is about seven times faster than the
verified one, which keeps them in persistent maps; undirected, where both
keep a set of the edges taken, it is about a fifth faster.

```sh
dune exec bench/bench.exe -- -only euler/
```

The `scc/` workloads find the strongly connected components: `verified`,
`Scc.Make (Adj)`, by Tarjan's algorithm and Kosaraju's, and `legacy`,
`Graph.Scc.tarjan` and `kosaraju`. The graph has n vertices and 4n random
edges, which make one large component, or, for `sparse`, n random edges,
which make many small ones and one large one. On one run (`-quota 1s`):

| workload | Tarjan, verified | Kosaraju, verified | Tarjan, legacy | Kosaraju, legacy |
|---|---|---|---|---|
| 1000 vertices, 4n edges | 0.78 ms | 1.7 ms | 2.6 ms | 1.2 ms |
| 10000 vertices, 4n edges | 15 ms | 31 ms | 43 ms | 21 ms |
| 1000 vertices, n edges | 0.51 ms | 0.82 ms | 0.63 ms | 0.74 ms |
| 10000 vertices, n edges | 9.6 ms | 15 ms | 9.8 ms | 13 ms |

The verified Kosaraju takes about twice the time of the verified Tarjan: it
searches the graph twice, and builds the reverse graph in between. The
legacy Tarjan looked each vertex up with a scan of all those found, which
took 9.5 s on the dense graph of 10000 vertices; it now uses the order of
the set (see the CHANGELOG).

```sh
dune exec bench/bench.exe -- -only scc/
```

The `matching/` workloads find matchings. `hall-verified` is
`Matching.Bipartite (Adj)`, `saturate` on n left and n right vertices, each
left one joined to a right one of its own and three more at random: a
perfect matching, by augmenting paths. The legacy `Graph.Matching.hall` tries
every subset, so it is not measured. `stable` is `Matching.Stable (Adj) (Int)`
and the legacy `Graph.Matching.Compute.galeshapely`, with n proposers and n
acceptors, each rating all of the other side, or, for `sparse`, ten of them
at random, all weights different. On one run (`-quota 1s`):

| workload | verified | legacy |
|---|---|---|
| hall, 1000 + 1000 vertices | 9.5 ms | - |
| hall, 10000 + 10000 vertices | 590 ms | - |
| stable, 100 + 100, all rated | 1.9 ms | 2.2 ms |
| stable, 300 + 300, all rated | 22 ms | 24 ms |
| stable, 1000 + 1000, 10 rated | 4.1 ms | 4.0 ms |
| stable, 10000 + 10000, 10 rated | 55 ms | 50 ms |

The search for an augmenting path takes a free successor when it sees one,
which took the time of the 10000 down from 4.5 s; still, the paths grow
long as the free vertices get few, so the time grows faster than the size.
The legacy Gale-Shapley used to look at every acceptor for each proposer,
which took 1.7 s on the sparse 10000; it now looks at its edges (see the
CHANGELOG).

```sh
dune exec bench/bench.exe -- -only matching/
```

The `flow/` workloads find maximum flows: `verified`, `Flow.Make (Adj) (Int)`,
by Edmonds-Karp and Ford-Fulkerson, and `legacy`, `Graph.Flow.edmondskarp`
and `fordfulkerson`, from vertex 0 to the last. `random` has n vertices and
about 4n random edges, capacities 1 to 100; `grid` a square grid of about n
vertices, edges right and down, capacities 1 to 10; `unit` the unit network
of the `matching/hall` graph (a source, n + n vertices, a sink, every
capacity 1), which needs n rounds; `heavy` is `random` with capacities up
to 10000, where the rounds of Ford-Fulkerson grow with the capacities. On
one run (`-quota 1s`):

| workload | Edmonds-Karp, verified | Edmonds-Karp, legacy | Ford-Fulkerson, verified | Ford-Fulkerson, legacy | Dinitz, verified |
|---|---|---|---|---|---|
| random, 1000 vertices | 2.2 ms | 3.8 ms | 2.0 ms | 3.8 ms | 2.4 ms |
| random, 10000 vertices | 339 ms | 275 ms | 5.9 s | 2.3 s | 251 ms |
| grid, 1000 vertices | 9.6 ms | 5.8 ms | - | - | 4.3 ms |
| grid, 10000 vertices | 54 ms | 49 ms | - | - | 54 ms |
| unit, 300 + 300 vertices | 81 ms | 44 ms | - | - | 7.9 ms |
| unit, 1000 + 1000 vertices | 1.1 s | 613 ms | - | - | 44 ms |
| heavy, 1000 vertices | 2.9 ms | - | 4.3 s | 1.2 s | 4.4 ms |

The Dinitz column is from a later run, with the verified Edmonds-Karp run
again beside it, in the same order: 2.2 ms, 384 ms, 10.3 ms, 61 ms, 86 ms,
1.22 s and 3.1 ms.

Both searches stop at the sink, as the legacy ones do; the verified
Edmonds-Karp goes layer by layer, expands no vertex once the sink is seen,
and stops at the end of that layer. Stopping there cut `unit` by about 2.7
times (3.0 s to 1.1 s at 1000), random Edmonds-Karp at 10000 by about 30%
(482 ms to 339 ms) and Ford-Fulkerson by about 25%. What is left of the gap
is mostly the persistent maps that the verified code looks each residual
capacity up in, where the legacy code has a mutable table. `heavy` shows why
Ford-Fulkerson is not the default: Edmonds-Karp takes a thousand times
fewer rounds.

Dinitz's algorithm finds, in each phase, all the shortest augmenting paths
at once, each by a depth-first search that drops what led nowhere; at most
`V` phases are needed, and on unit networks about `2 sqrt V`. That is where
it shows: `unit` takes 44 ms at 1000 + 1000, 27 times less than the verified
Edmonds-Karp and 14 times less than the legacy one. On `grid` at 1000 it
takes half as long, on `random` at 10000 a third less; where a few paths are
enough (`random` and `heavy` at 1000), the phases cost a little more than
the rounds they save.

The `flow/jpy-` workloads are amounts of money: capacities log-uniform from
1 to 10^12 yen, so that some lines carry a few yen and others a trillion.
`random` has n vertices and about 4n random lines; `layered` is a settlement
network, a source, 20 layers of n / 20 banks, each with lines to 5 banks of
the next, and a sink. Each runs in `Int`, in Zarith integers (`z`), and in
Zarith rationals (`q`), each capacity over a denominator from 1 to 997. On
one run (`-quota 1s`):

| workload | Dinitz, `Int` | Dinitz, `Z` | Dinitz, `Q` | Edmonds-Karp, `Int` |
|---|---|---|---|---|
| random, 1000 vertices | 32 ms | 32 ms | 40 ms | 248 ms |
| layered, 500 banks | 9.6 ms | 9.7 ms | 34 ms | 267 ms |
| layered, 2000 banks | 125 ms | 126 ms | 584 ms | about 18 s |

Edmonds-Karp suffers from capacities that differ this widely: its bound
holds, but it needs far more paths, 28 times as long as Dinitz at 500 banks
and over 100 times at 2000 (from a separate run: it is left out of the
workloads there). `Z` costs nothing over `Int`, as Zarith keeps the numbers
that fit in a word unboxed, and it cannot overflow: use it for amounts.
`Q` costs 1.3 to 4.7 times as much, with the denominators: the values reach
30 digits and more.

Capacity scaling was tried on these networks, and on ones with capacities
uniform up to 10^12, with a throwaway prototype: the verified Dinitz on the
capacities rounded down to a multiple of each delta in turn, largest first,
from the flow before, then on the exact ones. It was slower everywhere but
once: 1.3 to 2.4 times as long with deltas the powers of 1000, 2.3 to 7
times with those of 10, and up to 16 times with those of 2; it won only on
`layered` in fractions, 464 ms against 588 ms. Each delta costs a pass of
Dinitz, whose phases do not grow with the size of the capacities, so it is
not in the library.

`unit-maximum-matching-verified` is `Matching.Bipartite.maximum` on the
`matching/hall` graph itself: it builds the unit network, with sets and maps
of its nodes made of those of the vertices, runs a maximum flow, and
reads the matching off. With Edmonds-Karp, it took 71 ms at 300 + 300 and
1.0 s at 1000 + 1000, as much as the `unit` flow alone, built by hand: the
network costs nothing that shows. It now runs Dinitz's algorithm: 7.7 ms and
42 ms. `saturate`, by augmenting paths in the graph itself, takes 9.5 ms
at 1000 + 1000, but only finds a matching that saturates one side; `maximum`
finds one as large as any, saturating or not.

```sh
dune exec bench/bench.exe -- -only flow/
```

The `span/` workloads find minimum spanning trees two ways: `verified`,
`Span.Make (Uadj) (Int)` (over `Disjoint` and `Fibheap`, returning the
edges), and `legacy`, `Graph.Span` (over `Unionfind`, `List.fast_sort` and
`Heap.MakeFibHeap`, building the tree as a graph). The graph is the same for
both: n vertices, connected by a random tree, and random edges, about 5n in
all, with random weights. Both list each edge both ways.

| Workload | What it does |
|---|---|
| `span/kruskal-*` | Kruskal's algorithm on the whole graph |
| `span/prim-*` | Prim's algorithm from vertex 0 |

On one run (`-quota 1s`, 10000 vertices), the legacy Kruskal's took about a
third of the time of the verified one (54 ms against 166 ms): it has a
mutable union-find and sorts once, where the verified one keeps a persistent
union-find and a heap. The verified Prim's took a little over half the time
of the legacy one (69 ms against 118 ms).

```sh
dune exec bench/bench.exe -- -only span/          # the four side by side
```

The `shortest/` workloads find shortest paths from vertex 0 two ways:
`verified`, `Shortest.Make (Adj) (Int)` (over `Fibheap`, a `Set` and a
`Map`, returning the tree of every vertex), and `legacy`, `Graph.Path`
(over `Axiom`'s infinities, to vertex n - 1 only). The graph is the same for
both: n vertices, directed, a random tree from 0 so that it reaches every
vertex, and random edges, about 5n in all, with random weights from 0 to 999.

| Workload | What it does |
|---|---|
| `shortest/dijkstra-*` | Dijkstra's algorithm |
| `shortest/bellman-ford-*` | Bellman-Ford |
| `shortest/all-floyd-warshall-*` | Floyd-Warshall, between every two vertices |
| `shortest/all-johnson-verified` | Johnson's algorithm, between every two vertices |

On one run (`-quota 1s`):

| workload | Dijkstra, verified | Dijkstra, legacy | Bellman-Ford, verified | Bellman-Ford, legacy |
|---|---|---|---|---|
| 1000 vertices | 2.6 ms | 17 ms | 4.1 ms | 509 ms |
| 10000 vertices | 44 ms | 2.6 s | 84 ms | 61 s |

The legacy Dijkstra's finds the nearest vertex by a scan of all of them, so
it takes time `O(n m)`, where the verified one takes `O((n + m) log m)`. The
legacy Bellman-Ford does all its rounds; the verified one stops at the first
that changes nothing, a few on these graphs. A minute a run at 10000
vertices, the legacy Bellman-Ford is run on the smaller size only.

The `shortest/all-*` workloads find the shortest paths between every two
vertices, on the same kind of graph, smaller: `verified`,
`Shortest.All.Make (Adj) (Int)`, by Floyd-Warshall and by Johnson's
algorithm, and `legacy`, `Graph.Path.floydwarshall`. The legacy `johnsons`
only reweights the edges, so it is not compared.

| workload | Floyd-Warshall, verified | Johnson, verified | Floyd-Warshall, legacy |
|---|---|---|---|
| 100 vertices | 34 ms | 22 ms | 8.6 ms |
| 300 vertices | 1.05 s | 289 ms | 202 ms |

The legacy Floyd-Warshall keeps its distances in arrays, in time `O(n^3)`;
the verified one keeps a `Map` for each row, `O(n^3 log n)`, about five times
slower here. Johnson's algorithm, `O(n m log m)`, is faster on graphs with
few edges, as these are, and gives the table that the legacy `johnsons`
does not.

```sh
dune exec bench/bench.exe -- -only shortest/
```

```sh
dune exec bench/bench.exe -- -list
```

## Benchmarks

`bench.exe` runs the workloads with [core_bench], at the sizes each one lists.

```sh
dune build @bench                                       # all of them, 1s each
dune exec bench/bench.exe -- -only traverse -quota 3s   # those named traverse...
dune exec bench/bench.exe -- -only adj/build -sizes 1000,10000,100000
dune exec bench/bench.exe -- -csv > bench.csv           # for a spreadsheet
```

The table shows the time and the words allocated per run. Every core_bench
flag works too (`-help`), for instance `-ci-absolute` for confidence intervals.
Nothing here runs with `dune test`.

## Profiles and flame graphs

```sh
scripts/profile.py traverse/bfs                 # landmarks: the whole call tree
scripts/profile.py traverse/bfs --size 100000   # a larger input
scripts/profile.py traverse/bfs --sampler       # Instruments: no overhead
```

By default the workload runs against a copy of the library in which every
function records its calls ([landmarks], `bench/landmarks`). In `_profile/`:

| File | What it shows |
|---|---|
| `traverse-bfs.time.svg` | flame graph of the time spent in each function, on each call path |
| `traverse-bfs.alloc.svg` | the same for the bytes allocated |
| `traverse-bfs.txt` | the call tree as text, with the number of calls and the source location of each function |
| `traverse-bfs.json` | the same, for landmarks' own viewer |
| `*.folded` | the stacks that the graphs are drawn from |

Open the SVG files in a browser. Hover over a box for its numbers, click it to
zoom in, click the top bar to zoom out, and press `/` to search. The `.folded`
files also open in other tools, such as [speedscope], which runs in the browser
and keeps the file on your machine.

Recording each call has a cost. Functions that are small and called very often,
such as `Fifo.push`, look slower than they are. Recursion is folded: a function
that calls itself appears once, with all of its time.

`--sampler` runs the plain code under Instruments' Time Profiler (macOS), which
adds no overhead. This OCaml switch has no frame pointers, though, so the
profiler sees only the function that is running and, often, its caller. That
is still the best view of where the time goes in OCaml's standard library and
in the garbage collector (`do_some_marking`, `pool_sweep`, `oldify_one`),
neither of which landmarks records. It prints a table of the functions that the
samples fell in, and writes `traverse-bfs.trace` for Instruments to open. A
switch with frame pointers (`ocaml-option-fp`) would give it whole stacks.

## Timelines (Perfetto)

```sh
scripts/profile.py traverse/bfs --trace
scripts/profile.py traverse/bfs,traverse/bfs-queue --trace    # side by side
```

This runs the plain code and records OCaml's own runtime events. It writes
`_profile/traverse-bfs.perfetto.json`. Open it at <https://ui.perfetto.dev>
("Open trace file"): the page runs in the browser and keeps the file on your
machine. In it:

- Each run of the workload is a `run` slice. Click one for its numbers: how
  long it took, its time in the GC, its minor GCs and major slices, and the
  memory it allocated and promoted.
- The collector's phases are nested where they happened, with plain names:
  `GC pause` (with a `minor GC` inside), `major GC` (with a `major slice`, then
  `mark` or `sweep`), and so on. The runtime's own name for each is in its
  details.
- Four counter tracks: the memory allocated in the minor heap and the memory
  promoted, as running totals (the slope is the rate), and the size of the
  major heap and of what is live in it.

It also prints a summary: how long the runs took, what each run did, and how
long the collector's pauses took (the 99% column is what one pause in a hundred
exceeds):

```
traverse/bfs: 79 runs, 2010 ms from the first to the last
  run time    fastest 22.25 ms, median 24.35, 95% 26.26, slowest 26.45
  each run    7.81 ms in the GC (32%), 19.8 minor GCs, 19.7 major slices,
              40.6 MB allocated, 10.9 MB promoted
  in the GC   % of the time   times     each: median      99%  longest
    GC pause         16.1%      1623         0.223 ms   0.371    0.446
    major GC         15.4%      1672         0.118 ms   0.924    3.610
```

With several workloads separated by commas, each runs in a process of its own,
so that one doesn't leave its heap to the next. They are put side by side in
one file, `traverse-bfs-vs-traverse-bfs-queue.perfetto.json`, each starting at
0, and a table compares them:

```
                     runs   median ms     95% ms   in GC   minor GCs   MB alloc.   MB prom.
traverse/bfs           77       25.09      28.98   31.9%        19.8        40.6       10.9
traverse/bfs-queue     79       24.67      26.36   28.4%        18.7        38.8        9.3
```

The flame graphs give totals. The timeline shows when the collector runs, how
long each pause is, and whether some runs take longer than others. Recording
costs a few percent, and reading the events between runs allocates a little,
which the counter tracks include but each run's numbers don't. All of the
algorithms here run on one domain; with more, each domain would have a track of
its own.

## Coverage

```sh
scripts/coverage.sh
```

This runs every test, the QuickChick properties included, with the library
instrumented by [bisect_ppx]. It prints the coverage of each file and writes
`_coverage/index.html`, which marks each line as run or not. The instrumented
build replaces the usual one in `_build`, so the next plain build recompiles
the library.

In the extracted files, the lines that the tests don't run are of two kinds:

- Branches that the proofs show are never taken: running out of fuel
  (`go` in `traversal.ml`, `search` in `findcycle.ml`), a frontier that is
  empty while its count says it is not, or an edge added at a vertex that
  `add_edge` has already checked is in the graph. These can't be covered.
- Helpers that nothing calls, such as the record accessors and `eq_dec`.

The proofs cover every path of the extracted code. Coverage shows which of them
the OCaml tests also exercise, and finds wrapper code that no test reaches.

[core_bench]: https://github.com/janestreet/core_bench
[landmarks]: https://github.com/LexiFi/landmarks
[speedscope]: https://www.speedscope.app
[bisect_ppx]: https://github.com/aantron/bisect_ppx
