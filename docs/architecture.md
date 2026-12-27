# How fungi is put together

This is the one list of what the library has and where each part lives. The
dune rules and `Extract.v` in rocq-fungi point here instead of keeping lists
of their own.

The library and the theory are two repositories. This one, fungi, is the OCaml
library, with the files extracted from the theory committed in it: building
it needs no Rocq. rocq-fungi is the theory, its extraction and the tools that
read it; it has fungi checked out in `fungi/` (a git submodule), writes the
extracted files into it, and builds and tests it with them (see
[From Rocq to OCaml](#from-rocq-to-ocaml)). Paths that start with
`rocq-fungi/` are in that repository.

## The layout

| directory | what it has |
|---|---|
| `rocq-fungi/src/theory/spec` | the specification: what a graph is (`GraphOps`, `GraphLaws`, ...), its walks and the laws of each operation, as Rocq classes |
| `rocq-fungi/src/theory/model` | the models that meet it (`AdjGraph`, `ArcGraph`, `UGraph`, `Matrix`), the view the algorithms read (`View.v`) and the signatures they share (`Sigs.v`) |
| `rocq-fungi/src/theory/transform` | conversions between the models, proved to keep every vertex, edge and weight |
| `rocq-fungi/src/theory/support` | the verified Fibonacci heap and union-find |
| `rocq-fungi/src/theory/algo/*` | the algorithms, one directory each, with their proofs |
| `rocq-fungi/src/theory/impl`, `.../examples` | the interfaces implemented over lists, and worked examples and counterexamples |
| `rocq-fungi/src/theory/Summary.v` | what each algorithm is proved to do: its few headline theorems, stated again over the instances of `impl/ListImpl.v`, each proved by the theorem it restates |
| `rocq-fungi/src/extract` | `Extract.v`, which extracts the modules in the table below |
| `rocq-fungi/fungi.inc` | the rules that copy each extracted module into `src/applic` here, with its doc comments |
| `src/applic` | the OCaml library `fungi`: the extracted files, copied in with their doc comments, and the handwritten wrappers over them |
| `src/legacy` | `fungi.legacy`: the older `Graph` and its structures, not verified |
| `src/sexp` | `fungi.sexp`: labels from sexplib, for `Serde` |
| `test/graph`, `test/structures` | Alcotest and QCheck tests |
| `rocq-fungi/test/rocq` | QuickChick properties of this library, stated in Rocq |
| `bench`, `examples`, `scripts` | benchmarks and profiles, small programs whose output `dune test` checks, and the tools that measure them (`profile.py`, `coverage.sh`) |
| `rocq-fungi/scripts` | the tools that read the theory: `extract_docs`, `theory_stats.py` (the proof audit), and `views_graph`, whose `dune build @views` draws four DOT graphs: the views and what runs on each, the weight signatures and what needs each, the spec classes and what provides each, and the container signatures and what implements and takes each |
| `rocq-fungi/docs` | the proofs drawn as diagrams, and the abstract structures they use (`dune build @diagrams`) |

## The extracted modules

Each row is one module that `Extract.v` writes. The wrapper is what to use
from OCaml. It applies the extracted functor to OCaml's sets and maps and
gives the results as OCaml values.

| wrapper | extracted (in `src/applic/...`) | from the Rocq theory (in `rocq-fungi/src/theory`) | tests | example |
|---|---|---|---|---|
| `Ordgraph` | `internals/adjgraph` | `model/AdjGraph.v` | `ordgraph_tests` | `examples/ordgraph` |
| `Arcgraph` (used as it is) | `internals/arcgraph` | `model/ArcGraph.v` | `convert_tests` | |
| `Ordgraph.Make_undirected` | `internals/ugraph` | `model/UGraph.v` | `ugraph_tests` | |
| `Convert` | `internals/adjarc` | `transform/AdjArc.v` | `convert_tests` | |
| `Matrix`, `Convert.Make_matrix` | `internals/graphmatrix` | `transform/GraphMatrix.v`, `UndirectedMatrix.v` | `matrix_tests` | `examples/matrix` |
| `Fibheap` (used as it is) | `support/fibheap` | `support/FibHeap.v` | `fibheap_tests` | |
| `Disjoint` (used as it is) | `support/disjoint` | `support/UnionFind.v` | `disjoint_tests` | |
| `Acyclic` | `algorithms/acyclic/findcycle` | `algo/acyclic/FindCycle.v` | `acyclic_tests` | |
| `Traverse` | `algorithms/traverse/traversal` | `algo/traverse/Frontier.v`, `Traversal.v` | `traverse_tests` | |
| `Toposort` | `algorithms/toposort/topological` | `algo/toposort/TopoSort.v`, `OnlineTopoSort.v` | `toposort_tests`, `online_tests` | |
| `Clique` | `algorithms/clique/bronkerbosch` | `algo/clique/Clique.v` | `clique_tests` | |
| `Euler` | `algorithms/euler/hierholzer` | `algo/euler/Euler.v` | `euler_tests` | |
| `Scc` | `algorithms/scc/components` | `algo/scc/Scc.v` (Tarjan, Kosaraju), `OnlineConnectivity.v` | `scc_tests`, `online_tests` | `examples/scc` |
| `Laplacian` | `algorithms/laplacian/graphlaplacian` | `algo/laplacian/GraphLaplacian.v` | `laplacian_tests` | |
| `Serde`, `Dot` | `algorithms/serde/graphserde` | `algo/serde/GraphSerde.v` | `serde_tests` | |
| `Span` | `algorithms/span/spanning` | `algo/span/Edges.v`, `Kruskal.v`, `Prim.v`, `DynForest.v`, `LinkCut*.v`, `OnlineSpanning.v` | `span_tests`, `online_tests` | |
| `Shortest` | `algorithms/shortest/singlesource` | `algo/path/Walks.v` ... `Single.v` (Dijkstra, Bellman-Ford) | `shortest_tests` | |
| `Shortest.All` | `algorithms/shortest/allpairs` | `algo/path/Floyd.v`, `Johnson.v`, `All.v`, `OnlinePaths.v` | `shortest_tests`, `online_tests` | `examples/matrix` |
| `Shortest.Algebra` | `algorithms/shortest/algebraic` | `algo/path/PathAlgebra.v`, `Algebraic.v`, `model/Semirings.v` | `algebra_tests` | |
| `Matching` | `algorithms/matching/marriage`, `algorithms/flow/maxflow` | `algo/matching/Augment.v`, `GaleShapley.v`, `Matching.v`, `algo/flow/OnlineMatching.v` | `matching_tests`, `online_tests` | `examples/matching` |
| `Flow` | `algorithms/flow/maxflow` | `algo/flow/Augmenting.v`, `Flow.v`, `FlowMatching.v` (Edmonds-Karp, Ford-Fulkerson, Dinitz), `OnlineFlow.v` | `flow_tests`, `online_tests` | `examples/flow` |

Six of them have an online variant, `Online`, which keeps a graph together
with what the algorithm finds in it, and updates that with each change instead
of running the algorithm again: `Scc.Online` (connectivity, by a union-find),
`Flow.Online` and `Matching.Online` (Dinitz's algorithm, continued from the
flow it had), `Shortest.All.Online` (`O(V^2)` for a new or lighter edge),
`Span.Online` (the new edge joins two trees, or takes the place of the
heaviest edge on the path between its ends, found by a link-cut tree in
`O(log V)` amortized) and
`Toposort.Online` (only the vertices between the ends of a backward edge
move, as in Pearce and Kelly's algorithm).
Each sits next to its offline counterpart: its Rocq code is an `Online*.v`
file in the same directory, extracted into the same file. The code stays
separate from the offline code: each functor takes the offline algorithm as a
parameter (`MaxFlowOf`, `MatchingFlowOf`, `FloydDefs`, `KruskalOf`,
`TopoSortOf`) or a union-find, and
its proofs instantiate it with the offline laws and prove the online answer
equal to the offline one on the same graph (`connected_tarjan`, and
`online_offline` in each of the others). They take any verified graph
(`Sigs.DirectedSig` or `Sigs.UndirectedSig`: `Ordgraph`, or the arc lists of
`Arcgraph` and `Ugraph.Make`) and an order on its vertices, as
`View.Of_directed` does.

`Sigs` (`src/applic/sigs`) holds the signatures that two or more of these
share. `View` (`src/applic/algorithms/view.ml`) is the view of a graph that the
wrappers take, and `Weight` the signatures of the weights. `View.Check` and
`View.Check_weighted` test a view of one's own against the laws the proofs
assume, and say where it breaks one (`view_check_tests`). In rocq-fungi, `dune build @views` draws four
graphs, rendered with Graphviz into `docs/assets`:
[`views.svg`](assets/views.svg), the views and signatures, Rocq and OCaml,
and the algorithms that run on each; [`weights.svg`](assets/weights.svg), the
weight signatures and the functors that need each; and
[`spec.svg`](assets/spec.svg), the spec classes and the modules that provide
them; and [`containers.svg`](assets/containers.svg), the signatures of sets,
maps, union-finds, priority queues, frontiers and the like, the modules that
implement each, and what the functors of each directory take. The last three
are read from the Rocq sources; run `dune build @views` in rocq-fungi
again when the theory changes, and commit the SVGs.

`rocq-fungi/docs/diagrams.tex` draws the proofs that are diagrams: conversions between
representations that commute with building a graph, round trips, construction
scripts, serialisation, the online variants against their offline algorithms,
the algorithms proved to agree, and some proofs as pictures (maximum flow and
minimum cut, the cut and cycle properties, Pearce and Kelly's reordering,
Johnson's reweighting, Hall's theorem). Each names its theorem and file.
In rocq-fungi, `dune build @diagrams` compiles it to `_build/default/docs/diagrams.pdf`, with
LaTeX and `tikz-cd`; update it when one of those theorems changes.

`rocq-fungi/docs/concepts.tex` is its companion, on the abstract structures: the
interfaces with laws, the algebra of the weights (monoids, semirings,
commutative and ordered groups, ordered and cancellative monoids, with their
instances and users), folds, path sums, potentials, duality, equivalences,
closures and quotients. It also reads some proved facts as adjunctions,
natural transformations and isomorphisms; the theory states none of those,
so those paragraphs are marked as readings. The same alias compiles it to
`_build/default/docs/concepts.pdf`.

`Ready` (`src/applic/ready.ml`) applies every wrapper at once:
`Ready.Directed (V) (W)` is `Ordgraph.Make_ord (V)` with each algorithm as a
module of the same name (`Acyclic`, `Shortest`, `Flow`, ...), applied to it
and to the weights `W`, and `Ready.Undirected` the same over
`Ordgraph.Make_undirected`. `Int_graph` and `String_graph` are two of them,
with `Serde`; `ready_tests` checks each module is there. A new wrapper gets a
line in `Ready.Algorithms`.

## Reaching, in one set of words

The spec says what can be reached with `GraphPath.walk` and
`GraphPath.reachable` (`rocq-fungi/src/theory/spec/GraphPath.v`). Some algorithms prove
their results with notions of their own, closer to their code; each has a
lemma that says it is the spec's:

| notion | where | in the spec's words |
|---|---|---|
| `Strong.reaches g x y` | `algo/scc/Strong.v` | `reaches_reachable`: `reachable g [x] y` |
| `rreach r s v` (residual graphs) | `algo/flow/Augmenting.v` | `rreach_reachable`: `reachable (SGraph vs r) [s] v` |
| `rwalk r a b n` | `algo/flow/Layers.v` | `rwalk_walk`: a `walk` of `n` steps in `SGraph vs r` |
| `Walks.walk wt s t p c` (with costs) | `algo/path/Walks.v` | `walk_to_reachable`, `reachable_to_walk`; `dijkstra_reachable` (`Single.v`) |
| `Forest.conn es x y` (edge lists) | `algo/span/Forest.v` | `conn_reachable` (`Edges.v`), undirected; `component_reachable` (`Prim.v`) |

`SGraph vs r` is the graph with the vertices `vs` and the successors `r`.
Where a weight is involved, the bridge needs `all_weighted g`: every edge has
a weight. `Summary.v` states the headline results this way where it can.

## From Rocq to OCaml

All of this happens in rocq-fungi, with this repository checked out in its
`fungi/` (git clone --recurse-submodules, or git submodule update --init).

1. `src/extract/Extract.v` extracts each module into the build directory of
   `src/extract`. Its `rocq.extraction` stanza names them, in
   `extracted_modules`.
2. A rule in `fungi.inc`, in the `subdir` of the wrapper here (such as
   `fungi/src/applic/algorithms/span`), copies the file into the library and
   promotes it, so the copy is written into `fungi/` and committed here.
   `scripts/extract_docs.exe -pair` writes the `.ml` and the `.mli` in one
   go. It adds the doc comments of the Rocq sources listed in the rule's
   `:src`, with the model last, since extraction drops comments. It also
   replaces each signature that `Sigs` has with `module type X = Sigs.X`,
   and with `-alias` it makes a module copied from another extracted file the
   same module. The rule's `-from` names the sources in the file's opening
   comment.
3. The rules of `fungi/src/applic/sigs` collect the shared signatures from
   every extracted `.mli` (`extract_docs -collect`) into `sigs.ml`.
4. The library takes every module under `src/applic`, so a new one needs no
   list. rocq-fungi's `dune build` builds it with the new files, and
   `dune build @runtest` runs its tests, and the QuickChick properties,
   against them.
5. Commit the files that changed in `fungi/`, here; then, in rocq-fungi, the
   new commit of the submodule.

A build of this repository alone uses the committed files, and has no rule
that writes them.

## Adding an algorithm

In rocq-fungi:

1. The theory: `src/theory/algo/NAME/`, with its spec and proofs. Add an
   instance to `src/theory/impl/ListImpl.v` and an example to
   `src/theory/examples/Examples.v` if it helps, and its headline theorems
   to `src/theory/Summary.v`.
2. Extraction: an `Extraction` command in `src/extract/Extract.v`, and the
   module's name in `extracted_modules` in `src/extract/dune`.
3. The copy: a `subdir` for `fungi/src/applic/algorithms/NAME` in
   `fungi.inc`. Copy the one of `euler` and change the module, the `:src`
   files and `-from`.

Here (in rocq-fungi's `fungi/`, to build it with the new module):

4. The wrapper: `src/applic/algorithms/NAME/NAME.ml` and `.mli`, over `View`.
5. Tests: `test/graph/NAME_tests.ml`, and its name in the `names` of
   `test/graph/dune`.
6. A row in the table above, a line in `CHANGELOG.md`, and benchmarks in
   `bench/workloads.ml` if they are worth having.
7. Check, in rocq-fungi: `dune build @default @doc @runtest`, and
   `scripts/theory_stats.py --check` for the proofs; and here, alone:
   `dune build @default @doc @runtest`.
