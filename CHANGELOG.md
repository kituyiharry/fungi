# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- **A faster `Span.Online`.** A new or lighter edge `u - v` no longer runs
  Kruskal's algorithm on the forest and the edge. If the forest does not
  join `u` and `v`, the edge joins their trees; else it takes the place of
  the heaviest edge on the path between them, if that is heavier, and
  otherwise is left out. The path is found in the forest alone, through a
  new interface, `DynForestOf` (`algo/span/DynForest.v`): `link`, `cut` and
  `path_max`, with `AdjForest`, a map of the edges at each vertex, searched
  depth first, proved to find the path whenever there is one
  (`search_complete`). The swap rests on the converse of the cycle property,
  `cycle_optimal` (`OnlineSpanning.v`), proved through the cut property:
  `msf_link`, `msf_keep` and `msf_swap` cover the three cases. About 7 times
  faster per edge on random graphs of 3000 vertices (2.75 ms to 0.40 ms).
- **A link-cut tree for `Span.Online`.** `LinkCut` (`algo/span/LinkCut.v`),
  Sleator and Tarjan's link-cut trees with splay trees over a persistent
  array, is another `DynForestOf`, and now the one `Span.Online` uses:
  `link`, `cut` and `path_max` in `O(log V)` amortized, so a new or lighter
  edge no longer costs a search through its tree. Proved to meet the same
  laws as `AdjForest` (`LinkCutLaws`, through `LinkCutTree.v`,
  `LinkCutSplay.v` and `LinkCutPaths.v`): rotations and splaying keep the
  paths, `access`, `evert` and `find_root` keep the forest, and the heaviest
  edge at the root after `evert u` and `find_root v` is the heaviest on the
  path from `u` to `v`. Instantiated in `ListImpl.v` (`NatLinkCut`,
  `NatLinkSpanning`). Per edge, on random graphs of 10000 vertices, 1.15 ms
  with `AdjForest` to 51 µs; on a path of 10000 vertices, 2.1 ms to 27 µs.
- **`Shortest.Algebra`: path problems over any semiring.** One algorithm,
  extracted from Rocq (`algo/path/PathAlgebra.v`, `Algebraic.v`), computes
  from a vertex the `add` over walks of the `mul` of their edge weights:
  `walks` (exactly `k` edges), `upto` (at most `k`), `closure` (all of them)
  and `closures` (from every vertex). Each edge weighs `lift` of its weight
  in the graph. Proved over any lawful semiring against an explicit sum over
  the walks, listed in any order; `closure` is proved for semirings where
  going round a cycle adds nothing, a new law, `AbsorbLaws` (`add one x =
  one`), in `model/Sigs.v`. Over three semirings it is proved to compute what
  it should, against the spec: booleans give reachability
  (`closure_reachable`), `min` and `+` the shortest walk
  (`closure_shortest`), `+` and `*` the number of walks (`walks_count`). The
  OCaml side has `Boolean`, `Counting`, `Tropical (W)` and `Bottleneck (W)`
  (widest paths); `algebra_tests` checks each against reachability,
  Floyd-Warshall, a count by another recursion and every simple path.
- **`model/Semirings.v`.** `BoolSemiring`, `MinPlus` and `CountSemiring` move
  here from `impl/ListImpl.v` (which keeps the names), so that the algorithms
  can use them; `BoolSemiring` and `MinPlus` are proved absorbing, and
  `MaxMin`, widest paths, is new.
- **`docs/diagrams.tex`: the proofs as commutative diagrams.** Conversions
  between adjacency sets, arc lists and matrices that commute with every
  operation, and their round trips; construction scripts, which name the
  same graph in every representation; serialisation; each online variant
  against its offline algorithm; the algorithms proved to agree (Dijkstra and
  Bellman-Ford, Floyd-Warshall and Johnson, Tarjan and Kosaraju, Bron-Kerbosch
  with and without a pivot); and pictures of maximum flow and minimum cut,
  the cut and cycle properties, Pearce and Kelly's reordering, Johnson's
  reweighting and Hall's theorem. Each names its theorem and file.
  `dune build @diagrams` compiles it, with LaTeX and `tikz-cd`; other builds
  do not need LaTeX.
- **`docs/concepts.tex`: the abstract structures.** The interfaces with laws
  and the hierarchy of the weights (monoid, commutative monoid, semiring,
  commutative group, ordered, cancellative and group-ordered weights), each
  with its laws, instances and users; sums as folds, path sums over a
  semiring, the Laplacian, potentials and telescoping, flow duality,
  equivalences, closures and the quotient by strong components, frontiers as
  bags, and labels as sections. Facts that read as adjunctions, natural
  transformations or isomorphisms are drawn as such, marked as readings, as
  the theory does not state them. Built by `@diagrams` too.
- **`View.Check` and `View.Check_weighted`: test a view of your own.**
  OCaml checks only the types of a view; the proofs also assume laws
  (`LawfulViewSig`, `LawfulWeightedViewSig`). `violations g` lists each way
  a graph breaks one, as a `View.violation`: `Bad_compare`,
  `Duplicate_vertex`, `Duplicate_successor`, `Not_a_vertex`, `One_way`,
  `Weight_without_edge` or `Weight_one_way`, with the vertices where;
  `ok g` is whether there is none, and `View.violation_to_string` puts one
  in words. Meant for tests. `view_check_tests` checks the verified graphs
  keep the laws, that a view breaking each one is caught, and that on random
  tables the violations are exactly those of the laws.
- **`dune build @views`: four graphs of the theory.**
  `scripts/views_graph.ml` writes them as DOT to `_build/default/scripts`,
  and Graphviz renders them into `docs/assets/views.svg`, `weights.svg`,
  `spec.svg` and `containers.svg`, which are committed. Only `@views` needs Graphviz. They are
  built with the library: an `Ordgraph` weighted by the
  relation, written by `Serde` with clusters.
  - `views.dot`: which view or graph signature includes which, which functor
    implements or takes which, the view each algorithm runs on and the lawful
    view its laws are proved over, and how each online variant is proved
    against its offline algorithm, in Rocq and in OCaml.
  - `weights.dot`: the weight signatures (monoids, orders, path weights,
    groups, numbers, semirings), what each includes, the laws each needs,
    and every functor that takes one or module that implements one: which
    weights each algorithm accepts.
  - `spec.dot`: the spec classes (`GraphOps`, `GraphLaws`, `GraphCons`, ...),
    what each requires, and the modules and signatures that provide or state
    them, as a transitive reduction (computed with `Traverse.Bfs`).
  - `containers.dot`: the signatures of sets, maps, arrays, union-finds,
    priority queues and their elements, frontiers, labels, vectors and
    matrices, the modules that implement each (`ListImpl`, `FibHeap`,
    `UnionFind`, ...), and what the functors of each directory take.

  `weights.dot`, `spec.dot` and `containers.dot` are read from the Rocq
  sources, so they follow them; `views.dot` is written by hand.
- **Online variants: algorithms kept up to date as a graph changes.** Each
  keeps a graph with what an offline algorithm finds in it, updates it on
  each change, and is proved against the offline algorithm on the same graph.
  Each sits next to its offline counterpart, in Rocq (an `Online*.v` file in
  the same directory) and in OCaml (an `Online` functor in the same module):
  - `Scc.Online`: `connected`, `representative` and `count` over a union-find
    (`Disjoint`); adding a vertex or an edge is a union, removing one
    rebuilds. `connected` is exactly reachability (`connected_spec`) and
    Tarjan's components (`connected_tarjan`).
  - `Flow.Online`: a maximum flow, which Dinitz's algorithm continues from
    the flow it had (it is still a flow after adding a vertex, an edge or
    capacity: `warm_add_vertex`, `warm_add_edge`, `warm_add_weight`), or
    restarts from no flow. Its value is Dinitz's from no flow
    (`online_offline`).
  - `Matching.Online`: a maximum matching of a side of an undirected graph,
    by the same flows, with `add_left` and `remove_left` for the side. As
    many pairs as `Matching.Bipartite.maximum` (`online_offline`), and the
    side saturated exactly under Hall's condition (`online_hall`).
  - `Shortest.All.Online`: the shortest paths between every two vertices; a
    new edge or a lighter one updates them in `O(V^2)` and reports a
    negative cycle that it closes, while removals and heavier weights run
    Floyd-Warshall again. The same distances and failures as Floyd-Warshall
    (`online_offline`).
  - `Span.Online`: a minimum spanning forest of an undirected graph. A new
    or lighter edge runs Kruskal's algorithm on the forest and that edge
    alone, at most `V` edges; removing an edge or a vertex that the forest
    does not use keeps it; removing one that it uses, or a heavier weight,
    runs Kruskal's algorithm again. Always a minimum spanning forest
    (`forest_msf`), costing what Kruskal's does (`online_offline`). It rests
    on the cycle property, proved for any list of weighted edges
    (`msf_cross`, `msf_union`, OnlineSpanning.v), which needs weights whose
    sums cancel (`CancelLaws`): `NatWeight` gains `add_leb_cancel`.
    `Kruskal` gains `kruskal_edges`, Kruskal's algorithm on a list of edges,
    which `kruskal` now calls (`kruskal_edges_msf`).
  - `Toposort.Online`: a topological order of a directed graph, or a cycle.
    A new edge `u -> v` with `u` already first changes nothing; otherwise
    the vertices from `v` to `u` that `v` reaches move after the others, as
    in Pearce and Kelly's algorithm, and if `v` reaches `u` the sort runs
    again to give the cycle. `try_add_edge` refuses an edge exactly when it
    would close a cycle (`try_add_edge_spec`). Always an order or a cycle,
    as the sort gives (`order_sorted`, `order_cyclic`), and a cycle exactly
    when the sort finds one (`online_offline`).

  Each takes any verified graph and an order on its vertices, as
  `View.Of_directed` does: `Scc.Online (Ugraph.Make (Arcgraph.Make (String)))
  (String)` is one. The offline modules are parameters of the
  online ones, not copies. `FlowMatching` gains `flow`, `no_flow` and
  `max_flow_from`, Dinitz's algorithm on the unit network from a given flow,
  which `max_matching` now calls; its lemma `no_flow` is now `no_flow_feasible`.
- **`Ready`, `Int_graph` and `String_graph`: graphs with every algorithm
  applied.** `Ready.Directed (V) (W)` is `Ordgraph.Make_ord (V)`, its
  operations at the top, with each algorithm as a module named after the
  library's, applied to it and to the weights `W`: `Acyclic`, `Toposort`,
  `Clique`, `Euler`, `Scc`, `Traverse.Bfs` and `Traverse.Dfs`, `Shortest` and
  `Shortest.All`, `Span`, `Matching.Bipartite` and `Matching.Stable`, `Flow`,
  and `Convert` to a `Matrix`. `Ready.Undirected` is the same over
  `Ordgraph.Make_undirected`, without `Toposort`. `Int_graph` (`int`
  vertices and weights) and `String_graph` (`string` vertices, `float`
  weights) are two of them, with `Serde`.
- **One set of words for reaching, in the theory.** Each notion that an
  algorithm proves its results with now has a lemma relating it to the
  spec's `walk` and `reachable` (`GraphPath.v`): `reaches_reachable` and
  `strong_reachable` (Strong.v), `rreach_reachable` (Augmenting.v),
  `rwalk_walk` (Layers.v), `walk_to_reachable` and `reachable_to_walk`
  (Walks.v), `conn_reachable` (Edges.v). `GraphPath.v` adds `reachable_one`,
  `reachable_trans` and `reachable_sym`, and `SGraph vs r`, the graph given
  by its vertices and a successor function, with its `GraphLaws`; the flow
  proofs use it for the residual graph instead of a record of their own.
  `View.WeightedViewInstances` makes a weighted view the spec's `Weighted`.
  New corollaries in those words: `dijkstra_reachable` and
  `bellman_ford_reachable` (Single.v), `component_reachable` (Prim.v), and
  `Summary.v` states them, with `components_reach_each_other`.

- **`src/theory/Summary.v`: what each algorithm is proved to do, in one
  place.** The headline theorems of the cycles, topological sorting,
  cliques, Eulerian trails, strongly connected components, traversals,
  spanning trees, matchings, shortest paths and maximum flows, stated again
  over the instances of `impl/ListImpl.v`, each with a line of plain
  English, and each proved by the theorem it restates, so the file stops
  building if one changes.
- **`docs/architecture.md`: the one list of the library's parts.** The
  layout, each extracted module with its wrapper, Rocq sources, tests and
  example, how a module goes from Rocq to OCaml, and what adding an
  algorithm takes. The dune files and `Extract.v` point to it instead of
  keeping lists of their own.
- **`Weight`: the signatures of the weights, written once.** `Weight.Ordered`
  (`compare`), `Weight.S` (`zero`, `add`, `compare`) and `Weight.Group` (with
  `sub`). `Span.Weight`, `Shortest.Weight` are `Weight.S`; `Shortest.All.Weight`
  and `Flow.Weight` are `Weight.Group`; `Matching.Score` is `Weight.Ordered`,
  so the same module fits all of them, as `Int`, `Float` and Zarith's `Z`
  and `Q` do. `Weight.Leb`, `Weight.Monoid` and `Weight.Path_group` give a
  weight with its order as `leb`, as the extracted functors take it; the
  wrappers use them instead of five copies of the same adapter.
- **Algorithms over any representation.** `Graph.View` is the minimal
  interface a graph representation provides (vertex, successor and
  predecessor folds, and an edge weight lookup), mirroring `GraphOps` in the
  Rocq spec. `G.Derive` completes a view into `G.ACCESS`, and
  `G.Algorithms (A)` gives every algorithm (traversal, SCC, cliques, paths,
  flow, matching, spanning trees) over it, with results in `G`'s vertex and
  edge sets. `G.Canonical` is the adjacency-set graph's own `ACCESS`. Over a
  generic representation, `Span.prim` / `Span.kruskal` return the tree's
  edges rather than a graph.
- A property test checking that the algorithms agree on an adjacency matrix
  and on the adjacency-set graph.
- **`Adjgraph`: a verified adjacency-set graph.** Extracted from the Rocq
  model `src/theory/model/AdjGraph.v`, which proves `GraphLaws`, `PredLaws`,
  `WeightedLaws`, `GraphConsLaws` and `WeightedConsLaws` for it.
  `Adjgraph.Make` is a functor over a set and a map (`SetSig`, `MapSig`),
  whose signatures are subsets of OCaml's `Set.S` and `Map.S`:
  `Adjgraph.Make (Set.Make (String)) (Map.Make (String))` works as it is.
  OCaml's set and map are the trusted base; vertex equality is derived
  from the set, so no separate equality function is needed. `ListImpl.v` implements the interfaces
  with lists, so they are consistent: the resulting instances depend on no
  axioms. Its operations are total: `add_vertex` keeps existing edges,
  `add_edge` / `add_weight` ignore missing endpoints, and `invb` decides the
  representation invariant (`invb_spec`). The QuickChick differential
  tests (edges, and weighted edges) run against it. `Adjgraph` is a module
  of the `fungi` library, so building it needs Rocq.
- Spec (`GraphWeight.v`, `GraphEquiv.v`): `WeightedCons` / `WeightedConsLaws` (`gc_weight`, the
  counterpart of `add_weight`, plus the laws for how `gc_vertex` and
  `gc_edge` treat weights), `all_weighted`, `wedges` with `in_wedges`,
  `weight_gc_empty`, and `wequiv` (equivalence including weights) with
  `refl` / `sym` / `trans`.
- **Vertex removal.** Spec: `GraphRemove` / `GraphRemoveLaws` (`gr_vertex`:
  removal preserves `wf`, drops the vertex and every edge touching it) in
  `GraphCons.v`, and `WeightedRemoveLaws` (the remaining edges keep their
  weights) with `weight_gr_vertex_removed` in `GraphWeight.v`.
  `Adjgraph.remove_vertex` implements them, proved in the model, and touches
  only the removed vertex's neighbours. `SetSig` and `MapSig` gain `remove`,
  so the OCaml set and map plugged into `Adjgraph.Make` must provide it. A
  QuickChick test checks removal against the spec.
- **`ArcGraph`, a reference model** (`src/theory/model/ArcGraph.v`): a graph
  as lists of vertices, arcs and weights, polymorphic in the vertex type
  (with `DecEq`). It proves every law class of the spec, with no axioms.
  The QuickChick tests now build the same graph with `ArcGraph` and with
  `Adjgraph`, using the same operations, and compare them, instead of using
  a model local to the tests.
- **`Arcgraph`: the reference model, extracted.** `ArcGraph.Make` fixes the
  vertex type through `EqSig` (`t` and `equal`), which OCaml's `String`,
  `Int`, ... match as they are: `Fungi.Arcgraph.Make (String)`. It offers the
  same operations as `Adjgraph` (`empty`, `add_vertex`, `add_edge`,
  `add_weight`, `remove_vertex`, `vertices_of`, `edges_of`, `weight_of`, ...).
  Every query scans lists, so it suits oracles and small graphs.
  `ListImpl.NatArcGraph` instantiates it in Rocq.
- **`Ugraph.Make`: verified undirected graphs, extracted.** One functor
  (`src/theory/model/UGraph.v`) makes an undirected graph from any of the
  directed ones (`Adjgraph.Make`, `Arcgraph.Make`, `Ordgraph.Make_ord`),
  with its laws proved once for all of them. `Ordgraph.Make_undirected
  (String)` is the short way to one. Its type is abstract, so a directed
  graph can't be passed for an undirected one; `to_directed` goes the other
  way. `edges_of` lists each edge once (`uedges` in `GraphUndirected.v`).
  `Adjgraph` and `Arcgraph` gain what the functor asks for: `elt`,
  `weight_of` and `has_edge`.
- **Edge removal.** Spec: `GraphRemoveEdge` / `GraphRemoveEdgeLaws`
  (`gr_edge`: removal preserves `wf`, keeps the vertices, and drops exactly
  the edge given) in `GraphCons.v`, and `WeightedRemoveEdgeLaws` (the other
  edges keep their weights) with `weight_gr_edge_removed` in
  `GraphWeight.v`; `gequiv_gr_edge` shows that it respects equivalence. Both
  models implement it, as `remove_edge` in `Adjgraph`, `Arcgraph` and
  `Ordgraph`. Unlike `Graph.remove_edge`, it removes the edge's weight too.
  For undirected graphs, `gr_uedge` and `uremove_edge` remove both arcs. A
  QuickChick test checks it against the spec.
- **`Ordgraph.Make_ord`: the verified graph from a vertex order.**
  `Ordgraph.Make_ord (String)` is `Adjgraph.Make` with its set and its map
  both built from one `compare`, so they can't use different orders. Its
  type is abstract and it offers only the operations that keep a graph well
  formed, where `Adjgraph.Make` also shows its internal steps.
  `test/graph/ordgraph_tests.ml` checks it against `Arcgraph`;
  `examples/ordgraph/flights.ml` is an example, which also runs the
  library's algorithms on it.
- **Docs in the extracted files.** Extraction drops comments, so the build
  now copies the models' doc comments into `adjgraph.ml(i)` and
  `arcgraph.ml(i)` (`scripts/extract_docs.ml`, run by
  `src/applic/internals/dune`, where the extracted graphs now live),
  where editors and odoc show them. Each `(** ... *)` directly above a definition,
  module or record field goes above the item of the same module path. Every
  item of the two models now has a comment.
- **Conversions between the models** (`src/theory/transform/`).
  `convert` (`Convert.v`) rebuilds a graph in another lawful representation.
  It is proved to keep the vertices, edges and weights, and to commute with
  every operation, so with any sequence of them (`convert_run`); converting
  back gives the same graph. `AdjArc.Make` (`AdjArc.v`) is `adj_to_arc` and
  `arc_to_adj` between `AdjGraph` and `ArcGraph`, and `run_agree` shows that
  any operations, weights and removals included, build the same graph in
  both. `ListImpl.NatAdjArc` is the instance for `nat`. `GraphEquiv.v` gains
  the lemmas this rests on: every operation respects `wequiv`
  (`wequiv_gc_weight`, ...), and equivalent graphs list the same things
  (`wequiv_vertices`, ...).
- **The matrix of a graph.** `Matrix` is a graph as a square matrix, read by
  index in constant time, for algorithms such as Floyd–Warshall.
  `Convert.Make_matrix (G)` gives `to_matrix` and `of_matrix` for either kind
  of graph. They are extracted from `src/theory/transform/GraphMatrix.v`,
  which proves that they keep the vertices, edges and weights, that converting
  there and back gives the same graph, and that converting between adjacency
  sets, arc lists and matrices gives the same graph whichever way round.
  `src/theory/model/Matrix.v` has the interface for algorithms (`MatSig`), and
  implements it over any vector (`VecSig`), which OCaml's `Array` is. Indexes
  are `nat` in Rocq and `int` in OCaml, a mapping that is trusted.
  `examples/matrix/distances.ml` is an example: Floyd–Warshall, with routes.
- **The matrix of an undirected graph.** `Convert.Make_matrix_undirected (U)`
  converts an undirected graph to its matrix and back. `of_matrix` takes an
  equality on weights, and gives `None` for a matrix that is not symmetric or
  has a vertex twice. `src/theory/transform/UndirectedMatrix.v` proves that the
  matrix of an undirected graph is symmetric, that converting there and back
  gives the same graph, and that `of_matrix` gives a graph in exactly the
  other cases. `UGraph.UndirectedSig` is the interface it needs: what
  `UndirectedOf` had, without the directed graph underneath.
- **`View`: what a verified algorithm reads of a graph.** `View.S` is an order on
  the vertices, the `kind` of the graph (`Directed` or `Undirected`), its
  vertices, and the successors of each. A verified algorithm is a functor over
  it. `Ordgraph` graphs are a `View.S` as they are: both gain `compare` and
  `kind`, and the undirected one `succs_of`. `src/theory/model/View.v` has the
  laws of a view (`LawfulViewSig`), and proves that every directed and
  undirected model has one. It is separate from `Graph.View`, which the
  algorithms in `Graph` use. It is in `src/applic/algorithms/`, where each
  verified algorithm has a directory with its extracted code and the module to
  use from OCaml.
- **`Acyclic`: whether a graph has a cycle, and finding one.** `Acyclic.Make (G)`
  takes any `View.S`, directed or undirected. It is one depth-first search,
  extracted from `src/theory/algo/acyclic/FindCycle.v`, which proves that what it
  finds is a cycle, that there is none if it finds nothing, and that two
  representations of the same graph get the same answer. `Cycle.v` defines a
  cycle, and checks the definition against two others: a directed graph is
  acyclic exactly when no vertex reaches itself, and a graph of either kind is
  when there is no way to leave a vertex and come back without using an edge
  twice. `Graph.is_acyclic` is unchanged: it is right for directed graphs, but
  any edge of an undirected one counts as a cycle.
- **`Traverse`: breadth-first and depth-first search, over any frontier.** One
  traversal, extracted from `src/theory/algo/traverse/Traversal.v`, keeps what it
  is still to visit in a frontier given as a functor argument (`Traverse.Frontier`:
  `empty`, `push`, `pop`). `Traverse.Bfs (G)` and `Traverse.Dfs (G)` use a queue
  and a stack made of lists, extracted and proved from `Frontier.v`;
  `Traverse.Make (F) (G)` takes any other, such as `Traverse.Queue` and
  `Traverse.Stack`, over OCaml's mutable ones. Each has `fold_until`, `fold`,
  `visits` and `order`, from a list of start vertices. It is proved, for every
  frontier that keeps its laws, that no vertex is visited twice, that each comes
  from a vertex visited before it with an edge to it, and that the vertices
  visited are those that can be reached. The tests check what is not proved:
  shortest distances from a queue, the order of a recursive depth-first search
  from a stack, and the same orders as `Graph.bfs` and `Graph.dfs`, except that
  `Graph.bfs` visits its start vertex again when an edge leads back to it.
- **`Fibheap`: a verified Fibonacci heap** (`src/theory/model/FibHeap.v`,
  `src/theory/spec/FibHeap.v`, `src/theory/support/FibHeap.v`,
  `src/applic/support/`). It is specified
  against a model, the priority queue as the bag of its elements
  (`model/FibHeap.v`): each operation does to `elements h` what the model
  operation does to the bag, up to order (`spec/FibHeap.v`: `FibHeapOf`,
  `FibHeapLaws`). The heap is purely functional, after the legacy `Heap`: a
  pointer to a least root, a list of roots, ranks, consolidation by rank in
  `delete_min`, and cuts with marks and cascading cuts in `decrease`.
  `FibHeap.Laws` proves the laws for elements whose order `leb` is total and
  transitive, with a separate `equal` that `decrease` finds an element by, so
  that two elements may have the same priority: `find_min` is a least
  element, `delete_min` takes it out, `decrease x y` replaces one `x` by `y`
  (and refuses a missing `x` or a higher priority), and `to_sorted` gives the
  elements sorted. The time bounds are not proved, and `decrease` first
  searches for `x`, in linear time, as there are no pointers to the nodes.
  It keeps the roots it does not change and picks the least root again only
  among the trees it changed, and `merge` adds the shorter list of roots onto
  the longer, in time linear in the shorter.
  `Fibheap.Make (struct type t = int let leb = (<=) let equal = Int.equal
  end)` is the extracted heap; a test checks it against a sorted list on
  random operations. The legacy modules (`Graph`, `Heap`, `Treeset`,
  `Unionfind`) are in `src/applic/legacy/`, and the benchmark copy of the
  library copies them from there.
  The `heap/` workloads of `bench/` compare it with `Binheap` and the legacy
  `Heap`: inserting, heap sort, merging and decreasing
  (`bench.exe -only heap/`).
- **`Binheap`: a binary heap** (`src/applic/support/binheap.ml`), next to
  `Fibheap`: the usual priority queue, in an array. It is handwritten OCaml,
  imperative, and not verified. `Binheap.Make` takes the same elements as
  `Fibheap.Make` (`Fibheap.ElemSig`: `leb` and `equal`), with `insert`,
  `find_min`, `delete_min`, `decrease` (a linear search, then a sift up),
  `merge` and `of_list` (linear, by heapify), `copy`, `elements` and
  `to_sorted`, which leaves the heap as it is. `test/structures/binheap_tests.ml`
  checks it against a sorted list on random operations, and that it sorts as
  `Fibheap` does.
- **`Disjoint`: a verified union-find** (`src/theory/model/UnionFind.v`,
  `src/theory/spec/UnionFind.v`, `src/theory/support/UnionFind.v`,
  `src/applic/support/disjoint.ml`). It is specified against a model, a
  partition as the relation "in the same class" (`model/UnionFind.v`:
  `part_empty`, `part_add`, `part_union`, which are partial equivalences):
  `same a b` on the result of each operation is what the model gives
  (`spec/UnionFind.v`: `UnionFindOf`, `UnionFindLaws`), `find` gives one
  representative for each class, in it, and `count` the number of classes.
  `UnionFind.Make (E) (M) (A)` is persistent, after the legacy `Unionfind`:
  each element has an index, through a map `M` that keeps the laws of
  `MapSig`, and the node at its index in a persistent array `A`
  (`PArraySig`, new in `model/Sigs.v`) is a root or a link to the index of
  its parent, with union by rank; the rank goes up along every link, so
  `find` follows at most as many links as there are elements. `union`
  compresses the paths from both elements before it links their roots, and
  the new `compress x` does it for `x` alone (`find` cannot, as it gives back
  no union-find); `find_compress` proves that it changes no representative.
  `union` of two elements already in the same class stops early and gives
  back the union-find it was given (`union_same`, a law of the spec). The
  time bounds are not proved. Extracted as `Disjoint` (the legacy module
  keeps the name `Unionfind`):
  `Disjoint.Make (String) (Map.Make (String)) (Parray)`. `ListImpl.v` has
  `ListArray`, the arrays as lists, and `NatUnionFind`, `Examples.v` examples
  of it, and `test/structures/disjoint_tests.ml` checks the extracted code
  against a list of classes on random operations, with every version read
  back in any order, that `union` stops early, that compression links
  straight to the root, and that the trees stay logarithmic over 100,000
  elements. The docs of `EqSig` and `MapSig` (`model/Sigs.v`) now speak of
  elements as well as vertices. The `uf/` workloads of `bench/` compare it
  with the legacy `Unionfind`: building, unions, same queries mixed with
  unions, and `count` (`bench.exe -only uf/`).
- **`Parray`: persistent arrays** (`src/applic/support/parray.ml`), for
  `Disjoint`: `get` and `set` take constant time on the newest version, and
  older ones stay readable, by rerooting (Baker; Conchon and Filliâtre).
  Handwritten and not verified, with `empty`, `length`, `get` (with the value
  to give outside the indexes), `set`, `push`, `of_list` and `to_list`;
  `test/structures/parray_tests.ml` checks it against lists, applying random
  operations to random older versions.
- **`Fibheap` and `Disjoint` are abstract, and decide their invariants.**
  `support/FibHeap.v` and `support/UnionFind.v` each split into `Core`, the
  code with its representation open, which `Laws` proves, and `Make`,
  `Core` sealed with the spec's signature (`FibHeapOf`, `UnionFindOf`),
  which is what is extracted: the OCaml type `t` is abstract, and only the
  spec's operations are exported, so OCaml code can no longer build a heap
  or a union-find that breaks the invariant the laws assume. The trees,
  nodes and helpers (`root`, `walk`, `relink`, ...) are no longer visible.
  Each spec gains `invb`, the invariant decided, with the law
  `invb_spec : invb x = true <-> inv x`, and `UnionFindOf` gains `depth x u`,
  the number of links from `x` to its root, with `depth_find` and
  `depth_missing`; the tests check `invb` after every operation and measure
  the trees with `depth`. The union-find's invariant now says that each
  index is an element's outright, rather than through a default element.
  `Extract.v` maps `Init.Nat.ltb` to `(<)`. `scripts/extract_docs` gives a
  module that `Include`s another the comments of the included one, which
  documents the sealed `Make`s, and also fills in docs that were missing in
  `ugraph.ml(i)` and `graphlaplacian.ml(i)`.
- **`Toposort`: topological sorts, verified** (`src/theory/algo/toposort/`,
  `src/applic/algorithms/toposort/`). The depth-first sort of
  `Graph.toposort`, over a `View`: `Toposort.Make (G)` gives `sort`, which
  returns `Ok order` or `Error cycle`, `order` and `is_dag`. It is extracted
  from `TopoSort.TopoSort`, a functor over a set of vertices and the view.
  It is the search of `FindCycle.v`, run on the arcs, which now lists each
  vertex when it is done: one run gives the order, or the cycle.
  `FindCycle.v` proves that the list has each vertex once and, in a directed
  graph, every edge forward (`run_clear`, with `forward` in `Cycle.v`).
  `TopoSort.v` defines topological orders (`topo_order`: each vertex once,
  every edge forward) for any graph, and proves that what is sorted is one
  (`order_sound`, `toposort_sorted`), that what is not sorted has a cycle
  (`order_none`, `toposort_cycle`), that a graph is a DAG exactly when it has
  a topological order (`dag_iff_order`, `topo_order_acyclic`), that every
  vertex reachable from another comes after it (`forward_reaches`), and that
  the representation does not matter (`topo_order_gequiv`). Unlike
  `Graph.toposort`, it gives a cycle rather than a wrong order on a graph
  with one; on a DAG it gives the same order. `ListImpl.v` instantiates it
  (`NatTopoSearch`, `NatTopo`, `NatArcTopo`), `Examples.v` sorts the diamond
  and shows a cycle, and `test/graph/toposort_tests.ml` checks it on random
  graphs, against `Acyclic` and `Graph.toposort`. The `toposort/` benchmarks
  compare it with `Graph.toposort`.
- **`Clique`: maximal cliques, verified** (`src/theory/algo/clique/`,
  `src/applic/algorithms/clique/`). The Bron–Kerbosch algorithm of
  `Graph.Cluster`, over a `View`: `Clique.Make (G)` gives `cliques`, with no
  pivot, and `cliques_pivot`, with Tomita's pivot, the vertex with the most
  neighbours among those that could be added. Two vertices are adjacent when
  each has an edge to the other; an edge from a vertex to itself does not
  count. It is extracted from `Clique.Cliques`, a functor over a set of
  vertices, a map from them and the view. `Clique.v` defines cliques and
  maximal ones for any graph (`adj`, `clique`, `maximal`, with
  `maximal_iff` and `maximal_gequiv`), and proves that each maximal clique
  is listed once: what is listed is a maximal clique (`cliques_sound`), every
  one is listed (`cliques_complete`), and no two lists have the same vertices
  (`cliques_distinct`). One proof covers both: it holds for any pivot that is
  in `p` or `x` (`pivot_sound`, `pivot_complete`, `pivot_distinct`), and for
  none, so the pivot changes nothing in what is found (`cliques_pivot_same`).
  To add a vertex, the search goes through its neighbours or through `p` and
  `x`, whichever is shorter, so it is linear on sparse graphs.
  `ListImpl.v` instantiates it (`NatCliqueSearch`, `NatCliques`,
  `NatUndirectedCliques`), `Examples.v` lists the cliques of the diamond
  with an edge across it, and `test/graph/clique_tests.ml` checks on random
  graphs, against every set of vertices, that each maximal clique is listed
  once, with and without the pivot, and that the cliques are those of
  `Graph.Cluster.bronkerbosch` and `bronkerbosch2`. The `clique/` benchmarks
  compare both with them.
- **`Euler`: Eulerian trails and circuits, verified** (`src/theory/algo/euler/`,
  `src/applic/algorithms/euler/`). Hierholzer's algorithm, after
  `Graph.Path.hierholzer`, over a `View`, directed or undirected:
  `Euler.Make (G)` gives `trail` and `circuit`. It is extracted from
  `Euler.Trails`, a functor over a set of vertices, a map from them and the
  view. `Euler.v` defines trails for any graph (`steps`, `arcs_of`, `trail`,
  `circuit`, `eulerian`: in an undirected graph, each step stands for its
  edge both ways), and proves that what is found is a trail (`trail_sound`,
  `circuit_sound`) and that if none is found there is none
  (`trail_complete`, `circuit_complete`): the edges left are balanced but at
  the walk and its end (`balanced`, `visit_right`), and those left at the end
  can't be reached from it (`stranded`). `ListImpl.v` instantiates it
  (`NatTrailSearch`, `NatTrails`, `NatUndirectedTrails`), `Examples.v` finds
  the circuit of the undirected diamond and the trail of the diamond with an
  edge across it, and `test/graph/euler_tests.ml` checks on random graphs,
  against every walk, that a trail or circuit is found when there is one.
  It also checks the legacy `Graph.Path.hierholzer` in the same way, which
  found the bugs below (see Fixed). The `euler/` benchmarks compare the two.
- **`Shortest`: shortest paths from a vertex, verified**
  (`src/theory/algo/path/`, `src/applic/algorithms/shortest/`). Dijkstra's
  algorithm and Bellman-Ford, after `Graph.Path.dijkstra` and `bellmanford`,
  over a `View` with weights, directed or undirected: `Shortest.Make (G) (W)`
  gives `dijkstra` and `bellman_ford`, each returning a `tree` or an
  `error` (`Negative_edge (u, v)`, `Negative_cycle c`), and `path`,
  `distance` and `distances` to read the tree. An unreached vertex has no
  distance: no `Axiom` infinities. It is extracted from
  `Single.SingleSource`, a functor over the weights, an equality on the
  vertices, a set and a map of them, the pairs of a distance and a vertex
  (`Relax.QOrder`) with a heap of them, and the view; `Make_with` takes a
  heap of your own. Dijkstra's puts a vertex in the heap again when it comes
  nearer, so the heap needs no `decrease`. `Walks.v` defines walks, their
  costs, shortest walks and closed walks of negative cost, for any edge
  weights, and proves that every walk can be cut down to one with fewer
  edges than there are vertices (`short_walk`). `Relax.v` proves, for both
  algorithms, that once no edge leads anywhere more cheaply, the walks read
  back along the predecessors are shortest (`ok_path`), reach every vertex
  that can be reached (`ok_path_some`), and that no closed walk of negative
  cost can be reached (`ok_no_neg`). Distances are compared by weight, then
  by number of edges, so the walk back always ends, even over edges of
  weight zero. `Dijkstra.v` proves that its loop ends there when no weight is
  below zero, and that otherwise it gives such an edge; `BellmanFord.v` that
  its rounds end there exactly when no closed walk of negative cost can be
  reached, and that otherwise it gives one, checked. `Single.v` puts it
  together over the view, and proves that both give the same distances.
  The weights are `LawfulPathWeightSig`: those of `Span`, with sums that
  keep the order strictly. `ListImpl.v` instantiates it over the integers
  (`ZWeight`, `ZDist`, `ZDistHeap`, `ZPaths`, `ZUndirectedPaths`), and
  `Examples.v` runs both on a graph with an edge below zero, and with a
  closed walk of negative cost. `test/graph/shortest_tests.ml` checks on
  random graphs, against every simple path and every simple closed walk,
  that the paths are shortest with the fewest edges, and that each fails
  exactly when it must. It also checks the legacy `Graph.Path.dijkstra` and
  `bellmanford` against them, to the vertices that can be reached. The
  `shortest/` benchmarks compare the two.
- **`Shortest.All`: shortest paths between every two vertices, verified.**
  Floyd-Warshall and Johnson's algorithm, after `Graph.Path.floydwarshall`
  and `johnsons`: `Shortest.All.Make (G) (W)` gives `floyd_warshall` and
  `johnson`, each returning a `table` or `Negative_cycle c`, and `path`,
  `distance` and `distances`, which take the start too. The table has, for
  each vertex, the tree of its shortest walks, as `Shortest` gives from one;
  the weights need `sub` too (`All.Weight`). It is extracted from
  `All.AllPairs`. `Floyd.v` proves Floyd-Warshall: once the pivots `K` are
  done, each row has every vertex at most as far as every walk to it whose
  vertices in between are in `K`, and that repeats no vertex
  (`inside_step`), each row stays a tree that reads back (`pivot_good`), and
  in the end every row is a shortest-path tree (`fw_ok`); a closed walk of
  negative cost has one in it that repeats no vertex (`neg_simple`,
  `Walks.v`), so a vertex then reaches itself below zero, which it checks
  for (`fw_no_neg`, `fw_neg_iff`). `Johnson.v` proves Johnson's algorithm:
  the potentials from Bellman-Ford, run from a vertex added with an edge of
  weight zero to every other (over `option` vertices, `OptEq`, `OptMap`),
  keep every new weight at least zero (`potential_feasible`); along a walk
  the new weights add up to its cost plus a constant (`walk_unrw`); so the
  trees of Dijkstra's algorithm, shifted back, are shortest-path trees
  (`back_ok`, `jo_ok`). It fails exactly when some closed walk costs less
  than zero (`jo_neg_iff`). `All.v` proves that both give shortest paths,
  that they agree, and agree with Bellman-Ford from each vertex. The weights
  are `LawfulPathGroupSig`: `LawfulPathWeightSig` with `sub`, and
  `sub x y + y = x`. `ListImpl.v` adds `sub` to `ZWeight` and instantiates
  it (`ZAllPaths`); `Examples.v` runs both on the graph of the
  single-source examples, from every vertex, and on the one with a closed
  walk of negative cost. `shortest_tests.ml` checks both on random graphs,
  directed and undirected, against every simple path, and against
  Bellman-Ford. The `shortest/all-*` benchmarks compare them with the legacy
  `floydwarshall`, which keeps arrays and is faster at these sizes.
- **`Scc`: strongly connected components, verified** (`src/theory/algo/scc/`,
  `src/applic/algorithms/scc/`). Tarjan's algorithm and Kosaraju's, after
  `Graph.Scc.tarjan` and `kosaraju`, over a `View`, directed or undirected:
  `Scc.Make (G)` gives `tarjan` and `kosaraju`, each returning the
  components with their numbers, read by `components` (in a topological
  order), `count`, `component` (the number of a vertex's component),
  `members`, `same` and `condensation` (the edges between components). It is
  extracted from `Scc.Components`, a functor over a set of vertices, a map
  from them and the view. `Strong.v` defines the components of a graph
  (`components`) from reachability, `clos_refl_trans` of the edges, as in
  `GraphPath`: two vertices are in one component exactly when each reaches
  the other, and every edge goes from a component to the same one or a later
  one, which also makes each component as large as it can be
  (`components_spec`); any two lists of components have the same ones
  (`components_unique`). `Kosaraju.v` proves Kosaraju's algorithm
  (`kosaraju_spec`): the first search lists the vertices so that the first
  of each component in the list reaches all it can before any vertex of an
  earlier component (`first_rep`), and the second search, over the reverse
  graph (`transpose_spec`), takes exactly the component of each first vertex
  (`grab_spec`). `Tarjan.v` proves Tarjan's (`tarjan_spec`), with the
  invariants of the stack and the low numbers of the search (`tstate`).
  `Scc.v` proves the numbers (`index_spec`) and that the edges between
  components go forward (`condense_spec`, `condense_forward`), and that
  both algorithms find the same components (`agree`). `ListImpl.v`
  instantiates it (`NatTarjan`, `NatKosaraju`, `NatComponents`), and
  `Examples.v` runs both on the diamond with an edge back.
  `test/graph/scc_tests.ml` checks on random graphs, directed and
  undirected, against reachability by brute force, the components, their
  order, the numbers and the condensation; it also checks the legacy
  `Graph.Scc` in the same way, which found the bug below (see Fixed).
  `examples/scc/modules.ml` finds the components of the calls between the
  modules of a program, and the `scc/` benchmarks compare the verified code
  with the legacy.
- **`Matching`: Hall's theorem and stable matchings, verified**
  (`src/theory/algo/matching/`, `src/applic/algorithms/matching/`).
  `Bipartite.v` defines a matching of a graph (pairs along edges, no vertex
  twice on either side), one that saturates a list of vertices, Hall's
  condition on the list, and a `deficient` part of it, and proves that a
  matching gives Hall's condition (`matching_hall`). `Augment.v` finds the
  matching by augmenting paths, one depth-first search from each vertex of
  the list, which takes a free successor first: `saturate` gives the matching
  (`saturate_matching`), or, when a search finds no path, the vertices it
  reached on the left, whose successors are all among the ones it saw, one
  fewer (`saturate_deficient`). That proves Hall's theorem
  (`hall_theorem`): a matching saturates the list exactly when Hall's
  condition holds; and `hall` decides it (`hall_spec`). `GaleShapley.v`
  proves the Gale-Shapley algorithm, over any preferences: the proposers'
  lists, in an order, and the acceptors' strict preference, transitive and
  asymmetric. Its result is stable (`gale_shapley_stable`): an acceptor only
  trades up, and a proposer goes down its list, so no pair would both rather
  be together (`inv_reject`). With no ties, each proposer gets the best
  partner it has in any stable matching (`gale_shapley_optimal`): no one is
  turned down by a partner it has in a stable matching. `Matching.v` runs
  both over a view: `Hall` (`saturate`, `hall`), and `Stable`, which reads
  the preferences from the weights of the edges, in a total order, the
  heaviest liked best (`stable_spec`, `stable_optimal`), sorting each
  proposer's edges with the standard library's merge sort. From OCaml,
  `Matching.Bipartite (G)` gives `saturate`, a result with the matching or
  the `deficiency`, and `hall`; `Matching.Stable (G) (W)` gives
  `stable g ~proposers ~acceptors`. Extracted to `marriage.ml`. `ListImpl.v`
  instantiates them (`NatAugment`, `NatGaleShapley`, `NatHall`,
  `NatUndirectedHall`, `NatStable`, `NatUndirectedStable`, with
  `NatScore`), and `Examples.v` runs them on workers and jobs, and on two
  proposers and two acceptors. `test/graph/matching_tests.ml` checks, on
  random graphs, directed and undirected, the matching, or why there is
  none, against Hall's condition over every subset and every assignment, and
  the stable matching against every matching: stable, with and without
  ties, and the best for the proposers; it checks the legacy
  `Graph.Matching` too, which found the bugs below (see Fixed).
  `examples/matching/mentors.ml` matches students with mentors, both ways,
  and the `matching/` benchmarks compare the verified code with the legacy.
- **`Flow`: maximum flows and minimum cuts, verified**
  (`src/theory/algo/flow/`, `src/applic/algorithms/flow/`). `Network.v`
  defines a flow of a network (within the capacities, kept at every vertex
  but the source and the sink), its value, the residual capacity, cuts and
  their capacity, and proves weak duality (`weak_duality`: no flow is worth
  more than a cut) and the certificate of a maximum (`cut_certificate`,
  `certificate_max`, `certificate_min_cut`): a cut from which no residual
  capacity leaves has the flow's value as capacity, so the flow is a
  maximum and the cut a minimum. `Augmenting.v` finds augmenting paths with
  any traversal of the residual graph, given as its `visits` function, and
  sends the bottleneck along each; the flows each way of a pair are kept
  apart, and a push first sends back what goes the other way. `max_flow`
  checks a starting flow, augments at most `fuel` times, and gives a maximum
  flow with a minimum cut, the flow so far, or a rejection
  (`max_flow_spec`). A traversal may stop once it reaches the sink, and
  must visit all that the source reaches otherwise (`visits_ok`).
  `VisitsLaws` proves that `Reach`, `Traversal.Search` stopped at the sink,
  does what it needs, for every frontier (a stack gives Ford-Fulkerson);
  `Layers.v` is a breadth-first search one layer at a time, which stops at
  the sink too, does what it needs
  (`visits_ok_layers`) and gives shortest paths: each parent is one edge
  closer to the source than its child (`levels_ok_layers`), which gives
  Edmonds-Karp. `EdmondsKarp.v` proves that Edmonds-Karp needs at most
  `V * (2E + 1)` rounds (`max_flow_total`): augmenting along a shortest
  path never brings the sink closer (`dist_grows`), and while its distance
  stays the same, the arcs on shortest paths only go away (`short_kept`),
  the saturated one at least. `Flow.v` runs them over a weighted view, the
  weights as capacities (`edmonds_karp_spec`, `ford_fulkerson_spec`,
  `is_flow_spec`, `value_spec`, and `edmonds_karp_total`: with that many
  rounds, Edmonds-Karp never stops short); `fuel` keeps Ford-Fulkerson
  total. `Dinitz.v` proves Dinitz's algorithm (`dinitz`, in
  `Augmenting.v`): each phase finds the levels of the residual graph by the
  same breadth-first search (`levels_spec`), then augments along paths of
  the level graph, found depth first, with what led nowhere dropped
  (`scan_spec`, `dfs_spec`), until none is left: a blocking flow
  (`block_spec`); augmenting only adds arcs that go back a level
  (`back_arc`, `layered_back` in `EdmondsKarp.v`), so the next phase finds
  the sink farther (`end_walk`, with `closer_ok_layers`: the search finds
  every vertex closer than the sink), and `V` phases are enough
  (`phases_total`, `dinitz_spec`, `dinitz_total`). `HallFlow.v` relates
  flows to matchings: in the unit network of a
  graph (a source, the left and right copies of the vertices, a sink, every
  capacity one), no flow is worth more than the number of vertices to match
  (`flow_upper`), a matching that saturates them gives a flow worth that
  many (`matching_flow`), and such a flow gives Hall's condition
  (`flow_hall`); with Hall's theorem, Hall's condition holds exactly when a
  maximum flow is worth that many (`hall_flow`, `hall_max_flow`). It
  goes the other way too: any flow of the unit network gives a matching,
  its pairs where the flow joins the copies, with as many pairs as the flow
  is worth (`flow_matching`), and any matching a flow worth its pairs from
  the vertices to match (`matching_value`), so a maximum flow gives a
  maximum matching (`max_flow_matching`). `FlowMatching.v` runs it:
  `max_matching` builds the unit network, with sets and maps of its nodes
  made of those of the vertices (`NodeSet`, `NodeMap`) and capacities `one`
  in weights it takes (`UnitGroupSig`), finds a maximum flow by
  Dinitz's algorithm, with the phases that are proved enough, and reads the
  matching off; it is a matching, from the vertices to match, with as many
  pairs as any (`max_matching_spec`), which saturates them exactly when
  Hall's condition holds (`max_matching_hall`, `max_matching_saturates`).
  From OCaml it is `Matching.Bipartite.maximum`. From
  OCaml, `Flow.Make (G) (W)` gives `edmonds_karp`, `ford_fulkerson` and
  `dinitz`, with `?initial`, a flow to start from, and `?max_rounds` (by
  default `V * (2E + 1)` for Edmonds-Karp and `V` phases for Dinitz, proved
  to be enough), and a result with the flow, its value and a minimum
  cut, or why there is none; and `empty`, `of_list`, `to_list`,
  `flow_on`, `is_flow` and `value`. Extracted to `maxflow.ml`. `ListImpl.v`
  instantiates them (`ZFlow`, `ZUndirectedFlow`, `NatHallFlow`,
  `NatFlowMatching`), and
  `Examples.v` runs them on a small network and proves that no flow of it is
  worth more. `test/graph/flow_tests.ml` checks, on random networks, the
  value against the least cut by brute force, the flow, the cut and its
  capacity, starting again from a partial flow, the errors, an undirected
  graph, the agreement with the legacy `Graph.Flow`, which found the bugs
  below (see Fixed), and, on random bipartite graphs, that a maximum flow of
  the unit network pairs every vertex exactly when `Matching.Bipartite.hall`
  says so, and Dinitz against Edmonds-Karp, on larger networks too, with
  its phases counted; `test/graph/matching_tests.ml` checks that `maximum` gives a
  matching as large as any, by brute force. `examples/flow/pipes.ml` sends
  water through pipes, and pairs students with mentors as a flow and by
  `maximum`, and the `flow/` benchmarks compare the verified code with the
  legacy, and `maximum` with the flow of the unit network built by hand.
  Dinitz takes 44 ms on the unit network of 1000 + 1000 vertices, where
  Edmonds-Karp takes 1.2 s and the legacy 613 ms, and `maximum` 42 ms.
  Dinitz is the one the documentation, the README and `examples/flow`
  use: on capacities that differ widely, such as amounts of money from 1 to
  10^12 yen, Edmonds-Karp takes 28 to over 100 times as long (the
  `flow/jpy-` benchmarks, in `Int`, Zarith `Z` and Zarith `Q`). Zarith's `Z`
  and `Q` are weights as they are: `Z` costs no more than `Int` and cannot
  overflow, `Q` is exact for fractions; the tests run them, past `max_int`
  too. Capacity scaling was tried, and was slower: it is not in.
  Ford-Fulkerson is proved to end with integer capacities: when every
  positive weight is at least some `one`, each round adds at least `one`
  (`rounds_stopped`, `Augmenting.v`), so `max_flow` with any traversal never
  runs out of rounds if no flow is worth `fuel` times `one` more than the
  start (`max_flow_bounded`), which the cut of the source alone bounds
  (`max_flow_total_cut`, by weak duality); `Flow.v` has
  `ford_fulkerson_total`, and `ListImpl.v` `ZFlow_ford_fulkerson_total`:
  with integers, the capacity out of the source, less the starting value,
  plus one rounds are enough. `flow_tests` runs Ford-Fulkerson with exactly
  that many.
- **Clusters in `Serde`.** A document's statements can be subgraphs:
  `Group (name, attrs, stmts)`. `to_doc`, `to_dot` and `write` take
  `~clusters:(vertex -> int option)`, with `~cluster_name` (`cluster_%d` by
  default) and `~cluster_attrs`, and put the vertices of each cluster, and
  the edges between them, in a subgraph, which Graphviz draws as a box:
  `~clusters:(C.component t)` draws the components of `Scc`. Reading counts
  the statements in subgraphs as if they were outside. In `GraphSerde.v`,
  `encode_clustered` and `to_doc_clustered` gather the statements
  (`gather`), and reading their document gives the same graph
  (`of_to_doc_clustered`), since the statements only move
  (`gather_perm`, `decode_perm`). `Dot` writes groups as
  `subgraph "name" { ... }`, and reads a subgraph that stands on its own as
  a group, with its name and attributes; one at an end of an edge is read
  as before.
- **`Span`: minimum spanning trees, verified** (`src/theory/algo/span/`,
  `src/applic/algorithms/span/`). Kruskal's and Prim's algorithms, after
  those of `Graph.Span`, now over the supporting structures: Kruskal's keeps
  its forest in a union-find and both take edges from a heap. They are
  extracted from `Kruskal.Kruskal` and `Prim.Prim`, functors over the weights
  (`WeightSig`, a sum and a total order), an equality on the vertices, the
  union-find (`UnionFindOf`) or a set (`SetSig`), the edges ordered by weight
  (`Edges.EdgeOrder`) with a heap of them (`PQueueOf`, a new part of
  `spec/FibHeap.v` that every `FibHeapOf` has), and the view of a graph with
  its weights. `Span.Make (G) (W)` applies them to `Disjoint`, `Fibheap` and
  OCaml's sets; `Span.Make_with (G) (W) (U) (H)` takes a union-find and a heap
  maker of your own. Each gives `kruskal`, `prim`, `cost` and `edges`, the
  edges as `((u, v), w)`. It is proved, for every lawful graph, union-find
  and heap, that Kruskal's result is a minimum spanning forest of the
  weighted edges (`kruskal_msf`), and that Prim's, on an undirected graph, is
  a minimum spanning tree of the part around its start (`prim_msf`), and of
  the whole graph when it is connected. Unlike `Graph.Span`, Kruskal's needs
  no assumption about isolated vertices, and Prim's raises
  `Invalid_argument` on a directed graph rather than giving a wrong tree.
  `Forest.v` has the theory, over any list of weighted edges, for use beyond
  these two: connections (`conn`, with `conn_cons`, the `part_union` of the
  union-find model), forests, spanning forests, `msf`, the exchange lemma,
  the **cut property** (`cut_property`), `promising_msf`, and `msf_cost`
  (all minimum spanning forests cost the same). `View.v` gains
  `WeightedViewSig` and `LawfulWeightedViewSig`, which `DirectedView` and
  `UndirectedView` now keep, and `view.ml` gains `View.Weighted` (which
  `Ordgraph` graphs have) and `View.With_weights`, to add the weights to any
  view. `ListImpl.v` instantiates both algorithms (`NatKruskal`,
  `NatUndirectedKruskal`, `NatPrim`), and `Examples.v` computes Kruskal's
  tree of a square and proves that both algorithms agree on cost on every
  connected undirected graph. `test/graph/span_tests.ml` checks both
  against the least cost over every set of edges, on random graphs, and
  against the legacy `Graph.Span`. The `span/` benchmarks compare both with
  `Graph.Span` (see bench/README.md).
- **`Serde`: writing graphs out and reading them back**
  (`src/theory/algo/serde/`, `src/applic/algorithms/serde/`, `src/sexp/`).
  A graph is written as a document, the statements of a DOT file, which a
  format prints. `Serde.Make (V) (W) (G)` and `Serde.Make_undirected` give
  `to_doc`, `of_doc`, `to_dot`, `of_dot`, and `write` and `read` for any
  `Serde.FORMAT`. `V` and `W` are labels (`Serde.LABEL`), which write a vertex
  or a weight as text and read it back: `Serde` has `Int`, `Float` (the
  fewest digits that read back exactly), `String`, `Bool`, `Unit` and
  `Of_string`, and the optional library `fungi.sexp` (needs sexplib0 and
  parsexp) has `Fungi_sexp.Label` for types with `[@@deriving sexp]`. The
  documents are extracted from `GraphSerde.Make` and `MakeUndirected`, and
  proved: for labels that read back what they write, reading the document of
  a graph gives a graph `wequiv` to it (`of_to_doc`), and any document that
  reads gives a well-formed graph (`of_doc_inv`). `Dot` prints DOT and parses
  it by hand: chains, subgraphs, `node` and `edge` defaults, ports, quoted
  strings with `+`, HTML strings and comments, with the line and column of an
  error. `test/graph/serde_tests.ml` checks fixed output and inputs, and that
  random documents and random graphs, of each kind and representation, read
  back, and `bench/` has workloads for writing and reading each kind.
  `GraphSerde.FiniteLabel` makes a lawful label for a type with finitely
  many values from a printer and the list of the values, with laws that are
  checked by computation (`strings_nodup`). The printer can be QuickChick's
  `QCDerive Show`, which derives no parser: `test/rocq/theory/SerdeLabels.v`
  derives one for colours and writes a graph of them out and back. `ListImpl` has `NatLabel` (hexadecimal) and `NatSerde`, and
  `Examples.v` writes the weighted diamond out and reads it back. Extraction
  now maps Rocq strings to OCaml's (`ExtrOcamlNativeString`).
- **`UndirectedBuild`** (`src/theory/transform/UndirectedBuild.v`): building
  an undirected graph from its vertices and edges with `Convert.build`, and
  `build_spec`, which says when the result is `wequiv` to a graph. The
  undirected matrix conversion and the undirected serde both use it, instead
  of the matrix proving it for itself.
- **`Ugraph.MakeOrd`: undirected graphs with ordered vertices**
  (`src/theory/model/UGraph.v`). The same as `Ugraph.Make`, with an order
  on the vertices (`LawfulOrderSig` in `Sigs.v`: the standard library's
  `Orders.TotalLeBool'` and `leb_antisym`), which `edges_of` uses to list
  each edge once from its smaller end in one pass over the arcs. `Make`
  removes the vertices from a copy as it goes, which costs more.
  `Ordgraph.Make_undirected` is now `MakeOrd`, with `Ordgraph.Leb` turning
  `compare` into the order. Both functors share `UGraph.Core`, everything but
  the edges, and prove the same interface, so nothing else changes.
  `ListImpl` has `NatOrder` and `NatOrdUndirected`, `ugraph_tests` checks
  `MakeOrd` against the naive model, and `bench/` compares the two
  (`uadj/edges_of`, `uadj/edges_of-unordered`).
- `GraphEquiv.gequiv_succs_in`: equivalent graphs give a vertex the same
  successors, with no laws needed. `wequiv_succs` and the Laplacian use it;
  the Laplacian's own `succs_wequiv` is gone.
- **Monoids and semirings** (`Sigs.v`, `src/theory/model/Algebra.v`).
  `MonoidSig` and `SemiringSig`, each with its laws as separate interfaces
  (`MonoidLaws`, `CommLaws`, `SemiringLaws`, `GroupLaws`), combined as
  `LawfulMonoidSig`, `LawfulCommMonoidSig` and `LawfulSemiringSig`.
  `NumSig` is now a monoid with `one` and `sub`, and `LawfulNumSig` is
  `NumSig <+ MonoidLaws <+ CommLaws <+ GroupLaws`. `Algebra.v` has `msum`, a
  sum over any monoid, and the facts that follow from the laws:
  `CommMonoidFacts` (sums by index and of lists), `GroupFacts` (minus) and
  `SemiringFacts` (`path_sum`, the `add` over paths of the `mul` along each,
  and `path_sum_extend`). The Laplacian uses them instead of its own.
  `ListImpl` has three semirings, `BoolSemiring`, `MinPlus` and
  `CountSemiring` (whether there is a path, a shortest one, how many), and
  `Examples.v` computes each over the diamond.
- **`Laplacian`: the Laplacian of a graph** (`src/theory/algo/laplacian/`,
  `src/applic/algorithms/laplacian/`). `Laplacian.Make (N)` takes the matrix
  of a graph to `D - A`, as an `N.t array array`, with `degree` and `entry`
  for one vertex or entry. `N` is any number with `zero`, `one`, `add` and
  `sub` (`NumSig`, in `Sigs.v`), such as `Int` or `Float`; an edge with no
  weight counts as `one`. Extracted from `GraphLaplacian.Make`, over any
  `MatSig` and `VecSig`, and proved for numbers with the laws of a commutative
  group (`LawfulNumSig`, which `Int` keeps and `Float` doesn't): what each
  entry is, that each row sums to zero, that the Laplacian of a symmetric
  matrix is symmetric with columns that sum to zero, and that each entry is
  `laplacian_of` the graph, the same for any two representations of it
  (`laplacian_of_wequiv`). `DirectedLaws` and `UndirectedLaws` state these for
  the matrix of a directed or undirected graph. Extraction now maps
  `Matrix.cell` to OCaml's `Matrix.cell`, so that `Matrix` fits the functor.
  `ListImpl` has integers (`ZNum`) and the Laplacian over them, and
  `Examples.v` computes that of the weighted diamond, with and without an
  edge to itself. `test/graph/laplacian_tests.ml` checks it against `D - A`
  read from the graph, on random graphs of each kind and representation, and
  `bench/` has a workload for it.
- **Benchmarks, profiles and coverage** (`bench/`, `bench/README.md`).
  `bench/workloads.ml` lists workloads over the extracted code: building each
  graph, removal, the conversions, the matrix, `Acyclic` and each traversal.
  `bench/bench.exe` benchmarks them with core_bench (`dune build @bench`, or
  `-only`, `-sizes`, `-list` and every core_bench flag); nothing there runs with
  `dune test`. `scripts/profile.py WORKLOAD` runs one against a copy of the
  library in which landmarks records every call (`bench/landmarks`), and draws
  flame graphs of time and allocation by call path (`scripts/flamegraph.py`,
  self-contained SVG), with the call tree as text. `--sampler` samples the
  plain code with Instruments instead, and `--trace` records a timeline of the
  runs and of each phase of the garbage collector from OCaml's runtime events
  (`bench/tracer.ml`), as a trace that Perfetto opens: each run with its
  numbers, the GC phases with plain names, and the memory allocated and the
  size of the heap. It prints the spread of the run times and of the GC
  pauses. Several workloads, separated by commas, go side by side in one
  trace, with a table to compare them. `scripts/coverage.sh` runs every test
  with the library instrumented by bisect_ppx, and writes an HTML report. The
  library has `(instrumentation (backend bisect_ppx))`, which is inactive
  unless asked for. landmarks, landmarks-ppx and bisect_ppx are development
  dependencies; without landmarks, bench/landmarks is skipped.
- **Walks and reachability** (`src/theory/spec/GraphPath.v`). `walk`, `walkb`
  and `reaches_walk` move there from `Cycle.v`, and `reachable` from
  `Traversal.v`, so that other algorithms can state what they find with them.
  New: `reachable_rt` and `reachable_walk` show that `reachable` is Rocq's
  `clos_refl_trans` of the edges from a start vertex, and a walk from one;
  `reachable_mono`, `walk_gequiv` and `reachable_gequiv` show that only the
  edges matter. `Traversal.order_rt` restates what a traversal visits with
  `clos_refl_trans`. `Cycle.v` and `Traversal.v` export the new file, so the
  names they had are where they were. Nothing extracted changes.
- **Shared interfaces and helpers.** `SetSig`, `MapSig` and `EqSig` move to
  `src/theory/model/Sigs.v`, so the algorithms no longer import `AdjGraph` for
  a set. It also has `dec_of_eqb`, the decidable equality that `AdjGraph`,
  `ArcGraph` and the list sets used to build each on its own, and
  `SetFacts (S)`, lemmas about sets that `FindCycle` and `Traversal` had
  proved separately. `ListImpl`'s `Key` gives way to `EqSig`.
  `DirectedInstances (G)` (`Directed.v`) and `ViewInstances (G)` (`View.v`)
  make a graph an instance of the spec's classes, in place of the blocks of
  hints that `GraphMatrix`, `FindCycle` and `Traversal` repeated. The modules
  that are extracted keep their own: a functor applied there would leave an
  empty module in the OCaml. The generated OCaml is unchanged, apart from where
  the signatures sit in `adjgraph.ml` and `arcgraph.ml`. In OCaml,
  `View.Of_directed (G) (O)` and `View.Of_undirected (U) (O)` give a verified graph a view from an order on its
  vertices, such as `View.Of_directed (Arcgraph.Make (String)) (String)`, and
  `View.Vertices (G)` is the set of vertices that `Acyclic` and `Traverse`
  build. The tests of the algorithms share their graphs through
  `test/graph/fixtures.ml`.
- **`Convert`: the conversions, in OCaml.** `Convert.Make (Adj) (Arc)` gives
  `adj_to_arc` and `arc_to_adj`, for instance over `Ordgraph.Make_ord
  (String)` and `Arcgraph.Make (String)`. It wraps the extracted `Adjarc`.
  `test/graph/convert_tests.ml` checks the theorems on random graphs. The
  interface both functors take, `DirectedSig`, moves from `UGraph.v` to
  `src/theory/model/Directed.v`.
- **Scripts with every operation** (`src/theory/spec/GraphScript.v`).
  `graph_op` lists the operations of the spec, weights and removal included,
  and `graph_run` applies a list of them. A script keeps a graph well formed
  (`wf_graph_run`) and equivalent graphs equivalent (`wequiv_graph_run`).
  `graph_run_of_gc_op` shows that a `gc_op` script is one of these.
- **The models agree, by proof.** Construction scripts (`gc_op`, `gc_run`
  in `GraphCons.v`) list `gc_vertex`/`gc_edge` steps; `gequiv_gc_run`
  proves that any two lawful representations running the same script build
  equivalent graphs, and `gequiv_gr_vertex` that removal keeps them so.
  `ListImpl.equiv_adj_arc` is the instance for the two models.
- **Undirected graphs** (`src/theory/spec/GraphUndirected.v`), with no new
  representation: an undirected edge is a pair of opposite arcs.
  `undirected g` / `wundirected g` say a graph (and its weights) is
  symmetric; the classes `Undirected` / `WeightedUndirected` are for
  representations where every well-formed graph is. `gc_uedge` and
  `gc_uweight` construct undirected edges in any representation, with laws,
  proved from the directed ones, that construction and removal keep a graph
  undirected; `ugc_run` runs undirected scripts (`gequiv_ugc_run`), and
  `preds_succs` shows predecessors and successors coincide. `ugraph V W G`
  keeps only the undirected graphs of a lawful `G`: an instance of
  `Undirected` for every model, erased to `G` by extraction. `urun` runs an
  undirected script in it, and `gequiv_urun` shows that it builds what
  `ugc_run` builds in any representation. `ListImpl.NatUGraph` and
  `NatArcUGraph` instantiate it over the list models;
  `equiv_uadj_arc` shows `NatUGraph` agrees with `ArcGraph`.
- **Examples and counterexamples** (`src/theory/examples/`). `Examples.v`
  proves facts about small concrete graphs by computation, and a few
  theorems for every lawful representation. `Counterexamples.v` writes
  graphs that are not well formed and shows a law failing on each, so that
  each law's `wf` hypothesis is needed, and that a matrix with a vertex twice
  need not convert to the same graph. It also shows that equivalent graphs
  can list their edges in different orders, and can carry different weights.

### Changed (breaking)

- **The Rocq theory is a repository of its own, rocq-fungi.** fungi is now
  the OCaml library alone: the files extracted from the theory are committed
  here, as before, and building or installing fungi no longer needs Rocq,
  rocq-stdlib or QuickChick. rocq-fungi has the theory (`src/theory`), the
  extraction (`src/extract`), the QuickChick properties (`test/rocq`), the
  proof audit and the other tools that read the theory, and the diagrams of
  the proofs; it has fungi checked out as a submodule, writes the extracted
  files into it with the rules that were in the dune files of `src/applic`
  (now `fungi.inc` there), and builds and tests the library with them. The
  generated files say so in their opening comment, and the docs name the
  Rocq files as `rocq-fungi/src/theory/...`. The theory is installed by the
  rocq-fungi package, no longer by fungi.

- **The flow proofs take one network hypothesis.** `net_ok vs succs wt`
  (Augmenting.v) bundles the four facts about the vertices, successors and
  weights that the sections of Augmenting.v, EdmondsKarp.v and Dinitz.v
  assumed one by one (`Hvs`, `Hsnd`, `Hcl`, `Hwt`, which stay as names for
  its parts). Their lemmas take `Hnet` in place of those four, so callers
  pass one argument: `DZ.dinitz_spec vs succs wt Hnet ...`. `FlowLaws.Hnet`
  and `FlowMatchingLaws.Hnet` prove it of their networks.
- **`finished`**: the termination theorems (`max_flow_total`,
  `dinitz_total`, `edmonds_karp_total`, `ford_fulkerson_total`,
  `ZFlow_ford_fulkerson_total`) now say `finished (dinitz g s t f fuel)`
  instead of `match ... with Stopped _ => False | _ => True end`.
- **`weights_within vs wt`** (Walks.v) names the hypothesis that each
  weighted edge joins two vertices, which Walks.v, Dijkstra.v,
  BellmanFord.v, Floyd.v and Johnson.v each spelled out.
- **The extraction rules are half as long.** `extract_docs -pair` writes an
  extracted module's `.ml` and `.mli` in one call, with the opening comment
  from `-from`, so each of the 20 rules that copy them into the library is
  one `run` instead of two `with-stdout-to` blocks with their own headers.
  The library no longer lists its modules (it takes every module under
  `src/applic`), and `sigs/dune` reads every extracted interface by a glob.
  The generated files differ only in their opening comments, and `sigs.ml`
  in the order of its signatures.
- **The legacy modules are a library of their own, `fungi.legacy`.** `Graph`,
  `Heap`, `Treeset`, `Unionfind` and `Axiom`, which are not verified, moved
  from `src/applic/legacy` to `src/legacy`, and from `Fungi` to
  `Fungi_legacy`: add `fungi.legacy` to the `libraries` and
  `open Fungi_legacy`. Each raises the alert `legacy` where it is used, with
  the verified module to use instead (`Ordgraph` and the algorithms,
  `Fibheap`, `Disjoint`, `Set`); `-alert -legacy` silences it. Nothing in
  `fungi` depends on them. The README now starts with the verified graph.
- **Package metadata.** `fungi.opam` is generated from `dune-project`
  (`generate_opam_files true`), which now has the authors, homepage, source
  and the tags. The synopsis and description say what the library is: graph
  algorithms proved correct in Rocq. The library compiles with OCaml 4.14, so
  the bound is now `ocaml >= 4.14` (it was `>= 5.0.0`).
- The tests in `test/graph`, `test/structures` and `test/bench` are each
  built from one `tests` stanza (with `serde_tests` apart, for its ppx),
  instead of one stanza per test.
- **The extracted modules share their signatures through `Sigs`.**
  Extraction gives each file its own copy of every signature it uses, as Rocq
  maps functions and types to OCaml, but not signatures. `SetSig`, `MapSig`,
  `EqSig`, `ViewSig`, `DirectedSig`, `UndirectedSig` and `VecSig` are now
  written once, in the generated `Sigs` (`src/applic/sigs/`), with the doc
  comments of the Rocq sources, and each extracted module names them, as in
  `module type SetSig = Sigs.SetSig`. `extract_docs -collect` gathers those at
  the top of two or more of the files, and `-shared` replaces each copy after
  checking that it is the same; a signature whose copies differ, such as
  `MatSig`, stays in each file. `Adjgraph.SetSig` and the others still work,
  and are equal to `Sigs.SetSig`. Signatures hold no code, so nothing that
  runs changes. This removes about 1,000 lines from the generated files.
  Extraction also no longer writes a module `Nat` for `Nat.ltb`, or a
  `let rec add = (+)` of its own: `Clique.v` uses `Init.Nat.ltb`, which
  `Extract.v` maps to `(<)`, and `Init.Nat.add` is now mapped to `(+)`.
  `View.Vmap (G)` gives maps from the vertices of `G`, next to
  `View.Vertices (G)`.
  Modules are shared the same way: `extract_docs -alias OWNER` makes each
  module at the top of a generated file whose extracted text is the same as
  OWNER's `module X = OWNER.X`, and each such variant type
  `type 'a t = 'a OWNER.t = ...`. `Maxflow.Lifo`, `Maxflow.Search` and
  `Maxflow.step` are now those of `Traversal`, and `Allpairs.Dijkstra` and
  `Allpairs.BellmanFord` those of `Singlesource`, which removes about 800
  more lines; the code that runs is the same extraction of the same Rocq
  module. (`Layers.visit` and `expand` are named `discover` and `explore`,
  so that extraction no longer renames the locals of `Maxflow.Search`.)

- **The traversal context no longer exposes adjacency records.** `ctx.vtx`
  was removed and `ctx.prev` is now the previous vertex (`elt option`)
  instead of `(elt * adj) option`; the same applies to the queue/stack state
  passed to `bfs` / `dfs` callbacks. Look a vertex's data up with
  `vertexof` when needed.
- The algorithm module signatures (`SccImpl`, `ClusterImpl`, `PathImpl`, ...)
  are now generic in the graph type: `PathImpl` is split into `PathBase` and
  `PathCompute`, and `FlowImpl`, `MatchingImpl`, `SpanImpl` and `AlgoImpl`
  were added. The modules of `MakeGraph` keep their previous types.

### Fixed

- **`dune build` no longer runs Graphviz or LaTeX.** With no `dune` file at
  the root, the root's default alias was every target of the tree, so the
  empty default aliases of `docs` and `docs/assets` did nothing: every build
  drew the `@views` SVGs and compiled the `@diagrams` PDFs. A root `dune` now
  makes the default the default alias of each top-level directory (plus
  `fungi.opam` and `@install`); a new top-level directory goes in its list.
- **`Graph.Flow` (legacy): Edmonds-Karp and Ford-Fulkerson.** Edmonds-Karp
  took as bottleneck the least residual capacity of every vertex its search
  dequeued, not of the path: on `s -> a` (1), `s -> b` (1000), `b -> t`
  (1000), it took 1001 rounds instead of one, depending on how the vertices
  were numbered; it now walks back from the sink along the parents.
  Ford-Fulkerson never counted its rounds, so `maxit` did nothing, and
  looped forever when the source was the sink; both now count, and give a
  value of zero for that. A starting flow given one way only could not be
  sent back, as the other way was missing: `initcap` now fills it in, as
  the negation, and checks the flow (opposite each way, within the
  capacities, kept), raising `Invalid_argument` if it is not one. Both
  returned how much the flow grew, not its value: they now return the value
  of the whole flow. An edge with no weight raised `Not_found`; it has no
  capacity. Past `maxit`, `Not_found` is still raised, and the table holds
  the flow so far, as the doc comments now say. Found by
  `test/graph/flow_tests.ml`, which checks them against brute force and the
  verified code.
- **`Graph.Matching.Compute.galeshapely` (legacy) takes any preferences.**
  It needed every proposer and acceptor to rate all of the other side, and
  as many of each: otherwise it raised `Not_found`, for a missing weight, or
  `Empty`, when a proposer had asked every acceptor, or paired a proposer
  with a free acceptor that did not rate it. A proposer now asks only the
  acceptors it rates, an acceptor takes only proposers it rates, and a
  proposer that has asked them all stays single. A proposer that an acceptor
  let go asked again from the top of its list; it now goes on from where it
  was. It looked at every acceptor for each proposer, so took 1.7 s on 10000
  proposers that rate ten acceptors each; it now looks at its edges, and
  takes 50 ms. It no longer sets the global `Heap.churn_threshold`. Found by
  `test/graph/matching_tests.ml`, which checks it against the verified code.
- **`Graph.Scc.kosaraju` (legacy) finds the strongly connected
  components.** Its first search lost the vertices it had put on its stack
  when it came back from a vertex, and its second took the vertices that
  reach each one only while they stood together on that stack: with the
  edges `0 -> 1`, `1 -> 0` and `0 -> 2`, it gave `{0}` and `{1, 2}`. It is
  now the usual two searches, one over the graph and one over its reverse,
  and gives each vertex the number of its component, from 1, as `tarjan`
  does. `Graph.Scc.tarjan` gave the right components, but found each vertex
  with a scan of all those found, so took 9.5 s on a graph of 10000
  vertices; it now looks it up in the set (`TSet.find_opt`, added), and
  takes 43 ms. Found by `test/graph/scc_tests.ml`, which checks both
  against the verified code, and by the `scc/` benchmarks.
- **The shortest paths of `Graph.Path` (legacy) agree with the verified
  `Shortest` and `Shortest.All`, on every pair of vertices.**
  - `dijkstra` gave a walk of infinite distances to a vertex it could not
    reach. It now gives `[]`. It found the nearest vertex by a scan of every
    vertex, so took time `O(n m)`; its queue is now a balanced set.
  - `astar` added the guess of the distance left twice, so could prefer a
    dearer walk. It now orders by the distance from the start plus the guess,
    and gives the distances from the start. A vertex that comes nearer is
    looked at again, so a guess need not be consistent, only never too much.
  - `bellmanford` raised `Failure "cycle in resolution"` both for a vertex it
    could not reach and for a closed walk of negative cost. Now it gives
    `[]` for the first. For the second it gives `[]` with the edges of such
    a walk, where it used to give the edges that still relaxed. It stops at
    the first sweep that changes nothing.
  - `floydwarshall` put a vertex at infinity from itself, or at the cost of
    a walk back to it. Now it puts it at zero, unless a loop weighs less.
    With `~negcycles:true` it marked only some of the pairs a closed walk of
    negative cost spoils, and `floydwresolve` then raised `Not_found`. Now
    it marks every pair whose walk can go round one, and `floydwresolve`
    gives `None` for those and for a vertex it can't reach.
  - `johnsons` replaced a vertex of the graph that had the name of its
    temporary vertex, and left that vertex in the graph it gave. Now it
    raises `Invalid_argument` for such a name, leaves the vertex out, and
    raises `Failure` for a closed walk of negative cost.

  Found by `test/graph/shortest_tests.ml`, which checks each of them
  against the verified code.
- **`Graph.Path.hierholzer`, `Graph.direulpath` and `Graph.undeulpath`
  (legacy) find an Eulerian trail when there is one, and only then.**
  `hierholzer` did not check that every edge was taken, so on two separate
  cycles it gave one of them. When no vertex was unbalanced, `direulpath`
  and `undeulpath` started at the first vertex, even with no edges.
  `undeulpath` counted each neighbour twice in a graph stored both ways, so
  found every degree even, and of two odd vertices it kept only one; it now
  counts each neighbour once, whichever way the edge is stored. The walk
  marked an undirected edge as taken one way only, so took it twice. It is
  now Hierholzer's algorithm with a stack, not recursion. It takes
  `~undirected:true` for an undirected graph, which `~endpoints:undeulpath`
  also implies, and gives `Some []` for a graph with no edges. Found by
  `test/graph/euler_tests.ml`, which now checks it against every walk.
- **`Graph.Span.prim` (legacy) visits each vertex once.** It used to visit a
  vertex again each time it took out of its heap an edge to a visited one,
  pushing that vertex's edges again: on graphs with many cycles its heap
  grew without bound (a random graph of 18 vertices and about 90 edges did
  not finish). It also took a loop at the start vertex into the tree, as the
  start was not yet marked as visited. It now marks a vertex as visited when
  it reaches it, and drops edges to visited vertices without visiting them
  again. Found by `test/graph/span_tests.ml`, which compares it with the
  verified `Span`.

## [0.2.0] - 2026-07-24

### Changed (breaking)

- **Edge weights are now persistent.** Each vertex's edge weights moved from a
  mutable `Hashtbl` to a persistent map, so deriving a graph no longer mutates
  any earlier version. `Graph.Weights` is now `Map.S` instead of `Hashtbl.S`,
  and `Vertex.update` / `Vertex.ensure` now return the updated `weights` instead
  of `unit`.
- **`TreeSet` re-implemented on top of `Stdlib.Set`.** The hand-rolled
  (unbalanced) BST was replaced by an adapter over `Set.Make`, giving
  balanced-tree performance. The `TSet` interface is unchanged so all call sites
  keep working; compare-equal inserts still replace the existing element (as the
  old `TreeSet` did), which several algorithms rely on.

### Added

- `Serialize.to_dot_string` and `Serialize.to_dot_channel` for rendering a graph
  to a single dot string or straight to an `out_channel`, alongside the existing
  lazy-sequence `to_dot`.
- A test suite covering `TreeSet`, `Heap`, `UnionFind`, core `Graph`, the graph
  algorithms (SCC, clustering, flow, path, matching, spanning trees) and dot
  serialization.

### Fixed

- **`add_weight` no longer accumulates duplicate bindings** — re-adding an edge
  now replaces its weight instead of stacking entries.
- **`MakeDisjointSet.create`** raises a clear `Invalid_argument` when the element
  sequence is longer than the declared size, instead of a later out-of-bounds
  crash. The unused `ResolvTbl` module was removed.
- **`TreeSet` no longer shadows `Stdlib.Not_found`**, so partial operations raise
  the standard exception callers can catch.
- **`Heap` consolidation table is now per-call**, removing a functor-global
  mutable table that could be clobbered by concurrent consolidations.
- **`toposort`** now returns a valid topological (happens-before) order; it
  previously emitted discovery order, which could place a successor before its
  predecessor.
- **`astar`** no longer raises `"value not in heap"`; path entries are keyed
  consistently and the heap is pre-seeded, matching dijkstra's behaviour.
- **`galeshapely`** now produces a stable matching; the acceptor preference
  comparison was inverted, yielding blocking pairs. A leftover debug print was
  also removed.

### Serialization (dot)

- Node ids, labels and attribute values are now quoted and escaped, so arbitrary
  element/weight strings (spaces, quotes, dashes, keywords) produce valid dot.
- Reciprocal-edge de-duplication is applied only to undirected graphs; directed
  graphs keep genuine mutual edges (`A -> B` and `B -> A`).
- Attribute quoting is consistent across global, node and edge attributes, and
  attribute keys are emitted in sorted order for reproducible output.
- The lazy `to_dot` sequence is now re-forceable (no leaked mutable state), and
  empty attribute brackets / redundant node declarations are avoided.

## [0.1.4]

- Baseline release prior to this changelog.

[0.2.0]: https://github.com/kituyiharry/libset/releases/tag/0.2.0
[0.1.4]: https://github.com/kituyiharry/libset/releases/tag/0.1.4
