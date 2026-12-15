# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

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
- **`Ngraph`**, the spec-aligned successor of `Graph`. It provides `View`,
  `Access` and `Derive`, and `Ngraph.Make` gives an adjacency-set graph
  with only the operations the Rocq spec describes: `vertices`, `succs`,
  `preds`, `weight`, `wedges`, `all_weighted`, `has_vertex`, `has_edge`,
  `edges`, `empty`, `add_vertex`, `add_edge`, `add_weight`, `equal`, `wf`,
  `equiv` / `wequiv` and `Equiv`. All of them are total, and the graph type
  is abstract. `add_vertex` keeps existing edges, and `add_edge` ignores
  missing endpoints. Property tests check the spec's laws, and the
  QuickChick differential tests (edges, and weighted edges) run against
  `Ngraph`.
- **`Ngraph` is verified code.** Its representation and the spec's operations
  are extracted from a Rocq model, `src/theory/model/AdjGraph.v`. The model
  is a functor over specified `Key`, `SetSig` and `MapSig` interfaces, and
  it proves `GraphLaws`, `PredLaws`, `WeightedLaws`, `GraphBuildLaws` and
  `WeightedBuildLaws` for any implementation of them. `Ngraph` applies it to
  `TreeSet` and OCaml's `Map`, which are the trusted base. `ListImpl.v`
  implements the interfaces with lists, so they are consistent: the
  resulting instances depend on no axioms. `Ngraph.wf` is now the model's
  decision procedure for its invariant (`invb_spec`). The `fungi` library
  now links `fungi.extracted`, so building it needs Rocq.
- Spec (`Graph.v`): `WeightedBuild` / `WeightedBuildLaws` (`gb_weight`, the
  counterpart of `add_weight`, plus the laws for how `gb_vertex` and
  `gb_edge` treat weights), `all_weighted`, `wedges` with `in_wedges`,
  `weight_gb_empty`, and `wequiv` (equivalence including weights) with
  `refl` / `sym` / `trans`.

### Changed (breaking)

- **The traversal context no longer exposes adjacency records.** `ctx.vtx`
  was removed and `ctx.prev` is now the previous vertex (`elt option`)
  instead of `(elt * adj) option`; the same applies to the queue/stack state
  passed to `bfs` / `dfs` callbacks. Look a vertex's data up with
  `vertexof` when needed.
- The algorithm module signatures (`SccImpl`, `ClusterImpl`, `PathImpl`, ...)
  are now generic in the graph type: `PathImpl` is split into `PathBase` and
  `PathCompute`, and `FlowImpl`, `MatchingImpl`, `SpanImpl` and `AlgoImpl`
  were added. The modules of `MakeGraph` keep their previous types.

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
