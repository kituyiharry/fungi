## Fungi (Fun-ctional G-raph Implementation)

Persistent graphs and their algorithms, in OCaml, extracted from a Rocq model
in which each is proved correct: traversals, cycles, topological sorting,
maximal cliques, Eulerian trails, strongly connected components, minimum
spanning trees, shortest paths, matchings and maximum flows, with the
Fibonacci heap and the union-find they use. The OCaml library, `fungi`, is in
`src/applic`; `docs/architecture.md` says where each part lives. The Rocq
theory is a repository of its own, rocq-fungi: its `src/theory/Summary.v`
states what each algorithm is proved to do, in one place. Paths such as
`rocq-fungi/src/theory/...` below are in that repository.

The extracted files are committed here, so building and using fungi needs only
OCaml: no Rocq. They are written by rocq-fungi, which builds this library with
them and runs its tests; to change one, change the Rocq model there (see
[Where the theory lives](#where-the-theory-lives)).

> Authors note: AI (claude specifically) was used to generate unit and some 
> property tests in the test directory. The library originally itself is 90% 
> organic human development. :-)

### Usage

Add `fungi` to the `libraries` of your dune stanza. `String_graph` and
`Int_graph` are graphs with every algorithm already applied:

```ocaml
    open Fungi;;

    let g = String_graph.(empty |> add_vertex "A" |> add_vertex "B" |> add_vertex "C"
                          |> add_weight 2. "A" "B" |> add_weight 3. "B" "C" |> add_weight 7. "A" "C");;

    let t = Result.get_ok (String_graph.Shortest.dijkstra g "A");;
    String_graph.Shortest.path t "C";;          (* Some ["A"; "B"; "C"] *)
    String_graph.Scc.count (String_graph.Scc.tarjan g);;   (* 3 *)
```

`Ready.Directed (V) (W)` makes one for any vertices `V` and weights `W`, and
`Ready.Undirected` an undirected one. Underneath, a graph is a functor over
an order on its vertices, and each algorithm a functor over a graph (and its
weights, when it needs them), which you can apply yourself:

```ocaml
    open Fungi;;

    module Net = Ordgraph.Make_ord(String);;

    let g = Net.(empty |> add_vertex "A" |> add_vertex "B" |> add_vertex "C"
                 |> add_weight 2. "A" "B" |> add_weight 3. "B" "C" |> add_weight 7. "A" "C");;

    module Paths = Shortest.Make(Net)(Float);;

    let t = Result.get_ok (Paths.dijkstra g "A");;
    Paths.path t "C";;          (* Some ["A"; "B"; "C"] *)
    Paths.distance t "C";;      (* Some 5. *)
```

The weights are any module with `zero`, `add` and `compare` (and `sub`, for
the flows): `Int`, `Float`, or Zarith's `Z` and `Q`, as they are. `Weight`
has the signatures. The sections below show each part. The older `Graph`
module, which is not verified, is now in its own library, `fungi.legacy`: see
[the legacy graph](#the-legacy-graph-fungilegacy).


### The verified graph

`Ordgraph.Make_ord` is an adjacency-set graph extracted from a Rocq model
(`rocq-fungi/src/theory/model/AdjGraph.v`) whose operations are proved correct.
It needs only an order on the vertices:

```ocaml
    module Net = Ordgraph.Make_ord(String);;

    let g = Net.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B");;
    Net.succs_of g "A";;   (* ["B"] *)
    Net.weight_of g "A" "B";;    (* Some 2. *)
```

The proofs assume that `compare` is a total order that returns `0` only for
equal vertices. `Adjgraph.Make` is the same graph over a set and a map of your
own, which must then use the same order. It also shows how the graph is
stored, so it is possible to break one; `Ordgraph` hides that.

For an undirected graph, use `Ordgraph.Make_undirected`:

```ocaml
    module Roads = Ordgraph.Make_undirected(String);;

    let r = Roads.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B");;
    Roads.weight_of r "B" "A";;    (* Some 2. *)
    Roads.neighbours_of r "B";;    (* ["A"] *)
    Roads.edges_of r;;             (* [("A", "B")], once *)
```

It is `Ugraph.MakeOrd`, which makes an undirected graph from any of the
verified directed ones and an order on the vertices, used to list each edge
once, from its smaller end. `Ugraph.Make` needs no order, but lists the edges
more slowly. `Roads.to_directed r` gives the directed graph, with both arcs of
each edge, to run the algorithms on.

`Convert.Make` converts between this graph and `Arcgraph`, the arc-list one. The
conversions are proved to keep the vertices, edges and weights, and to commute
with every operation:

```ocaml
    module Arcs = Arcgraph.Make(String);;
    module Conv = Convert.Make(Net)(Arcs);;

    let arcs = Conv.adj_to_arc g;;
    Arcs.weight_of arcs "A" "B";;                        (* Some 2. *)
    Net.weight_of (Conv.arc_to_adj arcs) "A" "B";;       (* Some 2. *)
```

`Convert.Make_matrix` converts either graph to a `Matrix` and back, for
algorithms that work by index, such as Floyd–Warshall:

```ocaml
    module Conv_matrix = Convert.Make_matrix(Net);;

    let m = Conv_matrix.to_matrix g;;
    Matrix.vertices_of m;;    (* ["A"; "B"]: indexes 0 and 1 *)
    Matrix.get m 0 1;;        (* Edge (Some 2.) *)
```

For an undirected graph, `Convert.Make_matrix_undirected` does the same. Its
matrix is symmetric, and `of_matrix` gives `None` for one that isn't:

```ocaml
    module Roads = Ordgraph.Make_undirected(String);;
    module Conv_roads = Convert.Make_matrix_undirected(Roads);;

    let r = Roads.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B");;
    let mr = Conv_roads.to_matrix r;;
    Matrix.get mr 1 0;;                    (* Edge (Some 2.), as at 0 1 *)
    Conv_roads.of_matrix Float.equal mr;;  (* Some graph *)
    Conv_roads.of_matrix Float.equal m;;   (* None: m has A -> B only *)
```

`Acyclic` tells whether a graph has a cycle, and finds one. The search is
extracted from Rocq, with proofs that what it finds is a cycle, and that there is
none if it finds nothing. It takes directed and undirected graphs. In an
undirected one, going along an edge and back is not a cycle:

```ocaml
    module Net_cycle = Acyclic.Make(Net);;

    Net_cycle.is_acyclic g;;                           (* true *)
    Net_cycle.find_cycle (Net.add_edge "B" "A" g);;    (* Some ["A"; "B"] *)

    module Roads_cycle = Acyclic.Make(Roads);;

    Roads_cycle.is_acyclic r;;                         (* true: one edge *)
```

It reads a graph only through `View.S`: an order on the vertices, whether the
graph is directed, its vertices, and the successors of each. `Ordgraph` graphs
have this already. `View.Of_directed` and `View.Of_undirected` give it to the
other verified graphs, from an order on the vertices; any other graph can
implement `View.S` itself:

```ocaml
    module Arc_cycle = Acyclic.Make(View.Of_directed(Arcs)(String));;

    Arc_cycle.is_acyclic arcs;;                        (* true *)
```

`Toposort` sorts a graph topologically: its vertices in an order where every
edge goes forward. It is extracted from Rocq, with proofs that what it sorts is
such an order, and that a graph it can't sort has a cycle, which it gives
instead. So a graph is a DAG exactly when it has an order:

```ocaml
    module Net_sort = Toposort.Make(Net);;

    Net_sort.sort g;;                                  (* Ok ["A"; "B"] *)
    Net_sort.sort (Net.add_edge "B" "A" g);;           (* Error ["A"; "B"]: a cycle *)
```

On a graph with no cycle, the order is the one `Graph.toposort` gives. The sort
follows the arcs of the view, so an undirected graph with an edge has no order.

`Clique` lists the maximal cliques of a graph: the groups of vertices that are
all adjacent to each other, and that no other vertex is adjacent to all of. Two
vertices are adjacent when each has an edge to the other, as in an undirected
graph. It is the Bron–Kerbosch algorithm, extracted from Rocq, with a proof that
it lists each maximal clique once. `cliques_pivot` adds Tomita's pivot, which
skips most of the search on dense graphs, and the same proof covers it:

```ocaml
    module Net_cliques = Clique.Make(Net);;

    Net_cliques.cliques g;;                            (* [["B"]; ["A"]] *)
    Net_cliques.cliques (Net.add_edge "B" "A" g);;     (* [["B"; "A"]] *)
```

They find the same cliques as `Graph.Cluster.bronkerbosch` and
`bronkerbosch2`.

`Euler` finds an Eulerian trail, which goes along every edge once, or a
circuit, which ends where it starts, in a directed graph or an undirected one.
It is Hierholzer's algorithm, extracted from Rocq, with a proof that what it
finds is a trail, and that if it finds none, there is none:

```ocaml
    module Net_walk = Euler.Make(Net);;

    Net_walk.trail g;;                                 (* Some ["A"; "B"] *)
    Net_walk.circuit g;;                               (* None *)
    Net_walk.circuit (Net.add_edge "B" "A" g);;        (* Some ["A"; "B"; "A"] *)
```

`Graph.Path.hierholzer` used to be wrong on some directed graphs, and on most
undirected ones. It is fixed now (pass `~undirected:true` for an undirected
graph), and `euler.mli` says what it got wrong.

`Shortest` finds the shortest walks from a vertex to every other, by
Dijkstra's algorithm, with the verified `Fibheap`, or by Bellman-Ford, which
takes weights below zero. Both are extracted from Rocq, with a proof that each
path is a shortest walk, that every vertex reached has one, and that each
fails exactly when it must: Dijkstra's on an edge below zero, Bellman-Ford on
a closed walk of negative cost, which it gives:

```ocaml
    module Net_paths = Shortest.Make(Net)(Float);;

    let t = Result.get_ok (Net_paths.dijkstra g "A");;
    Net_paths.path t "B";;                             (* Some ["A"; "B"] *)
    Net_paths.distance t "B";;                         (* Some 2. *)
    Net_paths.bellman_ford (Net.add_weight (-3.) "B" "A" g) "A";;
                                         (* Error (Negative_cycle ["A"; "B"; "A"]) *)
```

`Shortest.All` finds them between every two vertices, by Floyd-Warshall or
by Johnson's algorithm, which runs Bellman-Ford once and then Dijkstra's
from every vertex. Both give the same table, one tree for each start, read
the same way:

```ocaml
    module Net_all = Shortest.All.Make(Net)(Float);;

    let tb = Result.get_ok (Net_all.johnson g);;
    Net_all.path tb "A" "B";;                          (* Some ["A"; "B"] *)
    Net_all.distance tb "B" "A";;                      (* None *)
```

`Shortest.Algebra` is one algorithm for the path problems that differ only in
how weights combine, over a semiring you choose: whether a vertex can be
reached, the length of a shortest walk, how many walks there are, or the width
of the widest one. It is extracted from Rocq, with a proof that it adds up the
weights of the walks, and that over booleans this is reachability, over
`min` and `+` the shortest walk, and over `+` and `*` the number of walks:

```ocaml
    module Alg = Shortest.Algebra;;
    module Reach = Alg.Make(Net)(Alg.Boolean);;
    module Widest = Alg.Make(Net)(Alg.Bottleneck(Float));;

    Reach.get (Reach.closure (fun _ -> true) g "A") "B";;      (* true *)
    let width = Option.fold ~none:Alg.Bottom ~some:(fun w -> Alg.Value w);;
    Widest.get (Widest.closure width g "A") "B";;              (* Alg.Value 2. *)
```

The legacy `Graph.Path` (`dijkstra`, `astar`, `bellmanford`, `floydwarshall`,
`johnsons`) is not proved, but the tests check it against these on every pair
of vertices.

`Scc` finds the strongly connected components: the groups of vertices that
each reach every other one of the group. Tarjan's algorithm and Kosaraju's
are both extracted from Rocq, with a proof that two vertices are in one
component exactly when each reaches the other, and that the components come
in a topological order, so every edge goes from one to the same or a later
one. Each component has a number, its place in that order:

```ocaml
    module Net_scc = Scc.Make(Net);;

    let t = Net_scc.tarjan g;;
    Net_scc.components t;;                             (* [["A"]; ["B"]] *)
    Net_scc.condensation t;;                           (* [(0, 1)] *)
    Net_scc.count (Net_scc.kosaraju (Net.add_edge "B" "A" g));;   (* 1 *)
```

`Serde` draws them as clusters (see below). The legacy `Graph.Scc.kosaraju`
used to split components wrongly; it is fixed, and the tests check both
legacy functions against these.

`Matching` has matchings: pairs along edges, no vertex in two. Hall's theorem
is proved in Rocq: a matching gives each vertex of a list a partner of its own
exactly when any `k` of them have at least `k` successors between them.
`Matching.Bipartite` finds that matching by augmenting paths, or else the
vertices that have too few successors, which show that there is none:

```ocaml
    module Net_match = Matching.Bipartite(Net);;

    Net_match.saturate g ["A"];;          (* Ok [("A", "B")] *)
    Net_match.saturate g ["A"; "B"];;     (* Error {group = ["B"]; successors = []} *)
    Net_match.hall g ["A"; "B"];;         (* false *)
    Net_match.maximum g ["A"; "B"];;      (* [("A", "B")] *)
```

`maximum` gives a matching with as many pairs as any, saturating or not, by
a maximum flow (see `Flow` below), with a proof that none has more.

`Matching.Stable` finds a stable matching of proposers with acceptors, by the
Gale-Shapley algorithm, each liking the others as much as the weights of its
edges to them: no proposer and acceptor would both rather be together than
with whom they have. It is proved stable, and, when no vertex gives two
others the same weight, the best one for the proposers:

```ocaml
    module Net_stable = Matching.Stable(Net)(Float);;

    let d = Net.(g |> add_vertex "C" |> add_weight 1. "B" "A"
                 |> add_weight 3. "C" "B" |> add_weight 2. "B" "C");;
    Net_stable.stable d ~proposers:["A"; "C"] ~acceptors:["B"];;   (* [("C", "B")] *)
```

The legacy `Graph.Matching.Compute.galeshapely` used to need every proposer
and acceptor to rate all of the other side, and as many of each; it is
fixed, and the tests check it, and the legacy `Graph.Matching.hall`, against
these.

`Flow` finds a maximum flow from a source to a sink, the weights of the edges
being their capacities, and a minimum cut: the vertices on the side of the
source, from which the edges out are full. Edmonds-Karp and Ford-Fulkerson
are both extracted from Rocq, one augmenting path at a time, found by a
breadth-first or a depth-first search of the residual graph, with a proof that
the flow is one, and worth as much as the cut, so that neither can be
improved; that Edmonds-Karp, taking shortest paths, needs at most
`V * (2E + 1)` of them; and that Ford-Fulkerson, with integer capacities,
ends within the capacity out of the source, plus one. Dinitz's algorithm, also extracted and proved, takes
all the shortest paths in phases, at most `V` of them; it is the one to use,
much faster on networks like those of matchings, and on capacities that
differ widely, such as amounts of money. For large amounts, Zarith's `Z` is a
weight as it is, exact where `Int` would wrap, and `Q` gives exact fractions.
All can start from a flow, such as the one in a network now:

```ocaml
    module Net_flow = Flow.Make(Net)(Int);;

    let n = Net.(empty |> add_vertex "S" |> add_vertex "T"
                 |> add_weight 3 "S" "T" |> add_vertex "M"
                 |> add_weight 2 "S" "M" |> add_weight 1 "M" "T");;
    match Net_flow.dinitz n ~source:"S" ~sink:"T" with
    | Ok r -> (r.Net_flow.value, r.Net_flow.cut)     (* (4, ["S"; "M"]) *)
    | Error _ -> (0, []);;
```

`rocq-fungi/src/theory/algo/flow/HallFlow.v` proves that a matching problem is a
flow problem: Hall's condition holds exactly when a maximum flow of the unit
network is worth one per vertex to match, and `FlowMatching.v` reads a
maximum matching off a maximum flow: that is `Matching.Bipartite.maximum`.
The legacy `Graph.Flow` used to take
too many rounds, ignore `maxit`, lose a given flow and return the increase
instead of the value; it is fixed, and the tests check it against these.

`Traverse` visits what can be reached from some vertices, breadth-first
(`Traverse.Bfs`) or depth-first (`Traverse.Dfs`). Both are one traversal,
extracted from Rocq, over a frontier that holds what is still to visit: a queue
makes it breadth-first, and a stack depth-first. `Traverse.Make` takes any
frontier, such as OCaml's own `Queue` and `Stack`, or one of your own:

```ocaml
    module Net_bfs = Traverse.Bfs(Net);;
    module Net_dfs = Traverse.Make(Traverse.Stack)(Net);;

    Net_bfs.order g ["A"];;                            (* ["A"; "B"] *)
    Net_dfs.visits g ["B"];;                           (* [(None, "B")] *)
    Net_bfs.fold (fun _ _ n -> n + 1) g (Net.vertices_of g) 0;;   (* 2 *)
```

`Laplacian` takes the Laplacian of the `Matrix` of a graph: its degrees on the
diagonal, minus its adjacency matrix. It works for any numbers with `zero`,
`one`, `add` and `sub`, such as `Int` and `Float`; an edge with no
weight counts as one. For an undirected graph it is symmetric:

```ocaml
    module L = Laplacian.Make(Float);;

    L.laplacian (Conv_matrix.to_matrix g);;            (* [| [| 2.; -2. |]; [| 0.; 0. |] |] *)
```

It is proved that each row sums to zero, that the Laplacian of an undirected
graph is symmetric with columns that sum to zero too, and that each entry is
that of the graph itself, whichever representation the matrix was made from.

`Serde` writes a graph out and reads it back, in DOT for Graphviz or in a
format of your own. A label says how to write a vertex or a weight as text and
read it back: `Serde` has them for `int`, `float`, `string`, `bool` and
`unit`, `Serde.Of_string` makes one from `to_string` and `of_string`, and the
optional library `fungi.sexp` makes one for any type with
`[@@deriving sexp]`. In Rocq, `GraphSerde.FiniteLabel` does the same for a
type with finitely many values, from a printer such as QuickChick's
`QCDerive Show` (see `rocq-fungi/test/rocq/theory/SerdeLabels.v`):

```ocaml
    module Net_io = Serde.Make(Serde.String)(Serde.Float)(Net);;

    print_string (Net_io.to_dot ~name:"net" g);;
    (* digraph "net" {
         "A";
         "B";
         "A" -> "B" ["label"="2"];
       } *)
    Net_io.of_dot {|digraph { A -> B [label=2.5]; B -> C }|};;   (* Ok: A, B and C *)
    Net_io.of_dot "graph { A -> B }";;
    (* Error: line 1, column 11: '->' in an undirected graph: write '--' *)
```

The weight of an edge is its `label`, which Graphviz shows. `to_dot` takes
attributes for the graph, its vertices and its edges, for Graphviz to draw
with, and `of_dot` reads the DOT that people and Graphviz write: chains,
subgraphs, defaults, comments. It is proved that reading what was written
gives the same graph, and the DOT text is tested to read back what it writes.
`~clusters` puts vertices in subgraphs, which Graphviz draws as boxes, such
as the components of `Scc`: `Net_io.to_dot g ~clusters:(Net_scc.component t)`.
Reading what was written with clusters gives the same graph, too.

`Fibheap` is a Fibonacci heap, proved in Rocq against the model of a priority
queue (`rocq-fungi/src/theory/model/FibHeap.v`,
`rocq-fungi/src/theory/spec/FibHeap.v`,
`rocq-fungi/src/theory/support/FibHeap.v`): what goes in comes out least first,
and `decrease` replaces an element by one of a higher priority. Its elements
have a priority order `leb` and an equality `equal`, so that two different
elements may have the same priority, as two vertices at the same distance do:

```ocaml
    module Dist = Fibheap.Make (struct
      type t = string * int
      let leb (_, d) (_, e) = d <= e
      let equal = ( = )
    end);;

    let h = Dist.of_list [("A", 0); ("B", 9); ("C", 5)];;
    Dist.find_min h;;                                   (* Some ("A", 0) *)
    Option.map Dist.to_sorted (Dist.decrease ("B", 9) ("B", 4) h);;
    (* Some [("A", 0); ("B", 4); ("C", 5)] *)
```

`Binheap` is a binary heap in an array, for the same elements: the usual
priority queue, imperative, faster than `Fibheap` for most work, and not
verified (it is tested against a sorted list instead). `Binheap.Make` takes
the same element module as `Fibheap.Make`; `insert`, `delete_min` and
`decrease` change the heap in place.

`Disjoint` is a union-find, proved in Rocq against the model of a partition
(`rocq-fungi/src/theory/model/UnionFind.v`,
`rocq-fungi/src/theory/spec/UnionFind.v`,
`rocq-fungi/src/theory/support/UnionFind.v`): `union` joins two classes, and
`same` and `find` answer as the partition does. It is persistent, with union by
rank and path compression: it takes a map from the elements to their indexes,
such as OCaml's, and persistent arrays for the nodes, `Parray` (handwritten, and
tested rather than verified), whose reads and writes take constant time on the
newest version. `union` of two elements already together gives back the same
union-find:

```ocaml
    module Uf = Disjoint.Make (String) (Map.Make (String)) (Parray);;

    let u = List.fold_left (fun u x -> Uf.add x u) Uf.empty ["a"; "b"; "c"; "d"];;
    let u = Uf.union "a" "b" (Uf.union "c" "d" u);;
    Uf.same "a" "b" u;;                                 (* true *)
    Uf.count u;;                                        (* 2 *)
```

The types of `Fibheap` and `Disjoint` are abstract: a heap or a union-find
can only be built with their operations, which keep the invariant that the
proofs assume (heap order; links that go up in rank). Each has `invb`, which
checks that invariant, for tests, and `Disjoint` has `depth`, the number of
links from an element to its representative.

`Span` finds minimum spanning trees, by Kruskal's and Prim's algorithms,
extracted from Rocq (`rocq-fungi/src/theory/algo/span/`). Kruskal's finds a
minimum spanning forest of any graph, a tree for each part, taking a directed
graph as undirected; Prim's grows a minimum spanning tree from a start vertex,
and needs an undirected graph. Both return the edges they chose, as
`((u, v), w)`. `Span.Make` uses `Disjoint` and `Fibheap` above, and
`Span.Make_with` takes a union-find and a heap of your own:

```ocaml
    module Roads_tree = Span.Make(Roads)(Float);;

    let t = Roads.(r |> add_vertex "C" |> add_weight 1. "B" "C" |> add_weight 5. "A" "C");;
    Roads_tree.kruskal t;;                 (* [(("B", "C"), 1.); (("B", "A"), 2.)] *)
    Roads_tree.prim t "A";;                (* [(("A", "B"), 2.); (("B", "C"), 1.)] *)
    Roads_tree.cost (Roads_tree.kruskal t);;   (* 3. *)
```

It is proved that each result is a minimum spanning forest of the graph's
weighted edges (of the part around the start vertex, for Prim's), from the cut
property, which `rocq-fungi/src/theory/algo/span/Forest.v` proves for any list
of weighted edges. Graphs other than `Ordgraph` get their weights with
`View.With_weights`.

`examples/ordgraph/flights.ml` is a complete program, including how to run the
algorithms above on it. `examples/matrix/distances.ml` finds the fastest way
between every two cities on a `Matrix`, `examples/scc/modules.ml` the
groups of modules of a program that call each other, drawn as clusters, and
`examples/matching/mentors.ml` students matched with mentors, both ways, and
`examples/flow/pipes.ml` water through pipes, and mentors again, as a flow.

### The legacy graph (`fungi.legacy`)

`Fungi_legacy.Graph` is the older graph of this library, an adjacency list with
mutable tables of weights, and its algorithms. It is not verified: the tests
check it against the verified modules above, and several of its algorithms
were wrong until they did. It is kept for code that uses it, in a library of
its own: add `fungi.legacy` to the `libraries` of your dune stanza and
`open Fungi_legacy`. Each of its modules (`Graph`, `Heap`, `Treeset`,
`Unionfind`, `Axiom`) raises the alert `legacy`, which names the verified
module to use instead; `(flags (:standard -alert -legacy))` silences it. Where
this README says "the legacy `Graph`", it means `Fungi_legacy.Graph`.


```ocaml
    open Fungi_legacy;;
    (* create a graph with string nodes and float edges *)
    module SGraph = Graph.MakeGraph(struct 
        type t     = string
        type edge  = float
        let compare= String.compare
    end);;

    (* empty graph *)
    let s  = SGraph.empty;;

    (* add nodes *)
    let s'  = SGraph.add "A" s;;
    let s'' = SGraph.add "B" s';;

    (* add edge without weight *)
    let s'' = SGraph.add_edge "B" "A" s'';;
    (* add directed edges (with weights on them) *)
    let s'' = SGraph.add_weight 2. "A" "B" s'';;
    (* add bidirectional weighted edges (with weights on them) *)
    let s'' = SGraph.add_weight 2. "A" "B" s'';;

    (* Use dijkstra to find the shortest path - we need the AST of our edge type
    to compute paths (i.e Float.sub, Float.min ... etc) *)
    module SPath = SGraph.Path.Compute(Graph.Adapt(Float));;
    let path = SPath.dijkstra "A" "B" s'';;

    (* export graph to dot - build a serializer *)
    module Ser = struct 
        let string_of_elt = Fun.id
        let string_of_wgt = (Float.to_string)
        let elt_of_string = Fun.id
        let wgt_of_string = Float.of_string
    end;;
    module SGSer = SGraph.Serialize (Ser);;

    (* global attributes (applied to the whole graph) *)
    let gt   = SGSer.StyleTbl.create 1;;
    (* per edge style attributes, keyed by "<from>-<to>" *)
    let et   = SGSer.AttrbTbl.create 1;;
    (* per node style attributes, keyed by the node id *)
    let nt   = SGSer.AttrbTbl.create 1;;
    (* add a global attribute ... *)
    SGSer.StyleTbl.add gt "rankdir" "LR";;
    (* ... and a per-node one: colour node "A" green *)
    let na = SGSer.StyleTbl.create 1;;
    SGSer.StyleTbl.add na "color" "green";;
    SGSer.AttrbTbl.add nt "A" na;;

    (* render straight to a dot string - ids/labels/values are quoted+escaped *)
    let dot = SGSer.to_dot_string ~dir:true "toposort" gt nt et s'';;
    print_string dot;;

    (* or write directly to a file/channel *)
    let oc = open_out "graph.dot" in
    SGSer.to_dot_channel ~dir:true "toposort" gt nt et s'' oc;
    close_out oc;;

    (* the lazy sequence form is still available and is safely re-forceable *)
    let z = SGSer.to_dot ~dir:true "toposort" gt nt et s'';;
    z |> Seq.concat |> Seq.iter (fun s -> print_string (s ())) ;;

```

#### Other representations

The algorithms read a graph through a small `View`: a fold over the vertices,
folds over a vertex's successors and predecessors, and an edge weight lookup.
This mirrors `GraphOps` in the Rocq spec (`rocq-fungi/src/theory/spec/Graph.v`).
Any structure that provides it, such as a matrix or a map to lists, gets every
algorithm:

```ocaml
    module IGraph = Graph.MakeGraph(struct
        type t     = int
        type edge  = float
        let compare= Int.compare
    end);;

    (* m.(u).(v) = Some w: an edge u -> v with weight w *)
    module Matrix = struct
        type t = float option array array
        let fold_range f n acc =
            let r = ref acc in for i = 0 to n - 1 do r := f i !r done; !r
        let fold_vertices f m acc = fold_range f (Array.length m) acc
        let fold_succs f u m acc =
            fold_range (fun v a -> if Option.is_some m.(u).(v) then f v a else a) (Array.length m) acc
        let fold_preds f v m acc =
            fold_range (fun u a -> if Option.is_some m.(u).(v) then f u a else a) (Array.length m) acc
        let weight u v m = m.(u).(v)
    end;;

    module M = IGraph.Algorithms(IGraph.Derive(Matrix));;
    let order = M.toposort [| [| None; Some 1. |]; [| None; None |] |];;
    module MPath = M.Path.Compute(Graph.Adapt(Float));;
```

Results use `IGraph`'s vertex and edge sets. `Derive` builds those sets from
the folds; a representation that can produce them faster can implement
`IGraph.ACCESS` directly, as `IGraph.Canonical` does for the adjacency-set
graph.


### Benchmarks, profiles and coverage

`bench/` measures the extracted code: `dune build @bench` runs its benchmarks,
`scripts/profile.py WORKLOAD` draws flame graphs of where a workload spends its
time and memory (or, with `--trace`, a Perfetto timeline of its garbage
collection), and `scripts/coverage.sh` reports which lines the tests run.
`bench/README.md` explains each.

### Where the theory lives

rocq-fungi holds the specification, the models and the proofs
(`src/theory`), the extraction (`src/extract/Extract.v`), the QuickChick
properties of this library (`test/rocq`), and the tools that read the theory:
`scripts/extract_docs`, which copies the doc comments of the Rocq sources into
the extracted files, `scripts/theory_stats.py`, the proof audit, and
`scripts/views_graph`, which draws the graphs in `docs/assets`. It has this
repository checked out in `fungi/`, as a git submodule, and its build writes
each extracted file into it, next to the wrapper that uses it, then builds and
tests the library. Each generated file opens with
`Generated in rocq-fungi by src/extract/Extract.v` and names its Rocq sources:
change those and rebuild there, then commit what changed here.
