(** * Extraction of verified code from the [Fungi] theory to OCaml

    Each [Extraction] command below writes one OCaml module, which a dune rule
    next to its wrapper in src/applic copies into the main library, so that
    the modules there can use it directly. docs/architecture.md lists the
    modules, the wrapper of each and the rule that copies it.

    Each file is self-contained: the spec's types they share are copied into
    each that uses them. The signatures that two or more of them have are
    then written once, in [Fungi.Sigs], and named from the others: see
    src/applic/sigs/dune. What each has:

    - [AdjGraph.Make] -> [adjgraph.ml]: the adjacency-set graph, as a
      functor over a set and a map (module types [SetSig], [MapSig]). These
      extract to subsets of OCaml's [Set.S] and [Map.S], so OCaml code
      applies it to them as they are:
      [Adjgraph.Make (Set.Make (String)) (Map.Make (String))].
    - [ArcGraph.Make] -> [arcgraph.ml]: the arc-list reference model, as a
      functor over the vertex type ([EqSig]: [t] and [equal]), which OCaml's
      [String], [Int], ... match: [Arcgraph.Make (String)]. Every query scans
      lists; use it as an oracle or for small graphs.
    - [UGraph.Make] -> [ugraph.ml]: the undirected graph over a directed one,
      as a functor over either of the above: [Ugraph.Make (Arcgraph.Make
      (String))]. [UGraph.MakeOrd] is the same with an order on the
      vertices, for a faster [edges_of]: [Ordgraph.Make_undirected] is one.
    - [AdjArc.Make] -> [adjarc.ml]: the conversions between the first two,
      [adj_to_arc] and [arc_to_adj], as a functor over both.

    - [Matrix.Make], [GraphMatrix.Conversions] and
      [UndirectedMatrix.UndirectedConversions] -> [graphmatrix.ml]: the matrix
      of a graph, over a vector such as OCaml's [Array], and the conversions
      between it and any of the directed graphs, or undirected ones.
    - [FindCycle.Cycles] -> [findcycle.ml]: finding a cycle, as a functor over
      a set of vertices and the view of a graph.
    - [TopoSort.TopoSort] -> [topological.ml]: sorting a graph topologically,
      as a functor over a set of vertices and the view of a graph; and
      [OnlineTopoSort.OnlineTopoSort], the order of a directed graph kept up
      to date as it changes.
    - [Clique.Cliques] -> [bronkerbosch.ml]: the maximal cliques of a graph,
      as a functor over a set of vertices, a map from them and the view of a
      graph.
    - [Euler.Trails] -> [hierholzer.ml]: the Eulerian trails and circuits of a
      graph, directed or undirected, as a functor over a set of vertices, a
      map from them and the view of a graph.
    - [Scc.Components] -> [components.ml]: the strongly connected components
      of a graph, by Tarjan's algorithm and Kosaraju's, as a functor over a
      set of vertices, a map from them and the view of a graph; and
      [OnlineConnectivity.Connectivity], the connected parts of an
      undirected graph kept up to date as it changes, over a union-find.
      [Scc] (algorithms/scc/scc.ml) applies them to OCaml's sets and maps,
      and the union-find to [Disjoint].
    - [Traversal.Traverse], [Frontier.Fifo] and [Frontier.Lifo] ->
      [traversal.ml]: traversing a graph, as a functor over a set of vertices,
      a frontier and the view of a graph, and the two frontiers made of lists,
      a queue and a stack.
    - [GraphLaplacian.Make] -> [graphlaplacian.ml]: the Laplacian of a matrix,
      as a functor over a vector, a matrix and numbers ([NumSig]), which
      OCaml's [Array], [Matrix] and [Int] or [Float] are.
    - [FibHeap.Make] -> [fibheap.ml]: a Fibonacci heap, as a functor over its
      elements ([ElemSig]: [t], a priority order [leb] and an equality
      [equal]): [Fibheap.Make (struct type t = int let leb = (<=) let equal =
      Int.equal end)].
    - [UnionFind.Make] -> [disjoint.ml]: a union-find, as a functor over its
      elements ([EqSig]), a map from them ([MapSig]), which OCaml's maps
      are, and persistent arrays ([PArraySig]), which the library's [Parray]
      are: [Disjoint.Make (String) (Map.Make (String)) (Parray)].
    - [Edges.EdgeOrder], [Kruskal.Kruskal] and [Prim.Prim] -> [spanning.ml]:
      minimum spanning trees, as functors over the weights ([WeightSig]), an
      equality on the vertices, a union-find of them or a set, the edges
      ordered by weight ([EdgeOrder]) and a heap of them, and the view of a
      graph with its weights; [DynForest.AdjForest] and [LinkCut.LinkCut],
      forests that change, over a map of the edges at each vertex
      ([MapSig]), and over a map and persistent arrays ([PArraySig]); and
      [OnlineSpanning.OnlineSpanning], the minimum spanning forest of an
      undirected graph kept up to date as it changes, over one. [Span]
      (algorithms/span/span.ml) applies them to [Disjoint], [Fibheap],
      [Parray] and OCaml's sets and maps.
    - [Relax.QOrder] and [Single.SingleSource] -> [singlesource.ml]: shortest
      paths from a vertex, by Dijkstra's algorithm and Bellman-Ford, as
      functors over the weights ([WeightSig]), an equality on the vertices, a
      set and a map of them, the pairs of a distance and a vertex ordered by
      the distance ([QOrder]) and a heap of them, and the view of a graph with
      its weights. [Shortest] (algorithms/shortest/shortest.ml) applies them
      to [Fibheap] and OCaml's sets and maps.
    - [All.AllPairs] -> [allpairs.ml]: shortest paths between every two
      vertices, by Floyd-Warshall and Johnson's algorithm, as a functor over
      the same, with weights that can be subtracted too ([PathGroupSig]);
      and [OnlinePaths.OnlinePaths], the same kept up to date as a graph
      changes, over Floyd-Warshall. [Shortest.All] applies them as
      [Shortest] does [singlesource.ml].
    - [Algebraic.Algebraic] -> [algebraic.ml]: path problems over a semiring
      ([SemiringSig]): the [add] over the walks from a vertex of the [mul] of
      the weights of their edges, for walks of [k] edges, of at most [k], or
      all of them where [one] absorbs, as a functor over the semiring, an
      equality on the vertices, a map of them and the view of a graph with
      its weights. [Shortest.Algebra] applies it to OCaml's maps.
    - [Matching.Hall] and [Matching.Stable] -> [marriage.ml]: matchings, as
      functors over a set of vertices, a map from them and the view of a
      graph: one that saturates a list of vertices, by augmenting paths, or
      the part of it that breaks Hall's condition; and a stable matching, by
      the Gale-Shapley algorithm, over a view with weights in an order
      ([Orders.TotalLeBool'] of the standard library: [t] and [leb]; the
      proofs also need it transitive). [Matching] (algorithms/matching/matching.ml) applies them to
      OCaml's sets and maps.
    - [Flow.Flow] -> [maxflow.ml]: maximum flows and minimum cuts, by
      Edmonds-Karp, Ford-Fulkerson and Dinitz, as a functor over the weights, which
      can be subtracted ([PathGroupSig]), a set of vertices, a map from them
      and the view of a graph with its weights, the capacities; and
      [FlowMatching.FlowMatching], maximum matchings by maximum flows, as a
      functor over a set of vertices and a map from them; and
      [OnlineFlow.OnlineFlow] and [OnlineMatching.OnlineMatching], the two
      kept up to date as a graph changes, over the ones above. [Flow]
      (algorithms/flow/flow.ml) and [Matching] apply them to OCaml's sets and
      maps.
    - [GraphSerde.Make] and [GraphSerde.MakeUndirected] -> [graphserde.ml]:
      a graph as the statements of a DOT file and back, as functors over the
      labels of the vertices and of the weights ([LabelSig]) and a directed
      or undirected graph.

    Extraction drops comments. The same rules put the doc ones back: each [(** ... *)] directly above a definition in the model is copied to
    the .ml and .mli, so write it for OCaml readers too.

    To extract more code: [Require] it below and add an [Extraction] command
    for it, then list the new module in [extracted_modules] in ./dune, add a
    rule that copies it, in one of the places above, and list it in [modules]
    in src/applic/dune. *)

(* dune collects the output from this directory *)
Set Warnings "-extraction-default-directory".

From Stdlib Require Extraction.
From Stdlib Require Import ExtrOcamlBasic List.
(* [nat] as OCaml's [int], for the indexes of a matrix: the only numbers here.
   This is trusted, and right for numbers up to [max_int]. An index counts the
   vertices of a graph in memory, so it stays far below that. *)
From Stdlib Require Import ExtrOcamlNatInt.
(* ExtrOcamlNatInt maps [PeanoNat.Nat.eqb], which is in a module [Nat]: once its
   only constant is replaced, extraction would still write that module out,
   empty. The algorithms use [Init.Nat.eqb], the same function outside any
   module, so it is mapped too. *)
Extract Inlined Constant Init.Nat.eqb => "(=)".
(* [Init.Nat.ltb] is not mapped by ExtrOcamlNatInt either: without this, it would
   be extracted as a recursive [leb] on the predecessors. *)
Extract Inlined Constant Init.Nat.ltb => "(<)".
(* ExtrOcamlNatInt maps [plus], [Init.Nat.add], with [Extract Constant]: each
   output that adds would get a definition [let rec add = (+)] of its own. *)
Extract Inlined Constant Init.Nat.add => "(+)".
(* [Init.Nat.even] would be extracted as a recursion on the predecessors, two
   at a time. *)
Extract Inlined Constant Init.Nat.even => "(fun n -> n land 1 = 0)".
(* [Init.Nat.leb], which compares the numbers of edges of two distances in the
   shortest paths, would be extracted as a recursion on the predecessors. *)
Extract Inlined Constant Init.Nat.leb => "(<=)".
From Fungi.model Require Sigs AdjGraph ArcGraph UGraph Matrix View.
From Fungi.transform Require AdjArc GraphMatrix UndirectedMatrix.
From Fungi.algo.acyclic Require FindCycle.
From Fungi.algo.toposort Require TopoSort.
From Fungi.algo.clique Require Clique.
From Fungi.algo.euler Require Euler.
From Fungi.algo.scc Require Scc.
From Fungi.algo.matching Require Matching.
From Fungi.algo.traverse Require Frontier Traversal.
From Fungi.algo.laplacian Require GraphLaplacian.
From Fungi.algo.serde Require GraphSerde.
From Fungi.support Require FibHeap UnionFind.
From Fungi.algo.span Require Edges Kruskal Prim.
From Fungi.algo.path Require Relax Single All.
From Fungi.algo.flow Require Flow FlowMatching.
From Fungi.algo.scc Require OnlineConnectivity.
From Fungi.algo.flow Require OnlineFlow OnlineMatching.
From Fungi.algo.path Require OnlinePaths.
From Fungi.algo.path Require Algebraic.
From Fungi.algo.span Require DynForest LinkCut OnlineSpanning.
From Fungi.algo.toposort Require OnlineTopoSort.

(** ** Rocq's list functions as OCaml's [List]

    Without these, extraction copies each list function it needs into the
    output. Each line is trusted, like [ExtrOcamlBasic]: the OCaml function
    must compute the same result as the Rocq one. 

   The mappings below are trusted and NOT proved to follow the laws defined in the 
   modules since they live in the OCaml Stdlib and not Rocq

    WARN: Argument orders differ for the folds, hence the wrappers. 
          [flat_map] is [List.concat_map] (not [List.flatten], which takes no function). 
          Unused lines cost nothing. 
 *)

Extract Inlined Constant app        => "List.append".
Extract Inlined Constant rev        => "List.rev".
Extract Inlined Constant rev_append => "List.rev_append".
Extract Inlined Constant map        => "List.map".
Extract Inlined Constant flat_map   => "List.concat_map".
Extract Inlined Constant filter     => "List.filter".
Extract Inlined Constant find       => "List.find_opt".
Extract Inlined Constant forallb    => "List.for_all".
Extract Inlined Constant existsb    => "List.exists".
(* an [int], as [nat] is *)
Extract Inlined Constant length     => "List.length".
(* Rocq: fold_left f l a, fold_right f a l; OCaml: fold_left f a l, fold_right f l a *)
Extract Inlined Constant fold_left  => "(fun f l a -> List.fold_left  f a l)".
Extract Inlined Constant fold_right => "(fun f a l -> List.fold_right f l a)".

Extract Inlined Constant negb       => "Bool.not".
Extract Inlined Constant fst        => "fst".
Extract Inlined Constant snd        => "snd".
Extract Inlined Constant option_map => "Option.map".

(* The kind of a graph is the type in src/applic/algorithms/view.ml, so that the algorithms
   share it, though each is extracted into a file of its own. The constructors
   must be in the same order as in View.v: [OneWay], then [TwoWay]. *)
Extract Inductive View.kind => "View.kind" [ "View.Directed" "View.Undirected" ].

(* Decidable equality from a boolean one (Sigs.v). Inlined, so that each
   [eq_dec] is the boolean equality itself, and no file has a copy of it. *)
Extraction Inline Sigs.dec_of_eqb.

Extraction "adjgraph.ml" AdjGraph.Make.
Extraction "arcgraph.ml" ArcGraph.Make.
Extraction "ugraph.ml"   UGraph.Make UGraph.MakeOrd.
Extraction "adjarc.ml"   AdjArc.Make.
Extraction "graphmatrix.ml"
  Matrix.Make GraphMatrix.Conversions UndirectedMatrix.UndirectedConversions.
Extraction "findcycle.ml" FindCycle.Cycles.
Extraction "topological.ml" TopoSort.TopoSort OnlineTopoSort.OnlineTopoSort.
Extraction "bronkerbosch.ml" Clique.Cliques.
Extraction "hierholzer.ml" Euler.Trails.
(* [Init.Nat.min], which Tarjan's algorithm takes of two numbers, would be
   extracted as a recursion on the predecessors. *)
Extract Inlined Constant Init.Nat.min => "Stdlib.min".
Extraction "components.ml" Scc.Components OnlineConnectivity.Connectivity.
Extraction "traversal.ml" Frontier.Fifo Frontier.Lifo Traversal.Traverse.
Extraction "fibheap.ml" support.FibHeap.Make.
Extraction "disjoint.ml" support.UnionFind.Make.
(* [wedges_from] is generic over the operations of a view: inlined, each
   algorithm has the loops themselves, over its own view. *)
Extraction Inline Edges.wedges_from.
Extraction "spanning.ml" Edges.EdgeOrder Kruskal.Kruskal Prim.Prim DynForest.AdjForest LinkCut.LinkCut OnlineSpanning.OnlineSpanning.
(* From here on, a Rocq [sum] is OCaml's [Either.t], whose constructors are in
   the same order, and [pred] is inlined. They come here, so that the files
   above stay as they were: only singlesource.ml and allpairs.ml have them. *)
Extract Inductive sum => "Either.t" [ "Either.Left" "Either.Right" ].
Extract Inlined Constant Init.Nat.pred => "(fun n -> Stdlib.max 0 (n - 1))".
Extraction "singlesource.ml" Relax.QOrder Single.SingleSource.
Extraction "allpairs.ml" All.AllPairs OnlinePaths.OnlinePaths.
Extraction "algebraic.ml" Algebraic.Algebraic.
(* After the [sum] above: [saturate] gives an [Either.t]. *)
Extraction "marriage.ml" Matching.Hall Matching.Stable.
(* [Init.Nat.mul], for the number of rounds that is enough in [FlowMatching],
   would be extracted as a recursion on the predecessors. *)
Extract Inlined Constant Init.Nat.mul => "( * )".
Extraction "maxflow.ml" Flow.Flow FlowMatching.FlowMatching OnlineFlow.OnlineFlow
  OnlineMatching.OnlineMatching.

(* From here on, a cell of a matrix is the type in src/applic/matrix.ml, so that
   [Matrix] is a matrix of the Laplacian's functor. It comes after
   graphmatrix.ml, which defines that type. The constructors must be in the
   same order as in Matrix.v: [NoEdge], then [Edge]. *)
Extract Inductive Matrix.cell => "Matrix.cell" [ "Matrix.NoEdge" "Matrix.Edge" ].

Extraction "graphlaplacian.ml" GraphLaplacian.Make.

(* From here on, a Rocq [string] is an OCaml [string], and [String.eqb] is
   [(=)]: trusted, like the list functions above. Only graphserde.ml has
   strings. A [result] is OCaml's, whose constructors are in the same order. *)
From Stdlib Require Import ExtrOcamlNativeString.
Extract Inductive GraphSerde.result => "Stdlib.result" [ "Stdlib.Ok" "Stdlib.Error" ].
Extraction "graphserde.ml" GraphSerde.Make GraphSerde.MakeUndirected.
