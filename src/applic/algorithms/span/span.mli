(** Minimum spanning trees: Kruskal's and Prim's algorithms.

    A spanning tree of a connected graph joins all its vertices with some of
    its edges, and no cycle. A minimum one has the least total weight, its
    {e cost}. A graph that is not connected has a spanning forest instead: a
    tree for each of its parts.

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module T     = Span.Make (Roads) (Int)

      (* a - b - c - a, weighing 1, 2 and 3 *)
      let g = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                     |> add_weight 1 "a" "b" |> add_weight 2 "b" "c"
                     |> add_weight 3 "c" "a")

      let k = T.kruskal g      (* [(("a", "b"), 1); (("b", "c"), 2)] *)
      let p = T.prim g "c"     (* [(("c", "b"), 2); (("b", "a"), 1)] *)
      let c = T.cost k         (* 3 *)
    ]}

    An edge is [((u, v), w)], as in [Roads.wedges_of]: from [u] to [v], of
    weight [w]. Each edge of the result is an edge of the graph, in one of its
    directions.

    {1 The two algorithms}

    - {b Kruskal's} looks at all the edges, lightest first, and keeps each one
      that joins two trees of the forest so far. It finds a minimum spanning
      forest of any graph, a tree for each part. A directed graph is taken as
      undirected: each edge [u -> v] as one between [u] and [v]. A vertex with
      no edges is a tree of its own, with no edge in the result.
    - {b Prim's} grows one tree from a start vertex, adding the lightest edge
      from the tree to a vertex not in it yet. It finds a minimum spanning
      tree of the part of the graph that the start vertex is in. It needs an
      undirected graph: it follows only the edges out of its tree, and in a
      directed graph, an edge into the tree may be lighter. So it raises
      [Invalid_argument] on a directed view.

    Both give the edges in the order in which they were chosen. On a
    connected undirected graph, both trees cost the same, though they may not
    be the same tree when two edges weigh the same.

    {1 Weights}

    The weights are any type that can be added and compared, {!module-type-Weight}, such
    as [Int] or [Float]. An edge with no weight ([weight_of] gives [None]) is
    left out.

    {1 Choosing the structures}

    Kruskal's algorithm keeps its forest in a union-find, and both keep their
    edges in a heap. {!Make} uses the verified ones of the library:
    {!Disjoint}, over a [Map] and {!Parray}, and {!Fibheap}, with a [Set] of
    vertices for Prim's. {!Make_with} takes a union-find and a heap of your
    own:

    {[
      module V = struct type t = string let equal = String.equal end
      module U = Disjoint.Make (V) (Map.Make (String)) (Parray)

      module T' = Span.Make_with (Roads) (Int) (U) (Fibheap.Make)  (* = T *)
    ]}

    {1 What is proved}

    The algorithms are extracted from Rocq ([rocq-fungi/src/theory/algo/span/]).
    For every graph whose {!View.Weighted} keeps its laws, every union-find and
    heap that keep theirs, and weights whose order is total and whose sums
    keep it:

    - {b Kruskal's result is a minimum spanning forest} of the weighted edges
      of the graph: its edges are edges of the graph, it has no cycle, it
      joins the vertices that they join, and no other such forest costs less.
    - {b Prim's result is a minimum spanning tree} of the edges that the start
      vertex can reach, on an undirected graph: it joins the start to every
      vertex that the graph joins it to. From a vertex that the graph does
      not have, it is empty.

    Both rest on the {e cut property}, which is proved for any list of
    weighted edges, and can be used for other algorithms: split the vertices
    in two; the lightest edge across the split is in some minimum spanning
    forest, with the edges already chosen, if none of these crosses it.

    [Int] keeps the laws of the weights as long as no cost overflows. [Float]
    does not, as its sums round: then the proofs are about what is computed,
    and a result may cost a rounding error more than the least.

    {1 Compared with [Graph.Span]}

    [Fungi_legacy.Graph] has both algorithms, over its own graphs, with OCaml's mutable
    structures, and the old union-find and heap. Its Kruskal's algorithm
    assumes that every vertex has an edge, and both build the tree as a graph.
    These return the edges, take any graph with a view, and are verified.
    Its Kruskal's is faster, with a mutable union-find, and its Prim's
    slower: see the [span/] benchmarks in bench/README.md.

    {1 Cost}

    Kruskal's algorithm takes time [O(E log E)] for [E] edges, to take them
    out of the heap lightest first, and Prim's [O(E log E)] too, as each edge
    goes into its heap at most once. An undirected graph lists each edge
    twice, once from each end. *)

(** {1 Weights} *)

(** What the algorithms need of the weights: a sum, and an order,
    {!module-Weight.module-type-S}. OCaml's [Int] and [Float] are such modules as they are. *)
module type Weight = Weight.S

(** {1 The algorithms} *)

(** What {!Make} and {!Make_with} give. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The weights. *)
    type weight

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** An edge [((u, v), w)]: from [u] to [v], of weight [w]. *)
    type edge = (elt * elt) * weight

    (** [kruskal g]: a minimum spanning forest of [g], by Kruskal's algorithm,
        lightest edge first. A directed graph is taken as undirected. *)
    val kruskal : weight graph -> edge list

    (** [prim g s]: a minimum spanning tree of the part of [g] that [s] is in,
        by Prim's algorithm, from [s]. Each edge [((u, v), w)] adds [v] to the
        tree, [u] being in it already. Empty if [s] is not a vertex of [g].
        Raises [Invalid_argument] if the graph is directed. *)
    val prim : weight graph -> elt -> edge list

    (** [cost es]: the sum of the weights of [es]. *)
    val cost : edge list -> weight

    (** [edges g]: the edges of [g] that have a weight, which the algorithms
        choose from. An undirected graph lists each one both ways. *)
    val edges : weight graph -> edge list
end

(** {1 The structures} *)

(** A union-find of vertices [elt], as {!Disjoint.Make} gives. *)
module type Union_find = sig
    (** The elements: the vertices. *)
    type elt

    (** A union-find. *)
    type t

    val empty : t
    val add : elt -> t -> t
    val mem : elt -> t -> bool
    val find : elt -> t -> elt option
    val union : elt -> elt -> t -> t
    val same : elt -> elt -> t -> bool
    val compress : elt -> t -> t
    val elements : t -> elt list
    val count : t -> int
    val depth : elt -> t -> int
    val invb : t -> bool
end

(** A heap of elements [E], least first, as {!Fibheap.Make} gives. A heap of
    your own needs these. It must be persistent: [empty] is one value, which
    every run of an algorithm starts from, so a mutable heap such as
    {!Binheap} won't do. *)
module type Heap = functor (E : Fibheap.ElemSig) -> sig
    (** A heap. *)
    type t

    val empty : t
    val insert : E.t -> t -> t
    val find_min : t -> E.t option
    val delete_min : t -> (E.t * t) option
    val elements : t -> E.t list
end

(** {1 Making them} *)

(** The algorithms over the graphs of [G], with weights [W], the union-find
    [U] and heaps made by [H]. [U] is over the vertices of [G]; [H] is a
    functor, which is given the edges ordered by weight:

    {[
      module Uf = Disjoint.Make (Int) (Map.Make (Int)) (Parray)
      module T  = Span.Make_with (Ordgraph.Make_undirected (Int)) (Int) (Uf) (Fibheap.Make)

      let tree = T.kruskal g
    ]} *)
module Make_with
    (G : View.Weighted) (W : Weight) (U : Union_find with type elt := G.elt) (H : Heap)
    : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph

(** The algorithms over the graphs of [G], with weights [W], and the verified
    structures of the library: {!Disjoint} over a [Map] and {!Parray}, and
    {!Fibheap}:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module T     = Span.Make (Roads) (Float)

      let forest = T.kruskal g          (* any graph *)
      let tree   = T.prim g "a"         (* undirected only *)
      let total  = T.cost tree
    ]} *)
module Make (G : View.Weighted) (W : Weight)
    : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph

(** {1 Online} *)

(** A minimum spanning forest kept up to date as the graph changes, as
    {!module-Online} gives. Adding an edge, or making one lighter, looks at
    the forest alone, where {!S.kruskal} would take all [E] edges again: if
    the forest does not join the ends of the edge, the edge joins their
    trees; else it takes the place of the heaviest edge on the path between
    them, if that one is heavier, and else is left out. The forest is a
    link-cut tree, which finds the heaviest edge on a path, adds an edge and
    takes one out in [O(log V)] amortized. Adding a vertex, or an edge with
    no weight, keeps the forest. So does removing an edge or a vertex that
    the forest does not use, which the forest tells in [O(d + log V)], for
    [d] edges of the forest at the vertex. Removing one
    that it uses, or making an edge heavier, runs Kruskal's algorithm on the
    whole graph again.

    {b What is proved} ([rocq-fungi/src/theory/algo/span/OnlineSpanning.v]):
    after every change, the forest is a minimum spanning forest of the weighted
    edges of the graph, as {!S.kruskal}'s is, and costs the same as the one
    that {!S.kruskal} gives on the same graph. It rests on the {e cycle
    property}: an edge that the forest leaves out is no lighter than the
    edges of the forest on the way between its ends, so it is not needed
    when an edge is added; and on its converse, that a spanning forest with
    that property is a minimum one, which makes the swap right. The link-cut
    tree is proved to find the heaviest edge on the path when there is one,
    and to keep the forest through each link and cut
    ([rocq-fungi/src/theory/algo/span/LinkCutLaws.v]). That needs weights whose
    sums can be cancelled: [x + z <= y + z] only if [x <= y]. [Int] (with no
    overflow), Zarith's [Z] and [Q] are such weights; [Float] is, up to
    rounding. *)
module type Online = sig
    (** The vertices. *)
    type elt

    (** The weights. *)
    type weight

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** An edge [((u, v), w)]: between [u] and [v], of weight [w]. *)
    type edge = (elt * elt) * weight

    (** A graph, and a minimum spanning forest of it. *)
    type t

    (** The graph with no vertices. *)
    val empty : t

    (** [of_graph g]: [g], with a minimum spanning forest, by Kruskal's
        algorithm. *)
    val of_graph : weight graph -> t

    (** The graph. *)
    val graph : t -> weight graph

    (** [add_vertex v m]: [m] with the vertex [v]; the forest stays. *)
    val add_vertex : elt -> t -> t

    (** [add_edge u v m]: [m] with the edge [u - v], with no weight, which
        no forest uses: the forest stays. *)
    val add_edge : elt -> elt -> t -> t

    (** [add_weight w u v m]: [m] with the weight [w] on the edge [u - v].
        New or lighter: the forest grows with it. The same: the forest stays.
        Heavier: Kruskal's algorithm again. Nothing changes if [u] or [v] is
        not a vertex. *)
    val add_weight : weight -> elt -> elt -> t -> t

    (** [remove_vertex v m]: [m] without [v] and its edges. *)
    val remove_vertex : elt -> t -> t

    (** [remove_edge u v m]: [m] without the edge [u - v]. *)
    val remove_edge : elt -> elt -> t -> t

    (** [forest m]: a minimum spanning forest of the graph: each of its
        edges is an edge of the graph, in one of its directions. *)
    val forest : t -> edge list

    (** [cost m]: the sum of the weights of [forest m]. *)
    val cost : t -> weight
end

(** The minimum spanning forest of the graphs of [G], kept up to date. The
    graph is any verified undirected one, with the order [Ord] on its
    vertices, as {!View.Of_undirected} takes them; [Ord] must be a total
    order whose [compare] is [0] only for equal vertices. It uses the
    union-find and the heap of {!Make}:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module M     = Span.Online (Roads) (String) (Int)

      let m = M.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                 |> add_weight 3 "a" "b" |> add_weight 1 "b" "c")
      let m = M.add_weight 1 "c" "a" m   (* a - c joins them for less *)
      let f = M.forest m                 (* b - c and a - c, each one way *)
      let c = M.cost m                   (* 2 *)

      module M' = Span.Online (Ugraph.Make (Arcgraph.Make (String))) (String) (Int)
    ]} *)
module Online (G : Sigs.UndirectedSig) (Ord : Set.OrderedType with type t = G.elt) (W : Weight)
    : Online with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph
