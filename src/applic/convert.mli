(** Converting a graph between adjacency sets, arc lists and a matrix.

    {!Ordgraph.Make_ord} and {!Arcgraph.Make} store the same graphs in different
    ways. {!Make} converts between them:

    {[
      module Net  = Ordgraph.Make_ord (String)
      module Arcs = Arcgraph.Make (String)
      module Conv = Convert.Make (Net) (Arcs)

      let g    = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let arcs = Conv.adj_to_arc g
      let w    = Arcs.weight_of arcs "a" "b"  (* Some 3 *)
    ]}

    {!Make_matrix} converts either one to a {!Matrix} and back, for algorithms
    that work by index. {!Make_matrix_undirected} does so for an undirected
    graph.

    {1 What is proved}

    The conversions are extracted from Rocq ([AdjArc.v], [GraphMatrix.v] and
    [UndirectedMatrix.v] in [src/theory/transform]), where these are proved for
    every well-formed graph:

    - {b The same graph.} A converted graph has the same vertices, edges and
      weights, and is well formed.
    - {b It does not matter when you convert.} Changing a graph and then
      converting it gives the same graph as converting it and then making the
      same change, for any sequence of operations. For one operation:

    {v
    g  ---- Net.add_edge u v ---->  .
    |                               |
    | adj_to_arc                    | adj_to_arc
    v                               v
    .  ---- Arcs.add_edge u v --->  the same graph
    v}

      A matrix has no such operations: change the graph, then convert it.
    - {b Nothing is lost.} Converting there and back gives the graph that you
      started with.
    - {b The way round does not matter.} Between the three formats, converting
      through a third one gives the same graph as converting directly.
    - {b Undirected graphs stay undirected.} The matrix of one is symmetric, and
      a matrix converts to one exactly when it is symmetric and has no vertex
      twice.

    {1 What to watch for}

    - "The same graph" is not [=]. The lists of a converted graph, such as
      [vertices_of] and [edges_of], may come in another order, and an arc list
      may hold an arc more than once, which converting does not keep. Compare
      sorted lists instead.
    - Every graph built with the operations is well formed. The type of
      {!Arcgraph.Make} is not abstract, though, so an arc list written by hand
      may not be; [arc_to_adj] drops an arc whose end is not a vertex.
    - An arc list is scanned for every lookup, so converting from or to one is
      slow on a large graph. For the matrix of a large arc list, convert it to
      adjacency sets first: the matrix holds the same graph. *)

(** The conversions between [Adj], adjacency sets, and [Arc], arc lists, over
    the same type of vertices.

    Use {!Ordgraph.Make_ord} for [Adj], or {!Adjgraph.Make} to choose the set
    and the map. They need not use the same equality function, but must agree on
    which vertices are equal:

    {[
      module Conv = Convert.Make (Ordgraph.Make_ord (String)) (Arcgraph.Make (String))
      let arcs = Conv.adj_to_arc g
      let back = Conv.arc_to_adj arcs
    ]} *)
module Make
    (Adj : Adjarc.DirectedSig)
    (Arc : Adjarc.DirectedSig with type elt = Adj.elt) : sig

    (** [adj_to_arc a]: the graph [a], as arc lists. Each edge added looks for
        its two ends in the list of vertices. *)
    val adj_to_arc : 'w Adj.graph -> 'w Arc.graph

    (** [arc_to_adj r]: the graph [r], as adjacency sets. A vertex, or an arc,
        that [r] holds more than once is added once, and an edge gets the last
        weight it was given. The lists of [r] are scanned for every vertex and
        every edge. *)
    val arc_to_adj : 'w Arc.graph -> 'w Adj.graph
end

(** The conversions between [G], a graph of either kind, and its {!Matrix}:

    {[
      module Conv = Convert.Make_matrix (Ordgraph.Make_ord (String))
      let m    = Conv.to_matrix g     (* index i is the ith of vertices_of g *)
      let back = Conv.of_matrix m
    ]} *)
module Make_matrix (G : Adjarc.DirectedSig) : sig

    (** [to_matrix g]: the matrix of [g]. Its indexes follow [G.vertices_of g]. It
        looks up every pair of vertices in [g]. *)
    val to_matrix : 'w G.graph -> (G.elt, 'w) Matrix.t

    (** [of_matrix m]: the graph with the vertices, edges and weights of [m]. [m]
        must not have a vertex twice; the matrix of a graph never does. *)
    val of_matrix : (G.elt, 'w) Matrix.t -> 'w G.graph
end

(** The conversions between [U], an undirected graph, and its {!Matrix}. Use
    {!Ordgraph.Make_undirected} for [U], or {!Ugraph.Make}:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module Conv  = Convert.Make_matrix_undirected (Roads)

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let m = Conv.to_matrix r

      let same = Matrix.get m 0 1 = Matrix.get m 1 0  (* true *)
      let back = Conv.of_matrix Int.equal m           (* Some graph *)
    ]} *)
module Make_matrix_undirected (U : Graphmatrix.UndirectedSig) : sig

    (** [to_matrix g]: the matrix of [g]. It is symmetric: an edge between two
        vertices is in both of their cells, with its weight. Its indexes follow
        [U.vertices_of g]. It looks up every pair of vertices in [g]. *)
    val to_matrix : 'w U.graph -> (U.elt, 'w) Matrix.t

    (** [of_matrix equal m]: the undirected graph with the vertices, edges and
        weights of [m]. It is [None] if [m] is not symmetric, or has a vertex
        twice, since no undirected graph has that matrix.

        [equal] compares two weights, such as [Int.equal] or [Float.equal]. The
        proofs assume that it is true only for weights that are the same. With a
        looser one, such as a tolerance, an edge gets one of its two weights. *)
    val of_matrix : ('w -> 'w -> bool) -> (U.elt, 'w) Matrix.t -> 'w U.graph option
end
