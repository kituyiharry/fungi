(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/model/UGraph.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Undirected graphs, over any directed one.

    [Make] turns a lawful directed graph into an undirected one, so that
    each directed model gives an undirected one with nothing proved twice:
    - [Make (AdjGraph.Make S M)]: adjacency sets;
    - [Make (ArcGraph.Make K)]: arc lists, the reference model.

    [MakeOrd (G) (O)] is the same, with an order on the vertices: it lists
    each edge once in one pass over the arcs, where [Make], with only
    equality, removes the vertices from a copy as it goes. [Ordgraph]'s
    undirected graph is [MakeOrd]. Both share [Core], all but the edges.

    The undirected edge [u - v] is stored as the two arcs [u -> v] and
    [v -> u], which every operation adds and removes together. So the graph
    takes the space of a directed one with both arcs, and adding or removing
    an edge costs twice as much.

    The type [graph] is abstract. The proof that a graph is symmetric is
    erased at run time, so if the type were visible, OCaml would accept any
    directed graph in its place. As it is, the only way to build a graph is
    with the operations below, which keep it symmetric. *)

(**/**)

type __ = Obj.t

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

(**/**)

module type LawfulOrderSig =
 sig
  type t

  val leb : t -> t -> bool
 end

module type DirectedSig = Sigs.DirectedSig

(** The undirected graph over the directed graph [G]. Build one from [empty]
    with [add_vertex], [add_edge], [add_weight], [remove_vertex] and
    [remove_edge].

    An edge has no direction: [add_edge u v] and [add_edge v u] do the same,
    and so do [remove_edge u v] and [remove_edge v u]. Inside, each edge is
    kept as two arcs, so adding or removing one costs twice what it does in
    [G].

    The type [graph] is abstract, so a directed graph is never mistaken for
    an undirected one; [to_directed] goes the other way.

    Usage, from OCaml:
    {[
      (* the usual way: over adjacency sets, from one order *)
      module Roads = Ordgraph.Make_undirected (String)

      (* over another directed graph *)
      module Arc_roads = Ugraph.Make (Arcgraph.Make (String))

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let w = Roads.weight_of r "b" "a"  (* Some 3 *)
    ]} *)
module Make :
 functor (G:DirectedSig) ->
 sig
  (** The vertices. *)
  type elt = G.elt

  (** An undirected graph with edge weights of type [W]. An edge need not have
      a weight. *)
  type 'x graph

  (** The graph with no vertices. *)
  val empty : 'a1 graph

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
      keeps its edges. *)
  val add_vertex : elt -> 'a1 graph -> 'a1 graph

  (** [add_edge u v g]: [g] with an edge between [u] and [v]. If [u] or [v] is
      not a vertex, nothing is added. A new edge has no weight; an existing
      one keeps its own. *)
  val add_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  (** [add_weight w u v g]: [g] with an edge of weight [w] between [u] and
      [v], replacing any weight it had. If [u] or [v] is not a vertex,
      nothing is added. *)
  val add_weight : 'a1 -> elt -> elt -> 'a1 graph -> 'a1 graph

  (** [remove_vertex v g]: [g] without [v] and every edge that touches it. If
      [v] is not a vertex, nothing is removed. *)
  val remove_vertex : elt -> 'a1 graph -> 'a1 graph

  (** [remove_edge u v g]: [g] without the edge between [u] and [v], and
      without its weight. The vertices stay. If there is no such edge,
      nothing is removed. *)
  val remove_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  (** [has_vertex g v]: whether [v] is a vertex. *)
  val has_vertex : 'a1 graph -> elt -> bool

  (** [has_edge g u v]: whether there is an edge between [u] and [v]. *)
  val has_edge : 'a1 graph -> elt -> elt -> bool

  (** [weight_of g u v]: the weight of the edge between [u] and [v]; [None] if
      it has no weight or there is no such edge. *)
  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option

  (** The vertices, each once, in the order of [G.vertices_of]. *)
  val vertices_of : 'a1 graph -> elt list

  (** [neighbours_of g u]: the vertices that share an edge with [u], each
      once, in the order of [G.succs_of]; [[]] if [u] is not a vertex. [u]
      itself is one of them if it has an edge to itself. *)
  val neighbours_of : 'a1 graph -> elt -> elt list

  (** The edges, each once and in one direction only: the edge between [u] and
      [v] is listed as [(u, v)] or as [(v, u)], from whichever comes first
      in [vertices_of]. To list each edge once, it removes the vertices one
      by one from a copy as it goes, so it costs more than [G] listing its
      arcs: see [MakeOrd] for one pass. *)
  val edges_of : 'a1 graph -> (elt * elt) list

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  val wedges_of : 'a1 graph -> ((elt * elt) * 'a1) list

  (** The same graph as a directed one, with both arcs of every edge. It costs
      nothing. Use it to read the graph with functions on [G], not to change
      it: the result is a [G.graph] and there is no way back. *)
  val to_directed : 'a1 graph -> 'a1 G.graph
 end

(** The undirected graph over [G], as [Make], with the vertices ordered by
    [O]: [edges_of] lists each edge once, from its smaller end, in one pass
    over the arcs. Usage, from OCaml:
    {[
      (* what Ordgraph.Make_undirected (String) is *)
      module Roads = Ugraph.MakeOrd (Ordgraph.Make_ord (String)) (Ordgraph.Leb (String))
    ]} *)
module MakeOrd :
 functor (G:DirectedSig) ->
 functor (O:LawfulOrderSig with type t = G.elt) ->
 sig
  (** The vertices. *)
  type elt = G.elt

  (** An undirected graph with edge weights of type [W]. An edge need not have
      a weight. *)
  type 'x graph

  (** The graph with no vertices. *)
  val empty : 'a1 graph

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
      keeps its edges. *)
  val add_vertex : elt -> 'a1 graph -> 'a1 graph

  (** [add_edge u v g]: [g] with an edge between [u] and [v]. If [u] or [v] is
      not a vertex, nothing is added. A new edge has no weight; an existing
      one keeps its own. *)
  val add_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  (** [add_weight w u v g]: [g] with an edge of weight [w] between [u] and
      [v], replacing any weight it had. If [u] or [v] is not a vertex,
      nothing is added. *)
  val add_weight : 'a1 -> elt -> elt -> 'a1 graph -> 'a1 graph

  (** [remove_vertex v g]: [g] without [v] and every edge that touches it. If
      [v] is not a vertex, nothing is removed. *)
  val remove_vertex : elt -> 'a1 graph -> 'a1 graph

  (** [remove_edge u v g]: [g] without the edge between [u] and [v], and
      without its weight. The vertices stay. If there is no such edge,
      nothing is removed. *)
  val remove_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  (** [has_vertex g v]: whether [v] is a vertex. *)
  val has_vertex : 'a1 graph -> elt -> bool

  (** [has_edge g u v]: whether there is an edge between [u] and [v]. *)
  val has_edge : 'a1 graph -> elt -> elt -> bool

  (** [weight_of g u v]: the weight of the edge between [u] and [v]; [None] if
      it has no weight or there is no such edge. *)
  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option

  (** The vertices, each once, in the order of [G.vertices_of]. *)
  val vertices_of : 'a1 graph -> elt list

  (** [neighbours_of g u]: the vertices that share an edge with [u], each
      once, in the order of [G.succs_of]; [[]] if [u] is not a vertex. [u]
      itself is one of them if it has an edge to itself. *)
  val neighbours_of : 'a1 graph -> elt -> elt list

  (** The edges, each once and in one direction only: the edge between [u] and
      [v] is listed as [(u, v)] if [O.leb u v], and as [(v, u)] if not, in
      the order of [vertices_of] and then of [neighbours_of]. *)
  val edges_of : 'a1 graph -> (elt * elt) list

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  val wedges_of : 'a1 graph -> ((elt * elt) * 'a1) list

  (** The same graph as a directed one, with both arcs of every edge. It costs
      nothing. Use it to read the graph with functions on [G], not to change
      it: the result is a [G.graph] and there is no way back. *)
  val to_directed : 'a1 graph -> 'a1 G.graph
 end
