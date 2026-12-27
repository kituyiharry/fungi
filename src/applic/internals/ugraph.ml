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

type __ = Obj.t
let __ = let rec f _ = Obj.repr f in Obj.repr f

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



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
module Make =
 functor (G:DirectedSig) ->
 struct
  (** The vertices. *)
  type elt = G.elt

  (** An undirected graph with edge weights of type [W]. An edge need not have
      a weight. *)
  type 'w graph = 'w G.graph

  (** val empty : 'a1 graph **)

  (** The graph with no vertices. *)
  let empty =
    G.empty

  (** val add_vertex : G.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
      keeps its edges. *)
  let add_vertex =
    G.add_vertex

  (** val add_edge : G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_edge u v g]: [g] with an edge between [u] and [v]. If [u] or [v] is
      not a vertex, nothing is added. A new edge has no weight; an existing
      one keeps its own. *)
  let add_edge u v g =
    G.add_edge v u (G.add_edge u v g)

  (** val add_weight : 'a1 -> G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_weight w u v g]: [g] with an edge of weight [w] between [u] and
      [v], replacing any weight it had. If [u] or [v] is not a vertex,
      nothing is added. *)
  let add_weight w u v g =
    G.add_weight w v u (G.add_weight w u v g)

  (** val remove_vertex : G.elt -> 'a1 graph -> 'a1 graph **)

  (** [remove_vertex v g]: [g] without [v] and every edge that touches it. If
      [v] is not a vertex, nothing is removed. *)
  let remove_vertex =
    G.remove_vertex

  (** val remove_edge : G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  (** [remove_edge u v g]: [g] without the edge between [u] and [v], and
      without its weight. The vertices stay. If there is no such edge,
      nothing is removed. *)
  let remove_edge u v g =
    G.remove_edge v u (G.remove_edge u v g)

  (** val has_vertex : 'a1 graph -> G.elt -> bool **)

  (** [has_vertex g v]: whether [v] is a vertex. *)
  let has_vertex =
    G.has_vertex

  (** val has_edge : 'a1 graph -> G.elt -> G.elt -> bool **)

  (** [has_edge g u v]: whether there is an edge between [u] and [v]. *)
  let has_edge =
    G.has_edge

  (** val weight_of : 'a1 graph -> G.elt -> G.elt -> 'a1 option **)

  (** [weight_of g u v]: the weight of the edge between [u] and [v]; [None] if
      it has no weight or there is no such edge. *)
  let weight_of =
    G.weight_of

  (** val vertices_of : 'a1 graph -> G.elt list **)

  (** The vertices, each once, in the order of [G.vertices_of]. *)
  let vertices_of =
    G.vertices_of

  (** val neighbours_of : 'a1 graph -> G.elt -> G.elt list **)

  (** [neighbours_of g u]: the vertices that share an edge with [u], each
      once, in the order of [G.succs_of]; [[]] if [u] is not a vertex. [u]
      itself is one of them if it has an edge to itself. *)
  let neighbours_of g u =
    if has_vertex g u then G.succs_of g u else []

  (** val edges_from : G.elt list -> 'a1 G.graph -> (G.elt * G.elt) list **)

  let rec edges_from vs d =
    match vs with
    | [] -> []
    | u :: vs0 ->
      List.append (List.map (fun v -> (u, v)) (G.succs_of d u))
        (edges_from vs0 (G.remove_vertex u d))

  (** val weighted :
      'a1 graph -> (G.elt * G.elt) list -> ((G.elt * G.elt) * 'a1) list **)

  let weighted g es =
    List.concat_map (fun e ->
      match weight_of g (fst e) (snd e) with
      | Some w -> (e, w) :: []
      | None -> []) es

  (** val to_directed : 'a1 graph -> 'a1 G.graph **)

  (** The same graph as a directed one, with both arcs of every edge. It costs
      nothing. Use it to read the graph with functions on [G], not to change
      it: the result is a [G.graph] and there is no way back. *)
  let to_directed g =
    g

  (** val has_edge_sym : __ **)

  let has_edge_sym =
    __

  (** val weight_of_sym : __ **)

  let weight_of_sym =
    __

  (** val has_edge_vertex : __ **)

  let has_edge_vertex =
    __

  (** val weight_of_edge : __ **)

  let weight_of_edge =
    __

  (** val has_vertex_empty : __ **)

  let has_vertex_empty =
    __

  (** val has_vertex_add_vertex : __ **)

  let has_vertex_add_vertex =
    __

  (** val has_edge_add_vertex : __ **)

  let has_edge_add_vertex =
    __

  (** val weight_of_add_vertex : __ **)

  let weight_of_add_vertex =
    __

  (** val has_vertex_add_edge : __ **)

  let has_vertex_add_edge =
    __

  (** val has_edge_add_edge : __ **)

  let has_edge_add_edge =
    __

  (** val weight_of_add_edge : __ **)

  let weight_of_add_edge =
    __

  (** val has_vertex_add_weight : __ **)

  let has_vertex_add_weight =
    __

  (** val has_edge_add_weight : __ **)

  let has_edge_add_weight =
    __

  (** val weight_of_add_weight : __ **)

  let weight_of_add_weight =
    __

  (** val weight_of_add_weight_other : __ **)

  let weight_of_add_weight_other =
    __

  (** val has_vertex_remove_vertex : __ **)

  let has_vertex_remove_vertex =
    __

  (** val has_edge_remove_vertex : __ **)

  let has_edge_remove_vertex =
    __

  (** val weight_of_remove_vertex : __ **)

  let weight_of_remove_vertex =
    __

  (** val has_vertex_remove_edge : __ **)

  let has_vertex_remove_edge =
    __

  (** val has_edge_remove_edge : __ **)

  let has_edge_remove_edge =
    __

  (** val weight_of_remove_edge : __ **)

  let weight_of_remove_edge =
    __

  (** val vertices_of_spec : __ **)

  let vertices_of_spec =
    __

  (** val vertices_of_nodup : __ **)

  let vertices_of_nodup =
    __

  (** val neighbours_of_spec : __ **)

  let neighbours_of_spec =
    __

  (** val neighbours_of_nodup : __ **)

  let neighbours_of_nodup =
    __

  (** val to_directed_inv : __ **)

  let to_directed_inv =
    __

  (** val to_directed_vertex : __ **)

  let to_directed_vertex =
    __

  (** val to_directed_edge : __ **)

  let to_directed_edge =
    __

  (** val to_directed_weight : __ **)

  let to_directed_weight =
    __

  (** val edges_of : 'a1 graph -> (G.elt * G.elt) list **)

  (** The edges, each once and in one direction only: the edge between [u] and
      [v] is listed as [(u, v)] or as [(v, u)], from whichever comes first
      in [vertices_of]. To list each edge once, it removes the vertices one
      by one from a copy as it goes, so it costs more than [G] listing its
      arcs: see [MakeOrd] for one pass. *)
  let edges_of g =
    edges_from (vertices_of g) g

  (** val wedges_of : 'a1 graph -> ((G.elt * G.elt) * 'a1) list **)

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  let wedges_of g =
    weighted g (edges_of g)

  (** val edges_of_spec : __ **)

  let edges_of_spec =
    __

  (** val edges_of_once : __ **)

  let edges_of_once =
    __

  (** val edges_of_nodup : __ **)

  let edges_of_nodup =
    __

  (** val wedges_of_spec : __ **)

  let wedges_of_spec =
    __
 end

(** The undirected graph over [G], as [Make], with the vertices ordered by
    [O]: [edges_of] lists each edge once, from its smaller end, in one pass
    over the arcs. Usage, from OCaml:
    {[
      (* what Ordgraph.Make_undirected (String) is *)
      module Roads = Ugraph.MakeOrd (Ordgraph.Make_ord (String)) (Ordgraph.Leb (String))
    ]} *)
module MakeOrd =
 functor (G:DirectedSig) ->
 functor (O:LawfulOrderSig with type t = G.elt) ->
 struct
  (** The vertices. *)
  type elt = G.elt

  (** An undirected graph with edge weights of type [W]. An edge need not have
      a weight. *)
  type 'w graph = 'w G.graph

  (** val empty : 'a1 graph **)

  (** The graph with no vertices. *)
  let empty =
    G.empty

  (** val add_vertex : G.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
      keeps its edges. *)
  let add_vertex =
    G.add_vertex

  (** val add_edge : G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_edge u v g]: [g] with an edge between [u] and [v]. If [u] or [v] is
      not a vertex, nothing is added. A new edge has no weight; an existing
      one keeps its own. *)
  let add_edge u v g =
    G.add_edge v u (G.add_edge u v g)

  (** val add_weight : 'a1 -> G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_weight w u v g]: [g] with an edge of weight [w] between [u] and
      [v], replacing any weight it had. If [u] or [v] is not a vertex,
      nothing is added. *)
  let add_weight w u v g =
    G.add_weight w v u (G.add_weight w u v g)

  (** val remove_vertex : G.elt -> 'a1 graph -> 'a1 graph **)

  (** [remove_vertex v g]: [g] without [v] and every edge that touches it. If
      [v] is not a vertex, nothing is removed. *)
  let remove_vertex =
    G.remove_vertex

  (** val remove_edge : G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  (** [remove_edge u v g]: [g] without the edge between [u] and [v], and
      without its weight. The vertices stay. If there is no such edge,
      nothing is removed. *)
  let remove_edge u v g =
    G.remove_edge v u (G.remove_edge u v g)

  (** val has_vertex : 'a1 graph -> G.elt -> bool **)

  (** [has_vertex g v]: whether [v] is a vertex. *)
  let has_vertex =
    G.has_vertex

  (** val has_edge : 'a1 graph -> G.elt -> G.elt -> bool **)

  (** [has_edge g u v]: whether there is an edge between [u] and [v]. *)
  let has_edge =
    G.has_edge

  (** val weight_of : 'a1 graph -> G.elt -> G.elt -> 'a1 option **)

  (** [weight_of g u v]: the weight of the edge between [u] and [v]; [None] if
      it has no weight or there is no such edge. *)
  let weight_of =
    G.weight_of

  (** val vertices_of : 'a1 graph -> G.elt list **)

  (** The vertices, each once, in the order of [G.vertices_of]. *)
  let vertices_of =
    G.vertices_of

  (** val neighbours_of : 'a1 graph -> G.elt -> G.elt list **)

  (** [neighbours_of g u]: the vertices that share an edge with [u], each
      once, in the order of [G.succs_of]; [[]] if [u] is not a vertex. [u]
      itself is one of them if it has an edge to itself. *)
  let neighbours_of g u =
    if has_vertex g u then G.succs_of g u else []

  (** val weighted :
      'a1 graph -> (G.elt * G.elt) list -> ((G.elt * G.elt) * 'a1) list **)

  let weighted g es =
    List.concat_map (fun e ->
      match weight_of g (fst e) (snd e) with
      | Some w -> (e, w) :: []
      | None -> []) es

  (** val to_directed : 'a1 graph -> 'a1 G.graph **)

  (** The same graph as a directed one, with both arcs of every edge. It costs
      nothing. Use it to read the graph with functions on [G], not to change
      it: the result is a [G.graph] and there is no way back. *)
  let to_directed g =
    g

  (** val has_edge_sym : __ **)

  let has_edge_sym =
    __

  (** val weight_of_sym : __ **)

  let weight_of_sym =
    __

  (** val has_edge_vertex : __ **)

  let has_edge_vertex =
    __

  (** val weight_of_edge : __ **)

  let weight_of_edge =
    __

  (** val has_vertex_empty : __ **)

  let has_vertex_empty =
    __

  (** val has_vertex_add_vertex : __ **)

  let has_vertex_add_vertex =
    __

  (** val has_edge_add_vertex : __ **)

  let has_edge_add_vertex =
    __

  (** val weight_of_add_vertex : __ **)

  let weight_of_add_vertex =
    __

  (** val has_vertex_add_edge : __ **)

  let has_vertex_add_edge =
    __

  (** val has_edge_add_edge : __ **)

  let has_edge_add_edge =
    __

  (** val weight_of_add_edge : __ **)

  let weight_of_add_edge =
    __

  (** val has_vertex_add_weight : __ **)

  let has_vertex_add_weight =
    __

  (** val has_edge_add_weight : __ **)

  let has_edge_add_weight =
    __

  (** val weight_of_add_weight : __ **)

  let weight_of_add_weight =
    __

  (** val weight_of_add_weight_other : __ **)

  let weight_of_add_weight_other =
    __

  (** val has_vertex_remove_vertex : __ **)

  let has_vertex_remove_vertex =
    __

  (** val has_edge_remove_vertex : __ **)

  let has_edge_remove_vertex =
    __

  (** val weight_of_remove_vertex : __ **)

  let weight_of_remove_vertex =
    __

  (** val has_vertex_remove_edge : __ **)

  let has_vertex_remove_edge =
    __

  (** val has_edge_remove_edge : __ **)

  let has_edge_remove_edge =
    __

  (** val weight_of_remove_edge : __ **)

  let weight_of_remove_edge =
    __

  (** val vertices_of_spec : __ **)

  let vertices_of_spec =
    __

  (** val vertices_of_nodup : __ **)

  let vertices_of_nodup =
    __

  (** val neighbours_of_spec : __ **)

  let neighbours_of_spec =
    __

  (** val neighbours_of_nodup : __ **)

  let neighbours_of_nodup =
    __

  (** val to_directed_inv : __ **)

  let to_directed_inv =
    __

  (** val to_directed_vertex : __ **)

  let to_directed_vertex =
    __

  (** val to_directed_edge : __ **)

  let to_directed_edge =
    __

  (** val to_directed_weight : __ **)

  let to_directed_weight =
    __

  (** val edges_at : 'a1 graph -> G.elt -> (G.elt * G.elt) list **)

  let edges_at g u =
    List.map (fun v -> (u, v)) (List.filter (O.leb u) (neighbours_of g u))

  (** val edges_of : 'a1 graph -> (G.elt * G.elt) list **)

  (** The edges, each once and in one direction only: the edge between [u] and
      [v] is listed as [(u, v)] if [O.leb u v], and as [(v, u)] if not, in
      the order of [vertices_of] and then of [neighbours_of]. *)
  let edges_of g =
    List.concat_map (edges_at g) (vertices_of g)

  (** val wedges_of : 'a1 graph -> ((G.elt * G.elt) * 'a1) list **)

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  let wedges_of g =
    weighted g (edges_of g)

  (** val edges_of_spec : __ **)

  let edges_of_spec =
    __

  (** val edges_of_once : __ **)

  let edges_of_once =
    __

  (** val edges_of_nodup : __ **)

  let edges_of_nodup =
    __

  (** val wedges_of_spec : __ **)

  let wedges_of_spec =
    __
 end
