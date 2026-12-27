(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/model/ArcGraph.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** The arc-list graph: a reference model.

    A graph as three lists, newest first:

    {v
      verts : vertices                   (duplicates allowed)
      arcs  : (u, v) for each edge u -> v (duplicates allowed)
      wts   : (u, v, w) for each weight given to u -> v; the first one counts
    v}

    Every query scans the lists, so the model is slow but evidently right:
    it is the reference that implementations are tested against (see
    test/rocq). Like [AdjGraph], it is an instance of every class of the
    spec, with every law proved; nothing is assumed beyond decidable
    equality on vertices ([DecEq]).

    The invariant [inv] keeps arcs between vertices and weights on arcs, so
    that a removed vertex leaves nothing behind, and a vertex added again
    comes back without its old edges. *)

val in_dec : ('a1 -> 'a1 -> bool) -> 'a1 -> 'a1 list -> bool

val nodup : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list

module type EqSig = Sigs.EqSig

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

(** Decidable equality on vertices.
    - [DecEq]: decidable vertex equality, for algorithms (visited sets,
      search) rather than for the view itself. *)
type 'v decEq = 'v -> 'v -> bool

val dec_eq : 'a1 decEq -> 'a1 -> 'a1 -> bool

(** All edges, in the order given by [vertices] and [succs]. *)
val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list

type ('v, 'g) predOps = 'g -> 'v -> 'v list

val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

val weight : ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option

(** The weighted edges, in the order of [edges]; unweighted edges are
    left out. *)
val wedges :
  ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
  (('a1 * 'a1) * 'a2) list

(** A graph over vertices [V] with edge weights of type [W]: its vertices
    [verts], its edges [arcs] and their weights [wts], as described above.
    An edge need not have a weight. *)
type ('v, 'w) arcgraph = { verts : 'v list; arcs : ('v * 'v) list;
                           wts : (('v * 'v) * 'w) list }

(** Whether two vertices are equal. *)
val eqb : 'a1 decEq -> 'a1 -> 'a1 -> bool

(** [keep v x]: whether [x] is not [v]. *)
val keep : 'a1 decEq -> 'a1 -> 'a1 -> bool

(** [has_vertex g v]: whether [v] is a vertex. *)
val has_vertex : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> bool

(** [has_edge g u v]: whether [u -> v] is an edge. *)
val has_edge : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> bool

(** [succs_of g u]: the successors of [u], each once; [[]] if [u] is not a
    vertex. *)
val succs_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list

(** [preds_of g v]: the predecessors of [v], each once; [[]] if [v] is not a
    vertex. *)
val preds_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list

(** [wgt g u v]: the weight of the edge [u -> v], the last one given to it;
    [None] if it has no weight or there is no such edge. *)
val wgt : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> 'a2 option

(** The graph with no vertices. *)
val empty : ('a1, 'a2) arcgraph

(** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
    keeps its edges. *)
val add_vertex : 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

(** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
    vertex, [g] is unchanged. A new edge has no weight; an existing one
    keeps its own. *)
val add_edge :
  'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

(** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
    replacing any weight it had. If [u] or [v] is not a vertex, [g] is
    unchanged. *)
val add_weight :
  'a1 decEq -> 'a2 -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

(** [remove_vertex v g]: [g] without [v] and every edge into or out of it,
    with their weights. If [v] is not a vertex, nothing is removed. *)
val remove_vertex :
  'a1 decEq -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

(** [keep_arc u v a]: whether [a] is not the arc [(u, v)]. *)
val keep_arc : 'a1 decEq -> 'a1 -> 'a1 -> ('a1 * 'a1) -> bool

(** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
    vertices stay, and so does [v -> u]. If there is no such edge, nothing is
    removed. *)
val remove_edge :
  'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

(** The spec's [GraphOps]: vertices and successors. *)
val ops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) graphOps

(** The spec's [PredOps]: [preds_of]. *)
val pops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) predOps

(** The spec's [Weighted]: [wgt]. *)
val wops : 'a1 decEq -> ('a1, 'a2, ('a1, 'a2) arcgraph) weighted

(** The graph over the vertex type [K.t]. Build one from [empty] with
    [add_vertex], [add_edge], [add_weight], [remove_vertex] and
    [remove_edge]. Every query scans lists: use it for small graphs, or to
    check another graph against.

    Usage, from OCaml:
    {[
      module Arcs = Arcgraph.Make (String)

      let g = Arcs.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")

      (* to and from the adjacency-set graph *)
      module Net  = Ordgraph.Make_ord (String)
      module Conv = Convert.Make (Net) (Arcs)

      let w = Net.weight_of (Conv.arc_to_adj g) "a" "b"  (* Some 3 *)
    ]} *)
module Make :
 functor (K:EqSig) ->
 sig
  (** Equality of vertices: [K.equal]. *)
  val eq_dec : K.t -> K.t -> bool

  (** The spec's [DecEq]: [eq_dec]. *)
  val deceq : K.t decEq

  (** The vertices. *)
  type elt = K.t

  (** A graph with edge weights of type [W]. An edge need not have a weight. *)
  type 'w graph = (K.t, 'w) arcgraph

  (** The graph with no vertices. *)
  val empty : 'a1 graph

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
      keeps its edges. *)
  val add_vertex : K.t -> 'a1 graph -> 'a1 graph

  (** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
      vertex, [g] is unchanged. A new edge has no weight; an existing one
      keeps its own. *)
  val add_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph

  (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
      replacing any weight it had. If [u] or [v] is not a vertex, [g] is
      unchanged. *)
  val add_weight : 'a1 -> K.t -> K.t -> 'a1 graph -> 'a1 graph

  (** [remove_vertex v g]: [g] without [v] and every edge into or out of it.
      If [v] is not a vertex, nothing is removed. *)
  val remove_vertex : K.t -> 'a1 graph -> 'a1 graph

  (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
      vertices stay, and so does [v -> u]. If there is no such edge, nothing is
      removed. *)
  val remove_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph

  (** [has_vertex g v]: whether [v] is a vertex. *)
  val has_vertex : 'a1 graph -> K.t -> bool

  (** [has_edge g u v]: whether [u -> v] is an edge. *)
  val has_edge : 'a1 graph -> K.t -> K.t -> bool

  (** The vertices, each once. *)
  val vertices_of : 'a1 graph -> K.t list

  (** [succs_of g u]: the successors of [u], each once; [[]] if [u] is not a
      vertex. *)
  val succs_of : 'a1 graph -> K.t -> K.t list

  (** [preds_of g v]: the predecessors of [v], each once; [[]] if [v] is not
      a vertex. *)
  val preds_of : 'a1 graph -> K.t -> K.t list

  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. *)
  val weight_of : 'a1 graph -> K.t -> K.t -> 'a1 option

  (** The edges [(u, v)], each once: for each [u] in [vertices_of], its
      successors in turn. *)
  val edges_of : 'a1 graph -> (K.t * K.t) list

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  val wedges_of : 'a1 graph -> ((K.t * K.t) * 'a1) list
 end
