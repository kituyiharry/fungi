(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/model/AdjGraph.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** The adjacency-set graph.

    A map from each vertex to its predecessor set, its successor set and the
    weights of its outgoing edges:

    {v
      u  |->  { inc : { v | v -> u }
                out : { v | u -> v }
                edg : v |-> weight of u -> v }
    v}

    Storing [inc] makes [preds] as cheap as [succs]; the invariant [inv]
    keeps the two consistent. [Make] is a functor over the set and the map,
    specified by [SetSig] and [MapSig] (Sigs.v); the vertices are the set's elements
    and the map's keys. Its proofs hold for every implementation of them:
    - OCaml: extracted as [Fungi.Adjgraph] (see src/extract). The
      interfaces extract to subsets of OCaml's [Set.S] and [Map.S], so
      [Adjgraph.Make (Set.Make (String)) (Map.Make (String))] works as it
      is. Those are trusted to meet the specs, which they do when the
      vertex [compare] is a total order whose equality is [=].
    - Rocq: [ListImpl] implements the specs with lists, so they are
      consistent (their axioms have a model). *)

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

(** Decidable equality on vertices.
    - [DecEq]: decidable vertex equality, for algorithms (visited sets,
      search) rather than for the view itself. *)
type 'v decEq = 'v -> 'v -> bool

(** All edges, in the order given by [vertices] and [succs]. *)
val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list

type ('v, 'g) predOps = 'g -> 'v -> 'v list

val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list

type ('v, 'g) graphCons = { gc_empty : 'g; gc_vertex : ('v -> 'g -> 'g);
                            gc_edge : ('v -> 'v -> 'g -> 'g) }

type ('v, 'g) graphRemove = 'v -> 'g -> 'g

(** Removing edges: [gr_edge u v g] removes the edge [u -> v], and only that
    direction; the vertices stay. Removing a missing edge changes nothing.
    Kept apart from [GraphRemove] so that a representation can have either. *)
type ('v, 'g) graphRemoveEdge = 'v -> 'v -> 'g -> 'g

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

val weight : ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option

(** The weighted edges, in the order of [edges]; unweighted edges are
    left out. *)
val wedges :
  ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
  (('a1 * 'a1) * 'a2) list

type ('v, 'w, 'g) weightedCons = 'w -> 'v -> 'v -> 'g -> 'g

(** The graph over a set [S] of vertices and a map [M] from them. Build one
    from [empty] with [add_vertex], [add_edge], [add_weight],
    [remove_vertex] and [remove_edge]; these keep the invariant [inv], so
    every graph built this way satisfies the spec's laws, as proved in the Rocq model.

    [S] and [M] must agree on which vertices are equal. In Rocq they always
    do: [SetSig] and [MapSig] both specify their operations by [=]. OCaml
    checks only their types, so it accepts a set and a map built from
    different [compare] functions, such as a case-sensitive set with a
    case-insensitive map. One of them then breaks its specification, and the
    proofs no longer apply: [M] decides which vertices exist, [S] decides
    which neighbours are the same, and removing a vertex can leave edges to
    it or drop edges to another. [invb] does not reliably detect this. In
    OCaml, [Ordgraph.Make_ord] rules it out by building both from one
    [compare].

    Usage, from OCaml:
    {[
      (* the usual way: one order, and only the safe operations *)
      module Net = Ordgraph.Make_ord (String)

      (* with a set and a map of your own, which must use the same order *)
      module Own = Adjgraph.Make (Set.Make (String)) (Map.Make (String))

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let w = Net.weight_of g "a" "b"  (* Some 3 *)
    ]} *)
module Make :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** The keys of a map. *)
  val keys : 'a1 M.t -> S.elt list

  (** Equality of vertices, decided by set membership: [x] is in [{y}] iff
      [x = y]. [SetSig] has no equality on elements, as OCaml's [Set.S] has
      none, and deriving it adds nothing to trust. It is therefore the set's
      equality: if [M] were to disagree with [S] (see [Make]), this would
      follow [S]. The graph's operations do not call it, only [deceq] does. *)
  val eq_dec : S.elt -> S.elt -> bool

  (** What the graph stores for a vertex: its predecessors [inc], its
      successors [out], and the weights [edg] of its outgoing edges, by
      target. *)
  type 'w adj = { inc : S.t; out : S.t; edg : 'w M.t }

  (** The predecessors. *)
  val inc : 'a1 adj -> S.t

  (** The successors. *)
  val out : 'a1 adj -> S.t

  (** The weights of the outgoing edges, by target. *)
  val edg : 'a1 adj -> 'a1 M.t

  (** A graph with edge weights of type [W]. An edge need not have a weight. *)
  type 'w graph = 'w adj M.t

  (** A vertex with no edges. *)
  val noadj : 'a1 adj

  (** [has_vertex g v]: whether [v] is a vertex. *)
  val has_vertex : 'a1 graph -> S.elt -> bool

  (** [outs g u]: the successors of [u], as a set; empty if [u] is not a
      vertex. *)
  val outs : 'a1 graph -> S.elt -> S.t

  (** [ins g v]: the predecessors of [v], as a set; empty if [v] is not a
      vertex. *)
  val ins : 'a1 graph -> S.elt -> S.t

  (** [wgt g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. *)
  val wgt : 'a1 graph -> S.elt -> S.elt -> 'a1 option

  (** [has_edge g u v]: whether [u -> v] is an edge. *)
  val has_edge : 'a1 graph -> S.elt -> S.elt -> bool

  (** The graph with no vertices. *)
  val empty : 'a1 graph

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, [g]
      is unchanged: [v] keeps its edges. *)
  val add_vertex : S.elt -> 'a1 graph -> 'a1 graph

  (** [add_out ow u v g] puts [v] in [u]'s successors, with the weight [ow]
      if there is one. This is half of [link], and breaks the invariant on
      its own. *)
  val add_out : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  (** [add_in u v g] puts [u] in [v]'s predecessors. This is half of [link],
      and breaks the invariant on its own. *)
  val add_in : S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  (** [link ow u v g] adds the edge [u -> v], with the weight [ow] if there
      is one. Both must be vertices: [add_edge] and [add_weight] check it. *)
  val link : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  (** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
      vertex, [g] is unchanged. A new edge has no weight; an existing one
      keeps its own. *)
  val add_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
      replacing any weight it had. If [u] or [v] is not a vertex, [g] is
      unchanged. *)
  val add_weight : 'a1 -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  (** [del_out v g u] takes [v] out of [u]'s successors, with the weight of
      [u -> v]. This is a step of [unlink] and [remove_edge], and breaks the
      invariant on its own. *)
  val del_out : S.elt -> 'a1 graph -> S.elt -> 'a1 graph

  (** [del_in v g x] takes [v] out of [x]'s predecessors. This is a step of
      [unlink] and [remove_edge], and breaks the invariant on its own. *)
  val del_in : S.elt -> 'a1 graph -> S.elt -> 'a1 graph

  (** [unlink v g] takes [v] out of the sets of its neighbours, the only ones
      that mention it. [v]'s own sets stay, so this breaks the invariant
      until [remove_vertex] drops them. *)
  val unlink : S.elt -> 'a1 graph -> 'a1 graph

  (** [remove_vertex v g]: [g] without [v] and every edge into or out of it.
      If [v] is not a vertex, [g] is unchanged. Only [v]'s neighbours are
      updated. *)
  val remove_vertex : S.elt -> 'a1 graph -> 'a1 graph

  (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
      vertices stay, and so does [v -> u]. If there is no such edge, nothing
      is removed. Only [u] and [v] are updated. *)
  val remove_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  (** [wkeys g u]: the targets of [u]'s weighted edges; [[]] if [u] is not a
      vertex. *)
  val wkeys : 'a1 graph -> S.elt -> S.elt list

  (** Whether the graph satisfies the invariant: successors and predecessors
      agree, and only edges have weights. It is [true] of every graph built
      from [empty] with [add_vertex], [add_edge], [add_weight],
      [remove_vertex] and [remove_edge]. *)
  val invb : 'a1 graph -> bool

  (** The spec's [GraphOps]: vertices and successors. *)
  val ops : (S.elt, 'a1 graph) graphOps

  (** The spec's [PredOps]: predecessors. *)
  val pops : (S.elt, 'a1 graph) predOps

  (** The spec's [Weighted]: [wgt]. *)
  val wops : (S.elt, 'a1, 'a1 graph) weighted

  (** The spec's [GraphCons]: [empty], [add_vertex] and [add_edge]. *)
  val gcons : (S.elt, 'a1 graph) graphCons

  (** The spec's [WeightedCons]: [add_weight]. *)
  val wcons : (S.elt, 'a1, 'a1 graph) weightedCons

  (** The spec's [GraphRemove]: [remove_vertex]. *)
  val grem : (S.elt, 'a1 graph) graphRemove

  (** The spec's [GraphRemoveEdge]: [remove_edge]. *)
  val grem_edge : (S.elt, 'a1 graph) graphRemoveEdge

  (** The spec's [DecEq]: [eq_dec]. *)
  val deceq : S.elt decEq

  (** The vertices. *)
  type elt = S.elt

  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. The same as [wgt]. *)
  val weight_of : 'a1 graph -> S.elt -> S.elt -> 'a1 option

  (** The vertices, each once, in the order of [M.bindings]. *)
  val vertices_of : 'a1 graph -> S.elt list

  (** [succs_of g u]: the successors of [u], each once, in the order of
      [S.elements]; [[]] if [u] is not a vertex. *)
  val succs_of : 'a1 graph -> S.elt -> S.elt list

  (** [preds_of g v]: the predecessors of [v], each once, in the order of
      [S.elements]; [[]] if [v] is not a vertex. As cheap as [succs_of]. *)
  val preds_of : 'a1 graph -> S.elt -> S.elt list

  (** The edges [(u, v)], each once: for each [u] in [vertices_of], its
      successors in turn. *)
  val edges_of : 'a1 graph -> (S.elt * S.elt) list

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  val wedges_of : 'a1 graph -> ((S.elt * S.elt) * 'a1) list
 end
