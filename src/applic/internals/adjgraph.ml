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

(** val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list **)

(** All edges, in the order given by [vertices] and [succs]. *)
let edges h g =
  List.concat_map (fun u -> List.map (fun v -> (u, v)) (h.succs g u))
    (h.vertices g)

type ('v, 'g) predOps = 'g -> 'v -> 'v list

(** val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list **)

let preds predOps0 =
  predOps0

type ('v, 'g) graphCons = { gc_empty : 'g; gc_vertex : ('v -> 'g -> 'g);
                            gc_edge : ('v -> 'v -> 'g -> 'g) }

type ('v, 'g) graphRemove = 'v -> 'g -> 'g

(** Removing edges: [gr_edge u v g] removes the edge [u -> v], and only that
    direction; the vertices stay. Removing a missing edge changes nothing.
    Kept apart from [GraphRemove] so that a representation can have either. *)
type ('v, 'g) graphRemoveEdge = 'v -> 'v -> 'g -> 'g

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

(** val weight :
    ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option **)

let weight weighted0 =
  weighted0

(** val wedges :
    ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
    (('a1 * 'a1) * 'a2) list **)

(** The weighted edges, in the order of [edges]; unweighted edges are
    left out. *)
let wedges h h0 g =
  List.concat_map (fun pat ->
    let (u, v) = pat in
    (match weight h0 g u v with
     | Some w -> ((u, v), w) :: []
     | None -> []))
    (edges h g)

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
module Make =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val keys : 'a1 M.t -> S.elt list **)

  (** The keys of a map. *)
  let keys m =
    List.map fst (M.bindings m)

  (** val eq_dec : S.elt -> S.elt -> bool **)

  (** Equality of vertices, decided by set membership: [x] is in [{y}] iff
      [x = y]. [SetSig] has no equality on elements, as OCaml's [Set.S] has
      none, and deriving it adds nothing to trust. It is therefore the set's
      equality: if [M] were to disagree with [S] (see [Make]), this would
      follow [S]. The graph's operations do not call it, only [deceq] does. *)
  let eq_dec x y =
    if S.mem x (S.add y S.empty) then true else false

  (** What the graph stores for a vertex: its predecessors [inc], its
      successors [out], and the weights [edg] of its outgoing edges, by
      target. *)
  type 'w adj = { inc : S.t; out : S.t; edg : 'w M.t }

  (** val inc : 'a1 adj -> S.t **)

  (** The predecessors. *)
  let inc a =
    a.inc

  (** val out : 'a1 adj -> S.t **)

  (** The successors. *)
  let out a =
    a.out

  (** val edg : 'a1 adj -> 'a1 M.t **)

  (** The weights of the outgoing edges, by target. *)
  let edg a =
    a.edg

  (** A graph with edge weights of type [W]. An edge need not have a weight. *)
  type 'w graph = 'w adj M.t

  (** val noadj : 'a1 adj **)

  (** A vertex with no edges. *)
  let noadj =
    { inc = S.empty; out = S.empty; edg = M.empty }

  (** val has_vertex : 'a1 graph -> S.elt -> bool **)

  (** [has_vertex g v]: whether [v] is a vertex. *)
  let has_vertex g v =
    match M.find_opt v g with
    | Some _ -> true
    | None -> false

  (** val outs : 'a1 graph -> S.elt -> S.t **)

  (** [outs g u]: the successors of [u], as a set; empty if [u] is not a
      vertex. *)
  let outs g u =
    match M.find_opt u g with
    | Some a -> a.out
    | None -> S.empty

  (** val ins : 'a1 graph -> S.elt -> S.t **)

  (** [ins g v]: the predecessors of [v], as a set; empty if [v] is not a
      vertex. *)
  let ins g v =
    match M.find_opt v g with
    | Some a -> a.inc
    | None -> S.empty

  (** val wgt : 'a1 graph -> S.elt -> S.elt -> 'a1 option **)

  (** [wgt g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. *)
  let wgt g u v =
    match M.find_opt u g with
    | Some a -> M.find_opt v a.edg
    | None -> None

  (** val has_edge : 'a1 graph -> S.elt -> S.elt -> bool **)

  (** [has_edge g u v]: whether [u -> v] is an edge. *)
  let has_edge g u v =
    S.mem v (outs g u)

  (** val empty : 'a1 graph **)

  (** The graph with no vertices. *)
  let empty =
    M.empty

  (** val add_vertex : S.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, [g]
      is unchanged: [v] keeps its edges. *)
  let add_vertex v g =
    if has_vertex g v then g else M.add v noadj g

  (** val add_out : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_out ow u v g] puts [v] in [u]'s successors, with the weight [ow]
      if there is one. This is half of [link], and breaks the invariant on
      its own. *)
  let add_out ow u v g =
    match M.find_opt u g with
    | Some a ->
      M.add u { inc = a.inc; out = (S.add v a.out); edg =
        (match ow with
         | Some w -> M.add v w a.edg
         | None -> a.edg) }
        g
    | None -> g

  (** val add_in : S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_in u v g] puts [u] in [v]'s predecessors. This is half of [link],
      and breaks the invariant on its own. *)
  let add_in u v g =
    match M.find_opt v g with
    | Some b -> M.add v { inc = (S.add u b.inc); out = b.out; edg = b.edg } g
    | None -> g

  (** val link : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  (** [link ow u v g] adds the edge [u -> v], with the weight [ow] if there
      is one. Both must be vertices: [add_edge] and [add_weight] check it. *)
  let link ow u v g =
    add_in u v (add_out ow u v g)

  (** val add_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
      vertex, [g] is unchanged. A new edge has no weight; an existing one
      keeps its own. *)
  let add_edge u v g =
    if (&&) (has_vertex g u) (has_vertex g v) then link None u v g else g

  (** val add_weight : 'a1 -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
      replacing any weight it had. If [u] or [v] is not a vertex, [g] is
      unchanged. *)
  let add_weight w u v g =
    if (&&) (has_vertex g u) (has_vertex g v) then link (Some w) u v g else g

  (** val del_out : S.elt -> 'a1 graph -> S.elt -> 'a1 graph **)

  (** [del_out v g u] takes [v] out of [u]'s successors, with the weight of
      [u -> v]. This is a step of [unlink] and [remove_edge], and breaks the
      invariant on its own. *)
  let del_out v g u =
    match M.find_opt u g with
    | Some a ->
      M.add u { inc = a.inc; out = (S.remove v a.out); edg =
        (M.remove v a.edg) } g
    | None -> g

  (** val del_in : S.elt -> 'a1 graph -> S.elt -> 'a1 graph **)

  (** [del_in v g x] takes [v] out of [x]'s predecessors. This is a step of
      [unlink] and [remove_edge], and breaks the invariant on its own. *)
  let del_in v g x =
    match M.find_opt x g with
    | Some b ->
      M.add x { inc = (S.remove v b.inc); out = b.out; edg = b.edg } g
    | None -> g

  (** val unlink : S.elt -> 'a1 graph -> 'a1 graph **)

  (** [unlink v g] takes [v] out of the sets of its neighbours, the only ones
      that mention it. [v]'s own sets stay, so this breaks the invariant
      until [remove_vertex] drops them. *)
  let unlink v g =
    (fun f l a -> List.fold_left  f a l) (del_in v) (S.elements (outs g v))
      ((fun f l a -> List.fold_left  f a l) (del_out v)
        (S.elements (ins g v)) g)

  (** val remove_vertex : S.elt -> 'a1 graph -> 'a1 graph **)

  (** [remove_vertex v g]: [g] without [v] and every edge into or out of it.
      If [v] is not a vertex, [g] is unchanged. Only [v]'s neighbours are
      updated. *)
  let remove_vertex v g =
    if has_vertex g v then M.remove v (unlink v g) else g

  (** val remove_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph **)

  (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
      vertices stay, and so does [v -> u]. If there is no such edge, nothing
      is removed. Only [u] and [v] are updated. *)
  let remove_edge u v g =
    del_in u (del_out v g u) v

  (** val wkeys : 'a1 graph -> S.elt -> S.elt list **)

  (** [wkeys g u]: the targets of [u]'s weighted edges; [[]] if [u] is not a
      vertex. *)
  let wkeys g u =
    match M.find_opt u g with
    | Some a -> keys a.edg
    | None -> []

  (** val invb : 'a1 graph -> bool **)

  (** Whether the graph satisfies the invariant: successors and predecessors
      agree, and only edges have weights. It is [true] of every graph built
      from [empty] with [add_vertex], [add_edge], [add_weight],
      [remove_vertex] and [remove_edge]. *)
  let invb g =
    List.for_all (fun u ->
      (&&)
        ((&&)
          (List.for_all (fun v -> S.mem u (ins g v)) (S.elements (outs g u)))
          (List.for_all (fun v -> S.mem u (outs g v)) (S.elements (ins g u))))
        (List.for_all (fun v -> S.mem v (outs g u)) (wkeys g u)))
      (keys g)

  (** val ops : (S.elt, 'a1 graph) graphOps **)

  (** The spec's [GraphOps]: vertices and successors. *)
  let ops =
    { vertices = keys; succs = (fun g u -> S.elements (outs g u)) }

  (** val pops : (S.elt, 'a1 graph) predOps **)

  (** The spec's [PredOps]: predecessors. *)
  let pops g v =
    S.elements (ins g v)

  (** val wops : (S.elt, 'a1, 'a1 graph) weighted **)

  (** The spec's [Weighted]: [wgt]. *)
  let wops =
    wgt

  (** val gcons : (S.elt, 'a1 graph) graphCons **)

  (** The spec's [GraphCons]: [empty], [add_vertex] and [add_edge]. *)
  let gcons =
    { gc_empty = empty; gc_vertex = add_vertex; gc_edge = add_edge }

  (** val wcons : (S.elt, 'a1, 'a1 graph) weightedCons **)

  (** The spec's [WeightedCons]: [add_weight]. *)
  let wcons =
    add_weight

  (** val grem : (S.elt, 'a1 graph) graphRemove **)

  (** The spec's [GraphRemove]: [remove_vertex]. *)
  let grem =
    remove_vertex

  (** val grem_edge : (S.elt, 'a1 graph) graphRemoveEdge **)

  (** The spec's [GraphRemoveEdge]: [remove_edge]. *)
  let grem_edge =
    remove_edge

  (** val deceq : S.elt decEq **)

  (** The spec's [DecEq]: [eq_dec]. *)
  let deceq =
    eq_dec

  (** The vertices. *)
  type elt = S.elt

  (** val weight_of : 'a1 graph -> S.elt -> S.elt -> 'a1 option **)

  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. The same as [wgt]. *)
  let weight_of g u v =
    weight wops g u v

  (** val vertices_of : 'a1 graph -> S.elt list **)

  (** The vertices, each once, in the order of [M.bindings]. *)
  let vertices_of g =
    ops.vertices g

  (** val succs_of : 'a1 graph -> S.elt -> S.elt list **)

  (** [succs_of g u]: the successors of [u], each once, in the order of
      [S.elements]; [[]] if [u] is not a vertex. *)
  let succs_of g u =
    ops.succs g u

  (** val preds_of : 'a1 graph -> S.elt -> S.elt list **)

  (** [preds_of g v]: the predecessors of [v], each once, in the order of
      [S.elements]; [[]] if [v] is not a vertex. As cheap as [succs_of]. *)
  let preds_of g v =
    preds pops g v

  (** val edges_of : 'a1 graph -> (S.elt * S.elt) list **)

  (** The edges [(u, v)], each once: for each [u] in [vertices_of], its
      successors in turn. *)
  let edges_of g =
    edges ops g

  (** val wedges_of : 'a1 graph -> ((S.elt * S.elt) * 'a1) list **)

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  let wedges_of g =
    wedges ops wops g
 end
