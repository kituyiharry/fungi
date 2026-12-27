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

(** val in_dec : ('a1 -> 'a1 -> bool) -> 'a1 -> 'a1 list -> bool **)

let rec in_dec h a = function
| [] -> false
| y :: l0 -> let s = h y a in if s then true else in_dec h a l0

(** val nodup : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec nodup decA = function
| [] -> []
| x :: xs -> if in_dec decA x xs then nodup decA xs else x :: (nodup decA xs)

module type EqSig = Sigs.EqSig

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

(** Decidable equality on vertices.
    - [DecEq]: decidable vertex equality, for algorithms (visited sets,
      search) rather than for the view itself. *)
type 'v decEq = 'v -> 'v -> bool

(** val dec_eq : 'a1 decEq -> 'a1 -> 'a1 -> bool **)

let dec_eq decEq0 =
  decEq0

(** val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list **)

(** All edges, in the order given by [vertices] and [succs]. *)
let edges h g =
  List.concat_map (fun u -> List.map (fun v -> (u, v)) (h.succs g u))
    (h.vertices g)

type ('v, 'g) predOps = 'g -> 'v -> 'v list

(** val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list **)

let preds predOps0 =
  predOps0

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

(** A graph over vertices [V] with edge weights of type [W]: its vertices
    [verts], its edges [arcs] and their weights [wts], as described above.
    An edge need not have a weight. *)
type ('v, 'w) arcgraph = { verts : 'v list; arcs : ('v * 'v) list;
                           wts : (('v * 'v) * 'w) list }

(** val eqb : 'a1 decEq -> 'a1 -> 'a1 -> bool **)

(** Whether two vertices are equal. *)
let eqb dec x y =
  if dec_eq dec x y then true else false

(** val keep : 'a1 decEq -> 'a1 -> 'a1 -> bool **)

(** [keep v x]: whether [x] is not [v]. *)
let keep dec v x =
  Bool.not (eqb dec x v)

(** val has_vertex : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> bool **)

(** [has_vertex g v]: whether [v] is a vertex. *)
let has_vertex dec g v =
  if in_dec (dec_eq dec) v g.verts then true else false

(** val has_edge : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> bool **)

(** [has_edge g u v]: whether [u -> v] is an edge. *)
let has_edge dec g u v =
  (&&) (has_vertex dec g u)
    (List.exists (fun a -> (&&) (eqb dec (fst a) u) (eqb dec (snd a) v))
      g.arcs)

(** val succs_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list **)

(** [succs_of g u]: the successors of [u], each once; [[]] if [u] is not a
    vertex. *)
let succs_of dec g u =
  nodup (dec_eq dec)
    (List.map snd (List.filter (fun a -> eqb dec (fst a) u) g.arcs))

(** val preds_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list **)

(** [preds_of g v]: the predecessors of [v], each once; [[]] if [v] is not a
    vertex. *)
let preds_of dec g v =
  nodup (dec_eq dec)
    (List.map fst (List.filter (fun a -> eqb dec (snd a) v) g.arcs))

(** val wgt : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> 'a2 option **)

(** [wgt g u v]: the weight of the edge [u -> v], the last one given to it;
    [None] if it has no weight or there is no such edge. *)
let wgt dec g u v =
  Option.map snd
    (List.find_opt (fun t0 ->
      (&&) (eqb dec (fst (fst t0)) u) (eqb dec (snd (fst t0)) v)) g.wts)

(** val empty : ('a1, 'a2) arcgraph **)

(** The graph with no vertices. *)
let empty =
  { verts = []; arcs = []; wts = [] }

(** val add_vertex : 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

(** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
    keeps its edges. *)
let add_vertex v g =
  { verts = (v :: g.verts); arcs = g.arcs; wts = g.wts }

(** val add_edge :
    'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

(** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
    vertex, [g] is unchanged. A new edge has no weight; an existing one
    keeps its own. *)
let add_edge dec u v g =
  if (&&) (has_vertex dec g u) (has_vertex dec g v)
  then { verts = g.verts; arcs = ((u, v) :: g.arcs); wts = g.wts }
  else g

(** val add_weight :
    'a1 decEq -> 'a2 -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2)
    arcgraph **)

(** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
    replacing any weight it had. If [u] or [v] is not a vertex, [g] is
    unchanged. *)
let add_weight dec w u v g =
  if (&&) (has_vertex dec g u) (has_vertex dec g v)
  then { verts = g.verts; arcs = ((u, v) :: g.arcs); wts = (((u, v),
         w) :: g.wts) }
  else g

(** val remove_vertex :
    'a1 decEq -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

(** [remove_vertex v g]: [g] without [v] and every edge into or out of it,
    with their weights. If [v] is not a vertex, nothing is removed. *)
let remove_vertex dec v g =
  { verts = (List.filter (keep dec v) g.verts); arcs =
    (List.filter (fun a -> (&&) (keep dec v (fst a)) (keep dec v (snd a)))
      g.arcs);
    wts =
    (List.filter (fun t0 ->
      (&&) (keep dec v (fst (fst t0))) (keep dec v (snd (fst t0)))) g.wts) }

(** val keep_arc : 'a1 decEq -> 'a1 -> 'a1 -> ('a1 * 'a1) -> bool **)

(** [keep_arc u v a]: whether [a] is not the arc [(u, v)]. *)
let keep_arc dec u v a =
  Bool.not ((&&) (eqb dec (fst a) u) (eqb dec (snd a) v))

(** val remove_edge :
    'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph **)

(** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
    vertices stay, and so does [v -> u]. If there is no such edge, nothing is
    removed. *)
let remove_edge dec u v g =
  { verts = g.verts; arcs = (List.filter (keep_arc dec u v) g.arcs); wts =
    (List.filter (fun t0 -> keep_arc dec u v (fst t0)) g.wts) }

(** val ops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) graphOps **)

(** The spec's [GraphOps]: vertices and successors. *)
let ops h =
  { vertices = (fun g -> nodup (dec_eq h) g.verts); succs = (succs_of h) }

(** val pops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) predOps **)

(** The spec's [PredOps]: [preds_of]. *)
let pops =
  preds_of

(** val wops : 'a1 decEq -> ('a1, 'a2, ('a1, 'a2) arcgraph) weighted **)

(** The spec's [Weighted]: [wgt]. *)
let wops =
  wgt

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
module Make =
 functor (K:EqSig) ->
 struct
  (** val eq_dec : K.t -> K.t -> bool **)

  (** Equality of vertices: [K.equal]. *)
  let eq_dec x y =
    if K.equal x y then true else false

  (** val deceq : K.t decEq **)

  (** The spec's [DecEq]: [eq_dec]. *)
  let deceq =
    eq_dec

  (** The vertices. *)
  type elt = K.t

  (** A graph with edge weights of type [W]. An edge need not have a weight. *)
  type 'w graph = (K.t, 'w) arcgraph

  (** val empty : 'a1 graph **)

  (** The graph with no vertices. *)
  let empty =
    empty

  (** val add_vertex : K.t -> 'a1 graph -> 'a1 graph **)

  (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
      keeps its edges. *)
  let add_vertex =
    add_vertex

  (** val add_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  (** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
      vertex, [g] is unchanged. A new edge has no weight; an existing one
      keeps its own. *)
  let add_edge x =
    add_edge deceq x

  (** val add_weight : 'a1 -> K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
      replacing any weight it had. If [u] or [v] is not a vertex, [g] is
      unchanged. *)
  let add_weight x =
    add_weight deceq x

  (** val remove_vertex : K.t -> 'a1 graph -> 'a1 graph **)

  (** [remove_vertex v g]: [g] without [v] and every edge into or out of it.
      If [v] is not a vertex, nothing is removed. *)
  let remove_vertex x =
    remove_vertex deceq x

  (** val remove_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph **)

  (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
      vertices stay, and so does [v -> u]. If there is no such edge, nothing is
      removed. *)
  let remove_edge x =
    remove_edge deceq x

  (** val has_vertex : 'a1 graph -> K.t -> bool **)

  (** [has_vertex g v]: whether [v] is a vertex. *)
  let has_vertex g v =
    has_vertex deceq g v

  (** val has_edge : 'a1 graph -> K.t -> K.t -> bool **)

  (** [has_edge g u v]: whether [u -> v] is an edge. *)
  let has_edge g u v =
    has_edge deceq g u v

  (** val vertices_of : 'a1 graph -> K.t list **)

  (** The vertices, each once. *)
  let vertices_of g =
    (ops deceq).vertices g

  (** val succs_of : 'a1 graph -> K.t -> K.t list **)

  (** [succs_of g u]: the successors of [u], each once; [[]] if [u] is not a
      vertex. *)
  let succs_of g u =
    (ops deceq).succs g u

  (** val preds_of : 'a1 graph -> K.t -> K.t list **)

  (** [preds_of g v]: the predecessors of [v], each once; [[]] if [v] is not
      a vertex. *)
  let preds_of g v =
    preds (pops deceq) g v

  (** val weight_of : 'a1 graph -> K.t -> K.t -> 'a1 option **)

  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. *)
  let weight_of g u v =
    weight (wops deceq) g u v

  (** val edges_of : 'a1 graph -> (K.t * K.t) list **)

  (** The edges [(u, v)], each once: for each [u] in [vertices_of], its
      successors in turn. *)
  let edges_of g =
    edges (ops deceq) g

  (** val wedges_of : 'a1 graph -> ((K.t * K.t) * 'a1) list **)

  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  let wedges_of g =
    wedges (ops deceq) (wops deceq) g
 end
