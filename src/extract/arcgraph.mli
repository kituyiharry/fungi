
val in_dec : ('a1 -> 'a1 -> bool) -> 'a1 -> 'a1 list -> bool

val nodup : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

type 'v decEq = 'v -> 'v -> bool

val dec_eq : 'a1 decEq -> 'a1 -> 'a1 -> bool

val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list

type ('v, 'g) predOps = 'g -> 'v -> 'v list

val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

val weight : ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option

val wedges :
  ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
  (('a1 * 'a1) * 'a2) list

type ('v, 'w) arcgraph = { verts : 'v list; arcs : ('v * 'v) list;
                           wts : (('v * 'v) * 'w) list }

val eqb : 'a1 decEq -> 'a1 -> 'a1 -> bool

val keep : 'a1 decEq -> 'a1 -> 'a1 -> bool

val has_vertex : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> bool

val has_edge : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> bool

val succs_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list

val preds_of : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 list

val wgt : 'a1 decEq -> ('a1, 'a2) arcgraph -> 'a1 -> 'a1 -> 'a2 option

val empty : ('a1, 'a2) arcgraph

val add_vertex : 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

val add_edge :
  'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

val add_weight :
  'a1 decEq -> 'a2 -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

val remove_vertex :
  'a1 decEq -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

val keep_arc : 'a1 decEq -> 'a1 -> 'a1 -> ('a1 * 'a1) -> bool

val remove_edge :
  'a1 decEq -> 'a1 -> 'a1 -> ('a1, 'a2) arcgraph -> ('a1, 'a2) arcgraph

val ops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) graphOps

val pops : 'a1 decEq -> ('a1, ('a1, 'a2) arcgraph) predOps

val wops : 'a1 decEq -> ('a1, 'a2, ('a1, 'a2) arcgraph) weighted

module type EqSig =
 sig
  type t

  val equal : t -> t -> bool
 end

module Make :
 functor (K:EqSig) ->
 sig
  val eq_dec : K.t -> K.t -> bool

  val deceq : K.t decEq

  type elt = K.t

  type 'w graph = (K.t, 'w) arcgraph

  val empty : 'a1 graph

  val add_vertex : K.t -> 'a1 graph -> 'a1 graph

  val add_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph

  val add_weight : 'a1 -> K.t -> K.t -> 'a1 graph -> 'a1 graph

  val remove_vertex : K.t -> 'a1 graph -> 'a1 graph

  val remove_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph

  val has_vertex : 'a1 graph -> K.t -> bool

  val has_edge : 'a1 graph -> K.t -> K.t -> bool

  val vertices_of : 'a1 graph -> K.t list

  val succs_of : 'a1 graph -> K.t -> K.t list

  val preds_of : 'a1 graph -> K.t -> K.t list

  val weight_of : 'a1 graph -> K.t -> K.t -> 'a1 option

  val edges_of : 'a1 graph -> (K.t * K.t) list

  val wedges_of : 'a1 graph -> ((K.t * K.t) * 'a1) list
 end
