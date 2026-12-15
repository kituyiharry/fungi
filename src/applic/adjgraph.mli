[@@@warning "-a"]
# 1 "src/extract/adjgraph.mli"

val app : 'a1 list -> 'a1 list -> 'a1 list

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

type 'v decEq = 'v -> 'v -> bool

val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list

type ('v, 'g) predOps = 'g -> 'v -> 'v list

val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list

type ('v, 'g) graphCons = { gc_empty : 'g; gc_vertex : ('v -> 'g -> 'g);
                            gc_edge : ('v -> 'v -> 'g -> 'g) }

type ('v, 'g) graphRemove = 'v -> 'g -> 'g

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

val weight : ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option

val wedges :
  ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
  (('a1 * 'a1) * 'a2) list

type ('v, 'w, 'g) weightedCons = 'w -> 'v -> 'v -> 'g -> 'g

module type Key =
 sig
  type t

  val eq_dec : t -> t -> bool
 end

module type SetSig =
 sig
  type elt

  type t

  val empty : t

  val add : elt -> t -> t

  val remove : elt -> t -> t

  val mem : elt -> t -> bool

  val elements : t -> elt list
 end

module type MapSig =
 sig
  type key

  type 'x t

  val empty : 'a1 t

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val find : key -> 'a1 t -> 'a1 option

  val keys : 'a1 t -> key list
 end

module Make :
 functor (K:Key) ->
 functor (S:SetSig with type elt = K.t) ->
 functor (M:MapSig with type key = K.t) ->
 sig
  type 'w adj = { inc : S.t; out : S.t; edg : 'w M.t }

  val inc : 'a1 adj -> S.t

  val out : 'a1 adj -> S.t

  val edg : 'a1 adj -> 'a1 M.t

  type 'w graph = 'w adj M.t

  val noadj : 'a1 adj

  val has_vertex : 'a1 graph -> K.t -> bool

  val outs : 'a1 graph -> K.t -> S.t

  val ins : 'a1 graph -> K.t -> S.t

  val wgt : 'a1 graph -> K.t -> K.t -> 'a1 option

  val has_edge : 'a1 graph -> K.t -> K.t -> bool

  val empty : 'a1 graph

  val add_vertex : K.t -> 'a1 graph -> 'a1 graph

  val add_out : 'a1 option -> K.t -> K.t -> 'a1 graph -> 'a1 graph

  val add_in : K.t -> K.t -> 'a1 graph -> 'a1 graph

  val link : 'a1 option -> K.t -> K.t -> 'a1 graph -> 'a1 graph

  val add_edge : K.t -> K.t -> 'a1 graph -> 'a1 graph

  val add_weight : 'a1 -> K.t -> K.t -> 'a1 graph -> 'a1 graph

  val del_out : K.t -> 'a1 graph -> K.t -> 'a1 graph

  val del_in : K.t -> 'a1 graph -> K.t -> 'a1 graph

  val unlink : K.t -> 'a1 graph -> 'a1 graph

  val remove_vertex : K.t -> 'a1 graph -> 'a1 graph

  val wkeys : 'a1 graph -> K.t -> K.t list

  val invb : 'a1 graph -> bool

  val ops : (K.t, 'a1 graph) graphOps

  val pops : (K.t, 'a1 graph) predOps

  val wops : (K.t, 'a1, 'a1 graph) weighted

  val gcons : (K.t, 'a1 graph) graphCons

  val wcons : (K.t, 'a1, 'a1 graph) weightedCons

  val grem : (K.t, 'a1 graph) graphRemove

  val deceq : K.t decEq

  val vertices_of : 'a1 graph -> K.t list

  val succs_of : 'a1 graph -> K.t -> K.t list

  val preds_of : 'a1 graph -> K.t -> K.t list

  val edges_of : 'a1 graph -> (K.t * K.t) list

  val wedges_of : 'a1 graph -> ((K.t * K.t) * 'a1) list
 end
