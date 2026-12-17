
type ('v, 'g) graphOps = { vertices : ('g -> 'v list);
                           succs : ('g -> 'v -> 'v list) }

type 'v decEq = 'v -> 'v -> bool

val edges : ('a1, 'a2) graphOps -> 'a2 -> ('a1 * 'a1) list

type ('v, 'g) predOps = 'g -> 'v -> 'v list

val preds : ('a1, 'a2) predOps -> 'a2 -> 'a1 -> 'a1 list

type ('v, 'g) graphCons = { gc_empty : 'g; gc_vertex : ('v -> 'g -> 'g);
                            gc_edge : ('v -> 'v -> 'g -> 'g) }

type ('v, 'g) graphRemove = 'v -> 'g -> 'g

type ('v, 'g) graphRemoveEdge = 'v -> 'v -> 'g -> 'g

type ('v, 'w, 'g) weighted = 'g -> 'v -> 'v -> 'w option

val weight : ('a1, 'a2, 'a3) weighted -> 'a3 -> 'a1 -> 'a1 -> 'a2 option

val wedges :
  ('a1, 'a3) graphOps -> ('a1, 'a2, 'a3) weighted -> 'a3 ->
  (('a1 * 'a1) * 'a2) list

type ('v, 'w, 'g) weightedCons = 'w -> 'v -> 'v -> 'g -> 'g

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

  val find_opt : key -> 'a1 t -> 'a1 option

  val bindings : 'a1 t -> (key * 'a1) list
 end

module Make :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  val keys : 'a1 M.t -> S.elt list

  val eq_dec : S.elt -> S.elt -> bool

  type 'w adj = { inc : S.t; out : S.t; edg : 'w M.t }

  val inc : 'a1 adj -> S.t

  val out : 'a1 adj -> S.t

  val edg : 'a1 adj -> 'a1 M.t

  type 'w graph = 'w adj M.t

  val noadj : 'a1 adj

  val has_vertex : 'a1 graph -> S.elt -> bool

  val outs : 'a1 graph -> S.elt -> S.t

  val ins : 'a1 graph -> S.elt -> S.t

  val wgt : 'a1 graph -> S.elt -> S.elt -> 'a1 option

  val has_edge : 'a1 graph -> S.elt -> S.elt -> bool

  val empty : 'a1 graph

  val add_vertex : S.elt -> 'a1 graph -> 'a1 graph

  val add_out : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  val add_in : S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  val link : 'a1 option -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  val add_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  val add_weight : 'a1 -> S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  val del_out : S.elt -> 'a1 graph -> S.elt -> 'a1 graph

  val del_in : S.elt -> 'a1 graph -> S.elt -> 'a1 graph

  val unlink : S.elt -> 'a1 graph -> 'a1 graph

  val remove_vertex : S.elt -> 'a1 graph -> 'a1 graph

  val remove_edge : S.elt -> S.elt -> 'a1 graph -> 'a1 graph

  val wkeys : 'a1 graph -> S.elt -> S.elt list

  val invb : 'a1 graph -> bool

  val ops : (S.elt, 'a1 graph) graphOps

  val pops : (S.elt, 'a1 graph) predOps

  val wops : (S.elt, 'a1, 'a1 graph) weighted

  val gcons : (S.elt, 'a1 graph) graphCons

  val wcons : (S.elt, 'a1, 'a1 graph) weightedCons

  val grem : (S.elt, 'a1 graph) graphRemove

  val grem_edge : (S.elt, 'a1 graph) graphRemoveEdge

  val deceq : S.elt decEq

  type elt = S.elt

  val weight_of : 'a1 graph -> S.elt -> S.elt -> 'a1 option

  val vertices_of : 'a1 graph -> S.elt list

  val succs_of : 'a1 graph -> S.elt -> S.elt list

  val preds_of : 'a1 graph -> S.elt -> S.elt list

  val edges_of : 'a1 graph -> (S.elt * S.elt) list

  val wedges_of : 'a1 graph -> ((S.elt * S.elt) * 'a1) list
 end
