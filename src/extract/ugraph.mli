
type __ = Obj.t

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



module type DirectedSig =
 sig
  type elt

  type 'x graph

  val eq_dec : elt -> elt -> bool

  val empty : 'a1 graph

  val add_vertex : elt -> 'a1 graph -> 'a1 graph

  val add_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  val add_weight : 'a1 -> elt -> elt -> 'a1 graph -> 'a1 graph

  val remove_vertex : elt -> 'a1 graph -> 'a1 graph

  val remove_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  val has_vertex : 'a1 graph -> elt -> bool

  val has_edge : 'a1 graph -> elt -> elt -> bool

  val vertices_of : 'a1 graph -> elt list

  val succs_of : 'a1 graph -> elt -> elt list

  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option
 end

module Make :
 functor (G:DirectedSig) ->
 sig
  type elt = G.elt

  type 'x graph

  val empty : 'a1 graph

  val add_vertex : elt -> 'a1 graph -> 'a1 graph

  val add_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  val add_weight : 'a1 -> elt -> elt -> 'a1 graph -> 'a1 graph

  val remove_vertex : elt -> 'a1 graph -> 'a1 graph

  val remove_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  val has_vertex : 'a1 graph -> elt -> bool

  val has_edge : 'a1 graph -> elt -> elt -> bool

  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option

  val vertices_of : 'a1 graph -> elt list

  val neighbours_of : 'a1 graph -> elt -> elt list

  val edges_of : 'a1 graph -> (elt * elt) list

  val wedges_of : 'a1 graph -> ((elt * elt) * 'a1) list

  val to_directed : 'a1 graph -> 'a1 G.graph
 end
