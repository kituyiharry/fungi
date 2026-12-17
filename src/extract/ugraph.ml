
type __ = Obj.t
let __ = let rec f _ = Obj.repr f in Obj.repr f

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

module Make =
 functor (G:DirectedSig) ->
 struct
  type elt = G.elt

  type 'w graph = 'w G.graph

  (** val empty : 'a1 graph **)

  let empty =
    G.empty

  (** val add_vertex : G.elt -> 'a1 graph -> 'a1 graph **)

  let add_vertex =
    G.add_vertex

  (** val add_edge : G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  let add_edge u v g =
    G.add_edge v u (G.add_edge u v g)

  (** val add_weight : 'a1 -> G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  let add_weight w u v g =
    G.add_weight w v u (G.add_weight w u v g)

  (** val remove_vertex : G.elt -> 'a1 graph -> 'a1 graph **)

  let remove_vertex =
    G.remove_vertex

  (** val remove_edge : G.elt -> G.elt -> 'a1 graph -> 'a1 graph **)

  let remove_edge u v g =
    G.remove_edge v u (G.remove_edge u v g)

  (** val has_vertex : 'a1 graph -> G.elt -> bool **)

  let has_vertex =
    G.has_vertex

  (** val has_edge : 'a1 graph -> G.elt -> G.elt -> bool **)

  let has_edge =
    G.has_edge

  (** val weight_of : 'a1 graph -> G.elt -> G.elt -> 'a1 option **)

  let weight_of =
    G.weight_of

  (** val vertices_of : 'a1 graph -> G.elt list **)

  let vertices_of =
    G.vertices_of

  (** val neighbours_of : 'a1 graph -> G.elt -> G.elt list **)

  let neighbours_of g u =
    if has_vertex g u then G.succs_of g u else []

  (** val edges_from : G.elt list -> 'a1 G.graph -> (G.elt * G.elt) list **)

  let rec edges_from vs d =
    match vs with
    | [] -> []
    | u :: vs0 ->
      List.append (List.map (fun v -> (u, v)) (G.succs_of d u))
        (edges_from vs0 (G.remove_vertex u d))

  (** val edges_of : 'a1 graph -> (G.elt * G.elt) list **)

  let edges_of g =
    edges_from (vertices_of g) g

  (** val wedges_of : 'a1 graph -> ((G.elt * G.elt) * 'a1) list **)

  let wedges_of g =
    List.concat_map (fun e ->
      match weight_of g (fst e) (snd e) with
      | Some w -> (e, w) :: []
      | None -> []) (edges_of g)

  (** val to_directed : 'a1 graph -> 'a1 G.graph **)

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
 end
