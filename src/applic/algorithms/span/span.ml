(* Minimum spanning trees: the algorithms of Spanning, extracted from
   src/theory/algo/span, applied to the structures the caller chooses. See
   span.mli. *)

module type Weight = sig
    type t
    val zero : t
    val add : t -> t -> t
    val compare : t -> t -> int
end

module type S = sig
    type elt
    type weight
    type 'w graph
    type edge = (elt * elt) * weight
    val kruskal : weight graph -> edge list
    val prim : weight graph -> elt -> edge list
    val cost : edge list -> weight
    val edges : weight graph -> edge list
end

module type Union_find = sig
    type elt
    type t
    val empty : t
    val add : elt -> t -> t
    val mem : elt -> t -> bool
    val find : elt -> t -> elt option
    val union : elt -> elt -> t -> t
    val same : elt -> elt -> t -> bool
    val compress : elt -> t -> t
    val elements : t -> elt list
    val count : t -> int
    val depth : elt -> t -> int
    val invb : t -> bool
end

module type Heap = functor (E : Fibheap.ElemSig) -> sig
    type t
    val empty : t
    val insert : E.t -> t -> t
    val find_min : t -> E.t option
    val delete_min : t -> (E.t * t) option
    val elements : t -> E.t list
end

module Make_with
    (G : View.Weighted) (W : Weight) (U : Union_find with type elt := G.elt) (H : Heap) = struct
    type elt = G.elt
    type weight = W.t
    type 'w graph = 'w G.graph
    type edge = (elt * elt) * weight

    (* what the extracted functors take: an equality on the vertices, the
       weights with their order as [leb], the edges by weight, and a heap of
       them *)
    module V = struct
        type t = G.elt
        let equal x y = G.compare x y = 0
    end

    module Wt = struct
        type t = W.t
        let zero = W.zero
        let add = W.add
        let leb x y = W.compare x y <= 0
    end

    module E = Spanning.EdgeOrder (Wt) (V)
    module Q = H (E)
    module K = Spanning.Kruskal (Wt) (V) (U) (E) (Q) (G)
    module P = Spanning.Prim (Wt) (V) (View.Vertices (G)) (E) (Q) (G)

    let kruskal = K.kruskal
    let cost = K.cost
    let edges = K.wedges_of

    let prim g s =
        match G.kind with
        | View.Undirected -> P.prim g s
        | View.Directed   -> invalid_arg "Span.prim: the graph is directed"
end

module Make (G : View.Weighted) (W : Weight) = struct
    module Vertex = struct
        type t = G.elt
        let compare = G.compare
        let equal x y = G.compare x y = 0
    end

    include Make_with (G) (W) (Disjoint.Make (Vertex) (Map.Make (Vertex)) (Parray)) (Fibheap.Make)
end
