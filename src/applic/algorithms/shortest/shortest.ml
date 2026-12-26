(* Shortest paths from a vertex: the algorithms of Singlesource, extracted
   from src/theory/algo/path, applied to the structures the caller chooses.
   See shortest.mli. *)

module type Weight = Weight.S

module type Heap = Span.Heap

module type S = sig
    type elt
    type weight
    type 'w graph
    type tree
    type error =
        | Negative_edge of elt * elt
        | Negative_cycle of elt list
    val dijkstra : weight graph -> elt -> (tree, error) result
    val bellman_ford : weight graph -> elt -> (tree, error) result
    val source : tree -> elt
    val path : tree -> elt -> elt list option
    val distance : tree -> elt -> weight option
    val distances : tree -> (elt * weight) list
end

module Make_with (G : View.Weighted) (W : Weight) (H : Heap) = struct
    type elt = G.elt
    type weight = W.t
    type 'w graph = 'w G.graph

    type error =
        | Negative_edge of elt * elt
        | Negative_cycle of elt list

    (* what the extracted functors take: an equality on the vertices, the
       weights with their order as [leb], the pairs of a distance and a
       vertex ordered by the distance, a heap of them, and a set and a map of
       vertices *)
    module V = struct
        type t = G.elt
        let equal x y = G.compare x y = 0
    end

    module Wt = Weight.Monoid (W)

    module Q = Singlesource.QOrder (Wt) (V)
    module Hq = H (Q)
    module M = View.Vmap (G)
    module P = Singlesource.SingleSource (Wt) (V) (View.Vertices (G)) (M) (Q) (Hq) (G)

    type tree = P.tree

    let dijkstra g s =
        match P.dijkstra g s with
        | Either.Left r -> Ok r
        | Either.Right (u, v) -> Error (Negative_edge (u, v))

    let bellman_ford g s =
        match P.bellman_ford g s with
        | Either.Left r -> Ok r
        | Either.Right c -> Error (Negative_cycle c)

    let source = P.source
    let path r t = Option.map fst (P.path r t)
    let distance = P.distance
    let distances (r : tree) = List.map (fun (v, ((w, _), _)) -> (v, w)) (M.bindings (snd r))
end

module Make (G : View.Weighted) (W : Weight) = Make_with (G) (W) (Fibheap.Make)

(* Shortest paths between every two vertices: the algorithms of Allpairs, the
   same way. *)
module All = struct
    module type Weight = Weight.Group

    module type S = sig
        type elt
        type weight
        type 'w graph
        type table
        type error = Negative_cycle of elt list
        val floyd_warshall : weight graph -> (table, error) result
        val johnson : weight graph -> (table, error) result
        val path : table -> elt -> elt -> elt list option
        val distance : table -> elt -> elt -> weight option
        val distances : table -> elt -> (elt * weight) list
    end

    module Make_with (G : View.Weighted) (W : Weight) (H : Heap) = struct
        type elt = G.elt
        type weight = W.t
        type 'w graph = 'w G.graph

        type error = Negative_cycle of elt list

        module V = struct
            type t = G.elt
            let equal x y = G.compare x y = 0
        end

        module Wt = Weight.Path_group (W)

        module Q = Singlesource.QOrder (Wt) (V)
        module Hq = H (Q)
        module M = View.Vmap (G)
        module P = Allpairs.AllPairs (Wt) (V) (View.Vertices (G)) (M) (Q) (Hq) (G)

        type table = P.table

        let result = function
            | Either.Left tb -> Ok tb
            | Either.Right c -> Error (Negative_cycle c)

        let floyd_warshall g = result (P.floyd_warshall g)
        let johnson g = result (P.johnson g)
        let path tb s t = Option.map fst (P.path tb s t)
        let distance = P.distance
        let distances (tb : table) s = List.map (fun (v, ((w, _), _)) -> (v, w)) (M.bindings (P.F.row tb s))
    end

    module Make (G : View.Weighted) (W : Weight) = Make_with (G) (W) (Fibheap.Make)
    module type Online = sig
        type elt
        type weight
        type 'w graph
        type t
        val empty : t
        val of_graph : weight graph -> t
        val graph : t -> weight graph
        val add_vertex : elt -> t -> t
        val add_edge : elt -> elt -> t -> t
        val add_weight : weight -> elt -> elt -> t -> t
        val remove_vertex : elt -> t -> t
        val remove_edge : elt -> elt -> t -> t
        val path : t -> elt -> elt -> elt list option
        val distance : t -> elt -> elt -> weight option
        val negative_cycle : t -> elt list option
    end

    module Online (G : Sigs.DirectedSig) (Ord : Set.OrderedType with type t = G.elt) (W : Weight) = struct
        type elt = G.elt
        type weight = W.t
        type 'w graph = 'w G.graph

        module V = struct
            type t = G.elt
            let equal x y = Ord.compare x y = 0
        end

        module Wt = Weight.Path_group (W)
        module M = Map.Make (Ord)
        module F = Allpairs.Floyd (Wt) (V) (M)
        module O = Allpairs.OnlinePaths (Wt) (V) (M) (G) (F)

        type t = O.t

        let empty = O.empty
        let of_graph = O.of_graph
        let graph (p : t) = p.O.graph
        let add_vertex = O.add_vertex
        let add_edge = O.add_edge
        let add_weight = O.add_weight
        let remove_vertex = O.remove_vertex
        let remove_edge = O.remove_edge
        let path p s t = Option.map fst (O.path p s t)
        let distance = O.distance
        let negative_cycle = O.negative_cycle
    end
end
