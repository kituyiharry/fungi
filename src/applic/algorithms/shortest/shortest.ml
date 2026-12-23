(* Shortest paths from a vertex: the algorithms of Singlesource, extracted
   from src/theory/algo/path, applied to the structures the caller chooses.
   See shortest.mli. *)

module type Weight = Span.Weight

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

    module Wt = struct
        type t = W.t
        let zero = W.zero
        let add = W.add
        let leb x y = W.compare x y <= 0
    end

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
    module type Weight = sig
        include Weight
        val sub : t -> t -> t
    end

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

        module Wt = struct
            type t = W.t
            let zero = W.zero
            let add = W.add
            let leb x y = W.compare x y <= 0
            let sub = W.sub
        end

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
end
