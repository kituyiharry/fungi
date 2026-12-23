(* See matching.mli. The algorithms are extracted from
   src/theory/algo/matching; this only builds their sets of vertices and maps
   from them, from the order in the view, the order of the weights from their
   [compare], and gives the results as OCaml's. *)

type 'a deficiency = { group : 'a list; successors : 'a list }

module type Bipartite = sig
    type elt
    type 'w graph
    val saturate : 'w graph -> elt list -> ((elt * elt) list, elt deficiency) result
    val hall : 'w graph -> elt list -> bool
end

module Bipartite (G : View.S) = struct
    module Vset = View.Vertices (G)
    module Vmap = View.Vmap (G)
    module H    = Marriage.Hall (Vset) (Vmap) (G)

    type elt = G.elt
    type 'w graph = 'w G.graph

    let saturate g ls = match H.saturate g ls with
        | Either.Left ms      -> Ok ms
        | Either.Right (s, t) -> Error { group = s; successors = t }

    let hall g ls = H.hall g ls
end

module type Score = sig
    type t
    val compare : t -> t -> int
end

module type Stable = sig
    type elt
    type score
    type 'w graph
    val stable : score graph -> proposers:elt list -> acceptors:elt list -> (elt * elt) list
end

module Stable (G : View.Weighted) (W : Score) = struct
    module Vset  = View.Vertices (G)
    module Vmap  = View.Vmap (G)
    module Order = struct
        type t = W.t
        let leb x y = W.compare x y <= 0
    end
    module S = Marriage.Stable (Order) (Vset) (Vmap) (G)

    type elt = G.elt
    type score = W.t
    type 'w graph = 'w G.graph

    let stable g ~proposers ~acceptors = S.stable g proposers acceptors
end
