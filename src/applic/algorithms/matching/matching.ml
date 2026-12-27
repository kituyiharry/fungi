(* See matching.mli. The algorithms are extracted from
   rocq-fungi/src/theory/algo/matching, and [maximum] from
   rocq-fungi/src/theory/algo/flow; this only builds their sets of vertices and
   maps from them, from the order in the view, the order of the weights from
   their [compare], and gives the results as OCaml's. *)

type 'a deficiency = { group : 'a list; successors : 'a list }

module type Bipartite = sig
    type elt
    type 'w graph
    val saturate : 'w graph -> elt list -> ((elt * elt) list, elt deficiency) result
    val maximum : 'w graph -> elt list -> (elt * elt) list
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

    (* The capacities of the unit network: [0] and [1], and the flows, no
       more than the number of vertices. *)
    module Unit = struct
        type t = int
        let zero = 0
        let one = 1
        let add = ( + )
        let leb = ( <= )
        let sub = ( - )
    end

    module FM = Maxflow.FlowMatching (Unit) (Vset) (Vmap)

    (* [max_matching] needs the vertices of [ls] to be vertices, each once
       (max_matching_spec, rocq-fungi/src/theory/algo/flow/FlowMatching.v). *)
    let maximum g ls =
        let vs = G.vertices_of g in
        let vset = Vset.of_list vs in
        let _, ls =
            List.fold_left (fun (seen, acc) l ->
                if Vset.mem l vset && not (Vset.mem l seen) then (Vset.add l seen, l :: acc) else (seen, acc))
              (Vset.empty, []) ls in
        FM.max_matching vs (G.succs_of g) (List.rev ls)
end

module type Score = Weight.Ordered

module type Stable = sig
    type elt
    type score
    type 'w graph
    val stable : score graph -> proposers:elt list -> acceptors:elt list -> (elt * elt) list
end

module Stable (G : View.Weighted) (W : Score) = struct
    module Vset  = View.Vertices (G)
    module Vmap  = View.Vmap (G)
    module Order = Weight.Leb (W)
    module S = Marriage.Stable (Order) (Vset) (Vmap) (G)

    type elt = G.elt
    type score = W.t
    type 'w graph = 'w G.graph

    let stable g ~proposers ~acceptors = S.stable g proposers acceptors
end

module type Online = sig
    type elt
    type 'w graph
    type 'w t
    val create : 'w graph -> elt list -> 'w t
    val graph : 'w t -> 'w graph
    val side : 'w t -> elt list
    val add_vertex : elt -> 'w t -> 'w t
    val add_edge : elt -> elt -> 'w t -> 'w t
    val add_left : elt -> 'w t -> 'w t
    val remove_vertex : elt -> 'w t -> 'w t
    val remove_edge : elt -> elt -> 'w t -> 'w t
    val remove_left : elt -> 'w t -> 'w t
    val matching : 'w t -> (elt * elt) list
    val size : 'w t -> int
end

module Online (G : Sigs.UndirectedSig) (Ord : Set.OrderedType with type t = G.elt) = struct
    type elt = G.elt
    type 'w graph = 'w G.graph

    module Vset = Set.Make (Ord)
    module Vmap = Map.Make (Ord)

    (* The capacities of the unit network, as in Bipartite. *)
    module Unit = struct
        type t = int
        let zero = 0
        let one = 1
        let add = ( + )
        let leb = ( <= )
        let sub = ( - )
    end

    module FM = Maxflow.FlowMatching (Unit) (Vset) (Vmap)
    module O = Maxflow.OnlineMatching (Vset) (G) (FM)

    type 'w t = 'w O.t

    let create = O.create
    let graph (m : 'w t) = m.O.graph
    let side (m : 'w t) = Vset.elements m.O.side
    let add_vertex = O.add_vertex
    let add_edge = O.add_edge
    let add_left = O.add_left
    let remove_vertex = O.remove_vertex
    let remove_edge = O.remove_edge
    let remove_left = O.remove_left
    let matching = O.matching
    let size m = List.length (O.matching m)
end
