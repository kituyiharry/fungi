(* See scc.mli. The algorithms are extracted from
   rocq-fungi/src/theory/algo/scc; this only builds their sets of vertices and
   maps from them, from the order in the view, and keeps the index of each
   vertex with the components. *)

module type S = sig
    type elt
    type 'w graph
    type t
    val tarjan : 'w graph -> t
    val kosaraju : 'w graph -> t
    val components : t -> elt list list
    val count : t -> int
    val component : t -> elt -> int option
    val members : t -> int -> elt list
    val same : t -> elt -> elt -> bool
    val condensation : t -> (int * int) list
end

module Make (G : View.S) = struct
    module Vset = View.Vertices (G)
    module Vmap = View.Vmap (G)
    module C    = Components.Components (Vset) (Vmap) (G)

    type elt = G.elt
    type 'w graph = 'w G.graph

    type t = {
        comps : elt list list;
        arr   : elt list array;
        index : int Vmap.t;
        dag   : (int * int) list Lazy.t;
    }

    let make g cs =
        let index = C.index cs in
        { comps = cs; arr = Array.of_list cs; index;
          dag = lazy (List.sort_uniq compare (C.condense g index)) }

    let tarjan g   = make g (C.tarjan g)
    let kosaraju g = make g (C.kosaraju g)

    let components t = t.comps
    let count t = Array.length t.arr
    let component t v = Vmap.find_opt v t.index

    let members t i =
        if 0 <= i && i < Array.length t.arr then t.arr.(i)
        else invalid_arg "Scc.members: no such component"

    let same t u v = match component t u, component t v with
        | Some i, Some j -> i = j
        | _ -> false

    let condensation t = Lazy.force t.dag
end

module type Online = sig
    type elt
    type 'w graph
    type 'w t
    val empty : 'w t
    val of_graph : 'w graph -> 'w t
    val graph : 'w t -> 'w graph
    val add_vertex : elt -> 'w t -> 'w t
    val add_edge : elt -> elt -> 'w t -> 'w t
    val add_weight : 'w -> elt -> elt -> 'w t -> 'w t
    val remove_vertex : elt -> 'w t -> 'w t
    val remove_edge : elt -> elt -> 'w t -> 'w t
    val connected : 'w t -> elt -> elt -> bool
    val representative : 'w t -> elt -> elt option
    val count : 'w t -> int
end

module Online (G : Sigs.UndirectedSig) (Ord : Set.OrderedType with type t = G.elt) = struct
    type elt = G.elt
    type 'w graph = 'w G.graph

    module Vertex = struct
        type t = G.elt
        let compare = Ord.compare
        let equal x y = Ord.compare x y = 0
    end

    module C = Components.Connectivity (G) (Vertex) (Disjoint.Make (Vertex) (Map.Make (Vertex)) (Parray))

    type 'w t = 'w C.t

    let empty = C.empty
    let of_graph = C.of_graph
    let graph (c : 'w t) = c.C.graph
    let add_vertex = C.add_vertex
    let add_edge = C.add_edge
    let add_weight = C.add_weight
    let remove_vertex = C.remove_vertex
    let remove_edge = C.remove_edge
    let connected = C.connected
    let representative = C.representative
    let count = C.count
end
