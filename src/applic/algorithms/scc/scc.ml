(* See scc.mli. The algorithms are extracted from src/theory/algo/scc; this
   only builds their sets of vertices and maps from them, from the order in the
   view, and keeps the index of each vertex with the components. *)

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
