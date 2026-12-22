(* See toposort.mli. The sort is extracted from
   src/theory/algo/toposort/TopoSort.v; this only builds its set of vertices
   from the order in the view, and gives its result as a [result]. *)

module Make (G : View.S) = struct
    module T = Topological.TopoSort (View.Vertices (G)) (G)

    let sort g =
        match T.toposort g with
        | Topological.Sorted l -> Ok l
        | Topological.Cyclic c -> Error c

    let order  = T.order
    let is_dag = T.is_dag
end
