(* See euler.mli. The algorithm is extracted from
   rocq-fungi/src/theory/algo/euler/Euler.v; this only builds its sets of
   vertices and its maps from them, from the order in the view. *)

module Make (G : View.S) = struct
    module Vset = View.Vertices (G)
    module Vmap = View.Vmap (G)
    module T    = Hierholzer.Trails (Vset) (Vmap) (G)

    let trail   = T.trail_of
    let circuit = T.circuit_of
end
