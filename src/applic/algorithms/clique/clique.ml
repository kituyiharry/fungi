(* See clique.mli. The search is extracted from
   rocq-fungi/src/theory/algo/clique/Clique.v; this only builds its sets of
   vertices and its maps from them, from the order in the view. *)

module Make (G : View.S) = struct
    module Vset = View.Vertices (G)
    module Vmap = View.Vmap (G)
    module C    = Bronkerbosch.Cliques (Vset) (Vmap) (G)

    let cliques       = C.cliques
    let cliques_pivot = C.cliques_pivot
end
