(* See acyclic.mli. The search is extracted from
   src/theory/algo/acyclic/FindCycle.v; this only builds its set of vertices from
   the order in the view. *)

(** Finding a cycle in a graph, directed or undirected:

    {[
      module Net   = Ordgraph.Make_ord (String)
      module Cycle = Acyclic.Make (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let t = Cycle.is_acyclic g                          (* true *)
      let c = Cycle.find_cycle (Net.add_edge "b" "a" g)   (* Some ["a"; "b"] *)
    ]}

    For an undirected graph, use [Ordgraph.Make_undirected (String)] for
    [Net]. *)
module Make (G : View.S) = struct
    module Vertices = Set.Make (struct type t = G.elt let compare = G.compare end)
    include Findcycle.Cycles (Vertices) (G)
end
