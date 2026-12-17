(* A summary of how to use each functor is above it. The full documentation, with
   what is proved, is in convert.mli. *)

(** Conversions between adjacency sets [Adj] and arc lists [Arc]. Usage:

    {[
      module Net  = Ordgraph.Make_ord (String)
      module Arcs = Arcgraph.Make (String)
      module Conv = Convert.Make (Net) (Arcs)

      let g    = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let arcs = Conv.adj_to_arc g     (* adjacency sets to arc lists *)
      let back = Conv.arc_to_adj arcs  (* arc lists to adjacency sets *)
    ]}

    Both give the same graph: its vertices, edges and weights. *)
module Make
    (Adj : Adjarc.DirectedSig)
    (Arc : Adjarc.DirectedSig with type elt = Adj.elt) =
    Adjarc.Make (Adj) (Arc)

(** Conversions between a graph [G], of either kind, and its matrix. Usage:

    {[
      module Net  = Ordgraph.Make_ord (String)
      module Conv = Convert.Make_matrix (Net)

      let g    = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let m    = Conv.to_matrix g   (* Matrix.get m 0 1 is Edge (Some 3) *)
      let back = Conv.of_matrix m
    ]}

    For arc lists, use [Arcgraph.Make (String)] for [Net]. *)
module Make_matrix (G : Adjarc.DirectedSig) =
    Graphmatrix.Conversions (Matrix) (G)

(** Conversions between an undirected graph [U] and its matrix. Usage:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module Conv  = Convert.Make_matrix_undirected (Roads)

      let r    = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let m    = Conv.to_matrix r               (* get m 0 1 = get m 1 0 = Edge (Some 3) *)
      let back = Conv.of_matrix Int.equal m     (* Some graph, as m is symmetric *)
    ]}

    For arc lists, use [Ugraph.Make (Arcgraph.Make (String))] for [Roads]. *)
module Make_matrix_undirected (U : Graphmatrix.UndirectedSig) =
    Graphmatrix.UndirectedConversions (Matrix) (U)
