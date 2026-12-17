(* A summary of how to use the functor is above it. The full documentation, with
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
