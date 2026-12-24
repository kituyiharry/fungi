(** A directed graph with [int] vertices and [int] weights, with every
    algorithm applied: {!Ready.Directed} [(Int) (Int)], and {!Serde} for it.

    {[
      let g = Int_graph.(empty |> add_vertex 1 |> add_vertex 2 |> add_weight 5 1 2)
      let f = Int_graph.Flow.dinitz g ~source:1 ~sink:2    (* Ok: worth 5 *)
      let d = Int_graph.Serde.to_dot g
    ]} *)

include Ready.Directed (Int) (Int)

(** {!Fungi.Serde.Make}: to DOT and back. *)
module Serde = Serde.Make (Serde.Int) (Serde.Int) (G)
