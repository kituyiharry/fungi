(** A directed graph with [string] vertices and [float] weights, with every
    algorithm applied: {!Ready.Directed} [(String) (Float)], and {!Serde} for
    it.

    {[
      let g = String_graph.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B")
      let t = Result.get_ok (String_graph.Shortest.dijkstra g "A")
      let p = String_graph.Shortest.path t "B"     (* Some ["A"; "B"] *)
    ]}

    [float] weights are added with rounding, which the proofs do not model:
    for exact sums, such as amounts of money, use {!Ready.Directed} with
    [Int] or Zarith's [Z] or [Q]. *)

include Ready.Directed (String) (Float)

(** {!Fungi.Serde.Make}: to DOT and back. *)
module Serde = Serde.Make (Serde.String) (Serde.Float) (G)
