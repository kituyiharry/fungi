(** The verified graph, from a vertex order alone.

    {!Adjgraph.Make} takes a set and a map separately, so it accepts a pair
    built from different orders, which its proofs do not cover. {!Make_ord}
    takes one order and builds both from it. *)

(** The verified adjacency-set graph over vertices [O.t]:

    {[
      module G = Ordgraph.Make_ord (String)

      let g = G.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
    ]}

    It has every operation of {!Adjgraph.Make}, described there. [S] is
    [Set.Make (O)] and [M] is [Map.Make (O)], so vertices, successors and
    predecessors are listed in increasing order.

    The proofs assume two things of [O.compare]: it is a total order, and it
    returns [0] only for vertices that are equal by [=]. A case-insensitive
    [compare] on strings breaks the second. To get such a graph, convert the
    vertices first, for example to lower case. *)
module Make_ord (O : Set.OrderedType) =
  Adjgraph.Make (Set.Make (O)) (Map.Make (O))
