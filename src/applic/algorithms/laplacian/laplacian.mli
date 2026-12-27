(** The Laplacian of a graph.

    The Laplacian is the matrix [L = D - A]. [A] is the adjacency matrix of the
    graph: at [i], [j], the weight of the edge from the [i]th vertex to the
    [j]th, or [one] if it has no weight, or [zero] if there is no edge. [D] has
    the degree of each vertex on its diagonal: the sum of its row of [A]. So
    every row of [L] sums to zero.

    It is computed from the {!Matrix} of a graph, made with {!Convert}:

    {[
      module Net  = Ordgraph.Make_ord (String)
      module Conv = Convert.Make_matrix (Net)
      module L    = Laplacian.Make (Int)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                   |> add_weight 7 "a" "b" |> add_edge "a" "c")
      let m = Conv.to_matrix g
      let l = L.laplacian m
      (* the rows and columns are the vertices in the order of
         Matrix.vertices_of m: "a", "b", "c"
           [| [| 8; -7; -1 |];
              [| 0;  0;  0 |];
              [| 0;  0;  0 |] |] *)
    ]}

    {1 Directed or undirected}

    In a directed graph, the degree of a vertex adds up the edges that leave
    it: [L] is the Laplacian of the out-degrees. For that of the in-degrees,
    transpose the matrix first:
    [Matrix.mapi (fun i j _ -> Matrix.get m j i) m].

    The matrix of an undirected graph has each edge both ways, so its Laplacian
    is symmetric, and its columns sum to zero too. This is the usual Laplacian
    of a graph:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module Uconv = Convert.Make_matrix_undirected (Roads)

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let l = L.laplacian (Uconv.to_matrix r)   (* [| [| 3; -3 |]; [| -3; 3 |] |] *)
    ]}

    An edge from a vertex to itself adds to its degree and is subtracted
    again, so it does not change the Laplacian.

    {1 Numbers}

    The weights of the graph are the numbers of the Laplacian, of any module
    with [zero], [one], [add] and [sub]: OCaml's [Int] and [Float] are such
    modules. A graph without weights needs a weight type all the same:
    use [int], and each edge counts as [1].

    {1 What is proved}

    It is extracted from Rocq
    ([rocq-fungi/src/theory/algo/laplacian/GraphLaplacian.v]), where it is
    proved, for numbers that keep the laws of addition, as [Int] does, that:
    - the [j]th number of the [i]th row of [laplacian m] is [entry m i j];
    - each row sums to zero;
    - for a symmetric matrix, such as that of an undirected graph, the
      Laplacian is symmetric, and each column sums to zero;
    - each entry is that of the graph itself: on the diagonal, the sum of the
      edges that leave the vertex, less any edge to itself; elsewhere, minus
      the edge. Two representations of the same graph, such as adjacency sets
      and arc lists, have the same Laplacian, whatever the order of their
      successors.

    [Int] wraps around on overflow, and still keeps every law, so its results
    are right modulo [2^63]. [Float] rounds, so it does not: what is proved
    holds of what is computed, but a row of floats may sum to a tiny number
    rather than to [0.]. *)

(** Numbers: what the Laplacian needs of the weights. [Int] and [Float] are
    numbers. *)
module type Number = sig
    type t
    val zero : t
    val one  : t
    val add  : t -> t -> t
    val sub  : t -> t -> t
end

(** The Laplacian of a matrix with weights in [N]:

    {[
      module Conv = Convert.Make_matrix (Net)
      module L    = Laplacian.Make (Int)      (* or (Float) *)
      let l = L.laplacian (Conv.to_matrix g)
    ]} *)
module Make (N : Number) : sig
    (** [value c]: the number for a cell: [N.zero] for no edge, [N.one] for an
        edge that has no weight, and its weight for one that has. *)
    val value : N.t Matrix.cell -> N.t

    (** [degree m i]: the degree of the [i]th vertex: the sum of its row, in
        time linear in the number of vertices. *)
    val degree : ('v, N.t) Matrix.t -> int -> N.t

    (** [entry m i j]: the Laplacian at [i], [j]: on the diagonal, the degree
        of [i] less the cell at [i], [i]; elsewhere, minus the cell at [i],
        [j]. It adds up row [i]: for many entries, use {!laplacian}. *)
    val entry : ('v, N.t) Matrix.t -> int -> int -> N.t

    (** [laplacian m]: the Laplacian of [m]: [(laplacian m).(i).(j)] is
        [entry m i j]. Its rows and columns are the vertices in the order of
        [Matrix.vertices_of m]. It takes time and space in the square of the
        number of vertices, and adds up each row once. *)
    val laplacian : ('v, N.t) Matrix.t -> N.t array array
end
