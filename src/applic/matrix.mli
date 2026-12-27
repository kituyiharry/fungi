(** A graph as a square matrix, for algorithms that work by index, such as
    Floyd-Warshall.

    Index [i] stands for the [i]th vertex, and the cell at [i], [j] is the edge
    from the [i]th vertex to the [j]th:

    {v
                         get m i j    0         1                2
    a --3--> b --> c             0   NoEdge   Edge (Some 3)   NoEdge
                                 1   NoEdge   NoEdge          Edge None
                                 2   NoEdge   NoEdge          NoEdge
    v}

    Make one from a graph with {!Convert.Make_matrix}:

    {[
      module Net  = Ordgraph.Make_ord (String)
      module Conv = Convert.Make_matrix (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                   |> add_weight 3 "a" "b" |> add_weight 4 "b" "c")
      let m = Conv.to_matrix g
      let c = Matrix.get m 0 1  (* Edge (Some 3) *)
    ]}

    An algorithm reads cells with {!get}, and makes the next matrix with {!mapi}.
    This is Floyd-Warshall, for weights that are not negative:

    {[
      (* the shorter of the path so far and the one through k *)
      let through d k =
        Matrix.mapi (fun i j best ->
          match Matrix.get d i k, Matrix.get d k j, best with
          | Edge (Some x), Edge (Some y), Edge (Some z) when z <= x + y -> best
          | Edge (Some x), Edge (Some y), _ -> Edge (Some (x + y))
          | _ -> best) d

      let shortest m =
        let start = Matrix.mapi (fun i j c -> if i = j then Matrix.Edge (Some 0) else c) m in
        List.fold_left through start (List.init (Matrix.size m) Fun.id)

      let far = Matrix.get (shortest m) 0 2  (* Edge (Some 7) *)
    ]}

    A matrix never changes, and has no operation to add or remove a vertex or an
    edge: change the graph and make its matrix again. It is extracted from Rocq
    ([rocq-fungi/src/theory/model/Matrix.v]), over OCaml's [Array]. *)

(** A cell: no edge, or an edge with its weight. [Edge None] is an edge that has
    no weight. *)
type 'w cell = 'w Graphmatrix.cell =
    | NoEdge
    | Edge of 'w option

(** A matrix over vertices of type ['v], with edge weights of type ['w]. *)
type ('v, 'w) t

(** The number of vertices: indexes go from [0] to [size m - 1]. *)
val size : ('v, 'w) t -> int

(** The vertices, in the order of their indexes: [List.nth (vertices_of m) i] is
    the vertex of index [i]. *)
val vertices_of : ('v, 'w) t -> 'v list

(** [get m i j]: the edge from the [i]th vertex to the [j]th, in constant time;
    [NoEdge] if an index is too large. A negative index raises
    [Invalid_argument]. *)
val get : ('v, 'w) t -> int -> int -> 'w cell

(** [make vs f]: the matrix over the vertices [vs], with the cell [f u v] from [u]
    to [v]. [vs] must not have a vertex twice. For a graph, use
    {!Convert.Make_matrix}. *)
val make : 'v list -> ('v -> 'v -> 'w cell) -> ('v, 'w) t

(** [mapi f m]: the matrix over the same vertices, with [f i j c] in place of the
    cell [c] at [i], [j]. The weights may change type. [m] itself does not
    change. *)
val mapi : (int -> int -> 'a cell -> 'b cell) -> ('v, 'a) t -> ('v, 'b) t
