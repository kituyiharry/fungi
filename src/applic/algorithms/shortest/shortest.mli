(** Shortest paths from a vertex: Dijkstra's algorithm and Bellman-Ford;
    and between every two vertices: Floyd-Warshall and Johnson's algorithm
    ({!All}).

    A walk goes from vertex to vertex along edges, and costs the sum of their
    weights. A shortest walk from [s] to [t] is one that costs no more than
    any other.

    {[
      module Roads = Ordgraph.Make_ord (String)
      module P     = Shortest.Make (Roads) (Int)

      (* a -> b of 4, a -> c of 1, c -> b of 2, b -> d of -2 *)
      let g = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                     |> add_vertex "d" |> add_weight 4 "a" "b" |> add_weight 1 "a" "c"
                     |> add_weight 2 "c" "b" |> add_weight (-2) "b" "d")

      let r  = P.dijkstra g "a"          (* Error (Negative_edge ("b", "d")) *)
      let t  = Result.get_ok (P.bellman_ford g "a")
      let p  = P.path t "d"              (* Some ["a"; "c"; "b"; "d"] *)
      let d  = P.distance t "d"          (* Some 1 *)
    ]}

    {1 What they give}

    Both give the same {!S.tree}, from which {!S.path} reads a shortest walk to
    any vertex, from the start, and {!S.distance} its cost. A vertex that no
    walk from the start reaches has neither: its distance is infinite. The
    start has the walk [[s]], of cost [zero], even if it is not a vertex of
    the graph. An edge with no weight ([weight_of] gives [None]) is left out.
    In an undirected graph, each edge can be taken either way.

    Each fails in its own way, as an [Error]:

    - {b Dijkstra's algorithm} needs every weight to be at least [zero]. If
      one is not, it gives such an edge, as {!S.Negative_edge}, and nothing
      else.
    - {b Bellman-Ford} takes any weights. If a closed walk of negative cost
      can be reached from the start, going round it again and again makes
      walks as cheap as you like, and no walk is shortest. Then it gives such
      a closed walk, as {!S.Negative_cycle}: its vertices, the first one again
      at the end. In an undirected graph, an edge of negative weight is one,
      there and back.

    {1 Which walk}

    Among the shortest walks to a vertex, the one given has the fewest
    edges. So it never goes round a closed walk of cost [zero]. Where two such
    walks are left, which one depends on the order of the edges.

    {1 Weights}

    The weights are any type that can be added and compared, {!module-type-Weight}, such
    as [Int] or [Float]. Infinity is not a weight: a vertex that is not
    reached has no distance, [None].

    {1 Choosing the structures}

    Dijkstra's algorithm keeps the vertices it may settle next in a heap.
    {!Make} uses the verified {!Fibheap}, and a [Set] and a [Map] of vertices.
    {!Make_with} takes a heap of your own: [Shortest.Make_with (G) (Int)
    (Fibheap.Make)] is {!Make}. A vertex that comes nearer is put in the heap
    again, and what is left of it behind is dropped when it comes out: the
    heap needs no [decrease].

    {1 What is proved}

    The algorithms are extracted from Rocq ([rocq-fungi/src/theory/algo/path/]).
    For every graph whose {!View.Weighted} keeps its laws, every heap that keeps
    its, and weights whose order is total and whose sums keep it, strictly
    ([x + z <= y + z] only if [x <= y]):

    - {b A path is a shortest walk.} {!S.path} gives a walk of the graph from
      the start, and no walk to the same vertex costs less.
    - {b Every vertex reached has a path}, and no other.
    - {b The distance is the cost of the path.}
    - {b Dijkstra's algorithm fails exactly when an edge weighs less than
      [zero]}, and the edge it gives does.
    - {b Bellman-Ford fails exactly when the start reaches a closed walk of
      negative cost}, and the list it gives is such a walk, from a vertex
      that the start reaches. It is checked before it is given, and if the
      check failed, the list would be empty; that it never does is not
      proved, and the tests have never seen it.
    - {b Both give the same distances} where both give a tree.

    How: each algorithm only lowers a distance along an edge, so each
    distance is the cost of a walk, read back along the predecessors. When
    no edge leads anywhere more cheaply, every walk costs at least the
    distance at its end, by induction along it. Dijkstra's algorithm is
    there when its heap is empty, as each vertex it settles is as near as it
    will get; Bellman-Ford when a round over the edges changes nothing, which
    happens within as many rounds as there are vertices, unless there is a
    closed walk of negative cost.

    [Int] keeps the laws of the weights as long as no cost overflows. [Float]
    does not, as its sums round: then the proofs are about what is computed.

    {1 Compared with [Graph]}

    [Fungi_legacy.Graph] has [dijkstra], [bellmanford] and [astar], over its own graphs,
    with [Axiom] adding infinities to the weights. It gives one walk, to one
    target, as each vertex with its distance, and [[]] if the target can't
    be reached; its [bellmanford] gives instead the edges of a closed walk
    of negative cost, if the start reaches one. They are not proved, but
    [test/graph/shortest_tests.ml] checks them against this module on every
    pair of vertices. Tests found them wrong before: [dijkstra] gave a walk
    of infinite distances to a vertex it could not reach, [bellmanford]
    raised [Failure] both there and for a closed walk of negative cost,
    [astar] added the guess twice, and the nearest vertex was found by a
    scan of every vertex.

    {1 Cost}

    Dijkstra's algorithm takes time [O((n + m) log m)] for [n] vertices and
    [m] edges with {!Fibheap}, as each edge puts at most one pair in the heap.
    Bellman-Ford takes [O(n m log n)]: at most [n] rounds over the edges,
    each looking up a [Map]. An undirected graph lists each edge twice, once
    from each end. *)

(** {1 Weights} *)

(** What the algorithms need of the weights: a sum, and a total order that
    sums keep, {!module-Weight.module-type-S}. OCaml's [Int] and [Float] are such modules as they
    are. *)
module type Weight = Weight.S

(** A persistent heap, least first, as {!Fibheap.Make} gives: see
    {!Span.Heap}. *)
module type Heap = Span.Heap

(** {1 The algorithms} *)

(** What {!Make} and {!Make_with} give. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The weights. *)
    type weight

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** The shortest walks from a start: for each vertex reached, its distance
        and the vertex before it. *)
    type tree

    (** Why there is no tree. *)
    type error =
        | Negative_edge of elt * elt
            (** [(u, v)]: an edge [u -> v] of weight below [zero], which
                Dijkstra's algorithm can't take. *)
        | Negative_cycle of elt list
            (** A closed walk of negative cost that the start reaches, as its
                vertices, the first one again at the end. *)

    (** [dijkstra g s]: the shortest walks from [s] in [g], by Dijkstra's
        algorithm; [Error (Negative_edge (u, v))] if the edge [u -> v] weighs
        less than [zero]. *)
    val dijkstra : weight graph -> elt -> (tree, error) result

    (** [bellman_ford g s]: the shortest walks from [s] in [g], by
        Bellman-Ford; [Error (Negative_cycle c)] if [s] reaches a closed walk
        [c] of negative cost. *)
    val bellman_ford : weight graph -> elt -> (tree, error) result

    (** The start. *)
    val source : tree -> elt

    (** [path r t]: a shortest walk from the start to [t], as its vertices,
        the start first and [t] last; [None] if no walk reaches [t]. *)
    val path : tree -> elt -> elt list option

    (** [distance r t]: the cost of a shortest walk from the start to [t];
        [None] if no walk reaches [t]. *)
    val distance : tree -> elt -> weight option

    (** Every vertex reached, with its distance, in the order of the
        vertices. *)
    val distances : tree -> (elt * weight) list
end

(** {1 Making them} *)

(** The algorithms over the graphs of [G], with weights [W], and heaps made
    by [H], which is given the pairs of a distance and a vertex. *)
module Make_with (G : View.Weighted) (W : Weight) (H : Heap)
    : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph

(** The algorithms over the graphs of [G], with weights [W], and {!Fibheap}. *)
module Make (G : View.Weighted) (W : Weight)
    : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph

(** {1 Between every two vertices} *)

(** Shortest paths between every two vertices: Floyd-Warshall and Johnson's
    algorithm.

    {[
      module A = Shortest.All.Make (Roads) (Int)

      let tb = Result.get_ok (A.johnson g)   (* g as above *)
      let p  = A.path tb "c" "d"              (* Some ["c"; "b"; "d"] *)
      let d  = A.distance tb "c" "d"          (* Some 0 *)
      let n  = A.distance tb "d" "a"          (* None *)
    ]}

    Both give the same {!All.S.table}: for each vertex [s], the tree of its
    shortest walks, as {!Shortest.S.tree} has for one start. {!All.S.path} and
    {!All.S.distance} read it as {!Shortest.S.path} and {!Shortest.S.distance}
    do, with the start as one more argument. The same holds of them, for
    each start: a vertex that [s] does not reach has neither, [s] itself
    has [[s]] at [zero], the walk given has the fewest edges among the
    shortest.

    Both fail the same way, with {!All.S.Negative_cycle}: a closed walk of
    negative cost, anywhere in the graph, as its vertices, the first one
    again at the end. Then the shortest walks from the vertices that reach
    it are not defined.

    {1 Which one}

    - {b Floyd-Warshall} takes time [O(n{^ 3} log n)] for [n] vertices, the
      [log n] for the [Map] of each row, whatever the number of edges: for
      graphs with many edges.
    - {b Johnson's algorithm} takes time [O(n m log m)] for [m] edges: it
      runs Bellman-Ford once, from a vertex it adds, with an edge of weight
      [zero] to every other, to give each vertex [v] a weight [h v]. Then
      each edge [u -> v] of weight [w] weighs [w + h u - h v], which is at
      least [zero], and Dijkstra's algorithm runs from every vertex. For
      graphs with few edges.

    {1 Weights}

    Johnson's algorithm subtracts weights: {!All.Weight} is {!Shortest.Weight}
    with [sub], which [Int] and [Float] have.

    {1 What is proved}

    As for {!Shortest}, from Rocq ([rocq-fungi/src/theory/algo/path/Floyd.v],
    [Johnson.v], [All.v]), with the laws there, and with [sub] undoing [add]
    ([sub x y + y = x]), which [Int] keeps even when a sum overflows:

    - {b A path is a shortest walk}, from every start.
    - {b There is a path from [s] to [t] exactly when a walk from [s] reaches
      [t].}
    - {b The distance is the cost of the path.}
    - {b Each fails exactly when some closed walk costs less than [zero]},
      and the list it gives is one. It is checked before it is given, and
      if the check failed, the list would be empty; that it never does is
      not proved, and the tests have never seen it.
    - {b Both give the same distances}, and the same as
      {!Shortest.S.bellman_ford} from each vertex.

    How: Floyd-Warshall lets each vertex [x] in turn be a pivot, and every
    row that reaches [x] then takes the walks through [x] that are cheaper.
    Once the pivots [K] are done, each row has every vertex at most as far
    as every walk to it whose vertices in between are in [K], and that
    repeats no vertex. With no closed walk of negative cost, every walk can
    be cut down to one that repeats no vertex and costs no more, so in the
    end each row is a shortest-path tree; and a closed walk of negative cost
    has one in it that repeats no vertex, so in the end a vertex reaches
    itself at less than [zero], which the algorithm checks for. Johnson's
    algorithm: along a walk from [s] to [t] the new weights add up to its
    cost plus [h s - h t], the same for every walk from [s] to [t], so the
    trees of Dijkstra's algorithm, with [h t - h s] added to each distance,
    are shortest-path trees for the weights as they were.

    {1 Compared with [Graph]}

    [Fungi_legacy.Graph] has [floydwarshall], with [Axiom]'s infinities, over arrays:
    faster, but not proved; [test/graph/shortest_tests.ml] checks it against
    this module. Its [johnsons] only gives the new weights, not the
    distances. *)
module All : sig
    (** {!Shortest.Weight}, with [sub x y], [x - y]: {!module-Weight.module-type-Group}. *)
    module type Weight = Weight.Group

    (** What {!Make} and {!Make_with} give. *)
    module type S = sig
        (** The vertices. *)
        type elt

        (** The weights. *)
        type weight

        (** The graphs, with weights of type ['w]. *)
        type 'w graph

        (** The shortest walks from every vertex: for each, the tree of its
            shortest walks. *)
        type table

        (** Why there is no table. *)
        type error =
            | Negative_cycle of elt list
                (** A closed walk of negative cost, as its vertices, the first
                    one again at the end. *)

        (** [floyd_warshall g]: the shortest walks between every two vertices
            of [g], by Floyd-Warshall; [Error (Negative_cycle c)] if [c] is
            a closed walk of negative cost. *)
        val floyd_warshall : weight graph -> (table, error) result

        (** [johnson g]: the same, by Johnson's algorithm. *)
        val johnson : weight graph -> (table, error) result

        (** [path tb s t]: a shortest walk from [s] to [t], as its vertices,
            [s] first and [t] last; [None] if no walk from [s] reaches
            [t]. *)
        val path : table -> elt -> elt -> elt list option

        (** [distance tb s t]: the cost of a shortest walk from [s] to [t];
            [None] if no walk from [s] reaches [t]. *)
        val distance : table -> elt -> elt -> weight option

        (** [distances tb s]: every vertex that [s] reaches, with its
            distance, in the order of the vertices. *)
        val distances : table -> elt -> (elt * weight) list
    end

    (** The algorithms over the graphs of [G], with weights [W], and heaps
        made by [H], for Johnson's algorithm. *)
    module Make_with (G : View.Weighted) (W : Weight) (H : Heap)
        : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph

    (** The algorithms over the graphs of [G], with weights [W], and
        {!Fibheap}. *)
    module Make (G : View.Weighted) (W : Weight)
        : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph
    (** {1 Shortest paths, online}

        A graph and its shortest paths between every two vertices, kept up to
        date as it changes: a new edge, or a lighter one, updates every distance
        in [O(V^2)], where {!S.floyd_warshall} would take [O(V^3)] again. The
        code is extracted from rocq-fungi/src/theory/algo/path/OnlinePaths.v,
        where it is proved against Floyd-Warshall. *)

    module type Online = sig
        (** The vertices. *)
        type elt

        (** The weights, which can be less than zero. *)
        type weight

        (** The graphs, with weights of type ['w]. *)
        type 'w graph

        (** A graph, and its shortest paths; or a closed walk that costs less
            than zero. *)
        type t

        (** The graph with no vertices. *)
        val empty : t

        (** [of_graph g]: [g], with its shortest paths, by Floyd-Warshall
            ({!S.floyd_warshall}), in time [O(V^3)]. *)
        val of_graph : weight graph -> t

        (** The graph. *)
        val graph : t -> weight graph

        (** [add_vertex v p]: [p] with the vertex [v]: no distance changes. *)
        val add_vertex : elt -> t -> t

        (** [add_edge u v p]: [p] with the edge [u -> v], which no path uses
            until it has a weight. *)
        val add_edge : elt -> elt -> t -> t

        (** [add_weight w u v p]: [p] with the weight [w] on [u -> v]. A new
            edge, or a lighter one, updates every distance in [O(V^2)]: the
            distance from [i] to [j] is the least of what it was and
            [d(i, u) + w + d(v, j)]. If the edge closes a walk that costs less
            than zero, that walk is the {!negative_cycle}. A heavier one runs
            Floyd-Warshall again. *)
        val add_weight : weight -> elt -> elt -> t -> t

        (** [remove_vertex v p]: [p] without [v] and its edges; Floyd-Warshall
            again. *)
        val remove_vertex : elt -> t -> t

        (** [remove_edge u v p]: [p] without the edge [u -> v]; Floyd-Warshall
            again. *)
        val remove_edge : elt -> elt -> t -> t

        (** [path p s t]: a shortest walk from [s] to [t], [s] first; [None] if
            no walk reaches [t], or if there is a {!negative_cycle}. *)
        val path : t -> elt -> elt -> elt list option

        (** [distance p s t]: the cost of a shortest walk from [s] to [t]: the
            one Floyd-Warshall gives, offline, for the same graph
            ([online_offline], OnlinePaths.v,
            rocq-fungi/src/theory/algo/path). *)
        val distance : t -> elt -> elt -> weight option

        (** A closed walk that costs less than zero, its first vertex again at
            the end, if there is one: then no distance is given. There is one
            exactly when Floyd-Warshall finds one. *)
        val negative_cycle : t -> elt list option
    end

    (** Shortest paths in the graphs of [G], with weights [W]. The graph is any verified one, [G], with
        the order [Ord] on its vertices, as {!View.Of_directed} takes them. [Ord]
        must be a total order whose [compare] is [0] only for equal vertices.


        {[
          module Roads = Ordgraph.Make_ord (String)
          module P     = Shortest.All.Online (Roads) (String) (Int)

          let p = P.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                     |> add_weight 5 "a" "c" |> add_weight 1 "a" "b" |> add_weight 1 "b" "c")
          let _ = P.distance p "a" "c"  (* Some 2 *)
        ]} *)
    module Online (G : Sigs.DirectedSig) (Ord : Set.OrderedType with type t = G.elt) (W : Weight)
        : Online with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph
end

(** {1 Over any semiring}

    Many path problems are one: the weight of a walk combines the weights of
    its edges, in order, with [mul], and the answer combines the weights of
    all the walks from [s] to [t] with [add]. The semiring chooses the
    problem:

    {v
      semiring       add  mul  zero   one    the walks from s to t give
      Boolean        ||   &&   false  true   whether t can be reached
      Tropical (W)   min  +    None   zero   the length of a shortest walk
      Counting       +    *    0      1      how many walks there are
      Bottleneck (W) max  min  Bottom Top    the width of a widest walk
    v}

    {[
      module B = Shortest.Algebra.Make (Roads) (Shortest.Algebra.Boolean)
      module T = Shortest.Algebra.Make (Roads) (Shortest.Algebra.Tropical (Int))
      module C = Shortest.Algebra.Make (Roads) (Shortest.Algebra.Counting)

      let r = B.get (B.closure (fun _ -> true) g "a") "d"      (* true *)
      let d = T.get (T.closure (fun w -> w) g "a") "d"         (* Some 1, g as above *)
      let n = C.get (C.walks (fun _ -> 1) g 3 "a") "d"         (* 1: a, c, b, d *)
    ]}

    Each edge [u -> v] weighs [lift (weight_of g u v)]: [lift] says how the
    weights of the graph count, and an edge with no weight gives
    [lift None]. An edge that weighs [zero] counts as no edge.

    - {!Algebra.S.walks}[ lift g k s]: for each vertex [t], the [add] of
      the weights of the walks from [s] to [t] of exactly [k] edges;
    - {!Algebra.S.upto}: of at most [k] edges;
    - {!Algebra.S.closure}: of all the walks, which is right only where going
      round a cycle adds nothing: [add one x = one] for every [x]. Boolean
      has it, Bottleneck too, and Tropical where no weight is below [zero];
      Counting does not, as with a cycle there are infinitely many walks. It
      is {!Algebra.S.upto} with one edge fewer than there are vertices.
    - {!Algebra.S.closures}: the closure from every vertex.

    Each step takes every walk found one edge further at once, in time
    [O(n + m)] for [n] vertices and [m] edges, times the [log n] of the
    [Map]: [walks] and [upto] take [k] steps, [closure] [n - 1], and
    [closures] [n] closures.

    {1 What is proved}

    From Rocq ([rocq-fungi/src/theory/algo/path/PathAlgebra.v], [Algebraic.v]),
    for every graph whose {!View.Weighted} keeps its laws, and every semiring
    that keeps the laws of a semiring: [add] associative and commutative
    with [zero], [mul] associative with [one], [mul] distributing over
    [add] on both sides, and [zero] absorbing [mul].

    - {b [walks] and [upto] are the sums over the walks}: for every list of
      the walks from [s] to [t] of [k] edges (of at most [k]), each once, in
      any order, the value at [t] is the [add] of their weights.
    - {b The closure absorbs every walk}, where [add one x = one]: however
      long a walk from [s] to [t], adding its weight to the closure at [t]
      leaves it as it is. And it is the sum over the walks with at most one
      edge fewer than there are vertices, so no more than the walks give.
    - {b Over Boolean, the closure is reachability}: with every edge [true],
      it is [true] at [t] exactly when [t] is reachable from [s].
    - {b Over Tropical, the closure is the shortest walk}: over weights in
      [nat], it is [Some d] at [t] exactly when some walk from [s] to [t]
      weighs [d], and none less.
    - {b Over Counting, [walks] counts the walks}: with every edge [1], it
      is the number of walks of [k] edges.

    The four semirings here are written in OCaml, and their laws are those
    of the Rocq ones ([rocq-fungi/src/theory/model/Semirings.v]) for [Int], over
    which [Counting] is right modulo [2{^ 63}]. [Tropical] and [Bottleneck] take
    the order and sum of any {!module-Weight}: their laws are those of [W].
    [test/graph/algebra_tests.ml] checks each against the other
    algorithms. *)
module Algebra : sig
    (** The operations of a semiring. *)
    module type Semiring = sig
        (** The values. *)
        type t

        (** The weight of no walk: what [add] starts from. *)
        val zero : t

        (** The weight of the walk with no edges. *)
        val one : t

        (** [add x y]: [x] and [y] together, of two sets of walks. *)
        val add : t -> t -> t

        (** [mul x y]: [x], then [y], along a walk. *)
        val mul : t -> t -> t
    end

    (** What {!Make} gives. *)
    module type S = sig
        (** The vertices. *)
        type elt

        (** The values of the semiring. *)
        type value

        (** The graphs, with weights of type ['w]. *)
        type 'w graph

        (** A value for each vertex. *)
        type vec

        (** A [vec] from each vertex. *)
        type table

        (** [get x t]: the value of [t] in [x]; [zero] if it has none. *)
        val get : vec -> elt -> value

        (** The vertices that have a value in [x], with it, in their
            order. *)
        val bindings : vec -> (elt * value) list

        (** [walks lift g k s]: at each vertex [t], the [add] of the weights
            of the walks from [s] to [t] of exactly [k] edges. *)
        val walks : ('w option -> value) -> 'w graph -> int -> elt -> vec

        (** [upto lift g k s]: of at most [k] edges. *)
        val upto : ('w option -> value) -> 'w graph -> int -> elt -> vec

        (** [closure lift g s]: of all the walks from [s], where
            [add one x = one]. *)
        val closure : ('w option -> value) -> 'w graph -> elt -> vec

        (** [closures lift g]: the closure from every vertex. *)
        val closures : ('w option -> value) -> 'w graph -> table

        (** [entry tb s t]: the closure from [s] at [t]; for an [s] that is
            not a vertex, [one] if [t] is [s], and [zero] if not. *)
        val entry : table -> elt -> elt -> value
    end

    (** The algorithms over the graphs of [G], in the semiring [R]. *)
    module Make (G : View.Weighted) (R : Semiring)
        : S with type elt = G.elt and type value = R.t and type 'w graph = 'w G.graph

    (** [||] and [&&]: whether a walk reaches a vertex. *)
    module Boolean : Semiring with type t = bool

    (** [+] and [*]: how many walks. *)
    module Counting : Semiring with type t = int

    (** [min] and [+], with [None] for infinity: the length of a shortest
        walk. *)
    module Tropical (W : Weight.S) : Semiring with type t = W.t option

    (** A value, or below or above all of them. *)
    type 'a bound = Bottom | Value of 'a | Top

    (** [max] and [min], with [Bottom] for no walk and [Top] for the walk
        with no edges: the width of a widest walk, the most that can go
        through each of its edges. *)
    module Bottleneck (W : Weight.Ordered) : Semiring with type t = W.t bound
end
