(** Strongly connected components: the groups of vertices that can each be
    reached from every other one of the same group, along the edges.

    {[
      module Net = Ordgraph.Make_ord (String)
      module C   = Scc.Make (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                   |> add_vertex "d" |> add_edge "a" "b" |> add_edge "b" "a"
                   |> add_edge "b" "c" |> add_edge "c" "d" |> add_edge "d" "c")

      let t = C.tarjan g
      let cs = C.components t           (* [["a"; "b"]; ["c"; "d"]] *)
      let i = C.component t "d"         (* Some 1 *)
      let s = C.same t "a" "c"          (* false: "c" can't get back to "a" *)
      let e = C.condensation t          (* [(0, 1)]: an edge from the first to the second *)
    ]}

    {1 What it gives}

    The components, each as the list of its vertices, every vertex in one
    exactly once, in a topological order: an edge goes from a component to
    the same one or to one after it. So the first component has no edge
    coming in from another, and the last none going out to another. Each
    component has a number, its position in that order, from [0]:
    {!S.component} gives the number of the component of a vertex, and
    {!S.members} the vertices of a number.

    The order within a component, and the order between components that no
    walk links, are those the algorithm comes to; [tarjan] and [kosaraju]
    may differ there.

    {!S.condensation} gives the edges between components, as pairs of their
    numbers: the graph of the components, which has no cycle, each pair once,
    and always [(i, j)] with [i < j].

    In an undirected graph, every edge goes both ways: its components are
    its connected components.

    {1 Which one}

    Both take time [O((n + m) log n)] for [n] vertices and [m] edges.
    - {b Tarjan's algorithm} is one depth-first search. Each vertex gets a
      number when it is reached, and goes on a stack. When the search is
      done with a vertex and nothing it reached leads back to a vertex
      before it on the stack, that vertex and those above it on the stack
      are a component.
    - {b Kosaraju's algorithm} does two passes: a depth-first search lists
      the vertices, the last one done first; then, through that list, each
      vertex not yet in a component starts one, with the vertices not yet in
      one that reach it, found by following the edges the other way.

    Both recurse once for each vertex on the path of the search, so a graph
    with a very long path needs a deep stack.

    {1 What is proved}

    The algorithms are extracted from Rocq ([rocq-fungi/src/theory/algo/scc]),
    where it is proved, for every graph that keeps the laws of its view, that
    each gives its components:

    - {b Every vertex is in one component, once, and there is no empty
      component.}
    - {b Two vertices are in the same component exactly when each can be
      reached from the other.} That is what a component is: the walks of the
      graph define it, and nothing else.
    - {b The order is topological:} an edge goes from a component to the same
      one or one after it.
    - {b Both give the same components}, each with the same vertices, maybe
      in another order.
    - {b The numbers are right:} {!S.component} gives the position of the
      component of a vertex, and [condensation] has the pair [(i, j)]
      exactly when an edge goes from component [i] to another, [j], and then
      [i < j].

    That two vertices that reach each other are in one component comes from
    the order: along a walk, the components only go forward, so a walk from
    [x] to [y] and one back put them in the same one.

    Not proved: the list that [condensation] sorts and makes unique, in
    OCaml, from the pairs that Rocq gives.

    {1 Drawing them}

    {!Serde} draws the components as clusters, a box around each:

    {[
      module IO = Serde.Make (Serde.String) (Serde.Unit) (Net)

      let s = IO.to_dot ~clusters:(C.component t) g
      (* digraph {
           subgraph "cluster_0" {
             "a";
             "b";
             "a" -> "b";
             "b" -> "a";
           };
           subgraph "cluster_1" {
             ...
           };
           "b" -> "c";
         } *)
    ]}

    {1 Compared with [Graph]}

    [Fungi_legacy.Graph] has [Scc.tarjan] and [Scc.kosaraju], over its own graphs, which
    give a solution with the components in a hash table, by a number that is
    not their order. They are not proved; [test/graph/scc_tests.ml] checks
    them against this module. *)

(** What {!Make} gives. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The graphs, with weights of type ['w], which are not used. *)
    type 'w graph

    (** The components of a graph, each with its number. *)
    type t

    (** [tarjan g]: the strongly connected components of [g], by Tarjan's
        algorithm. *)
    val tarjan : 'w graph -> t

    (** [kosaraju g]: the same, by Kosaraju's algorithm. *)
    val kosaraju : 'w graph -> t

    (** [components t]: the components, each as the list of its vertices, in
        a topological order: an edge goes from a component to the same one or
        to one after it. *)
    val components : t -> elt list list

    (** [count t]: how many components there are. A graph with one is
        strongly connected. *)
    val count : t -> int

    (** [component t v]: the number of the component of [v], its position in
        [components t], from [0]; [None] if [v] is not a vertex of the
        graph. *)
    val component : t -> elt -> int option

    (** [members t i]: the vertices of component [i]. Raises [Invalid_argument]
        if there is no component [i]. *)
    val members : t -> int -> elt list

    (** [same t u v]: whether [u] and [v] are in the same component: whether
        each can be reached from the other. *)
    val same : t -> elt -> elt -> bool

    (** [condensation t]: the edges between components, as pairs [(i, j)] of
        their numbers, each once, in order: an edge of the graph goes from a
        vertex of component [i] to one of component [j], [i <> j]. Always
        [i < j]: the graph of the components has no cycle. *)
    val condensation : t -> (int * int) list
end

(** The strongly connected components of the graphs of [G]:

    {[
      module C = Scc.Make (Ordgraph.Make_ord (Int))

      let strongly_connected g = C.count (C.tarjan g) <= 1
    ]} *)
module Make (G : View.S) : S with type elt = G.elt and type 'w graph = 'w G.graph

(** {1 Connectivity, online}

    The connected parts of an undirected graph, kept up to date as it
    changes: by a union-find ({!Disjoint}), each part one of its classes, so
    that a new vertex or edge costs about one [union], where {!Make} would
    find the components again. Removing a vertex or an edge can split a
    part, which a union-find cannot undo: those build it again.

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module C     = Scc.Online (Roads) (String)

      let c = C.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c" |> add_edge "a" "b")
      let _ = C.connected c "a" "b"  (* true *)
      let _ = C.connected c "a" "c"  (* false *)
      let _ = C.count c              (* 2 *)
    ]}

    The code is extracted from
    rocq-fungi/src/theory/algo/scc/OnlineConnectivity.v, where it is proved
    against Tarjan's algorithm. *)

module type Online = sig
    (** The vertices. *)
    type elt

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** A graph, and its connected parts. *)
    type 'w t

    (** The graph with no vertices. *)
    val empty : 'w t

    (** [of_graph g]: [g], with its connected parts, in time [O(V + E)] or
        so. *)
    val of_graph : 'w graph -> 'w t

    (** The graph. *)
    val graph : 'w t -> 'w graph

    (** [add_vertex v c]: [c] with the vertex [v], in a part of its own if it
        is new. *)
    val add_vertex : elt -> 'w t -> 'w t

    (** [add_edge u v c]: [c] with the edge [u - v], which joins the parts of
        [u] and [v]: about the time of a union-find's [union]. *)
    val add_edge : elt -> elt -> 'w t -> 'w t

    (** [add_weight w u v c]: the same, the edge with the weight [w]. *)
    val add_weight : 'w -> elt -> elt -> 'w t -> 'w t

    (** [remove_vertex v c]: [c] without [v] and its edges. A part can split,
        which a union-find cannot undo: this is {!of_graph} again. *)
    val remove_vertex : elt -> 'w t -> 'w t

    (** [remove_edge u v c]: [c] without the edge [u - v]; {!of_graph} again
        too. *)
    val remove_edge : elt -> elt -> 'w t -> 'w t

    (** [connected c x y]: whether [x] is a vertex and a walk joins it to
        [y]: exactly when the strongly connected components that Tarjan's
        algorithm gives have [x] and [y] in the same one ([connected_spec],
        [connected_tarjan], OnlineConnectivity.v,
        rocq-fungi/src/theory/algo/scc). *)
    val connected : 'w t -> elt -> elt -> bool

    (** [representative c x]: the vertex that stands for the part of [x];
        [None] if [x] is not a vertex. *)
    val representative : 'w t -> elt -> elt option

    (** The number of connected parts. *)
    val count : 'w t -> int
end

(** Connectivity in the graphs of [G]. The graph is any verified one, [G], with
    the order [Ord] on its vertices, as {!View.Of_undirected} takes them. [Ord]
    must be a total order whose [compare] is [0] only for equal vertices. Any undirected graph will do,
    over adjacency sets or arc lists:

    {[
      module C  = Scc.Online (Ordgraph.Make_undirected (Int)) (Int)
      module C' = Scc.Online (Ugraph.Make (Arcgraph.Make (String))) (String)
    ]} *)
module Online (G : Sigs.UndirectedSig) (Ord : Set.OrderedType with type t = G.elt)
    : Online with type elt = G.elt and type 'w graph = 'w G.graph
