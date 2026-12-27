(** Eulerian trails and circuits: a walk that goes along every edge of a graph
    once, and a circuit, one that ends where it starts.

    {[
      module Town  = Ordgraph.Make_undirected (String)
      module Walks = Euler.Make (Town)

      let g = Town.(empty |> add_vertex "inn" |> add_vertex "mill"
                    |> add_vertex "well" |> add_vertex "gate"
                    |> add_edge "inn" "mill" |> add_edge "mill" "well"
                    |> add_edge "well" "inn" |> add_edge "well" "gate")

      let t = Walks.trail g    (* Some ["gate"; "well"; "inn"; "mill"; "well"] *)
      let c = Walks.circuit g  (* None: "well" and "gate" have odd degree *)
    ]}

    {1 Which edges}

    In a directed graph, each edge is taken the way it points. In an
    undirected one, each edge is taken once, either way: an edge from a
    vertex to itself, too. A graph with no edges has a trail with no
    vertices, [[]]. Vertices with no edges need not be on the trail.

    {1 How it is found}

    By Hierholzer's algorithm. The degrees say where a trail must start: in a
    directed graph, at the vertex where one more edge leaves than arrives; in
    an undirected one, at one of the two of odd degree; and if no vertex is
    unbalanced, at any vertex with an edge. If more vertices are unbalanced,
    there is no trail. From the start, the walk takes edges not taken yet
    until it is stuck, and, coming back, makes a circuit at each vertex that
    still has edges, which it splices in. If edges are left at the end, they
    can't be reached: there is no trail.

    {1 Which order}

    The trail is listed from its start. Where the degrees leave a choice, the
    start is the first such vertex in the order of the view, and the edges
    from each vertex are taken in the order of its successors. Two runs on the
    same graph give the same trail.

    {1 What is proved}

    The algorithm is extracted from [rocq-fungi/src/theory/algo/euler/Euler.v],
    which proves, for every graph that keeps the laws of its view, directed or
    undirected:

    - {b What is found is a trail.} The steps of the trail, as edges, are the
      edges of the graph, each once: in an undirected graph, each step stands
      for its edge both ways.
    - {b If none is found, there is none.} No list of vertices is a trail of
      the graph.
    - {b The same for circuits.} {!Make.circuit} finds a trail that ends where
      it starts, if there is one, and if it finds none, there is none.

    {1 Against [Graph]}

    [Graph] has [Path.hierholzer], with [direulpath] (its default) or
    [undeulpath] to find where a trail starts. It used to be wrong on some
    directed graphs and most undirected ones. It now finds the same trails as
    this module, as the tests check against every walk, but nothing about it
    is proved. Pass [~undirected:true] (or [~endpoints:undeulpath]) for an
    undirected graph. What it got wrong:

    - It did not check that the edges could all be reached. For the two
      separate cycles [0 -> 1 -> 0] and [2 -> 3 -> 2], it gave [[0; 1; 0]],
      which leaves two edges out; there is no trail.
    - When every vertex was balanced, it started at the first vertex, even if
      that had no edges: with the edges [1 -> 2 -> 1] and [0] on its own, it
      gave [[0]], not [[1; 2; 1]].
    - [undeulpath] counted both the successors and the predecessors of each
      vertex, and an undirected graph has each edge both ways, so it found
      every degree even. When two vertices had odd degree, it lost one of
      them.
    - [hierholzer] marked each edge as taken one way only, so it took each
      undirected edge twice: on the path [0 - 1 - 2] it gave
      [[0; 1; 2; 1; 0]], not [[0; 1; 2]].

    {1 Cost}

    Each edge is taken once, and tested against a set of those taken from its
    other end in an undirected graph: the time is about linear in the size of
    the graph, times the logarithm of the number of vertices for the maps.
    The walk recurses once per edge, so a trail of very many edges needs a
    deep stack. *)

(** The Eulerian trails and circuits of the graphs of [G]:

    {[
      module Walks = Euler.Make (Town)   (* Town = Ordgraph.Make_undirected (String) *)

      let walkable g = Option.is_some (Walks.trail g)
    ]} *)
module Make (G : View.S) : sig

    (** [trail g]: the vertices of an Eulerian trail of [g], in order, from
        its start; [None] if there is none. If [g] has a circuit, the trail
        is one: it ends where it starts. *)
    val trail : 'w G.graph -> G.elt list option

    (** [circuit g]: an Eulerian circuit of [g]: a trail that ends where it
        starts, its first vertex again at the end; [None] if there is none. *)
    val circuit : 'w G.graph -> G.elt list option
end
