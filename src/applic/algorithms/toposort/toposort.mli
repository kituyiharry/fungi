(** Topological sorts: the vertices of a graph in an order where every edge
    goes forward.

    In a topological order, each vertex comes before those it has an edge to,
    so before every vertex it can reach. A directed graph has one exactly when
    it has no cycle, when it is a DAG: the tasks of a plan, with an edge from
    each task to those that must wait for it, the modules of a program, with
    an edge from each to those that use it.

    {[
      module Plan = Ordgraph.Make_ord (String)
      module Sort = Toposort.Make (Plan)

      let g = Plan.(empty |> add_vertex "wake" |> add_vertex "shower"
                    |> add_vertex "dress" |> add_vertex "coffee"
                    |> add_edge "wake" "shower" |> add_edge "shower" "dress"
                    |> add_edge "wake" "coffee")

      let o = Sort.sort g
      (* Ok ["wake"; "shower"; "dress"; "coffee"] *)
      let c = Sort.sort (Plan.add_edge "dress" "wake" g)
      (* Error ["dress"; "wake"; "shower"]: dress -> wake -> shower -> dress *)
    ]}

    {1 A cycle instead}

    A graph with a cycle has no topological order: the vertices of the cycle
    would each have to come before the next. So [sort] gives a cycle instead,
    which shows that there is none. It is the cycle that {!Acyclic} finds in
    the graph as a directed one.

    {1 Directed graphs}

    The order follows the arcs of the view. An undirected graph holds each
    edge as two arcs, one each way, so one with an edge has no order: [sort]
    gives the two ends of an edge as a cycle. To sort an undirected graph,
    give a direction to each edge first.

    {1 Which order}

    A graph may have many topological orders. [sort] gives the one of a
    depth-first search, as [Graph.toposort] does: it goes through the
    vertices in the order of the view, and from each, through its successors
    in that order, as deep as it can, and lists each vertex in front of all
    those that it can reach. On an [Ordgraph] graph with no cycle, it is the
    order that [Graph.toposort] gives on the same graph.

    {1 Any representation}

    The sort reads a graph only through its {!module-View}. [Ordgraph] graphs
    have one; see {!module-View} for how to give one to another graph.

    {1 What is proved}

    The sort is extracted from Rocq ([src/theory/algo/toposort/TopoSort.v]),
    where this is proved for every graph whose view keeps the laws listed in
    {!module-View}:

    - {b What is sorted is a topological order}: each vertex of the graph,
      once, with every edge going from a vertex to one after it. So every
      vertex that can be reached from another comes after it.
    - {b What is not sorted has a cycle}, and the one given is a cycle of the
      graph, following its arcs. So [sort] gives [Ok] exactly when the graph
      is a DAG, and [is_dag] is right both ways.
    - {b A graph is a DAG exactly when it has a topological order.} This is
      proved for any graph, not only those that [sort] runs on.

    [Graph.toposort] assumes that the graph has no cycle, and gives a list
    that is not an order if it does.

    {1 Cost}

    It is one depth-first search, which follows each edge once. Keeping track
    of the vertices takes time logarithmic in their number, at each step. The
    search is recursive, as deep as the longest path that it follows. It is
    the search of [Acyclic], which lists the vertices as it goes: the sort and
    the cycle come from the same run. *)

(** The sort of the graphs of [G]:

    {[
      module Sort = Toposort.Make (Plan)   (* Plan = Ordgraph.Make_ord (String) *)

      let order = match Sort.sort g with
        | Ok order   -> order
        | Error loop -> failwith "a cycle"
    ]} *)
module Make (G : View.S) : sig

    (** [sort g]: [Ok l], with [l] the vertices of [g] in a topological order,
        or [Error c], with [c] the vertices of a cycle of [g] in order, each
        once: [Error ["a"; "b"; "c"]] is [a -> b -> c -> a]. *)
    val sort : 'w G.graph -> (G.elt list, G.elt list) result

    (** [order g]: the order of [sort g], if there is one; [None] if [g] has a
        cycle. It does not look for the cycle. *)
    val order : 'w G.graph -> G.elt list option

    (** [is_dag g]: whether [g] has no cycle, following its arcs. *)
    val is_dag : 'w G.graph -> bool
end
