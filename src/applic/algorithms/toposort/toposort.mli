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

    The sort is extracted from Rocq
    ([rocq-fungi/src/theory/algo/toposort/TopoSort.v]), where this is proved for
    every graph whose view keeps the laws listed in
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
        cycle. *)
    val order : 'w G.graph -> G.elt list option

    (** [is_dag g]: whether [g] has no cycle, following its arcs. *)
    val is_dag : 'w G.graph -> bool
end

(** {1 Online} *)

(** A topological order kept up to date as the graph changes, as {!module-Online}
    gives: to build a plan, or a graph of modules, an edge at a time, and
    know at once when one would close a cycle.

    When an edge [u -> v] is added and [u] comes before [v] already, the
    order stays. Otherwise only the vertices from [v] to [u] in the order
    can move, as in the algorithm of Pearce and Kelly: those that [v]
    reaches go after the others. That reads the edges out of those vertices
    alone, where {!Make.sort} reads every edge, though moving them in a list
    takes time [O(V)]. If [v] reaches [u], the edge closes a cycle: {!Make}'s
    sort runs again, and gives one. Adding a vertex puts it first. Removing a
    vertex or an edge keeps the order. Once there is a cycle, adding keeps
    it, and removing sorts again.

    {b What is proved} ([rocq-fungi/src/theory/algo/toposort/OnlineTopoSort.v]):
    after every change, [sort] gives a topological order of the graph, or a
    cycle of it, as {!Make.sort} is proved to; so [is_dag] is true exactly when
    the graph has no cycle, which is when {!Make.is_dag} is. And
    [try_add_edge] refuses an edge exactly when it would close a cycle. *)
module type Online = sig
    (** The vertices. *)
    type elt

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** A graph, and a topological order of it, or a cycle. *)
    type 'w t

    (** The graph with no vertices. *)
    val empty : 'w t

    (** [of_graph g]: [g], with what {!Make.sort} gives. *)
    val of_graph : 'w graph -> 'w t

    (** The graph. *)
    val graph : 'w t -> 'w graph

    (** [add_vertex v o]: [o] with the vertex [v], first in the order if it
        is new. *)
    val add_vertex : elt -> 'w t -> 'w t

    (** [add_edge u v o]: [o] with the edge [u -> v], if both are vertices.
        If it closes a cycle, [sort] gives one from then on. *)
    val add_edge : elt -> elt -> 'w t -> 'w t

    (** [add_weight w u v o]: the same, the edge with the weight [w]. *)
    val add_weight : 'w -> elt -> elt -> 'w t -> 'w t

    (** [try_add_edge u v o]: [Some (add_edge u v o)], or [None] if the
        edge would close a cycle, or [o] has one already. *)
    val try_add_edge : elt -> elt -> 'w t -> 'w t option

    (** [remove_vertex v o]: [o] without [v] and its edges. *)
    val remove_vertex : elt -> 'w t -> 'w t

    (** [remove_edge u v o]: [o] without the edge [u -> v]. *)
    val remove_edge : elt -> elt -> 'w t -> 'w t

    (** [sort o]: [Ok l], with [l] the vertices of the graph in a
        topological order, or [Error c], with [c] a cycle of it, as
        {!Make.sort} gives. The order may not be the one that {!Make.sort}
        would give. *)
    val sort : 'w t -> (elt list, elt list) result

    (** [order o]: the order of [sort o]; [None] if the graph has a cycle. *)
    val order : 'w t -> elt list option

    (** [is_dag o]: whether the graph has no cycle. *)
    val is_dag : 'w t -> bool
end

(** The topological order of the graphs of [G], kept up to date. The graph
    is any verified directed one, with the order [Ord] on its vertices, as
    {!View.Of_directed} takes them; [Ord] must be a total order whose
    [compare] is [0] only for equal vertices:

    {[
      module Plan = Ordgraph.Make_ord (String)
      module P    = Toposort.Online (Plan) (String)

      let p = P.(empty |> add_vertex "wake" |> add_vertex "dress" |> add_vertex "shower"
                 |> add_edge "shower" "dress" |> add_edge "wake" "shower")
      let o = P.order p                     (* Some ["wake"; "shower"; "dress"] *)
      let r = P.try_add_edge "dress" "wake" p
      (* None: dress -> wake -> shower -> dress *)

      module P' = Toposort.Online (Arcgraph.Make (String)) (String)
    ]} *)
module Online (G : Sigs.DirectedSig) (Ord : Set.OrderedType with type t = G.elt)
    : Online with type elt = G.elt and type 'w graph = 'w G.graph
