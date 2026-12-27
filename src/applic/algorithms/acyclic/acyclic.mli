(** Whether a graph has a cycle, and finding one.

    A cycle leaves a vertex, follows edges through other vertices, visits none of
    them twice, and comes back to where it started. An edge from a vertex to
    itself is a cycle too. A graph with no cycle is acyclic.

    {!Make} is for any graph, directed or undirected:

    {[
      module Net   = Ordgraph.Make_ord (String)
      module Cycle = Acyclic.Make (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let t = Cycle.is_acyclic g                          (* true *)
      let c = Cycle.find_cycle (Net.add_edge "b" "a" g)   (* Some ["a"; "b"] *)
    ]}

    {1 Directed or undirected}

    In a directed graph, [a -> b] and [b -> a] are a cycle. In an undirected one
    they are the edge [a - b], and going along it and back is not a cycle:

    {[
      module Roads = Ordgraph.Make_undirected (String)
      module Round = Acyclic.Make (Roads)

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let t = Round.is_acyclic r   (* true *)
    ]}

    The graph says which it is, with its {!View.kind}. The result of
    [Roads.to_directed] is a directed graph, so any edge in it is a cycle.

    {1 Any representation}

    The search reads a graph only through its {!module-View}. [Ordgraph] graphs have one;
    see {!module-View} for how to give one to another graph, or to a structure of your
    own.

    {1 What is proved}

    The search is extracted from Rocq
    ([rocq-fungi/src/theory/algo/acyclic/FindCycle.v]), where this is proved for
    every graph whose view keeps the laws listed in
    {!module-View}:

    - {b What is found is a cycle}, as defined above.
    - {b If nothing is found, there is no cycle.} So [is_acyclic] is right both
      ways.
    - {b How the graph is stored does not matter.} Two representations of the same
      graph get the same answer from [is_acyclic]. They may get different cycles
      from [find_cycle], as it returns the first one it comes to.

    [Cycle.v] in the same directory has the definition of a cycle. It also proves
    that a directed graph is acyclic exactly when no vertex can be reached from
    itself, and that a graph of either kind is acyclic exactly when there is no
    way to leave a vertex and come back without using an edge twice.

    {1 Cost}

    It is one depth-first search, which follows each edge at most once, from each
    end if the graph is undirected. Keeping track of the vertices takes time
    logarithmic in their number, at each step. The search is recursive, as deep as
    the longest path that it follows. *)

(** Finding a cycle in the graph [G]:

    {[
      module Cycle = Acyclic.Make (Net)   (* Net = Ordgraph.Make_ord (String) *)
      let c = Cycle.find_cycle g          (* Some [...] or None *)
    ]} *)
module Make (G : View.S) : sig

    (** [find_cycle g]: the vertices of a cycle of [g] in order, each once; [None]
        if [g] has no cycle. Each vertex has an edge to the next, and the last to
        the first: [Some ["a"; "b"; "c"]] is [a -> b -> c -> a]. In an undirected
        graph, there are at least three vertices, or one with an edge to
        itself. *)
    val find_cycle : 'w G.graph -> G.elt list option

    (** [is_acyclic g]: whether [g] has no cycle. An undirected graph with none is
        a forest. *)
    val is_acyclic : 'w G.graph -> bool
end
