(** Maximal cliques: the groups of vertices that are all adjacent to each
    other, and that no other vertex is adjacent to all of.

    {[
      module Net    = Ordgraph.Make_undirected (String)
      module Groups = Clique.Make (Net)

      let g = Net.(empty |> add_vertex "ann" |> add_vertex "bob"
                   |> add_vertex "cy" |> add_vertex "dee"
                   |> add_edge "ann" "bob" |> add_edge "bob" "cy"
                   |> add_edge "ann" "cy" |> add_edge "cy" "dee")

      let cs = Groups.cliques g
      (* [["dee"; "cy"]; ["cy"; "bob"; "ann"]] *)
    ]}

    {1 Adjacent}

    Two vertices are adjacent when each has an edge to the other: in an
    undirected graph, when there is an edge between them. In a directed graph,
    an edge that goes one way only does not count, and an edge from a vertex
    to itself never does. This is what [Graph.Cluster] does.

    {1 With or without a pivot}

    Both functions are the Bron–Kerbosch algorithm. It grows a clique one
    vertex at a time, keeping the vertices that could still be added, and
    those that could be but whose cliques are all listed already.

    - {!Make.cliques} adds each vertex that could be added, in turn. It does
      the least work at each step, and is the faster on small or sparse
      graphs.
    - {!Make.cliques_pivot} first picks a pivot, the vertex with the most
      neighbours among those that could be added (Tomita's rule), and adds
      only those that are not its neighbours: each clique that the others
      would give is found anyway. Picking the pivot costs time at each step,
      but on dense graphs, with many cliques, it skips most of the search.

    They list the same cliques, and that is proved, below.

    {1 Which order}

    The vertices of each clique are listed with the one added last first. The
    cliques are listed in the order of the search, through the vertices in
    the order of the view. Two runs on the same graph give the same lists.

    {1 What is proved}

    The search is extracted from [rocq-fungi/src/theory/algo/clique/Clique.v],
    which proves, for every graph that keeps the laws of its view:

    - {b Each maximal clique is listed once.} What is listed is a clique, with
      each vertex once, and maximal; every maximal clique is listed; and no
      two lists have the same vertices.
    - {b The pivot changes nothing in what is found.} The proof holds for any
      pivot that could be added or is among those whose cliques are listed,
      so for Tomita's rule, which [cliques_pivot] uses, and for no pivot, which
      [cliques] uses.

    [Graph.Cluster.bronkerbosch] and [bronkerbosch2] find the same cliques, as
    sets. [bronkerbosch2] picks the smallest vertex as its pivot, not
    Tomita's.

    {1 Cost}

    A graph of n vertices can have 3{^ n/3} maximal cliques, so no algorithm
    that lists them all is fast on every graph. The neighbours of every
    vertex are found once, at the start, as a set and a list. To add a
    vertex, the search goes through its neighbours or through those that
    could still be added, whichever is shorter, testing each against a set,
    in time logarithmic in the number of vertices: on a sparse graph, the
    search takes time about linear in its size. With Tomita's pivot, the search is
    known to take time within a constant factor of 3{^ n/3} at worst; that is
    not proved here. *)

(** The maximal cliques of the graphs of [G]:

    {[
      module Groups = Clique.Make (Net)   (* Net = Ordgraph.Make_undirected (String) *)

      let biggest g =
        List.fold_left (fun best c ->
            if List.length c > List.length best then c else best)
          [] (Groups.cliques_pivot g)
    ]} *)
module Make (G : View.S) : sig

    (** [cliques g]: the maximal cliques of [g], each once, with no pivot.
        A graph with no vertices has one, the empty clique. *)
    val cliques : 'w G.graph -> G.elt list list

    (** [cliques_pivot g]: the same cliques, found with Tomita's pivot. The
        cliques and their vertices may be listed in another order. *)
    val cliques_pivot : 'w G.graph -> G.elt list list
end
