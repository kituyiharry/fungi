(** Graphs with every algorithm already applied.

    Each algorithm of the library is a functor over a graph, and over its
    weights when it needs them. {!Directed} [(V) (W)] applies them all at
    once, to {!Ordgraph.Make_ord} [(V)] with weights [W], and {!Undirected}
    to {!Ordgraph.Make_undirected} [(V)]:

    {[
      module Net = Ready.Directed (String) (Float)

      let g = Net.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B")
      let t = Result.get_ok (Net.Shortest.dijkstra g "A")
      let p = Net.Shortest.path t "B"          (* Some ["A"; "B"] *)
    ]}

    The graph's own operations are at the top, as in {!Ordgraph.S}, and the
    graph itself is [G]. Each algorithm is a module with the name of the
    library's, applied: [Net.Acyclic] is [Acyclic.Make (Net.G)], and
    [Net.Shortest.All] is [Shortest.All.Make (Net.G) (Float)]. {!Int_graph}
    and {!String_graph} are two of them, ready to use.

    The weights [W] are a {!Weight.Group}, as {!Flow} needs: [Int], [Float],
    or Zarith's [Z] and [Q], as they are. *)

(** The algorithms over the graphs of [G], with weights [W], each applied.
    {!Directed} and {!Undirected} include it. *)
module Algorithms (G : View.Weighted) (W : Weight.Group) = struct
    (** {!Fungi.Acyclic.Make}: whether there is a cycle, and one. *)
    module Acyclic = Acyclic.Make (G)

    (** {!Fungi.Clique.Make}: the maximal cliques. *)
    module Clique = Clique.Make (G)

    (** {!Fungi.Euler.Make}: a trail along every edge once. *)
    module Euler = Euler.Make (G)

    (** {!Fungi.Scc.Make}: the strongly connected components. *)
    module Scc = Scc.Make (G)

    (** {!Fungi.Traverse.Bfs} and {!Fungi.Traverse.Dfs}: what can be reached, breadth
        first or depth first. *)
    module Traverse = struct
        module Bfs = Traverse.Bfs (G)
        module Dfs = Traverse.Dfs (G)
    end

    (** {!Fungi.Shortest.Make}: the shortest walks from a vertex; [All],
        {!Fungi.Shortest.All.Make}, between every two. *)
    module Shortest = struct
        include Shortest.Make (G) (W)
        module All = Shortest.All.Make (G) (W)
    end

    (** {!Fungi.Span.Make}: minimum spanning trees. *)
    module Span = Span.Make (G) (W)

    (** {!Fungi.Matching.module-Bipartite} and {!Fungi.Matching.module-Stable}: matchings. *)
    module Matching = struct
        module Bipartite = Matching.Bipartite (G)
        module Stable = Matching.Stable (G) (W)
    end

    (** {!Fungi.Flow.Make}: maximum flows and minimum cuts. *)
    module Flow = Flow.Make (G) (W)
end

(** A directed graph with vertices [V] and weights [W], and the algorithms. *)
module Directed (V : Set.OrderedType) (W : Weight.Group) = struct
    (** The graph: {!Ordgraph.Make_ord} [(V)]. *)
    module G = Ordgraph.Make_ord (V)

    include G

    include Algorithms (G) (W)

    (** {!Fungi.Toposort.Make}: the vertices in an order that every edge follows. *)
    module Toposort = Toposort.Make (G)

    (** {!Fungi.Convert.Make_matrix}: the graph as a {!Matrix}, and back. *)
    module Convert = Convert.Make_matrix (G)
end

(** An undirected graph with vertices [V] and weights [W], and the
    algorithms. *)
module Undirected (V : Set.OrderedType) (W : Weight.Group) = struct
    (** The graph: {!Ordgraph.Make_undirected} [(V)]. *)
    module G = Ordgraph.Make_undirected (V)

    include G

    include Algorithms (G) (W)

    (** {!Fungi.Convert.Make_matrix_undirected}: the graph as a symmetric
        {!Matrix}, and back. *)
    module Convert = Convert.Make_matrix_undirected (G)
end
