(** What the verified algorithms read of a graph.

    An algorithm such as {!Acyclic} or {!Traverse} does not depend on how a graph is stored. It
    is a functor over a view, {!S}: a few operations that any graph has.

    {!Ordgraph} graphs have one already, so they can be given to an algorithm as
    they are:

    {[
      module Net   = Ordgraph.Make_ord (String)
      module Cycle = Acyclic.Make (Net)
    ]}

    {1 Other graphs}

    The other verified graphs lack the order and the kind. {!Of_directed} and
    {!Of_undirected} add them, from an order on the vertices such as
    [String]:

    {[
      module Arcs  = Arcgraph.Make (String)
      module Links = Ugraph.Make (Arcgraph.Make (String))

      module Arc_cycle  = Acyclic.Make (View.Of_directed (Arcs) (String))
      module Link_cycle = Acyclic.Make (View.Of_undirected (Links) (String))
    ]}

    The graph types are the same, so [Arc_cycle] takes an [Arcs.graph] as it
    is.

    For a structure of your own, write all of it. Here is a list of successors by
    vertex:

    {[
      module Table = struct
        type elt      = int
        type 'w graph = (int * int list) list
        let compare       = Int.compare
        let kind          = View.Directed
        let vertices_of g = List.map fst g
        let succs_of g u  = Option.value (List.assoc_opt u g) ~default:[]
      end
    ]}

    {1 What the proofs assume}

    OCaml checks the types, and the rest is up to the view. [Ordgraph] keeps to
    all of it:

    - [compare] is a total order, and returns [0] only for vertices that are
      equal by [=].
    - [vertices_of] lists each vertex once.
    - [succs_of] lists each successor once, and only vertices of the graph.
    - If the [kind] is [Undirected], an edge is listed from both its ends.
    - For a {!Weighted} view, [weight_of] gives a weight only to an edge, and
      if the [kind] is [Undirected], the same one both ways.

    In Rocq these are the laws of [LawfulViewSig] and
    [LawfulWeightedViewSig], in [src/theory/model/View.v], which also proves
    them for the verified graphs.

    This is not [Fungi_legacy.Graph.View], which is for the algorithms in [Fungi_legacy.Graph]. They are
    not verified. *)

(** Whether a graph is directed or undirected. An undirected graph lists the edge
    [a - b] from both ends, so it looks the same as a directed one with
    [a -> b] and [b -> a]. The kind tells them apart. *)
type kind =
    | Directed    (** [a -> b] and [b -> a] are two edges. *)
    | Undirected  (** They are one edge, [a - b]. *)

(** The view of a graph. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The order on vertices. The algorithms use it to keep sets of them. *)
    val compare : elt -> elt -> int

    (** A graph with edge weights of type ['w]. A type with no such parameter will
        do: [type 'w graph = t]. *)
    type 'w graph

    (** Whether the graphs are directed or undirected. *)
    val kind : kind

    (** The vertices, each once. *)
    val vertices_of : 'w graph -> elt list

    (** [succs_of g u]: the vertices that [u] has an edge to, each once. In an
        undirected graph, they are its neighbours. *)
    val succs_of : 'w graph -> elt -> elt list
end

(** {1 Weights} *)

(** A view with the weights of the edges, for the algorithms that need them,
    such as {!Span}. {!Ordgraph} graphs have it already; {!With_weights} adds
    it to a view of another graph. *)
module type Weighted = sig
    include S

    (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
        weight, or if there is no such edge. In an undirected graph, the same
        both ways. *)
    val weight_of : 'w graph -> elt -> elt -> 'w option
end

(** The view [V], with the weights of [G], a graph of the same type. Every
    verified graph has a [weight_of]:

    {[
      module Arcs     = Arcgraph.Make (String)
      module Weighted = View.With_weights (View.Of_directed (Arcs) (String)) (Arcs)
    ]} *)
module With_weights
    (V : S) (G : sig val weight_of : 'w V.graph -> V.elt -> V.elt -> 'w option end)
    : Weighted with type elt = V.elt and type 'w graph = 'w V.graph = struct
    include V
    let weight_of = G.weight_of
end

(** {1 Views of the verified graphs} *)

(** What a view reads of a directed graph. {!Adjgraph.Make} and
    {!Arcgraph.Make} graphs have it. *)
module type Directed_graph = sig
    type elt
    type 'w graph
    val vertices_of : 'w graph -> elt list
    val succs_of    : 'w graph -> elt -> elt list
end

(** What a view reads of an undirected graph. {!Ugraph.Make} graphs have
    it. *)
module type Undirected_graph = sig
    type elt
    type 'w graph
    val vertices_of   : 'w graph -> elt list
    val neighbours_of : 'w graph -> elt -> elt list
end

(** The view of the directed graph [G], with the order [O] on its
    vertices:

    {[
      module Arcs = Arcgraph.Make (String)
      module B    = Traverse.Bfs (View.Of_directed (Arcs) (String))
    ]} *)
module Of_directed (G : Directed_graph) (O : Set.OrderedType with type t = G.elt)
    : S with type elt = G.elt and type 'w graph = 'w G.graph = struct
    include G
    let compare = O.compare
    let kind    = Directed
end

(** The view of the undirected graph [U], with the order [O] on its vertices.
    The successors of a vertex are its neighbours:

    {[
      module Links = Ugraph.Make (Arcgraph.Make (String))
      module C     = Acyclic.Make (View.Of_undirected (Links) (String))
    ]} *)
module Of_undirected (U : Undirected_graph) (O : Set.OrderedType with type t = U.elt)
    : S with type elt = U.elt and type 'w graph = 'w U.graph = struct
    type elt      = U.elt
    type 'w graph = 'w U.graph
    let compare     = O.compare
    let kind        = Undirected
    let vertices_of = U.vertices_of
    let succs_of    = U.neighbours_of
end

(** {1 For the algorithms} *)

(** Sets of the vertices of [G], in its order. The algorithms keep the
    vertices that they have seen in one:

    {[
      module Seen = View.Vertices (Net)
      let s = Seen.of_list (Net.vertices_of g)
    ]} *)
module Vertices (G : S) : Set.S with type elt = G.elt =
    Set.Make (struct type t = G.elt let compare = G.compare end)

(** Maps from the vertices of [G], in its order. Maximal cliques
    ({!Clique}) keep the neighbours of each vertex in one, and Eulerian
    trails ({!Euler}) the edges not taken yet:

    {[
      module Seen = View.Vmap (Net)
      let m = Seen.add "A" 1 Seen.empty
    ]} *)
module Vmap (G : S) : Map.S with type key = G.elt =
    Map.Make (struct type t = G.elt let compare = G.compare end)
