(** What the verified algorithms read of a graph.

    An algorithm such as {!Acyclic} does not depend on how a graph is stored. It
    is a functor over a view, {!S}: a few operations that any graph has.

    {!Ordgraph} graphs have one already, so they can be given to an algorithm as
    they are:

    {[
      module Net   = Ordgraph.Make_ord (String)
      module Cycle = Acyclic.Make (Net)
    ]}

    {1 Other graphs}

    The other verified graphs lack the order and the kind. Add them:

    {[
      module Arcs = struct
        include Arcgraph.Make (String)
        let compare = String.compare
        let kind    = View.Directed
      end

      module Links = struct
        include Ugraph.Make (Arcgraph.Make (String))
        let compare  = String.compare
        let kind     = View.Undirected
        let succs_of = neighbours_of
      end
    ]}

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

    In Rocq these are the laws of [LawfulViewSig], in
    [src/theory/model/View.v], which also proves them for the verified graphs.

    This is not {!Graph.View}, which is for the algorithms in {!Graph}. They are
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
