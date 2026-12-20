(** The verified graph, from a vertex order alone.

    These are the graphs to use from OCaml. They are {!Adjgraph.Make} and
    {!Ugraph.MakeOrd}, extracted from Rocq models whose operations are proved
    correct, made safe in two ways:

    - The type [graph] is abstract, and only operations that keep a graph well
      formed are offered. {!Adjgraph.Make} shows its representation, and steps
      such as [add_out] that break it when used alone.
    - The set and the map inside come from one order. {!Adjgraph.Make} takes
      them separately, so it accepts a pair that disagree, which its proofs do
      not cover.

    So every graph you can build here is one the proofs are about, provided
    that the order is as {!Make_ord} asks. *)

(** A directed graph. Graphs are immutable: each operation returns a new one. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** A graph with edge weights of type ['w]. An edge need not have a
        weight. *)
    type 'w graph

    (** Equality of vertices. *)
    val eq_dec : elt -> elt -> bool

    (** The order on vertices that the graph was made from. *)
    val compare : elt -> elt -> int

    (** [View.Directed]. With this and [compare], the graph is a {!View.S}, so the
        verified algorithms, such as {!Acyclic}, take it as it is. *)
    val kind : View.kind

    (** {1 Construction} *)

    (** The graph with no vertices. *)
    val empty : 'w graph

    (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
        keeps its edges. *)
    val add_vertex : elt -> 'w graph -> 'w graph

    (** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
        vertex, [g] is unchanged. A new edge has no weight; an existing one
        keeps its own. *)
    val add_edge : elt -> elt -> 'w graph -> 'w graph

    (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
        replacing any weight it had. If [u] or [v] is not a vertex, [g] is
        unchanged. *)
    val add_weight : 'w -> elt -> elt -> 'w graph -> 'w graph

    (** {1 Removal} *)

    (** [remove_vertex v g]: [g] without [v] and every edge into or out of it.
        If [v] is not a vertex, [g] is unchanged. Only [v]'s neighbours are
        updated. *)
    val remove_vertex : elt -> 'w graph -> 'w graph

    (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
        vertices stay, and so does [v -> u]. If there is no such edge, nothing
        is removed. *)
    val remove_edge : elt -> elt -> 'w graph -> 'w graph

    (** {1 Reading} *)

    (** [has_vertex g v]: whether [v] is a vertex. *)
    val has_vertex : 'w graph -> elt -> bool

    (** [has_edge g u v]: whether [u -> v] is an edge. *)
    val has_edge : 'w graph -> elt -> elt -> bool

    (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
        weight or there is no such edge. *)
    val weight_of : 'w graph -> elt -> elt -> 'w option

    (** The vertices, each once, in increasing order. *)
    val vertices_of : 'w graph -> elt list

    (** [succs_of g u]: the successors of [u], each once, in increasing order;
        [[]] if [u] is not a vertex. *)
    val succs_of : 'w graph -> elt -> elt list

    (** [preds_of g v]: the predecessors of [v], each once, in increasing
        order; [[]] if [v] is not a vertex. As cheap as [succs_of]. *)
    val preds_of : 'w graph -> elt -> elt list

    (** The edges [(u, v)], each once: for each [u] in [vertices_of], its
        successors in turn. *)
    val edges_of : 'w graph -> (elt * elt) list

    (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
        without a weight are left out. *)
    val wedges_of : 'w graph -> ((elt * elt) * 'w) list
end

(** The verified directed graph over vertices [O.t]:

    {[
      module G = Ordgraph.Make_ord (String)

      let g = G.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
    ]}

    The proofs assume two things of [O.compare]: it is a total order, and it
    returns [0] only for vertices that are equal by [=]. A case-insensitive
    [compare] on strings breaks the second. To get such a graph, convert the
    vertices first, for example to lower case. *)
module Make_ord (O : Set.OrderedType) : S with type elt = O.t

(** The order of [O] as {!Ugraph.MakeOrd} takes it: [leb u v] is
    [O.compare u v <= 0]. The proofs assume that [leb] is total, and that
    [leb u v] and [leb v u] only for [u = v]: that is, of [O.compare], what
    {!Make_ord} assumes:

    {[
      (* what Make_undirected (String) is *)
      module Roads = Ugraph.MakeOrd (Ordgraph.Make_ord (String)) (Ordgraph.Leb (String))
    ]} *)
module Leb (O : Set.OrderedType) : sig
    type t = O.t
    val leb : t -> t -> bool
end

(** The undirected counterpart of {!Make_ord}:

    {[
      module G = Ordgraph.Make_undirected (String)

      let g = G.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let w = G.weight_of g "b" "a"  (* Some 3 *)
    ]}

    See {!Ugraph.MakeOrd} for its operations, and {!Make_ord} for what the
    proofs assume of [O.compare]. Its [to_directed] gives a graph of
    [Make_ord (O)]. [edges_of] lists each edge once, from its smaller end by
    [O.compare], in one pass. *)
module Make_undirected (O : Set.OrderedType) : sig
    include module type of struct include Ugraph.MakeOrd (Make_ord (O)) (Leb (O)) end

    (** {1 The view}

        With these, the graph is a {!View.S}, so the verified algorithms, such as
        {!Acyclic}, take it as it is. *)

    (** The order on vertices that the graph was made from. *)
    val compare : elt -> elt -> int

    (** [View.Undirected]. *)
    val kind : View.kind

    (** The same as [neighbours_of]. *)
    val succs_of : 'w graph -> elt -> elt list
end
