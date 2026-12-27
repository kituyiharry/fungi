(** Matchings: pairs of vertices along edges, no vertex in two pairs.

    - {!module-Bipartite}: a matching that gives each vertex of one side a partner
      of its own, if there is one. If there is none, Hall's theorem says
      why, and {!module-type-Bipartite.saturate} gives the reason: some vertices of
      that side have fewer neighbours between them than they are.
      {!module-type-Bipartite.maximum} gives a matching with as many pairs as
      any, by a maximum flow, whether it saturates the side or not.
    - {!module-Stable}: a stable matching of proposers with acceptors, by the
      Gale-Shapley algorithm, each liking the others as much as the
      weights of its edges to them: no proposer and acceptor would both
      rather be together than with their partners.

    {1 Hall's theorem}

    {[
      module Jobs = Ordgraph.Make_undirected (String)
      module B    = Matching.Bipartite (Jobs)

      (* ann can cook or drive; bob and cat can only cook *)
      let g = Jobs.(empty |> add_vertex "ann" |> add_vertex "bob" |> add_vertex "cat"
                    |> add_vertex "cook" |> add_vertex "drive"
                    |> add_edge "ann" "cook" |> add_edge "ann" "drive"
                    |> add_edge "bob" "cook" |> add_edge "cat" "cook")

      let r = B.saturate g ["ann"; "bob"; "cat"]
      (* Error { group = ["cat"; "bob"]; successors = ["cook"] }:
         two people, and one job between them *)

      let g' = Jobs.(g |> add_vertex "wash" |> add_edge "cat" "wash")
      let r' = B.saturate g' ["ann"; "bob"; "cat"]
      (* Ok [("bob", "cook"); ("ann", "drive"); ("cat", "wash")] *)
    ]}

    A matching {e saturates} a list of vertices [ls] when each of them is in
    a pair. Hall's theorem: one does, exactly when any [k] vertices of [ls]
    have at least [k] successors between them. {!module-type-Bipartite.saturate} finds
    the matching, or [k] vertices with fewer: the {!deficiency}.

    Each pair is [(l, r)], along an edge [l -> r], with [l] in [ls]; no
    vertex is twice on the left, nor twice on the right. On a bipartite
    graph, with [ls] one side of it, this is the usual matching that
    covers that side. On a directed graph, it follows the edges out of
    [ls]. On any graph, it gives each vertex of [ls] a successor of its
    own: a vertex may be on the left of one pair and on the right of
    another, when the sides meet.

    It searches from each vertex of [ls] in turn for an {e augmenting
    path}: along an edge to a vertex not paired yet, if there is one, or
    else to one paired already, whose partner then looks for another, and
    so on. When the
    search from a vertex finds no path, it has seen successors that are all
    paired, and their partners, with that vertex, are one more than them,
    and have no successor that the search did not see: they are the
    [group], and the successors it saw are the [successors].

    {1 Maximum matchings}

    When no matching saturates [ls], {!module-type-Bipartite.maximum} still
    gives one with as many pairs as any:

    {[
      let ms = B.maximum g ["ann"; "bob"; "cat"]
      (* [("ann", "drive"); ("bob", "cook")]: two of the three, which is
         as many as there can be *)
    ]}

    It finds a maximum flow of the {e unit network} (see {!Flow}): a source,
    a sink, a left and a right copy of each vertex, and pairs of capacity
    [1]: from the source to the left copy of each vertex of [ls], from the
    left copy of [l] to the right copy of [r] for each edge [l -> r], and
    from the right copy of each vertex to the sink, by Dinitz's algorithm
    ({!Flow.S.dinitz}). The pairs [(l, r)] whose copies the flow joins are
    the matching.

    {1 Stable matchings}

    {[
      module Pref = Ordgraph.Make_ord (String)
      module M    = Matching.Stable (Pref) (Int)

      (* each edge weighs how much its tail likes its head: the more,
         the better *)
      let g = Pref.(empty |> add_vertex "a" |> add_vertex "b"
                    |> add_vertex "x" |> add_vertex "y"
                    |> add_weight 2 "a" "x" |> add_weight 1 "a" "y"
                    |> add_weight 2 "b" "x" |> add_weight 1 "b" "y"
                    |> add_weight 1 "x" "a" |> add_weight 2 "x" "b"
                    |> add_weight 1 "y" "a" |> add_weight 2 "y" "b")

      let ms = M.stable g ~proposers:["a"; "b"] ~acceptors:["x"; "y"]
      (* [("b", "x"); ("a", "y")]: both like x best, and x likes b best *)
    ]}

    Each vertex likes the others as much as the weights of its edges to
    them, by the order of the {!Score}: the heavier, the better. To give
    ranks instead, first choice [1], reverse the order:
    [struct type t = int let compare a b = Int.compare b a end].

    A proposer [p] and an acceptor [a] can be a pair when the edges
    [p -> a] and [a -> p] both have weights: in a directed graph, each
    gives its own; in an undirected one, the edge [p - a] has one weight,
    which both give. A missing edge is a pair that cannot be.

    The algorithm: while a proposer is free and has an acceptor left that
    it can be paired with, it asks the one it likes best of them, which
    holds it if it holds no one, or if it likes it better than the one it
    holds; that one is then free. At the end, each acceptor and the
    proposer it holds are a pair. The result is {e stable}: no proposer and
    acceptor that can be paired, each free or paired with one it likes
    less than the other, are left.

    Equal weights are ties, broken by the order in which the graph lists the
    edges. The result is then stable in the weak sense: a pair blocks only
    if each likes the other strictly better. With no ties, it is the best
    stable matching for the proposers: each gets the best partner it has in
    any stable matching, and so the result does not depend on the order of
    the proposers. Swap the two lists for the best for the acceptors.

    {1 What is proved}

    The algorithms are extracted from Rocq
    ([rocq-fungi/src/theory/algo/matching]), where it is proved, for every graph
    that keeps the laws of its view:

    - {b Hall's theorem}, both ways: a matching saturates [ls] exactly when
      any vertices of [ls] have at least as many successors between them.
    - {b [saturate] gives a matching} when it gives [Ok]: its pairs are
      edges, no vertex is twice on either side, each vertex of [ls] is on
      the left of a pair, and only those.
    - {b [saturate] gives the reason} when it gives [Error]: [group] has no
      vertex twice, and is taken from [ls]; [successors] has no vertex
      twice, holds every successor of each vertex of [group], and is
      shorter. So no matching saturates [ls].
    - {b [hall] decides Hall's condition.}
    - {b [maximum] gives a maximum matching}: its pairs are edges, with
      their left vertex in [ls], no vertex is twice on either side, and no
      matching with its left vertices in [ls] has more pairs. It has one
      pair for each vertex of [ls] exactly when Hall's condition holds.
      This is [rocq-fungi/src/theory/algo/flow/FlowMatching.v], over the maximum
      flows of [rocq-fungi/src/theory/algo/flow], by Dinitz's algorithm, with a
      number of phases that is proved enough.
    - {b [stable] gives a stable matching}, for weights in a total order:
      each pair is a proposer and an acceptor that rate each other, no
      vertex is twice on either side, and no pair blocks it.
    - {b It is the best for the proposers}, if no vertex gives two others
      weights that compare equal.

    Hall's theorem is proved by [saturate]: from a matching, any vertices of
    [ls] have a partner each, as many as they are; and if every part of
    [ls] has enough successors, [saturate] cannot give [Error], so it gives
    a matching.

    {1 Compared with [Graph]}

    [Fungi_legacy.Graph] has [Matching.hall], which checks Hall's condition by trying
    every subset of [ls], so takes time [2^n], and gives no matching; and
    [Matching.Compute.galeshapely], over its own graphs, for as many
    proposers as acceptors, each liking all the others. They are not
    proved; [test/graph/matching_tests.ml] checks them against this
    module.

    {1 Cost}

    [saturate] takes time [O(k (n + m) log n)] for [k] vertices in [ls], [n]
    vertices and [m] edges: a search from each vertex of [ls], through each
    edge once at most. The paths are short while many vertices are free, and
    grow long as they get few: on a random graph of 10000 + 10000 vertices
    and 40000 edges, it takes about half a second (see bench/README.md). It
    recurses once for each step of a path, so a graph with a very long
    augmenting path needs a deep stack. [stable] takes time
    [O(m log m)]: each proposer sorts its edges, then asks each acceptor
    once at most. *)

(** {1 Hall's theorem} *)

(** Why no matching saturates [ls]: the vertices [group] of [ls] have all
    their successors in [successors], which is shorter. Neither list has a
    vertex twice. *)
type 'a deficiency = { group : 'a list; successors : 'a list }

(** What {!module-Bipartite} gives. *)
module type Bipartite = sig
    (** The vertices. *)
    type elt

    (** The graphs, with weights of type ['w], which are not used. *)
    type 'w graph

    (** [saturate g ls]: [Ok ms], a matching of [g] that saturates [ls]:
        each pair [(l, r)] is along an edge [l -> r], each vertex of [ls] is
        on the left of a pair, only those are, and no vertex is twice on
        either side. Or [Error d]: some vertices of [ls] have fewer
        successors between them, so no such matching exists. *)
    val saturate : 'w graph -> elt list -> ((elt * elt) list, elt deficiency) result

    (** [maximum g ls]: a matching of [g] with as many pairs as any whose
        left vertices are in [ls]: each pair [(l, r)] is along an edge
        [l -> r], with [l] in [ls], and no vertex is twice on either side.
        It saturates [ls] exactly when {!hall} holds. A vertex of [ls] that
        is not one of [g], or that is there a second time, is left out. The
        pairs are in the order of [ls]. *)
    val maximum : 'w graph -> elt list -> (elt * elt) list

    (** [hall g ls]: whether Hall's condition holds on [ls]: any [k]
        vertices of [ls] have at least [k] successors between them. Then a
        matching saturates [ls]. *)
    val hall : 'w graph -> elt list -> bool
end

(** Matchings of the graphs of [G]:

    {[
      module B = Matching.Bipartite (Ordgraph.Make_undirected (Int))

      let perfect g left = B.hall g left
    ]} *)
module Bipartite (G : View.S) : Bipartite with type elt = G.elt and type 'w graph = 'w G.graph

(** {1 Stable matchings} *)

(** The weights, in a total order: [compare x y] is negative if [x] is
    liked less than [y], zero if as much, and positive if more. OCaml's
    [Int], [Float] and [String] are such modules as they are: {!module-Weight.module-type-Ordered}. *)
module type Score = Weight.Ordered

(** What {!module-Stable} gives. *)
module type Stable = sig
    (** The vertices. *)
    type elt

    (** The weights. *)
    type score

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** [stable g ~proposers ~acceptors]: a stable matching, as pairs
        [(p, a)] of a proposer and an acceptor, by the Gale-Shapley
        algorithm. A vertex in both lists has both parts, each apart. *)
    val stable : score graph -> proposers:elt list -> acceptors:elt list -> (elt * elt) list
end

(** Stable matchings of the graphs of [G], with weights [W]:

    {[
      module M = Matching.Stable (Ordgraph.Make_ord (String)) (Float)
    ]} *)
module Stable (G : View.Weighted) (W : Score)
    : Stable with type elt = G.elt and type score = W.t and type 'w graph = 'w G.graph

(** {1 Maximum matchings, online}

    A graph, the vertices to match, and a maximum matching, kept up to date
    as either changes: by the flows of {!module-type-Bipartite.maximum}, Dinitz's
    algorithm going on from the flow it had. A new vertex, edge or vertex to
    match leaves the matching one, and it grows by one pair at most. The
    code is extracted from rocq-fungi/src/theory/algo/flow/OnlineMatching.v,
    where it is proved against the offline maximum matching. *)

module type Online = sig
    (** The vertices. *)
    type elt

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** A graph, the vertices to match, its {e side}, and a maximum
        matching. *)
    type 'w t

    (** [create g ls]: [g], to match the vertices of [ls]. [ls] can have
        vertices that are not ones of [g] yet: they count once they are. *)
    val create : 'w graph -> elt list -> 'w t

    (** The graph. *)
    val graph : 'w t -> 'w graph

    (** The side, each once, in the order of the vertices. *)
    val side : 'w t -> elt list

    (** [add_vertex v m]: [m] with the vertex [v]. *)
    val add_vertex : elt -> 'w t -> 'w t

    (** [add_edge u v m]: [m] with the edge [u - v]. The matching grows by
        one pair at most, which one more search finds. *)
    val add_edge : elt -> elt -> 'w t -> 'w t

    (** [add_left l m]: [m], with [l] on the side to match. *)
    val add_left : elt -> 'w t -> 'w t

    (** [remove_vertex v m]: [m] without [v] and its edges. *)
    val remove_vertex : elt -> 'w t -> 'w t

    (** [remove_edge u v m]: [m] without the edge [u - v]. *)
    val remove_edge : elt -> elt -> 'w t -> 'w t

    (** [remove_left l m]: [m], with [l] no longer on the side. *)
    val remove_left : elt -> 'w t -> 'w t

    (** A maximum matching: pairs [(l, r)], [l] on the side and a vertex,
        [r] a neighbour of it, no vertex twice on the left nor twice on the
        right (on a bipartite graph with the side one part of it, the usual
        matchings), and as many as the offline
        {!module-type-Bipartite.maximum} finds
        ([online_offline], OnlineMatching.v, rocq-fungi/src/theory/algo/flow).
        It has every vertex of the side that is a vertex exactly when Hall's
        condition holds ([online_hall]). *)
    val matching : 'w t -> (elt * elt) list

    (** The number of pairs of {!matching}. *)
    val size : 'w t -> int
end

(** Maximum matchings in the graphs of [G]. The graph is any verified one, [G], with
    the order [Ord] on its vertices, as {!View.Of_undirected} takes them. [Ord]
    must be a total order whose [compare] is [0] only for equal vertices.


    {[
      module Jobs = Ordgraph.Make_undirected (String)
      module M    = Matching.Online (Jobs) (String)

      let g = Jobs.(empty |> add_vertex "ann" |> add_vertex "cook" |> add_edge "ann" "cook")
      let m = M.create g ["ann"; "bob"]
      let m = M.(m |> add_vertex "bob" |> add_vertex "waiter" |> add_edge "bob" "waiter")
      let _ = M.matching m  (* [("ann", "cook"); ("bob", "waiter")] *)
    ]} *)
module Online (G : Sigs.UndirectedSig) (Ord : Set.OrderedType with type t = G.elt)
    : Online with type elt = G.elt and type 'w graph = 'w G.graph
