(** Maximum flows and minimum cuts.

    The weight of each edge is its capacity: how much can go along it. A
    {e flow} from a [source] to a [sink] sends some amount along each edge,
    no more than its capacity and never below zero, and at every other
    vertex, as much leaves as comes in. Its {e value} is what leaves the
    source, less what comes back to it. A {e cut} is a set of vertices with
    the source in it and the sink not; its capacity is that of the edges
    that leave it. No flow is worth more than any cut, and a maximum flow is
    worth exactly as much as a minimum cut: the algorithms give both.

    {[
      module Net = Ordgraph.Make_ord (String)
      module F   = Flow.Make (Net) (Int)

      (* two roads from s to t, through a and through b *)
      let g = Net.(empty |> add_vertex "s" |> add_vertex "a" |> add_vertex "b" |> add_vertex "t"
                   |> add_weight 3 "s" "a" |> add_weight 2 "a" "t"
                   |> add_weight 2 "s" "b" |> add_weight 3 "b" "t")

      let r = F.dinitz g ~source:"s" ~sink:"t"
      (* Ok { value = 4; cut = ["s"; "a"]; flow = ... }: 2 through a, 2
         through b; the cut is s and a, which only a -> t (2) and s -> b (2)
         leave *)
    ]}

    {1 Residual graphs and augmenting paths}

    Given a flow, the {e residual capacity} of [u -> v] is how much more can
    go from [u] to [v]: what is left on the edge [u -> v], and what goes
    along [v -> u], which can be sent back. The edges with some left make the
    {e residual graph}. A path in it from the source to the sink is an
    {e augmenting path}: the flow can send the least residual capacity
    along it, one more {e round}, and be worth that much more. When no path
    is left, the vertices that the source still reaches in the residual
    graph are a cut that the flow fills, so the flow is a maximum one, and
    the cut a minimum one.

    {!S.edmonds_karp} takes a shortest path each time, by a breadth-first
    search, and needs at most [V * (2E + 1)] rounds for [V] vertices and [E]
    edges (an undirected edge counts as two); this is proved.
    {!S.ford_fulkerson} takes the first one a depth-first search finds, and
    may need as many rounds as the value of the flow: with integer
    capacities it ends, within [C - v + 1] rounds, [C] the capacity out of
    the source and [v] the value of [?initial]; this is proved. With
    [Float] ones it may not end, so give it [?max_rounds].
    {!S.dinitz} works in {e phases}: a breadth-first search gives each
    vertex its distance from the source, then it augments along shortest
    paths only, found depth first, until there is none left. Each phase
    makes the sink farther from the source, so at most [V] phases are
    needed; this is proved.

    {b Use {!S.dinitz}}: it is never much slower than the others, and often
    far faster. Where the capacities differ widely, as amounts of money do,
    Edmonds-Karp needs many more paths than its bound suggests: on a
    settlement network of 2000 banks with capacities from 1 to [10^12] yen,
    it took 18 s, and Dinitz 126 ms. [bench/README.md] has the numbers.

    {1 Large amounts and exact fractions}

    [Int] wraps around past [max_int] (about [4.6 * 10^18]), where the
    proofs, which take exact integers, no longer hold: for totals that
    could get there, use Zarith's [Z], which is a {!module-type-Weight} as it is
    ([Flow.Make (G) (Z)]), and costs no more than [Int] while the numbers
    fit in one. For fractions of a unit, use Zarith's [Q], exact, rather
    than [Float], whose rounding can leave a flow a little over a capacity.

    The flows of [u -> v] and [v -> u] are kept apart, so a graph may have an
    edge each way. On an undirected graph, the edge [u - v] is one each
    way, each with its weight as capacity. A weight below zero is a capacity
    of zero.

    {1 Starting from a flow}

    Both take [?initial], a flow to start from, such as the flow that goes
    through a network now: the result is then a maximum flow that changes
    it as it can. They check it first, and give [Error Not_a_flow] if it is
    not one.

    {1 Matchings}

    A matching problem is a flow problem: from a source to each vertex of
    one side, along each edge, and from each vertex of the other side to a
    sink, all with capacity [1]. A maximum flow is worth as many pairs as a
    maximum matching has, and the edges between the sides that it uses are
    such a matching. [examples/flow] does this;
    [rocq-fungi/src/theory/algo/flow/HallFlow.v] proves that the flow is worth
    one per vertex of the side exactly when Hall's condition holds on it, as
    {!Matching.module-type-Bipartite.hall} decides, and that a maximum flow
    gives a maximum matching.
    {!Matching.module-type-Bipartite.maximum} builds the network and does
    it, with that proof ([rocq-fungi/src/theory/algo/flow/FlowMatching.v]).

    {1 What is proved}

    The algorithms are extracted from Rocq ([rocq-fungi/src/theory/algo/flow]),
    where it is proved, for every graph that keeps the laws of its view, that
    when they give [Ok r]:

    - [r.flow] is a flow: within the capacities, and kept at every vertex
      but the source and the sink;
    - it is worth at least as much as [?initial], and [r.value] is its
      value;
    - [r.cut] is a cut, its capacity is [r.value], and no cut is smaller;
    - so no flow is worth more than [r.flow].

    And that they give [Error Not_a_flow] only for an [?initial] that is not
    a flow, [Error] [Same_vertex] or [Not_a_vertex] only when the source
    and the sink are so, and [Error (Out_of_rounds _)] only with a flow
    within the capacities, worth at least as much as [?initial]. And that
    {!S.edmonds_karp}, with at least [V * (2E + 1)] rounds, its default,
    and {!S.dinitz}, with at least [V] phases, its default, never give
    [Error (Out_of_rounds _)]; nor does {!S.ford_fulkerson} with integer
    capacities and at least [C - v + 1] rounds, as above.

    {1 Compared with [Graph]}

    [Graph.Flow] has [edmondskarp] and [fordfulkerson], over a mutable
    table, faster but not proved; [test/graph/flow_tests.ml] checks them
    against this module.

    {1 Cost}

    Each round takes [O((V + E) log V)]: a search of the residual graph,
    which stops once it reaches the sink, and the path. Edmonds-Karp then takes [O(V E (V + E) log V)] at most.
    A phase of Dinitz's algorithm takes [O(V E log V)] at most, and much
    less in practice; on unit networks, such as those of matchings, few
    phases are needed. [bench/README.md] compares them. *)

(** What the algorithms need of the weights: {!module-Weight.module-type-Group}, a sum, its
    inverse [sub] and a total order that sums keep. OCaml's [Int] and
    [Float], and Zarith's [Z] and [Q], are such modules as they are. *)
module type Weight = Weight.Group

(** What {!Make} gives. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The weights: the capacities, and the flows. *)
    type weight

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** A flow: how much goes along each edge. *)
    type flow

    (** No flow anywhere. *)
    val empty : flow

    (** [of_list l]: the flow with [x] on [u -> v] for each [(u, v, x)] of
        [l], and nothing elsewhere. A pair twice has the last of its
        amounts. *)
    val of_list : (elt * elt * weight) list -> flow

    (** [to_list f]: each [(u, v, x)] such that [f] sends [x] along
        [u -> v], and [x] is not zero, [u] then [v] in the order of the
        vertices. *)
    val to_list : flow -> (elt * elt * weight) list

    (** [flow_on f u v]: what [f] sends along [u -> v]; zero if nothing. *)
    val flow_on : flow -> elt -> elt -> weight

    (** [is_flow g ~source ~sink f]: whether [f] is a flow of [g] from
        [source] to [sink]. *)
    val is_flow : weight graph -> source:elt -> sink:elt -> flow -> bool

    (** [value g f s]: what leaves [s] in [f], less what comes back to it. *)
    val value : weight graph -> flow -> elt -> weight

    (** A maximum flow, its value, and a minimum cut: the vertices that the
        source reaches in the residual graph. *)
    type maximum = { flow : flow; value : weight; cut : elt list }

    (** Why there is no result. *)
    type error =
        | Same_vertex          (** The source is the sink. *)
        | Not_a_vertex of elt  (** The source, or the sink, is not a vertex. *)
        | Not_a_flow           (** [?initial] is not a flow. *)
        | Out_of_rounds of flow
            (** [?max_rounds] augmenting paths (phases, for {!dinitz}) were
                not enough; the flow they gave. *)

    (** [edmonds_karp g ~source ~sink]: a maximum flow, by shortest
        augmenting paths. [?initial] is the flow to start from, by default
        {!empty}; [?max_rounds] is how many paths to take at most, by
        default [V * (2E + 1)], which is proved to be enough: without
        [?max_rounds], it never gives [Out_of_rounds]. *)
    val edmonds_karp :
        ?initial:flow -> ?max_rounds:int -> weight graph -> source:elt -> sink:elt -> (maximum, error) result

    (** [ford_fulkerson g ~source ~sink]: the same, by the augmenting paths
        that a depth-first search finds. [?max_rounds] is [max_int] by
        default; with integer capacities, the capacity out of the source,
        less the value of [?initial], plus one, is proved to be enough. *)
    val ford_fulkerson :
        ?initial:flow -> ?max_rounds:int -> weight graph -> source:elt -> sink:elt -> (maximum, error) result

    (** [dinitz g ~source ~sink]: the same, by Dinitz's algorithm.
        [?max_rounds] is how many phases to take at most, by default [V],
        which is proved to be enough: without [?max_rounds], it never gives
        [Out_of_rounds]. *)
    val dinitz :
        ?initial:flow -> ?max_rounds:int -> weight graph -> source:elt -> sink:elt -> (maximum, error) result
end

(** Maximum flows in the graphs of [G], with weights [W]:

    {[
      module F = Flow.Make (Ordgraph.Make_ord (Int)) (Int)
    ]} *)
module Make (G : View.Weighted) (W : Weight)
    : S with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph

(** {1 Maximum flows, online}

    A graph, a source and a sink, and a maximum flow, kept up to date as the
    graph changes: Dinitz's algorithm goes on from the flow it had, where
    {!Make} would start again from no flow. A new vertex, edge or capacity
    leaves it a flow, and the algorithm only has to find what the change
    adds. The code is extracted from
    rocq-fungi/src/theory/algo/flow/OnlineFlow.v, where it is proved against
    {!S.dinitz} from no flow. *)

module type Online = sig
    (** The vertices. *)
    type elt

    (** The capacities, and the amounts of a flow. *)
    type weight

    (** The graphs, with weights of type ['w]. *)
    type 'w graph

    (** A graph, a source and a sink, and a maximum flow from the one to the
        other. *)
    type t

    (** The value of a maximum flow, and a minimum cut: the vertices that the
        source reaches in its residual graph. *)
    type maximum = { value : weight; cut : elt list }

    (** Why there is no maximum flow. *)
    type error =
        | Same_vertex          (** The source is the sink. *)
        | Not_a_vertex of elt  (** The source, or the sink, is not a vertex. *)

    (** [create g ~source ~sink]: [g], with a maximum flow, by Dinitz's
        algorithm ({!S.dinitz}). *)
    val create : weight graph -> source:elt -> sink:elt -> t

    (** The graph. *)
    val graph : t -> weight graph

    (** The source. *)
    val source : t -> elt

    (** The sink. *)
    val sink : t -> elt

    (** [add_vertex v n]: [n] with the vertex [v]. The flow is still one,
        and Dinitz's algorithm goes on from it. *)
    val add_vertex : elt -> t -> t

    (** [add_edge u v n]: [n] with the edge [u -> v], which has no capacity
        until it has a weight. *)
    val add_edge : elt -> elt -> t -> t

    (** [add_weight w u v n]: [n] with the capacity [w] on [u -> v]. If that
        is no less than it was, the flow is still one, and Dinitz's algorithm
        only looks for what the new capacity adds, which takes as many
        phases as there are new augmenting paths of different lengths;
        otherwise it starts from no flow. *)
    val add_weight : weight -> elt -> elt -> t -> t

    (** [remove_vertex v n]: [n] without [v] and its edges. The flow is used
        if it is still one, else Dinitz's algorithm starts from no flow. *)
    val remove_vertex : elt -> t -> t

    (** [remove_edge u v n]: [n] without the edge [u -> v]; the same. *)
    val remove_edge : elt -> elt -> t -> t

    (** The maximum flow's value and a minimum cut. Its value is the one
        Dinitz's algorithm gives from no flow ([online_offline],
        OnlineFlow.v, rocq-fungi/src/theory/algo/flow). *)
    val maximum : t -> (maximum, error) result

    (** [flow_on n u v]: what the maximum flow sends along [u -> v]. *)
    val flow_on : t -> elt -> elt -> weight

    (** Each [(u, v, x)] such that the maximum flow sends [x] along [u -> v],
        and [x] is not zero, [u] then [v] in the order of the vertices. *)
    val to_list : t -> (elt * elt * weight) list
end

(** Maximum flows in the graphs of [G], with capacities [W]. The graph is any verified one, [G], with
    the order [Ord] on its vertices, as {!View.Of_directed} takes them. [Ord]
    must be a total order whose [compare] is [0] only for equal vertices.


    {[
      module Net = Ordgraph.Make_ord (String)
      module F   = Flow.Online (Net) (String) (Int)

      let n = F.create Net.(empty |> add_vertex "s" |> add_vertex "t" |> add_weight 2 "s" "t")
                ~source:"s" ~sink:"t"
      let n = F.(n |> add_vertex "a" |> add_weight 3 "s" "a" |> add_weight 1 "a" "t")
      (* Ok { value = 3; cut = ... } *)
      let _ = F.maximum n
    ]} *)
module Online (G : Sigs.DirectedSig) (Ord : Set.OrderedType with type t = G.elt) (W : Weight)
    : Online with type elt = G.elt and type weight = W.t and type 'w graph = 'w G.graph
