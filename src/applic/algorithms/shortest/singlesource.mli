(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/path/Walks.v, Relax.v, Dijkstra.v, BellmanFord.v and
   Single.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Single-source shortest paths, over a view of a graph.

    Dijkstra's algorithm (Dijkstra.v) and Bellman-Ford (BellmanFord.v),
    over the weighted view of a graph (model/View.v), giving the same
    [tree]: the start, and for each vertex reached, its distance and its
    predecessor. [path] reads from it a shortest walk, and [distance] its
    cost. An edge with no weight is not used. A vertex that is not reached
    has no [path]: its distance is infinite, as none is given.

    Each fails in its own way: [dijkstra] gives an edge of weight below
    [zero] if there is one, and [bellman_ford] a closed walk of negative cost
    that the start reaches, if there is one, as with such a walk the shortest
    walks are not defined.

    - [SingleSource] is the code, extracted to OCaml.
    - [SingleSourceLaws] proves it, for every graph [g] of the view, with
      [wt] its weights ([G.weight_of g]):
      - [dijkstra_path], [bellman_ford_path]: a [path] is a shortest walk;
      - [dijkstra_reach], [bellman_ford_reach]: a vertex has a [path]
        exactly when a walk from the start reaches it; when every edge has a
        weight, exactly when it is [reachable] from the start
        ([dijkstra_reachable], [bellman_ford_reachable]);
      - [dijkstra_distance], [bellman_ford_distance]: [distance] is the
        cost of the [path];
      - [dijkstra_negative], [dijkstra_nonneg]: [dijkstra] fails exactly when
        an edge weighs less than [zero], and then gives one;
      - [bellman_ford_cycle], [bellman_ford_neg_iff]: [bellman_ford] fails
        exactly when the start reaches a closed walk of negative cost, and
        then gives one, unless the list is empty (see BellmanFord.v);
      - [agree]: where both give a tree, the distances are the same. *)

val last : 'a1 list -> 'a1 -> 'a1



module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type WeightSig = Sigs.WeightSig

module type WeightedViewSig = Sigs.WeightedViewSig

(** The weights of the shortest-path algorithms: [LawfulWeightSig] with
    [CancelLaws]. *)
module type LawfulPathWeightSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool
 end

(** [lexleb leb a b]: [a] comes before or with [b], comparing the weights by
    [leb], then the numbers of edges. *)
val lexleb : ('a1 -> 'a1 -> bool) -> ('a1 * int) -> ('a1 * int) -> bool

(** [dplus add a w]: the distance [a], one edge of weight [w] further. *)
val dplus : ('a1 -> 'a1 -> 'a1) -> ('a1 * int) -> 'a1 -> 'a1 * int

module Walks :
 functor (W:LawfulPathWeightSig) ->
 sig
  (** [x < y]. *)
  val ltb : W.t -> W.t -> bool

  (** The cost of the walk from [x] along [l], added to [acc]. *)
  val cost_from :
    ('a1 -> 'a1 -> W.t option) -> 'a1 -> W.t -> 'a1 list -> W.t option

  (** The cost of a walk: the sum of the weights of its edges; [None] if it
      is not a walk. *)
  val cost : ('a1 -> 'a1 -> W.t option) -> 'a1 list -> W.t option
 end

(** Pairs of a distance and a vertex, nearest first. Two pairs are equal
    when their distances and vertices are. *)
module QOrder :
 functor (W:LawfulPathWeightSig) ->
 functor (V:EqSig) ->
 sig
  module WK :
   sig
    val ltb : W.t -> W.t -> bool

    val cost_from :
      ('a1 -> 'a1 -> W.t option) -> 'a1 -> W.t -> 'a1 list -> W.t option

    val cost : ('a1 -> 'a1 -> W.t option) -> 'a1 list -> W.t option
   end

  type t = (W.t * int) * V.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end

module Dijkstra :
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (S:SetSig with type elt = V.t) ->
 functor (M:MapSig with type key = V.t) ->
 functor (Q:sig
  type t = (W.t * int) * V.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : Q.t -> t -> t

  val find_min : t -> Q.t option

  val delete_min : t -> (Q.t * t) option

  val elements : t -> Q.t list
 end) ->
 sig
  (** A distance: a weight, and a number of edges. *)
  type dist = W.t * int

  (** For each vertex reached, its distance, and its predecessor. *)
  type tree = (dist * V.t) M.t

  (** Only [s] reached, at distance [zero], with no edges. *)
  val init : V.t -> tree

  (** [relax u du v w d]: the edge [u -> v], of weight [w], from [u] at
      distance [du]. If it leads to [v] more cheaply than [d] has, the new
      state, where [u] is [v]'s predecessor; [None] if it does not. *)
  val relax : V.t -> dist -> V.t -> W.t -> tree -> tree option

  (** [back s d fuel v acc]: the walk from [s] to [v] along the predecessors,
      in front of [acc], in at most [fuel] steps. *)
  val back : V.t -> tree -> int -> V.t -> V.t list -> V.t list option

  (** [path s d t]: the walk from [s] to [t] along the predecessors, and its
      cost; [None] if [t] is not reached. It has as many steps as [t]'s
      distance has edges. *)
  val path : V.t -> tree -> V.t -> (V.t list * W.t) option

  (** [t]'s distance from [s], if it is reached. *)
  val distance : tree -> V.t -> W.t option

  (** [k] steps back along the predecessors from [x]. *)
  val back_n : tree -> int -> V.t -> V.t

  (** [collect d y fuel cur acc]: back along the predecessors from [cur],
      putting each in front of [acc], until [y] comes back. *)
  val collect : tree -> V.t -> int -> V.t -> V.t list -> V.t list option

  (** The weight of the edge [u -> v], from [adj]. *)
  val weight : (V.t -> (V.t * W.t) list) -> V.t -> V.t -> W.t option

  (** The cost of the walk from [x] along [l], added to [acc]. *)
  val wcost :
    (V.t -> (V.t * W.t) list) -> V.t -> W.t -> V.t list -> W.t option

  (** Whether [c] is a closed walk of negative cost, from a vertex that [d]
      has reached. *)
  val negative : (V.t -> (V.t * W.t) list) -> tree -> V.t list -> bool

  (** A closed walk along the predecessors: [n] steps back from [x], then
      on until that vertex comes back. *)
  val cycle_of : int -> tree -> V.t -> V.t list option

  (** [cycle_of n d x], if it is a closed walk of negative cost from a
      vertex that [d] has reached; [[]] if not. *)
  val checked_cycle :
    int -> (V.t -> (V.t * W.t) list) -> tree -> V.t -> V.t list

  (** An edge [u -> v] of weight below [zero], [u] in [vs], if there is
      one. *)
  val negative_edge :
    (V.t -> (V.t * W.t) list) -> V.t list -> (V.t * V.t) option

  (** Relax the edge from [u], at distance [du], to [fst vw], of weight
      [snd vw], unless that is settled; if it leads there more cheaply, put
      the new distance in the heap. *)
  val visit : S.t -> V.t -> dist -> (tree * H.t) -> (V.t * W.t) -> tree * H.t

  (** Every edge of [l], from [u]. *)
  val scan :
    S.t -> V.t -> dist -> (V.t * W.t) list -> (tree * H.t) -> tree * H.t

  (** [loop adj fuel settled d h]: take the nearest pair out of [h]; if its
      vertex is not yet settled, settle it and relax the edges from it. Until
      [h] is empty, in at most [fuel] steps. *)
  val loop : (V.t -> (V.t * W.t) list) -> int -> S.t -> tree -> H.t -> tree

  (** [dijkstra vs adj s]: the shortest-path tree from [s]; or an edge
      [(u, v)] of weight below [zero], if there is one. *)
  val dijkstra :
    V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t * V.t) Either.t
 end

module BellmanFord :
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 sig
  (** A distance: a weight, and a number of edges. *)
  type dist = W.t * int

  (** For each vertex reached, its distance, and its predecessor. *)
  type tree = (dist * V.t) M.t

  (** Only [s] reached, at distance [zero], with no edges. *)
  val init : V.t -> tree

  (** [relax u du v w d]: the edge [u -> v], of weight [w], from [u] at
      distance [du]. If it leads to [v] more cheaply than [d] has, the new
      state, where [u] is [v]'s predecessor; [None] if it does not. *)
  val relax : V.t -> dist -> V.t -> W.t -> tree -> tree option

  (** [back s d fuel v acc]: the walk from [s] to [v] along the predecessors,
      in front of [acc], in at most [fuel] steps. *)
  val back : V.t -> tree -> int -> V.t -> V.t list -> V.t list option

  (** [path s d t]: the walk from [s] to [t] along the predecessors, and its
      cost; [None] if [t] is not reached. It has as many steps as [t]'s
      distance has edges. *)
  val path : V.t -> tree -> V.t -> (V.t list * W.t) option

  (** [t]'s distance from [s], if it is reached. *)
  val distance : tree -> V.t -> W.t option

  (** [k] steps back along the predecessors from [x]. *)
  val back_n : tree -> int -> V.t -> V.t

  (** [collect d y fuel cur acc]: back along the predecessors from [cur],
      putting each in front of [acc], until [y] comes back. *)
  val collect : tree -> V.t -> int -> V.t -> V.t list -> V.t list option

  (** The weight of the edge [u -> v], from [adj]. *)
  val weight : (V.t -> (V.t * W.t) list) -> V.t -> V.t -> W.t option

  (** The cost of the walk from [x] along [l], added to [acc]. *)
  val wcost :
    (V.t -> (V.t * W.t) list) -> V.t -> W.t -> V.t list -> W.t option

  (** Whether [c] is a closed walk of negative cost, from a vertex that [d]
      has reached. *)
  val negative : (V.t -> (V.t * W.t) list) -> tree -> V.t list -> bool

  (** A closed walk along the predecessors: [n] steps back from [x], then
      on until that vertex comes back. *)
  val cycle_of : int -> tree -> V.t -> V.t list option

  (** [cycle_of n d x], if it is a closed walk of negative cost from a
      vertex that [d] has reached; [[]] if not. *)
  val checked_cycle :
    int -> (V.t -> (V.t * W.t) list) -> tree -> V.t -> V.t list

  (** The edges [(u, v, w)], from the edges [adj u] of each vertex [u]. *)
  val edges :
    V.t list -> (V.t -> (V.t * W.t) list) -> ((V.t * V.t) * W.t) list

  (** Relax one edge from a vertex reached; the second result is the last
      vertex changed. *)
  val step : (tree * V.t option) -> ((V.t * V.t) * W.t) -> tree * V.t option

  (** A round: every edge, once. [None] if it changed nothing. *)
  val round : ((V.t * V.t) * W.t) list -> tree -> tree * V.t option

  (** [rounds es k d]: rounds until one changes nothing, the tree then; if
      [k + 1] rounds all change something, the last tree, and the last
      vertex changed. *)
  val rounds :
    ((V.t * V.t) * W.t) list -> int -> tree -> (tree, tree * V.t) Either.t

  (** [bellman_ford vs adj s]: the shortest-path tree from [s]; or a closed
      walk of negative cost that can be reached from [s], if there is one. *)
  val bellman_ford :
    V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t list) Either.t
 end

(** The shortest paths over the graphs of [G], with weights [W], vertices
    [V], a set [S] and a map [M] of them, and for Dijkstra's algorithm a heap
    [H] of the pairs [(distance, vertex)] ordered by [Q]. For example, as
    ListImpl.v does:
    {v
    Module ZQ     := Relax.QOrder ZWeight NatEq.
    Module ZHeap  := support.FibHeap.Laws ZQ.
    Module ZPaths := Single.SingleSourceLaws ZWeight NatEq NatSet NatMap
                       ZQ ZHeap NatDirectedView.
    v}
    [SingleSourceLaws] takes the same arguments, with their laws, and has the
    proofs too; [SingleSource] has the code only. *)
module SingleSource :
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (S:SetSig with type elt = V.t) ->
 functor (M:MapSig with type key = V.t) ->
 functor (Q:sig
  type t = (W.t * int) * V.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : Q.t -> t -> t

  val find_min : t -> Q.t option

  val delete_min : t -> (Q.t * t) option

  val elements : t -> Q.t list
 end) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 sig
  module D :
   sig
    type dist = W.t * int

    type tree = (dist * V.t) M.t

    val init : V.t -> tree

    val relax : V.t -> dist -> V.t -> W.t -> tree -> tree option

    val back : V.t -> tree -> int -> V.t -> V.t list -> V.t list option

    val path : V.t -> tree -> V.t -> (V.t list * W.t) option

    val distance : tree -> V.t -> W.t option

    val back_n : tree -> int -> V.t -> V.t

    val collect : tree -> V.t -> int -> V.t -> V.t list -> V.t list option

    val weight : (V.t -> (V.t * W.t) list) -> V.t -> V.t -> W.t option

    val wcost :
      (V.t -> (V.t * W.t) list) -> V.t -> W.t -> V.t list -> W.t option

    val negative : (V.t -> (V.t * W.t) list) -> tree -> V.t list -> bool

    val cycle_of : int -> tree -> V.t -> V.t list option

    val checked_cycle :
      int -> (V.t -> (V.t * W.t) list) -> tree -> V.t -> V.t list

    val negative_edge :
      (V.t -> (V.t * W.t) list) -> V.t list -> (V.t * V.t) option

    val visit :
      S.t -> V.t -> dist -> (tree * H.t) -> (V.t * W.t) -> tree * H.t

    val scan :
      S.t -> V.t -> dist -> (V.t * W.t) list -> (tree * H.t) -> tree * H.t

    val loop : (V.t -> (V.t * W.t) list) -> int -> S.t -> tree -> H.t -> tree

    val dijkstra :
      V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t * V.t)
      Either.t
   end

  module B :
   sig
    type dist = W.t * int

    type tree = (dist * V.t) M.t

    val init : V.t -> tree

    val relax : V.t -> dist -> V.t -> W.t -> tree -> tree option

    val back : V.t -> tree -> int -> V.t -> V.t list -> V.t list option

    val path : V.t -> tree -> V.t -> (V.t list * W.t) option

    val distance : tree -> V.t -> W.t option

    val back_n : tree -> int -> V.t -> V.t

    val collect : tree -> V.t -> int -> V.t -> V.t list -> V.t list option

    val weight : (V.t -> (V.t * W.t) list) -> V.t -> V.t -> W.t option

    val wcost :
      (V.t -> (V.t * W.t) list) -> V.t -> W.t -> V.t list -> W.t option

    val negative : (V.t -> (V.t * W.t) list) -> tree -> V.t list -> bool

    val cycle_of : int -> tree -> V.t -> V.t list option

    val checked_cycle :
      int -> (V.t -> (V.t * W.t) list) -> tree -> V.t -> V.t list

    val edges :
      V.t list -> (V.t -> (V.t * W.t) list) -> ((V.t * V.t) * W.t) list

    val step : (tree * V.t option) -> ((V.t * V.t) * W.t) -> tree * V.t option

    val round : ((V.t * V.t) * W.t) list -> tree -> tree * V.t option

    val rounds :
      ((V.t * V.t) * W.t) list -> int -> tree -> (tree, tree * V.t) Either.t

    val bellman_ford :
      V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t list)
      Either.t
   end

  (** The edges from [u] that have a weight, as pairs [(v, w)]. *)
  val adj : W.t G.graph -> V.t -> (V.t * W.t) list

  (** The start, and for each vertex reached, its distance (a weight and a
      number of edges) and its predecessor. *)
  type tree = V.t * D.tree

  (** The start. *)
  val source : tree -> V.t

  (** [dijkstra g s]: the shortest paths from [s]; or an edge [(u, v)] of [g]
      of weight below [zero], if there is one. In time [O((n + m) log m)],
      [n] being the number of vertices and [m] of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]. *)
  val dijkstra : W.t G.graph -> V.t -> (tree, V.t * V.t) Either.t

  (** [bellman_ford g s]: the shortest paths from [s]; or a closed walk of
      negative cost that [s] reaches, if there is one, as its vertices, the
      first one again at the end. In time [O(n m)], with a map whose
      operations take [O(log n)] more. *)
  val bellman_ford : W.t G.graph -> V.t -> (tree, V.t list) Either.t

  (** [path r t]: a shortest walk from the start to [t], as its vertices, the
      start first, and its cost; [None] if no walk from the start reaches
      [t]. *)
  val path : tree -> V.t -> (V.t list * W.t) option

  (** [distance r t]: the cost of a shortest walk from the start to [t];
      [None] if no walk from the start reaches [t]. *)
  val distance : tree -> V.t -> W.t option
 end
