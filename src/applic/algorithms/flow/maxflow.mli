(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/flow/Augmenting.v, Flow.v, FlowMatching.v, OnlineFlow.v and
   OnlineMatching.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Maximum matchings, by maximum flows.

    HallFlow.v reads a matching off any flow of the unit network
    ([flow_matching]), and a maximum one off a maximum flow
    ([max_flow_matching]). This runs it: [max_matching vs succs ls] builds
    the unit network, finds a maximum flow by Dinitz's algorithm
    (Dinitz.v), with as many phases as are proved enough, and gives the
    pairs [(l, r)] with a unit of flow along [Lft l -> Rgt r].

    - [max_matching_spec]: what it gives is a matching of [g], its pairs
      from [ls], and no other matching with its pairs from [ls] has more.
    - [max_matching_hall]: so it has [length ls] pairs exactly when Hall's
      condition holds on [ls] (Bipartite.v), and saturates [ls] then
      ([max_matching_saturates]).

    The network's nodes are [node V] (HallFlow.v): [NodeSet] and [NodeMap]
    are the sets and maps of them, from those of [V]. Its capacities are
    [one] on the pairs of the network, in weights [W] that the code takes
    ([UnitGroupSig]); the proofs take the integers ([ZUnit]), as
    HallFlow.v does.

    Augment.v finds a matching that saturates [ls], if any, by augmenting
    paths in [g] itself; this finds a maximum one, saturating or not. *)

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type DirectedSig = Sigs.DirectedSig

module type UndirectedSig = Sigs.UndirectedSig

module type WeightedViewSig = Sigs.WeightedViewSig

module type FrontierSig = Sigs.FrontierSig

(** A list, newest item first. *)
module Lifo = Traversal.Lifo

(** What a fold's function says after each visit: go on, or stop here. Both
    carry what the fold has so far. *)
type 'a step = 'a Traversal.step =
| Continue of 'a
| Stop of 'a

(** The traversal, with sets [S] of vertices and the frontier [F]. *)
module Search = Traversal.Search

module type PathGroupSig = Sigs.PathGroupSig

(** What augmenting found: a path from the source to the sink, as its
    vertices; or the vertices it reached, which make a cut. *)
type 'v found =
| Path of 'v list
| Cut of 'v list

(** What [max_flow] gives. *)
type ('f, 'v) outcome =
| Maximum of 'f * 'v list
| Stopped of 'f
| Rejected

(** [Reach.visits vs r s t]: what [Search.visits vs r [s]] visits
    (Traversal.v), up to [t]: it stops once it has visited [t]. *)
module Reach :
 functor (S:SetSig) ->
 functor (F:FrontierSig) ->
 sig
  module T :
   sig
    type item = S.elt option * S.elt

    val push_all :
      S.elt option -> S.elt list -> item F.t -> int -> item F.t * int

    val next : int -> item F.t -> S.t -> (item option * item F.t) * int

    val first_new : S.elt list -> S.t -> (S.elt * S.elt list) option

    val go :
      (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 -> 'a1 step) ->
      S.elt list -> S.elt list -> item F.t -> int -> S.t -> 'a1 -> 'a1

    val fold_until :
      S.elt list -> (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 ->
      'a1 step) -> S.elt list -> 'a1 -> 'a1

    val fold :
      S.elt list -> (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 ->
      'a1) -> S.elt list -> 'a1 -> 'a1

    val visits :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list -> item list
   end

  val visits :
    S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> T.item list
 end

module Augmenting :
 functor (W:PathGroupSig) ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** What a traversal visits, in order, each with its parent, from the
      start vertices, along the successors given (Traversal.v). *)
  type item = S.elt option * S.elt

  (** [same x y]: [x = y], decided by the set. *)
  val same : S.elt -> S.elt -> bool

  (** [zero < x] *)
  val pos : W.t -> bool

  val eqw : W.t -> W.t -> bool

  val wmin : W.t -> W.t -> W.t

  (** [sumw l h]: the sum of [h x] over [l]. *)
  val sumw : S.elt list -> (S.elt -> W.t) -> W.t

  (** [cap wt u v]: the capacity of [u -> v], its weight; [zero] if it has
      none, or one below [zero]. *)
  val cap : (S.elt -> S.elt -> W.t option) -> S.elt -> S.elt -> W.t

  type flow = W.t M.t M.t

  (** [fget f u v]: the flow of [u -> v]. *)
  val fget : flow -> S.elt -> S.elt -> W.t

  (** [fset f u v x]: [f], with [x] for the flow of [u -> v]. *)
  val fset : flow -> S.elt -> S.elt -> W.t -> flow

  (** How much more can go from [u] to [v]. *)
  val residual :
    (S.elt -> S.elt -> W.t option) -> flow -> S.elt -> S.elt -> W.t

  (** [push f (u, v) d]: send [d] from [u] to [v]: back along [v -> u] as
      far as it goes, the rest along [u -> v]. *)
  val push : flow -> (S.elt * S.elt) -> W.t -> flow

  (** [pairs p]: the edges of the path [p], one vertex to the next. *)
  val pairs : S.elt list -> (S.elt * S.elt) list

  (** [augment f es d]: push [d] along each of [es]. *)
  val augment : flow -> (S.elt * S.elt) list -> W.t -> flow

  (** [bottleneck wt f es]: the least residual capacity along [es]. *)
  val bottleneck :
    (S.elt -> S.elt -> W.t option) -> flow -> (S.elt * S.elt) list -> W.t

  val list_at : S.elt list M.t -> S.elt -> S.elt list

  val set_of : S.elt list -> S.t

  (** [transpose vs succs]: for each vertex, those with an edge to it. *)
  val transpose : S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t

  (** [neighbours vs succs pm]: for each vertex, those it has an edge to or
      from, each once: its successors, then its predecessors ([pm]) that are
      not successors too. *)
  val neighbours :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t -> S.elt list M.t

  (** The successors of [u] in the residual graph. *)
  val rsuccs :
    (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> flow -> S.elt ->
    S.elt list

  (** [trail vr cur acc]: the path to [cur], from the visits [vr], newest
      first: the parent of [cur] was visited before it, so it comes after
      it in [vr]. [acc] is the path from [cur] on. *)
  val trail : item list -> S.elt -> S.elt list -> S.elt list

  (** [search visits vs wt nb f s t]: traverse the residual graph from [s];
      the path to [t], if it is reached, or else the vertices reached. *)
  val search :
    (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
    S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> flow ->
    S.elt -> S.elt -> S.elt found

  (** [rounds visits vs wt nb s t fuel f]: augment [f] until no path is
      left, at most [fuel] times. *)
  val rounds :
    (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
    S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> S.elt
    -> S.elt -> int -> flow -> (flow, S.elt) outcome

  (** [level_step lv (p, v)]: [lv], with the level of [v]: [0] if it has
      no parent, one more than its parent's if it has one. *)
  val level_step : int M.t -> item -> int M.t

  (** [levels vis]: the level of each vertex visited, from the visits of
      a breadth-first search, each after its parent. *)
  val levels : item list -> int M.t

  (** [v] is on the level after [u]'s. *)
  val next_level : int M.t -> S.elt -> S.elt -> bool

  (** [u -> v] is an edge of the level graph, if [v] is a neighbour of
      [u]. *)
  val usable :
    int M.t -> (S.elt -> S.elt -> W.t option) -> flow -> S.elt -> S.elt ->
    bool

  (** The neighbours of [u] that may still lead to the sink: all of them
      at first, fewer as the search finds that some do not. *)
  val current : S.elt list M.t -> S.elt list M.t -> S.elt -> S.elt list

  (** [scan go ok u cs rest]: try the neighbours [cs] of [u], in turn, that
      [ok] allows, with [go], which searches on from each. The first to find
      a path stays first in what [rest] keeps for [u], so that the next
      search tries it again; those before it are dropped, and all of them
      if none finds one. *)
  val scan :
    (S.elt -> S.elt list M.t -> S.elt list M.t * S.elt list option) -> (S.elt
    -> bool) -> S.elt -> S.elt list -> S.elt list M.t -> S.elt list
    M.t * S.elt list option

  (** [dfs wt nb lv f t fuel u rest]: a path from [u] to [t] in the level
      graph, depth first, at most [fuel] edges long, and what [rest] keeps
      then. *)
  val dfs :
    (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int M.t -> flow ->
    S.elt -> int -> S.elt -> S.elt list M.t -> S.elt list M.t * S.elt list
    option

  (** [block wt nb lv depth s t fuel f rest]: augment [f] along the paths of
      the level graph, at most [fuel] of them, until there is none: then
      [(f', true)]; [(f', false)] if [fuel] runs out first. *)
  val block :
    (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int M.t -> int ->
    S.elt -> S.elt -> int -> flow -> S.elt list M.t -> flow * bool

  (** [phases visits vs wt nb na s t fuel f]: at most [fuel] phases of
      Dinitz's algorithm, each of at most [na + 1] paths. *)
  val phases :
    (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
    S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int ->
    S.elt -> S.elt -> int -> flow -> (flow, S.elt) outcome

  (** Every flow in [f] is at least [zero] and at most its capacity, and at
      every vertex but [s] and [t] what comes in goes out. *)
  val feasibleb :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t -> (S.elt -> S.elt
    -> W.t option) -> S.elt -> S.elt -> flow -> bool

  (** [value succs pm f s]: what leaves [s], less what comes back. *)
  val value : (S.elt -> S.elt list) -> S.elt list M.t -> flow -> S.elt -> W.t

  (** [max_flow visits vs succs wt s t f fuel]: a maximum flow from [s] to
      [t], from the flow [f], by at most [fuel] augmenting paths that
      [visits] finds. *)
  val max_flow :
    (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
    S.elt list -> (S.elt -> S.elt list) -> (S.elt -> S.elt -> W.t option) ->
    S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome

  (** [dinitz visits vs succs wt s t f fuel]: the same, by Dinitz's
      algorithm, at most [fuel] phases, with [visits] a breadth-first
      search. *)
  val dinitz :
    (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
    S.elt list -> (S.elt -> S.elt list) -> (S.elt -> S.elt -> W.t option) ->
    S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome
 end

module Layers :
 functor (S:SetSig) ->
 sig
  type item = S.elt option * S.elt

  val discover : S.elt -> (S.t * item list) -> S.elt -> S.t * item list

  val explore :
    (S.elt -> S.elt list) -> S.elt -> (S.t * item list) -> S.elt ->
    S.t * item list

  val grow :
    (S.elt -> S.elt list) -> S.elt -> int -> S.elt list -> S.t -> item list
    -> item list

  val visits :
    S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list
 end

(** Maximum flows in the graphs of [G], with weights [W] (which can be
    subtracted), and sets [S] and maps [M] of the vertices. For example, as
    ListImpl.v does:
    {v
    Module ZFlow := Flow.FlowLaws ZWeight NatSet NatMap NatView.
    v}
    [FlowLaws] takes the same arguments, with their laws, and has the
    proofs too; [Flow] has the code only. *)
module Flow :
 functor (W:PathGroupSig) ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:WeightedViewSig with type elt = S.elt) ->
 sig
  module A :
   sig
    type item = S.elt option * S.elt

    val same : S.elt -> S.elt -> bool

    val pos : W.t -> bool

    val eqw : W.t -> W.t -> bool

    val wmin : W.t -> W.t -> W.t

    val sumw : S.elt list -> (S.elt -> W.t) -> W.t

    val cap : (S.elt -> S.elt -> W.t option) -> S.elt -> S.elt -> W.t

    type flow = W.t M.t M.t

    val fget : flow -> S.elt -> S.elt -> W.t

    val fset : flow -> S.elt -> S.elt -> W.t -> flow

    val residual :
      (S.elt -> S.elt -> W.t option) -> flow -> S.elt -> S.elt -> W.t

    val push : flow -> (S.elt * S.elt) -> W.t -> flow

    val pairs : S.elt list -> (S.elt * S.elt) list

    val augment : flow -> (S.elt * S.elt) list -> W.t -> flow

    val bottleneck :
      (S.elt -> S.elt -> W.t option) -> flow -> (S.elt * S.elt) list -> W.t

    val list_at : S.elt list M.t -> S.elt -> S.elt list

    val set_of : S.elt list -> S.t

    val transpose : S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t

    val neighbours :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t -> S.elt list M.t

    val rsuccs :
      (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> flow -> S.elt ->
      S.elt list

    val trail : item list -> S.elt -> S.elt list -> S.elt list

    val search :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> flow
      -> S.elt -> S.elt -> S.elt found

    val rounds :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> S.elt
      -> S.elt -> int -> flow -> (flow, S.elt) outcome

    val level_step : int M.t -> item -> int M.t

    val levels : item list -> int M.t

    val next_level : int M.t -> S.elt -> S.elt -> bool

    val usable :
      int M.t -> (S.elt -> S.elt -> W.t option) -> flow -> S.elt -> S.elt ->
      bool

    val current : S.elt list M.t -> S.elt list M.t -> S.elt -> S.elt list

    val scan :
      (S.elt -> S.elt list M.t -> S.elt list M.t * S.elt list option) ->
      (S.elt -> bool) -> S.elt -> S.elt list -> S.elt list M.t -> S.elt list
      M.t * S.elt list option

    val dfs :
      (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int M.t -> flow ->
      S.elt -> int -> S.elt -> S.elt list M.t -> S.elt list M.t * S.elt list
      option

    val block :
      (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int M.t -> int ->
      S.elt -> S.elt -> int -> flow -> S.elt list M.t -> flow * bool

    val phases :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int
      -> S.elt -> S.elt -> int -> flow -> (flow, S.elt) outcome

    val feasibleb :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t -> (S.elt ->
      S.elt -> W.t option) -> S.elt -> S.elt -> flow -> bool

    val value :
      (S.elt -> S.elt list) -> S.elt list M.t -> flow -> S.elt -> W.t

    val max_flow :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt list) -> (S.elt -> S.elt -> W.t option)
      -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome

    val dinitz :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt list) -> (S.elt -> S.elt -> W.t option)
      -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome
   end

  module Bfs :
   sig
    type item = S.elt option * S.elt

    val discover : S.elt -> (S.t * item list) -> S.elt -> S.t * item list

    val explore :
      (S.elt -> S.elt list) -> S.elt -> (S.t * item list) -> S.elt ->
      S.t * item list

    val grow :
      (S.elt -> S.elt list) -> S.elt -> int -> S.elt list -> S.t -> item list
      -> item list

    val visits :
      S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list
   end

  module Dfs :
   sig
    module T :
     sig
      type item = S.elt option * S.elt

      val push_all :
        S.elt option -> S.elt list -> item Lifo.t -> int -> item Lifo.t * int

      val next :
        int -> item Lifo.t -> S.t -> (item option * item Lifo.t) * int

      val first_new : S.elt list -> S.t -> (S.elt * S.elt list) option

      val go :
        (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 -> 'a1 step)
        -> S.elt list -> S.elt list -> item Lifo.t -> int -> S.t -> 'a1 -> 'a1

      val fold_until :
        S.elt list -> (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1
        -> 'a1 step) -> S.elt list -> 'a1 -> 'a1

      val fold :
        S.elt list -> (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1
        -> 'a1) -> S.elt list -> 'a1 -> 'a1

      val visits :
        S.elt list -> (S.elt -> S.elt list) -> S.elt list -> item list
     end

    val visits :
      S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> T.item list
   end

  (** A flow: for each [u], the flow of each [u -> v]. *)
  type flow = A.flow

  (** No flow anywhere. *)
  val no_flow : flow

  (** [flow_of f u v]: the flow of [u -> v]; [zero] if [f] has none. *)
  val flow_of : flow -> S.elt -> S.elt -> W.t

  (** [set_flow f u v x]: [f], with [x] for the flow of [u -> v]. *)
  val set_flow : flow -> S.elt -> S.elt -> W.t -> flow

  (** [edmonds_karp g s t f fuel]: a maximum flow from [s] to [t], from
      [f], by at most [fuel] shortest augmenting paths. Each takes
      [O(V + E)], with maps and sets whose operations take [O(log V)]
      more. *)
  val edmonds_karp :
    W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome

  (** [ford_fulkerson g s t f fuel]: the same, the paths found depth
      first. *)
  val ford_fulkerson :
    W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome

  (** [dinitz g s t f fuel]: a maximum flow from [s] to [t], from [f], by
      Dinitz's algorithm, in at most [fuel] phases. Each takes [O(V E)],
      with maps and sets whose operations take [O(log V)] more; [V] are
      always enough. *)
  val dinitz :
    W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome

  (** [value g f s]: what leaves [s] in [f], less what comes back to it. *)
  val value : W.t G.graph -> flow -> S.elt -> W.t

  (** [is_flow g s t f]: whether [f] is a flow from [s] to [t]: within the
      capacities, and kept at every vertex but [s] and [t]. *)
  val is_flow : W.t G.graph -> S.elt -> S.elt -> flow -> bool
 end

(** The nodes of the unit network: the source, the sink, and a left and a
    right copy of each vertex. *)
type 'v node =
| Src
| Snk
| Lft of 'v
| Rgt of 'v

(** The capacities of the unit network: weights that can be subtracted
    ([PathGroupSig]), with [one], the capacity of each of its pairs. *)
module type UnitGroupSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool

  val sub : t -> t -> t

  val one : t
 end

(** A set of nodes: whether it has the source, the sink, and the sets of
    vertices whose left and right copies it has. *)
module NodeSet :
 functor (S:SetSig) ->
 sig
  type elt = S.elt node

  type nodes_set = { has_src : bool; has_snk : bool; lfts : S.t; rgts : S.t }

  val has_src : nodes_set -> bool

  val has_snk : nodes_set -> bool

  val lfts : nodes_set -> S.t

  val rgts : nodes_set -> S.t

  type t = nodes_set

  val empty : t

  val add : elt -> t -> t

  val remove : elt -> t -> t

  val mem : elt -> t -> bool

  val elements : t -> elt list
 end

(** A map from nodes: what the source and the sink are bound to, and the
    maps from the vertices for their left and right copies. *)
module NodeMap :
 functor (M:MapSig) ->
 sig
  type key = M.key node

  type 'a nodes_map = { at_src : 'a option; at_snk : 'a option;
                        at_lft : 'a M.t; at_rgt : 'a M.t }

  val at_src : 'a1 nodes_map -> 'a1 option

  val at_snk : 'a1 nodes_map -> 'a1 option

  val at_lft : 'a1 nodes_map -> 'a1 M.t

  val at_rgt : 'a1 nodes_map -> 'a1 M.t

  type 'x t = 'x nodes_map

  val empty : 'a1 t

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val find_opt : key -> 'a1 t -> 'a1 option

  val binding : key -> 'a1 option -> (key * 'a1) list

  val bindings : 'a1 t -> (key * 'a1) list
 end

(** [max_matching vs succs ls], for the graph with vertices [vs] and
    successors [succs], from sets [S] and maps [M] of its vertices. For
    example, as ListImpl.v does:
    {v
    Module NatFlowMatching := FlowMatching.FlowMatchingLaws NatSet NatMap.
    v}
    [FlowMatchingLaws] takes the integers for [W], with [1] for [one]. *)
module FlowMatching :
 functor (W:UnitGroupSig) ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  module NS :
   sig
    type elt = S.elt node

    type nodes_set = { has_src : bool; has_snk : bool; lfts : S.t; rgts : S.t }

    val has_src : nodes_set -> bool

    val has_snk : nodes_set -> bool

    val lfts : nodes_set -> S.t

    val rgts : nodes_set -> S.t

    type t = nodes_set

    val empty : t

    val add : elt -> t -> t

    val remove : elt -> t -> t

    val mem : elt -> t -> bool

    val elements : t -> elt list
   end

  module NM :
   sig
    type key = M.key node

    type 'a nodes_map = { at_src : 'a option; at_snk : 'a option;
                          at_lft : 'a M.t; at_rgt : 'a M.t }

    val at_src : 'a1 nodes_map -> 'a1 option

    val at_snk : 'a1 nodes_map -> 'a1 option

    val at_lft : 'a1 nodes_map -> 'a1 M.t

    val at_rgt : 'a1 nodes_map -> 'a1 M.t

    type 'x t = 'x nodes_map

    val empty : 'a1 t

    val add : key -> 'a1 -> 'a1 t -> 'a1 t

    val remove : key -> 'a1 t -> 'a1 t

    val find_opt : key -> 'a1 t -> 'a1 option

    val binding : key -> 'a1 option -> (key * 'a1) list

    val bindings : 'a1 t -> (key * 'a1) list
   end

  module A :
   sig
    type item = NS.elt option * NS.elt

    val same : NS.elt -> NS.elt -> bool

    val pos : W.t -> bool

    val eqw : W.t -> W.t -> bool

    val wmin : W.t -> W.t -> W.t

    val sumw : NS.elt list -> (NS.elt -> W.t) -> W.t

    val cap : (NS.elt -> NS.elt -> W.t option) -> NS.elt -> NS.elt -> W.t

    type flow = W.t NM.t NM.t

    val fget : flow -> NS.elt -> NS.elt -> W.t

    val fset : flow -> NS.elt -> NS.elt -> W.t -> flow

    val residual :
      (NS.elt -> NS.elt -> W.t option) -> flow -> NS.elt -> NS.elt -> W.t

    val push : flow -> (NS.elt * NS.elt) -> W.t -> flow

    val pairs : NS.elt list -> (NS.elt * NS.elt) list

    val augment : flow -> (NS.elt * NS.elt) list -> W.t -> flow

    val bottleneck :
      (NS.elt -> NS.elt -> W.t option) -> flow -> (NS.elt * NS.elt) list ->
      W.t

    val list_at : NS.elt list NM.t -> NS.elt -> NS.elt list

    val set_of : NS.elt list -> NS.t

    val transpose : NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt list NM.t

    val neighbours :
      NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt list NM.t -> NS.elt
      list NM.t

    val rsuccs :
      (NS.elt -> NS.elt -> W.t option) -> NS.elt list NM.t -> flow -> NS.elt
      -> NS.elt list

    val trail : item list -> NS.elt -> NS.elt list -> NS.elt list

    val search :
      (NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt -> NS.elt -> item
      list) -> NS.elt list -> (NS.elt -> NS.elt -> W.t option) -> NS.elt list
      NM.t -> flow -> NS.elt -> NS.elt -> NS.elt found

    val rounds :
      (NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt -> NS.elt -> item
      list) -> NS.elt list -> (NS.elt -> NS.elt -> W.t option) -> NS.elt list
      NM.t -> NS.elt -> NS.elt -> int -> flow -> (flow, NS.elt) outcome

    val level_step : int NM.t -> item -> int NM.t

    val levels : item list -> int NM.t

    val next_level : int NM.t -> NS.elt -> NS.elt -> bool

    val usable :
      int NM.t -> (NS.elt -> NS.elt -> W.t option) -> flow -> NS.elt ->
      NS.elt -> bool

    val current :
      NS.elt list NM.t -> NS.elt list NM.t -> NS.elt -> NS.elt list

    val scan :
      (NS.elt -> NS.elt list NM.t -> NS.elt list NM.t * NS.elt list option)
      -> (NS.elt -> bool) -> NS.elt -> NS.elt list -> NS.elt list NM.t ->
      NS.elt list NM.t * NS.elt list option

    val dfs :
      (NS.elt -> NS.elt -> W.t option) -> NS.elt list NM.t -> int NM.t ->
      flow -> NS.elt -> int -> NS.elt -> NS.elt list NM.t -> NS.elt list
      NM.t * NS.elt list option

    val block :
      (NS.elt -> NS.elt -> W.t option) -> NS.elt list NM.t -> int NM.t -> int
      -> NS.elt -> NS.elt -> int -> flow -> NS.elt list NM.t -> flow * bool

    val phases :
      (NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt -> NS.elt -> item
      list) -> NS.elt list -> (NS.elt -> NS.elt -> W.t option) -> NS.elt list
      NM.t -> int -> NS.elt -> NS.elt -> int -> flow -> (flow, NS.elt) outcome

    val feasibleb :
      NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt list NM.t -> (NS.elt
      -> NS.elt -> W.t option) -> NS.elt -> NS.elt -> flow -> bool

    val value :
      (NS.elt -> NS.elt list) -> NS.elt list NM.t -> flow -> NS.elt -> W.t

    val max_flow :
      (NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt -> NS.elt -> item
      list) -> NS.elt list -> (NS.elt -> NS.elt list) -> (NS.elt -> NS.elt ->
      W.t option) -> NS.elt -> NS.elt -> flow -> int -> (flow, NS.elt) outcome

    val dinitz :
      (NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt -> NS.elt -> item
      list) -> NS.elt list -> (NS.elt -> NS.elt list) -> (NS.elt -> NS.elt ->
      W.t option) -> NS.elt -> NS.elt -> flow -> int -> (flow, NS.elt) outcome
   end

  module Bfs :
   sig
    type item = NS.elt option * NS.elt

    val discover : NS.elt -> (NS.t * item list) -> NS.elt -> NS.t * item list

    val explore :
      (NS.elt -> NS.elt list) -> NS.elt -> (NS.t * item list) -> NS.elt ->
      NS.t * item list

    val grow :
      (NS.elt -> NS.elt list) -> NS.elt -> int -> NS.elt list -> NS.t -> item
      list -> item list

    val visits :
      NS.elt list -> (NS.elt -> NS.elt list) -> NS.elt -> NS.elt -> item list
   end

  val set_of : S.elt list -> S.t

  (** For each vertex, the set of its successors. *)
  val adjacency : S.elt list -> (S.elt -> S.elt list) -> S.t M.t

  (** The unit network (HallFlow.v): its nodes, its pairs, and their
      capacities, [one] each. *)
  val unit_nodes : S.elt list -> S.elt node list

  val unit_succs :
    (S.elt -> S.elt list) -> S.elt list -> S.elt node -> S.elt node list

  val unit_weight :
    S.t -> S.t -> S.t M.t -> S.elt node -> S.elt node -> W.t option

  (** The pairs [(l, r)] with a flow of [one] along [Lft l -> Rgt r]. *)
  val matched :
    (S.elt -> S.elt list) -> S.elt list -> A.flow -> (S.elt * S.elt) list

  (** A flow of the unit network. *)
  type flow = A.flow

  (** No flow. *)
  val no_flow : flow

  (** [max_flow_from vs succs ls f]: Dinitz's algorithm on the unit
      network, from the flow [f], with as many phases as are proved
      enough. Algorithms that keep a matching up to date as the graph
      changes (OnlineMatching.v) start it from the flow they
      had. *)
  val max_flow_from :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list -> flow -> (flow, S.elt
    node) outcome

  (** [max_matching vs succs ls]: a matching with as many pairs from [ls]
      as any, read off a maximum flow of the unit network. [ls] should be
      vertices, each once. It takes [V] phases of Dinitz's algorithm at
      most, with [O(log V)] more for the sets and maps. *)
  val max_matching :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list -> (S.elt * S.elt) list
 end

module OnlineFlow :
 functor (W:PathGroupSig) ->
 functor (S:SetSig) ->
 functor (G:DirectedSig with type elt = S.elt) ->
 functor (F:sig
  type flow

  val no_flow : flow

  val dinitz :
    W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome
 end) ->
 sig
  (** A network: a graph, whose weights are the capacities, a source, a
      sink, and what Dinitz's algorithm gave for them. *)
  type t = { graph : W.t G.graph; source : S.elt; sink : S.elt;
             result : (F.flow, S.elt) outcome }

  val graph : t -> W.t G.graph

  val source : t -> S.elt

  val sink : t -> S.elt

  val result : t -> (F.flow, S.elt) outcome

  (** The flow of a result; [no_flow] if it has none. *)
  val current : (F.flow, S.elt) outcome -> F.flow

  (** As many phases as Dinitz's algorithm needs: [V] ([dinitz_total],
      Flow.v). *)
  val phases : W.t G.graph -> int

  (** Dinitz's algorithm on [g] from the flow [f]; from nothing if [f] is
      not a flow of [g]. *)
  val solve :
    W.t G.graph -> S.elt -> S.elt -> F.flow -> (F.flow, S.elt) outcome

  (** [create g src snk]: the network [g] from [src] to [snk], with a
      maximum flow. *)
  val create : W.t G.graph -> S.elt -> S.elt -> t

  (** [update g n]: the network [n], with the graph [g] instead, and a
      maximum flow found from the one [n] had. *)
  val update : W.t G.graph -> t -> t

  (** [add_vertex v n]: [n] with the vertex [v]. *)
  val add_vertex : S.elt -> t -> t

  (** [add_edge u v n]: [n] with the edge [u -> v], with no capacity until it
      has a weight. *)
  val add_edge : S.elt -> S.elt -> t -> t

  (** [add_weight w u v n]: [n] with the capacity [w] on [u -> v]. More than
      it had, the flow goes on from where it was; less, it may start again. *)
  val add_weight : W.t -> S.elt -> S.elt -> t -> t

  (** [remove_vertex v n]: [n] without [v] and its edges. *)
  val remove_vertex : S.elt -> t -> t

  (** [remove_edge u v n]: [n] without the edge [u -> v]. *)
  val remove_edge : S.elt -> S.elt -> t -> t
 end

module OnlineMatching :
 functor (S:SetSig) ->
 functor (U:UndirectedSig with type elt = S.elt) ->
 functor (FM:sig
  type flow

  val no_flow : flow

  val max_flow_from :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list -> flow -> (flow, S.elt
    node) outcome

  val matched :
    (S.elt -> S.elt list) -> S.elt list -> flow -> (S.elt * S.elt) list
 end) ->
 sig
  (** A graph, the side to match, as a set, and the flow of its unit
      network that the matching is read from. *)
  type 'w t = { graph : 'w U.graph; side : S.t; current : FM.flow }

  val graph : 'a1 t -> 'a1 U.graph

  val side : 'a1 t -> S.t

  val current : 'a1 t -> FM.flow

  (** The vertices of the side that are vertices of [g], each once. *)
  val lefts : 'a1 U.graph -> S.t -> S.elt list

  (** A maximum flow of the unit network of [g] and [sd], from [f]; from
      nothing if [f] is not a flow of it. *)
  val solve : 'a1 U.graph -> S.t -> FM.flow -> FM.flow

  val set_of : S.elt list -> S.t

  (** [create g ls]: the graph [g], to match the vertices of [ls]. *)
  val create : 'a1 U.graph -> S.elt list -> 'a1 t

  (** [update g sd n]: [n], with the graph [g] and the side [sd] instead,
      and a maximum matching found from the one [n] had. *)
  val update : 'a1 U.graph -> S.t -> 'a1 t -> 'a1 t

  (** [add_vertex v n]: [n] with the vertex [v]. *)
  val add_vertex : S.elt -> 'a1 t -> 'a1 t

  (** [add_edge u v n]: [n] with the edge [u - v]. *)
  val add_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t

  (** [add_left l n]: [n], with [l] on the side to match. *)
  val add_left : S.elt -> 'a1 t -> 'a1 t

  (** [remove_vertex v n]: [n] without [v] and its edges. *)
  val remove_vertex : S.elt -> 'a1 t -> 'a1 t

  (** [remove_edge u v n]: [n] without the edge [u - v]. *)
  val remove_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t

  (** [remove_left l n]: [n], with [l] no longer on the side to match. *)
  val remove_left : S.elt -> 'a1 t -> 'a1 t

  (** The matching: the pairs [(l, r)], [l] on the side, [r] a neighbour of
      it, no vertex twice on the left nor twice on the right, and as many as
      can be. *)
  val matching : 'a1 t -> (S.elt * S.elt) list
 end
