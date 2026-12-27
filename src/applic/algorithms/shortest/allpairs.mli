(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/path/Walks.v, Relax.v, Dijkstra.v, BellmanFord.v, Floyd.v,
   Johnson.v, All.v and OnlinePaths.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Shortest paths between every two vertices, over a view of a graph.

    Floyd-Warshall (Floyd.v) and Johnson's algorithm (Johnson.v), over the
    weighted view of a graph (model/View.v), giving the same [table]: for
    each vertex, the tree of its shortest paths, as the single-source
    algorithms give (Single.v). [path tb s t] reads from it a shortest walk
    from [s] to [t], and [distance tb s t] its cost. An edge with no weight
    is not used. A vertex that [s] does not reach has no [path] from [s].

    Both fail the same way: with a closed walk of negative cost anywhere in
    the graph, as with one the shortest walks are not all defined.

    - [AllPairs] is the code, extracted to OCaml.
    - [AllPairsLaws] proves it, for every graph [g] of the view, with [wt]
      its weights ([G.weight_of g]):
      - [fw_path], [johnson_path]: a [path] is a shortest walk;
      - [fw_reach], [johnson_reach]: there is a [path] from [s] to [t]
        exactly when a walk from [s] reaches [t];
      - [fw_distance], [johnson_distance]: [distance] is the cost of the
        [path];
      - [fw_cycle], [fw_neg_iff], [johnson_cycle], [johnson_neg_iff]: each
        fails exactly when some closed walk costs less than [zero], and
        then gives one, unless the list is empty (see BellmanFord.v);
      - [agree]: where both give a table, the distances are the same;
      - [agree_single]: and the same as Bellman-Ford's from each vertex
        (Single.v). *)

val last : 'a1 list -> 'a1 -> 'a1



module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type WeightSig = Sigs.WeightSig

module type DirectedSig = Sigs.DirectedSig

module type WeightedViewSig = Sigs.WeightedViewSig

(** [lexleb leb a b]: [a] comes before or with [b], comparing the weights by
    [leb], then the numbers of edges. *)
val lexleb : ('a1 -> 'a1 -> bool) -> ('a1 * int) -> ('a1 * int) -> bool

(** [dplus add a w]: the distance [a], one edge of weight [w] further. *)
val dplus : ('a1 -> 'a1 -> 'a1) -> ('a1 * int) -> 'a1 -> 'a1 * int

(** [psum add a b]: the distances [a] and [b], one after the other: the sum
    of their weights, and of their numbers of edges. *)
val psum : ('a1 -> 'a1 -> 'a1) -> ('a1 * int) -> ('a1 * int) -> 'a1 * int

module Dijkstra = Singlesource.Dijkstra

module BellmanFord = Singlesource.BellmanFord

module Floyd :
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

  (** For each vertex, the shortest-path tree from it. *)
  type table = tree M.t

  (** The tree from [i]; if [i] is not in the table, only [i], at [zero]. *)
  val row : table -> V.t -> tree

  (** The edge from [i] to [v], of weight [w], from where [i] is now. *)
  val edge_step : V.t -> tree -> (V.t * W.t) -> tree

  (** Row [i] at first: the edges from [i]. *)
  val first : (V.t -> (V.t * W.t) list) -> V.t -> tree

  (** The table at first. *)
  val start : V.t list -> (V.t -> (V.t * W.t) list) -> table

  (** [j] at distance [v], with the predecessor [p], if that is less than
      what [d] has. *)
  val improve : V.t -> dist -> V.t -> tree -> tree

  (** From [x], at distance [a], to the vertex of [jb], as row [x] has it;
      but not to [x]. *)
  val through : V.t -> dist -> tree -> (V.t * (dist * V.t)) -> tree

  (** Row [ri], through the pivot [x], whose row is [rx]. *)
  val pivot : V.t -> tree -> tree -> tree

  (** Every row of [vs], through the pivot [x], from the rows as they were
      before. *)
  val step : V.t list -> V.t -> table -> table

  (** Whether [x] reaches itself at less than [zero]. *)
  val negdiag : table -> V.t -> bool

  (** The pivots [ps] in turn, checking before each, and at the end, that no
      vertex of [vs] reaches itself at less than [zero]; if one does, the
      table then, and that vertex. *)
  val rounds : V.t list -> V.t list -> table -> (table, table * V.t) Either.t

  (** [floyd_warshall vs adj]: the shortest paths from every vertex; or a
      closed walk of negative cost, if there is one. In time [O(n^3)], [n]
      being the number of vertices, with a map whose operations take
      [O(log n)] more. *)
  val floyd_warshall :
    V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t
 end

module type PathGroupSig = Sigs.PathGroupSig

(** The vertices, and [None]. *)
module OptEq :
 functor (V:EqSig) ->
 sig
  type t = V.t option

  val equal : t -> t -> bool
 end

(** Maps from the vertices and [None]: what [None] is bound to, and a map
    for the others. *)
module OptMap :
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 sig
  type key = V.t option

  type 'a t = 'a option * 'a M.t

  val empty : 'a1 t

  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  val remove : key -> 'a1 t -> 'a1 t

  val find_opt : key -> 'a1 t -> 'a1 option

  val bindings : 'a1 t -> (key * 'a1) list
 end

module Johnson :
 functor (W:PathGroupSig) ->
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
  module OV :
   sig
    type t = V.t option

    val equal : t -> t -> bool
   end

  module OM :
   sig
    type key = V.t option

    type 'a t = 'a option * 'a M.t

    val empty : 'a1 t

    val add : key -> 'a1 -> 'a1 t -> 'a1 t

    val remove : key -> 'a1 t -> 'a1 t

    val find_opt : key -> 'a1 t -> 'a1 option

    val bindings : 'a1 t -> (key * 'a1) list
   end

  module B :
   sig
    type dist = W.t * int

    type tree = (dist * OV.t) OM.t

    val init : OV.t -> tree

    val relax : OV.t -> dist -> OV.t -> W.t -> tree -> tree option

    val back : OV.t -> tree -> int -> OV.t -> OV.t list -> OV.t list option

    val path : OV.t -> tree -> OV.t -> (OV.t list * W.t) option

    val distance : tree -> OV.t -> W.t option

    val back_n : tree -> int -> OV.t -> OV.t

    val collect : tree -> OV.t -> int -> OV.t -> OV.t list -> OV.t list option

    val weight : (OV.t -> (OV.t * W.t) list) -> OV.t -> OV.t -> W.t option

    val wcost :
      (OV.t -> (OV.t * W.t) list) -> OV.t -> W.t -> OV.t list -> W.t option

    val negative : (OV.t -> (OV.t * W.t) list) -> tree -> OV.t list -> bool

    val cycle_of : int -> tree -> OV.t -> OV.t list option

    val checked_cycle :
      int -> (OV.t -> (OV.t * W.t) list) -> tree -> OV.t -> OV.t list

    val edges :
      OV.t list -> (OV.t -> (OV.t * W.t) list) -> ((OV.t * OV.t) * W.t) list

    val step :
      (tree * OV.t option) -> ((OV.t * OV.t) * W.t) -> tree * OV.t option

    val round : ((OV.t * OV.t) * W.t) list -> tree -> tree * OV.t option

    val rounds :
      ((OV.t * OV.t) * W.t) list -> int -> tree -> (tree, tree * OV.t)
      Either.t

    val bellman_ford :
      OV.t list -> (OV.t -> (OV.t * W.t) list) -> OV.t -> (tree, OV.t list)
      Either.t
   end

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

  (** The edges, with [None], which has an edge of weight [zero] to every
      vertex. *)
  val oadj :
    V.t list -> (V.t -> (V.t * W.t) list) -> V.t option -> (V.t option * W.t)
    list

  (** The vertices, without [None]. *)
  val somes : V.t option list -> V.t list

  (** Whether [c] is a closed walk of negative cost. *)
  val closed_neg : (V.t -> (V.t * W.t) list) -> V.t list -> bool

  (** The potential: the distances from [None]; or, if Bellman-Ford finds a
      closed walk of negative cost, that walk, if the check passes, else
      [[]]. *)
  val bf_potential :
    V.t list -> (V.t -> (V.t * W.t) list) -> (V.t -> W.t, V.t list) Either.t

  (** The edges from [u], each [u -> v] of weight [w] now of weight
      [w + h u - h v]. *)
  val reweight :
    (V.t -> W.t) -> (V.t -> (V.t * W.t) list) -> V.t -> (V.t * W.t) list

  (** [k] more. *)
  val shift : W.t -> D.dist -> D.dist

  (** The distances of [d], from [s], with the weights as they were: each
      [t], [h t - h s] more. *)
  val back_weight : (V.t -> W.t) -> V.t -> D.tree -> D.tree

  (** The tree from [s], by Dijkstra's algorithm with the new weights. It
      always finds one, as they are at least [zero]. *)
  val tree_of :
    V.t list -> (V.t -> (V.t * W.t) list) -> (V.t -> W.t) -> V.t -> D.tree

  (** For each vertex, the shortest-path tree from it. *)
  type table = D.tree M.t

  (** The tree from [i]; if [i] is not in the table, only [i], at [zero]. *)
  val row : table -> V.t -> D.tree

  (** [johnson vs adj]: the shortest paths from every vertex; or a closed
      walk of negative cost, if there is one. In time [O(n m log m)], [n]
      being the number of vertices and [m] of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]. *)
  val johnson :
    V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t
 end

(** The shortest paths between every two vertices of the graphs of [G], with
    weights [W] (which can be subtracted), vertices [V], a set [S] and a map
    [M] of them, and for Johnson's algorithm a heap [H] of the pairs
    [(distance, vertex)] ordered by [Q]. For example, as ListImpl.v does:
    {v
    Module ZAllPaths := All.AllPairsLaws ZWeight NatEq NatSet NatMap
                          ZDist ZDistHeap NatView.
    v}
    [AllPairsLaws] takes the same arguments, with their laws, and has the
    proofs too; [AllPairs] has the code only. *)
module AllPairs :
 functor (W:PathGroupSig) ->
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
  module F :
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

    type table = tree M.t

    val row : table -> V.t -> tree

    val edge_step : V.t -> tree -> (V.t * W.t) -> tree

    val first : (V.t -> (V.t * W.t) list) -> V.t -> tree

    val start : V.t list -> (V.t -> (V.t * W.t) list) -> table

    val improve : V.t -> dist -> V.t -> tree -> tree

    val through : V.t -> dist -> tree -> (V.t * (dist * V.t)) -> tree

    val pivot : V.t -> tree -> tree -> tree

    val step : V.t list -> V.t -> table -> table

    val negdiag : table -> V.t -> bool

    val rounds :
      V.t list -> V.t list -> table -> (table, table * V.t) Either.t

    val floyd_warshall :
      V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t
   end

  module J :
   sig
    module OV :
     sig
      type t = V.t option

      val equal : t -> t -> bool
     end

    module OM :
     sig
      type key = V.t option

      type 'a t = 'a option * 'a M.t

      val empty : 'a1 t

      val add : key -> 'a1 -> 'a1 t -> 'a1 t

      val remove : key -> 'a1 t -> 'a1 t

      val find_opt : key -> 'a1 t -> 'a1 option

      val bindings : 'a1 t -> (key * 'a1) list
     end

    module B :
     sig
      type dist = W.t * int

      type tree = (dist * OV.t) OM.t

      val init : OV.t -> tree

      val relax : OV.t -> dist -> OV.t -> W.t -> tree -> tree option

      val back : OV.t -> tree -> int -> OV.t -> OV.t list -> OV.t list option

      val path : OV.t -> tree -> OV.t -> (OV.t list * W.t) option

      val distance : tree -> OV.t -> W.t option

      val back_n : tree -> int -> OV.t -> OV.t

      val collect :
        tree -> OV.t -> int -> OV.t -> OV.t list -> OV.t list option

      val weight : (OV.t -> (OV.t * W.t) list) -> OV.t -> OV.t -> W.t option

      val wcost :
        (OV.t -> (OV.t * W.t) list) -> OV.t -> W.t -> OV.t list -> W.t option

      val negative : (OV.t -> (OV.t * W.t) list) -> tree -> OV.t list -> bool

      val cycle_of : int -> tree -> OV.t -> OV.t list option

      val checked_cycle :
        int -> (OV.t -> (OV.t * W.t) list) -> tree -> OV.t -> OV.t list

      val edges :
        OV.t list -> (OV.t -> (OV.t * W.t) list) -> ((OV.t * OV.t) * W.t) list

      val step :
        (tree * OV.t option) -> ((OV.t * OV.t) * W.t) -> tree * OV.t option

      val round : ((OV.t * OV.t) * W.t) list -> tree -> tree * OV.t option

      val rounds :
        ((OV.t * OV.t) * W.t) list -> int -> tree -> (tree, tree * OV.t)
        Either.t

      val bellman_ford :
        OV.t list -> (OV.t -> (OV.t * W.t) list) -> OV.t -> (tree, OV.t list)
        Either.t
     end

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

      val loop :
        (V.t -> (V.t * W.t) list) -> int -> S.t -> tree -> H.t -> tree

      val dijkstra :
        V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t * V.t)
        Either.t
     end

    val oadj :
      V.t list -> (V.t -> (V.t * W.t) list) -> V.t option -> (V.t
      option * W.t) list

    val somes : V.t option list -> V.t list

    val closed_neg : (V.t -> (V.t * W.t) list) -> V.t list -> bool

    val bf_potential :
      V.t list -> (V.t -> (V.t * W.t) list) -> (V.t -> W.t, V.t list) Either.t

    val reweight :
      (V.t -> W.t) -> (V.t -> (V.t * W.t) list) -> V.t -> (V.t * W.t) list

    val shift : W.t -> D.dist -> D.dist

    val back_weight : (V.t -> W.t) -> V.t -> D.tree -> D.tree

    val tree_of :
      V.t list -> (V.t -> (V.t * W.t) list) -> (V.t -> W.t) -> V.t -> D.tree

    type table = D.tree M.t

    val row : table -> V.t -> D.tree

    val johnson :
      V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t
   end

  (** The edges from [u] that have a weight, as pairs [(v, w)]. *)
  val adj : W.t G.graph -> V.t -> (V.t * W.t) list

  (** For each vertex, its distance from each vertex it reaches, as a
      weight and a number of edges, and its predecessor. *)
  type table = F.table

  (** [floyd_warshall g]: the shortest paths between every two vertices; or a
      closed walk of negative cost, if there is one, as its vertices, the
      first one again at the end. In time [O(n^3)], [n] being the number of
      vertices, with a map whose operations take [O(log n)] more. *)
  val floyd_warshall : W.t G.graph -> (table, V.t list) Either.t

  (** [johnson g]: the same, by Johnson's algorithm. In time
      [O(n m log m)], [m] being the number of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]: faster than
      [floyd_warshall] when there are few edges. *)
  val johnson : W.t G.graph -> (table, V.t list) Either.t

  (** [path tb s t]: a shortest walk from [s] to [t], as its vertices, [s]
      first, and its cost; [None] if no walk from [s] reaches [t]. *)
  val path : table -> V.t -> V.t -> (V.t list * W.t) option

  (** [distance tb s t]: the cost of a shortest walk from [s] to [t]; [None]
      if no walk from [s] reaches [t]. *)
  val distance : table -> V.t -> V.t -> W.t option
 end

module OnlinePaths :
 functor (W:PathGroupSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 functor (G:DirectedSig with type elt = V.t) ->
 functor (F:sig
  type dist = W.t * int

  type tree = (dist * V.t) M.t

  type table = tree M.t

  val row : table -> V.t -> tree

  val improve : V.t -> dist -> V.t -> tree -> tree

  val pivot : V.t -> tree -> tree -> tree

  val path : V.t -> tree -> V.t -> (V.t list * W.t) option

  val distance : tree -> V.t -> W.t option

  val floyd_warshall :
    V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t
 end) ->
 sig
  (** The edges from [u] that have a weight, as pairs [(v, w)]: what
      Floyd-Warshall takes, as [All.AllPairs.adj]. *)
  val adj : W.t G.graph -> V.t -> (V.t * W.t) list

  (** A graph, and its table of shortest paths; or a closed walk of
      negative cost in it. *)
  type t = { graph : W.t G.graph; state : (F.table, V.t list) Either.t }

  val graph : t -> W.t G.graph

  val state : t -> (F.table, V.t list) Either.t

  (** [rebuild g]: [g], with Floyd-Warshall's table, in [O(n^3)]. *)
  val rebuild : W.t G.graph -> t

  (** The graph with no vertices. *)
  val empty : t

  (** Row [ri], with the edge [u -> v] of weight [w], [rv] being row [v]
      before it: [v] through [u], then every vertex through [v]. Nothing
      changes in a row that does not reach [u]. *)
  val through_edge : V.t -> V.t -> W.t -> F.tree -> F.tree -> F.tree

  (** Every row of [vs], with the edge [u -> v] of weight [w]. *)
  val rows_through : V.t list -> V.t -> V.t -> W.t -> F.table -> F.table

  (** [insert vs u v w tb]: the table [tb], of a graph with the vertices
      [vs], with the edge [u -> v] of weight [w]; or, if that edge closes a
      walk of negative cost, that walk: from [v] to [u], then back to [v]. *)
  val insert :
    V.t list -> V.t -> V.t -> W.t -> F.table -> (F.table, V.t list) Either.t

  (** [of_graph g]: [g], with its shortest paths. *)
  val of_graph : W.t G.graph -> t

  (** [add_vertex v n]: [n] with the vertex [v], which no walk reaches yet:
      no distance changes. *)
  val add_vertex : V.t -> t -> t

  (** [add_edge u v n]: [n] with the edge [u -> v], with no weight: the
      shortest paths only use edges that have one, so none changes. *)
  val add_edge : V.t -> V.t -> t -> t

  (** [add_weight w u v n]: [n] with the edge [u -> v] of weight [w]. A new
      edge, or a weight that goes down, updates the table in [O(n^2)]; a
      weight that goes up builds it again. *)
  val add_weight : W.t -> V.t -> V.t -> t -> t

  (** [remove_vertex v n]: [n] without [v] and its edges, its table built
      again. *)
  val remove_vertex : V.t -> t -> t

  (** [remove_edge u v n]: [n] without the edge [u -> v], its table built
      again. *)
  val remove_edge : V.t -> V.t -> t -> t

  (** [path n s t]: a shortest walk from [s] to [t], and its cost; [None]
      if no walk reaches [t], or if some closed walk costs less than
      [zero]. *)
  val path : t -> V.t -> V.t -> (V.t list * W.t) option

  (** [distance n s t]: the cost of a shortest walk from [s] to [t]. *)
  val distance : t -> V.t -> V.t -> W.t option

  (** A closed walk of negative cost, if there is one: then there are no
      shortest walks. *)
  val negative_cycle : t -> V.t list option
 end
