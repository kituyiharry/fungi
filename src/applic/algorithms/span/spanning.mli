(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/span/Edges.v, Kruskal.v, Prim.v, DynForest.v, LinkCut.v and
   OnlineSpanning.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Prim's algorithm: a minimum spanning tree.

    Prim's algorithm grows one tree from a start vertex. At each step it adds
    the lightest edge from the tree to a vertex not in it yet, until no edge
    leaves the tree. A heap holds the edges from the tree, and a set the
    vertices in it. An edge in the heap whose end has come into the tree
    since it went in is passed over when it comes out.

    - [Prim] is the algorithm, extracted to OCaml. It is a functor over the
      weights ([LawfulWeightSig], model/Sigs.v), an equality on the vertices,
      a set of them ([SetSig]), the edges ordered by weight ([EdgeOrderSig],
      Edges.v) and a heap of them ([LawfulPQueueOf], spec/FibHeap.v), and the
      view of a graph with its weights ([WeightedViewSig], View.v). So the set
      and the heap can be any that keep their laws.
    - [PrimLaws] proves it, for every undirected graph [g] that keeps the
      laws of its view, and every vertex [s] of [g] ([prim_msf]): [prim g s]
      is a minimum spanning forest of the edges of [g] that [s] can reach
      ([component], Forest.v): when every edge has a weight, those that
      leave a vertex [reachable] from [s] ([component_reachable]). It is a
      tree: it joins [s] to every vertex that
      the edges of [g] join it to, and to no other ([prim_conn]). If [g] is
      connected, it is a minimum spanning tree of [g]
      ([prim_msf_connected]). [prim_missing]: from a vertex that [g] does
      not have, it is empty.

    The graph must be undirected: [G.kind = TwoWay]. Prim's algorithm only
    follows the edges out of its tree, and on a directed graph, an edge into
    the tree may be lighter: then what it finds may not be minimum, nor join
    all that the edges do. Kruskal's algorithm (Kruskal.v) has no such
    limit.

    How it is proved: each edge that Prim's algorithm adds is the lightest
    across the cut around its tree, so the cut property ([cut_property],
    Forest.v) allows it. In an undirected graph, every edge across the cut
    is there both ways, and the way out of the tree is in the heap. When no
    edge leaves the tree, the tree holds every vertex that [s] can reach.

    The number of steps is at most the number of vertices, as each adds one
    to the tree: [fuel] is their list, and is never used up. *)

val pred : int -> int

val eqb : bool -> bool -> bool

module Nat :
 sig
 end

module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type PArraySig = Sigs.PArraySig

module type WeightSig = Sigs.WeightSig

(** [WeightSig] with the laws of a commutative monoid and of the order. OCaml's
    [Int] keeps them as long as no sum overflows: past [max_int], a sum wraps
    around, and is no longer more than its parts. *)
module type LawfulWeightSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool
 end

module type UndirectedSig = Sigs.UndirectedSig

module type WeightedViewSig = Sigs.WeightedViewSig

(** Edges ordered by their weights, lightest first, as the elements of a heap
    (spec/FibHeap.v). Two edges are equal when their ends and weights are.
    The heap that Kruskal's and Prim's algorithms take is made from it, such
    as [support.FibHeap.Laws (EdgeOrder NatWeight NatEq)] in ListImpl.v. *)
module EdgeOrder :
 functor (W:LawfulWeightSig) ->
 functor (V:EqSig) ->
 sig
  type t = (V.t * V.t) * W.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end

(** Kruskal's algorithm over the graphs of [G], with weights [W], vertices
    [V], the union-find [U] and a heap [H] of the edges ordered by [E]. For
    example, as ListImpl.v does:
    {v
    Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
    Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
    Module NatKruskal  := Kruskal.KruskalLaws NatWeight NatEq NatUnionFind
                            NatEdge NatEdgeHeap NatView.
    v}
    [KruskalLaws] takes the same arguments, with their laws, and has the
    proofs too; [Kruskal] has the code only. *)
module Kruskal :
 functor (W:LawfulWeightSig) ->
 functor (V:EqSig) ->
 functor (U:sig
  type t

  val empty : t

  val add : V.t -> t -> t

  val mem : V.t -> t -> bool

  val find : V.t -> t -> V.t option

  val union : V.t -> V.t -> t -> t

  val same : V.t -> V.t -> t -> bool

  val compress : V.t -> t -> t

  val elements : t -> V.t list

  val count : t -> int

  val depth : V.t -> t -> int

  val invb : t -> bool
 end) ->
 functor (E:sig
  type t = (V.t * V.t) * W.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : E.t -> t -> t

  val find_min : t -> E.t option

  val delete_min : t -> (E.t * t) option

  val elements : t -> E.t list
 end) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 sig
  (** An edge [(u, v, w)], from [u] to [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** The weighted edges of [g]: each edge [(u, v, w)] that has a weight [w].
      An undirected graph has each edge both ways, [(u, v, w)] and
      [(v, u, w)]. *)
  val wedges_of : W.t G.graph -> edge list

  (** The cost of a list of edges: the sum of their weights. *)
  val cost : edge list -> W.t

  (** [singletons vs]: a union-find with each of [vs] in a class of its own:
      the forest with no edges. *)
  val singletons : V.t list -> U.t

  (** [choose n h u acc]: go on with the edges of [h], lightest first. [u]
      has the trees of the forest so far, whose edges are [acc], the last one
      first. An edge between two trees is added, and joins them; one inside a
      tree is passed over. [n] is the number of edges in [h]. *)
  val choose : int -> H.t -> U.t -> edge list -> edge list

  (** [kruskal_edges vs es]: a minimum spanning forest of the edges [es],
      whose ends are among the vertices [vs], in the order in which they were
      chosen, the lightest first. [kruskal] runs it on the edges of a graph,
      and the online forest (OnlineSpanning.v) when it rebuilds. *)
  val kruskal_edges : V.t list -> edge list -> edge list

  (** [kruskal g]: a minimum spanning forest of [g], as its edges [(u, v, w)],
      in the order in which they were chosen, the lightest first. Each is an
      edge [u -> v] of [g] of weight [w]. *)
  val kruskal : W.t G.graph -> edge list
 end

(** Prim's algorithm over the graphs of [G], with weights [W], vertices [V],
    a set [S] of them, and a heap [H] of the edges ordered by [E]. For
    example, as ListImpl.v does, over an undirected view:
    {v
    Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
    Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
    Module NatPrim     := Prim.PrimLaws NatWeight NatEq NatSet
                            NatEdge NatEdgeHeap NatUndirectedView.
    v}
    [PrimLaws] takes the same arguments, with their laws, and has the proofs
    too; [Prim] has the code only. *)
module Prim :
 functor (W:LawfulWeightSig) ->
 functor (V:EqSig) ->
 functor (S:SetSig with type elt = V.t) ->
 functor (E:sig
  type t = (V.t * V.t) * W.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : E.t -> t -> t

  val find_min : t -> E.t option

  val delete_min : t -> (E.t * t) option

  val elements : t -> E.t list
 end) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 sig
  (** An edge [(u, v, w)], from [u] to [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** The weighted edges of [g]: each edge [(u, v, w)] that has a weight [w].
      An undirected graph has each edge both ways, [(u, v, w)] and
      [(v, u, w)]. *)
  val wedges_of : W.t G.graph -> edge list

  (** The cost of a list of edges: the sum of their weights. *)
  val cost : edge list -> W.t

  (** [push g v seen h n]: [h], with each edge of [g] from [v] to a vertex
      that is not in [seen], and has a weight. [n] is the number of edges in
      [h], and the second result is the number in the new heap. *)
  val push : W.t G.graph -> V.t -> S.t -> H.t -> int -> H.t * int

  (** [next n h seen]: the lightest edge of [h] to a vertex not in [seen], if
      there is one, and what is left of [h]. The lighter ones, to vertices in
      [seen], are dropped. [n] is the number of edges in [h], and the last
      result is the number left. *)
  val next : int -> H.t -> S.t -> ((edge * H.t) * int) option

  (** [grow g fuel h n seen acc]: go on growing the tree whose vertices are
      [seen], and whose edges are [acc], the last one first. [h] has the
      edges from the tree, [n] of them. [fuel] is a list at least as long as
      the number of vertices still to be added: its elements are not used,
      only its length, to show that it ends. *)
  val grow :
    W.t G.graph -> V.t list -> H.t -> int -> S.t -> edge list -> edge list

  (** [prim g s]: a minimum spanning tree of the part of [g] around [s], as
      its edges [(u, v, w)], in the order in which they were added. Each is an
      edge [u -> v] of [g] of weight [w], [u] being in the tree before it, and
      [v] the vertex it adds. Empty if [s] is not a vertex of [g]. [g] must be
      undirected. *)
  val prim : W.t G.graph -> V.t -> edge list
 end

module AdjForest :
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 sig
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** For each vertex [x], the edges at it, each with its other end; the
      number of edges; and the edges. *)
  type forest_adj = { adj : (V.t * edge) list M.t; size : int;
                      elist : edge list }

  val adj : forest_adj -> (V.t * edge) list M.t

  val size : forest_adj -> int

  val elist : forest_adj -> edge list

  type t = forest_adj

  val empty : t

  val adj_of : (V.t * edge) list M.t -> V.t -> (V.t * edge) list

  (** [link e f]: [e] at both of its ends. *)
  val link : edge -> t -> t

  val same : edge -> edge -> bool

  val drop : edge -> (V.t * edge) list -> (V.t * edge) list

  (** [cut e f]: [e] taken out at both of its ends. *)
  val cut : edge -> t -> t

  val seen_in : unit M.t -> V.t -> bool

  val first : ('a1 -> 'a2 option) -> 'a1 list -> 'a2 option

  (** [search f fuel s x y]: a path from [x] to [y], through none of the
      vertices [s]: depth first, from each edge at [x] to a vertex not in
      [s], with [x] added to [s]. *)
  val search : t -> int -> unit M.t -> V.t -> V.t -> edge list option

  (** The heaviest edge of a list. *)
  val heaviest : edge list -> edge option

  (** [path_max u v f]: the heaviest edge on the path that [search] finds,
      with one more step than there are edges. *)
  val path_max : V.t -> V.t -> t -> edge option * t

  val edges : t -> edge list

  val touches : V.t -> t -> bool

  val joins : V.t -> V.t -> t -> bool
 end

module LinkCut :
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 functor (A:PArraySig) ->
 sig
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** A node: its parent in its splay tree, or the parent of its path if it
      is the root of one; its children; whether its subtree is to be turned
      round; its edge, for the node of an edge; and the heaviest edge of its
      subtree. *)
  type node = { par : int option; lc : int option; rc : int option;
                rev : bool; key : edge option; agg : edge option }

  val par : node -> int option

  val lc : node -> int option

  val rc : node -> int option

  val rev : node -> bool

  val key : node -> edge option

  val agg : node -> edge option

  val blank : node

  (** The nodes, in a persistent array; the index of the node of each
      vertex; of each edge, by its ends, both ways; and the indexes of
      the nodes of edges that were cut, to use again. *)
  type lct = { nodes : node A.t; verts : int M.t; eidx : int M.t M.t;
               free : int list }

  val nodes : lct -> node A.t

  val verts : lct -> int M.t

  val eidx : lct -> int M.t M.t

  val free : lct -> int list

  type t = lct

  val empty : t

  val rd : node A.t -> int -> node

  val set_par : node -> int option -> node

  val set_lc : node -> int option -> node

  val set_rc : node -> int option -> node

  val set_rev : node -> bool -> node

  val set_agg : node -> edge option -> node

  val child : node -> bool -> int option

  val set_child : node -> bool -> int option -> node

  (** The heavier of two edges, if any. *)
  val heavier : edge option -> edge option -> edge option

  val agg_at : node A.t -> int option -> edge option

  (** [pull a x]: the heaviest edge of the subtree of [x], again. *)
  val pull : node A.t -> int -> node A.t

  (** [flip a c]: the subtree of [c] to be turned round, or not any more. *)
  val flip : node A.t -> int option -> node A.t

  (** [push a x]: if the subtree of [x] is to be turned round, its children
      change sides, and their subtrees are to be turned round. *)
  val push : node A.t -> int -> node A.t

  val is_child : int option -> int -> bool

  (** [is_root a x]: whether [x] is the root of its splay tree: no parent,
      or one of which it is not a child, the parent of its path. *)
  val is_root : node A.t -> int -> bool

  (** [rotate a x]: [x] in the place of its parent [y], which becomes its
      child, on the other side: the nodes stay in the same order. [x] and
      [y] are not to be turned round. *)
  val rotate : node A.t -> int -> node A.t

  (** [splay_loop a x fuel]: [x] up to the root of its splay tree, two
      levels at a time: if [x] and its parent are on the same side, the
      parent goes up first (zig-zig); else [x] goes up twice (zig-zag). *)
  val splay_loop : node A.t -> int -> int -> node A.t

  (** [splay a x]: [x] at the root of its splay tree, not to be turned
      round. *)
  val splay : node A.t -> int -> node A.t

  val access_loop : node A.t -> int -> int option -> int -> node A.t

  (** [access a v]: the path from the root of the tree of [v] to [v], in
      one splay tree, with [v] at its root. *)
  val access : node A.t -> int -> node A.t

  (** [evert a v]: [v] the root of its tree: the path to it turned round. *)
  val evert : node A.t -> int -> node A.t

  val leftmost : node A.t -> int -> int -> int * node A.t

  (** [find_root a v]: the root of the tree of [v], at the root of its
      splay tree. *)
  val find_root : node A.t -> int -> int * node A.t

  (** [hang a x y]: the tree of [x] hung from [y], in another tree. *)
  val hang : node A.t -> int -> int -> node A.t

  (** [unhang a u v]: the link between [u] and [v] taken out. *)
  val unhang : node A.t -> int -> int -> node A.t

  (** [vertex x f]: the node of [x], a new one if [x] has none. *)
  val vertex : V.t -> t -> int * t

  (** [edge_node e f]: a node for [e], one that was freed if any. *)
  val edge_node : edge -> t -> int * t

  val inner : int M.t M.t -> V.t -> int M.t

  val put : V.t -> V.t -> int -> int M.t M.t -> int M.t M.t

  val unput : V.t -> V.t -> int M.t M.t -> int M.t M.t

  (** [link e f]: [f] with the edge [e], whose ends it does not join: a
      node for [e], hung from one end, and the tree of the other end hung
      from it. *)
  val link : edge -> t -> t

  (** [cut e f]: [f] without its edge [e]: the node of [e] taken out of
      its tree, and freed. *)
  val cut : edge -> t -> t

  (** [path_max u v f]: [u] made the root of its tree; if it is the root of
      the tree of [v], the path from [u] to [v] is in one splay tree, whose
      root knows its heaviest edge. *)
  val path_max : V.t -> V.t -> t -> edge option * t

  val collect : node A.t -> int -> edge list -> edge list

  (** The edges: those of the nodes. *)
  val edges : t -> edge list

  val touches : V.t -> t -> bool

  val joins : V.t -> V.t -> t -> bool
 end

module OnlineSpanning :
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (U:UndirectedSig with type elt = V.t) ->
 functor (K:sig
  val kruskal_edges :
    V.t list -> ((V.t * V.t) * W.t) list -> ((V.t * V.t) * W.t) list
 end) ->
 functor (F:sig
  type t

  val empty : t

  val link : ((V.t * V.t) * W.t) -> t -> t

  val cut : ((V.t * V.t) * W.t) -> t -> t

  val path_max : V.t -> V.t -> t -> ((V.t * V.t) * W.t) option * t

  val edges : t -> ((V.t * V.t) * W.t) list

  val touches : V.t -> t -> bool

  val joins : V.t -> V.t -> t -> bool
 end) ->
 sig
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** The edges of [g] that have a weight, each both ways: those that
      Kruskal's algorithm takes ([Edges.wedges_of] of the view). *)
  val wedges : W.t U.graph -> edge list

  (** A graph, and a minimum spanning forest of it, as [F] holds it. *)
  type t = { graph : W.t U.graph; dyn : F.t }

  val graph : t -> W.t U.graph

  val dyn : t -> F.t

  (** The edges of the forest. *)
  val forest : t -> edge list

  (** [of_edges T]: the forest [T], as [F] holds it. *)
  val of_edges : edge list -> F.t

  (** [rebuild g]: [g], with the forest that Kruskal's algorithm gives, in
      [O(m log m)] for [m] edges. *)
  val rebuild : W.t U.graph -> t

  (** The graph with no vertices. *)
  val empty : t

  (** [of_graph g]: [g], with a minimum spanning forest. *)
  val of_graph : W.t U.graph -> t

  (** [insert u v w d]: a minimum spanning forest of the forest [d] and the
      edge [u - v] of weight [w], both ways. If [d] does not join [u] and
      [v], the new edge joins their trees. Else, if the heaviest edge [e] on
      the path from [u] to [v] in [d] ([F.path_max]) is heavier than [w],
      the new edge takes its place; else [d] stays. *)
  val insert : V.t -> V.t -> W.t -> F.t -> F.t

  (** [grow g' u v w n]: the graph [g'], with the forest of [n] grown by the
      edge [u - v] of weight [w] ([insert]). *)
  val grow : W.t U.graph -> V.t -> V.t -> W.t -> t -> t

  (** [add_vertex v n]: [n] with the vertex [v]; the forest stays. *)
  val add_vertex : V.t -> t -> t

  (** [add_edge u v n]: [n] with the edge [u - v], with no weight: Kruskal's
      algorithm leaves it out, so the forest stays. *)
  val add_edge : V.t -> V.t -> t -> t

  (** [add_weight w u v n]: [n] with the weight [w] on the edge [u - v].
      If the edge is new, or lighter than it was, the forest is grown with
      it ([grow]). If it weighs the same, the forest stays; if it is
      heavier, the forest is rebuilt. If [u] or [v] is not a vertex, the
      graph does not change. *)
  val add_weight : W.t -> V.t -> V.t -> t -> t

  (** [remove_vertex v n]: [n] without [v] and its edges. If an edge of the
      forest has the end [v] ([F.touches]), the forest is rebuilt; else it
      stays. *)
  val remove_vertex : V.t -> t -> t

  (** [remove_edge u v n]: [n] without the edge [u - v]. If it is an edge
      of the forest ([F.joins]), the forest is rebuilt; else it stays. *)
  val remove_edge : V.t -> V.t -> t -> t

  (** [cost n]: the sum of the weights of the forest. *)
  val cost : t -> W.t
 end
