(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/toposort/TopoSort.v and OnlineTopoSort.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Topological sort.

    A topological order of a directed graph lists each of its vertices once,
    with every edge going forward: if there is an edge [u -> v], [u] comes
    before [v]. A graph has one exactly when it has no cycle, when it is a
    DAG.

    - [topo_order g l]: [l] is a topological order of [g], with [forward]
      from Cycle.v.
    - [Order] is the sort. It is the search of FindCycle.v, which lists each
      vertex when everything after it is listed, the order of
      [Graph.toposort]. If the search finds a cycle, that cycle shows that
      there is no order.
    - [TopoSort] runs it on any graph that has the view of View.v. Its
      [toposort] gives an order, or a cycle.

    What is proved, for every well-formed graph of any lawful representation,
    with [cycle] and [acyclic] from Cycle.v:
    - [topo_order_acyclic]: a graph with a topological order is a DAG;
    - [forward_reaches]: in a topological order, every vertex that can be
      reached from [x] comes after [x];
    - [toposort_sorted] and [toposort_cycle]: the sort gives a topological
      order, or a cycle;
    - [order_sound], [order_none] and [order_spec]: the same, for [order],
      which gives the order alone;
    - [dag_iff_order]: so a graph is a DAG exactly when it has a topological
      order.

    [TopoSortLaws] states these for the extracted functions.

    The order follows the arcs of the view. An undirected graph holds each
    edge as two arcs, one each way, so one with an edge has no order: its
    [toposort] gives a cycle of two vertices, the two ends of an edge. *)

module type SetSig = Sigs.SetSig

module type DirectedSig = Sigs.DirectedSig

module type ViewSig = Sigs.ViewSig

(** What a search gives: a cycle, or the set of vertices that are done with
    the list of them, each listed when everything after it is: the last one
    done first. *)
type ('v, 't) outcome =
| Found of 'v list
| Clear of 't * 'v list

(** The search, with sets [S] of vertices. *)
module Search :
 functor (S:SetSig) ->
 sig
  (** [upto s path acc]: the vertices of [path] up to the first one in [s],
      reversed, in front of [acc]. *)
  val upto : S.t -> S.elt list -> S.elt list -> S.elt list

  (** [scan next path on up ws done acc]: follow the edges from the first
      vertex of [path] to each of [ws]. [next] searches from a vertex not seen
      yet. The set [on] has the vertices of [path]. The set [up] has the vertex
      to pass over, if there is one. [done] has the vertices that are done,
      and [acc] lists them. *)
  val scan :
    (S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome) -> S.elt list -> S.t
    -> S.t -> S.elt list -> S.t -> S.elt list -> (S.elt, S.t) outcome

  (** [visit k succs fuel path on up v done acc]: search from [v], which was
      reached along [path], nearest vertex first, then list [v] in front of
      what is done. [fuel] is a list at least as long as the path can still
      get: its elements are not used, only its length, to show that the search
      ends. *)
  val visit :
    View.kind -> (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t ->
    S.t -> S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome

  (** [run k vs succs]: search the graph with the vertices [vs] and the
      successors [succs]. If it has no cycle, every vertex is listed, and in a
      directed graph every edge goes forward in the list: it is a topological
      order (TopoSort.v). *)
  val run :
    View.kind -> S.elt list -> (S.elt -> S.elt list) -> (S.elt, S.t) outcome

  (** [search k vs succs]: a cycle of the graph with the vertices [vs] and the
      successors [succs], if it has one. *)
  val search :
    View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option
 end

(** What the sort gives: a topological order, or a cycle, which shows that
    there is none. *)
type 'v sorting =
| Sorted of 'v list
| Cyclic of 'v list

(** The sort, with sets [S] of vertices. *)
module Order :
 functor (S:SetSig) ->
 sig
  module Run :
   sig
    val upto : S.t -> S.elt list -> S.elt list -> S.elt list

    val scan :
      (S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome) -> S.elt list ->
      S.t -> S.t -> S.elt list -> S.t -> S.elt list -> (S.elt, S.t) outcome

    val visit :
      View.kind -> (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t
      -> S.t -> S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome

    val run :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> (S.elt, S.t) outcome

    val search :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option
   end

  (** [sort vs succs]: a topological order of the graph with the vertices
      [vs] and the successors [succs], or a cycle of it. *)
  val sort : S.elt list -> (S.elt -> S.elt list) -> S.elt sorting
 end

(** Sorting the graph [G], with sets [S] of its vertices. From OCaml, use
    [Toposort.Make], which makes the sets from the order in the view. *)
module TopoSort :
 functor (S:SetSig) ->
 functor (G:ViewSig with type elt = S.elt) ->
 sig
  module Run :
   sig
    module Run :
     sig
      val upto : S.t -> S.elt list -> S.elt list -> S.elt list

      val scan :
        (S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome) -> S.elt list ->
        S.t -> S.t -> S.elt list -> S.t -> S.elt list -> (S.elt, S.t) outcome

      val visit :
        View.kind -> (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t
        -> S.t -> S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome

      val run :
        View.kind -> S.elt list -> (S.elt -> S.elt list) -> (S.elt, S.t)
        outcome

      val search :
        View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option
     end

    val sort : S.elt list -> (S.elt -> S.elt list) -> S.elt sorting
   end

  (** [toposort g]: [Sorted l], with [l] the vertices of [g], each once, with
      every edge going from a vertex to one after it; or [Cyclic c], with [c]
      the vertices of a cycle of [g], following its arcs, in order, each once.
      The order is that of a depth-first search, through the vertices of [g]
      in the order of the view, each listed when all its successors are. An
      undirected graph with an edge has the cycle [[u; v]], one edge both
      ways. *)
  val toposort : 'a1 G.graph -> S.elt sorting

  (** [order g]: the order of [toposort g]; [None] if [g] has a cycle. *)
  val order : 'a1 G.graph -> S.elt list option

  (** [is_dag g]: whether [g] has no cycle, following its arcs. *)
  val is_dag : 'a1 G.graph -> bool
 end

module OnlineTopoSort :
 functor (S:SetSig) ->
 functor (G:DirectedSig with type elt = S.elt) ->
 functor (T:sig
  val toposort : 'a1 G.graph -> S.elt sorting
 end) ->
 sig
  (** A graph, and a topological order of it, or a cycle. *)
  type 'w t = { graph : 'w G.graph; order : S.elt sorting }

  val graph : 'a1 t -> 'a1 G.graph

  val order : 'a1 t -> S.elt sorting

  (** [rebuild g]: [g], with what the sort gives, in [O(n + m)]. *)
  val rebuild : 'a1 G.graph -> 'a1 t

  (** The graph with no vertices, and its order, which lists none. A
      value, so that OCaml keeps it polymorphic. *)
  val empty : 'a1 t

  (** [of_graph g]: [g], with a topological order, or a cycle. *)
  val of_graph : 'a1 G.graph -> 'a1 t

  (** [split x l]: [Some (a, b)] if [l] is [a ++ x :: b], [x] not in [a]. *)
  val split : S.elt -> S.elt list -> (S.elt list * S.elt list) option

  (** [add_all ys s]: [s] with [ys]. *)
  val add_all : S.elt list -> S.t -> S.t

  (** One step of [mark]: if [x] is marked, so are its successors. *)
  val step : 'a1 G.graph -> S.t -> S.elt -> S.t

  (** [mark g r s]: [s] with the vertices of [r] that its vertices reach in
      [g], through [r]. In an order of [g], an edge goes forward, so going
      through [r] once, in order, is enough. *)
  val mark : 'a1 G.graph -> S.elt list -> S.t -> S.t

  (** [link u v g' n]: [n], whose graph is now [g'], which has one more
      edge, [u -> v], if both are vertices. *)
  val link : S.elt -> S.elt -> 'a1 G.graph -> 'a1 t -> 'a1 t

  (** [add_vertex v n]: [n] with the vertex [v], first in the order if it
      is new. *)
  val add_vertex : S.elt -> 'a1 t -> 'a1 t

  (** [add_edge u v n]: [n] with the edge [u -> v], if both are vertices.
      If [u] comes after [v], the vertices from [v] to [u] are reordered; if
      the edge closes a cycle, the sort runs again, and gives one. *)
  val add_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t

  (** [add_weight w u v n]: the same, the edge with the weight [w]. *)
  val add_weight : 'a1 -> S.elt -> S.elt -> 'a1 t -> 'a1 t

  (** [remove_vertex v n]: [n] without [v] and its edges. The order stays,
      without [v]; a cycle may be gone, so the sort runs again. *)
  val remove_vertex : S.elt -> 'a1 t -> 'a1 t

  (** [remove_edge u v n]: [n] without the edge [u -> v]. The order stays;
      a cycle may be gone, so the sort runs again. *)
  val remove_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t

  (** [try_add_edge u v n]: [add_edge u v n], unless the edge would close a
      cycle, or [n] has one already: then [None]. *)
  val try_add_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t option

  (** [is_dag n]: whether the graph has no cycle. *)
  val is_dag : 'a1 t -> bool
 end
