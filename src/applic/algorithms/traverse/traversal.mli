(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/traverse/Frontier.v and Traversal.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Traversing a graph: breadth-first, depth-first, or in any order.

    One traversal, written over a frontier (Frontier.v): the vertices that it
    has seen an edge to, but not visited yet. Its order is the frontier's. A
    queue gives breadth-first search, and a stack depth-first search, from the
    same code.

    It visits each vertex that can be reached from the start vertices, once,
    and tells which vertex it came from: its parent. It starts from the start
    vertices one after the other: once it has visited all it can reach from
    one, it goes on from the next one that it has not visited yet. So from all
    the vertices of a graph, it visits all of them, as a forest.

    - [Search] is the traversal. It reads a graph only through the list of its
      vertices and the successors of each one, so any representation will do.
    - [Traverse] runs it on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation,
    and for every frontier that keeps its laws, whatever its order
    ([SearchLaws]):
    - [visits_nodup]: no vertex is visited twice;
    - [visits_parent]: the parent of a vertex was visited before it, and has an
      edge to it; a vertex with no parent is one of the start vertices;
    - [visits_reachable] and [visits_complete]: the vertices that are visited
      are those that can be reached from the start vertices ([reachable], in
      GraphPath.v), each start vertex being a vertex of the graph;
    - [fold_until_spec] and [fold_spec]: a fold sees the visits in that order,
      up to where it asks to stop.

    [TraverseLaws] states these for the extracted functions, and [order_rt]
    with Rocq's [clos_refl_trans] of the edges.

    How it works: the frontier holds items [(parent, vertex)]. The traversal
    takes one out. If its vertex has been visited already, it is passed over.
    If not, it is visited, and an item for each of its successors goes in. A
    vertex can be in the frontier more than once, from different parents: the
    first to come out is the one that counts. That is what makes a stack give
    a depth-first search: the parent is the vertex visited last that has an
    edge to it.

    What a frontier holds is counted as it goes, so that the search for an
    item that is not visited yet is seen to end. The number of visits is at
    most the number of vertices: [fuel] is their list, and is never used up on
    a well-formed graph. *)

module type SetSig = Sigs.SetSig

module type ViewSig = Sigs.ViewSig

module type FrontierSig = Sigs.FrontierSig

(** A list, newest item first. *)
module Lifo :
 sig
  (** The items, newest first. *)
  type 'a t = 'a list

  (** A stack with no items. *)
  val empty : unit -> 'a1 t

  (** [push x f]: [x] on top of [f]. *)
  val push : 'a1 -> 'a1 t -> 'a1 t

  (** [pop f]: the newest item, and the rest. *)
  val pop : 'a1 t -> ('a1 * 'a1 t) option
 end

(** Two lists: the front, oldest item first, and the back, newest first. An
    item is pushed onto the back, and popped from the front. When the front is
    empty, the back is turned around to make a new one. Each item is moved
    once, so each operation takes constant time, on average over many. *)
module Fifo :
 sig
  (** The front, oldest first, and the back, newest first. *)
  type 'a t = 'a list * 'a list

  (** A queue with no items. *)
  val empty : unit -> 'a1 t

  (** [push x f]: [f], with [x] at the back. *)
  val push : 'a1 -> 'a1 t -> 'a1 t

  (** [pop f]: the oldest item, and the rest. *)
  val pop : 'a1 t -> ('a1 * 'a1 t) option
 end

(** What a fold's function says after each visit: go on, or stop here. Both
    carry what the fold has so far. *)
type 'a step =
| Continue of 'a
| Stop of 'a

(** The traversal, with sets [S] of vertices and the frontier [F]. *)
module Search :
 functor (S:SetSig) ->
 functor (F:FrontierSig) ->
 sig
  (** What the frontier holds: a vertex, and the one it was reached from, if it
      was not a start vertex. *)
  type item = S.elt option * S.elt

  (** [push_all p ws f n]: [f], with an item for each of [ws], from [p]. [n] is
      the number of items in [f], and so is the second result of the new one. *)
  val push_all :
    S.elt option -> S.elt list -> item F.t -> int -> item F.t * int

  (** [next n f seen]: the first item to come out of [f] whose vertex is not in
      [seen], if there is one, and what is left of [f]. The items before it are
      dropped. [n] is the number of items in [f], and the last result is the
      number left. *)
  val next : int -> item F.t -> S.t -> (item option * item F.t) * int

  (** [first_new todo seen]: the first of [todo] that is not in [seen], and the
      ones after it. *)
  val first_new : S.elt list -> S.t -> (S.elt * S.elt list) option

  (** [go succs visit fuel todo f n seen acc]: go on with the traversal. [seen]
      has the vertices visited so far, [f] the items to look at, [n] of them,
      and [todo] the start vertices still to go to. [visit] is called on each
      vertex that is visited, with its parent and what the fold has so far.
      [fuel] is a list at least as long as the number of vertices that are
      still to be visited: its elements are not used, only its length, to show
      that the traversal ends. *)
  val go :
    (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 -> 'a1 step) ->
    S.elt list -> S.elt list -> item F.t -> int -> S.t -> 'a1 -> 'a1

  (** [fold_until vs succs visit starts acc]: traverse the graph with the
      vertices [vs] and the successors [succs], from [starts], calling [visit]
      on each vertex that is visited, with its parent and what it returned
      last, starting with [acc]. Stop when [visit] says so, or when there is
      nothing more to visit. *)
  val fold_until :
    S.elt list -> (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 ->
    'a1 step) -> S.elt list -> 'a1 -> 'a1

  (** [fold vs succs visit starts acc]: [fold_until], to the end. *)
  val fold :
    S.elt list -> (S.elt -> S.elt list) -> (S.elt option -> S.elt -> 'a1 ->
    'a1) -> S.elt list -> 'a1 -> 'a1

  (** [visits vs succs starts]: the vertices visited, in order, each with its
      parent. *)
  val visits : S.elt list -> (S.elt -> S.elt list) -> S.elt list -> item list
 end

(** Traversing the graph [G], with sets [S] of its vertices and the frontier
    [F]. From OCaml, use [Traverse.Make], which makes the sets from the order in
    the view, or [Traverse.Bfs] and [Traverse.Dfs]. *)
module Traverse :
 functor (S:SetSig) ->
 functor (F:FrontierSig) ->
 functor (G:ViewSig with type elt = S.elt) ->
 sig
  module Run :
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

  (** [fold_until visit g starts acc]: visit each vertex of [g] that can be
      reached from [starts], once, in the frontier's order. [visit p v a] is
      called on each, with [p] the vertex it was reached from, [None] for a
      start vertex, and [a] what [visit] returned last, [acc] at first. If it
      returns [Stop a], the traversal stops there, with [a]. *)
  val fold_until :
    (S.elt option -> S.elt -> 'a2 -> 'a2 step) -> 'a1 G.graph -> S.elt list
    -> 'a2 -> 'a2

  (** [fold visit g starts acc]: [fold_until], to the end. *)
  val fold :
    (S.elt option -> S.elt -> 'a2 -> 'a2) -> 'a1 G.graph -> S.elt list -> 'a2
    -> 'a2

  (** [visits g starts]: each vertex visited, in order, with the vertex it was
      reached from. *)
  val visits : 'a1 G.graph -> S.elt list -> (S.elt option * S.elt) list

  (** [order g starts]: the vertices visited, in order. *)
  val order : 'a1 G.graph -> S.elt list -> S.elt list
 end
