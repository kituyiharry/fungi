(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/acyclic/FindCycle.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Finding a cycle.

    A depth-first search that finds a cycle of a graph, or shows that it has
    none. It visits each vertex and each edge once, and is the same search for
    directed and undirected graphs.

    - [Search] is the search. It reads a graph only through the list of its
      vertices and the successors of each one, so any representation will do.
    - [Cycles] runs it on any graph that has the view of View.v, directed or
      undirected: [find_cycle] gives a cycle, if there is one, and [is_acyclic]
      says whether there is none.

    What is proved, for every well-formed graph of any lawful representation
    ([SearchLaws]), with [cycle] and [acyclic] from Cycle.v:
    - [find_cycle_sound]: what is found is a cycle;
    - [find_cycle_complete]: if nothing is found, there is no cycle;
    - [is_acyclic_spec]: so [is_acyclic] is right, both ways;
    - [is_acyclic_gequiv]: two representations of the same graph get the same
      answer.

    - [run_found] and [run_clear]: what [run] gives, a cycle, or, if there is
      none, a list of the vertices; in a directed graph, every edge goes
      forward in it ([forward]), so it is a topological order. TopoSort.v
      sorts with it.

    [CyclesLaws] states these for the extracted functions.

    How it works: the search goes as deep as it can from each vertex. A vertex
    is in one of three states: not seen yet; on the path from the start to where
    the search is now; or done, with everything after it seen. An edge to a
    vertex on the path closes a cycle: the path from there to here, and back. An
    edge to a vertex that is done leads nowhere new. The search lists each
    vertex when it is done, in front of the ones done before.

    In an undirected graph, the edge we came along also leads back to the path.
    It is not a cycle, so the search passes over it. That is the only
    difference between the two kinds. *)

module type SetSig = Sigs.SetSig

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

(** Finding a cycle in the graph [G], with sets [S] of its vertices. From OCaml,
    use [Acyclic.Make], which makes the sets from the order in the view. *)
module Cycles :
 functor (S:SetSig) ->
 functor (G:ViewSig with type elt = S.elt) ->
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

  (** [find_cycle g]: the vertices of a cycle of [g] in order, each once; [None]
      if [g] has no cycle. Each vertex has an edge to the next, and the last to
      the first. In an undirected graph, going along an edge and back is not a
      cycle, so there are at least three vertices, or one with an edge to
      itself. *)
  val find_cycle : 'a1 G.graph -> S.elt list option

  (** [is_acyclic g]: whether [g] has no cycle. *)
  val is_acyclic : 'a1 G.graph -> bool
 end
