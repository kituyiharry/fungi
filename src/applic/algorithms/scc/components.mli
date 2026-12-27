(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/scc/Scc.v and OnlineConnectivity.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Strongly connected components, over a view of a graph.

    Tarjan's algorithm (Tarjan.v) and Kosaraju's (Kosaraju.v), over the view
    of a graph (model/View.v), giving the same thing: the strongly connected
    components, each as the list of its vertices, in a topological order:
    an edge goes from a component to the same one or to one after it.

    With them:
    - [index cs]: for each vertex, the position of its component in [cs],
      from 0;
    - [condense g cs]: the edges between components, as pairs of positions
      [(i, j)]: the graph of the components, which has no cycle. A pair
      comes once for each edge of [g] between the two, so it may come more
      than once.

    - [Components] is the code, extracted to OCaml.
    - [ComponentsLaws] proves it, for every graph [g] that keeps the laws of
      the view:
      - [tarjan_spec], [kosaraju_spec]: each gives the [components] of [g]
        (Strong.v): two vertices are in the same list exactly when each
        reaches the other ([components_spec]);
      - [agree]: they give the same components, each with the same vertices,
        maybe in another order;
      - [index_spec]: [index] gives the position of the component of a
        vertex;
      - [condense_spec], [condense_forward]: [condense] has the pair [(i, j)]
        exactly when an edge goes from component [i] to another, [j]; and
        then [i < j].

    An undirected graph holds each edge as two arcs, one each way: its
    components are its connected components. *)

module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type UndirectedSig = Sigs.UndirectedSig

module type ViewSig = Sigs.ViewSig

(** With sets [S] of vertices, and maps [M] from them. *)
module Kosaraju :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** [scan next ws seen acc]: search from each vertex of [ws] that is not
      in [seen], with [next]. [acc] lists the vertices done. *)
  val scan :
    (S.elt -> S.t -> S.elt list -> S.t * S.elt list) -> S.elt list -> S.t ->
    S.elt list -> S.t * S.elt list

  (** [visit succs fuel v seen acc]: search from [v], then list [v] in front
      of what is done. [fuel] is a list as long as the search can still go
      deep: only its length is used, to show that the search ends. *)
  val visit :
    (S.elt -> S.elt list) -> S.elt list -> S.elt -> S.t -> S.elt list ->
    S.t * S.elt list

  (** [finish_order vs succs]: the vertices [vs], each listed when the search
      is done with it, the last one first. *)
  val finish_order : S.elt list -> (S.elt -> S.elt list) -> S.elt list

  (** The vertices [t] has an edge from to [v]. *)
  val preds_in : S.elt list M.t -> S.elt -> S.elt list

  (** [t], with the edge [u -> v] the other way. *)
  val add_arc : S.elt -> S.elt list M.t -> S.elt -> S.elt list M.t

  (** [transpose vs succs]: for each vertex, those with an edge to it. *)
  val transpose : S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t

  (** [skip seen todo]: the first vertex of [todo] not in [seen], and what
      comes after it. *)
  val skip : S.t -> S.elt list -> (S.elt * S.elt list) option

  (** [grab preds fuel todo seen acc]: the vertices not in [seen] that reach
      one of [todo] without going through [seen], in front of [acc], and
      [seen] with them. [fuel] is as long as the number of vertices that can
      still be found. *)
  val grab :
    (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t -> S.elt list ->
    S.t * S.elt list

  (** [assign preds vs order seen out]: through [order], each vertex not in
      [seen] starts a component, in front of [out]. *)
  val assign :
    (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t -> S.elt list
    list -> S.elt list list

  (** [kosaraju vs succs]: the strongly connected components of the graph
      with the vertices [vs] and the successors [succs], in a topological
      order. *)
  val kosaraju : S.elt list -> (S.elt -> S.elt list) -> S.elt list list
 end

(** With sets [S] of vertices, and maps [M] from them. *)
module Tarjan :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** The state of the search: the number of each vertex reached, the stack
      with the number of each vertex on it, the last on top, the vertices in
      a component, the components, the last out first, and the next
      number. *)
  type env = (((int M.t * (S.elt * int) list) * S.t) * S.elt list list) * int

  val mkEnv :
    int M.t -> (S.elt * int) list -> S.t -> S.elt list list -> int -> env

  val index : env -> int M.t

  val stack : env -> (S.elt * int) list

  val placed : env -> S.t

  val comps : env -> S.elt list list

  val count : env -> int

  (** [pop k st c pl]: the vertices on top of [st] numbered [k] or more, in
      front of [c], the rest of [st], and [pl] with those vertices. *)
  val pop :
    int -> (S.elt * int) list -> S.elt list -> S.t -> (S.elt
    list * (S.elt * int) list) * S.t

  (** [scan next ws m e]: follow the edges to each of [ws]. [next] searches
      from a vertex not reached yet. [m] is the least number found so far. *)
  val scan :
    (S.elt -> env -> int * env) -> S.elt list -> int -> env -> int * env

  (** [visit succs fuel v e]: number [v], put it on the stack, search from
      it, and give [low]. If [low] is the number of [v], the vertices on the
      stack from [v] up are a component. [fuel] is a list as long as the
      search can still go deep: only its length is used, to show that the
      search ends. *)
  val visit : (S.elt -> S.elt list) -> S.elt list -> S.elt -> env -> int * env

  (** Nothing reached yet. *)
  val start : env

  (** [tarjan vs succs]: the strongly connected components of the graph with
      the vertices [vs] and the successors [succs], in a topological order. *)
  val tarjan : S.elt list -> (S.elt -> S.elt list) -> S.elt list list
 end

(** The components of the graphs of [G], with sets [S] and maps [M] of its
    vertices. From OCaml, use [Scc.Make]. *)
module Components :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 sig
  module K :
   sig
    val scan :
      (S.elt -> S.t -> S.elt list -> S.t * S.elt list) -> S.elt list -> S.t
      -> S.elt list -> S.t * S.elt list

    val visit :
      (S.elt -> S.elt list) -> S.elt list -> S.elt -> S.t -> S.elt list ->
      S.t * S.elt list

    val finish_order : S.elt list -> (S.elt -> S.elt list) -> S.elt list

    val preds_in : S.elt list M.t -> S.elt -> S.elt list

    val add_arc : S.elt -> S.elt list M.t -> S.elt -> S.elt list M.t

    val transpose : S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t

    val skip : S.t -> S.elt list -> (S.elt * S.elt list) option

    val grab :
      (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t -> S.elt list
      -> S.t * S.elt list

    val assign :
      (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t -> S.elt list
      list -> S.elt list list

    val kosaraju : S.elt list -> (S.elt -> S.elt list) -> S.elt list list
   end

  module T :
   sig
    type env =
      (((int M.t * (S.elt * int) list) * S.t) * S.elt list list) * int

    val mkEnv :
      int M.t -> (S.elt * int) list -> S.t -> S.elt list list -> int -> env

    val index : env -> int M.t

    val stack : env -> (S.elt * int) list

    val placed : env -> S.t

    val comps : env -> S.elt list list

    val count : env -> int

    val pop :
      int -> (S.elt * int) list -> S.elt list -> S.t -> (S.elt
      list * (S.elt * int) list) * S.t

    val scan :
      (S.elt -> env -> int * env) -> S.elt list -> int -> env -> int * env

    val visit :
      (S.elt -> S.elt list) -> S.elt list -> S.elt -> env -> int * env

    val start : env

    val tarjan : S.elt list -> (S.elt -> S.elt list) -> S.elt list list
   end

  (** [tarjan g]: the strongly connected components of [g], in a
      topological order, by Tarjan's algorithm. *)
  val tarjan : 'a1 G.graph -> S.elt list list

  (** [kosaraju g]: the same, by Kosaraju's algorithm. *)
  val kosaraju : 'a1 G.graph -> S.elt list list

  (** [m] with each vertex of [c] at [i]. *)
  val add_all : int -> int M.t -> S.elt list -> int M.t

  (** [index cs]: each vertex at the position of its list in [cs], from 0. *)
  val index : S.elt list list -> int M.t

  (** The pairs [(i, j)] for the edges from [x], at [i], to a vertex in
      another list, at [j]. *)
  val out_pairs : int M.t -> int -> S.elt list -> (int * int) list

  (** [condense g cs]: a pair [(i, j)] for each edge of [g] from a vertex at
      [i] to one at another position [j], with [ix = index cs]. *)
  val condense : 'a1 G.graph -> int M.t -> (int * int) list
 end

(** Connectivity in the graphs of [U], with the union-find [UF] of their
    vertices, whose equality is [E]. *)
module Connectivity :
 functor (U:UndirectedSig) ->
 functor (E:EqSig with type t = U.elt) ->
 functor (UF:sig
  type t

  val empty : t

  val add : E.t -> t -> t

  val mem : E.t -> t -> bool

  val find : E.t -> t -> E.t option

  val union : E.t -> E.t -> t -> t

  val same : E.t -> E.t -> t -> bool

  val compress : E.t -> t -> t

  val elements : t -> E.t list

  val count : t -> int

  val depth : E.t -> t -> int

  val invb : t -> bool
 end) ->
 sig
  (** A graph, and the union-find of its connected parts. *)
  type 'w t = { graph : 'w U.graph; classes : UF.t }

  val graph : 'a1 t -> 'a1 U.graph

  val classes : 'a1 t -> UF.t

  (** No vertices. *)
  val empty : 'a1 t

  (** [add_vertex v c]: [c] with the vertex [v], in a part of its own if it
      is new. *)
  val add_vertex : U.elt -> 'a1 t -> 'a1 t

  (** [add_edge u v c]: [c] with the edge [u - v], which joins the parts of
      [u] and [v]; [c] if either is not a vertex. *)
  val add_edge : U.elt -> U.elt -> 'a1 t -> 'a1 t

  (** [add_weight w u v c]: the same, with the weight [w] on the edge. *)
  val add_weight : 'a1 -> U.elt -> U.elt -> 'a1 t -> 'a1 t

  (** The union-find of the parts of [g]: each vertex, then each edge. *)
  val classes_of : 'a1 U.graph -> UF.t

  (** [of_graph g]: [g], with its parts, in time [O(V + E)] unions. *)
  val of_graph : 'a1 U.graph -> 'a1 t

  (** [remove_vertex v c]: [c] without [v] and its edges. The parts are
      found again, as [of_graph] does. *)
  val remove_vertex : U.elt -> 'a1 t -> 'a1 t

  (** [remove_edge u v c]: [c] without the edge [u - v]. The parts are found
      again, as [of_graph] does. *)
  val remove_edge : U.elt -> U.elt -> 'a1 t -> 'a1 t

  (** [connected c x y]: whether [x] is a vertex and a walk joins it to
      [y]. *)
  val connected : 'a1 t -> U.elt -> U.elt -> bool

  (** [representative c x]: a vertex of the part of [x], the same for the
      whole part; [None] if [x] is not a vertex. *)
  val representative : 'a1 t -> U.elt -> U.elt option

  (** The number of parts. *)
  val count : 'a1 t -> int
 end
