(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/euler/Euler.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Eulerian trails: Hierholzer's algorithm.

    An Eulerian trail goes along every edge of a graph once. In a directed
    graph, each edge is taken the way it points; in an undirected one, either
    way. A trail may come back to vertices it has been to; it is a circuit
    when it ends where it starts.

    - [steps], [arcs_of], [trail], [circuit] and [eulerian] say what these
      are, for any representation of a graph.
    - [Hierholzer] is the algorithm. [start] reads the degrees: a trail must
      start where more edges leave than arrive, or, in an undirected graph, at
      a vertex of odd degree; and if every vertex is balanced, anywhere there
      is an edge. If more vertices are unbalanced than that, there is no trail.
      [visit] then walks from the start along edges not taken yet, until it is
      stuck, and, coming back, makes a circuit at each vertex that still has
      edges, which it splices in there. Each vertex is written when all its
      edges are taken, so the trail comes out in order, front first. If edges
      are left at the end, they can't be reached from the start: there is no
      trail.
    - [run] does all that, and [run_circuit] keeps only a circuit.
    - [Trails] runs them on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation,
    directed or undirected ([HierholzerLaws]): what [run] finds is a trail
    ([trail_sound], from [run_found]), and if it finds none, there is none
    ([trail_complete], from [run_complete]); the same for circuits
    ([circuit_sound], [circuit_complete]). [TrailsLaws] says the same of
    [trail_of] and [circuit_of].

    How it is proved: before each step, the edges not taken yet are
    balanced, except where the walk is and where the trail must end
    ([balanced]): there, one more edge leaves than arrives, or arrives than
    leaves (in an undirected graph, the degree is odd). So a walk can only get
    stuck at that end ([visit_right]); then, back at a vertex, its edges are
    balanced everywhere, and the walk from it gets stuck at it again: that is
    the circuit spliced in. If edges are left at the end, they touch no vertex
    of the trail, as the trail's vertices have none left and the rest is
    balanced. But a trail of the whole graph would have to cross from one to
    the other: so there is none.

    Each step takes an edge, so the walk is at most as deep as the number of
    edges: [visit] gets one more than that as fuel, and never runs out. *)

val last : 'a1 list -> 'a1 -> 'a1



module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type ViewSig = Sigs.ViewSig

module Hierholzer :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** [look d m v]: what [m] has for [v]; [d] if nothing. *)
  val look : 'a1 -> 'a1 M.t -> S.elt -> 'a1

  type state = S.elt list M.t * S.t M.t

  val coq_State : S.elt list M.t -> S.t M.t -> state

  val rest : state -> S.elt list M.t

  val used : state -> S.t M.t

  (** [l] from its first vertex that is not in [us]. *)
  val skip : S.t -> S.elt list -> S.elt list

  (** [pick k st u]: an edge from [u] not taken yet, to [v], with the state
      once it is taken: [Some v]; [None] if there is none. *)
  val pick : View.kind -> state -> S.elt -> S.elt option * state

  (** [visit k fuel u st acc]: from [u], take every edge it can reach that is
      not taken yet, and put the trail they make in front of [acc]. Each edge
      from [u] is followed as far as it goes, and coming back, the next is
      taken; [u] is written when none is left. *)
  val visit :
    View.kind -> int -> S.elt -> state -> S.elt list -> state * S.elt list

  (** The successors of [a] whose edge is not taken yet. *)
  val live : state -> S.elt -> S.elt list

  (** No edge taken yet. *)
  val init : S.elt list -> (S.elt -> S.elt list) -> state

  (** How many edges arrive at each vertex. *)
  val indegrees : S.elt list -> (S.elt -> S.elt list) -> int M.t

  (** The neighbours of [v] other than itself: its degree, but for loops,
      which add 2 and so do not change whether it is even. *)
  val loopless : (S.elt -> S.elt list) -> S.elt -> int

  (** The number of edges. *)
  val size : S.elt list -> (S.elt -> S.elt list) -> int

  (** [start k vs succs]: where a trail must start, by the degrees:
      [Some (Some s)]; [Some None] if there is no edge; [None] if the degrees
      allow no trail. *)
  val start :
    View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt option option

  (** [run k vs succs]: an Eulerian trail of the graph with the vertices [vs]
      and the successors [succs], directed or undirected as [k] says; [None]
      if there is none. *)
  val run :
    View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option

  (** [w] ends where it starts. *)
  val closedb : S.elt list -> bool

  (** [run_circuit k vs succs]: an Eulerian circuit; [None] if there is none. *)
  val run_circuit :
    View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option
 end

(** The functions to extract, over any graph with the view of View.v. *)
module Trails :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 sig
  module Run :
   sig
    val look : 'a1 -> 'a1 M.t -> S.elt -> 'a1

    type state = S.elt list M.t * S.t M.t

    val coq_State : S.elt list M.t -> S.t M.t -> state

    val rest : state -> S.elt list M.t

    val used : state -> S.t M.t

    val skip : S.t -> S.elt list -> S.elt list

    val pick : View.kind -> state -> S.elt -> S.elt option * state

    val visit :
      View.kind -> int -> S.elt -> state -> S.elt list -> state * S.elt list

    val live : state -> S.elt -> S.elt list

    val init : S.elt list -> (S.elt -> S.elt list) -> state

    val indegrees : S.elt list -> (S.elt -> S.elt list) -> int M.t

    val loopless : (S.elt -> S.elt list) -> S.elt -> int

    val size : S.elt list -> (S.elt -> S.elt list) -> int

    val start :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt option option

    val run :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option

    val closedb : S.elt list -> bool

    val run_circuit :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option
   end

  (** [trail_of g]: the vertices of an Eulerian trail of [g], in order, the
      first again at the end if it is a circuit; [None] if there is none. It
      goes along every edge once: in a directed graph the way it points, in
      an undirected one either way. A graph with no edge gives [[]]. *)
  val trail_of : 'a1 G.graph -> S.elt list option

  (** [circuit_of g]: an Eulerian circuit of [g]: a trail that ends where it
      starts; [None] if there is none. *)
  val circuit_of : 'a1 G.graph -> S.elt list option
 end
