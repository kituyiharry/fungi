(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/path/PathAlgebra.v and Algebraic.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Path problems over a semiring, on the view of a graph.

    PathAlgebra.v, over the weighted view of a graph (model/View.v): each
    edge [u -> v] of a graph [g] has the weight [lift (G.weight_of g u v)] in
    the semiring [R]. [lift] chooses how the graph's weights count: an edge
    with no weight gives [lift None], and an edge of weight [zero] counts as no
    edge. To count the walks, every edge weighs [one]; for shortest walks,
    [lift] is the weight itself.

    - [Algebraic] is the code, extracted to OCaml: [walks], [upto],
      [closure] and [closures] of PathAlgebra.v, over the vertices and edges of
      [g], and [get], to read a vector.
    - [AlgebraicLaws] proves them over any lawful semiring, for every graph
      [g] of the view, with [ewt u v] the weight of an edge ([ewt_edge]):
      [walks_spec], [upto_spec], [closure_spec] and, where [one] absorbs,
      [closure_absorbs]: what PathAlgebra.v proves, for the walks of [g].
    - [Reach], [Shortest] and [Count] say what three semirings
      (model/Semirings.v) compute, against the spec of the graph:
      - [closure_reachable]: over [BoolSemiring], with every edge [true],
        [closure] is [true] at [t] exactly when [t] is reachable from [s]
        (spec/GraphPath.v);
      - [closure_shortest]: over [MinPlus], with the weights of the graph,
        [closure] at [t] is [Some d] exactly when some walk from [s] to [t]
        weighs [d] and none weighs less;
      - [walks_count]: over [CountSemiring], with every edge [1], [walks] at
        [t] is the number of walks of [k] edges from [s] to [t]. *)

module type EqSig = Sigs.EqSig

module type MapSig = Sigs.MapSig

(** A semiring: [add] and [mul], each with its identity. Path algorithms are
    semiring algorithms: [mul] the weights along a path, and [add] the paths.
    The semiring chooses what is computed:
    {v
      add    mul    zero    one      the add of all paths from u to v
      min    +      inf     0        the length of a shortest path
      or     and    false   true     whether v can be reached from u
      +      *      0       1        the number of paths
      max    min    0       inf      the width of a widest path
    v}
    Semirings.v has all four, and algo/path/PathAlgebra.v the algorithm that
    computes the [add] of all walks over any of them. *)
module type SemiringSig =
 sig
  (** The values. *)
  type t

  (** The identity of [add]: the sum of nothing. *)
  val zero : t

  (** [add x y]: [x] and [y] combined. *)
  val add : t -> t -> t

  (** The identity of [mul]: the weight of the path with no edges. *)
  val one : t

  (** [mul x y]: [x], then [y]: the weight of a path, from those of its
      parts. *)
  val mul : t -> t -> t
 end

module type WeightedViewSig = Sigs.WeightedViewSig

module PathAlgebra :
 functor (R:SemiringSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 sig
  (** A value for each vertex; [zero] for those that have none. *)
  type vec = R.t M.t

  (** The value of [v] in [x]. *)
  val get : vec -> V.t -> R.t

  (** [one] at [s], and [zero] elsewhere: the walk [[s]], with no edges. *)
  val single : V.t -> vec

  (** [y], with [a] added to the value of [v]. *)
  val bump : vec -> V.t -> R.t -> vec

  (** The value of [u] in [x], [mul] the weight of each edge [u -> v], added
      into [v] in [y]. *)
  val push : (V.t -> (V.t * R.t) list) -> vec -> vec -> V.t -> vec

  (** Every walk of [x] one edge further. *)
  val step : V.t list -> (V.t -> (V.t * R.t) list) -> vec -> vec

  (** The walks of exactly [k] edges from [s]. *)
  val walks : V.t list -> (V.t -> (V.t * R.t) list) -> int -> V.t -> vec

  (** [acc] and [x] added, at each vertex of [vs]. *)
  val vadd : V.t list -> vec -> vec -> vec

  val upto_from :
    V.t list -> (V.t -> (V.t * R.t) list) -> int -> vec -> vec -> vec

  (** The walks of at most [k] edges from [s]. *)
  val upto : V.t list -> (V.t -> (V.t * R.t) list) -> int -> V.t -> vec

  (** All the walks from [s], where [add one x = one]: those with fewer edges
      than there are vertices. *)
  val closure : V.t list -> (V.t -> (V.t * R.t) list) -> V.t -> vec

  (** The [closure] from each vertex. *)
  val closures : V.t list -> (V.t -> (V.t * R.t) list) -> vec M.t
 end

module Algebraic :
 functor (R:SemiringSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 sig
  module P :
   sig
    type vec = R.t M.t

    val get : vec -> V.t -> R.t

    val single : V.t -> vec

    val bump : vec -> V.t -> R.t -> vec

    val push : (V.t -> (V.t * R.t) list) -> vec -> vec -> V.t -> vec

    val step : V.t list -> (V.t -> (V.t * R.t) list) -> vec -> vec

    val walks : V.t list -> (V.t -> (V.t * R.t) list) -> int -> V.t -> vec

    val vadd : V.t list -> vec -> vec -> vec

    val upto_from :
      V.t list -> (V.t -> (V.t * R.t) list) -> int -> vec -> vec -> vec

    val upto : V.t list -> (V.t -> (V.t * R.t) list) -> int -> V.t -> vec

    val closure : V.t list -> (V.t -> (V.t * R.t) list) -> V.t -> vec

    val closures : V.t list -> (V.t -> (V.t * R.t) list) -> vec M.t
   end

  (** A value for each vertex. *)
  type vec = P.vec

  (** The value of [v] in [x]; [zero] if it has none. *)
  val get : vec -> V.t -> R.t

  (** The edges from [u], each with [lift] of its weight. *)
  val adj : ('a1 option -> R.t) -> 'a1 G.graph -> V.t -> (V.t * R.t) list

  (** The [add] of the weights of the walks from [s] of exactly [k] edges, at
      each vertex. *)
  val walks : ('a1 option -> R.t) -> 'a1 G.graph -> int -> V.t -> vec

  (** Of at most [k] edges. *)
  val upto : ('a1 option -> R.t) -> 'a1 G.graph -> int -> V.t -> vec

  (** Of all the walks from [s], where [one] absorbs. *)
  val closure : ('a1 option -> R.t) -> 'a1 G.graph -> V.t -> vec

  (** The [closure] from each vertex. *)
  val closures : ('a1 option -> R.t) -> 'a1 G.graph -> vec M.t
 end
