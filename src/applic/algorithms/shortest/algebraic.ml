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

module PathAlgebra =
 functor (R:SemiringSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 struct
  (** A value for each vertex; [zero] for those that have none. *)
  type vec = R.t M.t

  (** val get : vec -> V.t -> R.t **)

  (** The value of [v] in [x]. *)
  let get x v =
    match M.find_opt v x with
    | Some a -> a
    | None -> R.zero

  (** val single : V.t -> vec **)

  (** [one] at [s], and [zero] elsewhere: the walk [[s]], with no edges. *)
  let single s =
    M.add s R.one M.empty

  (** val bump : vec -> V.t -> R.t -> vec **)

  (** [y], with [a] added to the value of [v]. *)
  let bump y v a =
    M.add v (R.add (get y v) a) y

  (** val push : (V.t -> (V.t * R.t) list) -> vec -> vec -> V.t -> vec **)

  (** The value of [u] in [x], [mul] the weight of each edge [u -> v], added
      into [v] in [y]. *)
  let push adj0 x y u =
    let xu = get x u in
    (fun f l a -> List.fold_left  f a l) (fun y0 vw ->
      bump y0 (fst vw) (R.mul xu (snd vw))) (adj0 u) y

  (** val step : V.t list -> (V.t -> (V.t * R.t) list) -> vec -> vec **)

  (** Every walk of [x] one edge further. *)
  let step vs adj0 x =
    (fun f l a -> List.fold_left  f a l) (push adj0 x) vs M.empty

  (** val walks :
      V.t list -> (V.t -> (V.t * R.t) list) -> int -> V.t -> vec **)

  (** The walks of exactly [k] edges from [s]. *)
  let rec walks vs adj0 k s =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> single s)
      (fun k0 -> step vs adj0 (walks vs adj0 k0 s))
      k

  (** val vadd : V.t list -> vec -> vec -> vec **)

  (** [acc] and [x] added, at each vertex of [vs]. *)
  let vadd vs acc x =
    (fun f l a -> List.fold_left  f a l) (fun acc0 v ->
      bump acc0 v (get x v)) vs acc

  (** val upto_from :
      V.t list -> (V.t -> (V.t * R.t) list) -> int -> vec -> vec -> vec **)

  let rec upto_from vs adj0 k x acc =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> acc)
      (fun k0 ->
      let x' = step vs adj0 x in upto_from vs adj0 k0 x' (vadd vs acc x'))
      k

  (** val upto :
      V.t list -> (V.t -> (V.t * R.t) list) -> int -> V.t -> vec **)

  (** The walks of at most [k] edges from [s]. *)
  let upto vs adj0 k s =
    upto_from vs adj0 k (single s) (single s)

  (** val closure : V.t list -> (V.t -> (V.t * R.t) list) -> V.t -> vec **)

  (** All the walks from [s], where [add one x = one]: those with fewer edges
      than there are vertices. *)
  let closure vs adj0 s =
    upto vs adj0 ((fun n -> Stdlib.max 0 (n - 1)) (List.length vs)) s

  (** val closures : V.t list -> (V.t -> (V.t * R.t) list) -> vec M.t **)

  (** The [closure] from each vertex. *)
  let closures vs adj0 =
    (fun f l a -> List.fold_left  f a l) (fun m s ->
      M.add s (closure vs adj0 s) m) vs M.empty
 end

module Algebraic =
 functor (R:SemiringSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 struct
  module P = PathAlgebra(R)(V)(M)

  (** A value for each vertex. *)
  type vec = P.vec

  (** val get : vec -> V.t -> R.t **)

  (** The value of [v] in [x]; [zero] if it has none. *)
  let get =
    P.get

  (** val adj :
      ('a1 option -> R.t) -> 'a1 G.graph -> V.t -> (V.t * R.t) list **)

  (** The edges from [u], each with [lift] of its weight. *)
  let adj lift g u =
    List.map (fun v -> (v, (lift (G.weight_of g u v)))) (G.succs_of g u)

  (** val walks : ('a1 option -> R.t) -> 'a1 G.graph -> int -> V.t -> vec **)

  (** The [add] of the weights of the walks from [s] of exactly [k] edges, at
      each vertex. *)
  let walks lift g k s =
    P.walks (G.vertices_of g) (adj lift g) k s

  (** val upto : ('a1 option -> R.t) -> 'a1 G.graph -> int -> V.t -> vec **)

  (** Of at most [k] edges. *)
  let upto lift g k s =
    P.upto (G.vertices_of g) (adj lift g) k s

  (** val closure : ('a1 option -> R.t) -> 'a1 G.graph -> V.t -> vec **)

  (** Of all the walks from [s], where [one] absorbs. *)
  let closure lift g s =
    P.closure (G.vertices_of g) (adj lift g) s

  (** val closures : ('a1 option -> R.t) -> 'a1 G.graph -> vec M.t **)

  (** The [closure] from each vertex. *)
  let closures lift g =
    P.closures (G.vertices_of g) (adj lift g)
 end
