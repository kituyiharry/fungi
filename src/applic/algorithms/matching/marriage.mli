(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/matching/Augment.v, GaleShapley.v and Matching.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Matchings, over a view of a graph.

    - [Hall]: Hall's theorem, with the augmenting paths of Augment.v, over
      the view of a graph (model/View.v). [saturate g ls] is a matching of
      [g] that saturates [ls], or the vertices of [ls] that break Hall's
      condition; [hall g ls] says which. [HallLaws] proves them, for every
      graph that keeps the laws of its view: [saturate_matching],
      [saturate_deficient], [hall_spec], and Hall's theorem,
      [hall_theorem].
    - [Stable]: a stable matching, by the Gale-Shapley algorithm
      (GaleShapley.v), over the view of a graph with weights. A vertex
      likes a vertex better than another when the edge to it is heavier.
      [stable g ps accs]: the proposers [ps] propose to the acceptors
      [accs], each down the edges out of it, the heaviest first. A proposer
      [p] and an acceptor [a] can be a pair when [p -> a] has a weight, and
      [a -> p] too: on an undirected graph, these are the same edge, which
      both rate the same.
      [StableLaws] proves it, for every graph that keeps the laws of its
      view, and weights in a total order, transitive
      ([Orders.TotalTransitiveLeBool'] of the standard library; [Stable]
      itself takes [Orders.TotalLeBool'], without transitivity):
      - [stable_spec]: the result is a stable matching ([wstable]): no
        proposer and acceptor, each free or paired with one it likes less,
        rate each other ([wblocking]). Equal weights are ties: with them,
        a pair blocks only if each likes the other strictly better;
      - [stable_optimal]: if no vertex gives two others weights that
        compare equal ([no_ties]), each proposer gets the best partner it
        has in any stable matching. So the result does not depend on the
        order of [ps], nor on how the graph lists the edges. *)

module type TotalLeBool' =
 sig
  type t

  val leb : t -> t -> bool
 end

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type ViewSig = Sigs.ViewSig

module type WeightedViewSig = Sigs.WeightedViewSig

module Sort :
 functor (X:TotalLeBool') ->
 sig
  val merge : X.t list -> X.t list -> X.t list

  val merge_list_to_stack :
    X.t list option list -> X.t list -> X.t list option list

  val merge_stack : X.t list option list -> X.t list

  val iter_merge : X.t list option list -> X.t list -> X.t list

  val sort : X.t list -> X.t list

  val flatten_stack : X.t list option list -> X.t list
 end

(** With sets [S] of vertices, and maps [M] from them. *)
module GaleShapley :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** [run acc better fuel free next holds]: the proposers [free] propose,
      each to the first acceptor of its list in [next], until none is free.
      [holds] has the proposer each acceptor holds. [fuel] is as long as
      the steps can still be: only its length is used, to show that the
      algorithm ends. *)
  val run :
    (S.elt -> S.elt -> bool) -> (S.elt -> S.elt -> S.elt -> bool) -> S.elt
    list -> S.elt list -> S.elt list M.t -> S.elt M.t -> S.elt M.t

  (** [ps], each once. *)
  val undup : S.elt list -> S.elt list

  (** The list of [p] in [next]. *)
  val list_at : S.elt list M.t -> S.elt -> S.elt list

  (** [gale_shapley acc better pref ps]: a stable matching of the proposers
      [ps], as pairs [(p, a)] of a proposer and an acceptor. *)
  val gale_shapley :
    (S.elt -> S.elt -> bool) -> (S.elt -> S.elt -> S.elt -> bool) -> (S.elt
    -> S.elt list) -> S.elt list -> (S.elt * S.elt) list
 end

(** With sets [S] of vertices, and maps [M] from them. A matching is kept as
    a map from each right vertex to its partner on the left. *)
module Augment :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 sig
  (** [scan try m u rs seen]: through each vertex [r] of [rs] not in
      [seen], an augmenting path from [u] that starts with [u -> r], with
      [try] to search from the partner of [r]. *)
  val scan :
    (S.elt M.t -> S.t -> S.elt -> (S.elt M.t, S.t) Either.t option) -> S.elt
    M.t -> S.elt -> S.elt list -> S.t -> (S.elt M.t, S.t) Either.t option

  (** [free_succ m seen rs]: a vertex of [rs] not in [seen] that no pair has
      on its right, if there is one: the shortest path. *)
  val free_succ : S.elt M.t -> S.t -> S.elt list -> S.elt option

  (** [search succs fuel m seen u]: an augmenting path from [u], through
      vertices not in [seen]: to a successor that no pair has on its right,
      if there is one, else through each successor in turn. [fuel] is as
      long as the search can still go deep: only its length is used, to show
      that the search ends. [None] when it is used up, which it is not. *)
  val search :
    (S.elt -> S.elt list) -> S.elt list -> S.elt M.t -> S.t -> S.elt ->
    (S.elt M.t, S.t) Either.t option

  (** The partners of the vertices [rs] in [m]. *)
  val partners : S.elt M.t -> S.elt list -> S.elt list

  (** The set of [xs]. *)
  val set_of : S.elt list -> S.t

  (** [assign vset vs succs ls m matched]: [m], with a pair for each vertex of
      [ls] that is not in [matched], the vertices that [m] has on the left;
      or two lists that break Hall's condition. [vset] is the set of the
      vertices [vs]. *)
  val assign :
    S.t -> S.elt list -> (S.elt -> S.elt list) -> S.elt list -> S.elt M.t ->
    S.t -> (S.elt M.t, S.elt list * S.elt list) Either.t

  (** [saturate vs succs ls]: in the graph with the vertices [vs] and the
      successors [succs], [inl ms], a matching that saturates [ls], each
      pair [(l, r)] from [l] in [ls] to [r]; or [inr (s, t)], vertices [s]
      of [ls] whose successors are all in [t], which is shorter. *)
  val saturate :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list -> ((S.elt * S.elt)
    list, S.elt list * S.elt list) Either.t

  (** [hall vs succs ls]: whether Hall's condition holds on [ls]. *)
  val hall : S.elt list -> (S.elt -> S.elt list) -> S.elt list -> bool
 end

(** Matchings of the graphs of [G], with sets [S] and maps [M] of its
    vertices. From OCaml, use [Matching.Bipartite]. *)
module Hall :
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 sig
  module A :
   sig
    val scan :
      (S.elt M.t -> S.t -> S.elt -> (S.elt M.t, S.t) Either.t option) ->
      S.elt M.t -> S.elt -> S.elt list -> S.t -> (S.elt M.t, S.t) Either.t
      option

    val free_succ : S.elt M.t -> S.t -> S.elt list -> S.elt option

    val search :
      (S.elt -> S.elt list) -> S.elt list -> S.elt M.t -> S.t -> S.elt ->
      (S.elt M.t, S.t) Either.t option

    val partners : S.elt M.t -> S.elt list -> S.elt list

    val set_of : S.elt list -> S.t

    val assign :
      S.t -> S.elt list -> (S.elt -> S.elt list) -> S.elt list -> S.elt M.t
      -> S.t -> (S.elt M.t, S.elt list * S.elt list) Either.t

    val saturate :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list -> ((S.elt * S.elt)
      list, S.elt list * S.elt list) Either.t

    val hall : S.elt list -> (S.elt -> S.elt list) -> S.elt list -> bool
   end

  (** [saturate g ls]: [inl ms], a matching of [g] that saturates [ls], each
      pair [(l, r)] along an edge [l -> r], with [l] in [ls]; or
      [inr (s, t)]: vertices [s] of [ls] whose successors are all in [t],
      which is shorter. *)
  val saturate :
    'a1 G.graph -> S.elt list -> ((S.elt * S.elt) list, S.elt list * S.elt
    list) Either.t

  (** [hall g ls]: whether Hall's condition holds on [ls]. *)
  val hall : 'a1 G.graph -> S.elt list -> bool
 end

(** Stable matchings of the graphs of [G], with weights [W], and sets [S]
    and maps [M] of its vertices. From OCaml, use [Matching.Stable]. The
    code needs only a total order on the weights, to sort them; the proofs,
    in [StableLaws], need it transitive too. *)
module Stable :
 functor (W:TotalLeBool') ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:WeightedViewSig with type elt = S.elt) ->
 sig
  module GS :
   sig
    val run :
      (S.elt -> S.elt -> bool) -> (S.elt -> S.elt -> S.elt -> bool) -> S.elt
      list -> S.elt list -> S.elt list M.t -> S.elt M.t -> S.elt M.t

    val undup : S.elt list -> S.elt list

    val list_at : S.elt list M.t -> S.elt -> S.elt list

    val gale_shapley :
      (S.elt -> S.elt -> bool) -> (S.elt -> S.elt -> S.elt -> bool) -> (S.elt
      -> S.elt list) -> S.elt list -> (S.elt * S.elt) list
   end

  (** Acceptors with their weights, the heaviest first. *)
  module Heavier :
   sig
    type t = S.elt * W.t

    val leb : t -> t -> bool
   end

  module Sort :
   sig
    val merge : (S.elt * W.t) list -> (S.elt * W.t) list -> (S.elt * W.t) list

    val merge_list_to_stack :
      (S.elt * W.t) list option list -> (S.elt * W.t) list -> (S.elt * W.t)
      list option list

    val merge_stack : (S.elt * W.t) list option list -> (S.elt * W.t) list

    val iter_merge :
      (S.elt * W.t) list option list -> (S.elt * W.t) list -> (S.elt * W.t)
      list

    val sort : (S.elt * W.t) list -> (S.elt * W.t) list

    val flatten_stack : (S.elt * W.t) list option list -> (S.elt * W.t) list
   end

  (** [above x y]: [x] is heavier than [y], and does not weigh the same. *)
  val above : W.t -> W.t -> bool

  (** The set of [xs]. *)
  val set_of : S.elt list -> S.t

  (** The acceptors of [aset] that [p] has a weighted edge to, with the
      weights. *)
  val rated : W.t G.graph -> S.t -> S.elt -> (S.elt * W.t) list

  (** [prefs g aset p]: the list of [p], the heaviest edge first. *)
  val prefs : W.t G.graph -> S.t -> S.elt -> S.elt list

  (** [a] takes [p]: [p] is a proposer, and [a -> p] has a weight. *)
  val takes : W.t G.graph -> S.t -> S.elt -> S.elt -> bool

  (** [a] likes [p] better than [q]: [a -> p] is heavier than [a -> q]. *)
  val likes : W.t G.graph -> S.elt -> S.elt -> S.elt -> bool

  (** [stable g ps accs]: a stable matching of the proposers [ps] with the
      acceptors [accs], as pairs [(p, a)], by the Gale-Shapley algorithm.
      Each proposer proposes down its edges to acceptors, the heaviest
      first. *)
  val stable : W.t G.graph -> S.elt list -> S.elt list -> (S.elt * S.elt) list
 end
