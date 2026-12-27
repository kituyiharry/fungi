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

module Sort =
 functor (X:TotalLeBool') ->
 struct
  (** val merge : X.t list -> X.t list -> X.t list **)

  let rec merge l1 l2 =
    let rec merge_aux l3 =
      match l1 with
      | [] -> l3
      | a1 :: l1' ->
        (match l3 with
         | [] -> l1
         | a2 :: l2' ->
           if X.leb a1 a2 then a1 :: (merge l1' l3) else a2 :: (merge_aux l2'))
    in merge_aux l2

  (** val merge_list_to_stack :
      X.t list option list -> X.t list -> X.t list option list **)

  let rec merge_list_to_stack stack l =
    match stack with
    | [] -> (Some l) :: []
    | y :: stack' ->
      (match y with
       | Some l' -> None :: (merge_list_to_stack stack' (merge l' l))
       | None -> (Some l) :: stack')

  (** val merge_stack : X.t list option list -> X.t list **)

  let rec merge_stack = function
  | [] -> []
  | y :: stack' ->
    (match y with
     | Some l -> merge l (merge_stack stack')
     | None -> merge_stack stack')

  (** val iter_merge : X.t list option list -> X.t list -> X.t list **)

  let rec iter_merge stack = function
  | [] -> merge_stack stack
  | a :: l' -> iter_merge (merge_list_to_stack stack (a :: [])) l'

  (** val sort : X.t list -> X.t list **)

  let sort =
    iter_merge []

  (** val flatten_stack : X.t list option list -> X.t list **)

  let rec flatten_stack = function
  | [] -> []
  | o :: stack' ->
    (match o with
     | Some l -> List.append l (flatten_stack stack')
     | None -> flatten_stack stack')
 end

(** With sets [S] of vertices, and maps [M] from them. *)
module GaleShapley =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val run :
      (S.elt -> S.elt -> bool) -> (S.elt -> S.elt -> S.elt -> bool) -> S.elt
      list -> S.elt list -> S.elt list M.t -> S.elt M.t -> S.elt M.t **)

  (** [run acc better fuel free next holds]: the proposers [free] propose,
      each to the first acceptor of its list in [next], until none is free.
      [holds] has the proposer each acceptor holds. [fuel] is as long as
      the steps can still be: only its length is used, to show that the
      algorithm ends. *)
  let rec run acc better fuel free next holds =
    match fuel with
    | [] -> holds
    | _ :: fuel0 ->
      (match free with
       | [] -> holds
       | p :: free0 ->
         (match M.find_opt p next with
          | Some l ->
            (match l with
             | [] -> run acc better fuel0 free0 next holds
             | a :: rest ->
               let next0 = M.add p rest next in
               if acc a p
               then (match M.find_opt a holds with
                     | Some q ->
                       if better a p q
                       then run acc better fuel0 (q :: free0) next0
                              (M.add a p holds)
                       else run acc better fuel0 (p :: free0) next0 holds
                     | None ->
                       run acc better fuel0 free0 next0 (M.add a p holds))
               else run acc better fuel0 (p :: free0) next0 holds)
          | None -> run acc better fuel0 free0 next holds))

  (** val undup : S.elt list -> S.elt list **)

  (** [ps], each once. *)
  let undup ps =
    List.rev
      (snd
        ((fun f l a -> List.fold_left  f a l) (fun acc p ->
          if S.mem p (fst acc)
          then acc
          else ((S.add p (fst acc)), (p :: (snd acc)))) ps (S.empty, [])))

  (** val list_at : S.elt list M.t -> S.elt -> S.elt list **)

  (** The list of [p] in [next]. *)
  let list_at next p =
    match M.find_opt p next with
    | Some l -> l
    | None -> []

  (** val gale_shapley :
      (S.elt -> S.elt -> bool) -> (S.elt -> S.elt -> S.elt -> bool) -> (S.elt
      -> S.elt list) -> S.elt list -> (S.elt * S.elt) list **)

  (** [gale_shapley acc better pref ps]: a stable matching of the proposers
      [ps], as pairs [(p, a)] of a proposer and an acceptor. *)
  let gale_shapley acc better pref ps =
    let free = undup ps in
    let next =
      (fun f l a -> List.fold_left  f a l) (fun n p -> M.add p (pref p) n)
        free M.empty
    in
    let fuel = List.concat_map (fun p -> p :: (list_at next p)) free in
    List.map (fun b -> ((snd b), (fst b)))
      (M.bindings (run acc better fuel free next M.empty))
 end

(** With sets [S] of vertices, and maps [M] from them. A matching is kept as
    a map from each right vertex to its partner on the left. *)
module Augment =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val scan :
      (S.elt M.t -> S.t -> S.elt -> (S.elt M.t, S.t) Either.t option) ->
      S.elt M.t -> S.elt -> S.elt list -> S.t -> (S.elt M.t, S.t) Either.t
      option **)

  (** [scan try m u rs seen]: through each vertex [r] of [rs] not in
      [seen], an augmenting path from [u] that starts with [u -> r], with
      [try] to search from the partner of [r]. *)
  let rec scan try0 m u rs seen =
    match rs with
    | [] -> Some (Either.Right seen)
    | r :: rs0 ->
      if S.mem r seen
      then scan try0 m u rs0 seen
      else (match M.find_opt r m with
            | Some z ->
              (match try0 (M.remove r m) (S.add r seen) z with
               | Some s ->
                 (match s with
                  | Either.Left m' -> Some (Either.Left (M.add r u m'))
                  | Either.Right seen' -> scan try0 m u rs0 seen')
               | None -> None)
            | None -> Some (Either.Left (M.add r u m)))

  (** val free_succ : S.elt M.t -> S.t -> S.elt list -> S.elt option **)

  (** [free_succ m seen rs]: a vertex of [rs] not in [seen] that no pair has
      on its right, if there is one: the shortest path. *)
  let rec free_succ m seen = function
  | [] -> None
  | r :: rs0 ->
    if S.mem r seen
    then free_succ m seen rs0
    else (match M.find_opt r m with
          | Some _ -> free_succ m seen rs0
          | None -> Some r)

  (** val search :
      (S.elt -> S.elt list) -> S.elt list -> S.elt M.t -> S.t -> S.elt ->
      (S.elt M.t, S.t) Either.t option **)

  (** [search succs fuel m seen u]: an augmenting path from [u], through
      vertices not in [seen]: to a successor that no pair has on its right,
      if there is one, else through each successor in turn. [fuel] is as
      long as the search can still go deep: only its length is used, to show
      that the search ends. [None] when it is used up, which it is not. *)
  let rec search succs fuel m seen u =
    match fuel with
    | [] -> None
    | _ :: fuel0 ->
      (match free_succ m seen (succs u) with
       | Some r -> Some (Either.Left (M.add r u m))
       | None -> scan (search succs fuel0) m u (succs u) seen)

  (** val partners : S.elt M.t -> S.elt list -> S.elt list **)

  (** The partners of the vertices [rs] in [m]. *)
  let partners m rs =
    List.concat_map (fun r ->
      match M.find_opt r m with
      | Some z -> z :: []
      | None -> []) rs

  (** val set_of : S.elt list -> S.t **)

  (** The set of [xs]. *)
  let set_of xs =
    (fun f l a -> List.fold_left  f a l) (fun s x -> S.add x s) xs S.empty

  (** val assign :
      S.t -> S.elt list -> (S.elt -> S.elt list) -> S.elt list -> S.elt M.t
      -> S.t -> (S.elt M.t, S.elt list * S.elt list) Either.t **)

  (** [assign vset vs succs ls m matched]: [m], with a pair for each vertex of
      [ls] that is not in [matched], the vertices that [m] has on the left;
      or two lists that break Hall's condition. [vset] is the set of the
      vertices [vs]. *)
  let rec assign vset vs succs ls m matched =
    match ls with
    | [] -> Either.Left m
    | l :: ls0 ->
      if S.mem l matched
      then assign vset vs succs ls0 m matched
      else if S.mem l vset
           then (match search succs (l :: vs) m S.empty l with
                 | Some s ->
                   (match s with
                    | Either.Left m' ->
                      assign vset vs succs ls0 m' (S.add l matched)
                    | Either.Right seen ->
                      let rs = S.elements seen in
                      Either.Right ((l :: (partners m rs)), rs))
                 | None -> Either.Right ((l :: []), []))
           else Either.Right ((l :: []), [])

  (** val saturate :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list -> ((S.elt * S.elt)
      list, S.elt list * S.elt list) Either.t **)

  (** [saturate vs succs ls]: in the graph with the vertices [vs] and the
      successors [succs], [inl ms], a matching that saturates [ls], each
      pair [(l, r)] from [l] in [ls] to [r]; or [inr (s, t)], vertices [s]
      of [ls] whose successors are all in [t], which is shorter. *)
  let saturate vs succs ls =
    match assign (set_of vs) vs succs ls M.empty S.empty with
    | Either.Left m ->
      Either.Left (List.map (fun b -> ((snd b), (fst b))) (M.bindings m))
    | Either.Right w -> Either.Right w

  (** val hall : S.elt list -> (S.elt -> S.elt list) -> S.elt list -> bool **)

  (** [hall vs succs ls]: whether Hall's condition holds on [ls]. *)
  let hall vs succs ls =
    match saturate vs succs ls with
    | Either.Left _ -> true
    | Either.Right _ -> false
 end

(** Matchings of the graphs of [G], with sets [S] and maps [M] of its
    vertices. From OCaml, use [Matching.Bipartite]. *)
module Hall =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 struct
  module A = Augment(S)(M)

  (** val saturate :
      'a1 G.graph -> S.elt list -> ((S.elt * S.elt) list, S.elt list * S.elt
      list) Either.t **)

  (** [saturate g ls]: [inl ms], a matching of [g] that saturates [ls], each
      pair [(l, r)] along an edge [l -> r], with [l] in [ls]; or
      [inr (s, t)]: vertices [s] of [ls] whose successors are all in [t],
      which is shorter. *)
  let saturate g ls =
    A.saturate (G.vertices_of g) (G.succs_of g) ls

  (** val hall : 'a1 G.graph -> S.elt list -> bool **)

  (** [hall g ls]: whether Hall's condition holds on [ls]. *)
  let hall g ls =
    A.hall (G.vertices_of g) (G.succs_of g) ls
 end

(** Stable matchings of the graphs of [G], with weights [W], and sets [S]
    and maps [M] of its vertices. From OCaml, use [Matching.Stable]. The
    code needs only a total order on the weights, to sort them; the proofs,
    in [StableLaws], need it transitive too. *)
module Stable =
 functor (W:TotalLeBool') ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:WeightedViewSig with type elt = S.elt) ->
 struct
  module GS = GaleShapley(S)(M)

  (** Acceptors with their weights, the heaviest first. *)
  module Heavier =
   struct
    type t = S.elt * W.t

    (** val leb : t -> t -> bool **)

    let leb x y =
      W.leb (snd y) (snd x)
   end

  module Sort = Sort(Heavier)

  (** val above : W.t -> W.t -> bool **)

  (** [above x y]: [x] is heavier than [y], and does not weigh the same. *)
  let above x y =
    (&&) (W.leb y x) (Bool.not (W.leb x y))

  (** val set_of : S.elt list -> S.t **)

  (** The set of [xs]. *)
  let set_of xs =
    (fun f l a -> List.fold_left  f a l) (fun s x -> S.add x s) xs S.empty

  (** val rated : W.t G.graph -> S.t -> S.elt -> (S.elt * W.t) list **)

  (** The acceptors of [aset] that [p] has a weighted edge to, with the
      weights. *)
  let rated g aset p =
    List.concat_map (fun a ->
      if S.mem a aset
      then (match G.weight_of g p a with
            | Some w -> (a, w) :: []
            | None -> [])
      else []) (G.succs_of g p)

  (** val prefs : W.t G.graph -> S.t -> S.elt -> S.elt list **)

  (** [prefs g aset p]: the list of [p], the heaviest edge first. *)
  let prefs g aset p =
    List.map fst (Sort.sort (rated g aset p))

  (** val takes : W.t G.graph -> S.t -> S.elt -> S.elt -> bool **)

  (** [a] takes [p]: [p] is a proposer, and [a -> p] has a weight. *)
  let takes g pset a p =
    (&&) (S.mem p pset)
      (match G.weight_of g a p with
       | Some _ -> true
       | None -> false)

  (** val likes : W.t G.graph -> S.elt -> S.elt -> S.elt -> bool **)

  (** [a] likes [p] better than [q]: [a -> p] is heavier than [a -> q]. *)
  let likes g a p q =
    match G.weight_of g a p with
    | Some x ->
      (match G.weight_of g a q with
       | Some y -> above x y
       | None -> false)
    | None -> false

  (** val stable :
      W.t G.graph -> S.elt list -> S.elt list -> (S.elt * S.elt) list **)

  (** [stable g ps accs]: a stable matching of the proposers [ps] with the
      acceptors [accs], as pairs [(p, a)], by the Gale-Shapley algorithm.
      Each proposer proposes down its edges to acceptors, the heaviest
      first. *)
  let stable g ps accs =
    GS.gale_shapley (takes g (set_of ps)) (likes g) (prefs g (set_of accs)) ps
 end
