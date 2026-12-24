(** * Walks and their weights: what a shortest path is

    What the shortest-path algorithms (Relax.v, Dijkstra.v, BellmanFord.v,
    Single.v) are proved against, for any graph whose edges have weights,
    read as a function [wt]: [wt u v] is the weight of the edge [u -> v], and
    [None] if there is no edge, or it has no weight.

    - [cost p]: the weight of a walk [p], a list of vertices, each joined to
      the next by an edge: the sum of the weights of its edges. A walk with
      one vertex costs [zero]; a list that is not a walk has no cost.
    - [walk s t p c]: [p] is a walk from [s] to [t] that costs [c]; over a
      graph whose edges are those with a weight, there is one exactly when
      [t] is [reachable] from [s] (spec/GraphPath.v: [walk_to_reachable],
      [reachable_to_walk]);
      [shortest s t p c]: and no walk from [s] to [t] costs less.
    - [neg_cycle s]: from [s], a walk reaches a closed walk that costs less
      than [zero], so no walk is shortest: each turn round it costs less.

    The weights are [LawfulPathWeightSig]: the weights of the spanning trees
    ([LawfulWeightSig], model/Sigs.v), a total order and a commutative monoid
    whose sums keep the order, with one more law: sums keep the order
    strictly, so that adding a weight can be undone in a comparison
    ([add_leb_cancel]). OCaml's [Int] keeps the laws as long as no sum
    overflows, as do the integers and rationals; [Float] keeps them only up
    to rounding.

    The algorithms compare distances with their number of edges, [hops],
    as a tie-break: [lexleb] orders pairs [(c, h)] by [c], then [h]. A walk
    is then shortest when no walk costs less, and no walk with as few edges
    costs as little. So the predecessors that the algorithms record always
    lead back to the start, in [h] steps, even where edges weigh [zero].

    [Walks W] has the definitions and the lemmas, for the weights [W]:
    - the costs of walks joined end to end ([cost_app], [walk_snoc]);
    - [potential]: if [d] gives a weight to each vertex that a walk from
      [s] reaches, [d s] is at most [zero], and no edge [u -> v] has
      [d u + wt u v] less than [d v], then [d t] is at most the cost of any
      walk from [s] to [t]. The algorithms finish in such a state, so what
      they find is shortest;
    - [short_walk]: with no [neg_cycle], every walk from [s] can be cut down,
      without costing more, to one with fewer edges than there are vertices.
      This is why Bellman-Ford's rounds can stop. *)

From Stdlib Require Import List ListDec Bool Arith Lia Wellfounded.
Import ListNotations.
From Fungi.spec Require Import Graph GraphPath.
From Fungi.model Require Import Sigs.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The weights *)

(** Sums keep the order strictly: [x + z <= y + z] only if [x <= y]. *)
Module Type CancelLaws (Import W : WeightSig).
  Axiom add_leb_cancel : forall x y z, leb (add x z) (add y z) = true -> leb x y = true.
End CancelLaws.

(** The weights of the shortest-path algorithms: [LawfulWeightSig] with
    [CancelLaws]. *)
Module Type LawfulPathWeightSig := WeightSig <+ MonoidLaws <+ CommLaws <+ WeightLaws <+ CancelLaws.

(** [lexleb leb a b]: [a] comes before or with [b], comparing the weights by
    [leb], then the numbers of edges. *)
Definition lexleb {A : Type} (leb : A -> A -> bool) (a b : A * nat) : bool :=
  if leb (fst a) (fst b) then (if leb (fst b) (fst a) then Init.Nat.leb (snd a) (snd b) else true)
  else false.

(** [dplus add a w]: the distance [a], one edge of weight [w] further. *)
Definition dplus {A : Type} (add : A -> A -> A) (a : A * nat) (w : A) : A * nat :=
  (add (fst a) w, Datatypes.S (snd a)).

(** [psum add a b]: the distances [a] and [b], one after the other: the sum
    of their weights, and of their numbers of edges. *)
Definition psum {A : Type} (add : A -> A -> A) (a b : A * nat) : A * nat :=
  (add (fst a) (fst b), snd a + snd b).

(** [weights_within vs wt]: each edge that has a weight joins two vertices of
    [vs]. The shortest-path algorithms assume it of a graph's weights. *)
Definition weights_within {V W : Type} (vs : list V) (wt : V -> V -> option W) : Prop :=
  forall u v w, wt u v = Some w -> In u vs /\ In v vs.

(** ** Walks *)

Module Walks (W : LawfulPathWeightSig).

  (** [x < y]. *)
  Definition ltb (x y : W.t) : bool := negb (W.leb y x).

  (** *** The order *)

  Lemma leb_refl x : W.leb x x = true.
  Proof. destruct (W.leb_total x x); assumption. Qed.

  Lemma leb_false x y : W.leb x y = false -> W.leb y x = true.
  Proof. intro H. destruct (W.leb_total x y) as [E | E]; [congruence | exact E]. Qed.

  Lemma add_comm_leb x y z : W.leb x y = true -> W.leb (W.add z x) (W.add z y) = true.
  Proof. intro H. rewrite (W.add_comm z x), (W.add_comm z y). apply W.add_leb_mono, H. Qed.

  (** Sums keep a strict order. *)
  Lemma add_lt x y z : W.leb x y = false -> W.leb (W.add x z) (W.add y z) = false.
  Proof.
    intro H. destruct (W.leb (W.add x z) (W.add y z)) eqn:E; [| reflexivity].
    apply W.add_leb_cancel in E. congruence.
  Qed.

  (** Adding [w] of at least [zero] gives as much or more. *)
  Lemma le_add_nonneg x w : W.leb W.zero w = true -> W.leb x (W.add x w) = true.
  Proof.
    intro H. rewrite <- (W.add_0_r x) at 1. apply add_comm_leb, H.
  Qed.

  (** Adding less than [zero] gives strictly less. *)
  Lemma add_neg_lt x w : W.leb W.zero w = false -> W.leb x (W.add x w) = false.
  Proof.
    intro H. rewrite <- (W.add_0_r x) at 1. rewrite (W.add_comm x W.zero), (W.add_comm x w).
    apply add_lt, H.
  Qed.

  (** *** The lexicographic order *)

  #[local] Notation lle := (lexleb W.leb).

  #[local] Notation dadd a w := (dplus W.add a w).

  Lemma lle_refl a : lle a a = true.
  Proof. unfold lexleb. rewrite leb_refl. apply Nat.leb_refl. Qed.

  Lemma lle_total a b : lle a b = true \/ lle b a = true.
  Proof.
    unfold lexleb. destruct (W.leb (fst a) (fst b)) eqn:E1, (W.leb (fst b) (fst a)) eqn:E2; auto.
    - rewrite !Nat.leb_le. lia.
    - destruct (W.leb_total (fst a) (fst b)); congruence.
  Qed.

  Lemma lle_trans a b c : lle a b = true -> lle b c = true -> lle a c = true.
  Proof.
    unfold lexleb.
    destruct (W.leb (fst a) (fst b)) eqn:Eab, (W.leb (fst b) (fst a)) eqn:Eba; try discriminate;
    destruct (W.leb (fst b) (fst c)) eqn:Ebc, (W.leb (fst c) (fst b)) eqn:Ecb; try discriminate;
    intros H1 H2;
    rewrite (W.leb_trans _ _ _ Eab Ebc);
    try (rewrite (W.leb_trans _ _ _ Ecb Eba); rewrite Nat.leb_le in *; lia);
    destruct (W.leb (fst c) (fst a)) eqn:Eca; auto.
    - assert (W.leb (fst c) (fst b) = true) by exact (W.leb_trans _ _ _ Eca Eab). congruence.
    - assert (W.leb (fst b) (fst a) = true) by exact (W.leb_trans _ _ _ Ebc Eca). congruence.
    - assert (W.leb (fst b) (fst a) = true) by exact (W.leb_trans _ _ _ Ebc Eca). congruence.
  Qed.

  Lemma lle_antisym a b : lle a b = true -> lle b a = true -> a = b.
  Proof.
    destruct a as [x i], b as [y j]. unfold lexleb. cbn.
    destruct (W.leb x y) eqn:E1, (W.leb y x) eqn:E2; try discriminate.
    rewrite !Nat.leb_le. intros. rewrite (W.leb_antisym _ _ E1 E2). f_equal. lia.
  Qed.

  (** [a] is not before or with [b]: [b] is strictly before [a]. *)
  Lemma lle_false a b : lle a b = false -> lle b a = true.
  Proof. intro H. destruct (lle_total a b) as [E | E]; [congruence | exact E]. Qed.

  (** The weights come in the same order. *)
  Lemma lle_fst a b : lle a b = true -> W.leb (fst a) (fst b) = true.
  Proof. unfold lexleb. destruct (W.leb (fst a) (fst b)); [reflexivity | discriminate]. Qed.

  (** A strictly smaller weight comes strictly before. *)
  Lemma lle_lt a b : W.leb (fst b) (fst a) = false -> lle a b = true.
  Proof.
    unfold lexleb. intro H. rewrite H. rewrite (leb_false _ _ H). reflexivity.
  Qed.

  Lemma lle_of_le a b : W.leb (fst a) (fst b) = true -> W.leb (fst b) (fst a) = true ->
    snd a <= snd b -> lle a b = true.
  Proof. intros H1 H2 H3. unfold lexleb. rewrite H1, H2. apply Nat.leb_le, H3. Qed.

  (** One edge further keeps the order. *)
  Lemma lle_dadd a b w : lle a b = true -> lle (dadd a w) (dadd b w) = true.
  Proof.
    destruct a as [x i], b as [y j]. unfold lexleb, dplus. cbn.
    destruct (W.leb x y) eqn:E1; [| discriminate].
    rewrite (W.add_leb_mono _ _ w E1).
    destruct (W.leb y x) eqn:E2.
    - rewrite (W.add_leb_mono _ _ w E2). rewrite !Nat.leb_le. lia.
    - rewrite (add_lt _ _ w E2). reflexivity.
  Qed.

  (** An edge of weight at least [zero] leads strictly further. *)
  Lemma dadd_after a w : W.leb W.zero w = true -> lle (dadd a w) a = false.
  Proof.
    intro Hw. destruct a as [x i]. unfold lexleb, dplus. cbn.
    pose proof (le_add_nonneg x w Hw) as H.
    rewrite H. destruct (W.leb (W.add x w) x) eqn:E; [| reflexivity].
    change (Init.Nat.leb (Datatypes.S i) i = false). apply Nat.leb_gt. lia.
  Qed.

  Lemma dadd_le a w : W.leb W.zero w = true -> lle a (dadd a w) = true.
  Proof. intro Hw. apply lle_false, dadd_after, Hw. Qed.

  (* two distances, one after the other *)
  #[local] Notation dsum a b := (psum W.add a b).

  Lemma dsum_comm a b : dsum a b = dsum b a.
  Proof. unfold psum. rewrite W.add_comm, Nat.add_comm. reflexivity. Qed.

  (** A sum keeps the order, on each side. *)
  Lemma lle_dsum_l a a' b : lle a a' = true -> lle (dsum a b) (dsum a' b) = true.
  Proof.
    destruct a as [x i], a' as [y j], b as [z k]. unfold lexleb, psum. cbn.
    destruct (W.leb x y) eqn:E1; [| discriminate].
    rewrite (W.add_leb_mono _ _ z E1).
    destruct (W.leb y x) eqn:E2.
    - rewrite (W.add_leb_mono _ _ z E2). rewrite !Nat.leb_le. lia.
    - rewrite (add_lt _ _ z E2). reflexivity.
  Qed.

  Lemma lle_dsum_r a b b' : lle b b' = true -> lle (dsum a b) (dsum a b') = true.
  Proof. intro H. rewrite (dsum_comm a b), (dsum_comm a b'). apply lle_dsum_l, H. Qed.

  Lemma dsum_dadd a y w : dadd (dsum a y) w = dsum a (dadd y w).
  Proof. unfold psum, dplus. cbn. rewrite W.add_assoc. f_equal. lia. Qed.

  Lemma dadd_dsum a w : dadd a w = dsum a (dadd (W.zero, 0) w).
  Proof. unfold psum, dplus. cbn. rewrite W.add_0_l. f_equal. lia. Qed.

  Lemma dsum_0 a : dsum a (W.zero, 0) = a.
  Proof. destruct a. unfold psum. cbn. rewrite W.add_0_r. f_equal. lia. Qed.

  (** *** Walks, for the edges [wt] *)

  Section Walks.
    Context {V : Type} (wt : V -> V -> option W.t).

    Lemma last_cons_d (x y : V) l : last (y :: l) x = last l y.
    Proof.
      revert x y. induction l as [| z l IH]; intros x y; [reflexivity |].
      change (last (z :: l) x = last (z :: l) y). rewrite !IH. reflexivity.
    Qed.

    Lemma last_app_cons (d y : V) l1 l2 : last (l1 ++ y :: l2) d = last l2 y.
    Proof.
      revert d. induction l1 as [| z l1 IH]; intro d; [apply last_cons_d |].
      cbn [app]. rewrite last_cons_d. apply IH.
    Qed.

    (** The cost of the walk from [x] along [l], added to [acc]. *)
    Fixpoint cost_from (x : V) (acc : W.t) (l : list V) : option W.t :=
      match l with
      | [] => Some acc
      | y :: l => match wt x y with
                  | Some w => cost_from y (W.add acc w) l
                  | None   => None
                  end
      end.

    (** The cost of a walk: the sum of the weights of its edges; [None] if it
        is not a walk. *)
    Definition cost (p : list V) : option W.t :=
      match p with
      | [] => None
      | x :: l => cost_from x W.zero l
      end.

    (** [p] is a walk from [s] to [t] that costs [c]. *)
    Definition walk (s t : V) (p : list V) (c : W.t) : Prop :=
      hd_error p = Some s /\ last p s = t /\ cost p = Some c.

    (** [p] is a shortest walk from [s] to [t]: it costs [c], and no walk from
        [s] to [t] costs less. *)
    Definition shortest (s t : V) (p : list V) (c : W.t) : Prop :=
      walk s t p c /\ forall q c', walk s t q c' -> W.leb c c' = true.

    (** Some closed walk costs less than [zero]. *)
    Definition neg_walk : Prop := exists x cy c, walk x x cy c /\ W.leb W.zero c = false.

    (** From [s], a walk reaches a closed walk that costs less than [zero]. *)
    Definition neg_cycle (s : V) : Prop :=
      exists x q c cy c', walk s x q c /\ walk x x cy c' /\ W.leb W.zero c' = false.

    (** **** Costs *)

    Lemma cost_from_acc x acc l :
      cost_from x acc l = option_map (W.add acc) (cost_from x W.zero l).
    Proof.
      revert x acc. induction l as [| y l IH]; intros x acc; cbn.
      - rewrite W.add_0_r. reflexivity.
      - destruct (wt x y) as [w |]; [| reflexivity].
        rewrite IH, (IH y (W.add W.zero w)). destruct (cost_from y W.zero l); cbn; [| reflexivity].
        rewrite W.add_0_l, W.add_assoc. reflexivity.
    Qed.

    Lemma cost_from_app x acc l1 l2 :
      cost_from x acc (l1 ++ l2) =
      match cost_from x acc l1 with
      | Some a => cost_from (last l1 x) a l2
      | None   => None
      end.
    Proof.
      revert x acc. induction l1 as [| y l1 IH]; intros x acc; [reflexivity |].
      change ((y :: l1) ++ l2) with (y :: (l1 ++ l2)). cbn [cost_from].
      destruct (wt x y) as [w |]; [| reflexivity].
      rewrite IH. destruct (cost_from y (W.add acc w) l1); [| reflexivity].
      rewrite last_cons_d. reflexivity.
    Qed.

    (** The cost of [p ++ x :: r] is that of [p ++ [x]], then that of
        [x :: r]. *)
    Lemma cost_split p x r :
      cost (p ++ x :: r) =
      match cost (p ++ [x]), cost (x :: r) with
      | Some c1, Some c2 => Some (W.add c1 c2)
      | _, _ => None
      end.
    Proof.
      destruct p as [| y p].
      - cbn. destruct (cost_from x W.zero r); [rewrite W.add_0_l |]; reflexivity.
      - cbn. change (p ++ x :: r) with (p ++ [x] ++ r). rewrite app_assoc, cost_from_app.
        rewrite last_last.
        destruct (cost_from y W.zero (p ++ [x])) as [c1 |]; [| reflexivity].
        rewrite cost_from_acc. destruct (cost_from x W.zero r); reflexivity.
    Qed.

    Lemma walk_one s : walk s s [s] W.zero.
    Proof. repeat split. Qed.

    Lemma walk_one_inv s t c : walk s t [s] c -> t = s /\ c = W.zero.
    Proof. intros (_ & Ht & Hc). cbn in Ht, Hc. injection Hc as <-. auto. Qed.

    Lemma walk_cons s t p c : walk s t p c -> exists l, p = s :: l.
    Proof. intros (Hh & _). destruct p as [| x l]; [discriminate |]. injection Hh as ->. eauto. Qed.

    (** One more edge, at the end. *)
    Lemma walk_snoc s u v p c w : walk s u p c -> wt u v = Some w -> walk s v (p ++ [v]) (W.add c w).
    Proof.
      intros (Hh & Hl & Hc) Hw. destruct p as [| x l]; [discriminate |]. injection Hh as ->.
      split; [reflexivity |]. split; [rewrite last_last; reflexivity |].
      cbn. rewrite cost_from_app. cbn in Hc. rewrite Hc. rewrite last_cons_d in Hl.
      rewrite Hl. cbn. rewrite Hw. reflexivity.
    Qed.

    (** A walk with one more edge, at the end. *)
    Lemma walk_snoc_inv s v q c : walk s v q c -> 2 <= length q ->
      exists p u c1 w, q = p ++ [v] /\ walk s u p c1 /\ wt u v = Some w /\ c = W.add c1 w.
    Proof.
      intros (Hh & Hl & Hc) Hlen.
      destruct (exists_last (l := q)) as (p & v' & E); [destruct q; [discriminate | congruence] |].
      subst q. rewrite last_last in Hl. subst v'.
      destruct p as [| x l]; [cbn in Hlen; lia |]. cbn in Hh. injection Hh as ->.
      cbn in Hc. rewrite cost_from_app in Hc.
      destruct (cost_from s W.zero l) as [c1 |] eqn:E; [| discriminate].
      cbn in Hc. destruct (wt (last l s) v) as [w |] eqn:Hw; [| discriminate]. injection Hc as <-.
      exists (s :: l), (last l s), c1, w. split; [reflexivity |]. split; [| auto].
      split; [reflexivity |]. split; [apply last_cons_d | exact E].
    Qed.

    (** Two walks, the second from where the first ends. *)
    Lemma walk_app s x t p q c1 c2 : walk s x p c1 -> walk x t q c2 ->
      walk s t (p ++ tl q) (W.add c1 c2) /\ length (p ++ tl q) - 1 = (length p - 1) + (length q - 1).
    Proof.
      intros Hp Hq. destruct (walk_cons x t q c2 Hq) as (r & ->).
      destruct Hp as (Hh & Hl & Hc). destruct Hq as (_ & Hl2 & Hc2).
      destruct (exists_last (l := p)) as (p0 & x' & E); [destruct p; [discriminate | congruence] |].
      subst p. rewrite last_last in Hl. subst x'. cbn [tl]. rewrite <- app_assoc. cbn [app].
      rewrite !length_app. cbn [length]. split; [| lia].
      split; [destruct p0; exact Hh |]. split.
      - rewrite last_app_cons. rewrite last_cons_d in Hl2. exact Hl2.
      - rewrite cost_split, Hc, Hc2. reflexivity.
    Qed.

    (** A walk through [x], as two walks. *)
    Lemma walk_split i j l1 x l2 c : walk i j (i :: l1 ++ x :: l2) c ->
      exists c1 c2, walk i x (i :: l1 ++ [x]) c1 /\ walk x j (x :: l2) c2 /\ c = W.add c1 c2.
    Proof.
      intros (_ & Hl & Hc). change (i :: l1 ++ x :: l2) with ((i :: l1) ++ x :: l2) in Hl, Hc.
      rewrite cost_split in Hc.
      destruct (cost ((i :: l1) ++ [x])) as [c1 |] eqn:E1; [| discriminate].
      destruct (cost (x :: l2)) as [c2 |] eqn:E2; [| discriminate]. injection Hc as <-.
      exists c1, c2. split; [| split; [| reflexivity]].
      - split; [reflexivity |]. split; [exact (last_last (i :: l1) x i) | exact E1].
      - split; [reflexivity |]. split; [| exact E2].
        rewrite last_app_cons in Hl. rewrite last_cons_d. exact Hl.
    Qed.

    (** A walk with an edge: its first vertex, the ones in between, and
        its last. *)
    Lemma walk_inner s t p c : walk s t p c -> 2 <= length p -> exists l, p = s :: l ++ [t].
    Proof.
      intros Hw Hlen. destruct (walk_cons s t p c Hw) as (l0 & ->).
      destruct (exists_last (l := l0)) as (l & z & E); [destruct l0; [cbn in Hlen; lia | congruence] |].
      subst l0. exists l. destruct Hw as (_ & Hl & _). rewrite app_comm_cons, last_last in Hl. subst z.
      reflexivity.
    Qed.

    (** Every vertex of a walk with an edge is an end of an edge. *)
    Lemma walk_edges s t p c x : walk s t p c -> 2 <= length p -> In x p ->
      exists y w, wt x y = Some w \/ wt y x = Some w.
    Proof.
      intros (Hh & _ & Hc) Hlen. destruct p as [| a l]; [discriminate |]. clear Hh.
      cbn in Hc. revert a c Hc Hlen. generalize W.zero as acc0.
      induction l as [| b l IH]; intros acc0 a c Hc Hlen Hx; [cbn in Hlen; lia |].
      cbn in Hc. destruct (wt a b) as [w |] eqn:Hw; [| discriminate].
      destruct Hx as [<- | Hx]; [eauto |]. destruct Hx as [<- | Hx]; [eauto |].
      destruct l as [| b' l]; [destruct Hx |].
      apply (IH (W.add acc0 w) b c Hc); [cbn; lia | right; exact Hx].
    Qed.

    (** **** In the spec's words *)

    (** Over a graph [g] whose edges are those that have a weight, a walk from
        [s] reaches [t] exactly when [t] is [reachable] from [s]
        (spec/GraphPath.v). Only an edge has a weight, so a walk is always
        one of [g] ([walk_to_reachable]); every edge has one, for the
        converse ([reachable_to_walk]). *)
    Section Spec.
      Context {G : Type} `{GraphOps V G} (g : G).

      Lemma walk_to_reachable s t p c : (forall u v w, wt u v = Some w -> edge g u v) ->
        walk s t p c -> reachable g [s] t.
      Proof.
        intros He (Hh & Hl & Hc). destruct p as [| x l]; [discriminate |]. injection Hh as Ex. subst x.
        cbn in Hc. subst t.
        assert (K : forall q x acc, reachable g [s] x -> cost_from x acc q <> None -> reachable g [s] (last q x)).
        { induction q as [| y q IH]; intros x acc Hx Hn; [exact Hx |].
          cbn in Hn. destruct (wt x y) as [w |] eqn:Hw; [| exfalso; exact (Hn eq_refl)].
          rewrite last_cons_d. exact (IH y _ (reach_edge _ _ _ _ Hx (He _ _ _ Hw)) Hn). }
        rewrite last_cons_d. apply (K l s W.zero); [apply reach_start; left; reflexivity | rewrite Hc; discriminate].
      Qed.

      Lemma reachable_to_walk s t : (forall u v, edge g u v -> exists w, wt u v = Some w) ->
        reachable g [s] t -> exists p c, walk s t p c.
      Proof.
        intros Hw Hr. induction Hr as [x [E | []] | u x _ (p & c & IH) He].
        - subst x. exists [s], W.zero. apply walk_one.
        - destruct (Hw u x He) as [w E]. exists (p ++ [x]), (W.add c w). exact (walk_snoc _ _ _ _ _ _ IH E).
      Qed.
    End Spec.

    (** **** Potentials *)

    (** If [d] gives every vertex that an edge leaves a weight, and no edge
        [u -> v] has [d u + wt u v] less than [d v], then [d] at the end of a
        walk is at most [d] at its start plus its cost. *)
    Section Potential.
      Variable d : V -> option W.t.
      Hypothesis Hfeas : forall u v w x, wt u v = Some w -> d u = Some x ->
        exists y, d v = Some y /\ W.leb y (W.add x w) = true.

      Lemma potential_from x l acc c y : d x = Some y -> W.leb y acc = true ->
        cost_from x acc l = Some c -> exists z, d (last l x) = Some z /\ W.leb z c = true.
      Proof.
        revert x acc y. induction l as [| v l IH]; intros x acc y Hd Hy Hc.
        - cbn in Hc |- *. injection Hc as <-. eauto.
        - cbn in Hc. destruct (wt x v) as [w |] eqn:Hw; [| discriminate].
          destruct (Hfeas x v w y Hw Hd) as (y' & Hd' & Hle).
          destruct (IH v (W.add acc w) y' Hd') as (z & Hz & Hzc);
            [apply (W.leb_trans _ _ _ Hle), W.add_leb_mono, Hy | exact Hc |].
          exists z. split; [| exact Hzc]. rewrite last_cons_d. exact Hz.
      Qed.

      (** So if [d s] is at most [zero], [d t] is at most the cost of every
          walk from [s] to [t]. *)
      Theorem potential s t p c y : d s = Some y -> W.leb y W.zero = true -> walk s t p c ->
        exists z, d t = Some z /\ W.leb z c = true.
      Proof.
        intros Hd Hy (Hh & Hl & Hc). destruct p as [| x l]; [discriminate |]. injection Hh as ->.
        cbn in Hc. rewrite last_cons_d in Hl. rewrite <- Hl. exact (potential_from s l W.zero c y Hd Hy Hc).
      Qed.
    End Potential.

    (** **** Short walks *)

    Section Short.
      Variable vs : list V.
      (** The ends of every edge are vertices. *)
      Hypothesis Hwv : weights_within vs wt.

      Lemma walk_in s t p c x : walk s t p c -> 2 <= length p -> In x p -> In x vs.
      Proof.
        intros Hw Hlen Hx. destruct (walk_edges s t p c x Hw Hlen Hx) as (y & w & [H | H]);
          [exact (proj1 (Hwv _ _ _ H)) | exact (proj2 (Hwv _ _ _ H))].
      Qed.

      (* a list with a repeat *)
      Lemma not_nodup_split {A : Type} (dec : forall x y : A, {x = y} + {x <> y}) (l : list A) :
        ~ NoDup l -> exists a x b e, l = a ++ x :: b ++ x :: e.
      Proof.
        induction l as [| y l IH]; intro Hn; [exfalso; apply Hn; constructor |].
        destruct (in_dec dec y l) as [Hin | Hin].
        - apply in_split in Hin as (b & e & ->). exists [], y, b, e. reflexivity.
        - destruct IH as (a & x & b & e & ->).
          + intro Hd. apply Hn. constructor; assumption.
          + exists (y :: a), x, b, e. reflexivity.
      Qed.

      (** The weight and the number of edges of a walk. *)
      #[local] Notation size p c := (c, length p - 1).

      (** Every walk from [s] can be cut down, costing no more, and with no
          more edges if it costs as much, to one with fewer edges than there
          are vertices; or else a closed walk of negative cost can be reached
          from [s]. *)
      Theorem short_walk (dec : forall x y : V, {x = y} + {x <> y}) s t p c :
        walk s t p c ->
        neg_cycle s \/
        exists p' c', walk s t p' c' /\ NoDup p' /\ length p' - 1 <= length vs - 1 /\
                      lexleb W.leb (size p' c') (size p c) = true.
      Proof.
        revert c. induction p as [p IH] using (well_founded_induction (Wf_nat.well_founded_ltof _ (@length V))).
        intros c Hw. destruct (NoDup_dec dec p) as [Hd | Hd].
        - right. exists p, c. split; [exact Hw |]. split; [exact Hd |]. split; [| apply lle_refl].
          destruct (Nat.le_gt_cases 2 (length p)) as [H2 | H2]; [| lia].
          enough (length p <= length vs) by lia.
          apply NoDup_incl_length; [exact Hd |]. intros x Hx. exact (walk_in s t p c x Hw H2 Hx).
        - destruct (not_nodup_split dec p Hd) as (a & x & b & e & ->).
          destruct Hw as (Hh & Hl & Hc).
          (* the walk without the cycle [x :: b ++ [x]] *)
          rewrite cost_split in Hc.
          destruct (cost (a ++ [x])) as [c1 |] eqn:E1; [| discriminate].
          destruct (cost (x :: b ++ x :: e)) as [c23 |] eqn:E23; [| discriminate].
          change (x :: b ++ x :: e) with ((x :: b) ++ x :: e) in E23.
          rewrite cost_split in E23. cbn [app] in E23.
          destruct (cost (x :: b ++ [x])) as [c2 |] eqn:E2; [| discriminate].
          destruct (cost (x :: e)) as [c3 |] eqn:E3; [| discriminate].
          injection Hc as <-. injection E23 as <-. rewrite W.add_assoc.
          assert (Hh' : hd_error (a ++ x :: e) = Some s).
          { destruct a; [exact Hh | exact Hh]. }
          assert (Hl' : last (a ++ x :: e) s = t).
          { rewrite <- Hl, !last_app_cons. reflexivity. }
          assert (Hc' : cost (a ++ x :: e) = Some (W.add c1 c3)) by (rewrite cost_split, E1, E3; reflexivity).
          (* the cycle costs at least zero, or it is the closed walk *)
          destruct (W.leb W.zero c2) eqn:Hcy.
          2: { left. exists x, (a ++ [x]), c1, (x :: b ++ [x]), c2. split; [| split; [| exact Hcy]].
               - split; [destruct a; [exact Hh | exact Hh] |]. split; [apply last_last | exact E1].
               - split; [reflexivity |]. split; [rewrite app_comm_cons; apply last_last | exact E2]. }
          destruct (IH (a ++ x :: e)) with (c := W.add c1 c3) as [Hn | (p' & c' & Hw' & Hnd & Hlen & Hle)].
          { unfold ltof. rewrite !length_app. cbn. rewrite length_app. cbn. lia. }
          { split; [exact Hh' |]. split; [exact Hl' | exact Hc']. }
          { left. exact Hn. }
          right. exists p', c'. split; [exact Hw' |]. split; [exact Hnd |]. split; [exact Hlen |].
          apply (lle_trans _ _ _ Hle).
          assert (Hle2 : W.leb (W.add c1 c3) (W.add (W.add c1 c2) c3) = true).
          { apply W.add_leb_mono. rewrite <- (W.add_0_r c1) at 1. apply add_comm_leb, Hcy. }
          destruct (W.leb (W.add (W.add c1 c2) c3) (W.add c1 c3)) eqn:E.
          + apply lle_of_le; cbn; [exact Hle2 | exact E |]. rewrite !length_app. cbn. rewrite length_app. cbn. lia.
          + apply lle_lt. exact E.
      Qed.

      (** A closed walk of negative cost has one in it that repeats no
          vertex but its first, at its end. *)
      Theorem neg_simple (dec : forall x y : V, {x = y} + {x <> y}) x cy c :
        walk x x cy c -> W.leb W.zero c = false ->
        exists y cy' c', walk y y cy' c' /\ NoDup (tl cy') /\ W.leb W.zero c' = false.
      Proof.
        revert x c. induction cy as [cy IH] using (well_founded_induction (Wf_nat.well_founded_ltof _ (@length V))).
        intros x c Hw Hn. destruct (walk_cons x x cy c Hw) as (l & ->).
        destruct (NoDup_dec dec l) as [Hd | Hd]; [exists x, (x :: l), c; auto |].
        destruct (not_nodup_split dec l Hd) as (a & z & b & e & ->).
        destruct Hw as (Hh & Hl & Hc).
        change (x :: a ++ z :: b ++ z :: e) with ((x :: a) ++ z :: (b ++ z :: e)) in Hl, Hc.
        rewrite cost_split in Hc.
        destruct (cost ((x :: a) ++ [z])) as [c1 |] eqn:E1; [| discriminate].
        destruct (cost (z :: b ++ z :: e)) as [c23 |] eqn:E23; [| discriminate].
        change (z :: b ++ z :: e) with ((z :: b) ++ z :: e) in E23.
        rewrite cost_split in E23. cbn [app] in E23.
        destruct (cost (z :: b ++ [z])) as [c2 |] eqn:E2; [| discriminate].
        destruct (cost (z :: e)) as [c3 |] eqn:E3; [| discriminate].
        injection Hc as <-. injection E23 as <-.
        rewrite last_app_cons in Hl. rewrite last_app_cons in Hl.
        destruct (W.leb W.zero c2) eqn:Hcy.
        - (* the rest costs less than zero *)
          apply (IH ((x :: a) ++ z :: e)) with (x := x) (c := W.add c1 c3).
          + unfold ltof. cbn. rewrite !length_app. cbn. rewrite length_app. cbn. lia.
          + split; [reflexivity |]. split; [rewrite last_app_cons; exact Hl |].
            rewrite cost_split, E1, E3. reflexivity.
          + destruct (W.leb W.zero (W.add c1 c3)) eqn:E; [| reflexivity].
            rewrite <- Hn. symmetry. apply (W.leb_trans _ _ _ E).
            replace (W.add c1 (W.add c2 c3)) with (W.add (W.add c1 c3) c2)
              by (rewrite <- !W.add_assoc, (W.add_comm c3 c2); reflexivity).
            apply le_add_nonneg, Hcy.
        - (* the cycle in it costs less than zero *)
          apply (IH (z :: b ++ [z])) with (x := z) (c := c2); [| | exact Hcy].
          + unfold ltof. cbn. rewrite !length_app. cbn. rewrite length_app. cbn. lia.
          + split; [reflexivity |]. split; [rewrite app_comm_cons; apply last_last | exact E2].
      Qed.
    End Short.
  End Walks.
End Walks.
