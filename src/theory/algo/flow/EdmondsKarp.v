(** * Edmonds-Karp needs at most [V * (2E + 1)] augmenting paths

    Augmenting along a shortest path of the residual graph, as Edmonds-Karp
    does, never makes the sink closer to the source; and while its distance
    stays the same, the arcs that lie on a shortest path from the source to
    the sink only go away, at least one each time: the one that the path
    saturates. The distance is less than [V], and there are at most [2E]
    such arcs, so there are fewer than [V * (2E + 1)] augmenting paths.

    - [Shorter]: the walks of a graph [R'] whose arcs are those of [R] and
      arcs that go back in [R] ([back_arc]), such as the reverses of the
      arcs of a shortest path of [R] from [s] ([layered_back]):
      [dist_grows], [s] is no closer to [t] in [R'] than in [R];
      [short_kept], an arc on a shortest walk of [R'] from [s] to [t] is on
      one of [R], when the distance is the same. Dinitz.v uses them for
      many paths at once.
    - [EdmondsKarpLaws.max_flow_total]: with a traversal such as
      [Layers.visits], that gives shortest paths ([levels_ok], Layers.v),
      and at least [V * (2E + 1)] rounds, [max_flow] (Augmenting.v) never
      gives [Stopped]; [E] is the number of edges, [length (flat_map succs
      vs)]. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Import Johnson.
From Fungi.algo.flow Require Import Augmenting Layers.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** The arc [e] is on a walk of [k] edges from [s] to [t]. *)
Definition on_short {V : Type} (G : V -> list V) (s t : V) (k : nat) (e : V * V) : Prop :=
  exists i j, rwalk G s (fst e) i /\ In (snd e) (G (fst e)) /\ rwalk G (snd e) t j /\ i + S j = k.

(** ** After augmenting along a shortest path *)

(** An arc [x -> y] that goes back: [y] is [i] edges from [s], and [x]
    no fewer than [i + 1]. *)
Definition back_arc {V : Type} (R : V -> list V) (s x y : V) : Prop :=
  exists i, rwalk R s y i /\ forall m, rwalk R s x m -> S i <= m.

Section Back.
  Context {V : Type}.
  Variables (R R' : V -> list V) (s : V) (q : list V).
  (** [q] is a shortest path of [R] from [s]: its [i]th vertex is [i] edges
      from [s]. *)
  Hypothesis Hq : forall q1 x q2, q = q1 ++ x :: q2 -> at_dist R s x (length q1).
  (** An arc of [R'] is one of [R], or the reverse of one of [q]. *)
  Hypothesis HR' : forall x y, In y (R' x) -> In y (R x) \/ exists q1 q2, q = q1 ++ y :: x :: q2.

  Lemma rev_back x y : (exists q1 q2, q = q1 ++ y :: x :: q2) -> back_arc R s x y.
  Proof.
    intros (q1 & q2 & E). exists (length q1). split; [exact (proj1 (Hq q1 y (x :: q2) E)) |].
    intros m Hm.
    assert (E' : q = (q1 ++ [y]) ++ x :: q2) by (rewrite E, <- app_assoc; reflexivity).
    destruct (Hq _ _ _ E') as [_ M]. rewrite length_app in M. cbn in M.
    destruct (Nat.lt_ge_cases m (length q1 + 1)) as [L | L]; [exfalso; exact (M m L Hm) | lia].
  Qed.

  (** So each arc of [R'] is one of [R] or goes back. *)
  Lemma layered_back x y : In y (R' x) -> In y (R x) \/ back_arc R s x y.
  Proof. intro H. destruct (HR' x y H) as [H' | H']; [left; exact H' | right; exact (rev_back x y H')]. Qed.
End Back.

Section Shorter.
  Context {V : Type}.
  Variables (R R' : V -> list V) (s t : V).
  (** An arc of [R'] is one of [R], or one that goes back in [R]: after
      augmenting along shortest paths, the reverses of their arcs. *)
  Hypothesis HR' : forall x y, In y (R' x) -> In y (R x) \/ back_arc R s x y.

  Lemma back_arc_ok x y : back_arc R s x y -> exists i, rwalk R s y i /\ forall m, rwalk R s x m -> S i <= m.
  Proof. exact (fun H => H). Qed.

  (** A walk of [R'] is no shorter than one of [R]. *)
  Lemma shorter : forall x y b, rwalk R' x y b -> forall a, rwalk R s x a -> exists m, m <= a + b /\ rwalk R s y m.
  Proof.
    induction 1 as [x | x z y b Hz _ IH]; intros a Ha.
    - exists a. split; [lia | exact Ha].
    - destruct (HR' x z Hz) as [Hz' | Hback].
      + destruct (IH (S a) (rwalk_snoc R _ _ _ _ Ha Hz')) as (m & Lm & Hm). exists m. split; [lia | exact Hm].
      + destruct (back_arc_ok x z Hback) as (i & Hi & Mi). specialize (Mi a Ha).
        destruct (IH i Hi) as (m & Lm & Hm). exists m. split; [lia | exact Hm].
  Qed.

  (** A walk of [R'] that no walk of [R] beats is one of [R]. *)
  Lemma tight : forall x y b, rwalk R' x y b -> forall a, rwalk R s x a ->
    (forall m, rwalk R s y m -> a + b <= m) -> rwalk R x y b.
  Proof.
    induction 1 as [x | x z y b Hz Hw IH]; intros a Ha Ht; [constructor |].
    destruct (HR' x z Hz) as [Hz' | Hback].
    - apply (rw_cons R x z y b Hz'). apply (IH (S a) (rwalk_snoc R _ _ _ _ Ha Hz')).
      intros m Hm. specialize (Ht m Hm). lia.
    - exfalso. destruct (back_arc_ok x z Hback) as (i & Hi & Mi). specialize (Mi a Ha).
      destruct (shorter z y b Hw i Hi) as (m & Lm & Hm). specialize (Ht m Hm). lia.
  Qed.

  Lemma dist_grows k k' : at_dist R s t k -> rwalk R' s t k' -> k <= k'.
  Proof.
    intros [_ M] H. destruct (shorter s t k' H 0 (rw_nil R s)) as (m & Lm & Hm).
    destruct (Nat.lt_ge_cases m k) as [L | L]; [exfalso; exact (M m L Hm) | lia].
  Qed.

  Lemma short_kept k e : at_dist R s t k -> on_short R' s t k e -> on_short R s t k e.
  Proof.
    intros [Hk M] (i & j & Hi & He & Hj & E). destruct e as [a b]; cbn [fst snd] in *.
    assert (Tb : forall m, rwalk R s b m -> S i <= m).
    { intros m Hm. destruct (shorter b t j Hj m Hm) as (m' & L' & H').
      destruct (Nat.lt_ge_cases m' k) as [L | L]; [exfalso; exact (M m' L H') | lia]. }
    assert (Ta : forall m, rwalk R s a m -> i <= m).
    { intros m Hm. destruct (shorter a t (S j) (rw_cons R' a b t j He Hj) m Hm) as (m' & L' & H').
      destruct (Nat.lt_ge_cases m' k) as [L | L]; [exfalso; exact (M m' L H') | lia]. }
    assert (Hi' : rwalk R s a i).
    { apply (tight s a i Hi 0 (rw_nil R s)). intros m Hm. specialize (Ta m Hm). lia. }
    assert (He' : In b (R a)).
    { apply rwalk_one, (tight a b 1 (rw_cons R' a b b 0 He (rw_nil R' b)) i Hi').
      intros m Hm. specialize (Tb m Hm). lia. }
    assert (Hj' : rwalk R b t j).
    { apply (tight b t j Hj (S i) (rwalk_snoc R _ _ _ _ Hi' He')). intros m Hm.
      destruct (Nat.lt_ge_cases m k) as [L | L]; [exfalso; exact (M m L Hm) | lia]. }
    exists i, j. cbn [fst snd]. split; [exact Hi' |]. split; [exact He' |]. split; [exact Hj' | exact E].
  Qed.
End Shorter.

(** ** The flows *)

Module EdmondsKarpLaws (W : LawfulPathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt).
  Module AL := AugmentingLaws W S M.
  Import AL.

  Local Notation "x <=w y" := (W.leb x y = true) (at level 70, no associativity).

  Definition pair_dec : forall e e' : S.elt * S.elt, {e = e'} + {e <> e'}.
  Proof. decide equality; apply SF.eq_dec. Defined.

  Lemma nodup_remove (l : list (S.elt * S.elt)) x : NoDup l -> NoDup (remove pair_dec x l).
  Proof.
    induction 1 as [| y l Hy _ IH]; cbn; [constructor |].
    destruct (pair_dec x y); [exact IH |]. constructor; [| exact IH].
    intro H. apply in_remove in H as [H _]. exact (Hy H).
  Qed.

  Lemma flat_pairs_length (l : list S.elt) (h : S.elt -> list S.elt) :
    length (flat_map (fun u => map (fun v => (u, v)) (h u)) l) = length (flat_map h l).
  Proof. induction l as [| u l IH]; cbn; [reflexivity |]. rewrite !length_app, length_map, IH. reflexivity. Qed.

  (** *** Paths *)

  Lemma pairs_mid q1 a b q2 : In (a, b) (pairs (q1 ++ a :: b :: q2)).
  Proof.
    induction q1 as [| x q1 IH]; [cbn; left; reflexivity |].
    destruct q1 as [| y q1]; cbn in IH |- *; right; exact IH.
  Qed.

  Lemma pairs_split q a b : In (a, b) (pairs q) -> exists q1 q2, q = q1 ++ a :: b :: q2.
  Proof.
    induction q as [| x q IH]; [intros [] |]. destruct q as [| y q]; [intros [] |].
    intros [E | H].
    - injection E as -> ->. exists [], q. reflexivity.
    - destruct (IH H) as (q1 & q2 & E). exists (x :: q1), q2. rewrite E. reflexivity.
  Qed.

  Lemma pairs_app_r l1 l2 e : In e (pairs l2) -> In e (pairs (l1 ++ l2)).
  Proof.
    induction l1 as [| x l1 IH]; [auto |]. intro H. specialize (IH H). cbn [app pairs].
    revert IH. destruct (l1 ++ l2) as [| y l]; [intros [] | intro IH; right; exact IH].
  Qed.

  Lemma last_mid (l1 l2 : list S.elt) (x d : S.elt) : last (l1 ++ x :: l2) d = last (x :: l2) d.
  Proof.
    induction l1 as [| y l1 IH]; [reflexivity |]. cbn [app]. rewrite <- IH.
    destruct (l1 ++ x :: l2) as [| z l] eqn:E; [destruct l1; discriminate | reflexivity].
  Qed.

  Lemma linked_rwalk G q2 : forall b d, linked G (b :: q2) -> rwalk G b (last (b :: q2) d) (length q2).
  Proof.
    induction q2 as [| y q2 IH]; intros b d H; [constructor |].
    change (last (b :: y :: q2) d) with (last (y :: q2) d).
    apply (rw_cons G b y _ _ (H b y ltac:(left; reflexivity))).
    apply IH. intros a c Hac. apply H. right. exact Hac.
  Qed.

  (** *** Residual capacities *)

  Lemma sub_add_r x n d : W.sub x (W.add n d) = W.sub (W.sub x n) d.
  Proof.
    apply (N.GF.add_cancel _ _ (W.add n d)).
    rewrite W.sub_add, (W.add_comm n d), W.add_assoc, !W.sub_add. reflexivity.
  Qed.

  Lemma pos_le x y : x <=w y -> pos x = true -> pos y = true.
  Proof.
    intros H Hx. apply pos_spec. intro Hy. apply pos_spec in Hx. apply Hx. exact (W.leb_trans _ _ _ H Hy).
  Qed.

  Section EK.
    Variables (vs : list S.elt) (succs : S.elt -> list S.elt) (wt : S.elt -> S.elt -> option W.t).
    Hypotheses
      (Hvs  : NoDup vs)
      (Hsnd : forall u, In u vs -> NoDup (succs u))
      (Hcl  : forall u v, In u vs -> In v (succs u) -> In v vs)
      (Hwt  : forall u v w, wt u v = Some w -> In u vs /\ In v (succs u)).

    Local Notation pm := (transpose vs succs).
    Local Notation nb := (neighbours vs succs pm).
    Local Notation R := (rsuccs wt nb).

    Lemma R_ok f : rgraph_ok vs (R f).
    Proof. exact (rsuccs_ok vs succs wt Hvs Hsnd Hcl f). Qed.

    Lemma push_res_fwd f u v d : u <> v -> residual wt (push f (u, v) d) u v = W.sub (residual wt f u v) d.
    Proof. intro Huv. unfold residual. rewrite <- !sub_sub, push_net by exact Huv. apply sub_add_r. Qed.

    (** Augmenting adds no residual capacity but to the reverses of the
        path's arcs. *)
    Lemma augment_res q : forall f d, NoDup q -> W.zero <=w d -> forall x y, ~ In (y, x) (pairs q) ->
      residual wt (augment f (pairs q) d) x y <=w residual wt f x y.
    Proof.
      induction q as [| a q IH]; intros f d Hnd Hd x y Hyx; [apply N.GF.leb_refl |].
      destruct q as [| b q]; [apply N.GF.leb_refl |].
      inversion Hnd as [| ? ? Ha Hnd']; subst. rewrite augment_cons.
      apply W.leb_trans with (residual wt (push f (a, b) d) x y).
      - apply IH; [exact Hnd' | exact Hd |]. intro H. apply Hyx. right. exact H.
      - destruct (SF.eq_dec x a) as [Exa | Hxa].
        + subst x. destruct (SF.eq_dec y b) as [Eyb | Hyb].
          * subst y. rewrite push_res_fwd by (intro E; apply Ha; left; symmetry; exact E).
            apply N.sub_le. exact Hd.
          * rewrite push_residual; [apply N.GF.leb_refl | intros [_ E]; exact (Hyb E) |].
            intros [E _]. apply Ha. left. symmetry. exact E.
        + destruct (SF.eq_dec x b) as [Exb | Hxb]; [destruct (SF.eq_dec y a) as [Eya | Hya] |].
          * subst. exfalso. apply Hyx. left. reflexivity.
          * rewrite push_residual; [apply N.GF.leb_refl | intros [E _]; exact (Hxa E) | intros [_ E]; exact (Hya E)].
          * rewrite push_residual; [apply N.GF.leb_refl | intros [E _]; exact (Hxa E) | intros [E _]; exact (Hxb E)].
    Qed.

    (** And takes [d] off each of the path's arcs. *)
    Lemma augment_crit q : forall f d a b, NoDup q -> W.zero <=w d -> In (a, b) (pairs q) ->
      residual wt (augment f (pairs q) d) a b <=w W.sub (residual wt f a b) d.
    Proof.
      induction q as [| x q IH]; intros f d a b Hnd Hd Hab; [destruct Hab |].
      destruct q as [| y q]; [destruct Hab |].
      inversion Hnd as [| ? ? Hx Hnd']; subst. rewrite augment_cons.
      destruct Hab as [E | Hab].
      - injection E as Ea Eb. subst a b.
        apply W.leb_trans with (residual wt (push f (x, y) d) x y).
        + apply augment_res; [exact Hnd' | exact Hd |]. intro H. apply pairs_in in H as [_ H]. exact (Hx H).
        + rewrite push_res_fwd by (intro E; apply Hx; left; symmetry; exact E). apply N.GF.leb_refl.
      - apply W.leb_trans with (W.sub (residual wt (push f (x, y) d) a b) d).
        + apply IH; assumption.
        + rewrite push_residual; [apply N.GF.leb_refl | |].
          * intros [Ea Eb]. subst a b. apply pairs_in in Hab as [H _]. exact (Hx H).
          * intros [Ea Eb]. subst a b. apply pairs_in in Hab as [_ H]. exact (Hx H).
    Qed.

    Lemma fold_min_in f es : forall d0,
      fold_left (fun d e => wmin d (residual wt f (fst e) (snd e))) es d0 = d0 \/
      exists e, In e es /\ fold_left (fun d e => wmin d (residual wt f (fst e) (snd e))) es d0 = residual wt f (fst e) (snd e).
    Proof.
      induction es as [| e es IH]; intro d0; cbn [fold_left]; [left; reflexivity |].
      destruct (IH (wmin d0 (residual wt f (fst e) (snd e)))) as [H | (e' & He' & H)].
      - rewrite H. unfold wmin. destruct (W.leb _ _); [left; reflexivity |].
        right. exists e. split; [left; reflexivity | reflexivity].
      - right. exists e'. split; [right; exact He' | exact H].
    Qed.

    Lemma bottleneck_in f es : es <> [] -> exists e, In e es /\ bottleneck wt f es = residual wt f (fst e) (snd e).
    Proof.
      destruct es as [| [u v] es]; [contradiction |]. intros _. cbn [bottleneck].
      destruct (fold_min_in f es (residual wt f u v)) as [H | (e & He & H)].
      - exists (u, v). split; [left; reflexivity | exact H].
      - exists e. split; [right; exact He | exact H].
    Qed.

    (** The arcs of the residual graph after augmenting. *)
    Lemma new_arcs f q d x y : NoDup q -> W.zero <=w d -> In y (R (augment f (pairs q) d) x) ->
      In y (R f x) \/ exists q1 q2, q = q1 ++ y :: x :: q2.
    Proof.
      intros Hnd Hd H. unfold rsuccs in H |- *. apply filter_In in H as [Hn Hp].
      destruct (in_dec pair_dec (y, x) (pairs q)) as [Hin | Hnin].
      - right. exact (pairs_split q y x Hin).
      - left. apply filter_In. split; [exact Hn |]. exact (pos_le _ _ (augment_res q f d Hnd Hd x y Hnin) Hp).
    Qed.

    (** The bottleneck arc is gone. *)
    Lemma crit_gone f q : NoDup q -> pairs q <> [] ->
      (forall a b, In (a, b) (pairs q) -> pos (residual wt f a b) = true) ->
      exists a b, In (a, b) (pairs q) /\ ~ In b (R (augment f (pairs q) (bottleneck wt f (pairs q))) a).
    Proof.
      intros Hnd Hne Hpos. destruct (bottleneck_in f (pairs q) Hne) as ([a b] & Hab & Eb). cbn [fst snd] in Eb.
      exists a, b. split; [exact Hab |]. intro Hin. unfold rsuccs in Hin. apply filter_In in Hin as [_ Hp].
      assert (Hd : W.zero <=w bottleneck wt f (pairs q)).
      { apply pos_nonneg, bottleneck_pos; [exact Hne |]. intros [x y] He. exact (Hpos x y He). }
      pose proof (augment_crit q f _ a b Hnd Hd Hab) as Hle. rewrite <- Eb, N.GF.sub_self in Hle.
      apply pos_spec in Hp. exact (Hp Hle).
    Qed.

    (** *** The arcs that can be on a shortest path *)

    Definition cands : list (S.elt * S.elt) := flat_map (fun u => map (fun v => (u, v)) (list_at nb u)) vs.

    Lemma cands_nodup : NoDup cands.
    Proof.
      unfold cands.
      assert (G : forall l, NoDup l -> incl l vs -> NoDup (flat_map (fun u => map (fun v => (u, v)) (list_at nb u)) l)).
      { induction l as [| u l IH]; intros Hl Hinc; cbn; [constructor |].
        apply NoDup_cons_iff in Hl as [Hu Hl]. apply NoDup_app.
        - assert (Hn : NoDup (list_at nb u)) by (apply (nb_nodup vs succs Hvs Hsnd u), Hinc; left; reflexivity).
          clear -Hn. induction Hn as [| v L Hv _ IHn]; cbn; constructor; [| exact IHn].
          intro H. apply in_map_iff in H as (w & E & Hw). injection E as Ew. subst w. exact (Hv Hw).
        - apply IH; [exact Hl |]. intros x Hx. apply Hinc. right. exact Hx.
        - intros [a b] H1 H2. apply in_map_iff in H1 as (w & E & _). injection E as Ea Eb. subst a b.
          apply in_flat_map in H2 as (u' & Hu' & H2). apply in_map_iff in H2 as (w' & E' & _).
          injection E' as Eu _. subst u'. exact (Hu Hu'). }
      apply G; [exact Hvs | apply incl_refl].
    Qed.

    Lemma cands_length : length cands <= 2 * length (flat_map succs vs).
    Proof.
      set (E := flat_map (fun u => map (fun v => (u, v)) (succs u)) vs).
      assert (L : length E = length (flat_map succs vs)) by apply flat_pairs_length.
      assert (Hinc : incl cands (E ++ map (fun e => (snd e, fst e)) E)).
      { intros [a b] H. unfold cands in H. apply in_flat_map in H as (u & Hu & H).
        apply in_map_iff in H as (v & Ev & Hv). injection Ev as Ea Eb. subst a b.
        apply (nb_in vs succs u v Hu) in Hv as [Hv | [Hv Hu']]; apply in_or_app.
        - left. apply in_flat_map. exists u. split; [exact Hu | apply in_map; exact Hv].
        - right. apply in_map_iff. exists (v, u). split; [reflexivity |].
          apply in_flat_map. exists v. split; [exact Hv | apply in_map; exact Hu']. }
      pose proof (NoDup_incl_length cands_nodup Hinc) as H. rewrite length_app, length_map in H. lia.
    Qed.

    Local Notation na := (length cands).

    (** *** The rounds *)

    Section Rounds.
    Variable visits : list S.elt -> (S.elt -> list S.elt) -> S.elt -> S.elt -> list item.
    Hypotheses (Hvisits : visits_ok visits) (Hlevels : levels_ok visits).
    Variables (s t : S.elt).
    Hypotheses (Hs : In s vs) (Hst : s <> t).

    Local Notation feasible f := (N.feasible vs (cap wt) s t (fget f)).

    (** The [i]th vertex of [q] is [i] edges from [s]. *)
    Definition layered (G : S.elt -> list S.elt) (q : list S.elt) : Prop :=
      forall q1 x q2, q = q1 ++ x :: q2 -> at_dist G s x (length q1).

    Lemma short_cands f k e : on_short (R f) s t k e -> In e cands.
    Proof.
      destruct e as [a b]. intros (i & j & Hi & Hb & _). cbn [fst snd] in *.
      pose proof (rwalk_in (R f) vs (R_ok f) s a i Hs Hi) as Ha.
      unfold rsuccs in Hb. apply filter_In in Hb as [Hb _].
      unfold cands. apply in_flat_map. exists a. split; [exact Ha | apply in_map; exact Hb].
    Qed.

    Lemma trail_layered (G : S.elt -> list S.elt) (vis : list item) :
      NoDup (map snd vis) ->
      (forall l1 p v l2, vis = l1 ++ (p, v) :: l2 ->
         match p with None => v = s | Some u => In u (map snd l1) /\ In v (G u) end) ->
      (forall p v, In (p, v) vis ->
         match p with None => v = s | Some u => exists j, at_dist G s u j /\ at_dist G s v (Datatypes.S j) end) ->
      In t (map snd vis) ->
      linked G (trail (rev vis) t [t]) /\ layered G (trail (rev vis) t [t]).
    Proof.
      intros Hnd Hpar Hlev Ht.
      set (rv := fun u => map snd (filter (fun it => match fst it with Some u' => same u' u | None => false end) vis)).
      assert (Hpar' : forall l1 p v l2, vis = l1 ++ (p, v) :: l2 ->
                match p with None => v = s | Some u => In u (map snd l1) /\ In v (rv u) end).
      { intros l1 p v l2 E. pose proof (Hpar l1 p v l2 E) as H. destruct p as [u |]; [| exact H].
        split; [exact (proj1 H) |]. apply in_map_iff. exists (Some u, v). split; [reflexivity |].
        apply filter_In. split; [rewrite E; apply in_or_app; right; left; reflexivity | cbn; apply same_refl]. }
      destruct (trail_spec vis rv s Hnd Hpar' t Ht) as (G1 & _ & _ & G4).
      assert (Hedge : forall a b, In (a, b) (pairs (trail (rev vis) t [t])) -> In (Some a, b) vis).
      { intros a b Hab. apply G4 in Hab. apply in_map_iff in Hab as ([[u' |] b'] & Eb & Hin);
          apply filter_In in Hin as [Hin Hu]; cbn in Eb, Hu; [| discriminate].
        apply same_spec in Hu. subst. exact Hin. }
      split.
      - intros a b Hab. apply Hedge in Hab. apply in_split in Hab as (l1 & l2 & E).
        exact (proj2 (Hpar l1 (Some a) b l2 E)).
      - intros q1. induction q1 as [| y q1 IH] using rev_ind; intros x q2 E.
        + rewrite E in G1. cbn in G1. subst x. apply at_dist_zero.
        + assert (Hy : at_dist G s y (length q1)) by (apply (IH y (x :: q2)); rewrite E, <- app_assoc; reflexivity).
          assert (Hyx : In (Some y, x) vis) by (apply Hedge; rewrite E, <- app_assoc; apply pairs_mid).
          destruct (Hlev (Some y) x Hyx) as (j & Hj & Hjx).
          rewrite (at_dist_unique _ _ _ _ _ Hj Hy) in Hjx.
          replace (length (q1 ++ [y])) with (Datatypes.S (length q1)) by (rewrite length_app; cbn; lia).
          exact Hjx.
    Qed.

    Lemma search_layered f q : search visits vs wt nb f s t = Path q ->
      hd t q = s /\ last q t = t /\ NoDup q /\ linked (R f) q /\ layered (R f) q.
    Proof.
      intro Hq. destruct (search_path vs succs wt Hvs Hsnd Hcl visits Hvisits s t Hs f q Hq) as (H1 & H2 & H3 & _).
      split; [exact H1 |]. split; [exact H2 |]. split; [exact H3 |].
      unfold search in Hq. destruct (existsb _ _) eqn:E; [| discriminate]. injection Hq as <-.
      destruct (Hvisits vs (R f) s t Hvs (R_ok f) Hs) as (Hnd & Hpar & _).
      apply existsb_exists in E as ([p x] & Hx & Ex). cbn in Ex. apply same_spec in Ex. subst x.
      apply trail_layered.
      - exact Hnd.
      - exact Hpar.
      - intros p' v Hin. exact (Hlevels vs (R f) s t Hvs (R_ok f) Hs p' v Hin).
      - apply in_map_iff. exists (p, t). split; [reflexivity | exact Hx].
    Qed.

    Lemma path_facts f q : search visits vs wt nb f s t = Path q ->
      at_dist (R f) s t (length q - 1) /\
      (forall a b, In (a, b) (pairs q) -> on_short (R f) s t (length q - 1) (a, b)) /\
      layered (R f) q /\ NoDup q /\ pairs q <> [] /\
      (forall a b, In (a, b) (pairs q) -> pos (residual wt f a b) = true).
    Proof.
      intro Hq. destruct (search_layered f q Hq) as (H1 & H2 & H3 & H4 & H5).
      destruct (search_path vs succs wt Hvs Hsnd Hcl visits Hvisits s t Hs f q Hq) as (_ & _ & _ & _ & H6).
      assert (Hne : q <> []) by (intros ->; cbn in H1; congruence).
      assert (Eq : q = removelast q ++ [t]) by (rewrite <- H2 at 1; apply app_removelast_last; exact Hne).
      assert (Hlen : length q = length (removelast q) + 1) by (rewrite Eq at 1; rewrite length_app; reflexivity).
      split; [| split; [| split; [exact H5 | split; [exact H3 | split; [| exact H6]]]]].
      - replace (length q - 1) with (length (removelast q)) by lia. exact (H5 _ _ _ Eq).
      - intros a b Hab. destruct (pairs_split q a b Hab) as (q1 & q2 & E).
        exists (length q1), (length q2). cbn [fst snd]. split; [exact (proj1 (H5 q1 a (b :: q2) E)) |].
        split; [exact (H4 a b Hab) |]. split.
        + assert (L : last (b :: q2) t = t) by (pose proof H2 as L; rewrite E, last_mid in L; exact L).
          rewrite <- L at 1. apply linked_rwalk. intros x y Hxy. apply H4. rewrite E. apply pairs_app_r. right. exact Hxy.
        + rewrite E, length_app. cbn. lia.
      - destruct q as [| a [| b q']]; [contradiction | | discriminate]. cbn in H1, H2. congruence.
    Qed.

    (** At most [n - 1] more rounds: [length vs - k] counts how much
        farther [t] can get from [s], [l] the arcs left on a shortest
        path. *)
    Definition budget (f : flow) (n : nat) : Prop :=
      0 < n /\ forall q, search visits vs wt nb f s t = Path q ->
        exists k l, at_dist (R f) s t k /\ NoDup l /\ (forall e, on_short (R f) s t k e -> In e l) /\
          (length vs - k) * Datatypes.S na + length l < n.

    Lemma round_budget f q n : search visits vs wt nb f s t = Path q -> budget f (Datatypes.S n) ->
      budget (augment f (pairs q) (bottleneck wt f (pairs q))) n.
    Proof.
      intros Hq [_ Hb]. destruct (Hb q Hq) as (k & l & Hk & Hl & Hcov & Hlt).
      destruct (path_facts f q Hq) as (Ht & Hshort & Hlay & Hnd & Hne & Hpos).
      pose proof (at_dist_unique _ _ _ _ _ Hk Ht) as Ek.
      destruct (crit_gone f q Hnd Hne Hpos) as (a & b & Hab & Hgone).
      assert (Hd : W.zero <=w bottleneck wt f (pairs q)).
      { apply pos_nonneg, bottleneck_pos; [exact Hne |]. intros [x y] He. exact (Hpos x y He). }
      assert (HR' : forall x y, In y (R (augment f (pairs q) (bottleneck wt f (pairs q))) x) ->
                      In y (R f x) \/ back_arc (R f) s x y).
      { intros x y H. exact (layered_back (R f) _ s q Hlay (fun x y H => new_arcs f q _ x y Hnd Hd H) x y H). }
      pose proof (at_dist_lt (R f) vs (R_ok f) s t k Hs Hk) as Lk.
      split.
      - assert (1 * Datatypes.S na <= (length vs - k) * Datatypes.S na) by (apply Nat.mul_le_mono_r; lia). lia.
      - intros q' Hq'. destruct (path_facts _ q' Hq') as (Ht' & _).
        revert Ht'. generalize (length q' - 1). intros k' Ht'.
        pose proof (at_dist_lt _ vs (R_ok _) s t k' Hs Ht') as Lk'.
        assert (Le : k <= k') by exact (dist_grows (R f) _ s t HR' k k' Hk (proj1 Ht')).
        destruct (Nat.eq_dec k k') as [Eq | Ne].
        + subst k'. exists k, (remove pair_dec (a, b) l). split; [exact Ht' |].
          split; [apply nodup_remove; exact Hl |]. split.
          * intros e He. apply in_in_remove.
            -- intros ->. destruct He as (i & j & _ & Hb' & _). exact (Hgone Hb').
            -- apply Hcov. exact (short_kept (R f) _ s t HR' k e Hk He).
          * assert (Lr : length (remove pair_dec (a, b) l) < length l).
            { apply remove_length_lt. apply Hcov. rewrite Ek. exact (Hshort a b Hab). }
            lia.
        + exists k', cands. split; [exact Ht' |]. split; [exact cands_nodup |].
          split; [intros e He; exact (short_cands _ k' e He) |].
          assert (M : (length vs - k' + 1) * Datatypes.S na <= (length vs - k) * Datatypes.S na)
            by (apply Nat.mul_le_mono_r; lia).
          rewrite Nat.mul_add_distr_r, Nat.mul_1_l in M. lia.
    Qed.

    Lemma rounds_total n : forall f, feasible f -> budget f n ->
      match rounds visits vs wt nb s t n f with Stopped _ => False | _ => True end.
    Proof.
      induction n as [| n IH]; intros f Hf Hb; [destruct Hb; lia |]. cbn [rounds].
      pose proof (fun q E => round_budget f q n E Hb) as Hnext.
      destruct (search visits vs wt nb f s t) as [q | cut] eqn:E; [| exact I].
      apply IH.
      - exact (proj1 (round_path vs succs wt Hvs Hsnd Hcl visits Hvisits s t Hs Hst f q Hf E)).
      - exact (Hnext q eq_refl).
    Qed.

    Lemma budget_start f : budget f (length vs * Datatypes.S na).
    Proof.
      assert (Lv : 0 < length vs).
      { destruct (in_split _ _ Hs) as (l1 & l2 & E). rewrite E, length_app. cbn. lia. }
      split; [apply Nat.mul_pos_pos; lia |].
      intros q Hq. destruct (path_facts f q Hq) as (Ht & _).
      exists (length q - 1), cands. split; [exact Ht |]. split; [exact cands_nodup |].
      split; [intros e He; exact (short_cands f _ e He) |].
      assert (K : 1 <= length q - 1).
      { destruct (Nat.eq_dec (length q - 1) 0) as [E | E]; [| lia]. rewrite E in Ht.
        exfalso. apply Hst. exact (rwalk_zero _ _ _ (proj1 Ht)). }
      pose proof (at_dist_lt (R f) vs (R_ok f) s t _ Hs Ht) as Lk.
      assert (M : (length vs - (length q - 1) + 1) * Datatypes.S na <= length vs * Datatypes.S na)
        by (apply Nat.mul_le_mono_r; lia).
      rewrite Nat.mul_add_distr_r, Nat.mul_1_l in M. lia.
    Qed.

    Theorem rounds_enough f fuel : feasible f -> length vs * Datatypes.S na <= fuel ->
      match rounds visits vs wt nb s t fuel f with Stopped _ => False | _ => True end.
    Proof.
      intros Hf Hfuel. apply rounds_total; [exact Hf |]. destruct (budget_start f) as [H0 Hb].
      split; [lia |]. intros q Hq. destruct (Hb q Hq) as (k & l & H1 & H2 & H3 & H4).
      exists k, l. split; [exact H1 |]. split; [exact H2 |]. split; [exact H3 | lia].
    Qed.
    End Rounds.

    (** [max_flow], with a traversal that gives shortest paths and at least
        [V * (2E + 1)] rounds, never runs out of them. *)
    Theorem max_flow_total visits s t f fuel : visits_ok visits -> levels_ok visits ->
      length vs * (2 * length (flat_map succs vs) + 1) <= fuel ->
      match max_flow visits vs succs wt s t f fuel with Stopped _ => False | _ => True end.
    Proof.
      intros Hv Hl Hfuel. unfold max_flow.
      destruct (same s t) eqn:Est; cbn [orb]; [exact I |].
      destruct (S.mem s (set_of vs)) eqn:Es; cbn [negb orb]; [| exact I].
      destruct (S.mem t (set_of vs)) eqn:Et; cbn [negb orb]; [| exact I].
      destruct (feasibleb vs succs pm wt s t f) eqn:Ef; cbn [negb]; [| exact I].
      apply set_of_spec in Es. apply same_false in Est. apply (feasibleb_spec vs succs wt Hvs Hsnd Hcl Hwt) in Ef.
      apply (rounds_enough visits Hv Hl s t Es Est f fuel Ef).
      pose proof cands_length.
      assert (M : length vs * Datatypes.S na <= length vs * (2 * length (flat_map succs vs) + 1))
        by (apply Nat.mul_le_mono_l; lia).
      lia.
    Qed.
  End EK.
End EdmondsKarpLaws.
