(** * Bellman-Ford: shortest paths, with negative weights

    Bellman-Ford relaxes every edge, in rounds, until a round changes
    nothing. Then no edge leads anywhere more cheaply, and the distances
    are shortest (Relax.v). A walk with no repeated vertex has fewer edges
    than there are vertices, so if the edges allow no closed walk of
    negative cost, [n - 1] rounds are enough, [n] being the number of
    vertices: if round [n] still changes something, there is such a walk.
    It is found by going back along the predecessors from the last vertex
    changed, [n] times, and then on until the vertex comes back.

    - [BellmanFord] is the code, over the vertices [vs] and, for each
      vertex, its edges [adj u], as the pairs [(v, w)] of an edge [u -> v] of
      weight [w].
    - [BellmanFordLaws] proves it, for any edges [wt] that [adj] lists
      ([bf_ok], [bf_cycle]):
      - if it gives a tree, its [path]s are the shortest walks, to every
        vertex that a walk from [s] reaches, and no closed walk of negative
        cost can be reached from [s];
      - if it gives a list, a closed walk of negative cost can be reached
        from [s], and the list, if it is not empty, is one, from a vertex
        reached. The list is checked before it is given, so that is so by
        construction; that the check never fails, so that the list is never
        empty, is not proved here.

    How it is proved: after [k] rounds, each vertex is at most as far as
    every walk to it with at most [k] edges ([upto_round]), as each round
    relaxes the last edge of such a walk after its other edges ([round_spec]).
    If no closed walk of negative cost can be reached, every walk can be cut
    down to one with fewer than [n] edges that costs no more ([short_walk],
    Walks.v). So after [n - 1] rounds, no edge leads anywhere more cheaply,
    and round [n] changes nothing. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Export Relax.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

Module BellmanFord (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  Include Relax W V M.

  (** The edges [(u, v, w)], from the edges [adj u] of each vertex [u]. *)
  Definition edges (vs : list V.t) (adj : V.t -> list (V.t * W.t)) : list (V.t * V.t * W.t) :=
    flat_map (fun u => map (fun vw => (u, fst vw, snd vw)) (adj u)) vs.

  (** Relax one edge from a vertex reached; the second result is the last
      vertex changed. *)
  Definition step (dc : tree * option V.t) (e : V.t * V.t * W.t) : tree * option V.t :=
    let '(u, v, w) := e in
    match M.find_opt u (fst dc) with
    | Some (du, _) => match relax u du v w (fst dc) with
                      | Some d' => (d', Some v)
                      | None    => dc
                      end
    | None => dc
    end.

  (** A round: every edge, once. [None] if it changed nothing. *)
  Definition round (es : list (V.t * V.t * W.t)) (d : tree) : tree * option V.t :=
    fold_left step es (d, None).

  (** [rounds es k d]: rounds until one changes nothing, the tree then; if
      [k + 1] rounds all change something, the last tree, and the last
      vertex changed. *)
  Fixpoint rounds (es : list (V.t * V.t * W.t)) (k : nat) (d : tree) : tree + (tree * V.t) :=
    match round es d with
    | (d', None)   => inl d'
    | (d', Some x) => match k with
                      | O => inr (d', x)
                      | Datatypes.S k => rounds es k d'
                      end
    end.

  (** [bellman_ford vs adj s]: the shortest-path tree from [s]; or a closed
      walk of negative cost that can be reached from [s], if there is one. *)
  Definition bellman_ford (vs : list V.t) (adj : V.t -> list (V.t * W.t)) (s : V.t) : tree + list V.t :=
    match rounds (edges vs adj) (Init.Nat.pred (length vs)) (init s) with
    | inl d      => inl d
    | inr (d, x) => inr (checked_cycle (length vs) adj d x)
    end.
End BellmanFord.

(** ** What is proved *)

Module BellmanFordLaws (W : LawfulPathWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  Include BellmanFord W V M.
  Include RelaxLaws W V M.
  Import WK.

  #[local] Notation lle := (lexleb W.leb).
  #[local] Notation dadd a w := (dplus W.add a w).

  Section Laws.
    Variable vs : list V.t.
    Variable adj : V.t -> list (V.t * W.t).
    Variable wt : V.t -> V.t -> option W.t.
    Variable s : V.t.
    (** [adj u] lists the edges from [u]. *)
    Hypothesis Hadj : forall u v w, In (v, w) (adj u) <-> wt u v = Some w.
    (** The ends of an edge are vertices. *)
    Hypothesis Hwv : forall u v w, wt u v = Some w -> In u vs /\ In v vs.

    #[local] Notation good := (good wt s).
    #[local] Notation es := (edges vs adj).

    Lemma edges_in u v w : In (u, v, w) es <-> wt u v = Some w.
    Proof.
      unfold edges. rewrite in_flat_map. split.
      - intros (u' & _ & H). apply in_map_iff in H as ([v' w'] & E & H). cbn in E.
        injection E as -> -> ->. apply Hadj, H.
      - intro H. exists u. split; [exact (proj1 (Hwv _ _ _ H)) |].
        apply in_map_iff. exists (v, w). split; [reflexivity | apply Hadj, H].
    Qed.

    (** **** Rounds *)

    Lemma step_spec d c e : good d -> In e es ->
      good (fst (step (d, c) e)) /\ dle (fst (step (d, c) e)) d /\
      (forall du pu, e = (fst (fst e), snd (fst e), snd e) ->
         M.find_opt (fst (fst e)) d = Some (du, pu) ->
         exists e', M.find_opt (snd (fst e)) (fst (step (d, c) e)) = Some e' /\
                    lle (fst e') (dadd du (snd e)) = true) /\
      (snd (step (d, c) e) = c \/ exists v, snd (step (d, c) e) = Some v) /\
      (step (d, c) e = (d, c) \/
       exists du pu, M.find_opt (fst (fst e)) d = Some (du, pu) /\
                     relax (fst (fst e)) du (snd (fst e)) (snd e) d <> None /\
                     exists v, snd (step (d, c) e) = Some v).
    Proof.
      destruct e as [[u v] w]. intros Hg He. apply edges_in in He. cbn.
      destruct (M.find_opt u d) as [[du pu] |] eqn:Hu.
      - destruct (relax u du v w d) as [d' |] eqn:Hr.
        + cbn. split; [exact (relax_good wt s u du pu v w d d' Hg Hu He Hr) |].
          split; [exact (relax_dle u du v w d d' Hr) |].
          split; [| split; [right; eauto | right; exists du, pu; split; [reflexivity |]; split; [congruence | eauto]]].
          intros du' pu' _ Hu'. cbn [fst snd] in Hu' |- *. try rewrite Hu in Hu'. injection Hu' as <- <-.
          exists (dadd du w, u). split; [exact (proj1 (relax_some u du v w d d' Hr)) | apply lle_refl].
        + cbn. split; [exact Hg |]. split; [apply dle_refl |].
          split; [| split; [left; reflexivity | left; reflexivity]].
          intros du' pu' _ Hu'. cbn [fst snd] in Hu' |- *. try rewrite Hu in Hu'. injection Hu' as <- <-.
          exact (relax_none u du v w d Hr).
      - cbn. split; [exact Hg |]. split; [apply dle_refl |].
        split; [| split; [left; reflexivity | left; reflexivity]].
        intros du' pu' _ Hu'. cbn [fst] in Hu'. congruence.
    Qed.

    (** A round keeps the invariant, makes no vertex farther, and relaxes
        every edge from where its start was when it began. *)
    Lemma round_spec : forall l d c, good d -> incl l es ->
      good (fst (fold_left step l (d, c))) /\ dle (fst (fold_left step l (d, c))) d /\
      forall u v w du pu, In (u, v, w) l -> M.find_opt u d = Some (du, pu) ->
        exists e', M.find_opt v (fst (fold_left step l (d, c))) = Some e' /\
                   lle (fst e') (dadd du w) = true.
    Proof.
      induction l as [| e l IH]; intros d c Hg Hl.
      - cbn. split; [exact Hg |]. split; [apply dle_refl | intros u v w du pu []].
      - cbn [fold_left]. destruct (step_spec d c e Hg (Hl e (or_introl eq_refl))) as (Hg1 & Hle1 & Hrel1 & _).
        destruct (step (d, c) e) as [d1 c1] eqn:Hs. cbn [fst snd] in *.
        destruct (IH d1 c1 Hg1) as (Hg2 & Hle2 & Hrel2); [intros x Hx; apply Hl; right; exact Hx |].
        split; [exact Hg2 |]. split; [exact (dle_trans _ _ _ Hle2 Hle1) |].
        intros u v w du pu [-> | Hin] Hu.
        + cbn [fst snd] in Hrel1. destruct (Hrel1 du pu eq_refl Hu) as (e1 & He1 & Hlt1).
          destruct (Hle2 v e1 He1) as (e2 & He2 & Hlt2). exists e2. split; [exact He2 |].
          exact (lle_trans _ _ _ Hlt2 Hlt1).
        + destruct (Hle1 u (du, pu) Hu) as ([du1 pu1] & Hu1 & Hlt1). cbn in Hlt1.
          destruct (Hrel2 u v w du1 pu1 Hin Hu1) as (e2 & He2 & Hlt2). exists e2. split; [exact He2 |].
          apply (lle_trans _ _ _ Hlt2). apply lle_dadd, Hlt1.
    Qed.

    Lemma fold_step_some l : forall d x, exists v, snd (fold_left step l (d, Some x)) = Some v.
    Proof.
      induction l as [| e l IH]; intros d x.
      - exists x. reflexivity.
      - destruct e as [[u1 v1] w1]. cbn [fold_left]. unfold step. cbn [fst].
        destruct (M.find_opt u1 d) as [[du pu] |]; [destruct (relax u1 du v1 w1 d) |]; apply IH.
    Qed.

    (** A round that changes nothing leaves no edge to relax. *)
    Lemma round_none : forall l d d', good d -> incl l es -> fold_left step l (d, None) = (d', None) ->
      d' = d /\ forall u v w du pu, In (u, v, w) l -> M.find_opt u d = Some (du, pu) ->
        relax u du v w d = None.
    Proof.
      induction l as [| e l IH]; intros d d' Hg Hl H.
      - cbn in H. injection H as <-. split; [reflexivity | intros u v w du pu []].
      - cbn [fold_left] in H. destruct e as [[u1 v1] w1].
        destruct (step_spec d None (u1, v1, w1) Hg (Hl _ (or_introl eq_refl))) as (_ & _ & _ & _ & [Hs | Hs]).
        + rewrite Hs in H. destruct (IH d d' Hg) as [-> Hr]; [intros x Hx; apply Hl; right; exact Hx | exact H |].
          split; [reflexivity |]. intros u v w du pu [E | Hin] Hu; [| exact (Hr u v w du pu Hin Hu)].
          injection E as <- <- <-. cbn in Hs. rewrite Hu in Hs.
          destruct (relax u1 du v1 w1 d) as [d1 |] eqn:Hr1; [| reflexivity].
          injection Hs as _ Habs. discriminate.
        + destruct Hs as (du & pu & _ & _ & v & Hv).
          destruct (step (d, None) (u1, v1, w1)) as [d1 c1]. cbn in Hv. subst c1.
          destruct (fold_step_some l d1 v) as (v' & Hv'). rewrite H in Hv'. discriminate.
    Qed.

    (** A round that changes something relaxes an edge, from a state no
        farther than where it began, and kept by the invariant. *)
    Lemma round_change : forall l d d' x, good d -> incl l es -> fold_left step l (d, None) = (d', Some x) ->
      exists d0 u v w du pu, good d0 /\ dle d0 d /\ In (u, v, w) l /\
        M.find_opt u d0 = Some (du, pu) /\ relax u du v w d0 <> None.
    Proof.
      induction l as [| e l IH]; intros d d' x Hg Hl H; [discriminate |].
      cbn [fold_left] in H. destruct e as [[u1 v1] w1].
      destruct (step_spec d None (u1, v1, w1) Hg (Hl _ (or_introl eq_refl))) as (_ & _ & _ & _ & [Hs | Hs]).
      - rewrite Hs in H. destruct (IH d d' x Hg) as (d0 & u & v & w & du & pu & Hg0 & Hle & Hin & Hu & Hr);
          [intros y Hy; apply Hl; right; exact Hy | exact H |].
        exists d0, u, v, w, du, pu. split; [exact Hg0 |]. split; [exact Hle |]. split; [right; exact Hin |]. auto.
      - destruct Hs as (du & pu & Hu & Hr & _). exists d, u1, v1, w1, du, pu.
        split; [exact Hg |]. split; [apply dle_refl |]. split; [left; reflexivity |]. auto.
    Qed.

    (** **** After [k] rounds *)

    (** Each vertex is at most as far as every walk to it with at most [k]
        edges. *)
    Definition upto (k : nat) (d : tree) : Prop :=
      forall v q c, walk wt s v q c -> length q <= Datatypes.S k ->
        exists e, M.find_opt v d = Some e /\ lle (fst e) (c, length q - 1) = true.

    Lemma upto_init : upto 0 (init s).
    Proof.
      intros v q c Hw Hlen. destruct (walk_cons wt s v q c Hw) as (l & ->).
      destruct l; [| cbn in Hlen; lia].
      destruct (walk_one_inv wt s v c Hw) as [-> ->]. exists ((W.zero, 0), s).
      unfold init. rewrite M.find_add_eq. split; [reflexivity | apply lle_refl].
    Qed.

    Lemma upto_dle k d d' : upto k d -> dle d' d -> upto k d'.
    Proof.
      intros H Hle v q c Hw Hlen. destruct (H v q c Hw Hlen) as (e & He & Hlt).
      destruct (Hle v e He) as (e' & He' & Hlt'). exists e'. split; [exact He' |].
      exact (lle_trans _ _ _ Hlt' Hlt).
    Qed.

    Lemma upto_round k d : good d -> upto k d -> upto (Datatypes.S k) (fst (round es d)).
    Proof.
      intros Hg H. unfold round.
      destruct (round_spec es d None Hg (incl_refl _)) as (_ & Hle & Hrel).
      intros v q c Hw Hlen. destruct (Nat.le_gt_cases (length q) (Datatypes.S k)) as [Hk | Hk].
      - exact (upto_dle k d _ H Hle v q c Hw Hk).
      - destruct (walk_snoc_inv wt s v q c Hw) as (p & u & c1 & w & -> & Hp & Hw' & ->); [lia |].
        rewrite length_app in Hlen, Hk |- *. cbn in Hlen, Hk.
        destruct (H u p c1 Hp) as ([du pu] & Hu & Hlt); [lia |].
        destruct (Hrel u v w du pu (proj2 (edges_in u v w) Hw') Hu) as (e & He & Hlt2).
        exists e. split; [exact He |]. apply (lle_trans _ _ _ Hlt2).
        assert (Hp1 : 1 <= length p) by (destruct (walk_cons wt s u p c1 Hp) as (l & ->); cbn; lia).
        replace (length p + length [v] - 1) with (Datatypes.S (length p - 1)) by (cbn; lia).
        exact (lle_dadd (fst (du, pu)) (c1, length p - 1) w Hlt).
    Qed.

    (** **** The end *)

    (** A round that changes nothing ends at a [feasible] tree. *)
    Lemma round_feasible d d1 : good d -> round es d = (d1, None) -> d1 = d /\ feasible wt d.
    Proof.
      intros Hg Hr. destruct (round_none es d d1 Hg (incl_refl _) Hr) as [-> Hnone].
      split; [reflexivity |]. intros u v w [du pu] Hw Hu.
      exact (relax_none u du v w d (Hnone u v w du pu (proj2 (edges_in u v w) Hw) Hu)).
    Qed.

    Lemma round_good d : good d -> good (fst (round es d)).
    Proof. intro Hg. exact (proj1 (round_spec es d None Hg (incl_refl _))). Qed.

    (** If the rounds stop, the tree is [good] and [feasible]. *)
    Lemma rounds_inl : forall k d d', good d -> rounds es k d = inl d' -> good d' /\ feasible wt d'.
    Proof.
      induction k as [| k IH]; intros d d' Hg H; cbn [rounds] in H;
        destruct (round es d) as [d1 [x |]] eqn:Hr.
      - discriminate.
      - injection H as <-. destruct (round_feasible d d1 Hg Hr) as [-> Hf]. auto.
      - apply (IH d1 d'); [| exact H]. pose proof (round_good d Hg) as Hg1. rewrite Hr in Hg1. exact Hg1.
      - injection H as <-. destruct (round_feasible d d1 Hg Hr) as [-> Hf]. auto.
    Qed.

    (** If the last of [k + 1] rounds still changes something, a closed walk
        of negative cost can be reached from [s]. *)
    Lemma rounds_inr : forall k d j d' x, good d -> upto j d -> j + k = Init.Nat.pred (length vs) ->
      rounds es k d = inr (d', x) -> neg_cycle wt s.
    Proof.
      induction k as [| k IH]; intros d j d' x Hg Hup Hj H; cbn [rounds] in H;
        destruct (round es d) as [d1 [y |]] eqn:Hr; try discriminate.
      - (* the last round changed something *)
        destruct (round_change es d d1 y Hg (incl_refl _) Hr)
          as (d0 & u & v & w & du & pu & Hg0 & Hle & Hin & Hu & Hrel).
        apply edges_in in Hin.
        destruct Hg0 as (_ & Hwalk & _). destruct (Hwalk u du pu Hu) as (q & Hq & Hlen).
        pose proof (walk_snoc wt s u v q (fst du) w Hq Hin) as Hq'.
        destruct (short_walk wt vs Hwv eq_dec s v _ _ Hq') as [Hn | (q' & c' & Hw' & _ & Hlen' & Hlt')];
          [exact Hn | exfalso].
        destruct (Hup v q' c' Hw') as (e & He & Hlt); [lia |].
        destruct (Hle v e He) as (e0 & He0 & Hlt0).
        destruct (relax u du v w d0) as [d2 |] eqn:Hr2; [| congruence].
        pose proof (proj2 (proj2 (relax_some u du v w d0 d2 Hr2)) e0 He0) as Habs.
        rewrite length_app, Hlen in Hlt'. cbn in Hlt'.
        replace (snd du + 1 - 0) with (Datatypes.S (snd du)) in Hlt' by lia.
        change (W.add (fst du) w, Datatypes.S (snd du)) with (dadd du w) in Hlt'.
        assert (H3 : lle (fst e0) (dadd du w) = true).
        { apply (lle_trans _ _ _ Hlt0), (lle_trans _ _ _ Hlt), (lle_trans _ _ _ Hlt'). apply lle_refl. }
        congruence.
      - pose proof (round_good d Hg) as Hg1. rewrite Hr in Hg1.
        apply (IH d1 (Datatypes.S j) d' x Hg1); [| lia | exact H].
        pose proof (upto_round j d Hg Hup) as Hu1. rewrite Hr in Hu1. exact Hu1.
    Qed.
    Lemma rounds_inr_good : forall k d d' x, good d -> rounds es k d = inr (d', x) -> good d'.
    Proof.
      induction k as [| k IH]; intros d d' x Hg H; cbn [rounds] in H;
        destruct (round es d) as [d1 [y |]] eqn:Hr; try discriminate;
        pose proof (round_good d Hg) as Hg1; rewrite Hr in Hg1.
      - injection H as <- _. exact Hg1.
      - exact (IH d1 d' x Hg1 H).
    Qed.

    (** **** What [bellman_ford] gives *)

    (** A tree: [good] and [feasible], so its [path]s are shortest
        (Relax.v: [ok_path], [ok_path_some], [ok_no_neg]). *)
    Theorem bf_ok d : bellman_ford vs adj s = inl d -> good d /\ feasible wt d.
    Proof.
      unfold bellman_ford. destruct (rounds es _ (init s)) as [d' | [d' x]] eqn:H; [| discriminate].
      intro E. injection E as <-. exact (rounds_inl _ _ _ (good_init wt s) H).
    Qed.

    (** A list: a closed walk of negative cost can be reached from [s]; and
        the list, if it is not empty, is one, from a vertex that a walk from
        [s] reaches. *)
    Theorem bf_cycle c : bellman_ford vs adj s = inr c ->
      neg_cycle wt s /\
      (c <> [] -> exists x q a cc, walk wt s x q a /\ walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof.
      unfold bellman_ford. destruct (rounds es _ (init s)) as [d' | [d' x]] eqn:H; [discriminate |].
      intro E. injection E as <-. split.
      { exact (rounds_inr _ (init s) 0 d' x (good_init wt s) upto_init eq_refl H). }
      exact (checked_sound adj wt s Hadj _ _ _ (rounds_inr_good _ _ _ _ (good_init wt s) H)).
    Qed.
  End Laws.
End BellmanFordLaws.
