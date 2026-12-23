(** * Floyd-Warshall: shortest paths between every two vertices

    Floyd-Warshall keeps a [table]: for each vertex [i], a [tree] as
    Relax.v has it, its [row], with the distances from [i] so far and the
    predecessors. At first, row [i] has the edges from [i]. Then each vertex
    [x] in turn is a pivot: every row [i] that reaches [x] takes, for each
    vertex [j] that row [x] reaches, the distance to [x] plus the distance
    from [x] to [j], if that is less than what it has, with [j]'s
    predecessor in row [x]. After every vertex has been a pivot, each row is
    a shortest-path tree, as from Bellman-Ford.

    A closed walk of negative cost makes some vertex reach itself at less
    than [zero]. That is checked before each pivot and at the end; if so, it
    stops and gives a closed walk of negative cost, found from that vertex's
    row as Bellman-Ford finds one ([checked_cycle], Relax.v).

    - [Floyd] is the code, over the vertices [vs] and, for each vertex, its
      edges [adj u], as the pairs [(v, w)] of an edge [u -> v] of weight
      [w].
    - [FloydLaws] proves it, for any edges [wt] that [adj] lists:
      - [fw_ok]: if it gives a table, every [row i] is [good] and [feasible]
        from [i], so its [path]s are the shortest walks from [i], to every
        vertex that a walk from [i] reaches (Relax.v);
      - [fw_no_neg], [fw_cycle], [fw_neg_iff]: it gives a list exactly when
        some closed walk costs less than [zero], and the list, if it is not
        empty, is one. As with Bellman-Ford, that the list is never empty is
        not proved here.

    How it is proved: once the pivots [K] are done, each row [i] has every
    [j] at most as far as every walk from [i] to [j] whose vertices in
    between are in [K], and that repeats no vertex but [i] at its end
    ([inside_step]): such a walk through the new pivot [x] is a walk to [x]
    and one from [x], each with its vertices in between in [K]. With no
    closed walk of negative cost, every walk can be cut down to one that
    repeats no vertex, and costs no more ([short_walk], Walks.v), so in the
    end no edge leads anywhere more cheaply ([fw_ok]). A closed walk of
    negative cost has one in it that repeats no vertex ([neg_simple],
    Walks.v), and in the end its first vertex reaches itself at less than
    [zero], which the check finds ([fw_no_neg]). Each row stays [good]
    ([pivot_good]): the walk to [x] then from [x] is a walk, and [j]'s
    predecessor in row [x] is, in row [i], at most as far as the distance to
    [x] plus its distance in row [x], as row [x] has [x] at [zero] when the
    check has passed. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Export Relax.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

Module Floyd (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  Include Relax W V M.

  (* two distances, one after the other *)
  #[local] Notation dsum a b := (psum W.add a b).

  (** For each vertex, the shortest-path tree from it. *)
  Definition table : Type := M.t tree.

  (** The tree from [i]; if [i] is not in the table, only [i], at [zero]. *)
  Definition row (tb : table) (i : V.t) : tree :=
    match M.find_opt i tb with
    | Some r => r
    | None   => init i
    end.

  (** The edge from [i] to [v], of weight [w], from where [i] is now. *)
  Definition edge_step (i : V.t) (d : tree) (vw : V.t * W.t) : tree :=
    match M.find_opt i d with
    | Some (di, _) => match relax i di (fst vw) (snd vw) d with
                      | Some d' => d'
                      | None    => d
                      end
    | None => d
    end.

  (** Row [i] at first: the edges from [i]. *)
  Definition first (adj : V.t -> list (V.t * W.t)) (i : V.t) : tree :=
    fold_left (edge_step i) (adj i) (init i).

  (** The table at first. *)
  Definition start (vs : list V.t) (adj : V.t -> list (V.t * W.t)) : table :=
    fold_left (fun tb i => M.add i (first adj i) tb) vs M.empty.

  (** [j] at distance [v], with the predecessor [p], if that is less than
      what [d] has. *)
  Definition improve (j : V.t) (v : dist) (p : V.t) (d : tree) : tree :=
    match M.find_opt j d with
    | Some (c, _) => if lexleb W.leb c v then d else M.add j (v, p) d
    | None        => M.add j (v, p) d
    end.

  (** From [x], at distance [a], to the vertex of [jb], as row [x] has it;
      but not to [x]. *)
  Definition through (x : V.t) (a : dist) (d : tree) (jb : V.t * (dist * V.t)) : tree :=
    if V.equal (fst jb) x then d else improve (fst jb) (dsum a (fst (snd jb))) (snd (snd jb)) d.

  (** Row [ri], through the pivot [x], whose row is [rx]. *)
  Definition pivot (x : V.t) (rx ri : tree) : tree :=
    match M.find_opt x ri with
    | Some (a, _) => fold_left (through x a) (M.bindings rx) ri
    | None        => ri
    end.

  (** Every row of [vs], through the pivot [x], from the rows as they were
      before. *)
  Definition step (vs : list V.t) (x : V.t) (tb : table) : table :=
    fold_left (fun acc i => M.add i (pivot x (row tb x) (row tb i)) acc) vs tb.

  (** Whether [x] reaches itself at less than [zero]. *)
  Definition negdiag (tb : table) (x : V.t) : bool :=
    match M.find_opt x (row tb x) with
    | Some (e, _) => negb (W.leb W.zero (fst e))
    | None        => false
    end.

  (** The pivots [ps] in turn, checking before each, and at the end, that no
      vertex of [vs] reaches itself at less than [zero]; if one does, the
      table then, and that vertex. *)
  Fixpoint rounds (vs ps : list V.t) (tb : table) : table + (table * V.t) :=
    match find (negdiag tb) vs with
    | Some y => inr (tb, y)
    | None   => match ps with
                | []      => inl tb
                | x :: ps => rounds vs ps (step vs x tb)
                end
    end.

  (** [floyd_warshall vs adj]: the shortest paths from every vertex; or a
      closed walk of negative cost, if there is one. In time [O(n^3)], [n]
      being the number of vertices, with a map whose operations take
      [O(log n)] more. *)
  Definition floyd_warshall (vs : list V.t) (adj : V.t -> list (V.t * W.t)) : table + list V.t :=
    match rounds vs vs (start vs adj) with
    | inl tb      => inl tb
    | inr (tb, y) => inr (checked_cycle (length vs) adj (row tb y) y)
    end.
End Floyd.

(** ** What is proved *)

Module FloydLaws (W : LawfulPathWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  Include Floyd W V M.
  Include RelaxLaws W V M.
  Import WK.

  #[local] Notation lle := (lexleb W.leb).
  #[local] Notation dadd a w := (dplus W.add a w).
  #[local] Notation dsum a b := (psum W.add a b).

  Lemma equal_refl v : V.equal v v = true.
  Proof. apply V.equal_spec. reflexivity. Qed.

  (** **** One pivot, in one row *)

  Lemma improve_le j v p d : exists e, M.find_opt j (improve j v p d) = Some e /\ lle (fst e) v = true.
  Proof.
    unfold improve. destruct (M.find_opt j d) as [[c q] |] eqn:Ej.
    - destruct (lle c v) eqn:E.
      + exists (c, q). split; [exact Ej | exact E].
      + exists (v, p). split; [apply M.find_add_eq | apply lle_refl].
    - exists (v, p). split; [apply M.find_add_eq | apply lle_refl].
  Qed.

  Lemma improve_dle j v p d : dle (improve j v p d) d.
  Proof.
    intros z e He. unfold improve. destruct (M.find_opt j d) as [[c q] |] eqn:Ej.
    - destruct (lle c v) eqn:E; [exists e; split; [exact He | apply lle_refl] |].
      rewrite find_add_iff. destruct (eq_dec z j) as [-> | Hne].
      + exists (v, p). split; [reflexivity |]. rewrite Ej in He. injection He as <-. cbn. apply lle_false, E.
      + exists e. split; [exact He | apply lle_refl].
    - rewrite find_add_iff. destruct (eq_dec z j) as [-> | Hne]; [congruence |].
      exists e. split; [exact He | apply lle_refl].
  Qed.

  (** What [improve] gives was there, or is the new distance, less than
      what was there. *)
  Lemma improve_cases j v p d z e : M.find_opt z (improve j v p d) = Some e ->
    M.find_opt z d = Some e \/
    (z = j /\ e = (v, p) /\ forall e0, M.find_opt j d = Some e0 -> lle (fst e0) v = false).
  Proof.
    intro H. unfold improve in H. destruct (M.find_opt j d) as [[c q] |] eqn:Ej.
    - destruct (lle c v) eqn:E; [left; exact H |].
      rewrite find_add_iff in H. destruct (eq_dec z j) as [Ez | Hne]; [subst z | left; exact H].
      injection H as <-. right. split; [reflexivity |]. split; [reflexivity |].
      intros e0 He0. injection He0 as <-. exact E.
    - rewrite find_add_iff in H. destruct (eq_dec z j) as [Ez | Hne]; [subst z | left; exact H].
      injection H as <-. right. split; [reflexivity |]. split; [reflexivity |].
      intros e0 He0. discriminate.
  Qed.

  Section Through.
    Variable x : V.t.
    Variable a : dist.

    Lemma through_x d jb : M.find_opt x (through x a d jb) = M.find_opt x d.
    Proof.
      unfold through. destruct (V.equal (fst jb) x) eqn:E; [reflexivity |].
      unfold improve. destruct (M.find_opt (fst jb) d) as [[c q] |]; [destruct (lle c _); [reflexivity |] |];
        rewrite find_add_iff; destruct (eq_dec x (fst jb)) as [F | _]; try reflexivity;
        rewrite F, equal_refl in E; discriminate.
    Qed.

    Lemma through_dle d jb : dle (through x a d jb) d.
    Proof. unfold through. destruct (V.equal (fst jb) x); [apply dle_refl | apply improve_dle]. Qed.

    Lemma fold_x : forall l d, M.find_opt x (fold_left (through x a) l d) = M.find_opt x d.
    Proof. induction l as [| jb l IH]; intro d; [reflexivity |]. cbn [fold_left]. rewrite IH. apply through_x. Qed.

    Lemma fold_dle : forall l d, dle (fold_left (through x a) l d) d.
    Proof.
      induction l as [| jb l IH]; intro d; [apply dle_refl |]. cbn [fold_left].
      exact (dle_trans _ _ _ (IH _) (through_dle d jb)).
    Qed.

    (** Every vertex but [x] that row [x] has is, in the end, at most as far
        as through [x]. *)
    Lemma fold_le : forall l d j b p, In (j, (b, p)) l -> j <> x ->
      exists e, M.find_opt j (fold_left (through x a) l d) = Some e /\ lle (fst e) (dsum a b) = true.
    Proof.
      induction l as [| jb l IH]; intros d j b p Hin Hjx; [destruct Hin |].
      cbn [fold_left]. destruct Hin as [-> | Hin]; [| exact (IH _ j b p Hin Hjx)].
      assert (H1 : exists e, M.find_opt j (through x a d (j, (b, p))) = Some e /\ lle (fst e) (dsum a b) = true).
      { unfold through. cbn [fst snd]. destruct (V.equal j x) eqn:E; [apply V.equal_spec in E; contradiction |].
        apply improve_le. }
      destruct H1 as (e1 & He1 & Hle1). destruct (fold_dle l _ j e1 He1) as (e2 & He2 & Hle2).
      exists e2. split; [exact He2 | exact (lle_trans _ _ _ Hle2 Hle1)].
    Qed.

    (** What the end has was there, or is through [x], less than what was
        there. *)
    Lemma fold_cases : forall l d z e, M.find_opt z (fold_left (through x a) l d) = Some e ->
      M.find_opt z d = Some e \/
      (z <> x /\ exists b, In (z, (b, snd e)) l /\ fst e = dsum a b /\
                 forall e0, M.find_opt z d = Some e0 -> lle (fst e0) (fst e) = false).
    Proof.
      induction l as [| [j [b p]] l IH]; intros d z e H; [left; exact H |].
      cbn [fold_left] in H. destruct (IH _ z e H) as [H1 | (Hzx & b' & Hin & Hb & Hs)].
      - unfold through in H1. cbn [fst snd] in H1. destruct (V.equal j x) eqn:Ej; [left; exact H1 |].
        destruct (improve_cases j (dsum a b) p d z e H1) as [H2 | (-> & -> & Hs)]; [left; exact H2 |].
        right. split; [intro F; rewrite F, equal_refl in Ej; discriminate |].
        exists b. split; [left; reflexivity |]. split; [reflexivity | exact Hs].
      - right. split; [exact Hzx |]. exists b'. split; [right; exact Hin |]. split; [exact Hb |].
        intros e0 He0. destruct (lle (fst e0) (fst e)) eqn:E; [exfalso | reflexivity].
        destruct (through_dle d (j, (b, p)) z e0 He0) as (e1 & He1 & Hle1).
        pose proof (lle_trans _ _ _ Hle1 E) as F. rewrite (Hs e1 He1) in F. discriminate.
    Qed.
  End Through.

  Lemma pivot_dle x rx ri : dle (pivot x rx ri) ri.
  Proof. unfold pivot. destruct (M.find_opt x ri) as [[a pa] |]; [apply fold_dle | apply dle_refl]. Qed.

  Section Laws.
    Variable vs : list V.t.
    Variable adj : V.t -> list (V.t * W.t).
    Variable wt : V.t -> V.t -> option W.t.
    (** [adj u] lists the edges from [u]. *)
    Hypothesis Hadj : forall u v w, In (v, w) (adj u) <-> wt u v = Some w.
    (** The ends of every edge are vertices. *)
    Hypothesis Hwv : forall u v w, wt u v = Some w -> In u vs /\ In v vs.

    (** A pivot keeps each row [good], if the pivot's row has the pivot at
        [zero] or more. *)
    Lemma pivot_good x i rx ri : good wt i ri -> good wt x rx ->
      (forall e, M.find_opt x rx = Some e -> W.leb W.zero (fst (fst e)) = true) ->
      good wt i (pivot x rx ri).
    Proof.
      intros Hi Hx Hnn. unfold pivot. destruct (M.find_opt x ri) as [[a pa] |] eqn:Ea; [| exact Hi].
      pose proof (fold_dle x a (M.bindings rx) ri) as Hle.
      pose proof (fold_cases x a (M.bindings rx) ri) as Hcases.
      pose proof (fold_le x a (M.bindings rx) ri) as Hlow.
      pose proof (fold_x x a (M.bindings rx) ri) as Hxx.
      set (d' := fold_left (through x a) (M.bindings rx) ri) in *.
      destruct Hi as ((e & He & Hle0 & Heq) & Hwalk & Hpred).
      destruct Hx as (_ & Hwalkx & Hpredx).
      split; [| split].
      - destruct (Hle i e He) as (e' & He' & Hlt). exists e'. split; [exact He' |].
        split; [exact (lle_trans _ _ _ Hlt Hle0) |]. intro E.
        destruct (Hcases i e' He') as [Ho | (_ & b & _ & _ & Hs)].
        + rewrite He in Ho. injection Ho as <-. exact (Heq E).
        + exfalso. pose proof (Hs e He) as H. rewrite E, Hle0 in H. discriminate.
      - intros z y q H. destruct (Hcases z (y, q) H) as [Ho | (Hzx & b & Hin & Hy & _)];
          [exact (Hwalk z y q Ho) |].
        cbn [fst snd] in Hin, Hy. apply M.bindings_spec in Hin.
        destruct (Hwalkx z b q Hin) as (qb & Hqb & Hlb).
        destruct (Hwalk x a pa Ea) as (qa & Hqa & Hla).
        destruct (walk_app wt i x z qa qb (fst a) (fst b) Hqa Hqb) as [Hw Hl].
        exists (qa ++ tl qb). rewrite Hy. unfold psum. cbn [fst snd]. split; [exact Hw |].
        rewrite length_app in Hl |- *. lia.
      - intros z y q H. destruct (Hcases z (y, q) H) as [Ho | (Hzx & b & Hin & Hy & _)].
        + destruct (Hpred z y q Ho) as [Hr | (w & y0 & q0 & Hw & Hq & Hl)]; [left; exact Hr | right].
          destruct (Hle q (y0, q0) Hq) as ([y1 q1] & Hq1 & Hlt). exists w, y1, q1.
          split; [exact Hw |]. split; [exact Hq1 |].
          exact (lle_trans _ _ _ (lle_dadd _ _ w Hlt) Hl).
        + cbn [fst snd] in Hin, Hy. apply M.bindings_spec in Hin. right.
          destruct (Hpredx z b q Hin) as [(E & _) | (w & yb & qb & Hw & Hq & Hl)]; [contradiction |].
          exists w.
          assert (Hgoal : forall y1, lle y1 (dsum a yb) = true -> lle (dadd y1 w) y = true).
          { intros y1 H1. rewrite Hy. apply (lle_trans _ (dadd (dsum a yb) w)); [exact (lle_dadd _ _ w H1) |].
            rewrite dsum_dadd. apply lle_dsum_r, Hl. }
          destruct (eq_dec q x) as [-> | Hqx].
          * exists a, pa. split; [exact Hw |]. split; [rewrite Hxx; exact Ea |].
            apply Hgoal. apply (lle_trans _ (dsum a (W.zero, 0))); [rewrite dsum_0; apply lle_refl |].
            apply lle_dsum_r. pose proof (Hnn (yb, qb) Hq) as Hz. cbn [fst] in Hz.
            unfold lexleb. cbn [fst snd]. rewrite Hz. destruct (W.leb (fst yb) W.zero); reflexivity.
          * apply M.bindings_spec in Hq. destruct (Hlow q yb qb Hq Hqx) as ([y1 q1] & Hq1 & H1).
            exists y1, q1. split; [exact Hw |]. split; [exact Hq1 | exact (Hgoal y1 H1)].
    Qed.

    (** **** The first rows *)

    Lemma edge_step_spec i d v w : good wt i d -> wt i v = Some w ->
      good wt i (edge_step i d (v, w)) /\ dle (edge_step i d (v, w)) d /\
      exists e, M.find_opt v (edge_step i d (v, w)) = Some e /\ lle (fst e) (dadd (W.zero, 0) w) = true.
    Proof.
      intros Hg Hw. pose proof Hg as ((e & He & Hle0 & _) & _). destruct e as [di pi]. cbn [fst] in Hle0.
      unfold edge_step. rewrite He. cbn [fst snd].
      destruct (relax i di v w d) as [d' |] eqn:Hr.
      - split; [exact (relax_good wt i i di pi v w d d' Hg He Hw Hr) |].
        split; [exact (relax_dle i di v w d d' Hr) |].
        exists (dadd di w, i). split; [exact (proj1 (relax_some i di v w d d' Hr)) |]. apply lle_dadd, Hle0.
      - split; [exact Hg |]. split; [apply dle_refl |].
        destruct (relax_none i di v w d Hr) as (e & Hv & Hl). exists e. split; [exact Hv |].
        exact (lle_trans _ _ _ Hl (lle_dadd _ _ w Hle0)).
    Qed.

    Lemma first_fold i : forall l d, good wt i d -> incl l (adj i) ->
      good wt i (fold_left (edge_step i) l d) /\ dle (fold_left (edge_step i) l d) d /\
      forall v w, In (v, w) l -> exists e, M.find_opt v (fold_left (edge_step i) l d) = Some e /\
                                           lle (fst e) (dadd (W.zero, 0) w) = true.
    Proof.
      induction l as [| [v w] l IH]; intros d Hg Hl.
      - split; [exact Hg |]. split; [apply dle_refl | intros v w []].
      - cbn [fold_left]. assert (Hw : wt i v = Some w) by (apply Hadj, Hl; left; reflexivity).
        destruct (edge_step_spec i d v w Hg Hw) as (Hg1 & Hle1 & He1).
        destruct (IH _ Hg1) as (Hg2 & Hle2 & He2); [intros z Hz; apply Hl; right; exact Hz |].
        split; [exact Hg2 |]. split; [exact (dle_trans _ _ _ Hle2 Hle1) |].
        intros v' w' [E | Hin]; [| exact (He2 v' w' Hin)].
        injection E as <- <-. destruct He1 as (e1 & Hv1 & Hl1).
        destruct (Hle2 v e1 Hv1) as (e2 & Hv2 & Hl2). exists e2. split; [exact Hv2 |].
        exact (lle_trans _ _ _ Hl2 Hl1).
    Qed.

    (** Row [i] at first is [good], and has each edge from [i]. *)
    Lemma first_spec i : good wt i (first adj i) /\
      forall v w, wt i v = Some w -> exists e, M.find_opt v (first adj i) = Some e /\
                                               lle (fst e) (dadd (W.zero, 0) w) = true.
    Proof.
      destruct (first_fold i (adj i) (init i) (good_init wt i) (incl_refl _)) as (Hg & _ & He).
      split; [exact Hg |]. intros v w Hw. apply He, Hadj, Hw.
    Qed.

    Lemma row_start i : row (start vs adj) i = if in_dec eq_dec i vs then first adj i else init i.
    Proof.
      unfold row, start. rewrite (find_fold_add (first adj)).
      destruct (in_dec eq_dec i vs); [reflexivity |]. rewrite M.find_empty. reflexivity.
    Qed.

    Lemma row_step x tb i :
      row (step vs x tb) i = if in_dec eq_dec i vs then pivot x (row tb x) (row tb i) else row tb i.
    Proof.
      unfold row at 1, step. rewrite (find_fold_add (fun k => pivot x (row tb x) (row tb k))).
      destruct (in_dec eq_dec i vs); reflexivity.
    Qed.

    (** **** The invariant *)

    (** Once the pivots [K] are done: each row [i] has every [j] at most as
        far as every walk from [i] to [j], with an edge, whose vertices in
        between are in [K], and that repeats no vertex but [i] at its end. *)
    Definition inside (K : list V.t) (tb : table) : Prop :=
      forall i l j c, walk wt i j (i :: l ++ [j]) c -> NoDup (l ++ [j]) -> incl l K ->
        exists e, M.find_opt j (row tb i) = Some e /\ lle (fst e) (c, Datatypes.S (length l)) = true.

    Lemma inside_start : inside [] (start vs adj).
    Proof.
      intros i l j c Hw Hnd Hl. destruct l as [| z l]; [| exfalso; exact (Hl z (or_introl eq_refl))].
      destruct Hw as (_ & _ & Hc). cbn in Hc. destruct (wt i j) as [w |] eqn:Hw; [| discriminate].
      injection Hc as <-.
      rewrite row_start. destruct (in_dec eq_dec i vs) as [_ | Hn]; [| exfalso; exact (Hn (proj1 (Hwv _ _ _ Hw)))].
      exact (proj2 (first_spec i) j w Hw).
    Qed.

    (** One more pivot [x]. *)
    Lemma inside_step K x tb : inside K tb -> inside (K ++ [x]) (step vs x tb).
    Proof.
      intros Hin i l j c Hw Hnd Hl.
      assert (Hi : In i vs).
      { apply (walk_in wt vs Hwv i j (i :: l ++ [j]) c i Hw); [cbn; rewrite length_app; cbn; lia | left; reflexivity]. }
      rewrite row_step. destruct (in_dec eq_dec i vs) as [_ | Hn]; [| contradiction].
      destruct (in_dec eq_dec x l) as [Hx | Hx].
      - apply in_split in Hx as (l1 & l2 & ->).
        assert (Hw' : walk wt i j (i :: l1 ++ x :: (l2 ++ [j])) c) by (rewrite <- app_assoc in Hw; exact Hw).
        destruct (walk_split wt i j l1 x (l2 ++ [j]) c Hw') as (c1 & c2 & H1 & H2 & ->).
        replace ((l1 ++ x :: l2) ++ [j]) with ((l1 ++ [x]) ++ (l2 ++ [j])) in Hnd
          by (rewrite <- !app_assoc; reflexivity).
        pose proof (NoDup_app_remove_r _ _ Hnd) as Hnd1.
        pose proof (NoDup_app_remove_l _ _ Hnd) as Hnd2.
        rewrite <- app_assoc in Hnd. cbn [app] in Hnd.
        pose proof (NoDup_remove_2 _ _ _ Hnd) as Hnx.
        assert (Hl1 : incl l1 K).
        { intros z Hz. destruct (in_app_or _ _ _ (Hl z (in_or_app _ _ _ (or_introl Hz)))) as [H | [<- | []]];
            [exact H |].
          exfalso. apply Hnx. apply in_or_app. left. exact Hz. }
        assert (Hl2 : incl l2 K).
        { intros z Hz.
          destruct (in_app_or _ _ _ (Hl z (in_or_app _ _ _ (or_intror (or_intror Hz : In z (x :: l2)))))) as [H | [<- | []]];
            [exact H |].
          exfalso. apply Hnx. apply in_or_app. right. apply in_or_app. left. exact Hz. }
        assert (Hjx : j <> x).
        { intros ->. apply Hnx. apply in_or_app. right. apply in_or_app. right. left. reflexivity. }
        destruct (Hin i l1 x c1 H1 Hnd1 Hl1) as ([a pa] & Ha & Hla).
        destruct (Hin x l2 j c2 H2 Hnd2 Hl2) as ([b pb] & Hb & Hlb).
        unfold pivot. rewrite Ha. apply M.bindings_spec in Hb.
        destruct (fold_le x a (M.bindings (row tb x)) (row tb i) j b pb Hb Hjx) as (e & He & Hle).
        exists e. split; [exact He |]. apply (lle_trans _ _ _ Hle).
        cbn [fst] in Hla, Hlb.
        apply (lle_trans _ (dsum (c1, Datatypes.S (length l1)) b)); [apply lle_dsum_l, Hla |].
        apply (lle_trans _ (dsum (c1, Datatypes.S (length l1)) (c2, Datatypes.S (length l2))));
          [apply lle_dsum_r, Hlb |].
        unfold psum. cbn [fst snd]. rewrite length_app. cbn [length].
        replace (Datatypes.S (length l1) + Datatypes.S (length l2))
          with (Datatypes.S (length l1 + Datatypes.S (length l2))) by lia.
        apply lle_refl.
      - assert (Hl' : incl l K).
        { intros z Hz. destruct (in_app_or _ _ _ (Hl z Hz)) as [H | [<- | []]]; [exact H | contradiction]. }
        destruct (Hin i l j c Hw Hnd Hl') as (e & He & Hle).
        destruct (pivot_dle x (row tb x) (row tb i) j e He) as (e' & He' & Hle').
        exists e'. split; [exact He' | exact (lle_trans _ _ _ Hle' Hle)].
    Qed.

    Lemma rounds_spec : forall ps K tb, K ++ ps = vs -> (forall i, good wt i (row tb i)) -> inside K tb ->
      match rounds vs ps tb with
      | inl tb'      => (forall i, good wt i (row tb' i)) /\ inside vs tb' /\ find (negdiag tb') vs = None
      | inr (tb', y) => good wt y (row tb' y) /\ negdiag tb' y = true
      end.
    Proof.
      induction ps as [| x ps IH]; intros K tb HK Hg Hin; cbn [rounds].
      - destruct (find (negdiag tb) vs) as [y |] eqn:F.
        + split; [apply Hg | exact (proj2 (find_some _ _ F))].
        + rewrite app_nil_r in HK. subst K. auto.
      - destruct (find (negdiag tb) vs) as [y |] eqn:F.
        + split; [apply Hg | exact (proj2 (find_some _ _ F))].
        + assert (Hx : In x vs) by (rewrite <- HK; apply in_or_app; right; left; reflexivity).
          apply (IH (K ++ [x])).
          * rewrite <- app_assoc. exact HK.
          * intro i. rewrite row_step. destruct (in_dec eq_dec i vs); [| apply Hg].
            apply pivot_good; [apply Hg | apply Hg |].
            intros [ex px] He. pose proof (find_none _ _ F x Hx) as H. unfold negdiag in H.
            rewrite He in H. cbn [fst]. apply negb_false_iff, H.
          * apply inside_step, Hin.
    Qed.

    Lemma fw_rounds :
      match rounds vs vs (start vs adj) with
      | inl tb'      => (forall i, good wt i (row tb' i)) /\ inside vs tb' /\ find (negdiag tb') vs = None
      | inr (tb', y) => good wt y (row tb' y) /\ negdiag tb' y = true
      end.
    Proof.
      apply (rounds_spec vs [] (start vs adj) eq_refl); [| apply inside_start].
      intro i. rewrite row_start. destruct (in_dec eq_dec i vs); [apply first_spec | apply good_init].
    Qed.

    (** **** The end *)

    (** A table: no closed walk costs less than [zero]. *)
    Theorem fw_no_neg tb : floyd_warshall vs adj = inl tb -> ~ neg_walk wt.
    Proof.
      intro E. pose proof fw_rounds as H. unfold floyd_warshall in E.
      destruct (rounds vs vs (start vs adj)) as [tb' | [tb' y]]; [| discriminate].
      injection E as <-. destruct H as (Hg & Hin & F).
      intros (x & cy & c & Hw & Hn).
      destruct (neg_simple wt eq_dec x cy c Hw Hn) as (y & cy' & c' & Hw' & Hnd & Hn').
      destruct (Nat.le_gt_cases 2 (length cy')) as [H2 | H2].
      - destruct (walk_inner wt y y cy' c' Hw' H2) as (l & E). subst cy'. cbn [tl] in Hnd.
        assert (Hy : In y vs) by (apply (walk_in wt vs Hwv y y _ c' y Hw' H2); left; reflexivity).
        assert (Hl : incl l vs).
        { intros z Hz. apply (walk_in wt vs Hwv y y _ c' z Hw' H2). right. apply in_or_app. left. exact Hz. }
        destruct (Hin y l y c' Hw' Hnd Hl) as ([e p] & He & Hle).
        pose proof (find_none _ _ F y Hy) as Hd. unfold negdiag in Hd. rewrite He in Hd.
        apply negb_false_iff in Hd. apply lle_fst in Hle. cbn [fst] in Hle.
        rewrite (W.leb_trans _ _ _ Hd Hle) in Hn'. discriminate.
      - destruct (walk_cons wt y y cy' c' Hw') as (l & ->). destruct l; [| cbn in H2; lia].
        destruct (walk_one_inv wt y y c' Hw') as [_ ->]. rewrite leb_refl in Hn'. discriminate.
    Qed.

    (** A table: every row [i] is [good] and [feasible] from [i], so its
        [path]s are the shortest walks from [i] (Relax.v). *)
    Theorem fw_ok tb : floyd_warshall vs adj = inl tb -> forall i, good wt i (row tb i) /\ feasible wt (row tb i).
    Proof.
      intros E i. pose proof (fw_no_neg tb E) as Hnn. pose proof fw_rounds as H. unfold floyd_warshall in E.
      destruct (rounds vs vs (start vs adj)) as [tb' | [tb' y]]; [| discriminate].
      injection E as <-. destruct H as (Hg & Hin & _).
      split; [apply Hg |].
      intros u v w [du pu] Hw Hu. cbn [fst].
      destruct (Hg i) as (Hroot & Hwalk & _).
      destruct (Hwalk u du pu Hu) as (q & Hq & Hlq).
      pose proof (walk_snoc wt i u v q (fst du) w Hq Hw) as Hq'.
      destruct (short_walk wt vs Hwv eq_dec i v _ _ Hq') as [Hneg | (p' & c' & Hp & Hnd & _ & Hle)].
      { exfalso. apply Hnn. destruct Hneg as (x & q0 & c0 & cy & c1 & _ & Hcy & Hn). exists x, cy, c1. auto. }
      assert (Hle' : lle (c', length p' - 1) (dadd du w) = true).
      { rewrite length_app, Hlq in Hle. replace (Datatypes.S (snd du) + length [v] - 1) with (Datatypes.S (snd du))
          in Hle by (cbn; lia). exact Hle. }
      destruct (Nat.le_gt_cases 2 (length p')) as [H2 | H2].
      - assert (Hl : forall z, In z p' -> In z vs) by (intros z Hz; exact (walk_in wt vs Hwv i v p' c' z Hp H2 Hz)).
        destruct (walk_inner wt i v p' c' Hp H2) as (l & E). subst p'.
        apply NoDup_cons_iff in Hnd as [_ Hnd].
        destruct (Hin i l v c' Hp Hnd) as (e & He & Hle2).
        { intros z Hz. apply Hl. right. apply in_or_app. left. exact Hz. }
        exists e. split; [exact He |]. apply (lle_trans _ _ _ Hle2).
        assert (E2 : length (i :: l ++ [v]) - 1 = Datatypes.S (length l)) by (cbn; rewrite length_app; cbn; lia).
        rewrite E2 in Hle'. exact Hle'.
      - destruct (walk_cons wt i v p' c' Hp) as (l & ->). destruct l; [| cbn in H2; lia].
        destruct (walk_one_inv wt i v c' Hp) as [-> ->].
        destruct Hroot as (e & He & Hle0 & _). exists e. split; [exact He |].
        exact (lle_trans _ _ _ Hle0 Hle').
    Qed.

    (** A list: some closed walk costs less than [zero]; and the list, if it
        is not empty, is one. *)
    Theorem fw_cycle c : floyd_warshall vs adj = inr c ->
      neg_walk wt /\ (c <> [] -> exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof.
      intro E. pose proof fw_rounds as H. unfold floyd_warshall in E.
      destruct (rounds vs vs (start vs adj)) as [tb' | [tb' y]]; [discriminate |].
      injection E as <-. destruct H as (Hg & Hd). split.
      - unfold negdiag in Hd. destruct (M.find_opt y (row tb' y)) as [[e p] |] eqn:He; [| discriminate].
        destruct Hg as (_ & Hwalk & _). destruct (Hwalk y e p He) as (q & Hq & _).
        exists y, q, (fst e). split; [exact Hq | apply negb_true_iff, Hd].
      - intro Hc. destruct (checked_sound adj wt y Hadj _ _ _ Hg Hc) as (x & q & a & cc & _ & Hw & Hn).
        exists x, cc. auto.
    Qed.

    (** It gives a list exactly when some closed walk costs less than
        [zero]. *)
    Theorem fw_neg_iff : neg_walk wt <-> exists c, floyd_warshall vs adj = inr c.
    Proof.
      split.
      - intro Hn. destruct (floyd_warshall vs adj) as [tb | c] eqn:E; [exfalso; exact (fw_no_neg tb E Hn) | eauto].
      - intros (c & E). exact (proj1 (fw_cycle c E)).
    Qed.
  End Laws.
End FloydLaws.
