(** * Dijkstra's algorithm: shortest paths, with weights at least zero

    Dijkstra's algorithm takes out of a heap the nearest vertex not yet
    settled, settles it, and relaxes the edges from it. With no weight below
    [zero], a settled vertex is as near as it will get, so when the heap is
    empty no edge leads anywhere more cheaply, and the distances are
    shortest (Relax.v).

    - [Dijkstra] is the code, over the vertices [vs] and, for each vertex,
      its edges [adj u], as the pairs [(v, w)] of an edge [u -> v] of weight
      [w]. It first looks for an edge of weight below [zero]: if there is
      one, it gives it, and does nothing else. The heap has the pairs
      [(distance, vertex)] of [QOrderSig]. A vertex nearer than before is
      put in again, and the pairs left behind are dropped when they come
      out, its vertex being settled by then: the heap needs no [decrease].
    - [DijkstraLaws] proves it, for any edges [wt] that [adj] lists:
      - [dijkstra_ok]: if it gives a tree, it is [good] and [feasible], so
        its [path]s are the shortest walks, to every vertex that a walk from
        [s] reaches (Relax.v: [ok_path], [ok_path_some], [ok_no_neg]);
      - [dijkstra_neg]: if it gives [(u, v)], [u -> v] is an edge of weight
        below [zero].

    How it is proved: [inv], kept by each step, says that every pair in the
    heap is at least as far as its vertex now is, that every vertex reached
    but not settled is in the heap at its distance now, that a settled vertex
    is at most as far as every pair in the heap, and that the edges from a
    settled vertex lead nowhere more cheaply. When the heap is empty, every
    vertex reached is settled, so no edge leads anywhere more cheaply. The
    steps are at most one more than the number of edges: each puts at most
    as many pairs in the heap as its vertex has edges, takes one out, and
    each vertex is settled once ([pot]). *)

From Stdlib Require Import List Bool Permutation Arith Lia.
Import ListNotations.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs FibHeap.
From Fungi.algo.path Require Export Relax.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

Module Dijkstra (W : WeightSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.PQueueOf Q).
  Include Relax W V M.

  #[local] Notation dadd a w := (dplus W.add a w).

  (** An edge [u -> v] of weight below [zero], [u] in [vs], if there is
      one. *)
  Fixpoint negative_edge (adj : V.t -> list (V.t * W.t)) (vs : list V.t) : option (V.t * V.t) :=
    match vs with
    | [] => None
    | u :: vs => match find (fun vw => negb (W.leb W.zero (snd vw))) (adj u) with
                 | Some vw => Some (u, fst vw)
                 | None    => negative_edge adj vs
                 end
    end.

  (** Relax the edge from [u], at distance [du], to [fst vw], of weight
      [snd vw], unless that is settled; if it leads there more cheaply, put
      the new distance in the heap. *)
  Definition visit (settled : S.t) (u : V.t) (du : dist) (dh : tree * H.t) (vw : V.t * W.t) : tree * H.t :=
    if S.mem (fst vw) settled then dh
    else match relax u du (fst vw) (snd vw) (fst dh) with
         | Some d' => (d', H.insert (dadd du (snd vw), fst vw) (snd dh))
         | None    => dh
         end.

  (** Every edge of [l], from [u]. *)
  Definition scan (settled : S.t) (u : V.t) (du : dist) (l : list (V.t * W.t)) (dh : tree * H.t) : tree * H.t :=
    fold_left (visit settled u du) l dh.

  (** [loop adj fuel settled d h]: take the nearest pair out of [h]; if its
      vertex is not yet settled, settle it and relax the edges from it. Until
      [h] is empty, in at most [fuel] steps. *)
  Fixpoint loop (adj : V.t -> list (V.t * W.t)) (fuel : nat) (settled : S.t) (d : tree) (h : H.t) : tree :=
    match fuel with
    | O => d
    | Datatypes.S f =>
      match H.delete_min h with
      | None => d
      | Some (x, h') =>
        let u := snd x in
        if S.mem u settled then loop adj f settled d h'
        else match M.find_opt u d with
             | Some (du, _) =>
               let settled' := S.add u settled in
               let dh := scan settled' u du (adj u) (d, h') in
               loop adj f settled' (fst dh) (snd dh)
             | None => loop adj f settled d h'
             end
      end
    end.

  (** [dijkstra vs adj s]: the shortest-path tree from [s]; or an edge
      [(u, v)] of weight below [zero], if there is one. *)
  Definition dijkstra (vs : list V.t) (adj : V.t -> list (V.t * W.t)) (s : V.t) : tree + (V.t * V.t) :=
    match negative_edge adj vs with
    | Some e => inr e
    | None   => inl (loop adj (Datatypes.S (length (flat_map adj vs))) S.empty (init s)
                          (H.insert ((W.zero, 0), s) H.empty))
    end.
End Dijkstra.

(** ** What is proved *)

Module DijkstraLaws (W : LawfulPathWeightSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf Q).
  Include Dijkstra W V S M Q H.
  Include RelaxLaws W V M.
  Import WK.
  Module HF := spec.FibHeap.PQueueFacts Q H.

  #[local] Notation lle := (lexleb W.leb).
  #[local] Notation dadd a w := (dplus W.add a w).

  Lemma mem_add_b x u st : S.mem x (S.add u st) = if eq_dec x u then true else S.mem x st.
  Proof.
    destruct (eq_dec x u) as [-> | Hne]; [apply S.mem_add; left; reflexivity |].
    destruct (S.mem x st) eqn:E.
    - apply S.mem_add. right. exact E.
    - destruct (S.mem x (S.add u st)) eqn:E'; [| reflexivity].
      apply S.mem_add in E' as [E' | E']; [contradiction | congruence].
  Qed.

  Lemma insert_in x y h : In y (H.elements (H.insert x h)) <-> y = x \/ In y (H.elements h).
  Proof.
    split.
    - intro Hy. apply (Permutation_in _ (H.elements_insert x h)) in Hy. destruct Hy; auto.
    - intro Hy. apply (Permutation_in _ (Permutation_sym (H.elements_insert x h))).
      destruct Hy as [-> | Hy]; [left; reflexivity | right; exact Hy].
  Qed.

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

    (** **** The check *)

    Lemma negative_edge_none : forall l, negative_edge adj l = None ->
      forall u v w, In u l -> In (v, w) (adj u) -> W.leb W.zero w = true.
    Proof.
      induction l as [| x l IH]; intros E u v w Hu Hvw; [destruct Hu |]. cbn in E.
      destruct (find _ (adj x)) as [vw |] eqn:Hf; [discriminate |].
      destruct Hu as [-> | Hu]; [| exact (IH E u v w Hu Hvw)].
      apply (find_none _ _ Hf) in Hvw. cbn in Hvw. apply negb_false_iff, Hvw.
    Qed.

    Lemma negative_edge_some : forall l u v, negative_edge adj l = Some (u, v) ->
      exists w, wt u v = Some w /\ W.leb W.zero w = false.
    Proof.
      induction l as [| x l IH]; intros u v E; [discriminate |]. cbn in E.
      destruct (find _ (adj x)) as [[v' w] |] eqn:Hf; [| exact (IH u v E)].
      injection E as <- <-. apply find_some in Hf as [Hin Hn]. cbn in Hn.
      exists w. split; [apply Hadj, Hin | apply negb_true_iff, Hn].
    Qed.

    (** With no weight below [zero]: *)
    Section Nonneg.
      Hypothesis Hnn : forall u v w, wt u v = Some w -> W.leb W.zero w = true.

      (** **** One edge, then a list of them *)

      (** What relaxing the edges from [u] does: it keeps [good], makes no
          vertex farther, changes no settled vertex, puts in the heap the
          new distance of each vertex that it changes, and leaves each edge
          to a vertex not settled leading there no more cheaply. *)
      Definition scanned (st : S.t) (u : V.t) (du : dist) (l : list (V.t * W.t))
          (d : tree) (h : H.t) (d' : tree) (h' : H.t) : Prop :=
        good d' /\ H.inv h' /\ dle d' d /\
        (forall z, S.mem z st = true -> M.find_opt z d' = M.find_opt z d) /\
        (forall x, In x (H.elements h') -> In x (H.elements h) \/
                   exists v w, x = (dadd du w, v) /\ In (v, w) l /\ S.mem v st = false) /\
        (forall x, In x (H.elements h) -> In x (H.elements h')) /\
        (forall v e, M.find_opt v d' = Some e -> In (fst e, v) (H.elements h') \/ M.find_opt v d = Some e) /\
        (forall v w, In (v, w) l -> S.mem v st = false ->
           exists e, M.find_opt v d' = Some e /\ lle (fst e) (dadd du w) = true) /\
        length (H.elements h') <= length (H.elements h) + length l.

      Lemma visit_spec st u du pu vw d h : S.mem u st = true -> wt u (fst vw) = Some (snd vw) ->
        good d -> H.inv h -> M.find_opt u d = Some (du, pu) ->
        scanned st u du [vw] d h (fst (visit st u du (d, h) vw)) (snd (visit st u du (d, h) vw)).
      Proof.
        destruct vw as [v w]. cbn [fst snd]. intros Hu Hw Hg Hi Hdu. unfold visit. cbn [fst snd].
        destruct (S.mem v st) eqn:Hv.
        - cbn. split; [exact Hg |]. split; [exact Hi |]. split; [apply dle_refl |].
          split; [reflexivity |]. split; [auto |]. split; [auto |]. split; [auto |].
          split; [| lia]. intros v' w' [E | []] Hv'. injection E as <- <-. congruence.
        - destruct (relax u du v w d) as [d' |] eqn:Hr.
          + destruct (relax_some u du v w d d' Hr) as (Hd'v & Hd'z & _). cbn [fst snd].
            split; [exact (relax_good wt s u du pu v w d d' Hg Hdu Hw Hr) |].
            split; [exact (H.inv_insert _ _ Hi) |].
            split; [exact (relax_dle u du v w d d' Hr) |].
            split. { intros z Hz. apply Hd'z. intros ->. congruence. }
            split. { intros x Hx. apply insert_in in Hx as [-> | Hx]; [right | left; exact Hx].
                     exists v, w. split; [reflexivity |]. split; [left; reflexivity | exact Hv]. }
            split. { intros x Hx. apply insert_in. right. exact Hx. }
            split. { intros v' e He. destruct (eq_dec v' v) as [-> | Hne].
                     - left. rewrite Hd'v in He. injection He as <-. apply insert_in. left. reflexivity.
                     - right. rewrite <- (Hd'z v' Hne). exact He. }
            split. { intros v' w' [E | []] _. injection E as <- <-. exists (dadd du w, u).
                     split; [exact Hd'v | apply lle_refl]. }
            rewrite (Permutation_length (H.elements_insert _ h)). cbn. lia.
          + cbn. split; [exact Hg |]. split; [exact Hi |]. split; [apply dle_refl |].
            split; [reflexivity |]. split; [auto |]. split; [auto |]. split; [auto |].
            split; [| lia]. intros v' w' [E | []] _. injection E as <- <-. exact (relax_none u du v w d Hr).
      Qed.

      Lemma scan_spec st u du pu : S.mem u st = true -> forall l d h,
        (forall v w, In (v, w) l -> wt u v = Some w) ->
        good d -> H.inv h -> M.find_opt u d = Some (du, pu) ->
        scanned st u du l d h (fst (scan st u du l (d, h))) (snd (scan st u du l (d, h))).
      Proof.
        intros Hu. induction l as [| vw l IH]; intros d h Hl Hg Hi Hdu.
        - cbn. split; [exact Hg |]. split; [exact Hi |]. split; [apply dle_refl |].
          split; [reflexivity |]. split; [auto |]. split; [auto |]. split; [auto |].
          split; [intros v w [] | lia].
        - unfold scan. cbn [fold_left]. fold (scan st u du l (visit st u du (d, h) vw)).
          assert (Hvw : wt u (fst vw) = Some (snd vw)) by (apply Hl; left; destruct vw; reflexivity).
          destruct (visit_spec st u du pu vw d h Hu Hvw Hg Hi Hdu)
            as (Hg1 & Hi1 & Hle1 & Hz1 & Hnew1 & Hinc1 & Hch1 & Hrel1 & Hlen1).
          destruct (visit st u du (d, h) vw) as [d1 h1]. cbn [fst snd] in *.
          assert (Hdu1 : M.find_opt u d1 = Some (du, pu)) by (rewrite (Hz1 u Hu); exact Hdu).
          destruct (IH d1 h1) as (Hg2 & Hi2 & Hle2 & Hz2 & Hnew2 & Hinc2 & Hch2 & Hrel2 & Hlen2);
            [intros v w Hin; apply Hl; right; exact Hin | exact Hg1 | exact Hi1 | exact Hdu1 |].
          split; [exact Hg2 |]. split; [exact Hi2 |]. split; [exact (dle_trans _ _ _ Hle2 Hle1) |].
          split. { intros z Hz. rewrite (Hz2 z Hz). exact (Hz1 z Hz). }
          split. { intros x Hx. destruct (Hnew2 x Hx) as [Hx1 | (v & w & E & Hin & Hv)].
                   - destruct (Hnew1 x Hx1) as [Hx0 | (v & w & E & [Hin | []] & Hv)]; [left; exact Hx0 |].
                     right. exists v, w. split; [exact E |]. split; [left; exact Hin | exact Hv].
                   - right. exists v, w. split; [exact E |]. split; [right; exact Hin | exact Hv]. }
          split. { intros x Hx. apply Hinc2, Hinc1, Hx. }
          split. { intros v e He. destruct (Hch2 v e He) as [Hin | He1]; [left; exact Hin |].
                   destruct (Hch1 v e He1) as [Hin | He0]; [left; apply Hinc2, Hin | right; exact He0]. }
          split. { intros v w [E | Hin] Hv.
                   - subst vw. destruct (Hrel1 v w) as (e1 & He1 & Hlt1); [left; reflexivity | exact Hv |].
                     destruct (Hle2 _ e1 He1) as (e2 & He2 & Hlt2). exists e2. split; [exact He2 |].
                     exact (lle_trans _ _ _ Hlt2 Hlt1).
                   - exact (Hrel2 v w Hin Hv). }
          cbn [length] in *. lia.
      Qed.

      (** **** The invariant *)

      Definition inv (st : S.t) (d : tree) (h : H.t) : Prop :=
        good d /\ H.inv h /\
        (* every pair in the heap is at least as far as its vertex now is *)
        (forall k v, In (k, v) (H.elements h) ->
           exists e, M.find_opt v d = Some e /\ lle (fst e) k = true) /\
        (* every vertex reached but not settled is in the heap at its distance now *)
        (forall v e, M.find_opt v d = Some e -> S.mem v st = false -> In (fst e, v) (H.elements h)) /\
        (* a settled vertex is reached, and at most as far as every pair in the heap *)
        (forall v, S.mem v st = true -> exists e, M.find_opt v d = Some e /\
           forall x, In x (H.elements h) -> lle (fst e) (fst x) = true) /\
        (* the edges from a settled vertex lead nowhere more cheaply *)
        (forall u e v w, S.mem u st = true -> M.find_opt u d = Some e -> wt u v = Some w ->
           exists e', M.find_opt v d = Some e' /\ lle (fst e') (dadd (fst e) w) = true).

      Lemma inv_init : inv S.empty (init s) (H.insert ((W.zero, 0), s) H.empty).
      Proof.
        assert (Hel : forall x, In x (H.elements (H.insert ((W.zero, 0), s) H.empty)) <-> x = ((W.zero, 0), s)).
        { intro x. rewrite insert_in, H.elements_empty. cbn. tauto. }
        assert (Hf : forall v e, M.find_opt v (init s) = Some e -> v = s /\ e = ((W.zero, 0), s)).
        { intros v e He. unfold init in He. rewrite find_add_iff, M.find_empty in He.
          destruct (eq_dec v s) as [-> | _]; [injection He as <-; auto | discriminate]. }
        split; [exact (good_init wt s) |]. split; [exact (H.inv_insert _ _ H.inv_empty) |].
        split. { intros k v Hk. apply Hel in Hk. injection Hk as -> ->. exists ((W.zero, 0), s).
                 unfold init. rewrite M.find_add_eq. split; [reflexivity | apply lle_refl]. }
        split. { intros v e He _. destruct (Hf v e He) as [-> ->]. apply Hel. reflexivity. }
        split. { intros v Hv. rewrite S.mem_empty in Hv. discriminate. }
        intros u e v w Hu. rewrite S.mem_empty in Hu. discriminate.
      Qed.

      (** When the heap is empty, every vertex reached is settled, so no edge
          leads anywhere more cheaply. *)
      Lemma inv_done st d h : inv st d h -> H.elements h = [] -> feasible wt d.
      Proof.
        intros (_ & _ & _ & Hun & _ & Hset) He u v w e Hw Hu.
        destruct (S.mem u st) eqn:Hm.
        - exact (Hset u e v w Hm Hu Hw).
        - pose proof (Hun u e Hu Hm) as Hin. rewrite He in Hin. destruct Hin.
      Qed.

      (** A pair whose vertex is settled comes out: nothing changes. *)
      Lemma inv_skip st d h x h' : inv st d h -> Permutation (H.elements h) (x :: H.elements h') ->
        H.inv h' -> S.mem (snd x) st = true -> inv st d h'.
      Proof.
        intros (Hg & _ & Hheap & Hun & Hset & Hfe) Hp Hi' Hx.
        assert (Hsub : forall y, In y (H.elements h') -> In y (H.elements h))
          by (intros y Hy; apply (Permutation_in _ (Permutation_sym Hp)); right; exact Hy).
        split; [exact Hg |]. split; [exact Hi' |].
        split. { intros k v Hk. exact (Hheap k v (Hsub _ Hk)). }
        split. { intros v e He Hv. pose proof (Hun v e He Hv) as Hin.
                 apply (Permutation_in _ Hp) in Hin as [E | Hin]; [| exact Hin].
                 rewrite E in Hx. cbn in Hx. congruence. }
        split. { intros v Hv. destruct (Hset v Hv) as (e & He & Hle). exists e. split; [exact He |].
                 intros y Hy. exact (Hle y (Hsub _ Hy)). }
        exact Hfe.
      Qed.

      (** A pair whose vertex is not settled comes out: it is settled, and the
          edges from it relaxed. *)
      Lemma inv_settle st d h k u h' du pu : inv st d h ->
        Permutation (H.elements h) ((k, u) :: H.elements h') -> H.inv h' ->
        is_min Q.leb (k, u) (H.elements h) -> S.mem u st = false -> M.find_opt u d = Some (du, pu) ->
        inv (S.add u st) (fst (scan (S.add u st) u du (adj u) (d, h'))) (snd (scan (S.add u st) u du (adj u) (d, h'))).
      Proof.
        intros (Hg & _ & Hheap & Hun & Hset & Hfe) Hp Hi' Hmin Hu Hdu.
        set (st' := S.add u st).
        assert (Hu' : S.mem u st' = true) by (unfold st'; rewrite mem_add_b; destruct (eq_dec u u); congruence).
        assert (Hst : forall z, S.mem z st = true -> S.mem z st' = true)
          by (intros z Hz; unfold st'; rewrite mem_add_b; destruct (eq_dec z u); [reflexivity | exact Hz]).
        assert (Hsub : forall y, In y (H.elements h') -> In y (H.elements h))
          by (intros y Hy; apply (Permutation_in _ (Permutation_sym Hp)); right; exact Hy).
        (* [u] is at most as far as every pair in the heap *)
        assert (Hduh : forall y, In y (H.elements h) -> lle du (fst y) = true).
        { destruct (Hheap k u (proj1 Hmin)) as (e & He & Hle). rewrite Hdu in He. injection He as <-.
          intros y Hy. exact (lle_trans _ _ _ Hle (proj2 Hmin y Hy)). }
        (* [u] is in the heap at [du] *)
        assert (Hinu : In (du, u) (H.elements h)) by exact (Hun u (du, pu) Hdu Hu).
        destruct (scan_spec st' u du pu Hu' (adj u) d h') as
          (Hg2 & Hi2 & Hle2 & Hz2 & Hnew2 & Hinc2 & Hch2 & Hrel2 & _);
          [intros v w Hin; apply Hadj, Hin | exact Hg | exact Hi' | exact Hdu |].
        set (d2 := fst (scan st' u du (adj u) (d, h'))) in *.
        set (h2 := snd (scan st' u du (adj u) (d, h'))) in *.
        assert (Hdu2 : M.find_opt u d2 = Some (du, pu)) by (rewrite (Hz2 u Hu'); exact Hdu).
        split; [exact Hg2 |]. split; [exact Hi2 |].
        split.
        { intros k' v Hk. destruct (Hnew2 _ Hk) as [Hk' | (v' & w & E & Hin & Hv)].
          - destruct (Hheap k' v (Hsub _ Hk')) as (e & He & Hlt).
            destruct (Hle2 v e He) as (e2 & He2 & Hlt2). exists e2. split; [exact He2 |].
            exact (lle_trans _ _ _ Hlt2 Hlt).
          - injection E as -> ->. exact (Hrel2 v' w Hin Hv). }
        split.
        { intros v e He Hv. destruct (Hch2 v e He) as [Hin | He0]; [exact Hin |].
          assert (Hvs : S.mem v st = false) by (destruct (S.mem v st) eqn:E; [rewrite (Hst v E) in Hv |]; congruence).
          apply Hinc2. pose proof (Hun v e He0 Hvs) as Hin.
          apply (Permutation_in _ Hp) in Hin as [E | Hin]; [| exact Hin].
          exfalso. injection E as _ ->. congruence. }
        split.
        { intros z Hz. unfold st' in Hz. rewrite mem_add_b in Hz. destruct (eq_dec z u) as [-> | Hne].
          - exists (du, pu). split; [exact Hdu2 |]. intros y Hy.
            destruct (Hnew2 _ Hy) as [Hy' | (v & w & -> & Hin & _)]; [exact (Hduh y (Hsub _ Hy')) |].
            apply dadd_le, (Hnn u v w), Hadj, Hin.
          - destruct (Hset z Hz) as (e & He & Hle). exists e. split; [rewrite (Hz2 z (Hst z Hz)); exact He |].
            intros y Hy. destruct (Hnew2 _ Hy) as [Hy' | (v & w & -> & Hin & _)]; [exact (Hle y (Hsub _ Hy')) |].
            apply (lle_trans _ _ _ (Hle _ Hinu)). apply dadd_le, (Hnn u v w), Hadj, Hin. }
        intros z e v w Hz He Hw. unfold st' in Hz. rewrite mem_add_b in Hz. destruct (eq_dec z u) as [-> | Hne].
        - rewrite Hdu2 in He. injection He as <-. cbn [fst].
          destruct (S.mem v st') eqn:Hv; [| exact (Hrel2 v w (proj2 (Hadj u v w) Hw) Hv)].
          unfold st' in Hv. rewrite mem_add_b in Hv. destruct (eq_dec v u) as [-> | Hne'].
          + exists (du, pu). split; [exact Hdu2 | apply dadd_le, (Hnn u u w Hw)].
          + destruct (Hset v Hv) as (ev & Hev & Hle). exists ev.
            split; [rewrite (Hz2 v (Hst v Hv)); exact Hev |].
            apply (lle_trans _ _ _ (Hle _ Hinu)). apply dadd_le, (Hnn u v w Hw).
        - rewrite (Hz2 z (Hst z Hz)) in He. destruct (Hfe z e v w Hz He Hw) as (e' & He' & Hlt).
          destruct (Hle2 v e' He') as (e2 & He2 & Hlt2). exists e2. split; [exact He2 |].
          exact (lle_trans _ _ _ Hlt2 Hlt).
      Qed.

      (** **** How many steps *)

      (** The edges from the vertices of [l] not settled. *)
      Fixpoint potl (l : list V.t) (st : S.t) : nat :=
        match l with
        | [] => 0
        | x :: l => (if S.mem x st then 0 else length (adj x)) + potl l st
        end.

      Lemma potl_le u st : forall l, potl l (S.add u st) <= potl l st.
      Proof.
        induction l as [| x l IH]; cbn; [lia |]. rewrite mem_add_b.
        destruct (eq_dec x u); destruct (S.mem x st); lia.
      Qed.

      Lemma potl_in u st : S.mem u st = false -> forall l, In u l ->
        potl l (S.add u st) + length (adj u) <= potl l st.
      Proof.
        intros Hu. induction l as [| x l IH]; intros Hin; [destruct Hin |]. cbn. rewrite mem_add_b.
        destruct (eq_dec x u) as [-> | Hne].
        - rewrite Hu. pose proof (potl_le u st l). lia.
        - destruct Hin as [-> | Hin]; [contradiction |]. pose proof (IH Hin). destruct (S.mem x st); lia.
      Qed.

      Lemma pot_step u st : S.mem u st = false -> potl vs (S.add u st) + length (adj u) <= potl vs st.
      Proof.
        intro Hu. destruct (adj u) as [| [v w] l] eqn:E.
        - pose proof (potl_le u st vs). cbn. lia.
        - rewrite <- E. apply potl_in; [exact Hu |].
          assert (Hin : In (v, w) (adj u)) by (rewrite E; left; reflexivity).
          exact (proj1 (Hwv u v w (proj1 (Hadj u v w) Hin))).
      Qed.

      Lemma potl_empty : forall l, potl l S.empty = length (flat_map adj l).
      Proof.
        induction l as [| x l IH]; [reflexivity |]. cbn. rewrite S.mem_empty, length_app, IH. reflexivity.
      Qed.

      (** **** The loop *)

      Lemma loop_spec : forall fuel st d h, inv st d h ->
        length (H.elements h) + potl vs st <= fuel ->
        good (loop adj fuel st d h) /\ feasible wt (loop adj fuel st d h).
      Proof.
        induction fuel as [| f IH]; intros st d h Hinv Hfuel.
        - cbn. split; [exact (proj1 Hinv) |]. apply (inv_done st d h Hinv).
          destruct (H.elements h); [reflexivity | cbn in Hfuel; lia].
        - cbn [loop]. destruct (H.delete_min h) as [[x h'] |] eqn:Hd.
          2: { split; [exact (proj1 Hinv) |]. apply (inv_done st d h Hinv). apply H.delete_min_none, Hd. }
          destruct (HF.pop h x h' (proj1 (proj2 Hinv)) Hd) as (Hmin & Hp & Hi').
          pose proof (Permutation_length Hp) as Hlen. cbn in Hlen.
          destruct x as [k u]. cbn [snd].
          destruct (S.mem u st) eqn:Hu.
          + apply IH; [exact (inv_skip st d h (k, u) h' Hinv Hp Hi' Hu) | lia].
          + destruct (M.find_opt u d) as [[du pu] |] eqn:Hdu.
            * apply IH; [exact (inv_settle st d h k u h' du pu Hinv Hp Hi' Hmin Hu Hdu) |].
              destruct (scan_spec (S.add u st) u du pu) with (l := adj u) (d := d) (h := h')
                as (_ & _ & _ & _ & _ & _ & _ & _ & Hl2);
                [rewrite mem_add_b; destruct (eq_dec u u); congruence
                | intros v w Hin; apply Hadj, Hin | exact (proj1 Hinv) | exact Hi' | exact Hdu |].
              pose proof (pot_step u st Hu). lia.
            * exfalso. destruct Hinv as (_ & _ & Hheap & _).
              destruct (Hheap k u (proj1 Hmin)) as (e & He & _). congruence.
      Qed.
    End Nonneg.

    (** **** What [dijkstra] gives *)

    (** A tree: [good] and [feasible], so its [path]s are shortest
        (Relax.v: [ok_path], [ok_path_some], [ok_no_neg]). *)
    Theorem dijkstra_ok d : dijkstra vs adj s = inl d -> good d /\ feasible wt d.
    Proof.
      unfold dijkstra. destruct (negative_edge adj vs) eqn:Hn; [discriminate |].
      intro E. injection E as <-.
      assert (Hnn : forall u v w, wt u v = Some w -> W.leb W.zero w = true).
      { intros u v w Hw. apply (negative_edge_none vs Hn u v w (proj1 (Hwv u v w Hw))), Hadj, Hw. }
      apply (loop_spec Hnn (Datatypes.S (length (flat_map adj vs))) S.empty (init s) _ inv_init).
      rewrite potl_empty, (Permutation_length (H.elements_insert _ _)), H.elements_empty. cbn. lia.
    Qed.

    (** An edge: of weight below [zero]. *)
    Theorem dijkstra_neg u v : dijkstra vs adj s = inr (u, v) ->
      exists w, wt u v = Some w /\ W.leb W.zero w = false.
    Proof.
      unfold dijkstra. destruct (negative_edge adj vs) as [[u' v'] |] eqn:Hn; [| discriminate].
      intro E. injection E as <- <-. exact (negative_edge_some vs u' v' Hn).
    Qed.

    (** And if there is such an edge, [dijkstra] gives one. *)
    Theorem dijkstra_neg_complete u v w : wt u v = Some w -> W.leb W.zero w = false ->
      exists e, dijkstra vs adj s = inr e.
    Proof.
      intros Hw Hneg. unfold dijkstra. destruct (negative_edge adj vs) as [e |] eqn:Hn; [eauto |].
      rewrite (negative_edge_none vs Hn u v w (proj1 (Hwv u v w Hw)) (proj2 (Hadj u v w) Hw)) in Hneg.
      discriminate.
    Qed.
  End Laws.
End DijkstraLaws.
