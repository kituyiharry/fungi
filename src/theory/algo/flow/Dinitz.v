(** * Dinitz's algorithm

    [dinitz] (Augmenting.v) works in phases. Each starts with a
    breadth-first search of the residual graph from the source, which gives
    each vertex it reaches its {e level}: how many edges it is from the
    source ([levels]). The {e level graph} has the edges with residual
    capacity left from a level to the next. The phase then augments along
    paths of the level graph from the source to the sink, found depth first
    ([dfs]), until none is left: a {e blocking flow} ([block]). A vertex from
    which the search found no way to the sink, and an edge that leads to one
    or that is full, are dropped for the rest of the phase, so each edge is
    looked at a few times only. Here it is proved:

    - [block_spec]: a phase gives a flow, worth at least as much, with no
      path of its level graph left from the source to the sink. What the
      depth-first search drops could not have led to the sink
      ([RI], kept by [scan_spec] and [dfs_spec]), and augmenting along an
      edge of the level graph only takes edges away from it, the full one
      at least ([count]).
    - [phases_total]: after a phase, the sink is farther from the source.
      Augmenting adds edges that go back a level only ([back0]), so a walk
      to the sink as short as before would be one of the level graph
      ([end_walk], with [short_kept] of EdmondsKarp.v), and there is none
      left. The distance is less than [V], so there are at most [V]
      phases.
    - [dinitz_spec] and [dinitz_total]: what [dinitz] gives, as
      [max_flow_spec] (Augmenting.v) says it of [max_flow]; and with at
      least [V] phases, it never gives [Stopped]. Each phase has at most
      [2E + 1] paths, which [phases] counts on.

    The traversal is given as for [max_flow], and must do what
    [Layers.visits] does ([visits_ok], [levels_ok] and [closer_ok],
    Layers.v). *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Import Johnson.
From Fungi.algo.flow Require Import Augmenting Layers EdmondsKarp.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** Reaching *)

Section Reach.
  Context {V : Type}.

  Lemma rreach_cons (r : V -> list V) x z t : In z (r x) -> rreach r z t -> rreach r x t.
  Proof.
    intros Hz H. induction H as [| u v _ IH Hv].
    - exact (rr_step r x x z (rr_start r x) Hz).
    - exact (rr_step r x u v IH Hv).
  Qed.

  Lemma rreach_first (r : V -> list V) u t : rreach r u t -> u = t \/ exists v, In v (r u) /\ rreach r v t.
  Proof.
    induction 1 as [| w v _ IH Hv]; [left; reflexivity |]. right.
    destruct IH as [<- | (v' & Hv' & Hr)].
    - exists v. split; [exact Hv | apply rr_start].
    - exists v'. split; [exact Hv' | exact (rr_step r v' w v Hr Hv)].
  Qed.

  Lemma rreach_mono (r r' : V -> list V) x y : (forall a b, In b (r a) -> In b (r' a)) -> rreach r x y -> rreach r' x y.
  Proof. intros Hr. induction 1 as [| u v _ IH Hv]; [apply rr_start | exact (rr_step r' x u v IH (Hr u v Hv))]. Qed.
End Reach.

Lemma filter_length_le {A : Type} (p : A -> bool) l : length (filter p l) <= length l.
Proof. induction l as [| x l IH]; cbn; [lia |]. destruct (p x); cbn; lia. Qed.

Lemma filter_length_mono {A : Type} (p q : A -> bool) l :
  (forall x, In x l -> q x = true -> p x = true) -> length (filter q l) <= length (filter p l).
Proof.
  induction l as [| y l IH]; intro H; cbn; [lia |].
  assert (H' : forall x, In x l -> q x = true -> p x = true) by (intros x Hx; apply H; right; exact Hx).
  destruct (q y) eqn:Eq.
  - rewrite (H y (or_introl eq_refl) Eq). cbn. specialize (IH H'). lia.
  - destruct (p y); cbn; specialize (IH H'); lia.
Qed.

Lemma filter_length_lt {A : Type} (p q : A -> bool) l :
  (forall x, In x l -> q x = true -> p x = true) -> (exists x, In x l /\ p x = true /\ q x = false) ->
  length (filter q l) < length (filter p l).
Proof.
  induction l as [| y l IH]; intros H (x & Hx & Hp & Hq); [destruct Hx |]. cbn.
  assert (H' : forall x, In x l -> q x = true -> p x = true) by (intros z Hz; apply H; right; exact Hz).
  destruct Hx as [<- | Hx].
  - rewrite Hp, Hq. cbn. pose proof (filter_length_mono p q l H'). lia.
  - destruct (q y) eqn:Eq.
    + rewrite (H y (or_introl eq_refl) Eq). cbn. assert (L := IH H' (ex_intro _ x (conj Hx (conj Hp Hq)))). lia.
    + assert (L := IH H' (ex_intro _ x (conj Hx (conj Hp Hq)))). destruct (p y); cbn; lia.
Qed.

(** ** The flows *)

Module DinitzLaws (W : LawfulPathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt).
  Module EK := EdmondsKarpLaws W S M.
  Import EK.AL.

  Local Notation "x <=w y" := (W.leb x y = true) (at level 70, no associativity).

  (** *** The levels *)

  Section Levels.
    Variables (r : S.elt -> list S.elt) (s : S.elt) (vis : list item).
    Hypotheses
      (Hpar : forall l1 p v l2, vis = l1 ++ (p, v) :: l2 ->
         match p with None => v = s | Some u => In u (map snd l1) /\ In v (r u) end)
      (Hlev : forall p v, In (p, v) vis ->
         match p with None => v = s | Some u => exists j, at_dist r s u j /\ at_dist r s v (Datatypes.S j) end).

    Lemma level_step_none lv v : level_step lv (None, v) = M.add v O lv.
    Proof. reflexivity. Qed.

    Lemma level_step_some lv u v : level_step lv (Some u, v) =
      match M.find_opt u lv with Some l => M.add v (Datatypes.S l) lv | None => lv end.
    Proof. reflexivity. Qed.

    Lemma levels_prefix P : forall Q, vis = P ++ Q ->
      (forall x l, M.find_opt x (fold_left level_step P M.empty) = Some l <-> In x (map snd P) /\ at_dist r s x l) /\
      (forall x, In x (map snd P) -> exists l, M.find_opt x (fold_left level_step P M.empty) = Some l).
    Proof.
      induction P as [| it P IH] using rev_ind; intros Q E.
      { cbn. split; [| intros x []]. intros x l. rewrite M.find_empty. split; [discriminate | intros [[] _]]. }
      rewrite fold_left_app. cbn [fold_left]. destruct it as [p v].
      assert (E' : vis = P ++ (p, v) :: Q) by (rewrite E, <- app_assoc; reflexivity).
      destruct (IH ((p, v) :: Q) E') as [IH1 IH2].
      set (lv := fold_left level_step P M.empty) in *.
      pose proof (Hpar P p v Q E') as Hp.
      assert (Hin : In (p, v) vis) by (rewrite E'; apply in_or_app; right; left; reflexivity).
      pose proof (Hlev p v Hin) as Hl.
      rewrite map_app. cbn [map].
      assert (G : forall j, at_dist r s v j -> M.find_opt v lv = None \/ True ->
                  (forall x l, M.find_opt x (M.add v j lv) = Some l <-> In x (map snd P ++ [v]) /\ at_dist r s x l) /\
                  (forall x, In x (map snd P ++ [v]) -> exists l, M.find_opt x (M.add v j lv) = Some l)).
      { intros j Hj _. split.
        - intros x l. rewrite in_app_iff. cbn [In]. destruct (SF.eq_dec x v) as [-> | Hxv].
          + rewrite M.find_add_eq. split.
            * intro Eq. injection Eq as <-. split; [right; left; reflexivity | exact Hj].
            * intros [_ Hd]. f_equal. exact (at_dist_unique r s v _ _ Hj Hd).
          + rewrite M.find_add_neq by exact Hxv. rewrite IH1. split.
            * intros [H1 H2]. split; [left; exact H1 | exact H2].
            * intros [[H1 | [E1 | []]] H2]; [split; assumption | congruence].
        - intros x Hx. destruct (SF.eq_dec x v) as [-> | Hxv]; [exists j; apply M.find_add_eq |].
          rewrite M.find_add_neq by exact Hxv. apply IH2. apply in_app_iff in Hx as [Hx | [E1 | []]]; [exact Hx | congruence]. }
      destruct p as [u |].
      - destruct Hp as [Hu _]. destruct Hl as (j & Hj & Hjv).
        assert (Fu : M.find_opt u lv = Some j) by (apply IH1; split; assumption).
        rewrite level_step_some, Fu. exact (G _ Hjv (or_intror I)).
      - subst v. rewrite level_step_none. exact (G _ (at_dist_zero r s) (or_intror I)).
    Qed.

    (** The levels are the distances from [s]. *)
    Lemma levels_spec : (forall x l, M.find_opt x (levels vis) = Some l <-> In x (map snd vis) /\ at_dist r s x l) /\
      (forall x, In x (map snd vis) -> exists l, M.find_opt x (levels vis) = Some l).
    Proof. apply (levels_prefix vis []). rewrite app_nil_r. reflexivity. Qed.
  End Levels.

  Section Net.
    Variables (vs : list S.elt) (succs : S.elt -> list S.elt) (wt : S.elt -> S.elt -> option W.t).
    Hypotheses
      (Hvs  : NoDup vs)
      (Hsnd : forall u, In u vs -> NoDup (succs u))
      (Hcl  : forall u v, In u vs -> In v (succs u) -> In v vs)
      (Hwt  : forall u v w, wt u v = Some w -> In u vs /\ In v (succs u)).

    Local Notation pm := (transpose vs succs).
    Local Notation nb := (neighbours vs succs pm).
    Local Notation R := (rsuccs wt nb).

    Lemma Rok f : rgraph_ok vs (R f).
    Proof. exact (rsuccs_ok vs succs wt Hvs Hsnd Hcl f). Qed.

    Section Phase.
    Variables (s t : S.elt).
    Hypotheses (Hs : In s vs) (Hst : s <> t).

    Local Notation feasible f := (N.feasible vs (cap wt) s t (fget f)).
    Local Notation fvalue f := (N.value vs s (fget f)).

    (** *** One phase *)

    Section Block.
    (** The levels of a phase: distances from [s] in the residual graph
        [R0] of the flow it started from. *)
    Variables (lv : M.t nat) (R0 : S.elt -> list S.elt).
    Hypotheses (Hlv : forall x l, M.find_opt x lv = Some l -> In x vs /\ l < length vs)
      (Hlv0 : forall x l, M.find_opt x lv = Some l -> at_dist R0 s x l)
      (Hslv : exists a, M.find_opt s lv = Some a).

    (** The level graph of [f]. *)
    Definition gl (f : flow) (u : S.elt) : list S.elt := filter (usable lv wt f u) (list_at nb u).

    Lemma gl_in f u v : In v (gl f u) <-> In v (list_at nb u) /\ usable lv wt f u v = true.
    Proof. unfold gl. apply filter_In. Qed.

    Lemma usable_next f u v : usable lv wt f u v = true ->
      exists a, M.find_opt u lv = Some a /\ M.find_opt v lv = Some (Datatypes.S a).
    Proof.
      unfold usable, next_level. intro H. apply andb_true_iff in H as [H _].
      destruct (M.find_opt u lv) as [a |], (M.find_opt v lv) as [b |]; try discriminate.
      apply Nat.eqb_eq in H. subst b. exists a. split; reflexivity.
    Qed.

    Lemma usable_pos f u v : usable lv wt f u v = true -> pos (residual wt f u v) = true.
    Proof. unfold usable. intro H. apply andb_true_iff in H as [_ H]. exact H. Qed.

    Lemma gl_R f u v : In v (gl f u) -> In v (R f u).
    Proof.
      intro H. apply gl_in in H as [H1 H2]. unfold rsuccs. apply filter_In. split; [exact H1 | exact (usable_pos f u v H2)].
    Qed.

    (** What the search keeps of the neighbours of each vertex: all those
        through which the level graph leads to [t]. *)
    Definition RI (f : flow) (rest : M.t (list S.elt)) : Prop :=
      forall u, incl (current rest nb u) (list_at nb u) /\
        forall v, In v (gl f u) -> rreach (gl f) v t -> In v (current rest nb u).

    Lemma RI_add f rest u X : RI f rest -> incl X (list_at nb u) ->
      (forall v, In v (gl f u) -> rreach (gl f) v t -> In v X) -> RI f (M.add u X rest).
    Proof.
      intros H HX HX' w. unfold current. destruct (SF.eq_dec w u) as [-> | Hw].
      - rewrite M.find_add_eq. split; assumption.
      - rewrite M.find_add_neq by exact Hw. exact (H w).
    Qed.

    Lemma RI_empty f : RI f M.empty.
    Proof.
      intro u. unfold current. rewrite M.find_empty. split; [apply incl_refl |].
      intros v Hv _. apply gl_in in Hv. exact (proj1 Hv).
    Qed.

    (** What a search from [u] found: a path of the level graph to [t], or
        that there is none. *)
    Definition found_ok (f : flow) (u : S.elt) (res : option (list S.elt)) : Prop :=
      match res with
      | Some p => (exists p', p = u :: p') /\ last p t = t /\ linked (gl f) p
      | None   => ~ rreach (gl f) u t
      end.

    Section Scan.
      Variables (f : flow) (go : S.elt -> M.t (list S.elt) -> M.t (list S.elt) * option (list S.elt)) (u : S.elt).
      Hypotheses (Hut : u <> t)
        (Hgo : forall v rest, RI f rest -> In v (gl f u) -> RI f (fst (go v rest)) /\ found_ok f v (snd (go v rest))).

      Lemma scan_spec cs : forall rest, RI f rest -> incl cs (list_at nb u) ->
        (forall v, In v (gl f u) -> rreach (gl f) v t -> In v cs) ->
        RI f (fst (scan go (usable lv wt f u) u cs rest)) /\ found_ok f u (snd (scan go (usable lv wt f u) u cs rest)).
      Proof.
        induction cs as [| v cs IH]; intros rest Hr Hinc Hcov; cbn [scan].
        - cbn [fst snd]. split.
          + apply RI_add; [exact Hr | intros x [] | exact Hcov].
          + intro H. apply rreach_first in H as [E | (v & Hv & Hvt)]; [exact (Hut E) | exact (Hcov v Hv Hvt)].
        - destruct (usable lv wt f u v) eqn:Eu.
          + assert (Hv : In v (gl f u)) by (apply gl_in; split; [apply Hinc; left; reflexivity | exact Eu]).
            destruct (Hgo v rest Hr Hv) as [Hr' Hf'].
            destruct (go v rest) as [rest' [p |]]; cbn [fst snd] in *.
            * split.
              -- apply RI_add; [exact Hr' | exact Hinc | exact Hcov].
              -- destruct Hf' as ((p' & ->) & Hl & Hlk). split; [exists (v :: p'); reflexivity |].
                 split; [exact Hl |]. apply linked_cons; [exact Hv | exact Hlk].
            * apply IH; [exact Hr' | intros x Hx; apply Hinc; right; exact Hx |].
              intros x Hx Hxt. destruct (Hcov x Hx Hxt) as [<- | H]; [contradiction | exact H].
          + apply IH; [exact Hr | intros x Hx; apply Hinc; right; exact Hx |].
            intros x Hx Hxt. destruct (Hcov x Hx Hxt) as [<- | H]; [| exact H].
            exfalso. apply gl_in in Hx as [_ Hx]. congruence.
      Qed.
    End Scan.

    Lemma dfs_spec f n : forall u rest, RI f rest ->
      (u = t \/ exists a, M.find_opt u lv = Some a /\ length vs <= a + n) ->
      RI f (fst (dfs wt nb lv f t n u rest)) /\ found_ok f u (snd (dfs wt nb lv f t n u rest)).
    Proof.
      induction n as [| n IH]; intros u rest Hr Hu; cbn [dfs]; destruct (same u t) eqn:Eut.
      - apply same_spec in Eut. subst u. cbn [fst snd]. split; [exact Hr |].
        split; [exists []; reflexivity |]. split; [reflexivity | intros a b []].
      - apply same_false in Eut. destruct Hu as [E | (a & Ha & L)]; [contradiction |].
        exfalso. destruct (Hlv u a Ha) as [_ La]. lia.
      - apply same_spec in Eut. subst u. cbn [fst snd]. split; [exact Hr |].
        split; [exists []; reflexivity |]. split; [reflexivity | intros a b []].
      - apply same_false in Eut. destruct Hu as [E | (a & Ha & L)]; [contradiction |].
        apply (scan_spec f (dfs wt nb lv f t n) u Eut).
        + intros v rest' Hr' Hv. apply IH; [exact Hr' |]. right.
          apply gl_in in Hv as [_ Hv]. destruct (usable_next f u v Hv) as (a' & Ha' & Hv').
          rewrite Ha in Ha'. injection Ha' as <-. exists (Datatypes.S a). split; [exact Hv' | lia].
        + exact Hr.
        + exact (proj1 (Hr u)).
        + exact (proj2 (Hr u)).
    Qed.

    (** Along a path of the level graph, the levels go up. *)
    Lemma linked_up f p : forall u a, linked (gl f) (u :: p) -> M.find_opt u lv = Some a ->
      forall x, In x p -> exists b, M.find_opt x lv = Some b /\ a < b.
    Proof.
      induction p as [| v p IH]; intros u a Hl Ha x Hx; [destruct Hx |].
      assert (Hv : In v (gl f u)) by (apply Hl; left; reflexivity).
      apply gl_in in Hv as [_ Hv]. destruct (usable_next f u v Hv) as (a' & Ha' & Hv').
      rewrite Ha in Ha'. injection Ha' as <-.
      destruct Hx as [<- | Hx].
      - exists (Datatypes.S a). split; [exact Hv' | lia].
      - destruct (IH v (Datatypes.S a) (fun c d H => Hl c d (or_intror H)) Hv' x Hx) as (b & Hb & Lb).
        exists b. split; [exact Hb | lia].
    Qed.

    Lemma linked_nodup f p : forall u a, linked (gl f) (u :: p) -> M.find_opt u lv = Some a -> NoDup (u :: p).
    Proof.
      induction p as [| v p IH]; intros u a Hl Ha; [repeat constructor; intros [] |].
      constructor.
      - intro Hin. destruct (linked_up f (v :: p) u a Hl Ha u Hin) as (b & Hb & Lb).
        rewrite Ha in Hb. injection Hb as <-. lia.
      - assert (Hv : In v (gl f u)) by (apply Hl; left; reflexivity). apply gl_in in Hv as [_ Hv].
        destruct (usable_next f u v Hv) as (a' & _ & Hv'). exact (IH v _ (fun c d H => Hl c d (or_intror H)) Hv').
    Qed.

    (** The edges of the level graph, among those that can be in it. *)
    Definition count (f : flow) : nat :=
      length (filter (fun e => usable lv wt f (fst e) (snd e)) (EK.cands vs succs)).

    (** Each edge of the residual graph is one of [R0], or goes back a
        level. *)
    Definition back0 (f : flow) : Prop := forall x y, In y (R f x) -> In y (R0 x) \/ back_arc R0 s x y.

    (** What [block] gives: a flow, worth at least as much, with no path of
        the level graph from [s] to [t] left, unless it ran out of
        [fuel]; and it does not when [fuel] is more than the edges of the
        level graph. *)
    Lemma block_spec n : forall f rest, feasible f -> RI f rest -> back0 f ->
      feasible (fst (block wt nb lv (length vs) s t n f rest)) /\
      fvalue f <=w fvalue (fst (block wt nb lv (length vs) s t n f rest)) /\
      back0 (fst (block wt nb lv (length vs) s t n f rest)) /\
      (snd (block wt nb lv (length vs) s t n f rest) = true ->
         ~ rreach (gl (fst (block wt nb lv (length vs) s t n f rest))) s t) /\
      (count f < n -> snd (block wt nb lv (length vs) s t n f rest) = true).
    Proof.
      destruct Hslv as [a0 Ha0].
      induction n as [| n IH]; intros f rest Hf Hr Hb; cbn [block].
      { cbn [fst snd]. split; [exact Hf |]. split; [apply N.GF.leb_refl |]. split; [exact Hb |].
        split; [discriminate | lia]. }
      destruct (dfs_spec f (length vs) s rest Hr (or_intror (ex_intro _ a0 (conj Ha0 (Nat.le_add_l (length vs) a0))))) as [Hr' Hfound].
      destruct (dfs wt nb lv f t (length vs) s rest) as [rest' [p |]]; cbn [fst snd] in *.
      2: { split; [exact Hf |]. split; [apply N.GF.leb_refl |]. split; [exact Hb |].
           split; [intros _; exact Hfound | reflexivity]. }
      destruct Hfound as ((p' & Ep) & Hl & Hlk).
      assert (Hnd : NoDup p) by (subst p; exact (linked_nodup f p' s a0 Hlk Ha0)).
      assert (Hpos : forall a b, In (a, b) (pairs p) -> pos (residual wt f a b) = true).
      { intros a b Hab. apply Hlk in Hab. apply gl_in in Hab as [_ Hab]. exact (usable_pos f a b Hab). }
      assert (Hin : forall x, In x p -> In x vs).
      { intros x Hx. subst p. destruct Hx as [<- | Hx]; [exact Hs |].
        destruct (linked_up f p' s a0 Hlk Ha0 x Hx) as (b & Hb' & _). exact (proj1 (Hlv x b Hb')). }
      assert (Hne : pairs p <> []).
      { subst p. destruct p' as [| y p']; [cbn in Hl; congruence | discriminate]. }
      assert (Hhd : hd t p = s) by (subst p; reflexivity).
      destruct (augment_path vs wt Hvs s t Hst f p Hf Hhd Hl Hnd Hin Hpos) as (Hf' & Hd & Hval).
      set (f' := augment f (pairs p) (bottleneck wt f (pairs p))) in *.
      assert (Hd0 : W.zero <=w bottleneck wt f (pairs p)) by (apply pos_nonneg; exact Hd).
      (* the level graph only loses edges *)
      assert (Hmono : forall x y, usable lv wt f' x y = true -> usable lv wt f x y = true).
      { intros x y Hxy. unfold usable in Hxy |- *. apply andb_true_iff in Hxy as [Hn Hp]. rewrite Hn. cbn [andb].
        destruct (in_dec EK.pair_dec (y, x) (pairs p)) as [Hyx | Hyx].
        - exfalso. apply Hlk, gl_in in Hyx as [_ Hyx]. destruct (usable_next f y x Hyx) as (a & Ha & Hb').
          unfold next_level in Hn. rewrite Ha, Hb' in Hn. apply Nat.eqb_eq in Hn. lia.
        - exact (EK.pos_le _ _ (EK.augment_res wt p f _ Hnd Hd0 x y Hyx) Hp). }
      assert (Hglm : forall x y, In y (gl f' x) -> In y (gl f x)).
      { intros x y H. apply gl_in in H as [H1 H2]. apply gl_in. split; [exact H1 | exact (Hmono x y H2)]. }
      assert (Hr'' : RI f' rest').
      { intro w. destruct (Hr' w) as [H1 H2]. split; [exact H1 |]. intros v Hv Hvt.
        apply H2; [exact (Hglm w v Hv) | exact (rreach_mono _ _ v t Hglm Hvt)]. }
      assert (Hb' : back0 f').
      { intros x y Hxy. destruct (EK.new_arcs vs succs wt f p _ x y Hnd Hd0 Hxy) as [H | (q1 & q2 & E)].
        - exact (Hb x y H).
        - right. assert (Hyx : In x (gl f y)) by (apply Hlk; rewrite E; apply EK.pairs_mid).
          apply gl_in in Hyx as [_ Hyx]. destruct (usable_next f y x Hyx) as (a & Ha & Hb'').
          exists a. split; [exact (proj1 (Hlv0 y a Ha)) |]. intros m Hm.
          destruct (Hlv0 x _ Hb'') as [_ Mx].
          destruct (Nat.lt_ge_cases m (Datatypes.S a)) as [L | L]; [exfalso; exact (Mx m L Hm) | exact L]. }
      assert (Hcount : count f' < count f).
      { destruct (EK.crit_gone vs succs wt f p Hnd Hne Hpos) as (a & b & Hab & Hgone).
        unfold count. apply filter_length_lt.
        - intros [x y] _ H. exact (Hmono x y H).
        - exists (a, b). cbn [fst snd].
          assert (Hab' : In b (gl f a)) by (apply Hlk; exact Hab).
          apply gl_in in Hab' as [Hn Hu]. split; [| split; [exact Hu |]].
          + unfold EK.cands. apply in_flat_map. exists a. split; [exact (Hin a (proj1 (pairs_in p a b Hab))) |].
            apply in_map. exact Hn.
          + apply not_true_iff_false. intro H. apply Hgone. apply (gl_R f' a b). apply gl_in. split; [exact Hn | exact H]. }
      destruct (IH f' rest' Hf' Hr'' Hb') as (G1 & G2 & G3 & G4 & G5).
      split; [exact G1 |]. split.
      - apply W.leb_trans with (fvalue f'); [| exact G2]. rewrite Hval.
        rewrite <- (W.add_0_r (fvalue f)) at 1. apply N.le_add; [apply N.GF.leb_refl | exact Hd0].
      - split; [exact G3 |]. split; [exact G4 |]. intro L. apply G5. lia.
    Qed.
    End Block.

    (** *** The phases *)

    Section Phases.
    Variable visits : list S.elt -> (S.elt -> list S.elt) -> S.elt -> S.elt -> list item.
    Hypotheses (Hv : visits_ok visits) (Hl : levels_ok visits) (Hc : closer_ok visits).

    Local Notation na := (length (flat_map (list_at nb) vs)).

    Lemma phase_levels f :
      (forall x l, M.find_opt x (levels (visits vs (R f) s t)) = Some l <->
         In x (map snd (visits vs (R f) s t)) /\ at_dist (R f) s x l) /\
      (forall x, In x (map snd (visits vs (R f) s t)) -> exists l, M.find_opt x (levels (visits vs (R f) s t)) = Some l).
    Proof.
      destruct (Hv vs (R f) s t Hvs (Rok f) Hs) as (_ & Hpar & _).
      exact (levels_spec (R f) s _ Hpar (Hl vs (R f) s t Hvs (Rok f) Hs)).
    Qed.

    Lemma phase_lv f x l : M.find_opt x (levels (visits vs (R f) s t)) = Some l -> In x vs /\ l < length vs.
    Proof.
      intro H. apply (proj1 (phase_levels f)) in H as [H1 H2].
      destruct (Hv vs (R f) s t Hvs (Rok f) Hs) as (_ & _ & Hsound & _).
      split; [exact (rreach_in vs (R f) s x (Rok f) Hs (Hsound x H1)) |].
      exact (at_dist_lt (R f) vs (Rok f) s x l Hs H2).
    Qed.

    Lemma phase_lv0 f x l : M.find_opt x (levels (visits vs (R f) s t)) = Some l -> at_dist (R f) s x l.
    Proof. intro H. apply (proj1 (phase_levels f)) in H. exact (proj2 H). Qed.

    Lemma phase_s f : exists a, M.find_opt s (levels (visits vs (R f) s t)) = Some a.
    Proof.
      apply (proj2 (phase_levels f)). apply (Hc vs (R f) s t Hvs (Rok f) Hs s 0 (at_dist_zero _ s)).
      intros j Hj. destruct j as [| j]; [| lia]. exfalso. exact (Hst (rwalk_zero _ _ _ Hj)).
    Qed.

    Lemma back0_refl f : back0 (R f) f.
    Proof. intros x y H. left. exact H. Qed.

    (** After a blocking flow, a walk from [s] to [t] as short as before
        would be one of the level graph. *)
    Lemma end_walk f f' k : at_dist (R f) s t k -> In t (map snd (visits vs (R f) s t)) -> back0 (R f) f' ->
      forall x y j, rwalk (R f') x y j -> y = t -> forall i, rwalk (R f') s x i -> i + j = k ->
      rreach (gl (levels (visits vs (R f) s t)) f') x t.
    Proof.
      intros Hk Ht Hb. destruct (phase_levels f) as [HL _].
      assert (Hcl' : forall x i, at_dist (R f) s x i -> i < k -> In x (map snd (visits vs (R f) s t))).
      { intros x i Hx Li. apply (Hc vs (R f) s t Hvs (Rok f) Hs x i Hx). intros j Hj.
        destruct (Nat.lt_ge_cases j k) as [L | L]; [exfalso; exact (proj2 Hk j L Hj) | lia]. }
      intros x y j Hw. induction Hw as [x | x z y j Hz Hw IH]; intros Ey i Hi E.
      - subst x. apply rr_start.
      - subst y.
        assert (Hon : on_short (R f') s t k (x, z)).
        { exists i, j. cbn [fst snd]. split; [exact Hi |]. split; [exact Hz |]. split; [exact Hw | exact E]. }
        destruct (short_kept (R f) (R f') s t Hb k (x, z) Hk Hon) as (i0 & j0 & Hi0 & Hz0 & Hw0 & E0).
        cbn [fst snd] in *.
        assert (Dx : at_dist (R f) s x i0).
        { split; [exact Hi0 |]. intros m Lm Hm. apply (proj2 Hk (m + Datatypes.S j0)); [lia |].
          exact (rwalk_app _ _ _ _ _ _ Hm (rw_cons _ x z t j0 Hz0 Hw0)). }
        assert (Dz : at_dist (R f) s z (Datatypes.S i0)).
        { split; [exact (rwalk_snoc _ _ _ _ _ Hi0 Hz0) |]. intros m Lm Hm. apply (proj2 Hk (m + j0)); [lia |].
          exact (rwalk_app _ _ _ _ _ _ Hm Hw0). }
        assert (Vx : In x (map snd (visits vs (R f) s t))) by (apply (Hcl' x i0 Dx); lia).
        assert (Vz : In z (map snd (visits vs (R f) s t))).
        { destruct (Nat.eq_dec (Datatypes.S i0) k) as [Ek | Nk].
          - assert (Ej : j0 = 0) by lia. subst j0. apply rwalk_zero in Hw0. subst z. exact Ht.
          - apply (Hcl' z (Datatypes.S i0) Dz). lia. }
        assert (Gz : In z (gl (levels (visits vs (R f) s t)) f' x)).
        { apply gl_in. unfold rsuccs in Hz. apply filter_In in Hz as [Hn Hp]. split; [exact Hn |].
          unfold usable, next_level. rewrite (proj2 (HL x i0) (conj Vx Dx)), (proj2 (HL z _) (conj Vz Dz)).
          rewrite Nat.eqb_refl, Hp. reflexivity. }
        apply (rreach_cons _ x z t Gz). apply (IH eq_refl (Datatypes.S i)); [exact (rwalk_snoc _ _ _ _ _ Hi Hz) | lia].
    Qed.

    Lemma count_le lv f : count lv f <= na.
    Proof.
      unfold count. eapply Nat.le_trans; [apply filter_length_le |]. unfold EK.cands.
      rewrite EK.flat_pairs_length. apply le_n.
    Qed.

    (** What the phases give, as [rounds_spec] (Augmenting.v). *)
    Lemma phases_spec fuel : forall f, feasible f ->
      match phases visits vs wt nb na s t fuel f with
      | Maximum f' cut => feasible f' /\ N.is_cut s t (in_cut cut) /\ N.saturated vs (cap wt) (fget f') (in_cut cut) /\
          (forall x, In x cut -> In x vs) /\ fvalue f <=w fvalue f'
      | Stopped f' => feasible f' /\ fvalue f <=w fvalue f'
      | Rejected => False
      end.
    Proof.
      induction fuel as [| n IH]; intros f Hf; cbn [phases]; [split; [exact Hf | apply N.GF.leb_refl] |].
      destruct (existsb _ _) eqn:E.
      - pose proof (block_spec (levels (visits vs (R f) s t)) (R f) (phase_lv f) (phase_lv0 f) (phase_s f)
                      (Datatypes.S na) f M.empty Hf (RI_empty _ f) (back0_refl f)) as (B1 & B2 & _ & _ & _).
        destruct (block _ _ _ _ _ _ _ _ _) as [f' [|]]; cbn [fst snd] in *.
        + specialize (IH f' B1). destruct (phases _ _ _ _ _ _ _ _ _) as [f'' cut | f'' |]; [| | exact IH].
          * destruct IH as (H1 & H2 & H3 & H4 & H5). repeat (split; [assumption |]). exact (W.leb_trans _ _ _ B2 H5).
          * destruct IH as [H1 H5]. split; [exact H1 | exact (W.leb_trans _ _ _ B2 H5)].
        + split; [exact B1 | exact B2].
      - assert (Hcut : search visits vs wt nb f s t = Cut (map snd (visits vs (R f) s t))).
        { unfold search. cbv zeta. rewrite E. reflexivity. }
        destruct (round_cut vs succs wt Hvs Hsnd Hcl Hwt visits Hv s t Hs f _ Hf Hcut) as [H1 H2].
        split; [exact Hf |]. split; [exact H1 |]. split; [exact H2 |].
        split; [exact (proj1 (proj2 (proj2 (search_cut vs succs wt Hvs Hsnd Hcl visits Hv s t Hs f _ Hcut)))) |].
        apply N.GF.leb_refl.
    Qed.

    (** Each phase takes [t] farther from [s], which is less than [length
        vs] edges from it: so that many phases are enough. *)
    Lemma phases_total fuel : forall f, feasible f -> 0 < fuel ->
      (forall k, at_dist (R f) s t k -> length vs - k < fuel) ->
      match phases visits vs wt nb na s t fuel f with Stopped _ => False | _ => True end.
    Proof.
      induction fuel as [| n IH]; intros f Hf L0 Hk; [lia |]. cbn [phases].
      destruct (existsb _ _) eqn:E; [| exact I].
      assert (Ht : In t (map snd (visits vs (R f) s t))).
      { apply existsb_exists in E as ([p x] & Hx & Ex). cbn in Ex. apply same_spec in Ex. subst x.
        apply in_map_iff. exists (p, t). split; [reflexivity | exact Hx]. }
      destruct (proj2 (phase_levels f) t Ht) as [k Fk].
      pose proof (phase_lv0 f t k Fk) as Dk.
      pose proof (at_dist_lt (R f) vs (Rok f) s t k Hs Dk) as Lk.
      pose proof (Hk k Dk) as Lkn.
      pose proof (block_spec (levels (visits vs (R f) s t)) (R f) (phase_lv f) (phase_lv0 f) (phase_s f)
                    (Datatypes.S na) f M.empty Hf (RI_empty _ f) (back0_refl f)) as (B1 & _ & B3 & B4 & B5).
      pose proof (count_le (levels (visits vs (R f) s t)) f) as Lc.
      destruct (block _ _ _ _ _ _ _ _ _) as [f' b]; cbn [fst snd] in *.
      rewrite (B5 ltac:(lia)) in B4 |- *.
      apply IH; [exact B1 | lia |]. intros k' Dk'.
      assert (Le : k <= k') by exact (dist_grows (R f) (R f') s t B3 k k' Dk (proj1 Dk')).
      assert (Ne : k <> k').
      { intros <-. apply (B4 eq_refl). exact (end_walk f f' k Dk Ht B3 s t k (proj1 Dk') eq_refl 0 (rw_nil _ s) eq_refl). }
      lia.
    Qed.
    End Phases.
    End Phase.

    (** *** [dinitz] *)

    (** What [dinitz] gives, with a breadth-first search such as
        [Layers.visits]: as [max_flow_spec] (Augmenting.v). *)
    Theorem dinitz_spec visits s t f fuel : visits_ok visits -> levels_ok visits -> closer_ok visits ->
      match dinitz visits vs succs wt s t f fuel with
      | Rejected => s = t \/ ~ In s vs \/ ~ In t vs \/ ~ N.feasible vs (cap wt) s t (fget f)
      | Stopped f' =>
          N.feasible vs (cap wt) s t (fget f') /\ N.value vs s (fget f) <=w N.value vs s (fget f')
      | Maximum f' cut =>
          N.feasible vs (cap wt) s t (fget f') /\ N.value vs s (fget f) <=w N.value vs s (fget f') /\
          N.is_cut s t (in_cut cut) /\ N.value vs s (fget f') = N.cut_cap vs (cap wt) (in_cut cut) /\
          (forall g, N.feasible vs (cap wt) s t g -> N.value vs s g <=w N.value vs s (fget f')) /\
          (forall S', N.is_cut s t S' -> N.cut_cap vs (cap wt) (in_cut cut) <=w N.cut_cap vs (cap wt) S')
      end.
    Proof.
      intros Hv Hl Hc. unfold dinitz. cbv zeta.
      destruct (same s t) eqn:Est; cbn [orb].
      { left. apply same_spec. exact Est. }
      destruct (S.mem s (set_of vs)) eqn:Es; cbn [negb orb].
      2: { right; left. rewrite <- set_of_spec, Es. discriminate. }
      destruct (S.mem t (set_of vs)) eqn:Et; cbn [negb orb].
      2: { right; right; left. rewrite <- set_of_spec, Et. discriminate. }
      destruct (feasibleb vs succs pm wt s t f) eqn:Ef; cbn [negb].
      2: { right; right; right. rewrite <- (feasibleb_spec vs succs wt Hvs Hsnd Hcl Hwt), Ef. discriminate. }
      apply set_of_spec in Es, Et. apply same_false in Est.
      apply (feasibleb_spec vs succs wt Hvs Hsnd Hcl Hwt) in Ef.
      pose proof (phases_spec s t Es Est visits Hv Hl Hc fuel f Ef) as H.
      destruct (phases _ _ _ _ _ _ _ _ _) as [f' cut | f' |]; [| exact H | contradiction].
      destruct H as (H1 & H2 & H3 & _ & H5).
      split; [exact H1 |]. split; [exact H5 |]. split; [exact H2 |]. split; [| split].
      - exact (N.cut_certificate vs (cap wt) s t Hvs Es (fget f') _ H1 H2 H3).
      - intros g Hg. exact (N.certificate_max vs (cap wt) s t Hvs Es (fget f') _ H1 H2 H3 g Hg).
      - exact (N.certificate_min_cut vs (cap wt) s t Hvs Es (fget f') _ H1 H2 H3).
    Qed.

    (** With at least [length vs] phases, [dinitz] never runs out of them. *)
    Theorem dinitz_total visits s t f fuel : visits_ok visits -> levels_ok visits -> closer_ok visits ->
      length vs <= fuel ->
      match dinitz visits vs succs wt s t f fuel with Stopped _ => False | _ => True end.
    Proof.
      intros Hv Hl Hc Hfuel. unfold dinitz. cbv zeta.
      destruct (same s t) eqn:Est; cbn [orb]; [exact I |].
      destruct (S.mem s (set_of vs)) eqn:Es; cbn [negb orb]; [| exact I].
      destruct (S.mem t (set_of vs)) eqn:Et; cbn [negb orb]; [| exact I].
      destruct (feasibleb vs succs pm wt s t f) eqn:Ef; cbn [negb]; [| exact I].
      apply set_of_spec in Es, Et. apply same_false in Est.
      apply (feasibleb_spec vs succs wt Hvs Hsnd Hcl Hwt) in Ef.
      assert (Lv : 0 < length vs).
      { destruct (in_split _ _ Es) as (l1 & l2 & E). rewrite E, length_app. cbn. lia. }
      apply (phases_total s t Es Est visits Hv Hl Hc fuel f Ef); [lia |].
      intros k Hk. destruct k as [| k]; [exfalso; exact (Est (rwalk_zero _ _ _ (proj1 Hk))) | lia].
    Qed.
  End Net.
End DinitzLaws.
