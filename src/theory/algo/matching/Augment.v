(** * Augmenting paths, and Hall's theorem

    [saturate vs succs ls] looks for a matching that saturates [ls]
    (Bipartite.v), with one vertex of [ls] at a time: it searches from it for
    an {e augmenting path}, which alternates edges out of the matching and
    pairs in it, and ends at a vertex that no pair has on its right yet.
    Turning each edge of the path into a pair, and dropping the pairs on the
    path, gives a matching with one more vertex of [ls] in it.

    The search is depth-first, from a vertex [u] of [ls]: if a successor of
    [u] not seen yet is on the right of no pair, the path ends there. Else,
    through each successor [r] of [u] not seen yet, paired with [z], the
    search goes on from [z], which takes another successor if it can. A
    vertex [r] is seen once at most, in one search.

    When the search from [u] finds no path, the successors that it saw,
    [t], are each paired, and their partners, with [u], make [s]: each
    vertex of [s] had all its successors seen, in [t] then, and [s] has one
    vertex more than [t]. So [s] and [t] are [deficient]: they break Hall's
    condition, and [saturate] gives them back.

    - [Augment] is the code, extracted to OCaml.
    - [AugmentLaws] proves it, for every graph that keeps the laws of its
      view:
      - [saturate_matching]: [inl ms] is a matching that saturates [ls],
        with only vertices of [ls] on the left;
      - [saturate_deficient]: [inr (s, t)] is [deficient];
      - [hall_theorem]: Hall's theorem: a matching saturates [ls] exactly
        when Hall's condition holds on [ls]. One way is [matching_hall]
        (Bipartite.v); the other is [saturate], which cannot then give
        [inr];
      - [hall_spec]: so [hall], which runs [saturate], decides Hall's
        condition.

    The search from [u] has a depth of one more than the number of the
    vertices at most, as each step sees a new successor: [fuel] is as long
    as that, and is never used up. Time: [O(n (n + m) log n)] for [n]
    vertices and [m] edges, with sets and maps that take [O(log n)]: one
    search for each vertex of [ls], through each edge once at most. *)

From Stdlib Require Import List Bool Arith Lia Permutation.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.matching Require Export Bipartite.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** With sets [S] of vertices, and maps [M] from them. A matching is kept as
    a map from each right vertex to its partner on the left. *)
Module Augment (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** What a search gives: [inl m], the matching with one more pair, or
      [inr seen], the vertices it saw. (A sum, not a type of its own: the
      proofs' copy of this module has to give the same type.) *)
  Notation found := (M.t S.elt + S.t)%type.

  (** [scan try m u rs seen]: through each vertex [r] of [rs] not in
      [seen], an augmenting path from [u] that starts with [u -> r], with
      [try] to search from the partner of [r]. *)
  Fixpoint scan (try : M.t S.elt -> S.t -> S.elt -> option found) (m : M.t S.elt)
      (u : S.elt) (rs : list S.elt) (seen : S.t) : option found :=
    match rs with
    | []      => Some (inr seen)
    | r :: rs =>
      if S.mem r seen then scan try m u rs seen
      else match M.find_opt r m with
           | None   => Some (inl (M.add r u m))
           | Some z =>
             match try (M.remove r m) (S.add r seen) z with
             | Some (inl m') => Some (inl (M.add r u m'))
             | Some (inr seen') => scan try m u rs seen'
             | None => None
             end
           end
    end.

  (** [free_succ m seen rs]: a vertex of [rs] not in [seen] that no pair has
      on its right, if there is one: the shortest path. *)
  Fixpoint free_succ (m : M.t S.elt) (seen : S.t) (rs : list S.elt) : option S.elt :=
    match rs with
    | []      => None
    | r :: rs =>
      if S.mem r seen then free_succ m seen rs
      else match M.find_opt r m with
           | None   => Some r
           | Some _ => free_succ m seen rs
           end
    end.

  (** [search succs fuel m seen u]: an augmenting path from [u], through
      vertices not in [seen]: to a successor that no pair has on its right,
      if there is one, else through each successor in turn. [fuel] is as
      long as the search can still go deep: only its length is used, to show
      that the search ends. [None] when it is used up, which it is not. *)
  Fixpoint search (succs : S.elt -> list S.elt) (fuel : list S.elt) (m : M.t S.elt)
      (seen : S.t) (u : S.elt) : option found :=
    match fuel with
    | []        => None
    | _ :: fuel =>
      match free_succ m seen (succs u) with
      | Some r => Some (inl (M.add r u m))
      | None   => scan (search succs fuel) m u (succs u) seen
      end
    end.

  (** The partners of the vertices [rs] in [m]. *)
  Definition partners (m : M.t S.elt) (rs : list S.elt) : list S.elt :=
    flat_map (fun r => match M.find_opt r m with Some z => [z] | None => [] end) rs.

  (** The set of [xs]. *)
  Definition set_of (xs : list S.elt) : S.t := fold_left (fun s x => S.add x s) xs S.empty.

  (** [assign vset vs succs ls m matched]: [m], with a pair for each vertex of
      [ls] that is not in [matched], the vertices that [m] has on the left;
      or two lists that break Hall's condition. [vset] is the set of the
      vertices [vs]. *)
  Fixpoint assign (vset : S.t) (vs : list S.elt) (succs : S.elt -> list S.elt)
      (ls : list S.elt) (m : M.t S.elt) (matched : S.t)
      : M.t S.elt + (list S.elt * list S.elt) :=
    match ls with
    | []      => inl m
    | l :: ls =>
      if S.mem l matched then assign vset vs succs ls m matched
      else if S.mem l vset then
        match search succs (l :: vs) m S.empty l with
        | Some (inl m') => assign vset vs succs ls m' (S.add l matched)
        | Some (inr seen) =>
          let rs := S.elements seen in inr (l :: partners m rs, rs)
        | None => inr ([l], [])
        end
      else inr ([l], [])
    end.

  (** [saturate vs succs ls]: in the graph with the vertices [vs] and the
      successors [succs], [inl ms], a matching that saturates [ls], each
      pair [(l, r)] from [l] in [ls] to [r]; or [inr (s, t)], vertices [s]
      of [ls] whose successors are all in [t], which is shorter. *)
  Definition saturate (vs : list S.elt) (succs : S.elt -> list S.elt) (ls : list S.elt)
      : list (S.elt * S.elt) + (list S.elt * list S.elt) :=
    match assign (set_of vs) vs succs ls M.empty S.empty with
    | inl m => inl (map (fun b => (snd b, fst b)) (M.bindings m))
    | inr w => inr w
    end.

  (** [hall vs succs ls]: whether Hall's condition holds on [ls]. *)
  Definition hall (vs : list S.elt) (succs : S.elt -> list S.elt) (ls : list S.elt) : bool :=
    match saturate vs succs ls with inl _ => true | inr _ => false end.
End Augment.

(** ** It is right *)

Module AugmentLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include Augment S M.
  Module SF := SetFacts S.

  (** *** Sets and maps *)

  (* The number of elements of a set. *)
  Definition card (s : S.t) : nat := length (S.elements s).

  Lemma card_sub s s' : (forall x, S.mem x s = true -> S.mem x s' = true) -> card s <= card s'.
  Proof.
    intro H. unfold card. apply NoDup_incl_length; [apply S.elements_nodup |].
    intros x Hx. apply S.elements_spec, H, S.elements_spec, Hx.
  Qed.

  Lemma card_add x s : S.mem x s = false -> card (S.add x s) = S (card s).
  Proof.
    intro Hx. unfold card. change (S (length (S.elements s))) with (length (x :: S.elements s)).
    apply Permutation_length, NoDup_Permutation; [apply S.elements_nodup | |].
    - constructor; [| apply S.elements_nodup]. rewrite S.elements_spec, Hx. discriminate.
    - intro y. rewrite S.elements_spec, S.mem_add. cbn. rewrite S.elements_spec. intuition.
  Qed.

  Lemma set_of_spec xs x : S.mem x (set_of xs) = true <-> In x xs.
  Proof.
    unfold set_of. enough (H : forall s, S.mem x (fold_left (fun s x => S.add x s) xs s) = true <->
                                         S.mem x s = true \/ In x xs).
    { rewrite H, S.mem_empty. intuition discriminate. }
    induction xs as [| y xs IH]; intro s; cbn [fold_left In].
    - intuition.
    - rewrite IH, S.mem_add. intuition.
  Qed.

  Lemma find_add k k' (v : S.elt) m :
    M.find_opt k (M.add k' v m) = if SF.eq_dec k k' then Some v else M.find_opt k m.
  Proof. destruct (SF.eq_dec k k') as [-> | Hne]; [apply M.find_add_eq | now apply M.find_add_neq]. Qed.

  Lemma find_remove k k' (m : M.t S.elt) :
    M.find_opt k (M.remove k' m) = if SF.eq_dec k k' then None else M.find_opt k m.
  Proof. destruct (SF.eq_dec k k') as [-> | Hne]; [apply M.find_remove_eq | now apply M.find_remove_neq]. Qed.

  (* With its keys once each, and no value at two keys, a list of bindings
     has its values once each. *)
  Lemma nodup_values (bs : list (S.elt * S.elt)) : NoDup (map fst bs) ->
    (forall k k' v, In (k, v) bs -> In (k', v) bs -> k = k') -> NoDup (map snd bs).
  Proof.
    induction bs as [| [k v] bs IH]; cbn; intros Hn Hi; [constructor |].
    inversion Hn as [| ? ? Hk Hn']; subst. constructor.
    - intro Hv. apply in_map_iff in Hv as ([k' v'] & E & Hin). cbn in E. subst v'.
      rewrite (Hi k k' v (or_introl eq_refl) (or_intror Hin)) in Hk.
      apply Hk, in_map_iff. exists (k', v). auto.
    - apply IH; [exact Hn' |]. intros a b c Ha Hb. exact (Hi a b c (or_intror Ha) (or_intror Hb)).
  Qed.

  Lemma in_partners m rs z : In z (partners m rs) <-> exists r, In r rs /\ M.find_opt r m = Some z.
  Proof.
    unfold partners. rewrite in_flat_map. split.
    - intros (r & Hr & Hz). destruct (M.find_opt r m) as [z' |] eqn:E; [| destruct Hz].
      destruct Hz as [<- | []]. eauto.
    - intros (r & Hr & E). exists r. rewrite E. split; [exact Hr | now left].
  Qed.

  Lemma partners_length m rs : (forall r, In r rs -> M.find_opt r m <> None) ->
    length (partners m rs) = length rs.
  Proof.
    induction rs as [| r rs IH]; intro H; [reflexivity |]. cbn.
    destruct (M.find_opt r m) as [z |] eqn:E.
    - cbn. f_equal. apply IH. intros x Hx. apply H. now right.
    - exfalso. exact (H r (or_introl eq_refl) E).
  Qed.

  Lemma partners_nodup m rs :
    (forall r r' l, M.find_opt r m = Some l -> M.find_opt r' m = Some l -> r = r') ->
    NoDup rs -> NoDup (partners m rs).
  Proof.
    intro Hi. induction rs as [| r rs IH]; intro Hn; [constructor |].
    inversion Hn as [| ? ? Hr Hn']; subst. cbn.
    destruct (M.find_opt r m) as [z |] eqn:E; [cbn | exact (IH Hn')].
    constructor; [| exact (IH Hn')].
    intro Hz. apply in_partners in Hz as (r' & Hr' & E'). rewrite (Hi r r' z E E') in Hr. contradiction.
  Qed.

  (** *** The search *)

  Section Correct.
    Context {G : Type} {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Variable (g : G).
    Hypothesis Hwf : wf g.

    (* [m], from right to left, is a matching of [g]. *)
    Definition valid (m : M.t S.elt) : Prop :=
      (forall r l, M.find_opt r m = Some l -> edge g l r) /\
      (forall r r' l, M.find_opt r m = Some l -> M.find_opt r' m = Some l -> r = r').

    (* [l] is on the left of a pair of [m]. *)
    Definition in_range (m : M.t S.elt) (l : S.elt) : Prop := exists r, M.find_opt r m = Some l.

    Definition sub (s s' : S.t) : Prop := forall x, S.mem x s = true -> S.mem x s' = true.

    Definition in_graph (s : S.t) : Prop := forall x, S.mem x s = true -> vertex g x.

    Lemma card_graph s : in_graph s -> card s <= length (vertices g).
    Proof.
      intro H. unfold card. apply NoDup_incl_length; [apply S.elements_nodup |].
      intros x Hx. apply H, S.elements_spec, Hx.
    Qed.

    Lemma valid_remove m r : valid m -> valid (M.remove r m).
    Proof.
      intros [He Hi]. split.
      - intros x l E. rewrite find_remove in E. destruct (SF.eq_dec x r); [discriminate | exact (He x l E)].
      - intros x x' l E E'. rewrite find_remove in E, E'.
        destruct (SF.eq_dec x r); [discriminate |]. destruct (SF.eq_dec x' r); [discriminate |].
        exact (Hi x x' l E E').
    Qed.

    Lemma range_remove m r z l : valid m -> M.find_opt r m = Some z ->
      in_range (M.remove r m) l <-> in_range m l /\ l <> z.
    Proof.
      intros [_ Hi] Ez. split.
      - intros [x E]. rewrite find_remove in E. destruct (SF.eq_dec x r) as [| Hx]; [discriminate |].
        split; [exists x; exact E |]. intros ->. exact (Hx (Hi x r z E Ez)).
      - intros [[x E] Hl]. exists x. rewrite find_remove. destruct (SF.eq_dec x r) as [-> | _]; [congruence | exact E].
    Qed.

    Lemma valid_add m r u : valid m -> ~ in_range m u -> edge g u r -> valid (M.add r u m).
    Proof.
      intros [He Hi] Hu Hur. split.
      - intros x l E. rewrite find_add in E. destruct (SF.eq_dec x r) as [-> | _].
        + injection E as <-. exact Hur.
        + exact (He x l E).
      - intros x x' l E E'. rewrite find_add in E, E'.
        destruct (SF.eq_dec x r) as [-> | Hx], (SF.eq_dec x' r) as [-> | Hx']; [reflexivity | | |].
        + injection E as <-. exfalso. apply Hu. exists x'. exact E'.
        + injection E' as <-. exfalso. apply Hu. exists x. exact E.
        + exact (Hi x x' l E E').
    Qed.

    Lemma range_add m r u l : M.find_opt r m = None ->
      in_range (M.add r u m) l <-> in_range m l \/ l = u.
    Proof.
      intro Er. split.
      - intros [x E]. rewrite find_add in E. destruct (SF.eq_dec x r) as [_ | _].
        + injection E as <-. now right.
        + left. exists x. exact E.
      - intros [[x E] | ->].
        + exists x. rewrite find_add. destruct (SF.eq_dec x r) as [-> | _]; [congruence | exact E].
        + exists r. apply M.find_add_eq.
    Qed.

    Lemma free_succ_spec m seen rs r : free_succ m seen rs = Some r ->
      In r rs /\ S.mem r seen = false /\ M.find_opt r m = None.
    Proof.
      induction rs as [| x rs IH]; cbn; [discriminate |].
      destruct (S.mem x seen) eqn:Hx.
      - intro E. destruct (IH E) as (H1 & H2 & H3). auto.
      - destruct (M.find_opt x m) as [z |] eqn:Ez.
        + intro E. destruct (IH E) as (H1 & H2 & H3). auto.
        + intro E. injection E as <-. auto.
    Qed.

    (* What a search from [u] gives, from [m] and [seen]: a matching with
       [u] too, the same at each vertex of [seen]; or the vertices it saw,
       which hold the successors of [u], and those of the partner of each
       one it saw. *)
    Definition post (m : M.t S.elt) (seen : S.t) (u : S.elt) (res : option found) : Prop :=
      match res with
      | None => False
      | Some (inl m') =>
        valid m' /\ (forall l, in_range m' l <-> in_range m l \/ l = u) /\
        (forall x, S.mem x seen = true -> M.find_opt x m' = M.find_opt x m)
      | Some (inr seen') =>
        sub seen seen' /\ in_graph seen' /\ (forall y, In y (succs g u) -> S.mem y seen' = true) /\
        (forall r, S.mem r seen' = true -> S.mem r seen = false ->
           exists z, M.find_opt r m = Some z /\ forall y, In y (succs g z) -> S.mem y seen' = true)
      end.

    Lemma search_spec fuel : forall m seen u, valid m -> ~ in_range m u -> vertex g u ->
      in_graph seen -> length (vertices g) < length fuel + card seen ->
      post m seen u (search (succs g) fuel m seen u).
    Proof.
      induction fuel as [| f fuel IH]; intros m seen u Hv Hu Hvu Hg Hlen.
      { cbn in Hlen. pose proof (card_graph seen Hg). lia. }
      cbn [search].
      destruct (free_succ m seen (succs g u)) as [r |] eqn:Ef.
      { (* a successor that no pair has *)
        apply free_succ_spec in Ef as (Hru & Hr & Er). cbn. split; [| split].
        - apply valid_add; [exact Hv | exact Hu | split; [exact Hvu | exact Hru]].
        - intro l. exact (range_add m r u l Er).
        - intros x Hx. apply M.find_add_neq. intros ->. congruence. }
      assert (Hscan : forall rs seen1, (forall y, In y rs -> In y (succs g u)) -> sub seen seen1 ->
        in_graph seen1 -> (forall y, In y (succs g u) -> ~ In y rs -> S.mem y seen1 = true) ->
        (forall r, S.mem r seen1 = true -> S.mem r seen = false ->
           exists z, M.find_opt r m = Some z /\ forall y, In y (succs g z) -> S.mem y seen1 = true) ->
        post m seen u (scan (search (succs g) fuel) m u rs seen1)).
      2:{ apply Hscan; [intros y Hy; exact Hy | intros x Hx; exact Hx | exact Hg |
            intros y Hy Hn; contradiction | intros x Hx Hx'; rewrite Hx in Hx'; discriminate]. }
      induction rs as [| r rs IHrs]; intros seen1 Hrs Hsub Hg1 Hdone Hpart; cbn [scan].
      { cbn. split; [exact Hsub |]. split; [exact Hg1 |]. split; [| exact Hpart].
        intros y Hy. apply Hdone; [exact Hy | intros []]. }
      assert (Hru : In r (succs g u)) by (apply Hrs; now left).
      destruct (S.mem r seen1) eqn:Hr1.
      { apply IHrs; auto.
        - intros y Hy. apply Hrs. now right.
        - intros y Hy Hn. destruct (SF.eq_dec y r) as [-> | Hne]; [exact Hr1 |].
          apply Hdone; [exact Hy |]. intros [E | E]; [congruence | contradiction]. }
      assert (Hseen : forall x, S.mem x seen = true -> x <> r).
      { intros x Hx ->. rewrite (Hsub r Hx) in Hr1. discriminate. }
      destruct (M.find_opt r m) as [z |] eqn:Er.
      2:{ cbn. split; [| split].
          - apply valid_add; [exact Hv | exact Hu | split; [exact Hvu | exact Hru]].
          - intro l. exact (range_add m r u l Er).
          - intros x Hx. apply M.find_add_neq. exact (Hseen x Hx). }
      assert (Hvz : vertex g z) by exact (edge_vertex_l g z r (proj1 Hv r z Er)).
      assert (Hzr : ~ in_range (M.remove r m) z).
      { intro H. apply (range_remove m r z z Hv Er) in H. destruct H as [_ H]. now apply H. }
      assert (Hg2 : in_graph (S.add r seen1)).
      { intros x Hx. apply S.mem_add in Hx as [-> | Hx]; [| exact (Hg1 x Hx)].
        exact (succs_closed g u r Hwf Hvu Hru). }
      assert (Hlen2 : length (vertices g) < length fuel + card (S.add r seen1)).
      { rewrite (card_add r seen1 Hr1). pose proof (card_sub seen seen1 Hsub). cbn in Hlen. lia. }
      pose proof (IH (M.remove r m) (S.add r seen1) z (valid_remove m r Hv) Hzr Hvz Hg2 Hlen2) as Hpost.
      destruct (search (succs g) fuel (M.remove r m) (S.add r seen1) z) as [[m' | seen2] |];
        [| | destruct Hpost].
      - (* a path through [r] *)
        destruct Hpost as (Hv' & Hrange & Hframe).
        assert (Er' : M.find_opt r m' = None).
        { rewrite Hframe by (apply S.mem_add; now left). apply M.find_remove_eq. }
        assert (Hrange' : forall l, in_range m' l <-> in_range m l).
        { intro l. rewrite Hrange, (range_remove m r z l Hv Er). split.
          - intros [[H _] | ->]; [exact H | exists r; exact Er].
          - intro H. destruct (SF.eq_dec l z) as [-> | Hne]; [now right | now left]. }
        cbn. split; [| split].
        + apply valid_add; [exact Hv' | rewrite Hrange'; exact Hu | split; [exact Hvu | exact Hru]].
        + intro l. rewrite (range_add m' r u l Er'), Hrange'. reflexivity.
        + intros x Hx. rewrite M.find_add_neq by exact (Hseen x Hx).
          rewrite Hframe by (apply S.mem_add; right; exact (Hsub x Hx)).
          rewrite find_remove. destruct (SF.eq_dec x r) as [E | _]; [exfalso; exact (Hseen x Hx E) | reflexivity].
      - (* no path through [r]: the next successor *)
        destruct Hpost as (Hsub2 & Hg2' & Hz & Hpart2).
        assert (Hsub12 : sub seen1 seen2) by (intros x Hx; apply Hsub2, S.mem_add; now right).
        assert (Hr2 : S.mem r seen2 = true) by (apply Hsub2, S.mem_add; now left).
        apply IHrs.
        + intros y Hy. apply Hrs. now right.
        + intros x Hx. exact (Hsub12 x (Hsub x Hx)).
        + exact Hg2'.
        + intros y Hy Hn. destruct (SF.eq_dec y r) as [-> | Hne]; [exact Hr2 |].
          apply Hsub12, Hdone; [exact Hy |]. intros [E | E]; [congruence | contradiction].
        + intros x Hx Hx0. destruct (S.mem x (S.add r seen1)) eqn:Hx1.
          * apply S.mem_add in Hx1 as [-> | Hx1].
            -- exists z. split; [exact Er | exact Hz].
            -- destruct (Hpart x Hx1 Hx0) as (z' & E' & Hz'). exists z'. split; [exact E' |].
               intros y Hy. exact (Hsub12 y (Hz' y Hy)).
          * destruct (Hpart2 x Hx Hx1) as (z' & E' & Hz'). exists z'. split; [| exact Hz'].
            rewrite find_remove in E'. destruct (SF.eq_dec x r) as [-> | _]; [discriminate | exact E'].
    Qed.

    (** *** All of [ls] *)

    Lemma assign_spec ls0 : forall ls m matched, incl ls ls0 -> valid m ->
      (forall l, in_range m l <-> S.mem l matched = true) ->
      (forall l, S.mem l matched = true -> In l ls0) ->
      match assign (set_of (vertices g)) (vertices g) (succs g) ls m matched with
      | inl m' => valid m' /\ forall l, in_range m' l <-> S.mem l matched = true \/ In l ls
      | inr (s, t) => deficient g ls0 s t
      end.
    Proof.
      induction ls as [| l ls IH]; intros m matched Hls Hv Hrange Hm0; cbn [assign].
      { split; [exact Hv |]. intro l. rewrite Hrange. cbn. intuition. }
      assert (Hl0 : In l ls0) by (apply Hls; now left).
      assert (Hls' : incl ls ls0) by (intros x Hx; apply Hls; now right).
      destruct (S.mem l matched) eqn:Hlm.
      { pose proof (IH m matched Hls' Hv Hrange Hm0) as H.
        destruct (assign _ _ _ ls m matched) as [m' | [s t]]; [| exact H].
        destruct H as [Hv' Hr']. split; [exact Hv' |]. intro x. rewrite Hr'. cbn.
        split; [intuition | intros [H | [-> | H]]; auto]. }
      assert (Hnot : ~ in_range m l) by (rewrite Hrange, Hlm; discriminate).
      destruct (S.mem l (set_of (vertices g))) eqn:Hlv.
      2:{ (* [l] is not a vertex: it has no successor *)
          split; [repeat constructor; intros [] |]. split; [intros x [<- | []]; exact Hl0 |].
          split; [constructor |]. split; [| cbn; lia].
          intros x y [<- | []] [Hx _]. apply set_of_spec in Hx. congruence. }
      apply set_of_spec in Hlv.
      assert (Hg0 : in_graph S.empty) by (intros x Hx; rewrite S.mem_empty in Hx; discriminate).
      assert (Hlen : length (vertices g) < length (l :: vertices g) + card S.empty).
      { cbn. lia. }
      pose proof (search_spec (l :: vertices g) m S.empty l Hv Hnot Hlv Hg0 Hlen) as Hpost.
      destruct (search (succs g) (l :: vertices g) m S.empty l) as [[m' | seen] |]; [| | destruct Hpost].
      - (* a path: [l] is matched *)
        destruct Hpost as (Hv' & Hr' & _).
        assert (Hrange' : forall x, in_range m' x <-> S.mem x (S.add l matched) = true).
        { intro x. rewrite Hr', Hrange, S.mem_add. intuition. }
        assert (Hm0' : forall x, S.mem x (S.add l matched) = true -> In x ls0).
        { intros x Hx. apply S.mem_add in Hx as [-> | Hx]; [exact Hl0 | exact (Hm0 x Hx)]. }
        pose proof (IH m' (S.add l matched) Hls' Hv' Hrange' Hm0') as H.
        destruct (assign _ _ _ ls m' _) as [m'' | [s t]]; [| exact H].
        destruct H as [Hv'' Hr'']. split; [exact Hv'' |]. intro x. rewrite Hr'', S.mem_add. cbn. intuition.
      - (* no path: [l] and the partners of what the search saw *)
        destruct Hpost as (_ & _ & Hl & Hpart).
        assert (Hpart' : forall r, In r (S.elements seen) ->
                  exists z, M.find_opt r m = Some z /\ forall y, In y (succs g z) -> S.mem y seen = true).
        { intros r Hr. apply S.elements_spec in Hr. apply (Hpart r Hr). apply S.mem_empty. }
        split; [| split; [| split; [apply S.elements_nodup | split]]].
        + constructor.
          * intro H. apply in_partners in H as (r & _ & E). apply Hnot. exists r. exact E.
          * apply partners_nodup; [exact (proj2 Hv) | apply S.elements_nodup].
        + intros x [<- | Hx]; [exact Hl0 |]. apply in_partners in Hx as (r & _ & E).
          apply Hm0, Hrange. exists r. exact E.
        + intros x y [<- | Hx] [_ Hxy]; apply S.elements_spec.
          * exact (Hl y Hxy).
          * apply in_partners in Hx as (r & Hr & E). destruct (Hpart' r Hr) as (z & Ez & Hz).
            rewrite E in Ez. injection Ez as <-. exact (Hz y Hxy).
        + assert (Hp : length (partners m (S.elements seen)) = length (S.elements seen)).
          { apply partners_length. intros r Hr. destruct (Hpart' r Hr) as (z & Ez & _). congruence. }
          change (length (S.elements seen) < S (length (partners m (S.elements seen)))). lia.
    Qed.

    (** *** The theorems *)

    Lemma in_swap (bs : list (S.elt * S.elt)) l r :
      In (l, r) (map (fun b => (snd b, fst b)) bs) <-> In (r, l) bs.
    Proof.
      rewrite in_map_iff. split.
      - intros ([a b] & E & H). cbn in E. injection E as -> ->. exact H.
      - intro H. exists (r, l). auto.
    Qed.

    (** [inl ms] is a matching that saturates [ls], and has only vertices of
        [ls] on the left. *)
    Theorem saturate_matching ls ms : saturate (vertices g) (succs g) ls = inl ms ->
      matching g ms /\ saturates ms ls /\ incl (map fst ms) ls.
    Proof.
      unfold saturate. intro E.
      assert (Hv0 : valid M.empty).
      { split; intros *; rewrite M.find_empty; discriminate. }
      assert (Hr0 : forall l, in_range M.empty l <-> S.mem l S.empty = true).
      { intro l. rewrite S.mem_empty. split; [intros [r Er]; rewrite M.find_empty in Er |]; discriminate. }
      assert (Hm0 : forall l, S.mem l S.empty = true -> In l ls) by (intros l Hl; rewrite S.mem_empty in Hl; discriminate).
      pose proof (assign_spec ls ls M.empty S.empty (incl_refl ls) Hv0 Hr0 Hm0) as H.
      destruct (assign _ _ _ ls M.empty S.empty) as [m | w]; [| discriminate].
      injection E as <-. destruct H as [[He Hi] Hr].
      assert (Hfind : forall l r, In (l, r) (map (fun b => (snd b, fst b)) (M.bindings m)) <->
                                  M.find_opt r m = Some l).
      { intros l r. rewrite in_swap. apply M.bindings_spec. }
      split; [split | split].
      - intros l r Hlr. apply He, Hfind, Hlr.
      - rewrite map_map. cbn. apply nodup_values; [apply M.bindings_nodup |].
        intros k k' v Hk Hk'. apply M.bindings_spec in Hk, Hk'. exact (Hi k k' v Hk Hk').
      - rewrite map_map. cbn. apply M.bindings_nodup.
      - intros l Hl. assert (H : in_range m l) by (apply Hr; now right).
        destruct H as [r Er]. exists r. apply Hfind, Er.
      - intros l Hl. apply in_map_iff in Hl as ([l' r] & E & Hlr). cbn in E. subst l'.
        apply Hfind in Hlr. assert (H : in_range m l) by (exists r; exact Hlr).
        apply Hr in H as [H | H]; [rewrite S.mem_empty in H; discriminate | exact H].
    Qed.

    (** [inr (s, t)]: [s] and [t] break Hall's condition. *)
    Theorem saturate_deficient ls s t : saturate (vertices g) (succs g) ls = inr (s, t) ->
      deficient g ls s t.
    Proof.
      unfold saturate. intro E.
      assert (Hv0 : valid M.empty).
      { split; intros *; rewrite M.find_empty; discriminate. }
      assert (Hr0 : forall l, in_range M.empty l <-> S.mem l S.empty = true).
      { intro l. rewrite S.mem_empty. split; [intros [r Er]; rewrite M.find_empty in Er |]; discriminate. }
      assert (Hm0 : forall l, S.mem l S.empty = true -> In l ls) by (intros l Hl; rewrite S.mem_empty in Hl; discriminate).
      pose proof (assign_spec ls ls M.empty S.empty (incl_refl ls) Hv0 Hr0 Hm0) as H.
      destruct (assign _ _ _ ls M.empty S.empty) as [m | w]; [discriminate |].
      injection E as ->. exact H.
    Qed.

    (** Hall's theorem: a matching saturates [ls] exactly when Hall's
        condition holds on [ls]. *)
    Theorem hall_theorem ls : hall_condition g ls <-> exists ms, matching g ms /\ saturates ms ls.
    Proof.
      split.
      - intro Hh. destruct (saturate (vertices g) (succs g) ls) as [ms | [s t]] eqn:E.
        + destruct (saturate_matching ls ms E) as (Hm & Hs & _). eauto.
        + destruct (saturate_deficient ls s t E) as (Hs & Hsl & _ & Hcov & Hlt).
          pose proof (Hh s t Hs Hsl Hcov). lia.
      - intros (ms & Hm & Hs). exact (matching_hall g ms ls Hm Hs).
    Qed.

    (** [hall] decides Hall's condition. *)
    Theorem hall_spec ls : hall (vertices g) (succs g) ls = true <-> hall_condition g ls.
    Proof.
      rewrite hall_theorem. unfold hall. split.
      - destruct (saturate (vertices g) (succs g) ls) as [ms | w] eqn:E; [| discriminate].
        intros _. destruct (saturate_matching ls ms E) as (Hm & Hs & _). eauto.
      - intros (ms & Hm & Hs). destruct (saturate (vertices g) (succs g) ls) as [ms' | [s t]] eqn:E; [reflexivity |].
        exfalso. exact (deficient_no_matching g ls s t (saturate_deficient ls s t E) ms Hm Hs).
    Qed.
  End Correct.
End AugmentLaws.
