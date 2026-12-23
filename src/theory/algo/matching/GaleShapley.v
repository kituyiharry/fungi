(** * The Gale-Shapley algorithm: a stable matching

    Proposers and acceptors. Each proposer [p] has a list [pref p] of the
    acceptors it would take, the one it likes best first. Each acceptor [a]
    takes some proposers ([acc a p]), and of two it takes, may like one
    better ([better a p q]: [a] likes [p] better than [q]).

    The algorithm: while some proposer is free and has an acceptor left on
    its list, it proposes to the next one, [a], and crosses it off. If [a]
    takes [p] and holds no one, it holds [p]; if it holds [q] and likes [p]
    better, it holds [p] and [q] is free again; else [p] stays free. At the
    end, each acceptor and the proposer it holds are a pair.

    A matching is [stable] when no pair [(p, a)] would rather be together
    than as they are ([blocking]): [p] has [a] on its list and [a] takes
    [p], [p] is free or likes [a] better than its partner, and [a] is free
    or likes [p] better than its partner. How a proposer likes one acceptor
    better than another, [pbetter], is up to whoever states it: it must
    only agree with the order of the lists ([consistent]): no acceptor of
    [pref p] is liked better than one before it. So it may have ties.

    - [GaleShapley] is the code, extracted to OCaml.
    - [GaleShapleyLaws] proves it ([gale_shapley_stable]): if the acceptors
      like better in an order ([better] is transitive and asymmetric), its
      result is a stable matching: each proposer is in one pair at most,
      and each acceptor too; a pair is a proposer of [ps] with an acceptor
      of its list that takes it; and no pair blocks it.

    Why it is right. An acceptor only trades up: who it holds, it likes as
    well as everyone it turned down or let go, or better. And a proposer
    goes down its list: each acceptor it has crossed off holds someone it
    likes as well or better, or does not take it ([inv_reject]). At the
    end, a proposer has crossed off every acceptor it likes better than its
    partner, as the list is in its order, or all of them, if it is free. So
    none of these likes it better than who it holds.

    Each step crosses an acceptor off a list, or a proposer with nothing
    left on its list off the free ones: [fuel] is as long as the lists and
    the proposers, and is never used up. Time: [O(L log n)] for [L]
    acceptors on all lists, with maps that take [O(log n)] and [better]
    that takes [O(1)]. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** What a stable matching is *)

Section Stable.
  Context {V : Type}.
  Variables (ps : list V) (pref : V -> list V) (acc : V -> V -> bool)
            (pbetter : V -> V -> V -> Prop) (better : V -> V -> V -> bool).

  (** [(p, a)] block [ms]: they take each other, and each is free or likes
      the other better than its partner. *)
  Definition blocking (ms : list (V * V)) (p a : V) : Prop :=
    In p ps /\ In a (pref p) /\ acc a p = true /\
    (forall m, In (p, m) ms -> pbetter p a m) /\
    (forall q, In (q, a) ms -> better a p q = true).

  (** [ms], pairs [(p, a)] of a proposer and an acceptor, is a stable
      matching. *)
  Record stable (ms : list (V * V)) : Prop := {
    stable_proposer : forall p a, In (p, a) ms -> In p ps;
    stable_pref     : forall p a, In (p, a) ms -> In a (pref p);
    stable_acc      : forall p a, In (p, a) ms -> acc a p = true;
    stable_left     : NoDup (map fst ms);
    stable_right    : NoDup (map snd ms);
    stable_none     : forall p a, ~ blocking ms p a
  }.

  (** The lists are in the order of [pbetter]: none of [pref p] is liked
      better than one before it. *)
  Definition consistent : Prop :=
    forall p l1 l2 x y, pref p = l1 ++ l2 -> In y l1 -> In x l2 -> ~ pbetter p x y.
End Stable.

(** ** The code *)

(** With sets [S] of vertices, and maps [M] from them. *)
Module GaleShapley (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** [run acc better fuel free next holds]: the proposers [free] propose,
      each to the first acceptor of its list in [next], until none is free.
      [holds] has the proposer each acceptor holds. [fuel] is as long as
      the steps can still be: only its length is used, to show that the
      algorithm ends. *)
  Fixpoint run (acc : S.elt -> S.elt -> bool) (better : S.elt -> S.elt -> S.elt -> bool)
      (fuel free : list S.elt) (next : M.t (list S.elt)) (holds : M.t S.elt) : M.t S.elt :=
    match fuel with
    | []        => holds
    | _ :: fuel =>
      match free with
      | []        => holds
      | p :: free =>
        match M.find_opt p next with
        | Some (a :: rest) =>
          let next := M.add p rest next in
          if acc a p then
            match M.find_opt a holds with
            | None   => run acc better fuel free next (M.add a p holds)
            | Some q =>
              if better a p q then run acc better fuel (q :: free) next (M.add a p holds)
              else run acc better fuel (p :: free) next holds
            end
          else run acc better fuel (p :: free) next holds
        | _ => run acc better fuel free next holds
        end
      end
    end.

  (** [ps], each once. *)
  Definition undup (ps : list S.elt) : list S.elt :=
    rev (snd (fold_left (fun acc p => if S.mem p (fst acc) then acc else (S.add p (fst acc), p :: snd acc))
                        ps (S.empty, []))).

  (** The list of [p] in [next]. *)
  Definition list_at (next : M.t (list S.elt)) (p : S.elt) : list S.elt :=
    match M.find_opt p next with Some l => l | None => [] end.

  (** [gale_shapley acc better pref ps]: a stable matching of the proposers
      [ps], as pairs [(p, a)] of a proposer and an acceptor. *)
  Definition gale_shapley (acc : S.elt -> S.elt -> bool) (better : S.elt -> S.elt -> S.elt -> bool)
      (pref : S.elt -> list S.elt) (ps : list S.elt) : list (S.elt * S.elt) :=
    let free := undup ps in
    let next := fold_left (fun n p => M.add p (pref p) n) free M.empty in
    let fuel := flat_map (fun p => p :: list_at next p) free in
    map (fun b => (snd b, fst b)) (M.bindings (run acc better fuel free next M.empty)).
End GaleShapley.

(** ** It is right *)

Module GaleShapleyLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include GaleShapley S M.
  Module SF := SetFacts S.

  Lemma find_add {A} k k' (v : A) m :
    M.find_opt k (M.add k' v m) = if SF.eq_dec k k' then Some v else M.find_opt k m.
  Proof. destruct (SF.eq_dec k k') as [-> | Hne]; [apply M.find_add_eq | now apply M.find_add_neq]. Qed.

  Lemma undup_spec ps : NoDup (undup ps) /\ forall x, In x (undup ps) <-> In x ps.
  Proof.
    unfold undup.
    enough (H : forall s acc, NoDup acc -> (forall x, S.mem x s = true <-> In x acc) ->
      let r := fold_left (fun acc p => if S.mem p (fst acc) then acc else (S.add p (fst acc), p :: snd acc))
                         ps (s, acc) in
      NoDup (snd r) /\ forall x, In x (snd r) <-> In x acc \/ In x ps).
    { destruct (H S.empty [] (NoDup_nil _)) as [Hn Hi].
      - intro x. rewrite S.mem_empty. split; [discriminate | intros []].
      - split; [apply NoDup_rev, Hn |]. intro x. rewrite <- in_rev, Hi. cbn. intuition. }
    induction ps as [| p ps IH]; intros s acc Hn Hs; cbn [fold_left fst snd].
    - cbn. split; [exact Hn | intuition].
    - destruct (S.mem p s) eqn:Hp.
      + destruct (IH s acc Hn Hs) as [Hn' Hi]. split; [exact Hn' |]. intro x. rewrite Hi.
        cbn. split; [intuition |]. intros [H | [<- | H]]; auto. left. apply Hs, Hp.
      + assert (Hn2 : NoDup (p :: acc)) by (constructor; [rewrite <- Hs, Hp; discriminate | exact Hn]).
        assert (Hs2 : forall x, S.mem x (S.add p s) = true <-> In x (p :: acc)).
        { intro x. rewrite S.mem_add, Hs. cbn. intuition. }
        destruct (IH (S.add p s) (p :: acc) Hn2 Hs2) as [Hn' Hi]. split; [exact Hn' |].
        intro x. rewrite Hi. cbn. intuition.
  Qed.

  (* The sum of the lengths of the lists of [xs] in [next]. *)
  Fixpoint remaining (xs : list S.elt) (next : M.t (list S.elt)) : nat :=
    match xs with
    | []      => 0
    | p :: xs => length (list_at next p) + remaining xs next
    end.

  Lemma remaining_notin xs next p l : ~ In p xs -> remaining xs (M.add p l next) = remaining xs next.
  Proof.
    induction xs as [| x xs IH]; intro Hp; [reflexivity |]. cbn [remaining]. unfold list_at at 1.
    rewrite M.find_add_neq by (intros ->; apply Hp; now left).
    rewrite IH by (intro H; apply Hp; now right). reflexivity.
  Qed.

  Lemma remaining_step xs next p a rest : NoDup xs -> In p xs -> M.find_opt p next = Some (a :: rest) ->
    S (remaining xs (M.add p rest next)) = remaining xs next.
  Proof.
    induction xs as [| x xs IH]; intros Hn Hp E; [destruct Hp |].
    inversion Hn as [| ? ? Hx Hn']; subst. cbn [remaining]. unfold list_at.
    destruct (SF.eq_dec x p) as [-> | Hne].
    - rewrite M.find_add_eq, E, remaining_notin by exact Hx. reflexivity.
    - rewrite M.find_add_neq by exact Hne. destruct Hp as [-> | Hp]; [contradiction |].
      rewrite <- (IH Hn' Hp E). lia.
  Qed.

  (* Two splits of a list with the same tail have the same head. *)
  Lemma split_tail {A} (c c' l : list A) : c ++ l = c' ++ l -> c = c'.
  Proof. apply app_inv_tail. Qed.

  Lemma split_last {A} (c c' l : list A) (a a' : A) : c ++ a :: l = c' ++ a' :: l -> a = a'.
  Proof.
    intro E.
    assert (E' : c ++ [a] = c' ++ [a']).
    { apply (app_inv_tail l). rewrite <- !app_assoc. exact E. }
    apply app_inj_tail in E'. now destruct E'.
  Qed.

  Section Correct.
    Variables (acc : S.elt -> S.elt -> bool) (better : S.elt -> S.elt -> S.elt -> bool)
              (pref : S.elt -> list S.elt) (ps : list S.elt).

    (** The acceptors like better in an order. *)
    Hypothesis better_trans : forall a p q r, better a p q = true -> better a q r = true -> better a p r = true.
    Hypothesis better_asym  : forall a p q, better a p q = true -> better a q p = false.

    Lemma better_irrefl a p : better a p p = false.
    Proof. destruct (better a p p) eqn:E; [| reflexivity]. rewrite <- E. exact (better_asym a p p E). Qed.

    (* if [p] is liked as well as [q], or better, and [r] better than [q],
       then [p] is liked as well as [r], or better *)
    Lemma not_better_trade a p q r : better a p q = false -> better a r q = true -> better a p r = false.
    Proof.
      intros H1 H2. destruct (better a p r) eqn:E; [| reflexivity].
      rewrite (better_trans a p r q E H2) in H1. discriminate.
    Qed.

    #[local] Notation P := (undup ps).

    Lemma P_nodup : NoDup P.
    Proof. apply undup_spec. Qed.

    (* The invariant of [run]. *)
    Record inv (free : list S.elt) (next : M.t (list S.elt)) (holds : M.t S.elt) : Prop := {
      inv_nodup  : NoDup free;
      inv_free   : incl free P;
      inv_next   : forall p, In p P -> exists c l, M.find_opt p next = Some l /\ pref p = c ++ l;
      inv_hold   : forall a p, M.find_opt a holds = Some p ->
                     In p P /\ ~ In p free /\ acc a p = true /\
                     exists c l, M.find_opt p next = Some l /\ pref p = c ++ a :: l;
      inv_reject : forall p a c l, In p P -> M.find_opt p next = Some l -> pref p = c ++ l -> In a c ->
                     acc a p = false \/ exists q, M.find_opt a holds = Some q /\ better a p q = false;
      inv_done   : forall p, In p P -> ~ In p free ->
                     (exists a, M.find_opt a holds = Some p) \/ M.find_opt p next = Some []
    }.

    (* A proposer is held by one acceptor at most. *)
    Lemma hold_unique free next holds a a' p : inv free next holds ->
      M.find_opt a holds = Some p -> M.find_opt a' holds = Some p -> a = a'.
    Proof.
      intros Hi E E'. destruct (inv_hold _ _ _ Hi a p E) as (_ & _ & _ & c & l & El & Hl).
      destruct (inv_hold _ _ _ Hi a' p E') as (_ & _ & _ & c' & l' & El' & Hl').
      rewrite El in El'. injection El' as <-. rewrite Hl in Hl'. exact (split_last c c' l a a' Hl').
    Qed.

    (* What [next] becomes when [p] crosses off [a]. *)
    Lemma next_cross free next holds p a rest : inv free next holds -> In p P ->
      M.find_opt p next = Some (a :: rest) ->
      exists c, pref p = c ++ a :: rest /\
        (forall p', In p' P -> exists c l, M.find_opt p' (M.add p rest next) = Some l /\ pref p' = c ++ l).
    Proof.
      intros Hi Hp E. destruct (inv_next _ _ _ Hi p Hp) as (c & l & El & Hl).
      rewrite E in El. injection El as <-. exists c. split; [exact Hl |].
      intros p' Hp'. rewrite find_add. destruct (SF.eq_dec p' p) as [-> | _].
      - exists (c ++ [a]), rest. split; [reflexivity |]. rewrite <- app_assoc. exact Hl.
      - exact (inv_next _ _ _ Hi p' Hp').
    Qed.

    (** [a] turns [p] down: [p] stays free, with [a] crossed off. *)
    Lemma inv_turn_down p free next holds a rest : inv (p :: free) next holds ->
      M.find_opt p next = Some (a :: rest) ->
      (acc a p = false \/ exists q, M.find_opt a holds = Some q /\ better a p q = false) ->
      inv (p :: free) (M.add p rest next) holds.
    Proof.
      intros Hi E Hd. assert (Hp : In p P) by (apply (inv_free _ _ _ Hi); now left).
      destruct (next_cross _ _ _ p a rest Hi Hp E) as (c & Hc & Hnext).
      split.
      - exact (inv_nodup _ _ _ Hi).
      - exact (inv_free _ _ _ Hi).
      - exact Hnext.
      - intros a' p' Ea. destruct (inv_hold _ _ _ Hi a' p' Ea) as (Hp' & Hf & Hacc & c' & l & El & Hl).
        assert (Hne : p' <> p) by (intros ->; apply Hf; now left).
        split; [exact Hp' |]. split; [exact Hf |]. split; [exact Hacc |].
        exists c', l. split; [| exact Hl]. rewrite M.find_add_neq by exact Hne. exact El.
      - intros p' a' c' l Hp' El Hl Ha'. rewrite find_add in El. destruct (SF.eq_dec p' p) as [-> | Hne].
        + injection El as <-. rewrite Hc in Hl. replace (c ++ a :: rest) with ((c ++ [a]) ++ rest) in Hl
            by (rewrite <- app_assoc; reflexivity).
          apply split_tail in Hl. subst c'. apply in_app_iff in Ha' as [Ha' | [<- | []]].
          * exact (inv_reject _ _ _ Hi p a' c (a :: rest) Hp E Hc Ha').
          * exact Hd.
        + exact (inv_reject _ _ _ Hi p' a' c' l Hp' El Hl Ha').
      - intros p' Hp' Hf. destruct (inv_done _ _ _ Hi p' Hp' Hf) as [H | H]; [now left | right].
        rewrite M.find_add_neq; [exact H |]. intros ->. apply Hf. now left.
    Qed.

    (** [a] holds [p], and lets go of who it held, if anyone, who is free. *)
    Lemma inv_take p free next holds a rest : inv (p :: free) next holds ->
      M.find_opt p next = Some (a :: rest) -> acc a p = true ->
      (forall q, M.find_opt a holds = Some q -> better a p q = true) ->
      inv (match M.find_opt a holds with Some q => q :: free | None => free end)
          (M.add p rest next) (M.add a p holds).
    Proof.
      intros Hi E Hacc Hb. assert (Hp : In p P) by (apply (inv_free _ _ _ Hi); now left).
      destruct (next_cross _ _ _ p a rest Hi Hp E) as (c & Hc & Hnext).
      pose proof (inv_nodup _ _ _ Hi) as Hn. inversion Hn as [| ? ? Hpf Hn']; subst.
      (* who [a] held is not free, and not [p] *)
      assert (Hq : forall q, M.find_opt a holds = Some q -> In q P /\ q <> p /\ ~ In q free).
      { intros q Eq. destruct (inv_hold _ _ _ Hi a q Eq) as (Hq & Hf & _).
        split; [exact Hq |]. split; [intros ->; apply Hf; now left | intro H; apply Hf; now right]. }
      (* the new free list, and what is in it *)
      set (free' := match M.find_opt a holds with Some q => q :: free | None => free end).
      assert (Hfree' : forall x, In x free' <-> In x free \/ M.find_opt a holds = Some x).
      { intro x. unfold free'. destruct (M.find_opt a holds) as [q |]; cbn.
        - split; [intros [<- | H]; auto | intros [H | E']; [now right | injection E' as ->; now left]].
        - split; [auto | intros [H | E']; [exact H | discriminate]]. }
      split.
      - unfold free'. destruct (M.find_opt a holds) as [q |] eqn:Eq; [| exact Hn'].
        constructor; [apply (Hq q eq_refl) | exact Hn'].
      - intros x Hx. apply Hfree' in Hx as [Hx | Hx].
        + apply (inv_free _ _ _ Hi). now right.
        + exact (proj1 (Hq x Hx)).
      - exact Hnext.
      - intros a' p' Ea. rewrite find_add in Ea. destruct (SF.eq_dec a' a) as [-> | Hne].
        + injection Ea as <-. split; [exact Hp |]. split.
          * rewrite Hfree'. intros [H | H]; [contradiction | exact (proj1 (proj2 (Hq p H)) eq_refl)].
          * split; [exact Hacc |]. exists c, rest. split; [apply M.find_add_eq | exact Hc].
        + destruct (inv_hold _ _ _ Hi a' p' Ea) as (Hp' & Hf & Hacc' & c' & l & El & Hl).
          assert (Hne' : p' <> p) by (intros ->; apply Hf; now left).
          split; [exact Hp' |]. split.
          * rewrite Hfree'. intros [H | H]; [apply Hf; now right |].
            exact (Hne (hold_unique _ _ _ a' a p' Hi Ea H)).
          * split; [exact Hacc' |]. exists c', l. split; [| exact Hl].
            rewrite M.find_add_neq by exact Hne'. exact El.
      - intros p' a' c' l Hp' El Hl Ha'.
        (* what [a'] holds now, for a proposer that [a'] was fine with *)
        assert (Hnow : forall q, M.find_opt a' holds = Some q -> better a' p' q = false ->
                  acc a' p' = false \/ exists q', M.find_opt a' (M.add a p holds) = Some q' /\ better a' p' q' = false).
        { intros q Eq Hbq. right. rewrite find_add. destruct (SF.eq_dec a' a) as [-> | _].
          - exists p. split; [reflexivity |]. exact (not_better_trade a p' q p Hbq (Hb q Eq)).
          - exists q. split; [exact Eq | exact Hbq]. }
        assert (Hold : forall c0 l0, M.find_opt p' next = Some l0 -> pref p' = c0 ++ l0 -> In a' c0 ->
                  acc a' p' = false \/ exists q', M.find_opt a' (M.add a p holds) = Some q' /\ better a' p' q' = false).
        { intros c0 l0 El0 Hl0 Ha0. destruct (inv_reject _ _ _ Hi p' a' c0 l0 Hp' El0 Hl0 Ha0) as [H | (q & Eq & Hbq)].
          - now left.
          - exact (Hnow q Eq Hbq). }
        rewrite find_add in El. destruct (SF.eq_dec p' p) as [-> | Hne].
        + injection El as <-. rewrite Hc in Hl. replace (c ++ a :: rest) with ((c ++ [a]) ++ rest) in Hl
            by (rewrite <- app_assoc; reflexivity).
          apply split_tail in Hl. subst c'. apply in_app_iff in Ha' as [Ha' | [<- | []]].
          * exact (Hold c (a :: rest) E Hc Ha').
          * right. exists p. split; [apply M.find_add_eq | apply better_irrefl].
        + exact (Hold c' l El Hl Ha').
      - intros p' Hp' Hf. destruct (SF.eq_dec p' p) as [-> | Hne].
        + left. exists a. apply M.find_add_eq.
        + assert (Hf0 : ~ In p' (p :: free)).
          { intros [E' | H]; [congruence |]. apply Hf, Hfree'. now left. }
          destruct (inv_done _ _ _ Hi p' Hp' Hf0) as [(a' & Ea') | H].
          * left. exists a'. rewrite M.find_add_neq; [exact Ea' |]. intros ->.
            apply Hf, Hfree'. now right.
          * right. rewrite M.find_add_neq by exact Hne. exact H.
    Qed.

    (** [p] has nothing left on its list: it stays free for good. *)
    Lemma inv_give_up p free next holds : inv (p :: free) next holds ->
      M.find_opt p next = Some [] -> inv free next holds.
    Proof.
      intros Hi E. pose proof (inv_nodup _ _ _ Hi) as Hn. inversion Hn as [| ? ? Hpf Hn']; subst.
      split.
      - exact Hn'.
      - intros x Hx. apply (inv_free _ _ _ Hi). now right.
      - exact (inv_next _ _ _ Hi).
      - intros a p' Ea. destruct (inv_hold _ _ _ Hi a p' Ea) as (Hp' & Hf & Hrest).
        split; [exact Hp' |]. split; [intro H; apply Hf; now right | exact Hrest].
      - exact (inv_reject _ _ _ Hi).
      - intros p' Hp' Hf. destruct (SF.eq_dec p' p) as [-> | Hne]; [now right |].
        apply (inv_done _ _ _ Hi p' Hp'). intros [E' | H]; [congruence | contradiction].
    Qed.

    Lemma run_spec fuel : forall free next holds, inv free next holds ->
      length free + remaining P next <= length fuel ->
      exists next', inv [] next' (run acc better fuel free next holds).
    Proof.
      induction fuel as [| f fuel IH]; intros free next holds Hi Hlen.
      { destruct free; [| cbn in Hlen; lia]. exists next. exact Hi. }
      destruct free as [| p free]; [exists next; exact Hi |]. cbn [run].
      assert (Hp : In p P) by (apply (inv_free _ _ _ Hi); now left).
      destruct (inv_next _ _ _ Hi p Hp) as (c & l & El & Hl).
      rewrite El. destruct l as [| a rest].
      { apply IH; [exact (inv_give_up p free next holds Hi El) | cbn in Hlen |- *; lia]. }
      pose proof (remaining_step P next p a rest P_nodup Hp El) as Hrem.
      cbn in Hlen. destruct (acc a p) eqn:Hacc.
      - pose proof (inv_take p free next holds a rest Hi El Hacc) as Ht.
        destruct (M.find_opt a holds) as [q |] eqn:Eq.
        + destruct (better a p q) eqn:Hb.
          * apply IH; [apply Ht; intros q' Eq'; injection Eq' as <-; exact Hb | cbn; lia].
          * apply IH; [| cbn; lia]. apply (inv_turn_down p free next holds a rest Hi El).
            right. exists q. split; [exact Eq | exact Hb].
        + apply IH; [apply Ht; intros q' Eq'; discriminate | lia].
      - apply IH; [| cbn; lia]. apply (inv_turn_down p free next holds a rest Hi El). now left.
    Qed.

    (** *** At the start *)

    Lemma find_start xs n0 p :
      M.find_opt p (fold_left (fun n p => M.add p (pref p) n) xs n0) =
      if in_dec SF.eq_dec p xs then Some (pref p) else M.find_opt p n0.
    Proof.
      revert n0. induction xs as [| x xs IH]; intro n0; cbn [fold_left].
      - reflexivity.
      - rewrite IH. destruct (in_dec SF.eq_dec p xs) as [H | H];
          destruct (in_dec SF.eq_dec p (x :: xs)) as [H' | H'].
        + reflexivity.
        + exfalso. apply H'. now right.
        + rewrite find_add. destruct (SF.eq_dec p x) as [-> | Hne]; [reflexivity |].
          exfalso. destruct H' as [E | E]; [congruence | contradiction].
        + rewrite find_add. destruct (SF.eq_dec p x) as [-> | _]; [| reflexivity].
          exfalso. apply H'. now left.
    Qed.

    #[local] Notation next0 := (fold_left (fun n p => M.add p (pref p) n) P M.empty).

    Lemma inv_start : inv P next0 M.empty.
    Proof.
      split.
      - exact P_nodup.
      - intros x Hx. exact Hx.
      - intros p Hp. exists [], (pref p). split; [| reflexivity].
        rewrite find_start. destruct (in_dec SF.eq_dec p P) as [_ | H]; [reflexivity | contradiction].
      - intros a p Ea. rewrite M.find_empty in Ea. discriminate.
      - intros p a c l Hp El Hl Ha. rewrite find_start in El.
        destruct (in_dec SF.eq_dec p P) as [_ | H]; [| contradiction].
        injection El as <-. assert (Hc : c = []).
        { destruct c as [| x c]; [reflexivity |]. exfalso.
          apply (f_equal (@length _)) in Hl. rewrite length_app in Hl. cbn in Hl. lia. }
        subst c. destruct Ha.
      - intros p Hp Hf. contradiction.
    Qed.

    Lemma fuel_start : length P + remaining P next0 <= length (flat_map (fun p => p :: list_at next0 p) P).
    Proof.
      generalize next0. intro n. generalize P. intro xs. induction xs as [| x xs IH]; [cbn; lia |].
      cbn [flat_map remaining length]. rewrite length_app. cbn [length]. lia.
    Qed.

    (** *** The theorem *)

    Lemma in_swap (bs : list (S.elt * S.elt)) p a :
      In (p, a) (map (fun b => (snd b, fst b)) bs) <-> In (a, p) bs.
    Proof.
      rewrite in_map_iff. split.
      - intros ([x y] & E & H). cbn in E. injection E as -> ->. exact H.
      - intro H. exists (a, p). auto.
    Qed.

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

    Variable (pbetter : S.elt -> S.elt -> S.elt -> Prop).
    Hypothesis pref_consistent : consistent pref pbetter.
    Hypothesis pbetter_irrefl  : forall p a, ~ pbetter p a a.

    (** The Gale-Shapley algorithm gives a stable matching. *)
    Theorem gale_shapley_stable : stable ps pref acc pbetter better (gale_shapley acc better pref ps).
    Proof.
      destruct (run_spec (flat_map (fun p => p :: list_at next0 p) P) P next0 M.empty inv_start fuel_start)
        as (next & Hi).
      unfold gale_shapley. cbv zeta.
      set (holds := run acc better _ P next0 M.empty) in *.
      assert (Hin : forall p a, In (p, a) (map (fun b => (snd b, fst b)) (M.bindings holds)) <->
                                M.find_opt a holds = Some p).
      { intros p a. rewrite in_swap. apply M.bindings_spec. }
      assert (HP : forall p, In p P <-> In p ps) by apply undup_spec.
      split.
      - intros p a Hpa. apply Hin in Hpa. apply HP. exact (proj1 (inv_hold _ _ _ Hi a p Hpa)).
      - intros p a Hpa. apply Hin in Hpa.
        destruct (inv_hold _ _ _ Hi a p Hpa) as (_ & _ & _ & c & l & _ & Hl).
        rewrite Hl. apply in_app_iff. right. now left.
      - intros p a Hpa. apply Hin in Hpa. exact (proj1 (proj2 (proj2 (inv_hold _ _ _ Hi a p Hpa)))).
      - rewrite map_map. cbn. apply nodup_values; [apply M.bindings_nodup |].
        intros k k' v Hk Hk'. apply M.bindings_spec in Hk, Hk'. exact (hold_unique _ _ _ k k' v Hi Hk Hk').
      - rewrite map_map. cbn. apply M.bindings_nodup.
      - intros p a (Hp & Ha & Hacc & Hpb & Hab). apply HP in Hp.
        (* [p] has crossed [a] off *)
        assert (Hcross : exists c l, M.find_opt p next = Some l /\ pref p = c ++ l /\ In a c).
        { destruct (inv_done _ _ _ Hi p Hp (fun H => H)) as [(m & Em) | Hnil].
          - destruct (inv_hold _ _ _ Hi m p Em) as (_ & _ & _ & c & l & El & Hl).
            pose proof (Hpb m (proj2 (Hin p m) Em)) as Hm.
            exists (c ++ [m]), l. split; [exact El |]. split; [rewrite <- app_assoc; exact Hl |].
            rewrite Hl in Ha. apply in_app_iff in Ha as [Ha | [-> | Ha]].
            + apply in_app_iff. now left.
            + exfalso. exact (pbetter_irrefl p a Hm).
            + exfalso. apply (pref_consistent p (c ++ [m]) l a m); [rewrite <- app_assoc; exact Hl | | exact Ha | exact Hm].
              apply in_app_iff. right. now left.
          - exists (pref p), []. split; [exact Hnil |]. split; [symmetry; apply app_nil_r | exact Ha]. }
        destruct Hcross as (c & l & El & Hl & Hac).
        destruct (inv_reject _ _ _ Hi p a c l Hp El Hl Hac) as [H | (q & Eq & Hbq)]; [congruence |].
        rewrite (Hab q (proj2 (Hin q a) Eq)) in Hbq. discriminate.
    Qed.

    (** *** The best stable partner of each proposer *)

    Section Optimal.
      (** No ties: a proposer likes each acceptor of its list better than
          those after it, and an acceptor, of two proposers it takes, likes
          one better. *)
      Hypothesis pref_strict : forall p l1 l2 x y, pref p = l1 ++ l2 -> In x l1 -> In y l2 -> x <> y ->
        pbetter p x y.
      Hypothesis better_total : forall a p q, acc a p = true -> acc a q = true -> p <> q ->
        better a p q = true \/ better a q p = true.

      #[local] Notation stable' := (stable ps pref acc pbetter better).

      (* No proposer has crossed off a partner it has in a stable matching,
         unless that one holds it now. *)
      Definition opt (next : M.t (list S.elt)) (holds : M.t S.elt) : Prop :=
        forall ms, stable' ms ->
        forall p a c l, In p P -> M.find_opt p next = Some l -> pref p = c ++ l -> In a c -> In (p, a) ms ->
          M.find_opt a holds = Some p.

      (* With no right vertex twice, a right vertex has one pair. *)
      Lemma same_right (ms : list (S.elt * S.elt)) l l' r :
        NoDup (map snd ms) -> In (l, r) ms -> In (l', r) ms -> l = l'.
      Proof.
        induction ms as [| [x y] ms IH]; cbn; intros Hn H1 H2; [destruct H1 |].
        inversion Hn as [| ? ? Hy Hn']; subst.
        destruct H1 as [E1 | H1], H2 as [E2 | H2].
        - congruence.
        - injection E1 as -> ->. exfalso. apply Hy. apply in_map_iff. exists (l', r). auto.
        - injection E2 as -> ->. exfalso. apply Hy. apply in_map_iff. exists (l, r). auto.
        - exact (IH Hn' H1 H2).
      Qed.

      (* The partner [m] of [p] in a stable matching comes after [a] on the
         list of [p], when [p] has crossed off [a], and [m] does not hold
         [p]. *)
      Lemma later_partner next holds ms p a c l m : opt next holds -> stable' ms -> In p P ->
        M.find_opt p next = Some l -> pref p = (c ++ [a]) ++ l -> In (p, m) ms ->
        M.find_opt m holds <> Some p -> pbetter p a m.
      Proof.
        intros Ho Hs Hp El Hl Hm Hnot.
        destruct (in_dec SF.eq_dec m (c ++ [a])) as [Hc | Hc].
        - exfalso. exact (Hnot (Ho ms Hs p m (c ++ [a]) l Hp El Hl Hc Hm)).
        - apply (pref_strict p (c ++ [a]) l a m Hl).
          + apply in_app_iff. right. now left.
          + pose proof (stable_pref _ _ _ _ _ ms Hs p m Hm) as Hin. rewrite Hl in Hin.
            apply in_app_iff in Hin as [Hin | Hin]; [contradiction | exact Hin].
          + intros ->. apply Hc, in_app_iff. right. now left.
      Qed.

      Lemma opt_start : opt next0 M.empty.
      Proof.
        intros ms _ p a c l Hp El Hl Ha _. exfalso. pose proof (inv_reject _ _ _ inv_start p a c l Hp El Hl Ha) as H.
        destruct H as [_ | (q & Eq & _)]; [| rewrite M.find_empty in Eq; discriminate].
        rewrite find_start in El. destruct (in_dec SF.eq_dec p P) as [_ | H]; [| contradiction].
        injection El as <-. destruct c as [| x c]; [destruct Ha |].
        apply (f_equal (@length _)) in Hl. rewrite length_app in Hl. cbn in Hl. lia.
      Qed.

      (* [a] turns [p] down. *)
      Lemma opt_turn_down p free next holds a rest : inv (p :: free) next holds -> opt next holds ->
        M.find_opt p next = Some (a :: rest) ->
        (acc a p = false \/ exists q, M.find_opt a holds = Some q /\ better a p q = false) ->
        opt (M.add p rest next) holds.
      Proof.
        intros Hi Ho E Hd ms Hs p' a' c' l Hp' El Hl Ha' Hm.
        assert (Hp : In p P) by (apply (inv_free _ _ _ Hi); now left).
        rewrite find_add in El. destruct (SF.eq_dec p' p) as [-> | Hne]; [| exact (Ho ms Hs p' a' c' l Hp' El Hl Ha' Hm)].
        injection El as <-. destruct (next_cross _ _ _ p a rest Hi Hp E) as (c & Hc & _).
        rewrite Hc in Hl. replace (c ++ a :: rest) with ((c ++ [a]) ++ rest) in Hl
          by (rewrite <- app_assoc; reflexivity).
        apply split_tail in Hl. subst c'. apply in_app_iff in Ha' as [Ha' | [<- | []]].
        { exact (Ho ms Hs p a' c (a :: rest) Hp E Hc Ha' Hm). }
        exfalso. pose proof (stable_acc _ _ _ _ _ ms Hs p a Hm) as Hacc.
        destruct Hd as [Hd | (q & Eq & Hbq)]; [congruence |].
        (* [a] holds [q], whom it likes better than [p], and who likes [a]
           better than its partner in [ms]: they block [ms] *)
        destruct (inv_hold _ _ _ Hi a q Eq) as (Hq & Hqf & Haq & cq & lq & Elq & Hlq).
        assert (Hpq : p <> q) by (intros ->; apply Hqf; now left).
        apply (stable_none _ _ _ _ _ ms Hs q a). split; [| split; [| split; [| split]]].
        - apply undup_spec, Hq.
        - rewrite Hlq. apply in_app_iff. right. now left.
        - exact Haq.
        - intros m Hm'. apply (later_partner next holds ms q a cq lq m Ho Hs Hq Elq); [rewrite <- app_assoc; exact Hlq | exact Hm' |].
          intro Em. pose proof (hold_unique _ _ _ m a q Hi Em Eq) as ->.
          exact (Hpq (same_right ms p q a (stable_right _ _ _ _ _ ms Hs) Hm Hm')).
        - intros q' Hq'. rewrite (same_right ms q' p a (stable_right _ _ _ _ _ ms Hs) Hq' Hm).
          destruct (better_total a p q Hacc Haq Hpq) as [H | H]; [congruence | exact H].
      Qed.

      (* [a] holds [p], and lets go of who it held. *)
      Lemma opt_take p free next holds a rest : inv (p :: free) next holds -> opt next holds ->
        M.find_opt p next = Some (a :: rest) -> acc a p = true ->
        (forall q, M.find_opt a holds = Some q -> better a p q = true) ->
        opt (M.add p rest next) (M.add a p holds).
      Proof.
        intros Hi Ho E Hacc Hb ms Hs p' a' c' l Hp' El Hl Ha' Hm.
        assert (Hp : In p P) by (apply (inv_free _ _ _ Hi); now left).
        destruct (next_cross _ _ _ p a rest Hi Hp E) as (c & Hc & _).
        assert (Hpf : forall a'', M.find_opt a'' holds <> Some p).
        { intros a'' Ea''. destruct (inv_hold _ _ _ Hi a'' p Ea'') as (_ & Hf & _). apply Hf. now left. }
        rewrite find_add. rewrite find_add in El. destruct (SF.eq_dec a' a) as [Ea | Hne].
        - subst a'. destruct (SF.eq_dec p' p) as [Ep | Hpp]; [subst p'; reflexivity |]. exfalso.
          (* [a] held [p'], its partner in [ms], and likes [p] better: [p]
             and [a] block [ms] *)
          pose proof (Ho ms Hs p' a c' l Hp' El Hl Ha' Hm) as Eq.
          apply (stable_none _ _ _ _ _ ms Hs p a). split; [| split; [| split; [| split]]].
          + apply undup_spec, Hp.
          + rewrite Hc. apply in_app_iff. right. now left.
          + exact Hacc.
          + intros m Hm'. pose proof (stable_pref _ _ _ _ _ ms Hs p m Hm') as Hin.
            destruct (in_dec SF.eq_dec m c) as [Hmc | Hmc].
            { exfalso. exact (Hpf m (Ho ms Hs p m c (a :: rest) Hp E Hc Hmc Hm')). }
            rewrite Hc in Hin. apply in_app_iff in Hin as [Hin | [Ema | Hin]]; [contradiction | |].
            { subst m. exfalso. exact (Hpp (same_right ms p' p a (stable_right _ _ _ _ _ ms Hs) Hm Hm')). }
            apply (pref_strict p (c ++ [a]) rest a m); [rewrite <- app_assoc; exact Hc | | exact Hin |].
            * apply in_app_iff. right. now left.
            * intro E'. subst m. exact (Hpp (same_right ms p' p a (stable_right _ _ _ _ _ ms Hs) Hm Hm')).
          + intros q' Hq'. rewrite (same_right ms q' p' a (stable_right _ _ _ _ _ ms Hs) Hq' Hm).
            exact (Hb p' Eq).
        - destruct (SF.eq_dec p' p) as [-> | Hpp]; [| exact (Ho ms Hs p' a' c' l Hp' El Hl Ha' Hm)].
          injection El as <-. rewrite Hc in Hl. replace (c ++ a :: rest) with ((c ++ [a]) ++ rest) in Hl
            by (rewrite <- app_assoc; reflexivity).
          apply split_tail in Hl. subst c'. apply in_app_iff in Ha' as [Ha' | [E' | []]]; [| congruence].
          exact (Ho ms Hs p a' c (a :: rest) Hp E Hc Ha' Hm).
      Qed.

      Lemma run_opt fuel : forall free next holds, inv free next holds -> opt next holds ->
        length free + remaining P next <= length fuel ->
        exists next', inv [] next' (run acc better fuel free next holds) /\
                      opt next' (run acc better fuel free next holds).
      Proof.
        induction fuel as [| f fuel IH]; intros free next holds Hi Ho Hlen.
        { destruct free; [| cbn in Hlen; lia]. exists next. split; [exact Hi | exact Ho]. }
        destruct free as [| p free]; [exists next; split; [exact Hi | exact Ho] |]. cbn [run].
        assert (Hp : In p P) by (apply (inv_free _ _ _ Hi); now left).
        destruct (inv_next _ _ _ Hi p Hp) as (c & l & El & Hl).
        rewrite El. destruct l as [| a rest].
        { apply IH; [exact (inv_give_up p free next holds Hi El) | exact Ho | cbn [length] in Hlen |- *; lia]. }
        pose proof (remaining_step P next p a rest P_nodup Hp El) as Hrem.
        cbn [length] in Hlen. destruct (acc a p) eqn:Hacc.
        - pose proof (inv_take p free next holds a rest Hi El Hacc) as Ht.
          pose proof (opt_take p free next holds a rest Hi Ho El Hacc) as Hot.
          destruct (M.find_opt a holds) as [q |] eqn:Eq.
          + destruct (better a p q) eqn:Hb.
            * assert (Hb' : forall q', Some q = Some q' -> better a p q' = true) by (intros q' E'; injection E' as <-; exact Hb).
              apply IH; [exact (Ht Hb') | exact (Hot Hb') | cbn [length]; lia].
            * assert (Hd : acc a p = false \/ exists q', M.find_opt a holds = Some q' /\ better a p q' = false)
                by (right; exists q; split; [exact Eq | exact Hb]).
              apply IH; [exact (inv_turn_down p free next holds a rest Hi El Hd) |
                         exact (opt_turn_down p free next holds a rest Hi Ho El Hd) | cbn [length]; lia].
          + assert (Hb' : forall q', None = Some q' -> better a p q' = true) by discriminate.
            apply IH; [exact (Ht Hb') | exact (Hot Hb') | lia].
        - apply IH; [exact (inv_turn_down p free next holds a rest Hi El (or_introl Hacc)) |
                     exact (opt_turn_down p free next holds a rest Hi Ho El (or_introl Hacc)) | cbn [length]; lia].
      Qed.

      (** With no ties, each proposer gets the best partner it has in any
          stable matching: if [ms] is stable and pairs [p] with [a], then
          the algorithm pairs [p] with [a], or with one it likes better. So
          the result is the same whatever the order of [ps]. *)
      Theorem gale_shapley_optimal ms : stable' ms -> forall p a, In (p, a) ms ->
        exists m, In (p, m) (gale_shapley acc better pref ps) /\ (m = a \/ pbetter p m a).
      Proof.
        intros Hs p a Hpa.
        destruct (run_opt (flat_map (fun p => p :: list_at next0 p) P) P next0 M.empty inv_start opt_start fuel_start)
          as (next & Hi & Ho).
        unfold gale_shapley. cbv zeta.
        set (holds := run acc better _ P next0 M.empty) in *.
        assert (Hin : forall p a, In (p, a) (map (fun b => (snd b, fst b)) (M.bindings holds)) <->
                                  M.find_opt a holds = Some p).
        { intros p' a'. rewrite in_swap. apply M.bindings_spec. }
        assert (Hp : In p P) by (apply undup_spec; exact (stable_proposer _ _ _ _ _ ms Hs p a Hpa)).
        pose proof (stable_pref _ _ _ _ _ ms Hs p a Hpa) as Ha.
        destruct (inv_done _ _ _ Hi p Hp (fun H => H)) as [(m & Em) | Hnil].
        - exists m. split; [apply Hin, Em |].
          destruct (inv_hold _ _ _ Hi m p Em) as (_ & _ & _ & c & l & El & Hl).
          assert (Hl' : pref p = (c ++ [m]) ++ l) by (rewrite <- app_assoc; exact Hl).
          destruct (in_dec SF.eq_dec a (c ++ [m])) as [Hc | Hc].
          + left. exact (hold_unique _ _ _ m a p Hi Em (Ho ms Hs p a (c ++ [m]) l Hp El Hl' Hc Hpa)).
          + right. apply (pref_strict p (c ++ [m]) l m a Hl').
            * apply in_app_iff. right. now left.
            * rewrite Hl' in Ha. apply in_app_iff in Ha as [Ha | Ha]; [contradiction | exact Ha].
            * intros ->. apply Hc, in_app_iff. right. now left.
        - exists a. split; [| now left]. apply Hin.
          exact (Ho ms Hs p a (pref p) [] Hp Hnil (eq_sym (app_nil_r _)) Ha Hpa).
      Qed.
    End Optimal.
  End Correct.
End GaleShapleyLaws.
