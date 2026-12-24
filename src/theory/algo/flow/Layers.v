(** * Breadth-first search, one layer at a time

    [Layers.visits vs r s t] visits what [s] reaches along the successors
    [r], as [Search.visits] does (algo/traverse/Traversal.v), each vertex
    with its parent, and stops once it has visited [t]; but it goes one
    layer at a time: [s], then the
    vertices one edge away, then those two edges away, and so on. So each
    vertex is reached from one in the layer before: its parent is one edge
    closer to [s] than it is, and the path back from it along the parents
    is a shortest one. Edmonds-Karp needs exactly that (EdmondsKarp.v); the
    layers are also those of Dinitz's algorithm.

    - [rwalk r a b n]: a walk of [n] edges from [a] to [b] along [r], the
      spec's [walk] in the graph [SGraph vs r] ([rwalk_walk]);
      [at_dist r s v k]: [k] is the fewest edges of a walk from [s] to [v].
    - [levels_ok visits]: from [s], each parent is one edge closer to [s]
      than its child.
    - [closer_ok visits]: from [s], it visits every vertex that is closer
      to [s] than [t] is, even when it stops at [t]. Dinitz's algorithm
      needs that (Dinitz.v).
    - [LayersLaws] proves that [Layers.visits] does what [max_flow] needs of
      a traversal ([visits_ok_layers], [visits_ok] in Augmenting.v), gives
      shortest paths ([levels_ok_layers]), and visits what is closer than
      [t] ([closer_ok_layers]). *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec Require Import Graph GraphPath.
From Fungi.model Require Import Sigs.
From Fungi.algo.flow Require Import Augmenting.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** Walks and distances *)

Section Walks.
  Context {V : Type}.
  Variable r : V -> list V.

  #[local] Set Elimination Schemes.
  (** A walk of [n] edges from [a] to [b]. *)
  Inductive rwalk : V -> V -> nat -> Prop :=
  | rw_nil a : rwalk a a 0
  | rw_cons a b c n : In b (r a) -> rwalk b c n -> rwalk a c (S n).
  #[local] Unset Elimination Schemes.

  (** [k] edges, and no walk has fewer. *)
  Definition at_dist (s v : V) (k : nat) : Prop := rwalk s v k /\ forall j, j < k -> ~ rwalk s v j.

  Lemma rwalk_app a b c m n : rwalk a b m -> rwalk b c n -> rwalk a c (m + n).
  Proof. induction 1 as [| x y z m Hy _ IH]; intro H; [exact H | cbn; exact (rw_cons _ _ _ _ Hy (IH H))]. Qed.

  Lemma rwalk_snoc a b c n : rwalk a b n -> In c (r b) -> rwalk a c (S n).
  Proof.
    intros H Hc. rewrite <- Nat.add_1_r. apply (rwalk_app _ _ _ _ _ H). apply (rw_cons _ _ _ _ Hc), rw_nil.
  Qed.

  Lemma last_cons_any (l : list V) a b : last (b :: l) a = last l b.
  Proof.
    revert a b. induction l as [| x l IH]; intros a b; [reflexivity |].
    change (last (x :: l) a = last (x :: l) b). rewrite !(IH _ x). reflexivity.
  Qed.

  (** In the spec's words: in the graph [SGraph vs r] (spec/GraphPath.v), a
      walk of [n] edges from a vertex [a] is a [walk] of [n] steps from [a];
      [rwalk a b n] says it ends at [b]. *)
  Lemma rwalk_walk vs a b n : rgraph_ok vs r -> In a vs ->
    rwalk a b n <-> exists l, length l = n /\ walk (SGraph vs r) a l /\ last l a = b.
  Proof.
    intros Hr Ha. split.
    - intro Hw. revert Ha. induction Hw as [x | x y z m Hy _ IH]; intro Hx.
      + exists []. split; [reflexivity | split; [exact I | reflexivity]].
      + destruct (IH (proj2 (Hr x Hx) y Hy)) as (l & Hl & Hw & He).
        exists (y :: l). split; [cbn; rewrite Hl; reflexivity |]. split.
        * split; [split; [exact Hx | exact Hy] | exact Hw].
        * rewrite last_cons_any. exact He.
    - intros (l & Hl & Hw & He). subst n b. clear Ha. revert a Hw.
      induction l as [| x l IH]; intros a Hw; [apply rw_nil |].
      destruct Hw as [[_ Hx] Hw]. cbn [length]. rewrite last_cons_any.
      exact (rw_cons _ _ _ _ Hx (IH x Hw)).
  Qed.

  Lemma rwalk_zero a b : rwalk a b 0 -> a = b.
  Proof. inversion 1. reflexivity. Qed.

  Lemma rwalk_split a c n : rwalk a c n -> forall j, j <= n -> exists b, rwalk a b j /\ rwalk b c (n - j).
  Proof.
    induction 1 as [x | x y z n Hy H IH]; intros j Hj.
    - exists x. replace j with 0 by lia. split; constructor.
    - destruct j as [| j].
      + exists x. split; [constructor |]. exact (rw_cons _ _ _ _ Hy H).
      + destruct (IH j ltac:(lia)) as (b & H1 & H2). exists b. split; [exact (rw_cons _ _ _ _ Hy H1) | exact H2].
  Qed.

  Lemma rwalk_last a c n : rwalk a c (S n) -> exists b, rwalk a b n /\ In c (r b).
  Proof.
    intro H. destruct (rwalk_split _ _ _ H n ltac:(lia)) as (b & H1 & H2).
    replace (S n - n) with 1 in H2 by lia. inversion H2 as [| ? y ? ? Hy Hz]; subst.
    apply rwalk_zero in Hz. subst. exists b. split; assumption.
  Qed.

  Lemma rwalk_one a b : rwalk a b 1 -> In b (r a).
  Proof. intro H. destruct (rwalk_last a b 0 H) as (c & Hc & Hb). apply rwalk_zero in Hc. subst. exact Hb. Qed.

  Lemma at_dist_unique s v k k' : at_dist s v k -> at_dist s v k' -> k = k'.
  Proof.
    intros [H1 M1] [H2 M2]. destruct (Nat.lt_trichotomy k k') as [L | [E | L]]; [| exact E |].
    - exfalso. exact (M2 k L H1).
    - exfalso. exact (M1 k' L H2).
  Qed.

  Lemma at_dist_zero s : at_dist s s 0.
  Proof. split; [constructor | intros j L; lia]. Qed.

  (** A prefix of a shortest walk is a shortest walk. *)
  Lemma at_dist_prefix s v k j : at_dist s v k -> j <= k -> exists b, at_dist s b j /\ rwalk b v (k - j).
  Proof.
    intros [H M] Hj. destruct (rwalk_split _ _ _ H j Hj) as (b & H1 & H2). exists b.
    split; [split; [exact H1 |] | exact H2].
    intros i Li Hi. apply (M (i + (k - j))); [lia |]. exact (rwalk_app _ _ _ _ _ Hi H2).
  Qed.

  (** What [rreach] (Augmenting.v) reaches is what a walk reaches. *)
  Lemma rreach_rwalk s v : rreach r s v <-> exists n, rwalk s v n.
  Proof.
    split.
    - induction 1 as [| u w _ [n IH] Hw]; [exists 0; constructor |]. exists (S n). exact (rwalk_snoc _ _ _ _ IH Hw).
    - intros [n H]. revert v H. induction n as [| n IH]; intros v H.
      + apply rwalk_zero in H. subst. constructor.
      + destruct (rwalk_last _ _ _ H) as (b & Hb & Hv). exact (rr_step r s b v (IH b Hb) Hv).
  Qed.

  Section Bounded.
    Variable vs : list V.
    Hypothesis Hr : rgraph_ok vs r.

    Lemma rwalk_in a b n : In a vs -> rwalk a b n -> In b vs.
    Proof.
      intros Ha H. induction H as [| x y z n Hy _ IH]; [exact Ha |]. apply IH. exact (proj2 (Hr x Ha) y Hy).
    Qed.

    (** A shortest walk has fewer edges than there are vertices: the
        vertices along it are at distances [0], [1], ..., so all apart. *)
    Lemma at_dist_lt s v k : In s vs -> at_dist s v k -> k < length vs.
    Proof.
      intros Hs Hk.
      assert (G : forall j, j <= k -> exists l, length l = S j /\ NoDup l /\ incl l vs /\
                                       forall x, In x l -> exists i, i <= j /\ at_dist s x i).
      { induction j as [| j IH]; intro Hj.
        - exists [s]. split; [reflexivity |]. split; [repeat constructor; intros [] |].
          split; [intros x [<- | []]; exact Hs |]. intros x [<- | []]. exists 0. split; [lia | apply at_dist_zero].
        - destruct (IH ltac:(lia)) as (l & L1 & L2 & L3 & L4).
          destruct (at_dist_prefix _ _ _ (S j) Hk Hj) as (b & Hb & _).
          exists (b :: l). split; [cbn; lia |]. split.
          + constructor; [| exact L2]. intro Hin. destruct (L4 b Hin) as (i & Li & Hi).
            pose proof (at_dist_unique _ _ _ _ Hb Hi). lia.
          + split.
            * intros x [<- | Hx]; [exact (rwalk_in _ _ _ Hs (proj1 Hb)) | exact (L3 x Hx)].
            * intros x [<- | Hx]; [exists (S j); split; [lia | exact Hb] |].
              destruct (L4 x Hx) as (i & Li & Hi). exists i. split; [lia | exact Hi]. }
      destruct (G k (le_n k)) as (l & L1 & L2 & L3 & _).
      pose proof (NoDup_incl_length L2 L3). lia.
    Qed.
  End Bounded.
End Walks.

(** What Edmonds-Karp needs of a traversal, besides [visits_ok]: from [s],
    each parent is one edge closer to [s] than its child, and [s] has none. *)
Definition levels_ok {V : Type} (visits : list V -> (V -> list V) -> V -> V -> list (option V * V)) : Prop :=
  forall vs r s t, NoDup vs -> rgraph_ok vs r -> In s vs ->
    forall p v, In (p, v) (visits vs r s t) ->
      match p with
      | None   => v = s
      | Some u => exists j, at_dist r s u j /\ at_dist r s v (S j)
      end.

(** What Dinitz's algorithm needs of a traversal, besides [visits_ok] and
    [levels_ok]: from [s], it visits each vertex that is fewer edges from
    [s] than any walk to [t] has. *)
Definition closer_ok {V : Type} (visits : list V -> (V -> list V) -> V -> V -> list (option V * V)) : Prop :=
  forall vs r s t, NoDup vs -> rgraph_ok vs r -> In s vs ->
    forall x i, at_dist r s x i -> (forall j, rwalk r s t j -> i < j) -> In x (map snd (visits vs r s t)).

(** ** The code *)

Module Layers (S : SetSig).

  (** A vertex visited, and its parent, if it is not the start vertex. *)
  Definition item : Type := (option S.elt * S.elt)%type.

  (** [discover u (seen, nxt) v]: [v], reached from [u], unless it was seen. *)
  Definition discover (u : S.elt) (st : S.t * list item) (v : S.elt) : S.t * list item :=
    let '(seen, nxt) := st in
    if S.mem v seen then st else (S.add v seen, (Some u, v) :: nxt).

  (** [explore r t st u]: discover the successors of [u], unless [t] was
      seen. *)
  Definition explore (r : S.elt -> list S.elt) (t : S.elt) (st : S.t * list item) (u : S.elt)
      : S.t * list item :=
    if S.mem t (fst st) then st else fold_left (discover u) (r u) st.

  (** [grow r t fuel fr seen acc]: from the layer [fr], the vertices [seen]
      so far, and their visits [acc], newest first: the next layers, while
      there are any and [t] is not seen, at most [fuel] more. *)
  Fixpoint grow (r : S.elt -> list S.elt) (t : S.elt) (fuel : nat) (fr : list S.elt) (seen : S.t)
      (acc : list item) : list item :=
    match fuel with
    | O => acc
    | Datatypes.S fuel =>
      let '(seen', nxt) := fold_left (explore r t) fr (seen, []) in
      match nxt with
      | []     => acc
      | _ :: _ => if S.mem t seen' then nxt ++ acc
                  else grow r t fuel (rev (map snd nxt)) seen' (nxt ++ acc)
      end
    end.

  (** [visits vs r s t]: the vertices that [s] reaches along [r], layer by
      layer, each with its parent; it stops once it has visited [t]. *)
  Definition visits (vs : list S.elt) (r : S.elt -> list S.elt) (s t : S.elt) : list item :=
    rev (grow r t (length vs) [s] (S.add s S.empty) [(None, s)]).
End Layers.

(** ** It is right *)

Module LayersLaws (S : SetSig).
  Include Layers S.
  Module SF := SetFacts S.

  Section Laws.
    Variables (vs : list S.elt) (r : S.elt -> list S.elt) (s t : S.elt).
    Hypotheses (Hr : rgraph_ok vs r) (Hs : In s vs).

    (** Within [k] edges of [s]. *)
    Definition near (k : nat) (x : S.elt) : Prop := exists j, j <= k /\ rwalk r s x j.

    (** What a visit [(p, v)] needs of the visits [R] before it. *)
    Definition parent_ok (R : list item) (p : option S.elt) (v : S.elt) : Prop :=
      match p with
      | None   => v = s
      | Some u => In u (map snd R) /\ In v (r u) /\
                  exists j, at_dist r s u j /\ at_dist r s v (Datatypes.S j)
      end.

    (** The visits so far, newest first: each vertex once, each one [s] or
        reached from one before it, one edge closer to [s]. *)
    Fixpoint okr (R : list item) : Prop :=
      match R with
      | []          => True
      | (p, v) :: R => okr R /\ ~ In v (map snd R) /\ parent_ok R p v
      end.

    Lemma okr_nodup R : okr R -> NoDup (map snd R).
    Proof.
      induction R as [| [p v] R IH]; cbn; [intros _; constructor |].
      intros (H1 & H2 & _). constructor; [exact H2 | exact (IH H1)].
    Qed.

    Lemma okr_mid A p v B : okr (A ++ (p, v) :: B) -> parent_ok B p v.
    Proof. induction A as [| [p' v'] A IH]; cbn; [tauto |]. intros (H & _). exact (IH H). Qed.

    (** *** One layer *)

    Section Layer.
      Variables (k : nat) (acc : list item).
      Hypotheses (Hacc : forall x, In x (map snd acc) <-> near k x) (Hok : okr acc).

      (** The seen set and the next layer, so far. *)
      Definition inv (st : S.t * list item) : Prop :=
        (forall x, S.mem x (fst st) = true <-> In x (map snd (snd st ++ acc))) /\
        okr (snd st ++ acc) /\
        (forall x, In x (map snd (snd st)) -> at_dist r s x (Datatypes.S k)).

      Lemma visit_spec u st v : at_dist r s u k -> In v (r u) -> inv st ->
        inv (discover u st v) /\ In v (map snd (snd (discover u st v) ++ acc)) /\
        forall x, In x (map snd (snd st ++ acc)) -> In x (map snd (snd (discover u st v) ++ acc)).
      Proof.
        intros Hu Hv (H1 & H2 & H3). destruct st as [seen nxt]. cbn [fst snd] in *. unfold discover, inv. cbv beta iota.
        destruct (S.mem v seen) eqn:E.
        - split; [split; [exact H1 | split; assumption] |]. split; [apply H1; exact E | tauto].
        - assert (Hnv : ~ In v (map snd (nxt ++ acc))) by (intro H; apply H1 in H; congruence).
          assert (Hua : In u (map snd acc)) by (apply Hacc; exists k; split; [lia | exact (proj1 Hu)]).
          assert (Hdv : at_dist r s v (Datatypes.S k)).
          { split; [exact (rwalk_snoc r _ _ _ _ (proj1 Hu) Hv) |].
            intros j Lj Hj. apply Hnv. rewrite map_app, in_app_iff. right. apply Hacc.
            exists j. split; [lia | exact Hj]. }
          cbn [fst snd app map]. split; [split; [| split] |].
          + intro x. rewrite SF.mem_add_iff, H1. cbn [In]. split; intros [Ex | Hx]; auto.
          + cbn [okr]. split; [exact H2 |]. split; [exact Hnv |]. unfold parent_ok.
            split; [rewrite map_app, in_app_iff; right; exact Hua |]. split; [exact Hv |].
            exists k. split; assumption.
          + intros x [Ex | Hx]; [subst x; exact Hdv | exact (H3 x Hx)].
          + split; [left; reflexivity |]. intros x Hx. right. exact Hx.
      Qed.

      Lemma visit_fold u ws : forall st, at_dist r s u k -> incl ws (r u) -> inv st ->
        inv (fold_left (discover u) ws st) /\
        (forall w, In w ws -> In w (map snd (snd (fold_left (discover u) ws st) ++ acc))) /\
        forall x, In x (map snd (snd st ++ acc)) -> In x (map snd (snd (fold_left (discover u) ws st) ++ acc)).
      Proof.
        induction ws as [| w ws IH]; intros st Hu Hws Hst; cbn [fold_left].
        { split; [exact Hst |]. split; [intros _ [] | auto]. }
        destruct (visit_spec u st w Hu (Hws w (or_introl eq_refl)) Hst) as (H1 & H2 & H3).
        destruct (IH (discover u st w) Hu (fun x Hx => Hws x (or_intror Hx)) H1) as (G1 & G2 & G3).
        split; [exact G1 |]. split.
        - intros x [Ex | Hx]; [subst x; exact (G3 _ H2) | exact (G2 x Hx)].
        - intros x Hx. exact (G3 _ (H3 x Hx)).
      Qed.

      Lemma layer_fold fr : forall st, (forall u, In u fr -> at_dist r s u k) -> inv st ->
        inv (fold_left (explore r t) fr st) /\
        (~ In t (map snd (snd (fold_left (explore r t) fr st) ++ acc)) ->
           forall u w, In u fr -> In w (r u) -> In w (map snd (snd (fold_left (explore r t) fr st) ++ acc))) /\
        forall x, In x (map snd (snd st ++ acc)) -> In x (map snd (snd (fold_left (explore r t) fr st) ++ acc)).
      Proof.
        induction fr as [| u fr IH]; intros st Hfr Hst; cbn [fold_left].
        { split; [exact Hst |]. split; [intros _ _ _ [] | auto]. }
        assert (Hex : inv (explore r t st u) /\
                      (~ In t (map snd (snd (explore r t st u) ++ acc)) ->
                         forall w, In w (r u) -> In w (map snd (snd (explore r t st u) ++ acc))) /\
                      forall x, In x (map snd (snd st ++ acc)) -> In x (map snd (snd (explore r t st u) ++ acc))).
        { unfold explore. destruct (S.mem t (fst st)) eqn:Et.
          - split; [exact Hst |]. split; [| auto]. intros Hn. exfalso. exact (Hn (proj1 (proj1 Hst t) Et)).
          - destruct (visit_fold u (r u) st (Hfr u (or_introl eq_refl)) (incl_refl _) Hst) as (H1 & H2 & H3).
            split; [exact H1 |]. split; [intros _; exact H2 | exact H3]. }
        destruct Hex as (H1 & H2 & H3).
        destruct (IH (explore r t st u) (fun x Hx => Hfr x (or_intror Hx)) H1) as (G1 & G2 & G3).
        split; [exact G1 |]. split.
        - intros Hn u' w [Eu | Hu'] Hw.
          + subst u'. apply G3. apply H2; [| exact Hw]. intro Hin. apply Hn, G3, Hin.
          + exact (G2 Hn u' w Hu' Hw).
        - intros x Hx. exact (G3 _ (H3 x Hx)).
      Qed.
    End Layer.

    (** *** All the layers *)

    Lemma grow_spec fuel : forall k fr seen acc,
      k + fuel = length vs -> fr <> [] ->
      (forall x, S.mem x seen = true <-> In x (map snd acc)) ->
      (forall x, In x (map snd acc) <-> near k x) ->
      (forall x, In x fr <-> at_dist r s x k) ->
      okr acc ->
      okr (grow r t fuel fr seen acc) /\
      (forall x, In x (map snd (grow r t fuel fr seen acc)) -> rreach r s x) /\
      (~ In t (map snd (grow r t fuel fr seen acc)) ->
         forall x, rreach r s x -> In x (map snd (grow r t fuel fr seen acc))) /\
      (forall x i, at_dist r s x i -> (forall j, rwalk r s t j -> i < j) ->
         In x (map snd (grow r t fuel fr seen acc))).
    Proof.
      induction fuel as [| fuel IH]; intros k fr seen acc Hk Hfr Hseen Hacc Hfr' Hok.
      - exfalso. destruct fr as [| x fr]; [contradiction |].
        assert (Hx : at_dist r s x k) by (apply Hfr'; left; reflexivity).
        pose proof (at_dist_lt r vs Hr s x k Hs Hx). lia.
      - cbn [grow].
        assert (Hinv : inv k acc (seen, [])).
        { split; [exact Hseen |]. split; [exact Hok |]. intros x []. }
        destruct (layer_fold k acc Hacc fr (seen, []) (fun u Hu => proj1 (Hfr' u) Hu) Hinv)
          as ((H1 & H2 & H3) & H4 & _).
        destruct (fold_left (explore r t) fr (seen, [])) as [seen' nxt]. cbn [fst snd] in *.
        assert (Hsound : forall x, In x (map snd (nxt ++ acc)) -> rreach r s x).
        { intros x Hx. apply rreach_rwalk. rewrite map_app, in_app_iff in Hx. destruct Hx as [Hx | Hx].
          - exists (Datatypes.S k). exact (proj1 (H3 x Hx)).
          - apply Hacc in Hx as (j & _ & Hj). exists j. exact Hj. }
        destruct nxt as [| it nxt'].
        + (* no next layer: [acc] is closed, unless [t] was seen *)
          assert (Hcomp : ~ In t (map snd acc) -> forall x, rreach r s x -> In x (map snd acc)).
          2: { split; [exact Hok |]. split; [exact Hsound |]. split; [exact Hcomp |].
               intros x i Hx Ht. destruct (in_dec SF.eq_dec t (map snd acc)) as [Hin | Hn].
               - apply Hacc in Hin as (j & Lj & Hj). specialize (Ht j Hj). apply Hacc.
                 exists i. split; [lia | exact (proj1 Hx)].
               - apply (Hcomp Hn). apply rreach_rwalk. exists i. exact (proj1 Hx). }
          intros Htn x Hx.
          induction Hx as [| u v Hu IHu Hv].
          * apply Hacc. exists 0. split; [lia | constructor].
          * destruct (in_dec SF.eq_dec v (map snd acc)) as [Hin | Hn]; [exact Hin |].
            assert (Nv : ~ near k v) by (intro N; apply Hn, Hacc, N).
            destruct (proj1 (Hacc u) IHu) as (j & Lj & Hj).
            assert (Hdu : at_dist r s u k).
            { assert (Ej : j = k).
              { destruct (Nat.eq_dec j k) as [E | E]; [exact E |]. exfalso. apply Nv.
                exists (Datatypes.S j). split; [lia | exact (rwalk_snoc r _ _ _ _ Hj Hv)]. }
              subst j. split; [exact Hj |]. intros i Li Hi. apply Nv.
              exists (Datatypes.S i). split; [lia | exact (rwalk_snoc r _ _ _ _ Hi Hv)]. }
            exact (H4 Htn u v (proj2 (Hfr' u) Hdu) Hv).
        + destruct (S.mem t seen') eqn:Et.
          * (* [t] is seen: stop *)
            split; [exact H2 |]. split; [exact Hsound |]. split; [intro Hn; exfalso; exact (Hn (proj1 (H1 t) Et)) |].
            intros x i Hx Ht. apply H1 in Et. rewrite map_app, in_app_iff in Et |- *. right. apply Hacc.
            exists i. split; [| exact (proj1 Hx)]. destruct Et as [Et | Et].
            -- specialize (Ht _ (proj1 (H3 t Et))). lia.
            -- apply Hacc in Et as (j & Lj & Hj). specialize (Ht j Hj). lia.
          * assert (Htn : ~ In t (map snd ((it :: nxt') ++ acc))) by (intro Hin; apply H1 in Hin; congruence).
            assert (Hnext : forall x, In x (map snd (it :: nxt')) <-> at_dist r s x (Datatypes.S k)).
            { intro x. split; [exact (H3 x) |]. intros Hx.
              assert (Hn : ~ In x (map snd acc)).
              { intros Hin. apply Hacc in Hin as (j & Lj & Hj). exact (proj2 Hx j ltac:(lia) Hj). }
              destruct (rwalk_last r _ _ _ (proj1 Hx)) as (b & Hb & Hxb).
              assert (Hdb : at_dist r s b k).
              { split; [exact Hb |]. intros j Lj Hj.
                exact (proj2 Hx (Datatypes.S j) ltac:(lia) (rwalk_snoc r _ _ _ _ Hj Hxb)). }
              pose proof (H4 Htn b x (proj2 (Hfr' b) Hdb) Hxb) as Hin. rewrite map_app, in_app_iff in Hin.
              destruct Hin as [Hin | Hin]; [exact Hin | contradiction]. }
            apply (IH (Datatypes.S k)).
            -- lia.
            -- cbn [map rev]. intro C. apply app_eq_nil in C as [_ C]. discriminate.
            -- exact H1.
            -- intro x. rewrite map_app, in_app_iff. split.
               ++ intros [Hx | Hx].
                  ** apply Hnext in Hx. exists (Datatypes.S k). split; [lia | exact (proj1 Hx)].
                  ** apply Hacc in Hx as (j & Lj & Hj). exists j. split; [lia | exact Hj].
               ++ intros (j & Lj & Hj). destruct (in_dec SF.eq_dec x (map snd acc)) as [Hin | Hn]; [right; exact Hin |].
                  left. apply Hnext. assert (Ej : j = Datatypes.S k).
                  { destruct (Nat.eq_dec j (Datatypes.S k)) as [E | E]; [exact E |].
                    exfalso. apply Hn, Hacc. exists j. split; [lia | exact Hj]. }
                  subst j. split; [exact Hj |]. intros i Li Hi. apply Hn, Hacc. exists i. split; [lia | exact Hi].
            -- intro x. rewrite <- in_rev. exact (Hnext x).
            -- exact H2.
    Qed.

    Lemma visits_spec : okr (rev (visits vs r s t)) /\
      (forall x, In x (map snd (visits vs r s t)) -> rreach r s x) /\
      (~ In t (map snd (visits vs r s t)) -> forall x, rreach r s x -> In x (map snd (visits vs r s t))) /\
      (forall x i, at_dist r s x i -> (forall j, rwalk r s t j -> i < j) -> In x (map snd (visits vs r s t))).
    Proof.
      unfold visits. rewrite rev_involutive.
      destruct (grow_spec (length vs) 0 [s] (S.add s S.empty) [(None, s)]) as (H1 & H2 & H3 & H4).
      - reflexivity.
      - discriminate.
      - intro x. rewrite SF.mem_single. cbn. split; [intros ->; left; reflexivity | intros [-> | []]; reflexivity].
      - intro x. cbn. split.
        + intros [<- | []]. exists 0. split; [lia | constructor].
        + intros (j & Lj & Hj). replace j with 0 in Hj by lia. apply rwalk_zero in Hj. left. exact Hj.
      - intro x. cbn. split.
        + intros [<- | []]. apply at_dist_zero.
        + intros [Hx _]. apply rwalk_zero in Hx. left. exact Hx.
      - cbn. split; [exact I |]. split; [intros [] | reflexivity].
      - split; [exact H1 |]. split; [| split].
        + intros x Hx. rewrite map_rev, <- in_rev in Hx. exact (H2 x Hx).
        + intros Hn x Hx. rewrite map_rev, <- in_rev in Hn |- *. exact (H3 Hn x Hx).
        + intros x i Hx Ht. rewrite map_rev, <- in_rev. exact (H4 x i Hx Ht).
    Qed.
  End Laws.

  (** [visits] does what [max_flow] needs of a traversal. *)
  Theorem visits_ok_layers : visits_ok visits.
  Proof.
    intros vs r s t _ Hr Hs. destruct (visits_spec vs r s t Hr Hs) as (Hok & Hsound & Hcomp & _).
    split; [| split; [| split; [exact Hsound | exact Hcomp]]].
    - rewrite <- (rev_involutive (visits vs r s t)), map_rev. apply NoDup_rev, okr_nodup with r s. exact Hok.
    - intros l1 p v l2 E.
      assert (Hok' : okr r s (rev l2 ++ (p, v) :: rev l1)).
      { assert (X : rev (visits vs r s t) = rev l2 ++ (p, v) :: rev l1)
          by (rewrite E, rev_app_distr; cbn [rev]; rewrite <- app_assoc; reflexivity).
        rewrite <- X. exact Hok. }
      apply okr_mid in Hok'. clear Hok. rename Hok' into Hok. destruct p as [u |]; [| exact Hok].
      destruct Hok as (Hu & Hv & _). split; [| exact Hv]. rewrite map_rev, <- in_rev in Hu. exact Hu.
  Qed.

  (** And each parent is one edge closer to the start than its child. *)
  Theorem levels_ok_layers : levels_ok visits.
  Proof.
    intros vs r s t _ Hr Hs p v Hin. destruct (visits_spec vs r s t Hr Hs) as [Hok _].
    apply (proj1 (in_rev _ _)) in Hin. apply in_split in Hin as (A & B & E).
    assert (Hok' : okr r s (A ++ (p, v) :: B)) by (rewrite <- E; exact Hok).
    apply okr_mid in Hok'. clear Hok. rename Hok' into Hok. destruct p as [u |]; [| exact Hok]. exact (proj2 (proj2 Hok)).
  Qed.

  (** And it visits every vertex closer to the start than [t]. *)
  Theorem closer_ok_layers : closer_ok visits.
  Proof. intros vs r s t _ Hr Hs. exact (proj2 (proj2 (proj2 (visits_spec vs r s t Hr Hs)))). Qed.
End LayersLaws.
