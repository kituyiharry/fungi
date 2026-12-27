(** * Link-cut trees: the splay trees

    For LinkCutLaws.v: what [rotate] and [splay] (LinkCut.v) do to a splay
    tree of the array, as trees of indexes (LinkCutTree.v).

    - [enc a t p]: the nodes of the array [a] at the indexes of [t] are the
      splay tree [t], hanging from [p]: the parents, the children and the
      marks to turn round agree, and each [agg] is the heaviest edge of the
      subtree it heads ([agg_ok]). [encC], [top_ok]: the same for the
      frames of a zipper, and for its top.
    - [moved a a' t t' p]: [a'] is [a] with the splay tree [t] made [t'],
      the same path; the other nodes do not change.
    - [rotate_ok], [splay_loop_ok]: a rotation moves a node one up and keeps
      the path; zig, zig-zig and zig-zag, two. [splay_ok]: [splay a x]
      brings [x] to the root of its splay tree, with nothing to turn round
      at the root. *)

From Stdlib Require Import List Bool Arith Permutation Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.span Require Import LinkCutTree LinkCut.

Module LinkCutSplay (W : LawfulWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t) (A : PArraySig).
  Include LinkCut W V M A.

  Implicit Types (a : A.t node) (n : node) (t : tree) (C : list frame) (p q : option nat).

  (** **** The array *)

  Lemma rd_set_eq a i n : i < A.length a -> rd (A.set a i n) i = n.
  Proof. intro H. unfold rd. apply A.get_set_eq, H. Qed.

  Lemma rd_set_neq a i j n : i <> j -> rd (A.set a i n) j = rd a j.
  Proof. intro H. unfold rd. apply A.get_set_neq, H. Qed.

  Lemma rd_set a i j n : i < A.length a -> rd (A.set a i n) j = if Nat.eqb i j then n else rd a j.
  Proof.
    intro H. destruct (Nat.eqb_spec i j) as [<- | N]; [apply rd_set_eq, H | apply rd_set_neq, N].
  Qed.

  Lemma length_set a i n : A.length (A.set a i n) = A.length a.
  Proof. apply A.length_set. Qed.

  (** **** Edges and the heaviest *)

  Lemma leb_refl x : W.leb x x = true.
  Proof. destruct (W.leb_total x x); assumption. Qed.

  Definition kl (n : node) : list edge := match key n with Some e => [e] | None => [] end.

  (** The edges of the nodes of [t]. *)
  Definition keys (a : A.t node) (t : tree) : list edge := flat_map (fun i => kl (rd a i)) (ids t).

  (** [g] is the heaviest of [ks], if any. *)
  Definition agg_ok (g : option edge) (ks : list edge) : Prop :=
    match g with
    | None => ks = []
    | Some m => In m ks /\ forall k, In k ks -> W.leb (snd k) (snd m) = true
    end.

  Definition same_in (ks ks' : list edge) : Prop := forall k, In k ks <-> In k ks'.

  Lemma agg_ok_same g ks ks' : same_in ks ks' -> agg_ok g ks -> agg_ok g ks'.
  Proof.
    intros E. destruct g as [m |]; cbn.
    - intros [Hm Hle]. split; [apply E, Hm |]. intros k Hk. apply Hle, E, Hk.
    - intros ->. destruct ks' as [| k ks']; [reflexivity |]. exfalso. apply (proj2 (E k)). left. reflexivity.
  Qed.

  Lemma agg_ok_key n : agg_ok (key n) (kl n).
  Proof.
    unfold kl. destruct (key n) as [e |]; cbn; [| reflexivity].
    split; [left; reflexivity |]. intros k [<- | []]. apply leb_refl.
  Qed.

  Lemma heavier_ok g1 ks1 g2 ks2 : agg_ok g1 ks1 -> agg_ok g2 ks2 -> agg_ok (heavier g1 g2) (ks1 ++ ks2).
  Proof.
    destruct g1 as [e1 |], g2 as [e2 |]; cbn.
    - intros [H1 L1] [H2 L2]. destruct (W.leb (snd e1) (snd e2)) eqn:E; cbn.
      + split; [apply in_or_app; right; exact H2 |].
        intros k Hk. apply in_app_or in Hk. destruct Hk as [Hk | Hk]; [| exact (L2 k Hk)].
        exact (W.leb_trans _ _ _ (L1 k Hk) E).
      + assert (E' : W.leb (snd e2) (snd e1) = true) by (destruct (W.leb_total (snd e1) (snd e2)); congruence).
        split; [apply in_or_app; left; exact H1 |].
        intros k Hk. apply in_app_or in Hk. destruct Hk as [Hk | Hk]; [exact (L1 k Hk) |].
        exact (W.leb_trans _ _ _ (L2 k Hk) E').
    - intros H ->. rewrite app_nil_r. exact H.
    - intros -> H. exact H.
    - intros -> ->. reflexivity.
  Qed.

  Lemma same_in_refl ks : same_in ks ks.
  Proof. intro k. reflexivity. Qed.

  Lemma same_in_sym ks ks' : same_in ks ks' -> same_in ks' ks.
  Proof. intros H k. symmetry. apply H. Qed.

  Lemma same_in_trans ks1 ks2 ks3 : same_in ks1 ks2 -> same_in ks2 ks3 -> same_in ks1 ks3.
  Proof. intros H1 H2 k. rewrite (H1 k). apply H2. Qed.

  Lemma same_in_app ks1 ks1' ks2 ks2' : same_in ks1 ks1' -> same_in ks2 ks2' -> same_in (ks1 ++ ks2) (ks1' ++ ks2').
  Proof. intros H1 H2 k. rewrite !in_app_iff, (H1 k), (H2 k). reflexivity. Qed.

  Lemma same_in_comm ks1 ks2 : same_in (ks1 ++ ks2) (ks2 ++ ks1).
  Proof. intro k. rewrite !in_app_iff. tauto. Qed.

  Lemma same_in_perm ks ks' : Permutation ks ks' -> same_in ks ks'.
  Proof. intros H k. split; apply Permutation_in; [exact H | apply Permutation_sym, H]. Qed.

  Lemma keys_br a l x b r : keys a (Br l x b r) = keys a l ++ kl (rd a x) ++ keys a r.
  Proof. unfold keys. cbn [ids]. rewrite flat_map_app. reflexivity. Qed.

  Lemma keys_ids a t t' : Permutation (ids t) (ids t') -> same_in (keys a t) (keys a t').
  Proof.
    intros H k. unfold keys. rewrite !in_flat_map. split; intros (i & Hi & Hk); exists i; split; try exact Hk;
      [apply (Permutation_in _ H) | apply (Permutation_in _ (Permutation_sym H))]; exact Hi.
  Qed.

  Lemma flat_map_ext_in {X Y : Type} (f g : X -> list Y) (xs : list X) :
    (forall x, In x xs -> f x = g x) -> flat_map f xs = flat_map g xs.
  Proof.
    induction xs as [| x xs IH]; intro H; [reflexivity |]. cbn. rewrite (H x (or_introl eq_refl)), IH; [reflexivity |].
    intros y Hy. apply H. right. exact Hy.
  Qed.

  Lemma keys_same a a' t : (forall i, In i (ids t) -> key (rd a' i) = key (rd a i)) -> keys a' t = keys a t.
  Proof. intro H. unfold keys, kl. apply flat_map_ext_in. intros i Hi. rewrite (H i Hi). reflexivity. Qed.

  Lemma keys_mk a d h y b s : same_in (keys a (mk d h y b s)) (keys a h ++ kl (rd a y) ++ keys a s).
  Proof.
    destruct d; cbn [mk]; rewrite keys_br; [| apply same_in_refl].
    intro k. rewrite !in_app_iff. tauto.
  Qed.

  (** **** What the array holds *)

  (** [enc a t p]: the nodes of [a] are the tree [t], whose root has the
      parent [p], and know the heaviest edge of their subtrees. *)
  Fixpoint enc (a : A.t node) (t : tree) (p : option nat) : Prop :=
    match t with
    | Lf => True
    | Br l x b r =>
        x < A.length a /\ par (rd a x) = p /\ lc (rd a x) = root l /\ rc (rd a x) = root r /\
        rev (rd a x) = b /\ agg_ok (agg (rd a x)) (keys a (Br l x b r)) /\ enc a l (Some x) /\ enc a r (Some x)
    end.

  Lemma enc_agg a t p : enc a t p -> agg_ok (agg_at a (root t)) (keys a t).
  Proof. destruct t as [| l x b r]; cbn [root agg_at]; [reflexivity |]. intro H. apply H. Qed.

  Lemma enc_bound a t p i : enc a t p -> In i (ids t) -> i < A.length a.
  Proof.
    revert p. induction t as [| l IHl x b r IHr]; intros p H Hi; [destruct Hi |].
    destruct H as (Hx & _ & _ & _ & _ & _ & Hl & Hr). cbn [ids] in Hi. apply in_app_or in Hi.
    destruct Hi as [Hi | [<- | Hi]]; [exact (IHl _ Hl Hi) | exact Hx | exact (IHr _ Hr Hi)].
  Qed.

  (** Nothing else changed: the same tree. *)
  Lemma enc_frame a a' t p : (forall i, In i (ids t) -> rd a' i = rd a i) -> A.length a <= A.length a' ->
    enc a t p -> enc a' t p.
  Proof.
    revert p. induction t as [| l IHl x b r IHr]; intros p E Hlen H; [exact I |].
    destruct H as (Hx & Hp & Hl & Hr & Hb & Hg & El & Er).
    assert (Ex : rd a' x = rd a x) by (apply E; cbn; apply in_or_app; right; left; reflexivity).
    cbn [enc]. rewrite (keys_same a a') by (intros i Hi; rewrite (E i Hi); reflexivity).
    rewrite Ex. split; [lia |]. do 5 (split; [assumption |]).
    split; [apply IHl | apply IHr]; try assumption; intros i Hi; apply E; cbn; apply in_or_app; auto.
    right; right; exact Hi.
  Qed.

  Lemma in_br_l l x b r i : In i (ids l) -> In i (ids (Br l x b r)).
  Proof. intro H. cbn. apply in_or_app. left. exact H. Qed.

  Lemma in_br_x l x b r : In x (ids (Br l x b r)).
  Proof. cbn. apply in_or_app. right. left. reflexivity. Qed.

  Lemma in_br_r l x b r i : In i (ids r) -> In i (ids (Br l x b r)).
  Proof. intro H. cbn. apply in_or_app. right. right. exact H. Qed.

  Lemma nodup_app_disj {X : Type} (xs ys : list X) i : NoDup (xs ++ ys) -> In i xs -> ~ In i ys.
  Proof.
    induction xs as [| c xs IH]; intros H Hi; [destruct Hi |]. inversion H as [| c' xs' Hc Hn]; subst.
    destruct Hi as [<- | Hi]; [intro H2; apply Hc, in_or_app; right; exact H2 | exact (IH Hn Hi)].
  Qed.

  Lemma nodup_br l x b r : NoDup (ids (Br l x b r)) ->
    NoDup (ids l) /\ NoDup (ids r) /\ ~ In x (ids l) /\ ~ In x (ids r) /\ (forall i, In i (ids l) -> ~ In i (ids r)).
  Proof.
    cbn [ids]. intro H. pose proof (NoDup_remove_1 _ _ _ H) as H1. pose proof (NoDup_remove_2 _ _ _ H) as H2.
    split; [exact (NoDup_app_remove_r _ _ H1) |]. split; [exact (NoDup_app_remove_l _ _ H1) |].
    rewrite in_app_iff in H2. split; [tauto |]. split; [tauto |].
    intros i Hl Hr. exact (nodup_app_disj _ _ i H1 Hl Hr).
  Qed.

  (** The same tree, its root under another parent. *)
  Lemma enc_reparent a a' l x b r p q : enc a (Br l x b r) p -> NoDup (ids (Br l x b r)) ->
    rd a' x = set_par (rd a x) q -> (forall i, In i (ids l) \/ In i (ids r) -> rd a' i = rd a i) ->
    A.length a <= A.length a' -> enc a' (Br l x b r) q.
  Proof.
    intros (Hx & Hp & Hl & Hr & Hb & Hg & El & Er) Hn Ex E Hlen.
    destruct (nodup_br _ _ _ _ Hn) as (_ & _ & Hxl & Hxr & _).
    cbn [enc]. rewrite (keys_same a a').
    2: { intros i Hi. cbn in Hi. apply in_app_or in Hi. destruct Hi as [Hi | [<- | Hi]];
         [rewrite E by auto | rewrite Ex | rewrite E by auto]; reflexivity. }
    rewrite Ex. cbn [par lc rc rev agg set_par].
    split; [lia |]. split; [reflexivity |]. do 4 (split; [assumption |]).
    split; (apply (enc_frame a); [intros i Hi; apply E; auto | exact Hlen | assumption]).
  Qed.
  (** The same tree, its root, if any, under another parent. *)
  Lemma enc_reparent_any a a' t p q : enc a t p -> NoDup (ids t) ->
    (forall i, root t = Some i -> rd a' i = set_par (rd a i) q) ->
    (forall i, In i (ids t) -> root t <> Some i -> rd a' i = rd a i) ->
    A.length a <= A.length a' -> enc a' t q.
  Proof.
    destruct t as [| l x b r]; [intros; exact I |]. intros H Hn Er E Hlen.
    destruct (nodup_br _ _ _ _ Hn) as (_ & _ & Hxl & Hxr & _).
    apply (enc_reparent a a' l x b r p q H Hn (Er x eq_refl)); [| exact Hlen].
    intros i [Hi | Hi]; apply E; cbn [root];
      [apply in_br_l, Hi | intro E'; injection E' as ->; contradiction | apply in_br_r, Hi | intro E'; injection E' as ->; contradiction].
  Qed.

  (** **** Zippers *)

  (** [encC a C r ks p]: the frames [C], around a hole whose root is [r] and
      whose edges are [ks]; the top one has the parent [p]. *)
  Fixpoint encC (a : A.t node) (C : list frame) (r : option nat) (ks : list edge) (p : option nat) : Prop :=
    match C with
    | [] => True
    | Fr d y b s :: C' =>
        y < A.length a /\ par (rd a y) = top C' p /\ child (rd a y) d = r /\ child (rd a y) (negb d) = root s /\
        rev (rd a y) = b /\ agg_ok (agg (rd a y)) (ks ++ kl (rd a y) ++ keys a s) /\ enc a s (Some y) /\
        encC a C' (Some y) (ks ++ kl (rd a y) ++ keys a s) p
    end.

  (* the indexes of the frames *)
  Definition cids C : list nat := flat_map (fun f => fy f :: ids (fs f)) C.

  Lemma encC_same a C r ks ks' p : same_in ks ks' -> encC a C r ks p -> encC a C r ks' p.
  Proof.
    revert r ks ks'. induction C as [| [d y b s] C IH]; intros r ks ks' E H; [exact I |].
    destruct H as (Hy & Hp & Hc & Hs & Hb & Hg & Es & HC).
    assert (E' : same_in (ks ++ kl (rd a y) ++ keys a s) (ks' ++ kl (rd a y) ++ keys a s))
      by (apply same_in_app; [exact E | apply same_in_refl]).
    exact (conj Hy (conj Hp (conj Hc (conj Hs (conj Hb (conj (agg_ok_same _ _ _ E' Hg) (conj Es (IH _ _ _ E' HC)))))))).
  Qed.

  Lemma child_set_child n d c : child (set_child n d c) d = c.
  Proof. destruct d; reflexivity. Qed.

  Lemma child_set_child_other n d c : child (set_child n d c) (negb d) = child n (negb d).
  Proof. destruct d; reflexivity. Qed.

  Lemma enc_mk a d h y b s q : enc a (mk d h y b s) q <->
    y < A.length a /\ par (rd a y) = q /\ child (rd a y) d = root h /\ child (rd a y) (negb d) = root s /\
    rev (rd a y) = b /\ agg_ok (agg (rd a y)) (keys a h ++ kl (rd a y) ++ keys a s) /\
    enc a h (Some y) /\ enc a s (Some y).
  Proof.
    pose proof (keys_mk a d h y b s) as Ek. destruct d; cbn [mk enc child negb] in *.
    - split.
      + intros (Hy & Hp & Hl & Hr & Hb & Hg & Es & Eh).
        exact (conj Hy (conj Hp (conj Hr (conj Hl (conj Hb (conj (agg_ok_same _ _ _ Ek Hg) (conj Eh Es))))))).
      + intros (Hy & Hp & Hr & Hl & Hb & Hg & Eh & Es).
        exact (conj Hy (conj Hp (conj Hl (conj Hr (conj Hb (conj (agg_ok_same _ _ _ (same_in_sym _ _ Ek) Hg) (conj Es Eh))))))).
    - rewrite keys_br. reflexivity.
  Qed.

  (** A tree in a zipper: the frames, and the tree in the hole. *)
  Lemma enc_plug a C t p : enc a (plug C t) p <-> encC a C (root t) (keys a t) p /\ enc a t (top C p).
  Proof.
    revert t. induction C as [| [d y b s] C IH]; intro t; cbn [plug encC top].
    - split; [intro H; split; [exact I | exact H] | intros [_ H]; exact H].
    - rewrite IH, root_mk, enc_mk. pose proof (keys_mk a d t y b s) as Ek. split.
      + intros [HC (Hy & Hp & Hc & Hs & Hb & Hg & Et & Es)].
        split; [| exact Et].
        exact (conj Hy (conj Hp (conj Hc (conj Hs (conj Hb (conj Hg (conj Es (encC_same _ _ _ _ _ _ Ek HC)))))))).
      + intros [(Hy & Hp & Hc & Hs & Hb & Hg & Es & HC) Et]. split; [exact (encC_same _ _ _ _ _ _ (same_in_sym _ _ Ek) HC) |].
        exact (conj Hy (conj Hp (conj Hc (conj Hs (conj Hb (conj Hg (conj Et Es))))))).
  Qed.

  Lemma encC_frame a a' C r ks p : (forall i, In i (cids C) -> rd a' i = rd a i) -> A.length a <= A.length a' ->
    encC a C r ks p -> encC a' C r ks p.
  Proof.
    revert r ks. induction C as [| [d y b s] C IH]; intros r ks E Hlen H; [exact I |].
    destruct H as (Hy & Hp & Hc & Hs & Hb & Hg & Es & HC). cbn [cids flat_map fy fs] in E.
    assert (Ey : rd a' y = rd a y) by (apply E; left; reflexivity).
    assert (Ek : keys a' s = keys a s) by (apply keys_same; intros i Hi; rewrite E; [reflexivity | right; apply in_or_app; left; exact Hi]).
    cbn [encC]. rewrite Ey, Ek. split; [lia |]. do 5 (split; [assumption |]).
    split; [apply (enc_frame a); [intros i Hi; apply E; right; apply in_or_app; left; exact Hi | exact Hlen | exact Es] |].
    apply IH; [intros i Hi; apply E; right; apply in_or_app; right; exact Hi | exact Hlen | exact HC].
  Qed.

  (** The bottom frame pointing to another hole. *)
  Lemma encC_retarget a a' d y b s C r r' ks ks' p : encC a (Fr d y b s :: C) r ks p ->
    rd a' y = set_child (rd a y) d r' -> (forall i, In i (ids s) \/ In i (cids C) -> rd a' i = rd a i) ->
    same_in ks ks' -> A.length a <= A.length a' -> encC a' (Fr d y b s :: C) r' ks' p.
  Proof.
    intros (Hy & Hp & Hc & Hs & Hb & Hg & Es & HC) Ey E Ek Hlen.
    assert (Eks : keys a' s = keys a s) by (apply keys_same; intros i Hi; rewrite E; auto).
    assert (Ekl : kl (rd a' y) = kl (rd a y)) by (rewrite Ey; destruct d; reflexivity).
    assert (E' : same_in (ks ++ kl (rd a y) ++ keys a s) (ks' ++ kl (rd a y) ++ keys a s))
      by (apply same_in_app; [exact Ek | apply same_in_refl]).
    cbn [encC]. rewrite Eks, Ekl. split; [lia |].
    rewrite Ey, child_set_child, child_set_child_other.
    assert (Hpar : par (set_child (rd a y) d r') = par (rd a y)) by (destruct d; reflexivity).
    assert (Hrev : rev (set_child (rd a y) d r') = rev (rd a y)) by (destruct d; reflexivity).
    assert (Hagg : agg (set_child (rd a y) d r') = agg (rd a y)) by (destruct d; reflexivity).
    rewrite Hpar, Hrev, Hagg.
    split; [exact Hp |]. split; [reflexivity |]. split; [exact Hs |]. split; [exact Hb |].
    split; [exact (agg_ok_same _ _ _ E' Hg) |].
    split; [apply (enc_frame a); [intros i Hi; apply E; left; exact Hi | exact Hlen | exact Es] |].
    apply (encC_same _ _ _ _ _ _ E'). apply (encC_frame a); [intros i Hi; apply E; right; exact Hi | exact Hlen | exact HC].
  Qed.

  (** **** Changes to one tree *)

  (** [p], the parent of the path of a tree of the nodes [ns], is not one of
      them, and has none of them as a child. *)
  Definition top_ok a p (ns : list nat) : Prop :=
    forall z, p = Some z -> ~ In z ns /\ forall i, In i ns -> lc (rd a z) <> Some i /\ rc (rd a z) <> Some i.

  (** [moved a a' T T' p]: [a'] holds [T'] where [a] held [T], in the same
      order, and nothing else changed; nor did the edges of the nodes. *)
  Definition moved a a' (T T' : tree) p : Prop :=
    enc a' T' p /\ ord T' = ord T /\ Permutation (ids T') (ids T) /\ A.length a' = A.length a /\
    (forall i, ~ In i (ids T) -> rd a' i = rd a i) /\ (forall i, key (rd a' i) = key (rd a i)).

  Lemma moved_trans a1 a2 a3 T1 T2 T3 p : moved a1 a2 T1 T2 p -> moved a2 a3 T2 T3 p -> moved a1 a3 T1 T3 p.
  Proof.
    intros (_ & O1 & P1 & L1 & F1 & K1) (E2 & O2 & P2 & L2 & F2 & K2).
    split; [exact E2 |]. split; [congruence |]. split; [exact (Permutation_trans P2 P1) |].
    split; [congruence |]. split; [| intro i; rewrite K2; apply K1].
    intros i Hi. rewrite F2, F1; [reflexivity | exact Hi |]. intro H. apply Hi. exact (Permutation_in _ P1 H).
  Qed.

  Lemma moved_top_ok a a' T T' p : top_ok a p (ids T) -> moved a a' T T' p -> top_ok a' p (ids T').
  Proof.
    intros H (_ & _ & P & _ & F & _) z Ez. destruct (H z Ez) as [Hz Hc].
    rewrite (F z Hz). split; [intro H'; apply Hz, (Permutation_in _ P), H' |].
    intros i Hi. apply Hc, (Permutation_in _ P), Hi.
  Qed.

  Lemma moved_nodup a a' T T' p : moved a a' T T' p -> NoDup (ids T) -> NoDup (ids T').
  Proof. intros (_ & _ & P & _) H. exact (Permutation_NoDup (Permutation_sym P) H). Qed.

  Lemma nodup_plug C t : NoDup (ids (plug C t)) ->
    NoDup (ids t) /\ NoDup (cids C) /\ forall i, In i (ids t) -> ~ In i (cids C).
  Proof.
    intro H. pose proof (Permutation_NoDup (ids_plug_app C t) H) as H'.
    split; [exact (NoDup_app_remove_r _ _ H') |]. split; [exact (NoDup_app_remove_l _ _ H') |].
    intros i Hi. exact (nodup_app_disj _ _ i H' Hi).
  Qed.

  Lemma in_plug_cids C t i : In i (cids C) -> In i (ids (plug C t)).
  Proof. intro H. apply (Permutation_in _ (Permutation_sym (ids_plug_app C t))), in_or_app. right. exact H. Qed.

  (** **** Turning round *)

  Lemma flip_other a c i : c <> Some i -> rd (flip a c) i = rd a i.
  Proof. destruct c as [x |]; cbn [flip]; [| reflexivity]. intro H. apply rd_set_neq. congruence. Qed.

  Lemma length_flip a c : A.length (flip a c) = A.length a.
  Proof. destruct c; cbn [flip]; [apply length_set | reflexivity]. Qed.

  Lemma key_flip a c i : key (rd (flip a c) i) = key (rd a i).
  Proof.
    destruct c as [x |]; cbn [flip]; [| reflexivity].
    destruct (Nat.eq_dec x i) as [<- | N]; [| rewrite rd_set_neq by exact N; reflexivity].
    destruct (Nat.lt_ge_cases x (A.length a)) as [H | H]; [rewrite rd_set_eq by exact H; reflexivity |].
    unfold rd. rewrite !A.get_out; [reflexivity | exact H | rewrite length_set; exact H].
  Qed.

  Lemma enc_flip a t q : enc a t q -> NoDup (ids t) -> enc (flip a (root t)) (tog t) q.
  Proof.
    destruct t as [| l x b r]; [intros; exact I |]. intros H Hn. pose proof H as H0.
    destruct H as (Hx & Hp & Hl & Hr & Hb & Hg & El & Er).
    destruct (nodup_br _ _ _ _ Hn) as (_ & _ & Hxl & Hxr & _).
    cbn [root tog flip enc]. rewrite rd_set_eq by exact Hx. cbn [par lc rc rev agg set_rev].
    rewrite (keys_same a); [| intros i _; apply key_flip with (c := Some x)].
    split; [rewrite length_set; exact Hx |]. do 3 (split; [assumption |]). split; [rewrite Hb; reflexivity |].
    split; [exact Hg |].
    split; (apply (enc_frame a); [| rewrite length_set; lia | assumption]); intros i Hi;
      apply rd_set_neq; intros ->; contradiction.
  Qed.

  (** [push] gives the tree [pushed]. *)
  Lemma push_ok a C t0 x p : root t0 = Some x -> enc a (plug C t0) p -> NoDup (ids (plug C t0)) ->
    moved a (push a x) (plug C t0) (plug C (pushed t0)) p.
  Proof.
    intros Hx0 H Hn. destruct t0 as [| l x' b r]; [discriminate |]. injection Hx0 as ->.
    destruct (nodup_plug _ _ Hn) as (Hnt & HnC & Hdis).
    destruct (nodup_br _ _ _ _ Hnt) as (Hnl & Hnr & Hxl & Hxr & Hlr).
    pose proof H as H'. apply enc_plug in H'. destruct H' as [HC Ht].
    destruct Ht as (Hx & Hp & Hl & Hr & Hb & Hg & El & Er).
    unfold push. rewrite Hb. destruct b; cbn [pushed];
      [| split; [exact H | split; [reflexivity | split; [reflexivity | split; [reflexivity |
           split; [intros; reflexivity | intros; reflexivity]]]]]].
    set (n := rd a x). fold n in Hp, Hl, Hr, Hb, Hg.
    set (a1 := A.set a x (Node (par n) (rc n) (lc n) false (key n) (agg n))).
    set (a2 := flip a1 (lc n)). set (a3 := flip a2 (rc n)).
    assert (L1 : A.length a1 = A.length a) by apply length_set.
    assert (L3 : A.length a3 = A.length a) by (unfold a3, a2; rewrite !length_flip; exact L1).
    assert (K3 : forall i, key (rd a3 i) = key (rd a i)).
    { intro i. unfold a3, a2. rewrite !key_flip. unfold a1.
      destruct (Nat.eq_dec x i) as [<- | N]; [rewrite rd_set_eq by exact Hx; reflexivity | rewrite rd_set_neq by exact N; reflexivity]. }
    (* the root of [r] is not in [l], nor [x] *)
    assert (Hrl : forall i, rc n = Some i -> ~ In i (ids l) /\ i <> x).
    { intros i Ei. rewrite Hr in Ei. destruct r as [| rl ri rb rr]; [discriminate |]. injection Ei as <-.
      split; [intro Hi; exact (Hlr ri Hi (in_br_x _ _ _ _)) | intros ->; exact (Hxr (in_br_x _ _ _ _))]. }
    assert (Hlx : forall i, lc n = Some i -> i <> x).
    { intros i Ei. rewrite Hl in Ei. destruct l as [| ll li lb lr]; [discriminate |]. injection Ei as <-.
      intros ->. exact (Hxl (in_br_x _ _ _ _)). }
    assert (Hlr' : forall i j, lc n = Some i -> rc n = Some j -> i <> j).
    { intros i j Ei Ej ->. destruct (Hrl j Ej) as [Hj _]. apply Hj. rewrite Hl in Ei.
      destruct l as [| ll li lb lr]; [discriminate |]. injection Ei as <-. apply in_br_x. }
    assert (Ex : rd a3 x = Node (par n) (rc n) (lc n) false (key n) (agg n)).
    { unfold a3, a2. rewrite !flip_other; [unfold a1; apply rd_set_eq, Hx | |].
      - intro E. apply (Hlx x); [exact E | reflexivity].
      - intro E. apply (proj2 (Hrl x E)). reflexivity. }
    assert (F3 : forall i, i <> x -> lc n <> Some i -> rc n <> Some i -> rd a3 i = rd a i).
    { intros i H1 H2 H3. unfold a3, a2. rewrite !flip_other by congruence. unfold a1. apply rd_set_neq. congruence. }
    assert (Hroot : forall t i, root t = Some i -> In i (ids t)).
    { intros t i E. destruct t; [discriminate |]. injection E as <-. apply in_br_x. }
    assert (Hkeys : same_in (keys a3 (Br (tog r) x false (tog l))) (keys a (Br l x true r))).
    { rewrite (keys_same a a3) by (intros i _; apply K3). exact (keys_ids a _ _ (ids_pushed (Br l x true r))). }
    split.
    - apply enc_plug. split.
      + cbn [root]. apply (encC_same _ _ _ _ _ _ (same_in_sym _ _ Hkeys)).
        apply (encC_frame a); [| lia | exact HC]. intros i Hi.
        assert (Hni : ~ In i (ids (Br l x true r))) by (intro Hi'; exact (Hdis i Hi' Hi)).
        apply F3; [intros ->; apply Hni, in_br_x | intro E; apply Hni, in_br_l; rewrite Hl in E; exact (Hroot _ _ E)
                  | intro E; apply Hni, in_br_r; rewrite Hr in E; exact (Hroot _ _ E)].
      + cbn [enc]. rewrite Ex. cbn [par lc rc rev agg]. rewrite !root_tog.
        split; [lia |]. split; [exact Hp |]. split; [exact Hr |]. split; [exact Hl |]. split; [reflexivity |].
        split; [exact (agg_ok_same _ _ _ (same_in_sym _ _ Hkeys) Hg) |].
        assert (E1l : enc a1 l (Some x)).
        { apply (enc_frame a); [| unfold a1; rewrite length_set; lia | exact El].
          intros i Hi. unfold a1. apply rd_set_neq. intros ->. exact (Hxl Hi). }
        assert (E2l : enc a2 (tog l) (Some x)) by (unfold a2; rewrite Hl; exact (enc_flip _ _ _ E1l Hnl)).
        assert (E2r : enc a2 r (Some x)).
        { apply (enc_frame a); [| unfold a2; rewrite length_flip, L1; lia | exact Er].
          intros i Hi. unfold a2. rewrite flip_other.
          - unfold a1. apply rd_set_neq. intros ->. exact (Hxr Hi).
          - rewrite Hl. intro E. exact (Hlr i (Hroot _ _ E) Hi). }
        split.
        * unfold a3. rewrite Hr. exact (enc_flip _ _ _ E2r Hnr).
        * apply (enc_frame a2); [| unfold a3; rewrite length_flip; lia | exact E2l].
          intros i Hi. rewrite ids_tog in Hi. unfold a3. apply flip_other. rewrite Hr. intro E.
          exact (Hlr i Hi (Hroot _ _ E)).
    - split; [apply ord_plug, (ord_pushed (Br l x true r)) |].
      split; [apply ids_plug, (ids_pushed (Br l x true r)) |].
      split; [exact L3 |]. split; [| exact K3].
      intros i Hi. apply F3.
      + intros ->. apply Hi, in_plug, in_br_x.
      + intro E. apply Hi, in_plug, in_br_l. rewrite Hl in E. exact (Hroot _ _ E).
      + intro E. apply Hi, in_plug, in_br_r. rewrite Hr in E. exact (Hroot _ _ E).
  Qed.
  (** **** Rotations *)

  Lemma key_set a i n j : key n = key (rd a i) -> key (rd (A.set a i n) j) = key (rd a j).
  Proof.
    intro Hk. destruct (Nat.eq_dec i j) as [<- | N]; [| rewrite rd_set_neq by exact N; reflexivity].
    destruct (Nat.lt_ge_cases i (A.length a)) as [H | H]; [rewrite rd_set_eq by exact H; exact Hk |].
    unfold rd. rewrite !A.get_out; [reflexivity | exact H | rewrite length_set; exact H].
  Qed.

  Lemma rd_pull_other a x i : x <> i -> rd (pull a x) i = rd a i.
  Proof. intro H. unfold pull. apply rd_set_neq, H. Qed.

  Lemma rd_pull_eq a x : x < A.length a -> rd (pull a x) x =
    set_agg (rd a x) (heavier (agg_at a (lc (rd a x))) (heavier (key (rd a x)) (agg_at a (rc (rd a x))))).
  Proof. intro H. unfold pull. apply rd_set_eq, H. Qed.

  Lemma length_pull a x : A.length (pull a x) = A.length a.
  Proof. apply length_set. Qed.

  Lemma key_pull a x i : key (rd (pull a x) i) = key (rd a i).
  Proof. unfold pull. apply key_set. reflexivity. Qed.

  (** The heaviest edge of a node and its subtrees, the one side [K1], the
      other [K2]. *)
  Lemma pull_ok a x d K1 K2 : x < A.length a ->
    agg_ok (agg_at a (child (rd a x) d)) K1 -> agg_ok (agg_at a (child (rd a x) (negb d))) K2 ->
    agg_ok (agg (rd (pull a x) x)) (K1 ++ kl (rd a x) ++ K2).
  Proof.
    intros Hx H1 H2. rewrite rd_pull_eq by exact Hx. cbn [agg set_agg]. destruct d; cbn [child negb] in *.
    - apply (agg_ok_same _ (K2 ++ kl (rd a x) ++ K1)); [intro k; rewrite !in_app_iff; tauto |].
      apply heavier_ok; [exact H2 | apply heavier_ok; [apply agg_ok_key | exact H1]].
    - apply heavier_ok; [exact H1 | apply heavier_ok; [apply agg_ok_key | exact H2]].
  Qed.

  Lemma is_child_dir n d x : child n d = Some x -> child n (negb d) <> Some x -> is_child (rc n) x = d.
  Proof.
    destruct d; cbn [child negb]; intros H1 H2.
    - rewrite H1. cbn. apply Nat.eqb_refl.
    - destruct (rc n) as [j |]; cbn; [| reflexivity]. apply Nat.eqb_neq. congruence.
  Qed.

  Lemma is_child_false c y : c <> Some y -> is_child c y = false.
  Proof. destruct c as [j |]; cbn; [| reflexivity]. intro H. apply Nat.eqb_neq. congruence. Qed.

  Lemma is_child_true y : is_child (Some y) y = true.
  Proof. apply Nat.eqb_refl. Qed.

  Lemma root_in t i : root t = Some i -> In i (ids t).
  Proof. destruct t; [discriminate |]. intro E. injection E as <-. apply in_br_x. Qed.

  Lemma nodup_mid {X : Type} (xs ys : list X) c : NoDup (xs ++ c :: ys) ->
    ~ In c xs /\ ~ In c ys /\ NoDup xs /\ NoDup ys /\ (forall i, In i xs -> ~ In i ys).
  Proof.
    intro H. pose proof (NoDup_remove_1 _ _ _ H) as H1. pose proof (NoDup_remove_2 _ _ _ H) as H2.
    rewrite in_app_iff in H2. split; [tauto |]. split; [tauto |].
    split; [exact (NoDup_app_remove_r _ _ H1) |]. split; [exact (NoDup_app_remove_l _ _ H1) |].
    intros i Hi. exact (nodup_app_disj _ _ i H1 Hi).
  Qed.

  Lemma key_set_child n d c : key (set_child n d c) = key n.
  Proof. destruct d; reflexivity. Qed.

  (** [rotate] gives the tree rotated at [x]. *)
  Lemma rotate_ok a C d y S A0 x B p :
    enc a (plug C (mk d (mk d A0 x false B) y false S)) p ->
    NoDup (ids (plug C (mk d (mk d A0 x false B) y false S))) ->
    top_ok a p (ids (plug C (mk d (mk d A0 x false B) y false S))) ->
    moved a (rotate a x) (plug C (mk d (mk d A0 x false B) y false S)) (plug C (mk d A0 x false (mk d B y false S))) p.
  Proof.
    set (T0 := mk d (mk d A0 x false B) y false S). set (T1 := mk d A0 x false (mk d B y false S)).
    intros Henc Hnd Htop.
    pose proof Henc as Henc'. apply enc_plug in Henc'. destruct Henc' as [HC HH].
    unfold T0 in HH. apply enc_mk in HH. destruct HH as (Hy & Hpy & Hcy & Hsy & Hby & Hgy & EX & ES).
    rewrite root_mk in Hcy. apply enc_mk in EX. destruct EX as (Hx & Hpx & Hcx & Hbx & Hbbx & Hgx & EA & EB).
    destruct (nodup_plug _ _ Hnd) as (HnH & HnC & HdC).
    assert (PH : Permutation (ids T0) ((ids A0 ++ x :: ids B) ++ y :: ids S))
      by (unfold T0; rewrite ids_mk, ids_mk; reflexivity).
    assert (InH : forall i, In i (ids T0) <-> In i ((ids A0 ++ x :: ids B) ++ y :: ids S))
      by (intro i; split; apply Permutation_in; [exact PH | apply Permutation_sym, PH]).
    pose proof (Permutation_NoDup PH HnH) as HnL.
    destruct (nodup_mid _ _ _ HnL) as (Hy1 & HyS & HnAxB & HnS & HdAxB_S).
    destruct (nodup_mid _ _ _ HnAxB) as (HxA & HxB & HnA & HnB & HdAB).
    rewrite in_app_iff in Hy1. cbn [In] in Hy1.
    assert (Hxy : x <> y) by (intro E; apply Hy1; right; left; exact E).
    assert (HxS : ~ In x (ids S)) by (apply HdAxB_S; apply in_or_app; right; left; reflexivity).
    assert (HyA : ~ In y (ids A0)) by tauto.
    assert (HyB : ~ In y (ids B)) by tauto.
    assert (HdAS : forall i, In i (ids A0) -> ~ In i (ids S)) by (intros i Hi; apply HdAxB_S, in_or_app; left; exact Hi).
    assert (HdBS : forall i, In i (ids B) -> ~ In i (ids S)) by (intros i Hi; apply HdAxB_S, in_or_app; right; right; exact Hi).
    assert (HinH : forall i, In i (ids A0) \/ i = x \/ In i (ids B) \/ i = y \/ In i (ids S) -> In i (ids T0)).
    { intros i Hi. apply InH. rewrite !in_app_iff. cbn [In].
      destruct Hi as [H | [-> | [H | [-> | H]]]]; auto. }
    assert (HnotC : forall i, In i (ids T0) -> ~ In i (cids C)) by exact HdC.
    (* the code, step by step *)
    set (nx := rd a x) in *. set (ny := rd a y) in *.
    assert (Hd : is_child (rc ny) x = d).
    { apply is_child_dir; [exact Hcy |]. rewrite Hsy. intro E. exact (HxS (root_in _ _ E)). }
    unfold rotate. fold nx. rewrite Hpx. fold ny. rewrite Hd, Hpy. rewrite Hbx.
    set (z := top C p).
    set (a1 := A.set a y (set_child (set_par ny (Some x)) d (root B))).
    set (a2 := match root B with Some b => A.set a1 b (set_par (rd a1 b) (Some y)) | None => a1 end).
    set (a3 := A.set a2 x (set_child (set_par (rd a2 x) z) (negb d) (Some y))).
    set (a4 := match z with
               | Some z0 =>
                   if is_child (lc (rd a3 z0)) y then A.set a3 z0 (set_lc (rd a3 z0) (Some x))
                   else if is_child (rc (rd a3 z0)) y then A.set a3 z0 (set_rc (rd a3 z0) (Some x))
                   else a3
               | None => a3
               end).
    (* where the nodes are *)
    assert (Hb : forall b, root B = Some b -> In b (ids B) /\ b < A.length a /\ b <> x /\ b <> y).
    { intros b Eb. pose proof (root_in _ _ Eb) as Hb. split; [exact Hb |].
      split; [exact (enc_bound _ _ _ _ EB Hb) |]. split; intros ->; contradiction. }
    assert (HA0 : forall i, In i (ids A0) -> i <> x /\ i <> y /\ root B <> Some i /\ ~ In i (cids C)).
    { intros i Hi. split; [intros ->; contradiction |]. split; [intros ->; contradiction |].
      split; [intro E; exact (HdAB i Hi (root_in _ _ E)) |]. apply HnotC, HinH; auto. }
    assert (HS0 : forall i, In i (ids S) -> i <> x /\ i <> y /\ root B <> Some i /\ ~ In i (cids C)).
    { intros i Hi. split; [intros ->; contradiction |]. split; [intros ->; contradiction |].
      split; [intro E; exact (HdBS i (root_in _ _ E) Hi) |]. apply HnotC, HinH; auto. }
    assert (HB0 : forall i, In i (ids B) -> i <> x /\ i <> y /\ ~ In i (cids C)).
    { intros i Hi. split; [intros ->; contradiction |]. split; [intros ->; contradiction |]. apply HnotC, HinH; auto. }
    assert (HxC : ~ In x (cids C)) by (apply HnotC, HinH; auto).
    assert (HyC : ~ In y (cids C)) by (apply HnotC, HinH; auto).
    (* the array, step by step *)
    assert (R1 : forall i, rd a1 i = if Nat.eqb y i then set_child (set_par ny (Some x)) d (root B) else rd a i)
      by (intro i; unfold a1; apply rd_set, Hy).
    assert (L1 : A.length a1 = A.length a) by apply length_set.
    assert (R2 : forall i, rd a2 i = match root B with
                                     | Some b => if Nat.eqb b i then set_par (rd a b) (Some y) else rd a1 i
                                     | None => rd a1 i end).
    { intro i. unfold a2. destruct (root B) as [b |] eqn:Eb; [| reflexivity].
      destruct (Hb b eq_refl) as (_ & Hbl & _ & Hby').
      rewrite rd_set by (rewrite L1; exact Hbl). rewrite R1, (proj2 (Nat.eqb_neq y b) (not_eq_sym Hby')). reflexivity. }
    assert (L2 : A.length a2 = A.length a) by (unfold a2; destruct (root B); rewrite ?length_set; exact L1).
    assert (E2x : rd a2 x = nx).
    { rewrite R2, R1, (proj2 (Nat.eqb_neq y x) (not_eq_sym Hxy)).
      destruct (root B) as [b |] eqn:Eb; [| reflexivity]. destruct (Hb b eq_refl) as (_ & _ & Hbx' & _).
      rewrite (proj2 (Nat.eqb_neq b x) Hbx'). reflexivity. }
    assert (R3 : forall i, rd a3 i = if Nat.eqb x i then set_child (set_par nx z) (negb d) (Some y) else rd a2 i).
    { intro i. unfold a3. rewrite rd_set by (rewrite L2; exact Hx). rewrite E2x. reflexivity. }
    assert (L3 : A.length a3 = A.length a) by (unfold a3; rewrite length_set; exact L2).
    assert (R3o : forall i, i <> x -> i <> y -> root B <> Some i -> rd a3 i = rd a i).
    { intros i H1 H2 H3. rewrite R3, (proj2 (Nat.eqb_neq x i) (not_eq_sym H1)), R2.
      destruct (root B) as [b |]; [rewrite (proj2 (Nat.eqb_neq b i)) by congruence |];
        rewrite R1, (proj2 (Nat.eqb_neq y i) (not_eq_sym H2)); reflexivity. }
    assert (Ha4 : (C = [] /\ a4 = a3) \/
                  exists dz zi bz sz C', C = Fr dz zi bz sz :: C' /\ a4 = A.set a3 zi (set_child (rd a zi) dz (Some x))).
    { unfold a4, z. unfold T0 in HC. rewrite root_mk in HC.
      destruct C as [| [dz zi bz sz] C'].
      - left. split; [reflexivity |]. cbn [top]. destruct p as [z0 |]; [| reflexivity].
        destruct (Htop z0 eq_refl) as [Hz0 Hc0]. cbn [plug] in Hz0, Hc0.
        rewrite R3o; [| intros ->; apply Hz0, HinH; auto | intros ->; apply Hz0, HinH; auto
                    | intro E; apply Hz0, HinH; right; right; left; exact (root_in _ _ E)].
        destruct (Hc0 y (HinH y ltac:(auto))) as [Hl0 Hr0].
        rewrite (is_child_false _ _ Hl0), (is_child_false _ _ Hr0). reflexivity.
      - right. exists dz, zi, bz, sz, C'. split; [reflexivity |]. cbn [top].
        destruct HC as (_ & _ & Hzc & Hzs & _).
        assert (Hzi : ~ In zi (ids T0)) by (intro H'; apply (HnotC zi H'); cbn; left; reflexivity).
        assert (Hysz : root sz <> Some y) by (intro E; apply (HnotC y (HinH y ltac:(auto))); cbn; right; apply in_or_app; left; exact (root_in _ _ E)).
        rewrite R3o; [| intros ->; apply Hzi, HinH; auto | intros ->; apply Hzi, HinH; auto
                    | intro E; apply Hzi, HinH; right; right; left; exact (root_in _ _ E)].
        destruct dz; cbn [child negb] in Hzc, Hzs.
        + rewrite Hzs, (is_child_false _ _ Hysz), Hzc, is_child_true. reflexivity.
        + rewrite Hzc, is_child_true. reflexivity. }
    assert (L4 : A.length a4 = A.length a) by (destruct Ha4 as [[_ ->] | (dz & zi & bz & sz & C' & _ & ->)]; rewrite ?length_set; exact L3).
    assert (R4o : forall i, i <> x -> i <> y -> root B <> Some i -> ~ In i (cids C) -> rd a4 i = rd a i).
    { intros i H1 H2 H3 H4. destruct Ha4 as [[_ ->] | (dz & zi & bz & sz & C' & EC & ->)]; [exact (R3o i H1 H2 H3) |].
      rewrite rd_set_neq; [exact (R3o i H1 H2 H3) |]. intros ->. apply H4. rewrite EC. cbn. left. reflexivity. }
    assert (R4x : rd a4 x = set_child (set_par nx z) (negb d) (Some y)).
    { destruct Ha4 as [[_ ->] | (dz & zi & bz & sz & C' & EC & ->)];
        [| rewrite rd_set_neq by (intros ->; apply HxC; rewrite EC; cbn; left; reflexivity)];
        rewrite R3, Nat.eqb_refl; reflexivity. }
    assert (R4y : rd a4 y = set_child (set_par ny (Some x)) d (root B)).
    { assert (E : rd a3 y = set_child (set_par ny (Some x)) d (root B)).
      { rewrite R3, (proj2 (Nat.eqb_neq x y) Hxy), R2.
        destruct (root B) as [b |] eqn:Eb; [destruct (Hb b eq_refl) as (_ & _ & _ & Hby'); rewrite (proj2 (Nat.eqb_neq b y) Hby') |];
          rewrite R1, Nat.eqb_refl; reflexivity. }
      destruct Ha4 as [[_ ->] | (dz & zi & bz & sz & C' & EC & ->)]; [exact E |].
      rewrite rd_set_neq by (intros ->; apply HyC; rewrite EC; cbn; left; reflexivity). exact E. }
    assert (R4b : forall b, root B = Some b -> rd a4 b = set_par (rd a b) (Some y)).
    { intros b Eb. destruct (Hb b Eb) as (Hbi & _ & Hbx' & Hby').
      assert (E : rd a3 b = set_par (rd a b) (Some y)).
      { rewrite R3, (proj2 (Nat.eqb_neq x b) (not_eq_sym Hbx')), R2, Eb, Nat.eqb_refl. reflexivity. }
      destruct Ha4 as [[_ ->] | (dz & zi & bz & sz & C' & EC & ->)]; [exact E |].
      rewrite rd_set_neq by (intros ->; apply (proj2 (proj2 (HB0 _ Hbi))); rewrite EC; cbn; left; reflexivity). exact E. }
    assert (K4 : forall i, key (rd a4 i) = key (rd a i)).
    { assert (K3 : forall i, key (rd a3 i) = key (rd a i)).
      { intro i. rewrite R3. destruct (Nat.eqb_spec x i) as [<- | N]; [rewrite key_set_child; reflexivity |].
        rewrite R2. destruct (root B) as [b |]; [destruct (Nat.eqb_spec b i) as [<- | N']; [reflexivity |] |];
          rewrite R1; destruct (Nat.eqb_spec y i) as [<- | N'']; try reflexivity; rewrite key_set_child; reflexivity. }
      intro i. destruct Ha4 as [[_ ->] | (dz & zi & bz & sz & C' & EC & ->)]; [apply K3 |].
      rewrite key_set; [apply K3 |]. rewrite K3, key_set_child. reflexivity. }
    set (a5 := pull a4 y). set (a6 := pull a5 x).
    assert (L6 : A.length a6 = A.length a) by (unfold a6, a5; rewrite !length_pull; exact L4).
    assert (K6 : forall i, key (rd a6 i) = key (rd a i)) by (intro i; unfold a6, a5; rewrite !key_pull; apply K4).
    assert (R6o : forall i, i <> x -> i <> y -> rd a6 i = rd a4 i)
      by (intros i H1 H2; unfold a6, a5; rewrite !rd_pull_other by congruence; reflexivity).
    assert (Ry5 : rd a5 y = set_agg (rd a4 y) (heavier (agg_at a4 (lc (rd a4 y))) (heavier (key (rd a4 y)) (agg_at a4 (rc (rd a4 y))))))
      by (unfold a5; apply rd_pull_eq; lia).
    assert (R6y : rd a6 y = rd a5 y) by (unfold a6; apply rd_pull_other, Hxy).
    assert (R6x : rd a6 x = set_agg (rd a5 x) (heavier (agg_at a5 (lc (rd a5 x))) (heavier (key (rd a5 x)) (agg_at a5 (rc (rd a5 x))))))
      by (unfold a6; apply rd_pull_eq; unfold a5; rewrite length_pull; lia).
    assert (E5x : rd a5 x = rd a4 x) by (unfold a5; apply rd_pull_other; congruence).
    assert (Hkeys : same_in (keys a6 T1) (keys a T0)).
    { rewrite (keys_same a a6) by (intros i _; apply K6). apply keys_ids, ids_rotate. }
    (* the heaviest edges *)
    assert (Gy : agg_ok (agg (rd a5 y)) (keys a B ++ kl (rd a4 y) ++ keys a S)).
    { unfold a5. apply (pull_ok a4 y d); [lia | |].
      - rewrite R4y, child_set_child. destruct (root B) as [b |] eqn:Eb; [| cbn; pose proof (enc_agg _ _ _ EB) as G; rewrite Eb in G; exact G].
        cbn [agg_at]. rewrite (R4b b eq_refl). cbn [agg set_par]. pose proof (enc_agg _ _ _ EB) as G. rewrite Eb in G. exact G.
      - rewrite R4y, child_set_child_other.
        assert (Hp' : child (set_par ny (Some x)) (negb d) = child ny (negb d)) by (destruct d; reflexivity).
        rewrite Hp', Hsy. pose proof (enc_agg _ _ _ ES) as G. destruct (root S) as [si |] eqn:Es; [| exact G].
        cbn [agg_at] in *. destruct (HS0 si (root_in _ _ Es)) as (H1' & H2' & H3' & H4').
        rewrite R4o by assumption. exact G. }
    assert (Gx : agg_ok (agg (rd a6 x)) (keys a A0 ++ kl (rd a4 x) ++ (keys a B ++ kl (rd a4 y) ++ keys a S))).
    { unfold a6. rewrite <- E5x. apply (pull_ok a5 x d); [unfold a5; rewrite length_pull; lia | |].
      - rewrite E5x, R4x.
        assert (Hc' : child (set_child (set_par nx z) (negb d) (Some y)) d = child nx d)
          by (destruct d; reflexivity).
        rewrite Hc', Hcx. pose proof (enc_agg _ _ _ EA) as G. destruct (root A0) as [ai |] eqn:Ea; [| exact G].
        cbn [agg_at] in *. destruct (HA0 ai (root_in _ _ Ea)) as (H1' & H2' & H3' & H4').
        unfold a5. rewrite rd_pull_other by congruence. rewrite R4o by assumption. exact G.
      - rewrite E5x, R4x. assert (Hc' : child (set_child (set_par nx z) (negb d) (Some y)) (negb d) = Some y)
          by apply child_set_child. rewrite Hc'. cbn [agg_at]. exact Gy. }
    assert (Ekl : forall i, kl (rd a6 i) = kl (rd a4 i)) by (intro i; unfold kl; rewrite K6, K4; reflexivity).
    assert (Eks : forall t, keys a6 t = keys a t) by (intro t; apply keys_same; intros i _; apply K6).
    assert (Ekm : same_in (keys a B ++ kl (rd a4 y) ++ keys a S) (keys a6 (mk d B y false S))).
    { apply same_in_sym. eapply same_in_trans; [apply keys_mk |]. rewrite !Eks, Ekl. apply same_in_refl. }
    assert (Gx' : agg_ok (agg (rd a6 x)) (keys a6 A0 ++ kl (rd a6 x) ++ keys a6 (mk d B y false S))).
    { apply (agg_ok_same _ _ _ (same_in_app _ _ _ _ (same_in_refl _) (same_in_app _ _ _ _ (same_in_refl _) Ekm))) in Gx.
      rewrite Eks, Ekl. exact Gx. }
    assert (Gy' : agg_ok (agg (rd a6 y)) (keys a6 B ++ kl (rd a6 y) ++ keys a6 S)) by (rewrite !Eks, Ekl, R6y; exact Gy).
    assert (Hout : forall i, ~ In i (ids T0) -> ~ In i (cids C) -> rd a6 i = rd a i).
    { intros i H1' H2'. assert (Hix : i <> x) by (intros ->; apply H1', HinH; auto).
      assert (Hiy : i <> y) by (intros ->; apply H1', HinH; auto).
      assert (Hib : root B <> Some i) by (intro E; apply H1', HinH; right; right; left; exact (root_in _ _ E)).
      rewrite R6o, R4o by assumption. reflexivity. }
    split; [| split; [apply ord_plug, ord_rotate | split; [apply ids_plug, ids_rotate | split; [exact L6 | split; [| exact K6]]]]].
    2: { intros i Hi. apply Hout; intro H'; apply Hi; [apply in_plug, H' | apply in_plug_cids, H']. }
    apply enc_plug. split.
    - unfold T1. rewrite root_mk. unfold T0 in HC. rewrite root_mk in HC.
      destruct Ha4 as [[EC _] | (dz & zi & bz & sz & C' & EC & Ea4)]; [rewrite EC; exact I |].
      rewrite EC in HC |- *. assert (Hzl : zi < A.length a) by apply HC.
      rewrite EC in HnC, HxC, HyC, HnotC. cbn [cids flat_map fy fs] in HnC, HxC, HyC, HnotC.
      apply (encC_retarget a a6 dz zi bz sz C' (Some y) (Some x) (keys a T0) (keys a6 T1) p HC).
      + rewrite R6o by (intros ->; first [apply HxC; left; reflexivity | apply HyC; left; reflexivity]).
        rewrite Ea4. apply rd_set_eq. lia.
      + intros i Hi. assert (Hic : In i (ids sz ++ cids C')) by (apply in_or_app; exact Hi).
        assert (Hzi : zi <> i) by (intros ->; inversion HnC; contradiction).
        rewrite R6o by (intros ->; first [apply HxC; right; exact Hic | apply HyC; right; exact Hic]).
        rewrite Ea4, rd_set_neq by exact Hzi. apply R3o.
        * intros ->. apply HxC. right. exact Hic.
        * intros ->. apply HyC. right. exact Hic.
        * intro E. apply (HnotC i); [apply HinH; right; right; left; exact (root_in _ _ E) | right; exact Hic].
      + apply same_in_sym, Hkeys.
      + lia.
    - unfold T1. apply enc_mk.
      assert (Fx6 : par (rd a6 x) = z /\ child (rd a6 x) d = root A0 /\ child (rd a6 x) (negb d) = Some y /\
                    rev (rd a6 x) = false).
      { rewrite R6x, E5x, R4x.
        destruct d; cbn [child negb set_child set_agg set_par set_lc set_rc par lc rc rev agg] in Hcx, Hbbx |- *;
          repeat split; assumption. }
      destruct Fx6 as (Fx1 & Fx2 & Fx3 & Fx4).
      split; [lia |]. split; [exact Fx1 |]. split; [exact Fx2 |].
      split; [rewrite Fx3, root_mk; reflexivity |]. split; [exact Fx4 |]. split; [exact Gx' |].
      split.
      + apply (enc_frame a); [| lia | exact EA]. intros i Hi. destruct (HA0 i Hi) as (H1' & H2' & H3' & H4').
        rewrite R6o, R4o by assumption. reflexivity.
      + apply enc_mk.
        assert (Fy6 : par (rd a6 y) = Some x /\ child (rd a6 y) d = root B /\ child (rd a6 y) (negb d) = root S /\
                      rev (rd a6 y) = false).
        { rewrite R6y, Ry5, R4y.
          destruct d; cbn [child negb set_child set_agg set_par set_lc set_rc par lc rc rev agg] in Hsy, Hby |- *;
            repeat split; assumption. }
        destruct Fy6 as (Fy1 & Fy2 & Fy3 & Fy4).
        split; [lia |]. split; [exact Fy1 |]. split; [exact Fy2 |]. split; [exact Fy3 |]. split; [exact Fy4 |].
        split; [exact Gy' |].
        split.
        * apply (enc_reparent_any a a6 B (Some x) (Some y) EB HnB); [| | lia].
          -- intros i Ei. destruct (Hb i Ei) as (_ & _ & Hix & Hiy). rewrite R6o by assumption. exact (R4b i Ei).
          -- intros i Hi Ei. destruct (HB0 i Hi) as (H1' & H2' & H3'). rewrite R6o, R4o by (auto || congruence). reflexivity.
        * apply (enc_frame a); [| lia | exact ES]. intros i Hi. destruct (HS0 i Hi) as (H1' & H2' & H3' & H4').
          rewrite R6o, R4o by assumption. reflexivity.
  Qed.
  (** **** Splaying *)

  Lemma moved_refl a T p : enc a T p -> moved a a T T p.
  Proof.
    intro H. split; [exact H |]. split; [reflexivity |]. split; [reflexivity |]. split; [reflexivity |].
    split; intros; reflexivity.
  Qed.

  (** [x] is the root of its splay tree when the zipper has no frames. *)
  Lemma is_root_spec a C t x p : root t = Some x -> enc a (plug C t) p -> NoDup (ids (plug C t)) ->
    top_ok a p (ids (plug C t)) -> is_root a x = match C with [] => true | _ => false end.
  Proof.
    intros Hx H Hn Ht. pose proof H as H'. apply enc_plug in H'. destruct H' as [HC Et].
    destruct t as [| l x' b r]; [discriminate |]. injection Hx as ->. destruct Et as (_ & Hp & _).
    unfold is_root. rewrite Hp. destruct C as [| [d y b' s] C'].
    - cbn [top]. destruct p as [z |]; [| reflexivity]. destruct (Ht z eq_refl) as [_ Hc].
      destruct (Hc x (in_plug [] _ _ (in_br_x l x b r))) as [H1 H2].
      rewrite (is_child_false _ _ H1), (is_child_false _ _ H2). reflexivity.
    - cbn [top]. destruct HC as (_ & _ & Hc & _). cbn [root] in Hc.
      destruct d; cbn [child] in Hc; rewrite Hc, is_child_true; cbn; [rewrite orb_true_r |]; reflexivity.
  Qed.

  Lemma pushed_mk_any (d : bool) h (y : nat) (b : bool) s :
    pushed (mk d h y b s) = mk (xorb b d) (if b then tog h else h) y false (if b then tog s else s).
  Proof. destruct b, d; reflexivity. Qed.

  Lemma tog_mk_any (b d : bool) h (y : nat) (b' : bool) s : (if b then tog (mk d h y b' s) else mk d h y b' s) = mk d h y (xorb b b') s.
  Proof. destruct b, d; reflexivity. Qed.

  Lemma root_if_tog (b : bool) t : root (if b then tog t else t) = root t.
  Proof. destruct b; [apply root_tog | reflexivity]. Qed.

  Lemma pushed_br t x : root t = Some x -> exists l r, pushed t = Br l x false r.
  Proof. destruct t as [| l x' [] r]; [discriminate | |]; intro E; injection E as ->; eexists _, _; reflexivity. Qed.

  Lemma br_as_mk d l x r : Br l x false r = mk d (if d then r else l) x false (if d then l else r).
  Proof. destruct d; reflexivity. Qed.

  (** Which side of [y] the hole is on, as [splay_loop] reads it. *)
  Lemma dir_ok a d y b s C t x p : enc a (plug (Fr d y b s :: C) t) p -> NoDup (ids (plug (Fr d y b s :: C) t)) ->
    root t = Some x -> is_child (rc (rd a y)) x = d.
  Proof.
    intros H Hn Hx. apply enc_plug in H. destruct H as [HC _]. destruct HC as (_ & _ & Hc & Hs & _).
    rewrite Hx in Hc. apply is_child_dir; [exact Hc |]. rewrite Hs. intro E.
    destruct (nodup_plug _ _ Hn) as (_ & _ & D). apply (D x (root_in _ _ Hx)).
    cbn. right. apply in_or_app. left. exact (root_in _ _ E).
  Qed.

  Lemma splay_loop_ok fuel : forall a C t x p, root t = Some x -> enc a (plug C t) p -> NoDup (ids (plug C t)) ->
    top_ok a p (ids (plug C t)) -> length C <= fuel ->
    exists t', moved a (splay_loop a x fuel) (plug C t) t' p /\ root t' = Some x.
  Proof.
    induction fuel as [| k IH]; intros a C t x p Hx H Hn Ht Hl.
    { destruct C; [| cbn in Hl; lia]. exists t. split; [apply moved_refl, H | exact Hx]. }
    cbn [splay_loop]. rewrite (is_root_spec a C t x p Hx H Hn Ht).
    destruct C as [| [dy y by0 sy] C1]; [exists t; split; [apply moved_refl, H | exact Hx] |].
    assert (Hpx : par (rd a x) = Some y).
    { apply enc_plug in H. destruct H as [_ Et]. destruct t as [| l x' b r]; [discriminate |]. injection Hx as ->. apply Et. }
    rewrite Hpx.
    change (plug (Fr dy y by0 sy :: C1) t) with (plug C1 (mk dy t y by0 sy)) in H, Hn, Ht |- *.
    rewrite (is_root_spec a C1 (mk dy t y by0 sy) y p (root_mk _ _ _ _ _) H Hn Ht).
    destruct C1 as [| [dz z bz sz] C2].
    - (* zig *)
      pose proof (push_ok a [] (mk dy t y by0 sy) y p (root_mk _ _ _ _ _) H Hn) as M1.
      rewrite pushed_mk_any in M1. set (a1 := push a y) in *.
      set (t1 := if by0 then tog t else t) in M1. set (dy1 := xorb by0 dy) in M1. set (sy1 := if by0 then tog sy else sy) in M1.
      assert (Hx1 : root t1 = Some x) by (unfold t1; rewrite root_if_tog; exact Hx).
      pose proof (moved_nodup _ _ _ _ _ M1 Hn) as Hn1. pose proof (moved_top_ok _ _ _ _ _ Ht M1) as Ht1.
      pose proof (push_ok a1 [Fr dy1 y false sy1] t1 x p Hx1 (proj1 M1) Hn1) as M2.
      set (a2 := push a1 x) in *.
      destruct (pushed_br t1 x Hx1) as (l2 & r2 & E2). rewrite E2, (br_as_mk dy1) in M2.
      set (A2 := if dy1 then r2 else l2) in M2. set (B2 := if dy1 then l2 else r2) in M2.
      change (plug [Fr dy1 y false sy1] t1) with (plug [] (mk dy1 t1 y false sy1)) in M2 |- *.
      change (plug [Fr dy1 y false sy1] (mk dy1 A2 x false B2)) with (plug [] (mk dy1 (mk dy1 A2 x false B2) y false sy1)) in M2.
      pose proof (moved_nodup _ _ _ _ _ M2 Hn1) as Hn2. pose proof (moved_top_ok _ _ _ _ _ Ht1 M2) as Ht2.
      pose proof (rotate_ok a2 [] dy1 y sy1 A2 x B2 p (proj1 M2) Hn2 Ht2) as M3.
      set (a3 := rotate a2 x) in *.
      pose proof (moved_nodup _ _ _ _ _ M3 Hn2) as Hn3. pose proof (moved_top_ok _ _ _ _ _ Ht2 M3) as Ht3.
      destruct (IH a3 [] (mk dy1 A2 x false (mk dy1 B2 y false sy1)) x p (root_mk _ _ _ _ _) (proj1 M3) Hn3 Ht3
                  ltac:(cbn; lia)) as (t' & M4 & Hr).
      exists t'. split; [| exact Hr].
      exact (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _ M1 M2) M3) M4).
    - (* zig-zig or zig-zag *)
      assert (Hpy : par (rd a y) = Some z).
      { apply enc_plug in H. destruct H as [_ Ey]. apply enc_mk in Ey. apply Ey. }
      rewrite Hpy.
      change (plug (Fr dz z bz sz :: C2) (mk dy t y by0 sy)) with (plug C2 (mk dz (mk dy t y by0 sy) z bz sz)) in H, Hn, Ht |- *.
      pose proof (push_ok a C2 (mk dz (mk dy t y by0 sy) z bz sz) z p (root_mk _ _ _ _ _) H Hn) as M1.
      rewrite pushed_mk_any, tog_mk_any in M1. set (a1 := push a z) in *.
      set (dz1 := xorb bz dz) in M1. set (sz1 := if bz then tog sz else sz) in M1. set (by1 := xorb bz by0) in M1.
      pose proof (moved_nodup _ _ _ _ _ M1 Hn) as Hn1. pose proof (moved_top_ok _ _ _ _ _ Ht M1) as Ht1.
      change (plug C2 (mk dz1 (mk dy t y by1 sy) z false sz1)) with (plug (Fr dz1 z false sz1 :: C2) (mk dy t y by1 sy)) in M1, Hn1, Ht1.
      pose proof (push_ok a1 (Fr dz1 z false sz1 :: C2) (mk dy t y by1 sy) y p (root_mk _ _ _ _ _) (proj1 M1) Hn1) as M2.
      rewrite pushed_mk_any in M2. set (a2 := push a1 y) in *.
      set (t1 := if by1 then tog t else t) in M2. set (dy1 := xorb by1 dy) in M2. set (sy1 := if by1 then tog sy else sy) in M2.
      assert (Hx1 : root t1 = Some x) by (unfold t1; rewrite root_if_tog; exact Hx).
      pose proof (moved_nodup _ _ _ _ _ M2 Hn1) as Hn2. pose proof (moved_top_ok _ _ _ _ _ Ht1 M2) as Ht2.
      change (plug (Fr dz1 z false sz1 :: C2) (mk dy1 t1 y false sy1)) with (plug (Fr dy1 y false sy1 :: Fr dz1 z false sz1 :: C2) t1) in M2, Hn2, Ht2.
      pose proof (push_ok a2 (Fr dy1 y false sy1 :: Fr dz1 z false sz1 :: C2) t1 x p Hx1 (proj1 M2) Hn2) as M3.
      set (a3 := push a2 x) in *.
      destruct (pushed_br t1 x Hx1) as (l3 & r3 & E3). rewrite E3 in M3.
      pose proof (moved_nodup _ _ _ _ _ M3 Hn2) as Hn3. pose proof (moved_top_ok _ _ _ _ _ Ht2 M3) as Ht3.
      assert (Dy : is_child (rc (rd a3 y)) x = dy1) by exact (dir_ok _ _ _ _ _ _ _ _ _ (proj1 M3) Hn3 eq_refl).
      assert (Dz : is_child (rc (rd a3 z)) y = dz1).
      { exact (dir_ok a3 dz1 z false sz1 C2 (mk dy1 (Br l3 x false r3) y false sy1) y p (proj1 M3) Hn3 (root_mk _ _ _ _ _)). }
      rewrite Dy, Dz. clear Dy Dz. clearbody dz1 dy1 sz1 sy1 by1 t1.
      destruct (Bool.eqb dy1 dz1) eqn:Edd.
      + (* zig-zig: [y] up, then [x] *)
        apply Bool.eqb_prop in Edd. subst dz1.
        rewrite (br_as_mk dy1) in M3, Hn3, Ht3.
        set (A4 := if dy1 then r3 else l3) in *. set (B4 := if dy1 then l3 else r3) in *.
        change (plug (Fr dy1 y false sy1 :: Fr dy1 z false sz1 :: C2) (mk dy1 A4 x false B4))
          with (plug C2 (mk dy1 (mk dy1 (mk dy1 A4 x false B4) y false sy1) z false sz1)) in M3, Hn3, Ht3.
        pose proof (rotate_ok a3 C2 dy1 z sz1 (mk dy1 A4 x false B4) y sy1 p (proj1 M3) Hn3 Ht3) as M4.
        set (a4 := rotate a3 y) in *.
        pose proof (moved_nodup _ _ _ _ _ M4 Hn3) as Hn4. pose proof (moved_top_ok _ _ _ _ _ Ht3 M4) as Ht4.
        pose proof (rotate_ok a4 C2 dy1 y (mk dy1 sy1 z false sz1) A4 x B4 p (proj1 M4) Hn4 Ht4) as M5.
        set (a5 := rotate a4 x) in *.
        pose proof (moved_nodup _ _ _ _ _ M5 Hn4) as Hn5. pose proof (moved_top_ok _ _ _ _ _ Ht4 M5) as Ht5.
        destruct (IH a5 C2 _ x p (root_mk _ _ _ _ _) (proj1 M5) Hn5 Ht5 ltac:(cbn in Hl; lia)) as (t' & M6 & Hr).
        exists t'. split; [| exact Hr].
        refine (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _
                 (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _ M1 M2) M3) M4) M5) M6).
      + (* zig-zag: [x] up twice *)
        assert (Edz : dz1 = negb dy1) by (destruct dy1, dz1; cbn in Edd |- *; congruence). subst dz1.
        rewrite (br_as_mk dy1) in M3, Hn3, Ht3.
        set (A4 := if dy1 then r3 else l3) in *. set (B4 := if dy1 then l3 else r3) in *.
        change (plug (Fr dy1 y false sy1 :: Fr (negb dy1) z false sz1 :: C2) (mk dy1 A4 x false B4))
          with (plug (Fr (negb dy1) z false sz1 :: C2) (mk dy1 (mk dy1 A4 x false B4) y false sy1)) in M3, Hn3, Ht3.
        pose proof (rotate_ok a3 (Fr (negb dy1) z false sz1 :: C2) dy1 y sy1 A4 x B4 p (proj1 M3) Hn3 Ht3) as M4.
        set (a4 := rotate a3 x) in *.
        pose proof (moved_nodup _ _ _ _ _ M4 Hn3) as Hn4. pose proof (moved_top_ok _ _ _ _ _ Ht3 M4) as Ht4.
        change (plug (Fr (negb dy1) z false sz1 :: C2) (mk dy1 A4 x false (mk dy1 B4 y false sy1)))
          with (plug C2 (mk (negb dy1) (mk dy1 A4 x false (mk dy1 B4 y false sy1)) z false sz1)) in M4, Hn4, Ht4.
        rewrite (mk_neg dy1 A4 x false (mk dy1 B4 y false sy1)) in M4, Hn4, Ht4.
        pose proof (rotate_ok a4 C2 (negb dy1) z sz1 (mk dy1 B4 y false sy1) x A4 p (proj1 M4) Hn4 Ht4) as M5.
        set (a5 := rotate a4 x) in *.
        pose proof (moved_nodup _ _ _ _ _ M5 Hn4) as Hn5. pose proof (moved_top_ok _ _ _ _ _ Ht4 M5) as Ht5.
        destruct (IH a5 C2 _ x p (root_mk _ _ _ _ _) (proj1 M5) Hn5 Ht5 ltac:(cbn in Hl; lia)) as (t' & M6 & Hr).
        exists t'. split; [| exact Hr].
        refine (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _
                 (moved_trans _ _ _ _ _ _ _ (moved_trans _ _ _ _ _ _ _ M1 M2) M3) M4) M5) M6).
  Qed.
  Lemma plug_app C1 C2 t : plug (C1 ++ C2) t = plug C2 (plug C1 t).
  Proof. revert t. induction C1 as [| [d y b s] C1 IH]; intro t; [reflexivity |]. cbn [app plug]. apply IH. Qed.

  (** Each node of a tree is the root of a subtree, in a zipper. *)
  Lemma find_zipper t x : In x (ids t) -> exists C t0, plug C t0 = t /\ root t0 = Some x.
  Proof.
    induction t as [| l IHl y b r IHr]; intro H; [destruct H |]. cbn [ids] in H.
    destruct (Nat.eq_dec x y) as [-> | N]; [exists [], (Br l y b r); split; reflexivity |].
    apply in_app_or in H. destruct H as [H | [E | H]]; [| congruence |].
    - destruct (IHl H) as (C & t0 & E & Er). exists (C ++ [Fr false y b r]), t0.
      rewrite plug_app, E. split; [reflexivity | exact Er].
    - destruct (IHr H) as (C & t0 & E & Er). exists (C ++ [Fr true y b l]), t0.
      rewrite plug_app, E. split; [reflexivity | exact Er].
  Qed.

  Lemma nodup_bound xs k : NoDup xs -> (forall i, In i xs -> i < k) -> length xs <= k.
  Proof.
    intros Hn Hb. rewrite <- (length_seq k 0). apply NoDup_incl_length; [exact Hn |].
    intros i Hi. apply in_seq. specialize (Hb i Hi). lia.
  Qed.

  (** [splay a x]: the tree of [x], with [x] at its root, not to be turned
      round; the same path, and nothing else changed. *)
  Lemma splay_ok a t x p : In x (ids t) -> enc a t p -> NoDup (ids t) -> top_ok a p (ids t) ->
    exists l r, moved a (splay a x) t (Br l x false r) p.
  Proof.
    intros Hx H Hn Ht. destruct (find_zipper t x Hx) as (C & t0 & <- & Hr).
    assert (Hl : length C <= A.length a).
    { pose proof (size_plug_ge C t0) as G. rewrite <- (length_ids (plug C t0)) in G.
      pose proof (nodup_bound _ (A.length a) Hn (fun i Hi => enc_bound _ _ _ _ H Hi)). lia. }
    destruct (splay_loop_ok (A.length a) a C t0 x p Hr H Hn Ht Hl) as (t' & M1 & Hr').
    pose proof (moved_nodup _ _ _ _ _ M1 Hn) as Hn1.
    pose proof (push_ok _ [] t' x p Hr' (proj1 M1) Hn1) as M2.
    destruct (pushed_br t' x Hr') as (l & r & E). rewrite E in M2.
    exists l, r. exact (moved_trans _ _ _ _ _ _ _ M1 M2).
  Qed.
End LinkCutSplay.
