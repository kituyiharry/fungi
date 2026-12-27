(** * Link-cut trees: the paths

    For LinkCutLaws.v: the whole array as a forest. [good a S] says that
    the splay trees [S] cover the array, each with the node its path hangs
    from ([g_enc], [g_cover], [g_nodup]), and that going up from a node
    always ends ([g_acc]): the links ([links S]), from each node to its
    parent in the forest, make a forest.

    - [access_ok], [evert_ok], [find_root_ok]: [access], [evert] and
      [find_root] keep the links (as a set: [evert] turns the path round)
      and the edges of the nodes ([kept]), and leave [v] where LinkCut.v
      says.
    - [hang_ok], [unhang_ok]: [hang a x y] adds the link [x - y], when [x]
      and [y] are apart ([nconn]); [unhang a u v] takes it out.
    - [roots_conn]: two roots of the forest that are joined are equal.
    - [path_ok]: after [evert u], [find_root v] is [u] only if [u] and [v]
      are joined; then the [agg] of [u] is the heaviest edge of the nodes on
      a path of links from [u] to [v] with no node twice ([walk]). *)

From Stdlib Require Import List Bool Arith Permutation Lia Relations Transitive_Closure.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.span Require Import Forest LinkCutTree LinkCut LinkCutSplay.

Module LinkCutPaths (W : LawfulWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t) (A : PArraySig).
  Include LinkCutSplay W V M A.

  Implicit Types (a : A.t node) (t : tree) (p q : option nat).

  (** **** The splay trees of the whole array *)

  (** A splay tree, and the node its path hangs from, if any. *)
  Definition sp : Type := (tree * option nat)%type.

  Definition sids (S : list sp) : list nat := flat_map (fun tp => ids (fst tp)) S.

  (** The links of the forest: each from a node to its parent. *)
  Definition links (S : list sp) : list (nat * nat) := flat_map (fun tp => pairs (ord (fst tp)) (snd tp)) S.

  (** [up S j i]: [j] is the parent of [i]. *)
  Definition up (S : list sp) (j i : nat) : Prop := In (i, j) (links S).

  (** [i] and [j] are linked, one way or the other. *)
  Definition adj (S : list sp) (i j : nat) : Prop := In (i, j) (links S) \/ In (j, i) (links S).

  Definition ledges (S : list sp) : list (nat * nat * unit) := map (fun ij => (fst ij, snd ij, tt)) (links S).

  (** [i] and [j] are in the same tree of the forest. *)
  Definition nconn (S : list sp) : nat -> nat -> Prop := conn (ledges S).

  (** [good a S]: the array holds the splay trees [S], which hold each of
      its nodes once, and the parents lead up to roots. *)
  Record good a (S : list sp) : Prop := {
    g_enc : forall t p, In (t, p) S -> enc a t p;
    g_nodup : NoDup (sids S);
    g_cover : forall i, i < A.length a -> In i (sids S);
    g_pp : forall t z, In (t, Some z) S -> In z (sids S) /\ ~ In z (ids t);
    g_acc : forall i, Acc (up S) i }.

  (** Nothing changed but the splay trees: the same length, the same edges. *)
  Definition kept a a' : Prop := A.length a' = A.length a /\ forall i, key (rd a' i) = key (rd a i).

  Lemma kept_trans a1 a2 a3 : kept a1 a2 -> kept a2 a3 -> kept a1 a3.
  Proof. intros [L1 K1] [L2 K2]. split; [lia |]. intro i. rewrite K2. apply K1. Qed.

  (** **** Lists *)

  Lemma perm_flat_map {X Y : Type} (f : X -> list Y) xs ys :
    Permutation xs ys -> Permutation (flat_map f xs) (flat_map f ys).
  Proof.
    induction 1 as [| x xs ys _ IH | x y xs | xs ys zs _ IH1 _ IH2]; cbn.
    - reflexivity.
    - apply Permutation_app_head, IH.
    - rewrite !app_assoc. apply Permutation_app_tail, Permutation_app_comm.
    - rewrite IH1. exact IH2.
  Qed.

  Lemma nodup_app_intro {X : Type} (xs ys : list X) :
    NoDup xs -> NoDup ys -> (forall i, In i xs -> ~ In i ys) -> NoDup (xs ++ ys).
  Proof.
    induction xs as [| x xs IH]; intros Hx Hy D; [exact Hy |]. inversion Hx as [| ? ? Hn Hx']. subst. cbn.
    constructor.
    - intro H. apply in_app_or in H. destruct H as [H | H]; [contradiction | exact (D x (or_introl eq_refl) H)].
    - apply IH; [exact Hx' | exact Hy |]. intros i Hi. apply D. right. exact Hi.
  Qed.

  Lemma nodup_app_l {X : Type} (xs ys : list X) : NoDup (xs ++ ys) -> NoDup xs.
  Proof.
    induction xs as [| x xs IH]; intro H; [constructor |]. cbn in H. apply NoDup_cons_iff in H. destruct H as [Hx H].
    constructor; [intro H'; apply Hx, in_or_app; left; exact H' | exact (IH H)].
  Qed.

  Lemma nodup_app_r {X : Type} (xs ys : list X) : NoDup (xs ++ ys) -> NoDup ys.
  Proof. induction xs as [| x xs IH]; intro H; [exact H |]. cbn in H. apply NoDup_cons_iff in H. exact (IH (proj2 H)). Qed.

  Lemma fst_unique {X Y : Type} (l : list (X * Y)) x y y' :
    NoDup (map fst l) -> In (x, y) l -> In (x, y') l -> y = y'.
  Proof.
    induction l as [| [x0 y0] l IH]; intros Hn H H'; [destruct H |]. inversion Hn as [| ? ? Hx Hn']. subst.
    destruct H as [E | H], H' as [E' | H'].
    - congruence.
    - exfalso. apply Hx. injection E as E1 _. subst x0. change x with (fst (x, y')). apply in_map, H'.
    - exfalso. apply Hx. injection E' as E1 _. subst x0. change x with (fst (x, y)). apply in_map, H.
    - exact (IH Hn' H H').
  Qed.

  (** One place in a list with no duplicates. *)
  Lemma nodup_split {X : Type} (xs1 xs2 ys1 ys2 : list X) x :
    NoDup (xs1 ++ x :: xs2) -> xs1 ++ x :: xs2 = ys1 ++ x :: ys2 -> xs1 = ys1 /\ xs2 = ys2.
  Proof.
    revert ys1. induction xs1 as [| z xs1 IH]; intros ys1 Hn E; destruct ys1 as [| y ys1]; cbn in E, Hn;
      apply NoDup_cons_iff in Hn; destruct Hn as [Hx Hn'].
    - injection E as E2. subst. split; reflexivity.
    - injection E as E1 E2. exfalso. apply Hx. rewrite E2. apply in_or_app. right. left. reflexivity.
    - injection E as E1 E2. subst z. exfalso. apply Hx. apply in_or_app. right. left. reflexivity.
    - injection E as E1 E2. subst z. destruct (IH ys1 Hn' E2) as [-> ->]. split; reflexivity.
  Qed.

  Lemma size_zero t : size t = 0 -> t = Lf.
  Proof. destruct t; cbn; [reflexivity | lia]. Qed.

  Lemma ord_nil t : ord t = [] -> t = Lf.
  Proof. intro E. apply size_zero. rewrite <- length_ord, E. reflexivity. Qed.

  Lemma ord_single t u : ord t = [u] -> exists b, t = Br Lf u b Lf.
  Proof.
    intro E. pose proof (length_ord t) as L. rewrite E in L. cbn in L.
    destruct t as [| l x b r]; [discriminate |]. cbn in L.
    assert (El : l = Lf) by (apply size_zero; lia). assert (Er : r = Lf) by (apply size_zero; lia). subst.
    exists b. destruct b; cbn in E; injection E as ->; reflexivity.
  Qed.

  (** **** The splay trees and their links *)

  Lemma in_sids S i : In i (sids S) <-> exists t p, In (t, p) S /\ In i (ids t).
  Proof.
    unfold sids. rewrite in_flat_map. split.
    - intros ([t p] & H & Hi). exists t, p. split; assumption.
    - intros (t & p & H & Hi). exists (t, p). split; assumption.
  Qed.

  Lemma in_links S i j : In (i, j) (links S) <-> exists t p, In (t, p) S /\ In (i, j) (pairs (ord t) p).
  Proof.
    unfold links. rewrite in_flat_map. split.
    - intros ([t p] & H & Hi). exists t, p. split; assumption.
    - intros (t & p & H & Hi). exists (t, p). split; assumption.
  Qed.

  Lemma links_fst S i j : In (i, j) (links S) -> In i (sids S).
  Proof.
    rewrite in_links, in_sids. intros (t & p & H & Hi). exists t, p. split; [exact H |].
    apply in_ord. exact (in_pairs_fst _ _ _ _ Hi).
  Qed.

  Lemma sids_perm S S' : Permutation S S' -> Permutation (sids S) (sids S').
  Proof. apply perm_flat_map. Qed.

  Lemma links_perm S S' : Permutation S S' -> Permutation (links S) (links S').
  Proof. apply perm_flat_map. Qed.

  Lemma acc_sub {X : Type} (R R' : X -> X -> Prop) : (forall j i, R' j i -> R j i) -> forall i, Acc R i -> Acc R' i.
  Proof. intros H i Ha. induction Ha as [i _ IH]. constructor. intros j Hj. apply IH, H, Hj. Qed.

  Lemma good_perm a S S' : Permutation S S' -> good a S -> good a S'.
  Proof.
    intros P G. pose proof (sids_perm _ _ P) as Pi. pose proof (links_perm _ _ P) as Pl. split.
    - intros t p H. apply (g_enc _ _ G). apply (Permutation_in _ (Permutation_sym P)), H.
    - apply (Permutation_NoDup Pi), (g_nodup _ _ G).
    - intros i Hi. apply (Permutation_in _ Pi), (g_cover _ _ G), Hi.
    - intros t z H. destruct (g_pp _ _ G t z (Permutation_in _ (Permutation_sym P) H)) as [H1 H2].
      split; [apply (Permutation_in _ Pi), H1 | exact H2].
    - intro i. apply (acc_sub (up S)); [| apply (g_acc _ _ G)].
      intros j k Hj. unfold up in *. apply (Permutation_in _ (Permutation_sym Pl)), Hj.
  Qed.

  (** Each node has one parent at most. *)
  Lemma nodup_fst_links S : NoDup (sids S) -> NoDup (map fst (links S)).
  Proof.
    induction S as [| [t p] S IH]; intro Hn; [constructor |]. unfold links. cbn [flat_map fst snd].
    fold (links S). rewrite map_app. unfold sids in Hn. cbn [flat_map fst] in Hn. fold (sids S) in Hn.
    destruct (incl_fst_pairs (ord t) p) as [Hi Hd].
    apply nodup_app_intro.
    - apply Hd. apply (Permutation_NoDup (Permutation_sym (ord_perm t))).
      exact (nodup_app_l _ _ Hn).
    - apply IH. exact (nodup_app_r _ _ Hn).
    - intros i H1 H2. apply in_map_iff in H2. destruct H2 as ([i' j] & E & H2). cbn [fst] in E. subst i'.
      apply (nodup_app_disj _ _ i Hn); [apply in_ord, Hi, H1 | exact (links_fst _ _ _ H2)].
  Qed.

  Lemma up_unique S i j j' : NoDup (sids S) -> up S j i -> up S j' i -> j = j'.
  Proof. intros Hn H H'. exact (fst_unique _ _ _ _ (nodup_fst_links S Hn) H H'). Qed.

  (** Two splay trees with a node in common are the same. *)
  Lemma same_tree S t1 p1 t2 p2 i : NoDup (sids S) -> In (t1, p1) S -> In (t2, p2) S ->
    In i (ids t1) -> In i (ids t2) -> t1 = t2.
  Proof.
    induction S as [| [t0 p0] S IH]; intros Hn H1 H2 Hi1 Hi2; [destruct H1 |].
    unfold sids in Hn. cbn [flat_map fst] in Hn. fold (sids S) in Hn.
    pose proof (nodup_app_r _ _ Hn) as Hn'.
    destruct H1 as [E1 | H1], H2 as [E2 | H2].
    - injection E1 as <- _. injection E2 as <- _. reflexivity.
    - injection E1 as <- _. exfalso. apply (nodup_app_disj _ _ i Hn Hi1). apply in_sids. exists t2, p2. auto.
    - injection E2 as <- _. exfalso. apply (nodup_app_disj _ _ i Hn Hi2). apply in_sids. exists t1, p1. auto.
    - exact (IH Hn' H1 H2 Hi1 Hi2).
  Qed.

  Lemma enc_child a t p z c : enc a t p -> In z (ids t) -> (lc (rd a z) = Some c \/ rc (rd a z) = Some c) ->
    In c (ids t).
  Proof.
    revert p. induction t as [| l IHl x b r IHr]; intros p H Hz Hc; [destruct Hz |].
    destruct H as (_ & _ & Hl & Hr & _ & _ & El & Er). cbn [ids] in Hz. apply in_app_or in Hz.
    destruct Hz as [Hz | [<- | Hz]].
    - apply in_br_l. exact (IHl _ El Hz Hc).
    - rewrite Hl, Hr in Hc. destruct Hc as [Hc | Hc]; [apply in_br_l | apply in_br_r]; exact (root_in _ _ Hc).
    - apply in_br_r. exact (IHr _ Er Hz Hc).
  Qed.

  Lemma good_top a S t p : good a S -> In (t, p) S -> top_ok a p (ids t).
  Proof.
    intros G H z ->. destruct (g_pp _ _ G t z H) as [Hz Hzt]. split; [exact Hzt |].
    apply in_sids in Hz. destruct Hz as (t' & p' & H' & Hz').
    intros i Hi. split; intro E;
      (assert (Hc : In i (ids t')) by (apply (enc_child a t' p' z i (g_enc _ _ G _ _ H') Hz'); auto);
       pose proof (same_tree _ _ _ _ _ _ (g_nodup _ _ G) H H' Hi Hc) as <-; contradiction).
  Qed.

  Lemma good_nodup_tree a S t p : good a S -> In (t, p) S -> NoDup (ids t).
  Proof.
    intros G H. apply in_split in H. destruct H as (S1 & S2 & ->).
    pose proof (g_nodup _ _ G) as Hn. unfold sids in Hn. rewrite flat_map_app in Hn. cbn [flat_map fst] in Hn.
    apply nodup_app_r in Hn. exact (nodup_app_l _ _ Hn).
  Qed.

  (** The nodes of the others are not in the first one. *)
  Lemma good_apart a t p R i : good a ((t, p) :: R) -> In i (ids t) -> ~ In i (sids R).
  Proof. intros G Hi. apply (nodup_app_disj _ _ i (g_nodup _ _ G) Hi). Qed.

  Lemma sids_cons t p R : sids ((t, p) :: R) = ids t ++ sids R.
  Proof. reflexivity. Qed.

  Lemma links_cons t p R : links ((t, p) :: R) = pairs (ord t) p ++ links R.
  Proof. reflexivity. Qed.

  (** A splay tree that moved: the same path. *)
  Lemma good_moved a a' t t' p R : good a ((t, p) :: R) -> moved a a' t t' p ->
    good a' ((t', p) :: R) /\ links ((t', p) :: R) = links ((t, p) :: R) /\ kept a a'.
  Proof.
    intros G (E' & Eo & Pi & L & Fr & K).
    assert (El : links ((t', p) :: R) = links ((t, p) :: R)) by (rewrite !links_cons, Eo; reflexivity).
    split; [| split; [exact El | split; [exact L | exact K]]].
    assert (Ps : Permutation (sids ((t', p) :: R)) (sids ((t, p) :: R)))
      by (rewrite !sids_cons; apply Permutation_app_tail, Pi).
    split.
    - intros u q [E | H]; [injection E as <- <-; exact E' |].
      apply (enc_frame a); [| lia | apply (g_enc _ _ G); right; exact H].
      intros i Hi. apply Fr. intro Ht. apply (good_apart _ _ _ _ i G Ht). apply in_sids. exists u, q. auto.
    - apply (Permutation_NoDup (Permutation_sym Ps)), (g_nodup _ _ G).
    - intros i Hi. apply (Permutation_in _ (Permutation_sym Ps)), (g_cover _ _ G). lia.
    - intros u z [E | H].
      + injection E as <- ->. destruct (g_pp _ _ G t z (or_introl eq_refl)) as [H1 H2].
        split; [apply (Permutation_in _ (Permutation_sym Ps)), H1 |].
        intro H. apply H2. apply (Permutation_in _ Pi), H.
      + destruct (g_pp _ _ G u z (or_intror H)) as [H1 H2].
        split; [apply (Permutation_in _ (Permutation_sym Ps)), H1 | exact H2].
    - unfold up. rewrite El. apply (g_acc _ _ G).
  Qed.

  (** [splay]: the same path, with [x] at the root of its splay tree. *)
  Lemma good_splay a t p R x : good a ((t, p) :: R) -> In x (ids t) ->
    exists l r, good (splay a x) ((Br l x false r, p) :: R) /\ ord (Br l x false r) = ord t /\
      links ((Br l x false r, p) :: R) = links ((t, p) :: R) /\ kept a (splay a x).
  Proof.
    intros G Hx.
    destruct (splay_ok a t x p Hx (g_enc _ _ G _ _ (or_introl eq_refl)) (good_nodup_tree _ _ _ _ G (or_introl eq_refl))
                (good_top _ _ _ _ G (or_introl eq_refl))) as (l & r & M).
    destruct (good_moved _ _ _ _ _ _ G M) as (G' & El & K).
    exists l, r. split; [exact G' | split; [apply M | split; [exact El | exact K]]].
  Qed.
  (** **** Going up *)

  (** [i] leads up to [j], by one link or more. *)
  Definition above (S : list sp) : nat -> nat -> Prop := clos_trans nat (fun x y => up S y x).

  Lemma above_rev S i j : above S i j -> clos_trans nat (up S) j i.
  Proof.
    induction 1 as [x y H | x y z _ IH1 _ IH2]; [apply t_step, H |]. exact (t_trans _ _ _ _ _ IH2 IH1).
  Qed.

  (** No node is above itself. *)
  Lemma above_irrefl a S i : good a S -> ~ above S i i.
  Proof.
    intros G H. apply above_rev in H. pose proof (Acc_clos_trans _ _ i (g_acc _ _ G i)) as Ha. clear G.
    revert H. induction Ha as [i _ IH]. intro H. exact (IH i H H).
  Qed.

  Lemma chain_above S h rest i : incl (chain h rest) (links S) -> In i rest -> above S i h.
  Proof.
    revert h. induction rest as [| k rest IH]; intros h Hc Hi; [destruct Hi |]. cbn [chain] in Hc.
    assert (Hk : up S h k) by (apply Hc; left; reflexivity).
    destruct Hi as [<- | Hi]; [apply t_step, Hk |].
    apply (t_trans _ _ _ k); [| apply t_step, Hk]. apply IH; [| exact Hi]. intros ij H. apply Hc. right. exact H.
  Qed.

  (** Each node of a path hung from [z] is below [z]. *)
  Lemma entry_above S t z i : In (t, Some z) S -> In i (ord t) -> above S i z.
  Proof.
    intros H Hi. destruct (ord t) as [| h rest] eqn:E; [destruct Hi |].
    assert (Hp : incl (pairs (h :: rest) (Some z)) (links S)) by (intros [i1 j1] Hij; apply in_links; exists t, (Some z); rewrite E; auto).
    cbn [pairs] in Hp. assert (Hh : up S z h) by (apply Hp; left; reflexivity).
    destruct Hi as [<- | Hi]; [apply t_step, Hh |].
    apply (t_trans _ _ _ h); [| apply t_step, Hh]. apply chain_above with rest; [| exact Hi].
    intros ij Hij. apply Hp. right. exact Hij.
  Qed.

  (** **** Access *)

  Lemma perm_switch {X : Type} (P A' B X' : list X) : Permutation (P ++ B ++ A' ++ X') (P ++ A' ++ B ++ X').
  Proof. apply Permutation_app_head. rewrite !app_assoc. apply Permutation_app_tail, Permutation_app_comm. Qed.

  Lemma rd_pull_set_other a x n i : x <> i -> rd (pull (A.set a x n) x) i = rd a i.
  Proof. intro H. rewrite rd_pull_other by exact H. apply rd_set_neq, H. Qed.

  Lemma agg_at_other a a' c x : (forall i, i <> x -> rd a' i = rd a i) -> c <> Some x -> agg_at a' c = agg_at a c.
  Proof. intros H Hc. destruct c as [c |]; [cbn; rewrite H by congruence; reflexivity | reflexivity]. Qed.

  (** One step of [access]: the path below [x] cut off, and the path of
      [ty] hung there instead. *)
  Lemma good_switch a l x r p ty R : good a ((Br l x false r, p) :: (ty, Some x) :: R) ->
    let a' := pull (A.set a x (set_rc (rd a x) (root ty))) x in
    good a' ((Br l x false ty, p) :: (r, Some x) :: R) /\
    Permutation (links ((Br l x false ty, p) :: (r, Some x) :: R)) (links ((Br l x false r, p) :: (ty, Some x) :: R)) /\
    kept a a' /\ par (rd a' x) = p.
  Proof.
    intros G a'.
    assert (Et : enc a (Br l x false r) p) by (apply (g_enc _ _ G); left; reflexivity).
    assert (Ey : enc a ty (Some x)) by (apply (g_enc _ _ G); right; left; reflexivity).
    destruct (g_pp _ _ G ty x (or_intror (or_introl eq_refl))) as [_ Hxy].
    pose proof (good_nodup_tree _ _ _ _ G (or_introl eq_refl)) as Hn.
    destruct (nodup_br _ _ _ _ Hn) as (Hnl & Hnr & Hxl & Hxr & Hlr).
    destruct Et as (Hx & Hp & Hl & Hr & Hb & Hg & El & Er).
    assert (Ho : forall i, i <> x -> rd a' i = rd a i) by (intros i Hi; apply rd_pull_set_other; congruence).
    assert (L' : A.length a' = A.length a) by (unfold a'; rewrite length_pull; apply length_set).
    assert (K' : forall i, key (rd a' i) = key (rd a i)).
    { intro i. unfold a'. rewrite key_pull. apply key_set. reflexivity. }
    assert (Ex : par (rd a' x) = p /\ lc (rd a' x) = root l /\ rc (rd a' x) = root ty /\ rev (rd a' x) = false).
    { unfold a'. rewrite rd_pull_eq by (rewrite length_set; exact Hx). rewrite rd_set_eq by exact Hx.
      cbn [par lc rc rev set_agg set_rc]. repeat split; assumption. }
    assert (Hsids : Permutation (sids ((Br l x false ty, p) :: (r, Some x) :: R)) (sids ((Br l x false r, p) :: (ty, Some x) :: R))).
    { unfold sids. cbn [flat_map fst ids]. rewrite <- !app_assoc. apply Permutation_app_head. cbn [app].
      apply perm_skip. apply (perm_switch []). }
    assert (Hlinks : Permutation (links ((Br l x false ty, p) :: (r, Some x) :: R)) (links ((Br l x false r, p) :: (ty, Some x) :: R))).
    { rewrite !links_cons. cbn [ord]. rewrite (pairs_app (ord l) x (ord ty) p), (pairs_app (ord l) x (ord r) p), <- !app_assoc.
      apply perm_switch. }
    assert (Hout : forall u q, In (u, q) R -> forall i, In i (ids u) -> i <> x).
    { intros u q H i Hi ->. apply (good_apart _ _ _ _ x G (in_br_x l x false r)). apply in_sids. exists u, q.
      split; [right; exact H | exact Hi]. }
    assert (Hsx : forall i, In i (sids ((Br l x false r, p) :: (ty, Some x) :: R)) ->
                    In i (sids ((Br l x false ty, p) :: (r, Some x) :: R)))
      by (intros i Hi; apply (Permutation_in _ (Permutation_sym Hsids)), Hi).
    split; [| split; [exact Hlinks | split; [exact (conj L' K') | apply Ex]]].
    split.
    - intros u q [E | [E | H]].
      + injection E as <- <-. destruct Ex as (E1 & E2 & E3 & E4). cbn [enc].
        split; [lia |]. do 4 (split; [assumption |]).
        split; [| split].
        * assert (Ga : agg_ok (agg (rd a' x)) (keys a l ++ kl (rd a x) ++ keys a ty)).
          { set (a0 := A.set a x (set_rc (rd a x) (root ty))).
            assert (Ho0 : forall i, i <> x -> rd a0 i = rd a i) by (intros i Hi; apply rd_set_neq; congruence).
            assert (E0 : rd a0 x = set_rc (rd a x) (root ty)) by (apply rd_set_eq; exact Hx).
            assert (Ek : kl (rd a0 x) = kl (rd a x)) by (rewrite E0; reflexivity).
            rewrite <- Ek. apply (pull_ok a0 x false); [unfold a0; rewrite length_set; exact Hx | |].
            - cbn [child negb]. rewrite E0. cbn [lc set_rc]. rewrite Hl.
              rewrite (agg_at_other a a0 _ x Ho0) by (intro E; apply Hxl, root_in, E). exact (enc_agg _ _ _ El).
            - cbn [child negb]. rewrite E0. cbn [rc set_rc].
              rewrite (agg_at_other a a0 _ x Ho0) by (intro E; apply Hxy, root_in, E). exact (enc_agg _ _ _ Ey). }
          rewrite (keys_same a a') by (intros i _; apply K'). rewrite keys_br.
          exact Ga.
        * apply (enc_frame a); [| lia | exact El]. intros i Hi. apply Ho. intros ->. contradiction.
        * apply (enc_frame a); [| lia | exact Ey]. intros i Hi. apply Ho. intros ->. contradiction.
      + injection E as <- <-. apply (enc_frame a); [| lia | exact Er]. intros i Hi. apply Ho. intros ->. contradiction.
      + apply (enc_frame a); [| lia | apply (g_enc _ _ G); right; right; exact H].
        intros i Hi. apply Ho. exact (Hout u q H i Hi).
    - apply (Permutation_NoDup (Permutation_sym Hsids)), (g_nodup _ _ G).
    - intros i Hi. apply Hsx, (g_cover _ _ G). lia.
    - intros u z [E | [E | H]].
      + injection E as <- ->. destruct (g_pp _ _ G _ z (or_introl eq_refl)) as [Hz1 Hz2].
        split; [apply Hsx, Hz1 |].
        intro Hz. cbn [ids] in Hz. apply in_app_or in Hz. destruct Hz as [Hz | [Hz | Hz]].
        * apply Hz2, in_br_l, Hz.
        * apply Hz2. rewrite <- Hz. apply in_br_x.
        * apply (above_irrefl a _ z G). apply (t_trans _ _ _ x).
          -- apply (entry_above _ ty x z); [right; left; reflexivity | apply in_ord, Hz].
          -- apply (entry_above _ (Br l x false r) z x); [left; reflexivity | apply in_ord, in_br_x].
      + injection E as <- <-. split; [| exact Hxr]. apply in_sids. exists (Br l x false ty), p.
        split; [left; reflexivity | apply in_br_x].
      + destruct (g_pp _ _ G u z (or_intror (or_intror H))) as [H1 H2]. split; [apply Hsx, H1 | exact H2].
    - intro i. apply (acc_sub (up ((Br l x false r, p) :: (ty, Some x) :: R))); [| apply (g_acc _ _ G)].
      intros j k Hj. unfold up in *. apply (Permutation_in _ Hlinks), Hj.
  Qed.
  Lemma size_ids t : size t = length (ids t).
  Proof. symmetry. apply length_ids. Qed.

  (** Two of the splay trees fit in the array. *)
  Lemma good_size2 a t p ty q R : good a ((t, p) :: (ty, q) :: R) -> size t + size ty <= A.length a.
  Proof.
    intro G. rewrite !size_ids, <- length_app. apply nodup_bound.
    - pose proof (g_nodup _ _ G) as Hn. unfold sids in Hn. cbn [flat_map fst] in Hn. rewrite app_assoc in Hn.
      exact (nodup_app_l _ _ Hn).
    - intros i Hi. apply in_app_or in Hi. destruct Hi as [Hi | Hi];
        [exact (enc_bound _ _ _ _ (g_enc _ _ G _ _ (or_introl eq_refl)) Hi)
        | exact (enc_bound _ _ _ _ (g_enc _ _ G _ _ (or_intror (or_introl eq_refl))) Hi)].
  Qed.

  Lemma access_loop_ok v fuel : forall a x t p ty R,
    good a ((t, p) :: (ty, Some x) :: R) -> In x (ids t) ->
    ((ty = Lf /\ x = v) \/ exists s, ord ty = s ++ [v]) -> A.length a <= fuel + size ty ->
    exists tv R', good (access_loop a x (root ty) fuel) ((tv, None) :: R') /\ (exists s, ord tv = s ++ [v]) /\
      Permutation (links ((tv, None) :: R')) (links ((t, p) :: (ty, Some x) :: R)) /\
      kept a (access_loop a x (root ty) fuel).
  Proof.
    induction fuel as [| k IH]; intros a x t p ty R G Hx Hv Hf.
    { exfalso. pose proof (good_size2 _ _ _ _ _ _ G) as L.
      assert (size t <> 0) by (rewrite size_ids; destruct (ids t); [destruct Hx | discriminate]). lia. }
    cbn [access_loop].
    destruct (good_splay _ _ _ _ x G Hx) as (l & r & G1 & Eo1 & El1 & K1).
    set (a1 := splay a x) in *.
    destruct (good_switch _ _ _ _ _ _ _ G1) as (G2 & P2 & K2 & Hp2).
    set (a2 := pull (A.set a1 x (set_rc (rd a1 x) (root ty))) x) in *.
    assert (Hend : exists s, ord (Br l x false ty) = s ++ [v]).
    { cbn [ord]. destruct Hv as [[-> ->] | (s & Es)].
      - exists (ord l). reflexivity.
      - rewrite Es. exists (ord l ++ x :: s). rewrite <- app_assoc. reflexivity. }
    assert (P12 : Permutation (links ((Br l x false ty, p) :: (r, Some x) :: R)) (links ((t, p) :: (ty, Some x) :: R))).
    { apply (Permutation_trans P2). rewrite !links_cons in El1 |- *. rewrite El1. reflexivity. }
    rewrite Hp2. destruct p as [w |].
    - destruct (g_pp _ _ G2 _ w (or_introl eq_refl)) as [Hw1 Hw2].
      apply in_sids in Hw1. destruct Hw1 as (tw & pw & Hin & Hwt). destruct Hin as [E | Hin].
      { injection E as E1 _. subst tw. contradiction. }
      apply in_split in Hin. destruct Hin as (R1 & R2 & ER).
      assert (Pm : Permutation ((Br l x false ty, Some w) :: (r, Some x) :: R)
                               ((tw, pw) :: (Br l x false ty, Some w) :: R1 ++ R2)).
      { rewrite ER. transitivity ((Br l x false ty, Some w) :: (tw, pw) :: R1 ++ R2);
          [apply perm_skip, Permutation_sym, Permutation_middle | apply perm_swap]. }
      pose proof (good_perm _ _ _ Pm G2) as G3.
      assert (Hf' : A.length a2 <= k + size (Br l x false ty)).
      { destruct K2 as [L2 _]. destruct K1 as [L1 _]. cbn [size]. lia. }
      destruct (IH a2 w tw pw (Br l x false ty) (R1 ++ R2) G3 Hwt (or_intror Hend) Hf') as (tv & R' & G4 & Hs & P4 & K4).
      cbn [root] in G4, K4 |- *. exists tv, R'. split; [exact G4 | split; [exact Hs | split]].
      + rewrite P4. rewrite <- (links_perm _ _ Pm). exact P12.
      + exact (kept_trans _ _ _ (kept_trans _ _ _ K1 K2) K4).
    - exists (Br l x false ty), ((r, Some x) :: R). split; [exact G2 | split; [exact Hend | split]].
      + exact P12.
      + exact (kept_trans _ _ _ K1 K2).
  Qed.

  (** An empty splay tree, hung from any node: nothing changes. *)
  Lemma good_add_lf a t p R z : good a ((t, p) :: R) -> In z (sids ((t, p) :: R)) ->
    good a ((t, p) :: (Lf, Some z) :: R).
  Proof.
    intros G Hz. split.
    - intros u q [E | [E | H]]; [injection E as <- <-; apply (g_enc _ _ G); left; reflexivity
                                | injection E as <- <-; exact I | apply (g_enc _ _ G); right; exact H].
    - exact (g_nodup _ _ G).
    - exact (g_cover _ _ G).
    - intros u y [E | [E | H]]; [injection E as <- ->; apply (g_pp _ _ G); left; reflexivity
                                | injection E as <- <-; split; [exact Hz | intros []]
                                | apply (g_pp _ _ G); right; exact H].
    - exact (g_acc _ _ G).
  Qed.

  Lemma good_split a S i : good a S -> i < A.length a ->
    exists t p R, Permutation S ((t, p) :: R) /\ In i (ids t).
  Proof.
    intros G Hi. apply (g_cover _ _ G), in_sids in Hi. destruct Hi as (t & p & H & Hi).
    apply in_split in H. destruct H as (S1 & S2 & ->). exists t, p, (S1 ++ S2).
    split; [apply Permutation_sym, Permutation_middle | exact Hi].
  Qed.

  (** [access a v]: the path from the root of the tree of [v] down to [v], in
      one splay tree, with [v] at its root. *)
  Lemma access_ok a S v : good a S -> v < A.length a ->
    exists l R, good (access a v) ((Br l v false Lf, None) :: R) /\
      Permutation (links ((Br l v false Lf, None) :: R)) (links S) /\ kept a (access a v).
  Proof.
    intros G Hv. destruct (good_split _ _ _ G Hv) as (t & p & R & P & Hvt).
    pose proof (good_perm _ _ _ P G) as G1.
    assert (G2 : good a ((t, p) :: (Lf, Some v) :: R)) by (apply good_add_lf; [exact G1 | apply in_or_app; left; exact Hvt]).
    destruct (access_loop_ok v (A.length a) a v t p Lf R G2 Hvt (or_introl (conj eq_refl eq_refl)) ltac:(cbn; lia))
      as (tv & R' & G3 & (s & Es) & P3 & K3).
    cbn [root] in G3, K3. set (a3 := access_loop a v None (A.length a)) in *.
    assert (Hv3 : In v (ids tv)) by (apply in_ord; rewrite Es; apply in_or_app; right; left; reflexivity).
    destruct (good_splay _ _ _ _ v G3 Hv3) as (l & r & G4 & Eo4 & El4 & K4).
    assert (Er : r = Lf).
    { apply ord_nil. cbn [ord] in Eo4. rewrite Es in Eo4.
      assert (Hn : NoDup (ord l ++ v :: ord r)).
      { rewrite Eo4, <- Es. apply (Permutation_NoDup (Permutation_sym (ord_perm tv))).
        exact (good_nodup_tree _ _ _ _ G3 (or_introl eq_refl)). }
      exact (proj2 (nodup_split _ _ _ _ _ Hn Eo4)). }
    subst r. exists l, R'. unfold access. fold a3. split; [exact G4 | split].
    - rewrite El4. apply (Permutation_trans P3). apply Permutation_sym. exact (links_perm _ _ P).
    - exact (kept_trans _ _ _ K3 K4).
  Qed.
  (** **** Turning a path round *)

  Lemma rev_eq_split (s u1 u2 : list nat) (m n : nat) : List.rev s = u1 ++ m :: n :: u2 -> s = List.rev u2 ++ n :: m :: List.rev u1.
  Proof.
    intro E. rewrite <- (rev_involutive s), E, rev_app_distr. cbn [List.rev]. rewrite <- !app_assoc. reflexivity.
  Qed.

  (** The parents lead up to roots still, once a path from a root is turned
      round. *)
  Lemma acc_rev (L0 : list (nat * nat)) s :
    NoDup s -> (forall i j, In (i, j) L0 -> ~ In i s) ->
    (forall i, Acc (fun j i => In (i, j) (pairs s None ++ L0)) i) ->
    forall i, Acc (fun j i => In (i, j) (pairs (List.rev s) None ++ L0)) i.
  Proof.
    intros Hn H0 Hacc.
    assert (HA : forall k (n : nat) s1 s2, s = s1 ++ n :: s2 -> length s2 = k -> Acc (fun j i => In (i, j) (pairs (List.rev s) None ++ L0)) n).
    { induction k as [| k IH]; intros n s1 s2 Es Hk; constructor; intros m Hm; apply in_app_or in Hm;
        (destruct Hm as [Hm | Hm]; [| exfalso; apply (H0 _ _ Hm); rewrite Es; apply in_or_app; right; left; reflexivity]);
        apply in_pairs_none in Hm; destruct Hm as (u1 & u2 & Eu); apply rev_eq_split in Eu;
        rewrite Es in Hn, Eu; destruct (nodup_split _ _ _ _ _ Hn Eu) as [_ E2].
      - subst s2. discriminate.
      - subst s2. apply (IH m (s1 ++ [n]) (List.rev u1)); [rewrite Es, <- app_assoc; reflexivity | cbn in Hk; lia]. }
    assert (HB : forall i, In i s -> Acc (fun j i => In (i, j) (pairs (List.rev s) None ++ L0)) i).
    { intros i Hi. apply in_split in Hi. destruct Hi as (s1 & s2 & Es). exact (HA _ i s1 s2 Es eq_refl). }
    intro i. induction (Hacc i) as [i _ IH]. destruct (in_dec Nat.eq_dec i s) as [Hi | Hi]; [exact (HB i Hi) |].
    constructor. intros m Hm. apply in_app_or in Hm. destruct Hm as [Hm | Hm].
    - exfalso. apply Hi. apply in_rev. exact (in_pairs_fst _ _ _ _ Hm).
    - apply IH. apply in_or_app. right. exact Hm.
  Qed.

  Lemma adj_perm S S' : Permutation (links S) (links S') -> forall i j, adj S i j <-> adj S' i j.
  Proof.
    intros P i j. unfold adj. split; (intros [H | H]; [left | right]);
      solve [apply (Permutation_in _ P), H | apply (Permutation_in _ (Permutation_sym P)), H].
  Qed.

  Lemma adj_sym S i j : adj S i j -> adj S j i.
  Proof. intros [H | H]; [right | left]; exact H. Qed.

  Lemma sids_bound a S i : good a S -> In i (sids S) -> i < A.length a.
  Proof. intros G H. apply in_sids in H. destruct H as (t & p & H & Hi). exact (enc_bound _ _ _ _ (g_enc _ _ G _ _ H) Hi). Qed.

  Lemma links_snd a S i j : good a S -> In (i, j) (links S) -> In j (sids S).
  Proof.
    intros G H. apply in_links in H. destruct H as (t & p & H & Hij). destruct (in_pairs_snd _ _ _ _ Hij) as [Hj | ->].
    - apply in_sids. exists t, p. split; [exact H | apply in_ord, Hj].
    - exact (proj1 (g_pp _ _ G _ _ H)).
  Qed.

  (** [evert a v]: [v] the root of its tree, the same links one way or the
      other. *)
  Lemma evert_ok a S v : good a S -> v < A.length a ->
    exists l R, good (evert a v) ((Br l v true Lf, None) :: R) /\
      (forall i j, adj ((Br l v true Lf, None) :: R) i j <-> adj S i j) /\ kept a (evert a v) /\
      (forall j, ~ up ((Br l v true Lf, None) :: R) j v).
  Proof.
    intros G Hv. destruct (access_ok a S v G Hv) as (l & R & G1 & P1 & K1).
    set (a1 := access a v) in *. unfold evert. fold a1.
    pose proof (good_nodup_tree _ _ _ _ G1 (or_introl eq_refl)) as Hn.
    assert (Hout : forall i, In i (sids R) -> i <> v)
      by (intros i Hi ->; exact (good_apart _ _ _ _ v G1 (in_br_x _ _ _ _) Hi)).
    assert (Ho : forall i, In i (sids R) -> rd (flip a1 (Some v)) i = rd a1 i)
      by (intros i Hi; apply flip_other; intro E; injection E as E; exact (Hout i Hi (eq_sym E))).
    assert (Hs : sids ((Br l v true Lf, None) :: R) = sids ((Br l v false Lf, None) :: R)) by reflexivity.
    assert (El : links ((Br l v true Lf, None) :: R) = pairs (List.rev (ord l ++ [v])) None ++ links R) by reflexivity.
    assert (El1 : links ((Br l v false Lf, None) :: R) = pairs (ord l ++ [v]) None ++ links R) by reflexivity.
    assert (Hno : NoDup (ord l ++ [v])).
    { apply (Permutation_NoDup (Permutation_sym (ord_perm (Br l v false Lf)))). exact Hn. }
    exists l, R. split; [| split; [| split]].
    - split.
      + intros u q [E | H].
        * injection E as <- <-. exact (enc_flip _ _ _ (g_enc _ _ G1 _ _ (or_introl eq_refl)) Hn).
        * apply (enc_frame a1); [| rewrite length_flip; lia | apply (g_enc _ _ G1); right; exact H].
          intros i Hi. apply Ho. apply in_sids. exists u, q. auto.
      + rewrite Hs. exact (g_nodup _ _ G1).
      + intros i Hi. rewrite Hs. apply (g_cover _ _ G1). rewrite length_flip in Hi. exact Hi.
      + intros u z [E | H]; [discriminate |]. rewrite Hs. apply (g_pp _ _ G1). right. exact H.
      + unfold up. rewrite El. apply acc_rev; [exact Hno | |].
        * intros i j Hij Hi. apply (good_apart _ _ _ _ i G1); [| exact (links_fst _ _ _ Hij)].
          apply in_ord. exact Hi.
        * intro i. pose proof (g_acc _ _ G1 i) as A1. unfold up in A1. rewrite El1 in A1. exact A1.
    - intros i j. rewrite <- (adj_perm _ _ P1 i j). unfold adj. rewrite El, El1, !in_app_iff, !in_pairs_rev. tauto.
    - split; [rewrite length_flip; apply K1 | intro i; rewrite key_flip; apply K1].
    - intros j H. unfold up in H. rewrite El in H. apply in_app_or in H. destruct H as [H | H].
      + rewrite rev_app_distr in H. cbn [List.rev app pairs] in H. apply (in_map fst) in H.
        rewrite map_fst_chain in H. cbn [fst] in H. apply in_rev in H.
        apply (nodup_app_disj _ _ v Hno H). left. reflexivity.
      + exact (Hout v (links_fst _ _ _ H) eq_refl).
  Qed.
  (** **** Trees of the forest *)

  Lemma in_ledges S i j : In (i, j, tt) (ledges S) <-> In (i, j) (links S).
  Proof.
    unfold ledges. rewrite in_map_iff. split.
    - intros ([i' j'] & E & H). cbn in E. injection E as -> ->. exact H.
    - intro H. exists (i, j). split; [reflexivity | exact H].
  Qed.

  Lemma up_nconn S i j : up S j i -> nconn S i j.
  Proof. intro H. apply rst_step. exists tt. apply in_ledges, H. Qed.

  Lemma adj_nconn S i j : adj S i j -> nconn S i j.
  Proof. intros [H | H]; [apply up_nconn, H | apply conn_sym, up_nconn, H]. Qed.

  Lemma nconn_mono S S' : (forall i j, adj S i j -> adj S' i j) -> forall i j, nconn S i j -> nconn S' i j.
  Proof.
    intros H. apply conn_sub. intros [[i j] []] He. apply in_ledges in He. apply adj_nconn, H. left. exact He.
  Qed.

  Lemma nconn_iff S S' : (forall i j, adj S i j <-> adj S' i j) -> forall i j, nconn S i j <-> nconn S' i j.
  Proof. intros H i j. split; apply nconn_mono; intros i' j'; apply H. Qed.

  Lemma above_nconn S i j : above S i j -> nconn S i j.
  Proof.
    induction 1 as [x y H | x y z _ IH1 _ IH2]; [apply up_nconn, H | exact (conn_trans _ _ _ _ IH1 IH2)].
  Qed.

  (** The nodes of a splay tree are in one tree of the forest. *)
  Lemma entry_nconn S t p i j : In (t, p) S -> In i (ids t) -> In j (ids t) -> nconn S i j.
  Proof.
    intros H Hi Hj. apply in_ord in Hi, Hj. destruct (ord t) as [| h rest] eqn:E; [destruct Hi |].
    assert (Hc : incl (chain h rest) (links S)).
    { intros [i1 j1] Hij. apply in_links. exists t, p. split; [exact H |]. rewrite E.
      destruct p; cbn [pairs]; [right |]; exact Hij. }
    assert (Hh : forall k, In k (h :: rest) -> nconn S k h).
    { intros k [<- | Hk]; [apply conn_refl | apply above_nconn, (chain_above _ _ _ _ Hc Hk)]. }
    exact (conn_trans _ _ _ _ (Hh i Hi) (conn_sym _ _ _ (Hh j Hj))).
  Qed.

  Definition noparent S x : Prop := forall j, ~ up S j x.

  Lemma parent_dec S y : {j | up S j y} + {noparent S y}.
  Proof.
    unfold noparent, up. induction (links S) as [| [i j] L IH]; [right; intros j []|].
    destruct (Nat.eq_dec i y) as [-> | N]; [left; exists j; left; reflexivity |].
    destruct IH as [[j' H] | H]; [left; exists j'; right; exact H |].
    right. intros j' [E | H']; [injection E as E _; contradiction | exact (H j' H')].
  Qed.

  (** [anc S x r]: [x] leads up to [r]. *)
  Definition anc S : nat -> nat -> Prop := clos_refl_trans_1n nat (fun x y => up S y x).

  Lemma root_exists a S y : good a S -> exists r, anc S y r /\ noparent S r.
  Proof.
    intro G. induction (g_acc _ _ G y) as [y _ IH]. destruct (parent_dec S y) as [[j H] | H].
    - destruct (IH j H) as (r & Hr & Hn). exists r. split; [econstructor; [exact H | exact Hr] | exact Hn].
    - exists y. split; [apply rt1n_refl | exact H].
  Qed.

  Lemma root_unique a S x r1 r2 : good a S -> anc S x r1 -> noparent S r1 -> anc S x r2 -> noparent S r2 -> r1 = r2.
  Proof.
    intros G H1. revert r2. induction H1 as [x0 | x0 y r0 Hxy _ IH]; intros r2 N1 H2 N2.
    - destruct H2 as [| y1 r3 Hxy1 _]; [reflexivity | exfalso; exact (N1 _ Hxy1)].
    - destruct H2 as [| y' r3 Hxy' H2]; [exfalso; exact (N2 _ Hxy) |].
      rewrite (up_unique S _ _ _ (g_nodup _ _ G) Hxy' Hxy) in H2. exact (IH _ N1 H2 N2).
  Qed.

  (** Two roots in one tree are the same. *)
  Lemma roots_conn a S x y : good a S -> noparent S x -> noparent S y -> nconn S x y -> x = y.
  Proof.
    intros G Nx Ny H.
    assert (C : forall x y, nconn S x y -> forall r, anc S x r -> noparent S r -> anc S y r).
    { clear x y Nx Ny H. intros x y H. induction H as [x y [[] Hs] | x | x y _ IH | x y z _ IH1 _ IH2];
        intros r Hr Nr.
      - apply in_ledges in Hs. destruct Hr as [| x' r0 Hx' Hr]; [exfalso; exact (Nr _ Hs) |].
        rewrite (up_unique S _ _ _ (g_nodup _ _ G) Hx' Hs) in Hr. exact Hr.
      - exact Hr.
      - destruct (root_exists _ _ x G) as (r' & Hr' & Nr'). pose proof (IH r' Hr' Nr') as Hy.
        rewrite (root_unique _ _ _ _ _ G Hr Nr Hy Nr'). exact Hr'.
      - exact (IH2 r (IH1 r Hr Nr) Nr). }
    pose proof (C x y H x (rt1n_refl _ _ _) Nx) as Hy. destruct Hy as [| y' x0 Hyy' _]; [reflexivity |].
    exfalso. exact (Ny _ Hyy').
  Qed.

  (** **** Linking and cutting *)

  (** The parents lead up to roots still, once [x] hangs from a node of
      another tree. *)
  Lemma acc_add S x y (L' : list (nat * nat)) :
    (forall i j, In (i, j) L' -> (i = x /\ j = y) \/ In (i, j) (links S)) -> ~ nconn S x y ->
    (forall i, Acc (up S) i) -> forall i, Acc (fun j i => In (i, j) L') i.
  Proof.
    intros HL Hxy Hacc.
    assert (Q : forall i, ~ nconn S i x -> Acc (fun j i => In (i, j) L') i).
    { intro i. induction (Hacc i) as [i _ IH]. intro Hi. constructor. intros m Hm.
      destruct (HL _ _ Hm) as [[-> _] | H]; [exfalso; apply Hi, conn_refl |].
      apply IH; [exact H |]. intro Hm'. apply Hi. exact (conn_trans _ _ _ _ (up_nconn _ _ _ H) Hm'). }
    intro i. induction (Hacc i) as [i _ IH]. constructor. intros m Hm.
    destruct (HL _ _ Hm) as [[-> ->] | H]; [| exact (IH m H)].
    apply Q. intro H. apply Hxy, conn_sym, H.
  Qed.

  Lemma rev_snoc_cons (s : list nat) v : List.rev (s ++ [v]) = v :: List.rev s.
  Proof. rewrite rev_app_distr. reflexivity. Qed.

  (** [hang a x y]: the tree of [x] hung from [y], in another tree. *)
  Lemma hang_ok a S x y : good a S -> x < A.length a -> y < A.length a -> ~ nconn S x y ->
    exists S', good (hang a x y) S' /\ (forall i j, adj S' i j <-> adj S i j \/ (i = x /\ j = y) \/ (i = y /\ j = x)) /\
      kept a (hang a x y).
  Proof.
    intros G Hx Hy Hxy. destruct (evert_ok a S x G Hx) as (l & R & G1 & A1 & K1 & N1).
    set (a1 := evert a x) in *. unfold hang. fold a1.
    set (a2 := A.set a1 x (set_par (rd a1 x) (Some y))).
    assert (Hx1 : x < A.length a1) by (destruct K1 as [L1 _]; lia).
    assert (Hout : forall i, In i (sids R) -> i <> x)
      by (intros i Hi ->; exact (good_apart _ _ _ _ x G1 (in_br_x _ _ _ _) Hi)).
    assert (Ho : forall i, i <> x -> rd a2 i = rd a1 i) by (intros i Hi; apply rd_set_neq; congruence).
    assert (L2 : A.length a2 = A.length a1) by apply length_set.
    assert (Hxy1 : ~ nconn ((Br l x true Lf, None) :: R) x y) by (intro H; apply Hxy; apply (nconn_iff _ _ A1), H).
    assert (El : links ((Br l x true Lf, Some y) :: R) = (x, y) :: links ((Br l x true Lf, None) :: R)).
    { rewrite !links_cons. cbn [ord]. rewrite rev_snoc_cons. reflexivity. }
    pose proof (good_nodup_tree _ _ _ _ G1 (or_introl eq_refl)) as Hn.
    exists ((Br l x true Lf, Some y) :: R). split; [| split].
    - split.
      + intros u q [E | H].
        * injection E as <- <-. apply (enc_reparent a1 a2 l x true Lf None (Some y)); [apply (g_enc _ _ G1); left; reflexivity | exact Hn | | | lia].
          -- apply rd_set_eq, Hx1.
          -- intros i [Hi | []]. apply Ho. intros ->. destruct (nodup_br _ _ _ _ Hn) as (_ & _ & Hxl & _). contradiction.
        * apply (enc_frame a1); [| lia | apply (g_enc _ _ G1); right; exact H].
          intros i Hi. apply Ho. apply Hout. apply in_sids. exists u, q. auto.
      + exact (g_nodup _ _ G1).
      + intros i Hi. apply (g_cover _ _ G1). lia.
      + intros u z [E | H].
        * injection E as <- <-. split; [apply (g_cover _ _ G1); destruct K1 as [L1 _]; lia |].
          intro Hz. apply Hxy1. exact (entry_nconn ((Br l x true Lf, None) :: R) (Br l x true Lf) None _ _ (or_introl eq_refl) (in_br_x _ _ _ _) Hz).
        * apply (g_pp _ _ G1). right. exact H.
      + unfold up. rewrite El. apply (acc_add ((Br l x true Lf, None) :: R) x y); [| exact Hxy1 | exact (g_acc _ _ G1)].
        intros i j [E | H]; [left; injection E as -> ->; split; reflexivity | right; exact H].
    - intros i j. rewrite <- (A1 i j). unfold adj. rewrite El. cbn [In]. split.
      + intros [[E | H] | [E | H]]; [injection E as -> ->; auto | auto | injection E as -> ->; auto | auto].
      + intros [[H | H] | [[-> ->] | [-> ->]]]; auto.
    - split; [unfold a2; rewrite length_set; apply K1 | intro i; unfold a2; rewrite key_set; [apply K1 | reflexivity]].
  Qed.
  Lemma adj_bound a S i j : good a S -> adj S i j -> i < A.length a /\ j < A.length a.
  Proof.
    intros G H. assert (Hs : In i (sids S) /\ In j (sids S)).
    { destruct H as [H | H]; split;
        solve [exact (links_fst _ _ _ H) | exact (links_snd _ _ _ _ G H)]. }
    split; apply (sids_bound _ _ _ G); apply Hs.
  Qed.

  Lemma ord_one u b : ord (Br Lf u b Lf) = [u].
  Proof. destruct b; reflexivity. Qed.

  (** [unhang a u v]: the link between [u] and [v] taken out. *)
  Lemma unhang_ok a S u v : good a S -> adj S u v ->
    exists S', good (unhang a u v) S' /\
      (forall i j, adj S' i j <-> adj S i j /\ ~ ((i = u /\ j = v) \/ (i = v /\ j = u))) /\ kept a (unhang a u v).
  Proof.
    intros G Huv. destruct (adj_bound _ _ _ _ G Huv) as [Hu Hv].
    destruct (evert_ok a S u G Hu) as (l1 & R1 & G1 & A1 & K1 & N1).
    set (a1 := evert a u) in *.
    destruct (access_ok a1 _ v G1 ltac:(destruct K1 as [L1 _]; lia)) as (l & R2 & G2 & P2 & K2).
    set (a2 := access a1 v) in *. set (S2 := (Br l v false Lf, None) :: R2) in *.
    assert (A2 : forall i j, adj S2 i j <-> adj S i j) by (intros i j; rewrite (adj_perm _ _ P2 i j); apply A1).
    assert (N2 : noparent S2 u) by (intros j H; apply (N1 j); unfold up in *; apply (Permutation_in _ P2), H).
    assert (Hvu : In (v, u) (links S2)) by (destruct (proj2 (A2 u v) Huv) as [H | H]; [exfalso; exact (N2 v H) | exact H]).
    pose proof (good_nodup_tree _ _ _ _ G2 (or_introl eq_refl)) as Hn.
    assert (Hno : NoDup (ord l ++ [v])) by (apply (Permutation_NoDup (Permutation_sym (ord_perm (Br l v false Lf)))); exact Hn).
    assert (Hvout : ~ In v (sids R2)) by exact (good_apart _ _ _ _ v G2 (in_br_x _ _ _ _)).
    assert (Huv' : u <> v) by (intros ->; apply (N2 v Hvu)).
    (* the path is [u; v] *)
    assert (El : exists b, l = Br Lf u b Lf).
    { apply ord_single. unfold S2 in Hvu. rewrite links_cons in Hvu. apply in_app_or in Hvu.
      destruct Hvu as [Hvu | Hvu]; [| exfalso; exact (Hvout (links_fst _ _ _ Hvu))].
      cbn [ord] in Hvu. apply in_pairs_none in Hvu. destruct Hvu as (s1 & s2 & Es).
      assert (Es' : ord l ++ v :: [] = (s1 ++ [u]) ++ v :: s2) by (rewrite Es, <- app_assoc; reflexivity).
      destruct (nodup_split _ _ _ _ _ Hno Es') as [E1 _]. rewrite E1.
      destruct s1 as [| w s1] using rev_ind; [reflexivity |]. exfalso. apply (N2 w).
      unfold up, S2. rewrite links_cons. apply in_or_app. left. cbn [ord]. rewrite E1. apply in_pairs_none.
      exists s1, [v]. rewrite <- !app_assoc. reflexivity. }
    destruct El as [b ->].
    assert (E2 : enc a2 (Br (Br Lf u b Lf) v false Lf) None) by (apply (g_enc _ _ G2); left; reflexivity).
    pose proof E2 as E2'. destruct E2' as (Hv2 & Hp2 & Hl2 & Hr2 & Hb2 & Hg2 & Eu2 & _). cbn [root] in Hl2, Hr2.
    assert (Hu2 : u < A.length a2) by apply Eu2.
    unfold unhang. fold a1. fold a2. rewrite Hl2.
    set (n := rd a2 v) in *. set (a3 := pull (A.set a2 v (set_lc n None)) v). set (a4 := A.set a3 u (set_par (rd a3 u) None)).
    assert (L3 : A.length a3 = A.length a2) by (unfold a3; rewrite length_pull; apply length_set).
    assert (L4 : A.length a4 = A.length a2) by (unfold a4; rewrite length_set; exact L3).
    assert (R3o : forall i, i <> v -> rd a3 i = rd a2 i) by (intros i Hi; apply rd_pull_set_other; congruence).
    assert (R4o : forall i, i <> u -> i <> v -> rd a4 i = rd a2 i)
      by (intros i H1 H2; unfold a4; rewrite rd_set_neq by congruence; apply R3o, H2).
    assert (R4u : rd a4 u = set_par (rd a2 u) None)
      by (unfold a4; rewrite rd_set_eq by lia; rewrite R3o by exact Huv'; reflexivity).
    assert (R4v : rd a4 v = set_agg (set_lc n None) (heavier None (heavier (key n) None))).
    { unfold a4. rewrite rd_set_neq by exact Huv'. unfold a3. rewrite rd_pull_eq by (rewrite length_set; exact Hv2).
      rewrite rd_set_eq by exact Hv2. cbn [lc rc set_lc]. rewrite Hr2. reflexivity. }
    assert (K4 : forall i, key (rd a4 i) = key (rd a2 i)).
    { intro i. unfold a4. rewrite key_set by (rewrite R3o by exact Huv'; reflexivity).
      unfold a3. rewrite key_pull. apply key_set. reflexivity. }
    assert (Hout : forall i, In i (sids R2) -> i <> u /\ i <> v).
    { intros i Hi. split; intros ->; [| exact (Hvout Hi)].
      apply (good_apart _ _ _ _ u G2 (in_br_l _ _ _ _ _ (in_br_x _ _ _ _)) Hi). }
    set (S3 := (Br Lf v false Lf, None) :: (Br Lf u b Lf, None) :: R2).
    assert (Ps : Permutation (sids S3) (sids S2)) by (unfold S3, S2, sids; cbn; apply perm_swap).
    assert (El3 : links S3 = links R2) by (unfold S3; rewrite !links_cons, !ord_one; reflexivity).
    assert (El2 : links S2 = (v, u) :: links R2) by (unfold S2; rewrite links_cons; destruct b; reflexivity).
    exists S3. split; [| split].
    - split.
      + intros t q [E | [E | H]].
        * injection E as <- <-. cbn [enc]. rewrite R4v. cbn [par lc rc rev set_agg set_lc agg].
          split; [lia |]. split; [exact Hp2 |]. split; [reflexivity |]. split; [exact Hr2 |]. split; [exact Hb2 |].
          split; [| split; exact I]. rewrite keys_br. cbn [keys ids flat_map app]. rewrite app_nil_r.
          rewrite R4v. unfold kl. cbn [key set_agg set_lc]. destruct (key n) as [e |]; cbn; [| reflexivity].
          split; [left; reflexivity | intros k [<- | []]; apply leb_refl].
        * injection E as <- <-. apply (enc_reparent a2 a4 Lf u b Lf (Some v) None); [exact Eu2 | | exact R4u | | lia].
          -- cbn [ids app]. constructor; [intros [] | constructor].
          -- intros i [[] | []].
        * apply (enc_frame a2); [| lia | apply (g_enc _ _ G2); right; exact H].
          intros i Hi. assert (Hi' : In i (sids R2)) by (apply in_sids; exists t, q; auto).
          destruct (Hout i Hi') as [H1 H2]. apply R4o; assumption.
      + apply (Permutation_NoDup (Permutation_sym Ps)), (g_nodup _ _ G2).
      + intros i Hi. apply (Permutation_in _ (Permutation_sym Ps)), (g_cover _ _ G2). lia.
      + intros t z [E | [E | H]]; [discriminate | discriminate |].
        destruct (g_pp _ _ G2 t z (or_intror H)) as [H1 H2]. split; [apply (Permutation_in _ (Permutation_sym Ps)), H1 | exact H2].
      + intro i. apply (acc_sub (up S2)); [| apply (g_acc _ _ G2)].
        intros j k Hj. unfold up in *. rewrite El2. right. rewrite <- El3. exact Hj.
    - intros i j. rewrite <- (A2 i j). unfold adj. rewrite El3, El2. cbn [In].
      assert (Nu : forall j', ~ In (u, j') (links R2)) by (intros j' H; exact (proj1 (Hout u (links_fst _ _ _ H)) eq_refl)).
      assert (Nv : forall j', ~ In (v, j') (links R2)) by (intros j' H; exact (Hvout (links_fst _ _ _ H))).
      split.
      + intro H. split; [destruct H; auto |].
        intros [[-> ->] | [-> ->]]; destruct H as [H | H]; solve [exact (Nu _ H) | exact (Nv _ H)].
      + intros [[[E | H] | [E | H]] N]; [| auto | | auto]; injection E as -> ->; exfalso; apply N; auto.
    - destruct K1 as [LK1 KK1], K2 as [LK2 KK2]. split; [lia | intro i; rewrite K4, KK2, KK1; reflexivity].
  Qed.
  (** **** Roots and paths *)

  Lemma ord_nonempty t x : root t = Some x -> ord t <> [].
  Proof. intros H E. apply ord_nil in E. subst. discriminate. Qed.

  Lemma hd_app_ne (xs ys : list nat) : xs <> [] -> hd_error (xs ++ ys) = hd_error xs.
  Proof. destruct xs; [intro H; contradiction | reflexivity]. Qed.

  (** [leftmost a x]: the top of the path of the subtree of [x]. *)
  Lemma leftmost_ok fuel : forall a C t0 x p, root t0 = Some x -> enc a (plug C t0) p -> NoDup (ids (plug C t0)) ->
    top_ok a p (ids (plug C t0)) -> size t0 <= fuel ->
    exists T', moved a (snd (leftmost a x fuel)) (plug C t0) T' p /\ hd_error (ord t0) = Some (fst (leftmost a x fuel)).
  Proof.
    induction fuel as [| k IH]; intros a C t0 x p Hx H Hn Ht Hs.
    { destruct t0; [discriminate | cbn in Hs; lia]. }
    cbn [leftmost].
    pose proof (push_ok a C t0 x p Hx H Hn) as M1. set (a1 := push a x) in *.
    destruct (pushed_br t0 x Hx) as (l & r & E). rewrite E in M1.
    assert (Hl : lc (rd a1 x) = root l).
    { destruct M1 as [E1 _]. apply enc_plug in E1. destruct E1 as [_ E1]. apply E1. }
    rewrite Hl.
    assert (Ho : ord t0 = ord l ++ x :: ord r) by (rewrite <- ord_pushed, E; reflexivity).
    destruct (root l) as [c |] eqn:Ec.
    - pose proof (moved_nodup _ _ _ _ _ M1 Hn) as Hn1. pose proof (moved_top_ok _ _ _ _ _ Ht M1) as Ht1.
      change (plug C (Br l x false r)) with (plug (Fr false x false r :: C) l) in M1, Hn1, Ht1.
      assert (Hs' : size l <= k) by (pose proof (size_pushed t0) as Sz; rewrite E in Sz; cbn in Sz; lia).
      destruct (IH a1 (Fr false x false r :: C) l c p Ec (proj1 M1) Hn1 Ht1 Hs') as (T' & M2 & Hh).
      exists T'. split; [exact (moved_trans _ _ _ _ _ _ _ M1 M2) |].
      rewrite Ho, hd_app_ne by exact (ord_nonempty _ _ Ec). exact Hh.
    - exists (plug C (Br l x false r)). cbn [fst snd]. split; [exact M1 |].
      destruct l; [| discriminate]. rewrite Ho. reflexivity.
  Qed.

  (** [find_root a v]: the root of the tree of [v], at the root of the
      splay tree of the path from it down to [v]. *)
  Lemma find_root_ok a S v : good a S -> v < A.length a ->
    exists r R, good (snd (find_root a v)) ((Br Lf (fst (find_root a v)) false r, None) :: R) /\
      Permutation (links ((Br Lf (fst (find_root a v)) false r, None) :: R)) (links S) /\
      kept a (snd (find_root a v)) /\ exists s, fst (find_root a v) :: ord r = s ++ [v].
  Proof.
    intros G Hv. destruct (access_ok a S v G Hv) as (l & R & G1 & P1 & K1).
    unfold find_root. set (a1 := access a v) in *. set (lr := leftmost a1 v (A.length a1)).
    cbn [fst snd]. set (T := Br l v false Lf) in *.
    assert (E1 : enc a1 T None) by (apply (g_enc _ _ G1); left; reflexivity).
    assert (Hn1 : NoDup (ids T)) by exact (good_nodup_tree _ _ T None G1 (or_introl eq_refl)).
    assert (Hs1 : size T <= A.length a1).
    { rewrite size_ids. apply nodup_bound; [exact Hn1 | intros i Hi; exact (enc_bound _ _ _ _ E1 Hi)]. }
    destruct (leftmost_ok (A.length a1) a1 [] T v None eq_refl E1 Hn1 (good_top _ _ _ _ G1 (or_introl eq_refl)) Hs1)
      as (T' & M2 & Hh). fold lr in M2, Hh. cbn [plug] in M2.
    destruct (good_moved _ _ _ _ _ _ G1 M2) as (G2 & El2 & K2).
    set (r0 := fst lr) in *. set (a2 := snd lr) in *.
    assert (Ho2 : ord T' = ord T) by apply M2.
    assert (Hr0 : In r0 (ids T')).
    { apply in_ord. rewrite Ho2. destruct (ord T) as [| h rest]; [discriminate | injection Hh as ->; left; reflexivity]. }
    destruct (good_splay _ _ _ _ r0 G2 Hr0) as (l2 & r2 & G3 & Eo3 & El3 & K3).
    assert (Hn3 : NoDup (ord (Br l2 r0 false r2))).
    { apply (Permutation_NoDup (Permutation_sym (ord_perm _))). exact (good_nodup_tree _ _ _ None G3 (or_introl eq_refl)). }
    assert (El2' : l2 = Lf).
    { apply ord_nil. cbn [ord] in Eo3, Hn3.
      destruct (ord l2) as [| z zs] eqn:Ez; [reflexivity | exfalso].
      assert (Ehd : hd_error (ord T) = Some z) by (rewrite <- Ho2, <- Eo3; reflexivity).
      rewrite Hh in Ehd. injection Ehd as <-.
      apply (nodup_app_disj _ _ r0 Hn3); [left; reflexivity | left; reflexivity]. }
    subst l2. exists r2, R. split; [exact G3 | split; [| split]].
    - rewrite El3, El2. exact P1.
    - exact (kept_trans _ _ _ (kept_trans _ _ _ K1 K2) K3).
    - exists (ord l). cbn [ord app] in Eo3. rewrite Eo3, Ho2. reflexivity.
  Qed.

  (** [walk S i ns j]: the nodes [ns], linked one to the next, lead from
      [i] to [j]. *)
  Fixpoint walk (S : list sp) (i : nat) (ns : list nat) (j : nat) : Prop :=
    match ns with [] => i = j | k :: ns' => adj S i k /\ walk S k ns' j end.

  Lemma walk_mono S S' : (forall i j, adj S i j -> adj S' i j) -> forall ns i j, walk S i ns j -> walk S' i ns j.
  Proof.
    intros H ns. induction ns as [| k ns IH]; intros i j W; [exact W |]. destruct W as [Hk W].
    split; [apply H, Hk | apply IH, W].
  Qed.

  Lemma chain_walk S h rest j : incl (chain h rest) (links S) -> (exists s, h :: rest = s ++ [j]) -> walk S h rest j.
  Proof.
    revert h. induction rest as [| k rest IH]; intros h Hc (s & Es).
    - destruct s as [| z s]; [injection Es as ->; reflexivity |]. destruct s; discriminate.
    - cbn [chain] in Hc. split; [right; apply Hc; left; reflexivity |].
      apply IH; [intros ij H; apply Hc; right; exact H |].
      destruct s as [| z s]; [destruct rest; discriminate |]. injection Es as _ Es. exists s. exact Es.
  Qed.

  (** [path_max]'s splay trees: [u] the root of its tree, and the path from
      it to [v], if [v] is in that tree. *)
  Lemma path_ok a S iu iv : good a S -> iu < A.length a -> iv < A.length a ->
    let r := find_root (evert a iu) iv in
    exists S', good (snd r) S' /\ (forall i j, adj S' i j <-> adj S i j) /\ kept a (snd r) /\
      (fst r = iu -> exists ns, walk S iu ns iv /\ NoDup (iu :: ns) /\
         agg_ok (agg (rd (snd r) iu)) (flat_map (fun i => kl (rd a i)) (iu :: ns))) /\
      (fst r <> iu -> ~ nconn S iu iv).
  Proof.
    intros G Hu Hv r. destruct (evert_ok a S iu G Hu) as (l1 & R1 & G1 & A1 & K1 & N1).
    set (a1 := evert a iu) in *. set (S1 := (Br l1 iu true Lf, None) :: R1) in *.
    destruct (find_root_ok a1 S1 iv G1 ltac:(destruct K1 as [L1 _]; lia)) as (rt & R & G2 & P2 & K2 & (s & Es)).
    fold r in G2, P2, K2, Es. set (r0 := fst r) in *. set (a2 := snd r) in *.
    set (S2 := (Br Lf r0 false rt, None) :: R) in *.
    assert (A2 : forall i j, adj S2 i j <-> adj S i j) by (intros i j; rewrite (adj_perm _ _ P2 i j); apply A1).
    assert (Hc : incl (chain r0 (ord rt)) (links S2)) by (intros ij H; unfold S2; rewrite links_cons; apply in_or_app; left; exact H).
    pose proof (good_nodup_tree _ _ _ None G2 (or_introl eq_refl)) as Hn2.
    assert (Hno : NoDup (r0 :: ord rt)) by (apply (Permutation_NoDup (Permutation_sym (ord_perm (Br Lf r0 false rt)))); exact Hn2).
    exists S2. split; [exact G2 | split; [exact A2 | split; [exact (kept_trans _ _ _ K1 K2) | split]]].
    - intro E. rewrite <- E. exists (ord rt). split; [| split; [exact Hno |]].
      + apply (walk_mono S2); [intros i j; apply A2 |]. apply chain_walk; [exact Hc | exists s; exact Es].
      + pose proof (enc_agg _ _ _ (g_enc _ _ G2 _ _ (or_introl eq_refl))) as Ga. cbn [root agg_at] in Ga.
        apply (agg_ok_same _ (keys a2 (Br Lf r0 false rt))); [| exact Ga].
        destruct (kept_trans _ _ _ K1 K2) as [_ Ka]. rewrite (keys_same a a2) by (intros i _; apply Ka).
        intro k. unfold keys. rewrite !in_flat_map. split; intros (i & Hi & Hk); exists i; split; try exact Hk.
        * apply in_ord in Hi. exact Hi.
        * apply in_ord. exact Hi.
    - intros Hne Hconn. apply Hne. symmetry.
      apply (roots_conn a2 S2 iu r0 G2).
      + intros j H. apply (N1 j). unfold up in *. apply (Permutation_in _ P2), H.
      + intros j H. unfold up, S2 in H. rewrite links_cons in H. apply in_app_or in H. destruct H as [H | H].
        * cbn [ord app pairs] in H. apply (in_map fst) in H. rewrite map_fst_chain in H. cbn [fst] in H.
          apply NoDup_cons_iff in Hno. exact (proj1 Hno H).
        * exact (good_apart _ _ _ _ r0 G2 (in_br_x _ _ _ _) (links_fst _ _ _ H)).
      + apply (conn_trans _ _ iv); [apply (nconn_iff S2 S A2), Hconn |].
        assert (Hiv : In iv (r0 :: ord rt)) by (rewrite Es; apply in_or_app; right; left; reflexivity).
        destruct Hiv as [E | Hiv]; [rewrite E; apply conn_refl |]. apply above_nconn, (chain_above _ _ _ _ Hc Hiv).
  Qed.
End LinkCutPaths.
