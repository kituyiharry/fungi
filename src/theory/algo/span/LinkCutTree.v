(** * The splay trees of a link-cut tree, as values

    For the proofs of LinkCut.v: the splay trees that its array of nodes
    holds, as trees of indexes, and what they mean, the paths of the forest.

    - [tree]: a node [Br l x b r] is the index [x], its subtrees, and [b],
      whether the subtree is to be turned round. [ids t] are its indexes,
      left to right as they are; [ord t] in the order they stand for, once
      every subtree that is to be turned round is: a path of the forest,
      from the top down.
    - [mk d h y b s]: the node [y] with [h] on the side [d] ([true] for the
      right) and [s] on the other. [plug C t]: the tree [t] in the holes of
      the frames [C], from the bottom up: a zipper, which a rotation or a
      push changes at the bottom only.
    - [pairs s p]: the links of the path [s], each from a node to the one
      above it, and from the top of [s] to [p], the node that [s] hangs
      from, if any. *)

From Stdlib Require Import List Bool Arith Permutation Lia.
Import ListNotations.

Inductive tree : Type := Lf | Br (l : tree) (x : nat) (b : bool) (r : tree).

Fixpoint ids (t : tree) : list nat :=
  match t with Lf => [] | Br l x _ r => ids l ++ x :: ids r end.

Fixpoint ord (t : tree) : list nat :=
  match t with
  | Lf => []
  | Br l x b r => if b then rev (ord l ++ x :: ord r) else ord l ++ x :: ord r
  end.

Definition root (t : tree) : option nat := match t with Lf => None | Br _ x _ _ => Some x end.

(** To be turned round, or not any more. *)
Definition tog (t : tree) : tree := match t with Lf => Lf | Br l x b r => Br l x (negb b) r end.

(** Turned round at the root, the subtrees to be turned round. *)
Definition pushed (t : tree) : tree :=
  match t with Br l x true r => Br (tog r) x false (tog l) | _ => t end.

Definition mk (d : bool) (h : tree) (y : nat) (b : bool) (s : tree) : tree :=
  if d then Br s y b h else Br h y b s.

(** A frame: the node [fy], with the hole on the side [fd] and [fs] on the
    other. *)
Record frame : Type := Fr { fd : bool; fy : nat; fb : bool; fs : tree }.

Fixpoint plug (C : list frame) (t : tree) : tree :=
  match C with [] => t | Fr d y b s :: C' => plug C' (mk d t y b s) end.

(** The parent of the hole, or [p] if it is the whole tree. *)
Definition top (C : list frame) (p : option nat) : option nat :=
  match C with [] => p | Fr _ y _ _ :: _ => Some y end.

Fixpoint size (t : tree) : nat := match t with Lf => 0 | Br l _ _ r => size l + S (size r) end.

(** ** Nodes and paths *)

Lemma ord_perm t : Permutation (ord t) (ids t).
Proof.
  induction t as [| l IHl x b r IHr]; [reflexivity |]. cbn [ord ids].
  assert (H : Permutation (ord l ++ x :: ord r) (ids l ++ x :: ids r))
    by (apply Permutation_app; [exact IHl | apply perm_skip, IHr]).
  destruct b; [| exact H]. rewrite <- H. apply Permutation_sym, Permutation_rev.
Qed.

Lemma length_ids t : length (ids t) = size t.
Proof. induction t as [| l IHl x b r IHr]; cbn; [reflexivity |]. rewrite length_app. cbn. lia. Qed.

Lemma length_ord t : length (ord t) = size t.
Proof. rewrite (Permutation_length (ord_perm t)). apply length_ids. Qed.

Lemma in_ord t x : In x (ord t) <-> In x (ids t).
Proof. split; apply Permutation_in; [apply ord_perm | apply Permutation_sym, ord_perm]. Qed.

Lemma ids_tog t : ids (tog t) = ids t.
Proof. destruct t; reflexivity. Qed.

Lemma ord_tog t : ord (tog t) = rev (ord t).
Proof. destruct t as [| l x [] r]; cbn; [reflexivity | rewrite rev_involutive; reflexivity | reflexivity]. Qed.

Lemma root_tog t : root (tog t) = root t.
Proof. destruct t; reflexivity. Qed.

Lemma size_tog t : size (tog t) = size t.
Proof. destruct t; reflexivity. Qed.

Lemma ord_pushed t : ord (pushed t) = ord t.
Proof.
  destruct t as [| l x [] r]; [reflexivity | | reflexivity]. cbn [pushed ord].
  rewrite !ord_tog, rev_app_distr. cbn [rev]. rewrite <- app_assoc. reflexivity.
Qed.

Lemma ids_pushed t : Permutation (ids (pushed t)) (ids t).
Proof.
  destruct t as [| l x [] r]; [reflexivity | | reflexivity]. cbn [pushed ids]. rewrite !ids_tog.
  rewrite <- !Permutation_middle. apply perm_skip, Permutation_app_comm.
Qed.

Lemma size_pushed t : size (pushed t) = size t.
Proof. destruct t as [| l x [] r]; cbn; rewrite ?size_tog; lia. Qed.

Lemma ids_mk d h y b s : Permutation (ids (mk d h y b s)) (ids h ++ y :: ids s).
Proof.
  destruct d; cbn; [| reflexivity].
  rewrite <- !Permutation_middle. apply perm_skip, Permutation_app_comm.
Qed.

Lemma root_mk d h y b s : root (mk d h y b s) = Some y.
Proof. destruct d; reflexivity. Qed.

Lemma size_mk d h y b s : size (mk d h y b s) = size h + S (size s).
Proof. destruct d; cbn; lia. Qed.

Lemma mk_neg d h y b s : mk d h y b s = mk (negb d) s y b h.
Proof. destruct d; reflexivity. Qed.

(** A rotation keeps the order. *)
Lemma ord_rotate d A x B y S :
  ord (mk d A x false (mk d B y false S)) = ord (mk d (mk d A x false B) y false S).
Proof. destruct d; cbn; rewrite <- app_assoc; reflexivity. Qed.

Lemma ids_rotate d A x B y S :
  Permutation (ids (mk d A x false (mk d B y false S))) (ids (mk d (mk d A x false B) y false S)).
Proof.
  rewrite !ids_mk. rewrite <- app_assoc. reflexivity.
Qed.

Lemma ord_plug C t t' : ord t = ord t' -> ord (plug C t) = ord (plug C t').
Proof.
  revert t t'. induction C as [| [d y b s] C IH]; intros t t' E; [exact E |]. cbn [plug].
  apply IH. destruct d; cbn; rewrite E; reflexivity.
Qed.

Lemma ids_plug C t t' : Permutation (ids t) (ids t') -> Permutation (ids (plug C t)) (ids (plug C t')).
Proof.
  revert t t'. induction C as [| [d y b s] C IH]; intros t t' E; [exact E |]. cbn [plug].
  apply IH. rewrite !ids_mk. apply Permutation_app_tail, E.
Qed.

Lemma ids_plug_app C t : Permutation (ids (plug C t)) (ids t ++ flat_map (fun f => fy f :: ids (fs f)) C).
Proof.
  revert t. induction C as [| [d y b s] C IH]; intro t; cbn [plug flat_map]; [rewrite app_nil_r; reflexivity |].
  rewrite IH, ids_mk. cbn [fy fs]. rewrite <- app_assoc. reflexivity.
Qed.

Lemma in_plug C t x : In x (ids t) -> In x (ids (plug C t)).
Proof. intro H. apply (Permutation_in _ (Permutation_sym (ids_plug_app C t))). apply in_or_app. left. exact H. Qed.

Lemma size_plug_ge C t : length C + size t <= size (plug C t).
Proof.
  revert t. induction C as [| [d y b s] C IH]; intro t; cbn [plug length]; [lia |].
  specialize (IH (mk d t y b s)). rewrite size_mk in IH. lia.
Qed.

(** ** Links *)

(** [chain prev s]: each node of [s] linked to the one before it, the first
    to [prev]. *)
Fixpoint chain (prev : nat) (s : list nat) : list (nat * nat) :=
  match s with [] => [] | n :: s' => (n, prev) :: chain n s' end.

(** [pairs s p]: the links of the path [s], hung from [p]. *)
Definition pairs (s : list nat) (p : option nat) : list (nat * nat) :=
  match s with
  | [] => []
  | h :: s' => match p with Some y => (h, y) :: chain h s' | None => chain h s' end
  end.

Lemma pairs_some s x : pairs s (Some x) = chain x s.
Proof. destruct s; reflexivity. Qed.

Lemma chain_app prev s1 x s2 : chain prev (s1 ++ x :: s2) = chain prev (s1 ++ [x]) ++ chain x s2.
Proof.
  revert prev. induction s1 as [| a s1 IH]; intro prev; cbn; [reflexivity |]. rewrite IH. reflexivity.
Qed.

(** Splitting a path at [x]: what hangs below [x] hangs from it. *)
Lemma pairs_app s1 x s2 p : pairs (s1 ++ x :: s2) p = pairs (s1 ++ [x]) p ++ pairs s2 (Some x).
Proof.
  rewrite pairs_some. destruct s1 as [| a s1]; cbn [app pairs].
  - destruct p; reflexivity.
  - rewrite chain_app. destruct p; reflexivity.
Qed.

Lemma in_chain prev s n m : In (n, m) (chain prev s) <-> exists s1 s2, prev :: s = s1 ++ m :: n :: s2.
Proof.
  revert prev. induction s as [| a s IH]; intro prev; cbn [chain In].
  - split; [intros [] |]. intros (s1 & s2 & E). destruct s1 as [| c [| c' s1]]; cbn in E; discriminate.
  - split.
    + intros [E | H]; [injection E as -> ->; exists [], s; reflexivity |].
      apply IH in H. destruct H as (s1 & s2 & E). exists (prev :: s1), s2. rewrite E. reflexivity.
    + intros (s1 & s2 & E). destruct s1 as [| c s1]; cbn in E.
      * injection E as -> -> ->. left. reflexivity.
      * injection E as -> E. right. apply IH. exists s1, s2. exact E.
Qed.

Lemma in_pairs_none s n m : In (n, m) (pairs s None) <-> exists s1 s2, s = s1 ++ m :: n :: s2.
Proof.
  destruct s as [| h s]; cbn [pairs].
  - split; [intros [] |]. intros (s1 & s2 & E). destruct s1; discriminate.
  - apply in_chain.
Qed.

Lemma in_pairs s p n m : In (n, m) (pairs s p) <->
  (p = Some m /\ hd_error s = Some n) \/ exists s1 s2, s = s1 ++ m :: n :: s2.
Proof.
  destruct p as [y |].
  - destruct s as [| h s]; cbn [pairs In hd_error].
    + split; [intros [] |]. intros [[_ E] | (s1 & s2 & E)]; [discriminate | destruct s1; discriminate].
    + rewrite <- (in_pairs_none (h :: s)). cbn [pairs]. split.
      * intros [E | H]; [injection E as -> ->; left; auto | right; exact H].
      * intros [[E1 E2] | H]; [injection E1 as ->; injection E2 as ->; left; reflexivity | right; exact H].
  - rewrite in_pairs_none. split; [intro H; right; exact H |]. intros [[E _] | H]; [discriminate | exact H].
Qed.

Lemma in_pairs_fst s p n m : In (n, m) (pairs s p) -> In n s.
Proof.
  intro H. apply in_pairs in H. destruct H as [[_ E] | (s1 & s2 & E)].
  - destruct s; cbn in E; [discriminate |]. injection E as ->. left. reflexivity.
  - rewrite E. apply in_or_app. right. right. left. reflexivity.
Qed.

Lemma in_pairs_snd s p n m : In (n, m) (pairs s p) -> In m s \/ p = Some m.
Proof.
  intro H. apply in_pairs in H. destruct H as [[E _] | (s1 & s2 & E)]; [right; exact E |].
  left. rewrite E. apply in_or_app. right. left. reflexivity.
Qed.

(** A path turned round has the same links, each the other way. *)
Lemma in_pairs_rev s n m : In (n, m) (pairs (rev s) None) <-> In (m, n) (pairs s None).
Proof.
  rewrite !in_pairs_none. split; intros (s1 & s2 & E).
  - exists (rev s2), (rev s1). rewrite <- (rev_involutive s), E.
    rewrite rev_app_distr. cbn. rewrite <- !app_assoc. reflexivity.
  - exists (rev s2), (rev s1). rewrite E, rev_app_distr. cbn. rewrite <- !app_assoc. reflexivity.
Qed.

Lemma map_fst_chain prev s : map fst (chain prev s) = s.
Proof. revert prev. induction s as [| a s IH]; intro prev; cbn; [reflexivity | rewrite IH; reflexivity]. Qed.

(** Each node of a path is linked to one node at most. *)
Lemma incl_fst_pairs s p : incl (map fst (pairs s p)) s /\ (NoDup s -> NoDup (map fst (pairs s p))).
Proof.
  destruct s as [| h s]; cbn [pairs]; [split; [intros x [] | constructor] |].
  destruct p as [y |]; cbn [map]; rewrite map_fst_chain; cbn [fst].
  - split; [intros x H; exact H | intro H; exact H].
  - split; [intros x H; right; exact H | intro H; inversion H; assumption].
Qed.
