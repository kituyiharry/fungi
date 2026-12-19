(** * Sums over a monoid, and what follows from the laws

    - [msum zero add n f]: [f 0 + ... + f (n - 1)], and [msum_list zero add l]:
      the sum of a list, for any [zero] and [add]. They are functions, not
      functors, so an extracted algorithm that sums uses them as they are.
    - [CommMonoidFacts M]: sums over a commutative monoid, as [sum] and
      [sum_list]: splitting, reordering, and moving between sums by index and
      sums of lists.
    - [GroupFacts N]: with [sub] as well ([LawfulNumSig]): minus, [neg], and
      how it goes through sums.
    - [SemiringFacts S]: with [mul] as well ([LawfulSemiringSig]): the weight
      of a path ([prod_list]), the [add] over several ([path_sum]), and that
      [mul] distributes over sums, which is how a path algorithm extends every
      path by an edge at once ([path_sum_extend]).

    The interfaces are in Sigs.v. Apply these functors only in modules that are
    not extracted: they hold nothing that runs, and would leave an empty module
    behind. *)

From Stdlib Require Import List Arith PeanoNat Permutation Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.

(** ** Sums *)

Section Sum.
  Context {A : Type} (zero : A) (add : A -> A -> A).

  (* [msum_from add f acc i k]: [acc + f i + ... + f (i + k - 1)], in a loop *)
  Fixpoint msum_from (f : nat -> A) (acc : A) (i k : nat) : A :=
    match k with
    | O   => acc
    | S k => msum_from f (add acc (f i)) (S i) k
    end.

  (** [msum zero add n f]: [f 0 + ... + f (n - 1)], added from the left in a
      loop; [zero] if [n = 0]. *)
  Definition msum (n : nat) (f : nat -> A) : A := msum_from f zero 0 n.

  (** [msum_list zero add l]: the sum of the elements of [l]. *)
  Definition msum_list (l : list A) : A := fold_right add zero l.
End Sum.

(** ** Commutative monoids *)

Module CommMonoidFacts (M : LawfulCommMonoidSig).
  Notation sum      := (msum M.zero M.add).
  Notation sum_list := (msum_list M.zero M.add).

  Lemma add_swap x y z w : M.add (M.add x y) (M.add z w) = M.add (M.add x z) (M.add y w).
  Proof.
    rewrite <- !M.add_assoc. f_equal. rewrite !M.add_assoc. f_equal. apply M.add_comm.
  Qed.

  (** *** By index *)

  Lemma sum_from_S f acc i k :
    msum_from M.add f acc i (S k) = M.add (msum_from M.add f acc i k) (f (i + k)).
  Proof.
    revert acc i. induction k as [| k IH]; intros acc i.
    - cbn. rewrite Nat.add_0_r. reflexivity.
    - change (msum_from M.add f acc i (S (S k)))
        with (msum_from M.add f (M.add acc (f i)) (S i) (S k)).
      rewrite IH, Nat.add_succ_r. reflexivity.
  Qed.

  Lemma sum_0 f : sum 0 f = M.zero.
  Proof. reflexivity. Qed.

  Lemma sum_S n f : sum (S n) f = M.add (sum n f) (f n).
  Proof. unfold msum. rewrite sum_from_S. reflexivity. Qed.

  Lemma sum_ext n f g : (forall j, j < n -> f j = g j) -> sum n f = sum n g.
  Proof.
    induction n as [| n IH]; intro H; [reflexivity |]. rewrite !sum_S.
    f_equal; [apply IH; intros j Hj; apply H; lia | apply H; lia].
  Qed.

  Lemma sum_zero n f : (forall j, j < n -> f j = M.zero) -> sum n f = M.zero.
  Proof.
    induction n as [| n IH]; intro H; [reflexivity |].
    rewrite sum_S, (H n (Nat.lt_succ_diag_r n)), IH; [apply M.add_0_l |].
    intros j Hj. apply H. lia.
  Qed.

  Lemma sum_add n f g : sum n (fun j => M.add (f j) (g j)) = M.add (sum n f) (sum n g).
  Proof.
    induction n as [| n IH]; [symmetry; apply M.add_0_l |].
    rewrite !sum_S, IH. apply add_swap.
  Qed.

  (** [x] at [i], and [zero] everywhere else, adds up to [x]. *)
  Lemma sum_delta n i x :
    i < n -> sum n (fun j => if Nat.eqb i j then x else M.zero) = x.
  Proof.
    induction n as [| n IH]; intro Hi; [lia |]. rewrite sum_S.
    destruct (Nat.eq_dec i n) as [-> | Hne].
    - rewrite Nat.eqb_refl, sum_zero; [apply M.add_0_l |].
      intros j Hj. destruct (Nat.eqb_spec n j); [lia | reflexivity].
    - rewrite IH by lia. destruct (Nat.eqb_spec i n); [contradiction | apply M.add_0_r].
  Qed.

  (** *** Lists *)

  Lemma sum_list_app l1 l2 : sum_list (l1 ++ l2) = M.add (sum_list l1) (sum_list l2).
  Proof.
    unfold msum_list. induction l1 as [| x l1 IH]; cbn; [symmetry; apply M.add_0_l |].
    rewrite IH. apply M.add_assoc.
  Qed.

  (** The order does not matter. *)
  Lemma sum_list_perm l1 l2 : Permutation l1 l2 -> sum_list l1 = sum_list l2.
  Proof.
    unfold msum_list. induction 1; cbn.
    - reflexivity.
    - rewrite IHPermutation. reflexivity.
    - rewrite !M.add_assoc, (M.add_comm y x). reflexivity.
    - rewrite IHPermutation1. exact IHPermutation2.
  Qed.

  (** Adding by index is adding the list. *)
  Lemma sum_nth {A : Type} (l : list A) (f : nat -> M.t) (g : A -> M.t) :
    (forall j a, nth_error l j = Some a -> f j = g a) -> sum (length l) f = sum_list (map g l).
  Proof.
    induction l as [| a l IH] using rev_ind; intro H; [reflexivity |].
    rewrite length_app, Nat.add_1_r, sum_S, map_app, sum_list_app. f_equal.
    - apply IH. intros j b Hj. apply H. rewrite nth_error_app1; [exact Hj |].
      apply nth_error_Some. congruence.
    - unfold msum_list. cbn. rewrite M.add_0_r. apply H.
      rewrite nth_error_app2, Nat.sub_diag by lia. reflexivity.
  Qed.

  (** Adding what [p] keeps is adding everything, with [zero] for the rest. *)
  Lemma sum_list_filter {A : Type} (p : A -> bool) (f g : A -> M.t) l :
    (forall x, In x l -> f x = if p x then g x else M.zero) ->
    sum_list (map f l) = sum_list (map g (filter p l)).
  Proof.
    unfold msum_list. induction l as [| x l IH]; intro H; [reflexivity |]. cbn.
    rewrite (H x (or_introl eq_refl)), IH by (intros y Hy; apply H; right; exact Hy).
    destruct (p x); [reflexivity | apply M.add_0_l].
  Qed.
End CommMonoidFacts.

(** ** Commutative groups *)

Module GroupFacts (N : LawfulNumSig).
  Include CommMonoidFacts N.

  (** [neg x]: [-x]. *)
  Notation neg x := (N.sub N.zero x).

  Lemma neg_zero : neg N.zero = N.zero.
  Proof. rewrite <- (N.add_0_l (neg N.zero)). apply N.add_neg. Qed.

  (** The inverse is unique. *)
  Lemma neg_unique x y : N.add x y = N.zero -> neg x = y.
  Proof.
    intro H. transitivity (N.add (neg x) (N.add x y)).
    - rewrite H. symmetry. apply N.add_0_r.
    - rewrite N.add_assoc, (N.add_comm (neg x) x), N.add_neg. apply N.add_0_l.
  Qed.

  Lemma neg_add x y : neg (N.add x y) = N.add (neg x) (neg y).
  Proof.
    apply neg_unique.
    rewrite <- N.add_assoc, (N.add_assoc y), (N.add_comm y (neg x)), <- (N.add_assoc (neg x)).
    rewrite N.add_neg, N.add_0_r. apply N.add_neg.
  Qed.

  Lemma sum_neg n f : sum n (fun j => neg (f j)) = neg (sum n f).
  Proof.
    induction n as [| n IH]; [symmetry; apply neg_zero |].
    rewrite !sum_S, IH, neg_add. reflexivity.
  Qed.
End GroupFacts.

(** ** Semirings *)

Module SemiringFacts (S : LawfulSemiringSig).
  Include CommMonoidFacts S.

  (** [prod_list l]: the [mul] of the weights [l] along a path, in order; [one]
      for the path with no edges. It is [msum_list] over [mul]. *)
  Notation prod_list := (msum_list S.one S.mul).

  (** [path_sum ps]: the [add], over the paths [ps], of the [mul] along each:
      what a path algorithm computes over all the paths from one vertex to
      another. *)
  Definition path_sum (ps : list (list S.t)) : S.t := sum_list (map prod_list ps).

  Lemma prod_list_app l1 l2 : prod_list (l1 ++ l2) = S.mul (prod_list l1) (prod_list l2).
  Proof.
    unfold msum_list. induction l1 as [| x l1 IH]; cbn; [symmetry; apply S.mul_1_l |].
    rewrite IH. apply S.mul_assoc.
  Qed.

  (** *** [mul] distributes over sums *)

  Lemma mul_sum_l x n f : S.mul x (sum n f) = sum n (fun j => S.mul x (f j)).
  Proof.
    induction n as [| n IH]; [apply S.mul_0_r |].
    rewrite !sum_S, S.mul_add_distr_l, IH. reflexivity.
  Qed.

  Lemma mul_sum_r x n f : S.mul (sum n f) x = sum n (fun j => S.mul (f j) x).
  Proof.
    induction n as [| n IH]; [apply S.mul_0_l |].
    rewrite !sum_S, S.mul_add_distr_r, IH. reflexivity.
  Qed.

  Lemma mul_sum_list_l x l : S.mul x (sum_list l) = sum_list (map (S.mul x) l).
  Proof.
    unfold msum_list. induction l as [| y l IH]; cbn; [apply S.mul_0_r |].
    rewrite S.mul_add_distr_l, IH. reflexivity.
  Qed.

  Lemma mul_sum_list_r x l : S.mul (sum_list l) x = sum_list (map (fun y => S.mul y x) l).
  Proof.
    unfold msum_list. induction l as [| y l IH]; cbn; [apply S.mul_0_l |].
    rewrite S.mul_add_distr_r, IH. reflexivity.
  Qed.

  (** *** Paths *)

  Lemma path_sum_app ps qs : path_sum (ps ++ qs) = S.add (path_sum ps) (path_sum qs).
  Proof. unfold path_sum. rewrite map_app. apply sum_list_app. Qed.

  (** Paths in any order. *)
  Lemma path_sum_perm ps qs : Permutation ps qs -> path_sum ps = path_sum qs.
  Proof. intro H. unfold path_sum. apply sum_list_perm, Permutation_map, H. Qed.

  (** Putting the edge [x] in front of every path is [mul] by [x] once, on the
      sum: an algorithm can extend all its paths by an edge without listing
      them. *)
  Lemma path_sum_extend x ps : S.mul x (path_sum ps) = path_sum (map (cons x) ps).
  Proof.
    unfold path_sum. rewrite mul_sum_list_l, !map_map. reflexivity.
  Qed.

  (** And the same at the other end. *)
  Lemma path_sum_extend_r x ps :
    S.mul (path_sum ps) x = path_sum (map (fun p => p ++ [x]) ps).
  Proof.
    unfold path_sum. rewrite mul_sum_list_r, !map_map. f_equal. apply map_ext.
    intro p. rewrite prod_list_app.
    change (prod_list [x]) with (S.mul x S.one). rewrite S.mul_1_r. reflexivity.
  Qed.
End SemiringFacts.
