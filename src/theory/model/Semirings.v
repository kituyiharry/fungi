(** * Semirings: what a path algorithm computes

    The [add] over the walks from [s] to [t] of the [mul] of the weights
    along each (Sigs.v, [SemiringSig]; algo/path/PathAlgebra.v):

    - [BoolSemiring]: [or] and [and], whether [t] can be reached;
    - [MinPlus]: [min] and [+] over [nat], with [None] for infinity, the
      length of a shortest walk;
    - [CountSemiring]: [+] and [*] over [nat], the number of walks;
    - [MaxMin]: [max] and [min] over [nat], with [None] for infinity, the
      width of a widest walk: the most that can go through all its edges.

    Each has the laws of a semiring ([LawfulSemiringSig]), and all but
    [CountSemiring] the law that going round a cycle adds nothing
    ([LawfulAbsorbSemiringSig]). impl/ListImpl.v has them under the same
    names. *)

From Stdlib Require Import Bool PeanoNat Lia.
From Fungi.model Require Import Sigs.

(** Whether there is a path: [or] over the paths of [and] along each. *)
Module BoolSemiring <: LawfulAbsorbSemiringSig.
  Definition t    : Type := bool.
  Definition zero : t := false.
  Definition add  : t -> t -> t := orb.
  Definition one  : t := true.
  Definition mul  : t -> t -> t := andb.

  Ltac solve := intros; repeat match goal with x : t |- _ => destruct x end; reflexivity.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. solve. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. solve. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. solve. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. solve. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. solve. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. solve. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. solve. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z). Proof. solve. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z). Proof. solve. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. solve. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. solve. Qed.
  Lemma add_1_l x : add one x = one.                                  Proof. solve. Qed.
End BoolSemiring.

(** The length of a shortest path: [min] over the paths of [+] along each.
    [None] is infinity, the length when there is no path. *)
Module MinPlus <: LawfulAbsorbSemiringSig.
  Definition t    : Type := option nat.
  Definition zero : t := None.
  Definition add (x y : t) : t :=
    match x, y with
    | None, _ => y
    | _, None => x
    | Some a, Some b => Some (Nat.min a b)
    end.
  Definition one  : t := Some 0.
  Definition mul (x y : t) : t :=
    match x, y with
    | Some a, Some b => Some (a + b)
    | _, _ => None
    end.

  Ltac solve :=
    intros; repeat match goal with x : t |- _ => destruct x end;
    cbn; try reflexivity; f_equal; lia.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. solve. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. solve. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. solve. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. solve. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. solve. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. solve. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. solve. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z). Proof. solve. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z). Proof. solve. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. solve. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. solve. Qed.
  (** No weight is below [0]: going round a cycle never makes a walk
      shorter. *)
  Lemma add_1_l x : add one x = one.                                  Proof. solve. Qed.
End MinPlus.

(** How many paths there are: [+] over the paths of [*] along each, with
    weight 1 on each edge. [one] does not absorb ([1 + 1] is [2]): with a
    cycle there are infinitely many walks, so there is no closure, but the
    walks of at most [k] edges can be counted. *)
Module CountSemiring <: LawfulSemiringSig.
  Definition t    : Type := nat.
  Definition zero : t := 0.
  Definition add  : t -> t -> t := Nat.add.
  Definition one  : t := 1.
  Definition mul  : t -> t -> t := Nat.mul.

  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. apply Nat.add_assoc. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. reflexivity. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. apply Nat.add_0_r. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. apply Nat.add_comm. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. apply Nat.mul_assoc. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. apply Nat.mul_1_l. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. apply Nat.mul_1_r. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z).
  Proof. apply Nat.mul_add_distr_l. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z).
  Proof. apply Nat.mul_add_distr_r. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. reflexivity. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. apply Nat.mul_0_r. Qed.
End CountSemiring.

(** The width of a widest walk: [max] over the walks of [min] along each, the
    width of its narrowest edge. [None] is infinity, the width of the walk
    with no edges; [Some 0] is the width when there is no walk. *)
Module MaxMin <: LawfulAbsorbSemiringSig.
  Definition t    : Type := option nat.
  Definition zero : t := Some 0.
  Definition add (x y : t) : t :=
    match x, y with
    | None, _ | _, None => None
    | Some a, Some b => Some (Nat.max a b)
    end.
  Definition one  : t := None.
  Definition mul (x y : t) : t :=
    match x, y with
    | None, _ => y
    | _, None => x
    | Some a, Some b => Some (Nat.min a b)
    end.

  Ltac solve :=
    intros; repeat match goal with x : t |- _ => destruct x end;
    unfold zero, one; cbn -[Nat.min Nat.max]; try reflexivity; f_equal; lia.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. solve. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. solve. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. solve. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. solve. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. solve. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. solve. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. solve. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z). Proof. solve. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z). Proof. solve. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. solve. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. solve. Qed.
  Lemma add_1_l x : add one x = one.                                  Proof. solve. Qed.
End MaxMin.
