(** * The interfaces that the models and algorithms are functors over

    - [EqSig]: a type with a boolean equality. [ArcGraph.Make] takes one, and
      [ListImpl]'s lists are built on one.
    - [OrderSig]: a total order, as a boolean [leb]. [UGraph.MakeOrd] takes
      one, to list each edge of an undirected graph once.
    - [SetSig] and [MapSig]: finite sets and maps. [AdjGraph.Make] takes one of
      each, and the algorithms take a set to mark the vertices they have seen.
    - [PArraySig]: persistent arrays, which grow at the end. [UnionFind.Make]
      keeps its nodes in one. OCaml's [Array] is not one, as it is mutable:
      the library's [Parray] is.

    They are named after OCaml's [Set.S] and [Map.S], and are subsets of
    them, so OCaml's [String], [Int], [Set.Make (String)] and
    [Map.Make (String)] are implementations of them as they are.

    Each extracted OCaml file has its own copy of the ones that it uses.
    OCaml compares module types by their contents, so the copies are
    interchangeable: one [Set.Make (String)] fits all of them.

    - [MonoidSig] and [SemiringSig]: values that can be combined, such as
      weights, with their laws as separate interfaces ([LawfulMonoidSig],
      [LawfulCommMonoidSig], [LawfulSemiringSig]). Algebra.v has what follows
      from the laws.
    - [WeightSig]: weights that can be added and compared, for the spanning
      trees (algo/span). [LawfulWeightSig] adds the laws: a total order, and
      a commutative monoid whose sums keep the order.
    - [NumSig]: numbers that can be added and subtracted, for the weights of
      the Laplacian (algo/laplacian/GraphLaplacian.v); OCaml's [Int] and
      [Float] are implementations of it as they are. [LawfulNumSig] adds the
      laws that the proofs need.

    Also here, for the proofs: [dec_of_eqb], decidable equality from a boolean
    one, and [SetFacts], what follows from the laws of [SetSig]. *)

From Stdlib Require Import List Bool Setoid.
From Stdlib Require Orders.
Import ListNotations.

(** ** Equality *)

(** A type with a boolean equality: what [ArcGraph.Make] needs of the
    vertices, and [UnionFind.Make] of the elements. *)
Module Type EqSig.
  (** The values: vertices, or elements. *)
  Parameter t     : Type.
  (** Whether two values are equal. *)
  Parameter equal : t -> t -> bool.

  Axiom equal_spec : forall x y, equal x y = true <-> x = y.
End EqSig.

(* Decidable equality from a boolean equality that is right. Extraction inlines
   it (see Extract.v), so OCaml gets the boolean equality itself. *)
Definition dec_of_eqb {A : Type} (eqb : A -> A -> bool)
  (spec : forall x y, eqb x y = true <-> x = y) (x y : A) : {x = y} + {x <> y} :=
  match eqb x y as b return eqb x y = b -> _ with
  | true  => fun H => left (proj1 (spec x y) H)
  | false => fun H => right (fun E => diff_false_true (eq_trans (eq_sym H) (proj2 (spec x y) E)))
  end eq_refl.

(** ** Order *)

(** A total order on the vertices, as a boolean [leb] (less or equal):
    what [UGraph.MakeOrd] needs to list each undirected edge once, from its
    smaller end. [leb] and its law [leb_total] are the standard library's
    [Orders.TotalLeBool']. [OrderLaws] adds that [leb] both ways means equal,
    which [leb_total] alone does not say.

    From OCaml's [compare], [leb u v] is [compare u v <= 0]: see
    [Ordgraph.Leb]. *)
Module Type OrderSig := Orders.LeBool'.

Module Type OrderLaws (Import O : Orders.LeBool').
  Axiom leb_antisym : forall x y, (x <=? y) = true -> (y <=? x) = true -> x = y.
End OrderLaws.

Module Type LawfulOrderSig := Orders.TotalLeBool' <+ OrderLaws.

(** ** Sets and maps *)

(** Finite sets of [elt]. *)
Module Type SetSig.
  (** The elements: the graph's vertices. *)
  Parameter elt : Type.
  (** A set. *)
  Parameter t   : Type.

  (** The set with no elements. *)
  Parameter empty      : t.
  (** [add x s]: [s] with [x]. *)
  Parameter add        : elt -> t -> t.
  (** [remove x s]: [s] without [x]. *)
  Parameter remove     : elt -> t -> t.
  (** [mem x s]: whether [x] is in [s]. *)
  Parameter mem        : elt -> t -> bool.
  (** The elements, each once. Their order is the order in which the graph
      lists successors and predecessors. *)
  Parameter elements   : t -> list elt.

  Axiom mem_empty      : forall x, mem x empty = false.
  Axiom mem_add        : forall x y s, mem x (add y s) = true <-> x = y \/ mem x s = true.
  Axiom mem_remove     : forall x y s, mem x (remove y s) = true <-> x <> y /\ mem x s = true.
  Axiom elements_spec  : forall x s, In x (elements s) <-> mem x s = true.
  Axiom elements_nodup : forall s, NoDup (elements s).
End SetSig.

(** Finite maps from [key], polymorphic in the value type. *)
Module Type MapSig.
  (** The keys: the graph's vertices, or the union-find's elements. *)
  Parameter key : Type.
  (** A map from [key] to the type it is given. *)
  Parameter t   : Type -> Type.

  (** The map with no bindings. *)
  Parameter empty       : forall {A : Type}, t A.
  (** [add k v m]: [m] with [k] bound to [v], replacing any binding of [k]. *)
  Parameter add         : forall {A : Type}, key -> A -> t A -> t A.
  (** [remove k m]: [m] without the binding of [k]. *)
  Parameter remove      : forall {A : Type}, key -> t A -> t A.
  (** [find_opt k m]: what [k] is bound to in [m]; [None] if nothing. *)
  Parameter find_opt    : forall {A : Type}, key -> t A -> option A.
  (** The bindings, one for each key. Their order is the order in which the
      graph lists vertices, or the union-find its elements. *)
  Parameter bindings    : forall {A : Type}, t A -> list (key * A).

  Axiom find_empty      : forall A k, find_opt k (@empty A) = None.
  Axiom find_add_eq     : forall A k (v : A) m, find_opt k (add k v m) = Some v.
  Axiom find_add_neq    : forall A k k' (v : A) m, k <> k' -> find_opt k (add k' v m) = find_opt k m.
  Axiom find_remove_eq  : forall A k (m : t A), find_opt k (remove k m) = None.
  Axiom find_remove_neq : forall A k k' (m : t A), k <> k' -> find_opt k (remove k' m) = find_opt k m.
  Axiom bindings_spec   : forall A k (v : A) m, In (k, v) (bindings m) <-> find_opt k m = Some v.
  Axiom bindings_nodup  : forall A (m : t A), NoDup (map fst (bindings m)).
End MapSig.

(** Persistent arrays: [set] and [push] give a new array, and leave the old
    one as it was. The indexes are [0] to [length a - 1]. [get] takes the
    value to give outside them, so that it needs no [option]. *)
Module Type PArraySig.
  (** An array of values of the type it is given. *)
  Parameter t : Type -> Type.

  (** The array of length 0. *)
  Parameter empty  : forall {A : Type}, t A.
  (** The number of values. *)
  Parameter length : forall {A : Type}, t A -> nat.
  (** [get a i d]: the value at [i]; [d] if [i] is not an index of [a]. *)
  Parameter get    : forall {A : Type}, t A -> nat -> A -> A.
  (** [set a i v]: [a] with [v] at [i]; [a] if [i] is not an index of it. *)
  Parameter set    : forall {A : Type}, t A -> nat -> A -> t A.
  (** [push a v]: [a] with [v] added at the end, at index [length a]. *)
  Parameter push   : forall {A : Type}, t A -> A -> t A.

  Axiom length_empty : forall A, length (@empty A) = 0.
  Axiom get_out      : forall A (a : t A) i d, length a <= i -> get a i d = d.
  Axiom get_default  : forall A (a : t A) i d d', i < length a -> get a i d = get a i d'.
  Axiom length_set   : forall A (a : t A) i v, length (set a i v) = length a.
  Axiom get_set_eq   : forall A (a : t A) i v d, i < length a -> get (set a i v) i d = v.
  Axiom get_set_neq  : forall A (a : t A) i j v d, i <> j -> get (set a i v) j d = get a j d.
  Axiom length_push  : forall A (a : t A) v, length (push a v) = S (length a).
  Axiom get_push_eq  : forall A (a : t A) v d, get (push a v) (length a) d = v.
  Axiom get_push_neq : forall A (a : t A) i v d, i <> length a -> get (push a v) i d = get a i d.
End PArraySig.

(* What follows from the laws of a set, for the proofs of the algorithms.

   Don't apply this inside a module that is extracted: extraction would leave an
   empty module behind. AdjGraph.Make proves the [mem_single] that it needs for
   that reason. *)
Module SetFacts (S : SetSig).
  (* [x] is in [{y}] iff [x = y]. *)
  Lemma mem_single x y : S.mem x (S.add y S.empty) = true <-> x = y.
  Proof. rewrite S.mem_add, S.mem_empty. split; [intros [E | E]; [exact E | discriminate] | auto]. Qed.

  (* [S.mem_add], with the equation the other way round. *)
  Lemma mem_add_iff x y s : S.mem x (S.add y s) = true <-> y = x \/ S.mem x s = true.
  Proof. rewrite S.mem_add. intuition congruence. Qed.

  (* Equality of elements, decided by the set: [x] is in [{y}] iff [x = y]. *)
  Definition eq_dec : forall x y : S.elt, {x = y} + {x <> y} :=
    dec_of_eqb (fun x y => S.mem x (S.add y S.empty)) mem_single.
End SetFacts.

(** ** Algebra

    An interface for the operations, and one for each set of laws, over the
    operations: [Module Type LawfulMonoidSig := MonoidSig <+ MonoidLaws] is
    the operations with their laws. An algorithm is a functor over the
    operations alone, and its proofs over the lawful interface. Algebra.v
    has what follows from the laws, and [msum], a sum over any monoid. *)

(** A monoid: a type with an associative [add] and its identity [zero]. For a
    sum of weights, or the result of an algorithm, built up one value at a
    time. *)
Module Type MonoidSig.
  (** The values. *)
  Parameter t    : Type.
  (** The identity of [add]: the sum of nothing. *)
  Parameter zero : t.
  (** [add x y]: [x] and [y] combined. *)
  Parameter add  : t -> t -> t.
End MonoidSig.

Module Type MonoidLaws (Import M : MonoidSig).
  Axiom add_assoc : forall x y z, add x (add y z) = add (add x y) z.
  Axiom add_0_l   : forall x, add zero x = x.
  Axiom add_0_r   : forall x, add x zero = x.
End MonoidLaws.

(** That the order does not matter: needed to sum over the edges of a vertex,
    whose order depends on the representation. *)
Module Type CommLaws (Import M : MonoidSig).
  Axiom add_comm : forall x y, add x y = add y x.
End CommLaws.

Module Type LawfulMonoidSig     := MonoidSig <+ MonoidLaws.
Module Type LawfulCommMonoidSig := MonoidSig <+ MonoidLaws <+ CommLaws.

(** A semiring: [add] and [mul], each with its identity. Path algorithms are
    semiring algorithms: [mul] the weights along a path, and [add] the paths.
    The semiring chooses what is computed:
<<
      add    mul    zero    one      the add of all paths from u to v
      min    +      inf     0        the length of a shortest path
      or     and    false   true     whether v can be reached from u
      +      *      0       1        the number of paths
      max    min    0       inf      the width of a widest path
>>
    Semirings.v has all four, and algo/path/PathAlgebra.v the algorithm that
    computes the [add] of all walks over any of them. *)
Module Type SemiringSig.
  Include MonoidSig.
  (** The identity of [mul]: the weight of the path with no edges. *)
  Parameter one : t.
  (** [mul x y]: [x], then [y]: the weight of a path, from those of its
      parts. *)
  Parameter mul : t -> t -> t.
End SemiringSig.

(** [add] is a commutative monoid ([MonoidLaws], [CommLaws]), [mul] a monoid
    that distributes over [add], and [zero] absorbs [mul]: there is no path
    through no path. *)
Module Type SemiringLaws (Import S : SemiringSig).
  Axiom mul_assoc       : forall x y z, mul x (mul y z) = mul (mul x y) z.
  Axiom mul_1_l         : forall x, mul one x = x.
  Axiom mul_1_r         : forall x, mul x one = x.
  Axiom mul_add_distr_l : forall x y z, mul x (add y z) = add (mul x y) (mul x z).
  Axiom mul_add_distr_r : forall x y z, mul (add x y) z = add (mul x z) (mul y z).
  Axiom mul_0_l         : forall x, mul zero x = zero.
  Axiom mul_0_r         : forall x, mul x zero = zero.
End SemiringLaws.

Module Type LawfulSemiringSig := SemiringSig <+ MonoidLaws <+ CommLaws <+ SemiringLaws.

(** Going round a cycle adds nothing: [add one x = one], so a walk [a * e]
    absorbs the walk [a * c * e] that goes round [c] on the way. Then the
    [add] over all the walks, infinitely many with a cycle, is the [add] over
    those that repeat no vertex, and a path algorithm can stop
    (algo/path/PathAlgebra.v, [closure]). [or] and [and] have it, and [min]
    and [+] over weights at least [zero], and [max] and [min]; [+] and [*],
    which count the walks, do not. With it, [add] is idempotent:
    [add x x = x]. *)
Module Type AbsorbLaws (Import S : SemiringSig).
  Axiom add_1_l : forall x, add one x = one.
End AbsorbLaws.

Module Type LawfulAbsorbSemiringSig :=
  SemiringSig <+ MonoidLaws <+ CommLaws <+ SemiringLaws <+ AbsorbLaws.

(** ** Numbers *)

(** Numbers that can be added and subtracted: what the Laplacian needs of the
    weights. A monoid, with [one] and [sub]. *)
Module Type NumSig.
  Include MonoidSig.
  (** [1]. *)
  Parameter one  : t.
  (** [sub x y]: [x - y]. *)
  Parameter sub  : t -> t -> t.
End NumSig.

(** That [sub] undoes [add]: with [MonoidLaws] and [CommLaws], a commutative
    group, in which [sub zero x] is [-x]. *)
Module Type GroupLaws (Import N : NumSig).
  Axiom add_neg : forall x, add x (sub zero x) = zero.
  Axiom sub_def : forall x y, sub x y = add x (sub zero y).
End GroupLaws.

(** [NumSig] with the laws of a commutative group, which the proofs need.
    OCaml's [Int] keeps them: its sums wrap around on overflow, which keeps
    every law, so its results are right modulo [2^63]. [Float] does not, as it
    rounds: for it, the proofs are about what is computed, not about the
    result. *)
Module Type LawfulNumSig := NumSig <+ MonoidLaws <+ CommLaws <+ GroupLaws.

(** ** Weights *)

(** Weights that can be added and compared: what a minimum spanning tree needs
    of the weights of the edges (algo/span). A monoid, for the cost of a tree,
    the sum of its weights, with [leb] (less or equal), to pick the lightest
    edges. From OCaml's [compare], [leb x y] is [compare x y <= 0]. *)
Module Type WeightSig.
  Include MonoidSig.
  (** [leb x y]: whether [x] is less than or equal to [y]. *)
  Parameter leb : t -> t -> bool.
End WeightSig.

(** [leb] is a total order, and adding the same weight to both sides keeps
    it. *)
Module Type WeightLaws (Import W : WeightSig).
  Axiom leb_total   : forall x y, leb x y = true \/ leb y x = true.
  Axiom leb_trans   : forall x y z, leb x y = true -> leb y z = true -> leb x z = true.
  Axiom leb_antisym : forall x y, leb x y = true -> leb y x = true -> x = y.
  Axiom add_leb_mono : forall x y z, leb x y = true -> leb (add x z) (add y z) = true.
End WeightLaws.

(** [WeightSig] with the laws of a commutative monoid and of the order. OCaml's
    [Int] keeps them as long as no sum overflows: past [max_int], a sum wraps
    around, and is no longer more than its parts. *)
Module Type LawfulWeightSig := WeightSig <+ MonoidLaws <+ CommLaws <+ WeightLaws.
