(** * The interfaces that the models and algorithms are functors over

    - [EqSig]: a type with a boolean equality. [ArcGraph.Make] takes one, and
      [ListImpl]'s lists are built on one.
    - [SetSig] and [MapSig]: finite sets and maps. [AdjGraph.Make] takes one of
      each, and the algorithms take a set to mark the vertices they have seen.

    They are named after OCaml's [Set.S] and [Map.S], and are subsets of
    them, so OCaml's [String], [Int], [Set.Make (String)] and
    [Map.Make (String)] are implementations of them as they are.

    Each extracted OCaml file has its own copy of the ones that it uses.
    OCaml compares module types by their contents, so the copies are
    interchangeable: one [Set.Make (String)] fits all of them.

    Also here, for the proofs: [dec_of_eqb], decidable equality from a boolean
    one, and [SetFacts], what follows from the laws of [SetSig]. *)

From Stdlib Require Import List Bool Setoid.
Import ListNotations.

(** ** Equality *)

(** A type with a boolean equality: what [ArcGraph.Make] needs of the
    vertices. *)
Module Type EqSig.
  (** The vertices. *)
  Parameter t     : Type.
  (** Whether two vertices are equal. *)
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
  (** The keys: the graph's vertices. *)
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
      graph lists vertices. *)
  Parameter bindings    : forall {A : Type}, t A -> list (key * A).

  Axiom find_empty      : forall A k, find_opt k (@empty A) = None.
  Axiom find_add_eq     : forall A k (v : A) m, find_opt k (add k v m) = Some v.
  Axiom find_add_neq    : forall A k k' (v : A) m, k <> k' -> find_opt k (add k' v m) = find_opt k m.
  Axiom find_remove_eq  : forall A k (m : t A), find_opt k (remove k m) = None.
  Axiom find_remove_neq : forall A k k' (m : t A), k <> k' -> find_opt k (remove k' m) = find_opt k m.
  Axiom bindings_spec   : forall A k (v : A) m, In (k, v) (bindings m) <-> find_opt k m = Some v.
  Axiom bindings_nodup  : forall A (m : t A), NoDup (map fst (bindings m)).
End MapSig.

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
