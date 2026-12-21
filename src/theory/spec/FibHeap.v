(** * Fibonacci heaps: the specification

    A heap is specified against its model, the bag of its elements
    (model/FibHeap.v): [elements h] lists them, in no particular order, and
    each operation does to that bag what the operation of the model does.
    - [ElemSig]: the elements, with their priority order [leb] and their
      equality [equal]. [ElemLaws]: [leb] is total and transitive, and
      [equal] is equality.
    - [FibHeapOf E]: the operations of a heap of elements [E].
    - [FibHeapLaws]: the laws, for the heaps that keep the invariant [inv],
      which every heap built by the operations keeps. [elements] of the result
      of each operation is a permutation of what the model gives:
<<
        h  ---- insert x ---->  insert x h
        |                           |
        | elements                  | elements
        v                           v
        b  -- pq_insert x -->  x :: b, up to order
>>
      [find_min] gives a least element, and [to_sorted] all of them, sorted.
    - [PQueueOf] and [PQueueLaws]: the part of a heap that an algorithm
      needs to take its elements out least first, such as the spanning trees
      (algo/span): [insert] and [delete_min]. They are some of the
      operations and laws above, as they are, so every lawful heap has them.

    support/FibHeap.v has a Fibonacci heap that keeps these laws. *)

From Stdlib Require Import List Permutation Sorted.
Import ListNotations.
From Fungi.model Require Export FibHeap.

(** ** Elements *)

(** The elements of a heap. From OCaml, for integers, least first:
    [struct type t = int let leb = (<=) let equal = Int.equal end]; and
    greatest first, with [leb] flipped:
    [struct type t = int let leb x y = y <= x let equal = Int.equal end]. *)
Module Type ElemSig.
  (** The elements. *)
  Parameter t     : Type.
  (** The priority order: [leb x y] when [x] may come out before [y]. *)
  Parameter leb   : t -> t -> bool.
  (** The equality of elements, by which [decrease] finds the one to
      change. It need not agree with [leb]: two elements may have the same
      priority. *)
  Parameter equal : t -> t -> bool.
End ElemSig.

Module Type ElemLaws (Import E : ElemSig).
  Axiom leb_total  : forall x y, leb x y = true \/ leb y x = true.
  Axiom leb_trans  : forall x y z, leb x y = true -> leb y z = true -> leb x z = true.
  Axiom equal_spec : forall x y, equal x y = true <-> x = y.
End ElemLaws.

Module Type LawfulElemSig := ElemSig <+ ElemLaws.

(** ** Heaps *)

(** The operations of a heap of elements [E]. *)
Module Type FibHeapOf (E : ElemSig).
  (** A heap. *)
  Parameter t : Type.

  (** The heap with no elements. *)
  Parameter empty      : t.
  (** Whether a heap has no elements. *)
  Parameter is_empty   : t -> bool.
  (** The number of elements, each as many times as it is in the heap. *)
  Parameter size       : t -> nat.
  (** [insert x h]: [h] with [x]. *)
  Parameter insert     : E.t -> t -> t.
  (** [merge h1 h2]: the elements of both. *)
  Parameter merge      : t -> t -> t.
  (** [find_min h]: a least element; [None] if [h] is empty. *)
  Parameter find_min   : t -> option E.t.
  (** [delete_min h]: a least element and the heap without it; [None] if [h]
      is empty. *)
  Parameter delete_min : t -> option (E.t * t).
  (** [decrease x y h]: [h] with [x] replaced by [y], of the same or a higher
      priority; [None] if [h] has no [x], or if [y] does not come before or
      with [x]. *)
  Parameter decrease   : E.t -> E.t -> t -> option t.
  (** [of_list l]: the heap of the elements of [l]. *)
  Parameter of_list    : list E.t -> t.
  (** [to_sorted h]: the elements of [h], least first. *)
  Parameter to_sorted  : t -> list E.t.
  (** The elements, in no particular order: the model of the heap. *)
  Parameter elements   : t -> list E.t.
  (** Whether a heap keeps the invariant [inv] of the laws, decided: every
      heap that the operations make does. For tests. *)
  Parameter invb       : t -> bool.
End FibHeapOf.

Module Type FibHeapLaws (Import E : LawfulElemSig) (Import H : FibHeapOf E).
  (** What every heap made by the operations keeps. *)
  Parameter inv : t -> Prop.

  Axiom inv_empty      : inv empty.
  Axiom inv_insert     : forall x h, inv h -> inv (insert x h).
  Axiom inv_merge      : forall h1 h2, inv h1 -> inv h2 -> inv (merge h1 h2).
  Axiom inv_delete_min : forall h m h', inv h -> delete_min h = Some (m, h') -> inv h'.
  Axiom inv_decrease   : forall x y h h', inv h -> decrease x y h = Some h' -> inv h'.
  Axiom inv_of_list    : forall l, inv (of_list l).
  (** [invb] decides [inv]. *)
  Axiom invb_spec      : forall h, invb h = true <-> inv h.

  (** Each operation does what the model does, up to order. *)
  Axiom elements_empty  : elements empty = pq_empty.
  Axiom elements_insert : forall x h, Permutation (elements (insert x h)) (pq_insert x (elements h)).
  Axiom elements_merge  : forall h1 h2,
    Permutation (elements (merge h1 h2)) (pq_merge (elements h1) (elements h2)).
  Axiom elements_of_list : forall l, Permutation (elements (of_list l)) l.

  Axiom is_empty_spec : forall h, is_empty h = true <-> elements h = [].
  Axiom size_spec     : forall h, size h = length (elements h).

  Axiom find_min_none : forall h, find_min h = None <-> elements h = [].
  Axiom find_min_some : forall h m, inv h -> find_min h = Some m -> is_min leb m (elements h).

  Axiom delete_min_none : forall h, delete_min h = None <-> elements h = [].
  Axiom delete_min_some : forall h m h', delete_min h = Some (m, h') ->
    find_min h = Some m /\ Permutation (elements h') (pq_delete_min equal m (elements h)).

  Axiom decrease_none : forall x y h,
    decrease x y h = None <-> ~ In x (elements h) \/ leb y x = false.
  Axiom decrease_some : forall x y h h', decrease x y h = Some h' ->
    Permutation (elements h') (pq_decrease equal x y (elements h)).

  Axiom to_sorted_spec : forall h, inv h ->
    Sorted (pq_le leb) (to_sorted h) /\ Permutation (to_sorted h) (elements h).
End FibHeapLaws.

Module Type LawfulFibHeapOf (E : LawfulElemSig) := FibHeapOf E <+ FibHeapLaws E.

(** ** What an algorithm needs of a heap *)

(** A priority queue: the operations of a heap of elements [E] that an
    algorithm needs to take them out least first. They are those of
    [FibHeapOf], so [FibHeap.Make] has them, and any heap of your own with
    them will do. *)
Module Type PQueueOf (E : ElemSig).
  (** A heap. *)
  Parameter t : Type.

  (** The heap with no elements. *)
  Parameter empty      : t.
  (** [insert x h]: [h] with [x]. *)
  Parameter insert     : E.t -> t -> t.
  (** [find_min h]: a least element; [None] if [h] is empty. *)
  Parameter find_min   : t -> option E.t.
  (** [delete_min h]: a least element and the heap without it; [None] if [h]
      is empty. *)
  Parameter delete_min : t -> option (E.t * t).
  (** The elements, in no particular order: the model of the heap. *)
  Parameter elements   : t -> list E.t.
End PQueueOf.

(** The laws of [FibHeapLaws] about these operations, as they are there. *)
Module Type PQueueLaws (Import E : LawfulElemSig) (Import H : PQueueOf E).
  (** What every heap made by the operations keeps. *)
  Parameter inv : t -> Prop.

  Axiom inv_empty      : inv empty.
  Axiom inv_insert     : forall x h, inv h -> inv (insert x h).
  Axiom inv_delete_min : forall h m h', inv h -> delete_min h = Some (m, h') -> inv h'.

  Axiom elements_empty  : elements empty = pq_empty.
  Axiom elements_insert : forall x h, Permutation (elements (insert x h)) (pq_insert x (elements h)).

  Axiom find_min_some : forall h m, inv h -> find_min h = Some m -> is_min leb m (elements h).

  Axiom delete_min_none : forall h, delete_min h = None <-> elements h = [].
  Axiom delete_min_some : forall h m h', delete_min h = Some (m, h') ->
    find_min h = Some m /\ Permutation (elements h') (pq_delete_min equal m (elements h)).
End PQueueLaws.

(** A priority queue with its laws. [FibHeap.Laws E] is one, and from OCaml,
    [Fibheap.Make (E)]. *)
Module Type LawfulPQueueOf (E : LawfulElemSig) := PQueueOf E <+ PQueueLaws E.

(** What follows from the laws of a priority queue, for the proofs of the
    algorithms. *)
Module PQueueFacts (Import E : LawfulElemSig) (Import H : LawfulPQueueOf E).
  (** [delete_min] takes out a least element, and leaves the others. *)
  Lemma pop h m h' : inv h -> delete_min h = Some (m, h') ->
    is_min leb m (elements h) /\ Permutation (elements h) (m :: elements h') /\ inv h'.
  Proof.
    intros Hi Hd. destruct (delete_min_some h m h' Hd) as [Hf Hp].
    assert (Hm : is_min leb m (elements h)) by exact (find_min_some h m Hi Hf).
    split; [exact Hm |]. split; [| exact (inv_delete_min h m h' Hi Hd)].
    rewrite Hp. apply (remove_one_perm equal equal_spec), Hm.
  Qed.

  (** Inserting the elements of [l] one after the other adds them. *)
  Lemma insert_all l h : inv h ->
    inv (fold_left (fun h x => insert x h) l h) /\
    Permutation (elements (fold_left (fun h x => insert x h) l h)) (l ++ elements h).
  Proof.
    revert h. induction l as [| x l IH]; intros h Hi; [split; [exact Hi | reflexivity] |].
    cbn. destruct (IH (insert x h) (inv_insert x h Hi)) as [Hi' Hp].
    split; [exact Hi' |]. rewrite Hp, elements_insert. unfold pq_insert.
    apply Permutation_sym, Permutation_middle.
  Qed.
End PQueueFacts.
