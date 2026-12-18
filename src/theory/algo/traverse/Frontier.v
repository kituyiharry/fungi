(** * Frontiers: where a traversal keeps what it is still to visit

    A traversal of a graph keeps the vertices it has seen an edge to but not
    visited yet. It puts them in a frontier, and takes them out one at a time.
    Which one comes out next is all that makes the order of the visits:

    - [Fifo], the oldest first, is a queue: breadth-first search.
    - [Lifo], the newest first, is a stack: depth-first search.

    Any other order will do too, such as a priority. The traversal in
    Traversal.v is written over [FrontierSig], so it can be given any of them.

    - [FrontierSig] has the operations. It is what is extracted, and OCaml's
      [Queue] and [Stack] can have them.
    - [LawfulFrontierSig] adds the laws: what goes in comes out once, and
      nothing else does. That is all that the proofs of the traversal need, so
      they hold for every frontier, whatever its order.
    - [Fifo] and [Lifo] are frontiers made of lists. [FifoLaws] and [LifoLaws]
      prove their laws, and the order in which they give their items back.

    A mutable frontier can return the frontier it was given, changed. That is
    right as long as each frontier is used once: after [push x f], or [pop f]
    that gives an item, only what they returned is used, and [f] never again.
    The traversal does this. *)

From Stdlib Require Import List Permutation.
Import ListNotations.

(** ** The operations *)

Module Type FrontierSig.
  (** A frontier of items of type [A]. *)
  Parameter t : Type -> Type.
  (** [empty ()]: a new frontier, with no items. It takes [()] so that a mutable
      frontier is made anew each time. *)
  Parameter empty : forall {A : Type}, unit -> t A.
  (** [push x f]: [f], with [x] in it too. *)
  Parameter push : forall {A : Type}, A -> t A -> t A.
  (** [pop f]: an item of [f], and [f] without it; [None] if [f] has no items,
      and then [f] is left as it is. *)
  Parameter pop : forall {A : Type}, t A -> option (A * t A).
End FrontierSig.

(** ** The laws *)

Module Type LawfulFrontierSig.
  Include FrontierSig.

  (** The items of a frontier, in some order. *)
  Parameter contents : forall {A : Type}, t A -> list A.

  Axiom contents_empty : forall {A : Type}, contents (@empty A tt) = [].
  Axiom contents_push : forall {A : Type} (x : A) (f : t A),
    Permutation (contents (push x f)) (x :: contents f).
  Axiom pop_none : forall {A : Type} (f : t A), pop f = None -> contents f = [].
  Axiom pop_some : forall {A : Type} (f : t A) x f',
    pop f = Some (x, f') -> Permutation (contents f) (x :: contents f').
End LawfulFrontierSig.

(** ** A stack *)

(** A list, newest item first. *)
Module Lifo <: FrontierSig.
  (** The items, newest first. *)
  Definition t (A : Type) : Type := list A.

  (** A stack with no items. *)
  Definition empty {A : Type} (_ : unit) : t A := [].

  (** [push x f]: [x] on top of [f]. *)
  Definition push {A : Type} (x : A) (f : t A) : t A := x :: f.

  (** [pop f]: the newest item, and the rest. *)
  Definition pop {A : Type} (f : t A) : option (A * t A) :=
    match f with
    | []     => None
    | x :: f => Some (x, f)
    end.
End Lifo.

Module LifoLaws <: LawfulFrontierSig.
  Include Lifo.

  Definition contents {A : Type} (f : t A) : list A := f.

  Lemma contents_empty {A : Type} : contents (@empty A tt) = [].
  Proof. reflexivity. Qed.

  (** The item pushed comes out first. *)
  Lemma push_first {A : Type} (x : A) (f : t A) : contents (push x f) = x :: contents f.
  Proof. reflexivity. Qed.

  Lemma contents_push {A : Type} (x : A) (f : t A) :
    Permutation (contents (push x f)) (x :: contents f).
  Proof. reflexivity. Qed.

  Lemma pop_none {A : Type} (f : t A) : pop f = None -> contents f = [].
  Proof. destruct f; [reflexivity | discriminate]. Qed.

  (** What comes out is the first item. *)
  Lemma pop_first {A : Type} (f : t A) x f' :
    pop f = Some (x, f') -> contents f = x :: contents f'.
  Proof. destruct f; cbn; [discriminate |]. intro E. injection E as -> ->. reflexivity. Qed.

  Lemma pop_some {A : Type} (f : t A) x f' :
    pop f = Some (x, f') -> Permutation (contents f) (x :: contents f').
  Proof. intro E. rewrite (pop_first f x f' E). reflexivity. Qed.
End LifoLaws.

(** ** A queue *)

(** Two lists: the front, oldest item first, and the back, newest first. An
    item is pushed onto the back, and popped from the front. When the front is
    empty, the back is turned around to make a new one. Each item is moved
    once, so each operation takes constant time, on average over many. *)
Module Fifo <: FrontierSig.
  (** The front, oldest first, and the back, newest first. *)
  Definition t (A : Type) : Type := (list A * list A)%type.

  (** A queue with no items. *)
  Definition empty {A : Type} (_ : unit) : t A := ([], []).

  (** [push x f]: [f], with [x] at the back. *)
  Definition push {A : Type} (x : A) (f : t A) : t A := (fst f, x :: snd f).

  (** [pop f]: the oldest item, and the rest. *)
  Definition pop {A : Type} (f : t A) : option (A * t A) :=
    match f with
    | (x :: front, back) => Some (x, (front, back))
    | ([], back) =>
      match rev back with
      | []         => None
      | x :: front => Some (x, (front, []))
      end
    end.
End Fifo.

Module FifoLaws <: LawfulFrontierSig.
  Include Fifo.

  (** The items, oldest first. *)
  Definition contents {A : Type} (f : t A) : list A := fst f ++ rev (snd f).

  Lemma contents_empty {A : Type} : contents (@empty A tt) = [].
  Proof. reflexivity. Qed.

  (** The item pushed comes out last. *)
  Lemma push_last {A : Type} (x : A) (f : t A) : contents (push x f) = contents f ++ [x].
  Proof. destruct f as [front back]. unfold contents. cbn. now rewrite app_assoc. Qed.

  Lemma contents_push {A : Type} (x : A) (f : t A) :
    Permutation (contents (push x f)) (x :: contents f).
  Proof. rewrite push_last. apply Permutation_sym, Permutation_cons_append. Qed.

  Lemma pop_none {A : Type} (f : t A) : pop f = None -> contents f = [].
  Proof.
    destruct f as [[| x front] back]; cbn; [| discriminate].
    unfold contents. cbn. destruct (rev back); [reflexivity | discriminate].
  Qed.

  (** What comes out is the first item. *)
  Lemma pop_first {A : Type} (f : t A) x f' :
    pop f = Some (x, f') -> contents f = x :: contents f'.
  Proof.
    destruct f as [[| y front] back]; cbn.
    - unfold contents. cbn. destruct (rev back) as [| y front]; [discriminate |].
      intro E. injection E as -> <-. cbn. now rewrite app_nil_r.
    - intro E. injection E as -> <-. reflexivity.
  Qed.

  Lemma pop_some {A : Type} (f : t A) x f' :
    pop f = Some (x, f') -> Permutation (contents f) (x :: contents f').
  Proof. intro E. rewrite (pop_first f x f' E). reflexivity. Qed.
End FifoLaws.
