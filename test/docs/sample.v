(** * A title

    A paragraph, with {braces}, an @at sign and [code {as it is} @here].

    <<
      verbatim { text }
    >> *)

From Stdlib Require Import List.

Definition twice := 1.

(* A plain comment is not copied. *)
Definition plain := 0.

(** ** A heading is not copied *)
Definition headed := 0.

(** Followed by a blank line: not copied. *)

Definition floating := 0.

(** A nested (* comment *) and a "string *) with a. full stop". *)
Definition nested := "(* not a comment. ".

(** A type: its name starts with a capital in Rocq.

      Indented further,
    and code over [two {
    lines}]. *)
#[export] Instance Shape {A : Type} : Foo A := {
  foo := 0
}.

(** The top-level [add]. *)
Definition add := 0.

Section S.
  (** In a section, which OCaml does not see. *)
  Fixpoint in_section (n : nat) := n.
End S.

(** A module type. *)
Module Type Sig.
  (** Its type. *)
  Parameter t : Type.
End Sig.

(** An alias: it opens no scope. *)
Module Alias := Foo.

(** A functor. *)
Module Make (K : Sig with Definition t := nat).
  (** The [add] of [Make]. *)
  Definition add := 0.

  (** The record. *)
  Record rec_ (A : Type) := mk {
    trailing : A;   (** After its field. *)
    (** Before its field. *)
    before : list A;
    bare : A
  }.

  Module Inner.
    (** The [add] of [Make.Inner]. *)
    #[local] Program Definition add := 0.
  End Inner.

  (** After an inner module. *)
  Lemma last : True.
  Proof. exact I. Qed.
End Make.
