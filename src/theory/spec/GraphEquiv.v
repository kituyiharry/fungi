From Stdlib Require Import List.
Import ListNotations.
From Fungi.spec Require Export Graph GraphWeight.

(** ** Equivalence across representations *)

(*
    - [gequiv]: two graphs, possibly of different representations, with the
      same vertices and edges.  State results up to [gequiv] (or [In] /
      [Permutation]), never as equality of the lists a view returns: their
      order belongs to the representation. 
*)
Section Equiv.
  Context {V : Type}.

  (** [g1] and [g2] have the same vertices and the same edges. *)
  Definition gequiv {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
             (g1 : G1) (g2 : G2) : Prop :=
    (forall v, vertex g1 v   <-> vertex g2 v) 
    /\
    (forall u v, edge g1 u v <-> edge g2 u v).

  Lemma gequiv_refl {G : Type} `{GraphOps V G} (g : G) : gequiv g g.
  Proof. split; intros; reflexivity. Qed.

  Lemma gequiv_sym {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
        (g1 : G1) (g2 : G2) : gequiv g1 g2 -> gequiv g2 g1.
  Proof. intros [Hv He]. split; intros; symmetry; auto. Qed.

  Lemma gequiv_trans {G1 G2 G3 : Type}
        `{GraphOps V G1} `{GraphOps V G2} `{GraphOps V G3}
        (g1 : G1) (g2 : G2) (g3 : G3) :
    gequiv g1 g2 -> gequiv g2 g3 -> gequiv g1 g3.
  Proof.
    intros [Hv1 He1] [Hv2 He2]. split; intros.
    - rewrite Hv1. apply Hv2.
    - rewrite He1. apply He2.
  Qed.

  (** Equivalent graphs list the same edges, in possibly different orders. *)
  Lemma gequiv_edges {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
        (g1 : G1) (g2 : G2) :
    gequiv g1 g2 -> forall u v, In (u, v) (edges g1) <-> In (u, v) (edges g2).
  Proof.
    intros [_ He] u v. rewrite !in_edges. apply He.
  Qed.

  (** [gequiv], and every edge has the same weight (or none) in both.
      Weights off the edges are not compared: [WeightedLaws] rules them out
      of well-formed graphs. *)
  Definition wequiv {W G1 G2 : Type}
             `{GraphOps V G1} `{Weighted V W G1} `{GraphOps V G2} `{Weighted V W G2}
             (g1 : G1) (g2 : G2) : Prop :=
    gequiv g1 g2 /\ (forall u v, edge g1 u v -> weight g1 u v = weight g2 u v).

  Lemma wequiv_refl {W G : Type} `{GraphOps V G} `{Weighted V W G} (g : G) :
    wequiv g g.
  Proof. split; [apply gequiv_refl | reflexivity]. Qed.

  Lemma wequiv_sym {W G1 G2 : Type}
        `{GraphOps V G1} `{Weighted V W G1} `{GraphOps V G2} `{Weighted V W G2}
        (g1 : G1) (g2 : G2) : wequiv g1 g2 -> wequiv g2 g1.
  Proof.
    intros [Hg Hw]. split; [apply gequiv_sym, Hg |].
    intros u v He. symmetry. apply Hw, (proj2 Hg), He.
  Qed.

  Lemma wequiv_trans {W G1 G2 G3 : Type}
        `{GraphOps V G1} `{Weighted V W G1} `{GraphOps V G2} `{Weighted V W G2}
        `{GraphOps V G3} `{Weighted V W G3}
        (g1 : G1) (g2 : G2) (g3 : G3) :
    wequiv g1 g2 -> wequiv g2 g3 -> wequiv g1 g3.
  Proof.
    intros [Hg1 Hw1] [Hg2 Hw2]. split; [apply (gequiv_trans g1 g2 g3 Hg1 Hg2) |].
    intros u v He. rewrite (Hw1 u v He). apply Hw2, (proj2 Hg1), He.
  Qed.
End Equiv.
