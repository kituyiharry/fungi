From Stdlib Require Import List Setoid.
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

(** ** Construction preserves equivalence

    The laws of [GraphConsLaws] fix the vertices and edges of every graph
    built with [gc_empty], [gc_vertex] and [gc_edge]. So any two lawful
    representations that run the same script build equivalent graphs: a
    property of a script proved for one representation holds, up to
    [gequiv], for every other. *)
Section ConsEquiv.
  Context {V G1 G2 : Type}
          `{L1 : GraphConsLaws V G1} `{L2 : GraphConsLaws V G2}.

  Lemma gequiv_gc_empty : gequiv (gc_empty : G1) (gc_empty : G2).
  Proof.
    split.
    - intro v. split; intro Hv; exfalso; exact (vertex_gc_empty _ Hv).
    - intros u v. split; intros [Hu _]; exfalso; exact (vertex_gc_empty _ Hu).
  Qed.

  Lemma gequiv_gc_vertex (g1 : G1) (g2 : G2) v :
    wf g1 -> wf g2 -> gequiv g1 g2 -> gequiv (gc_vertex v g1) (gc_vertex v g2).
  Proof.
    intros W1 W2 [Hv He]. split.
    - intro x. rewrite (vertex_gc_vertex g1 v x W1), (vertex_gc_vertex g2 v x W2), Hv.
      reflexivity.
    - intros x y. rewrite (edge_gc_vertex g1 v x y W1), (edge_gc_vertex g2 v x y W2). apply He.
  Qed.

  Lemma gequiv_gc_edge (g1 : G1) (g2 : G2) u v :
    wf g1 -> wf g2 -> gequiv g1 g2 -> gequiv (gc_edge u v g1) (gc_edge u v g2).
  Proof.
    intros W1 W2 [Hv He]. split.
    - intro x. rewrite (vertex_gc_edge g1 u v x W1), (vertex_gc_edge g2 u v x W2). apply Hv.
    - intros x y. rewrite (edge_gc_edge g1 u v x y W1), (edge_gc_edge g2 u v x y W2),
                          He, (Hv u), (Hv v).
      reflexivity.
  Qed.

  Lemma gequiv_gc_steps ops (g1 : G1) (g2 : G2) :
    wf g1 -> wf g2 -> gequiv g1 g2 ->
    gequiv (fold_left gc_step ops g1) (fold_left gc_step ops g2).
  Proof.
    revert g1 g2. induction ops as [| o ops IH]; intros g1 g2 W1 W2 E; cbn; [exact E |].
    apply IH; try (apply wf_gc_step; assumption).
    destruct o; cbn; [apply gequiv_gc_vertex | apply gequiv_gc_edge]; assumption.
  Qed.

  (** The same script builds equivalent graphs in any two representations. *)
  Theorem gequiv_gc_run ops : gequiv (gc_run ops : G1) (gc_run ops : G2).
  Proof. apply gequiv_gc_steps; [apply wf_gc_empty | apply wf_gc_empty | apply gequiv_gc_empty]. Qed.
End ConsEquiv.

(** ** Removal preserves equivalence *)
Section RemoveEquiv.
  Context {V G1 G2 : Type}
          `{L1 : GraphRemoveLaws V G1} `{L2 : GraphRemoveLaws V G2}.

  Lemma gequiv_gr_vertex (g1 : G1) (g2 : G2) v :
    wf g1 -> wf g2 -> gequiv g1 g2 -> gequiv (gr_vertex v g1) (gr_vertex v g2).
  Proof.
    intros W1 W2 [Hv He]. split.
    - intro x. rewrite (vertex_gr_vertex g1 v x W1), (vertex_gr_vertex g2 v x W2), Hv.
      reflexivity.
    - intros x y. rewrite (edge_gr_vertex g1 v x y W1), (edge_gr_vertex g2 v x y W2), He.
      reflexivity.
  Qed.
End RemoveEquiv.

Section RemoveEdgeEquiv.
  Context {V G1 G2 : Type}
          `{L1 : GraphRemoveEdgeLaws V G1} `{L2 : GraphRemoveEdgeLaws V G2}.

  Lemma gequiv_gr_edge (g1 : G1) (g2 : G2) u v :
    wf g1 -> wf g2 -> gequiv g1 g2 -> gequiv (gr_edge u v g1) (gr_edge u v g2).
  Proof.
    intros W1 W2 [Hv He]. split.
    - intro x. rewrite (vertex_gr_edge g1 u v x W1), (vertex_gr_edge g2 u v x W2). apply Hv.
    - intros x y. rewrite (edge_gr_edge g1 u v x y W1), (edge_gr_edge g2 u v x y W2), He.
      reflexivity.
  Qed.

  (** Removing a missing edge changes nothing. *)
  Lemma gequiv_gr_edge_missing (g : G1) u v :
    wf g -> ~ edge g u v -> gequiv (gr_edge u v g) g.
  Proof.
    intros Hwf Hn. split.
    - intro x. apply vertex_gr_edge, Hwf.
    - intros x y. rewrite (edge_gr_edge g u v x y Hwf).
      split; [intros [He _]; exact He |].
      intro He. split; [exact He | intros [-> ->]; contradiction].
  Qed.
End RemoveEdgeEquiv.
