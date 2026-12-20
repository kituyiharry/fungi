From Stdlib Require Import List Setoid Permutation.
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

  (** Equivalent graphs give a vertex the same successors, in possibly
      different orders. No laws are needed: see [wequiv_succs] for the
      permutation, in well-formed graphs. *)
  Lemma gequiv_succs_in {G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
        (g1 : G1) (g2 : G2) u v :
    gequiv g1 g2 -> vertex g1 u -> In v (succs g1 u) <-> In v (succs g2 u).
  Proof.
    intros [Hv He] Hu. split; intro Hin.
    - exact (proj2 (proj1 (He u v) (conj Hu Hin))).
    - exact (proj2 (proj2 (He u v) (conj (proj1 (Hv u) Hu) Hin))).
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

(** ** Every operation preserves equivalence with weights

    The [wequiv] versions of the lemmas above. They compare weights at given
    vertices, so they need [DecEq]. *)
Section WeightedEquiv.
  Context {V W G1 G2 : Type}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}.
  Implicit Types (u v x y : V) (w : W).

  (** In well-formed graphs, [wequiv] gives equal weights everywhere, not
      only on the edges: off them, both have none. *)
  Lemma wequiv_weight (g1 : G1) (g2 : G2) u v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> weight g1 u v = weight g2 u v.
  Proof.
    intros W1 W2 [[_ He] Hw].
    destruct (weight g1 u v) as [w|] eqn:E1.
    - rewrite <- E1. apply Hw, (weight_edge _ _ _ _ W1 E1).
    - destruct (weight g2 u v) as [w|] eqn:E2; [| reflexivity].
      pose proof (Hw u v (proj2 (He u v) (weight_edge _ _ _ _ W2 E2))). congruence.
  Qed.

  (** *** Reading *)

  (** Equivalent graphs list the same things, in possibly different orders. *)
  Lemma wequiv_vertices (g1 : G1) (g2 : G2) :
    wf g1 -> wf g2 -> wequiv g1 g2 -> Permutation (vertices g1) (vertices g2).
  Proof.
    intros W1 W2 [[Hv _] _].
    apply NoDup_Permutation; [apply vertices_nodup, W1 | apply vertices_nodup, W2 | exact Hv].
  Qed.

  Lemma wequiv_succs (g1 : G1) (g2 : G2) u :
    wf g1 -> wf g2 -> wequiv g1 g2 -> vertex g1 u -> Permutation (succs g1 u) (succs g2 u).
  Proof.
    intros W1 W2 [Hg _] Hu. pose proof (proj1 (proj1 Hg u) Hu) as Hu2.
    apply NoDup_Permutation; [apply succs_nodup; assumption | apply succs_nodup; assumption |].
    intro x. exact (gequiv_succs_in g1 g2 u x Hg Hu).
  Qed.

  Lemma wequiv_preds `{!PredOps V G1} `{!PredLaws V G1} `{!PredOps V G2} `{!PredLaws V G2}
        (g1 : G1) (g2 : G2) v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> vertex g1 v -> Permutation (preds g1 v) (preds g2 v).
  Proof.
    intros W1 W2 [[Hv He] _] Hx. pose proof (proj1 (Hv v) Hx) as Hx2.
    apply NoDup_Permutation; [apply preds_nodup; assumption | apply preds_nodup; assumption |].
    intro x. rewrite (preds_spec g1 x v W1 Hx), (preds_spec g2 x v W2 Hx2). apply He.
  Qed.
End WeightedEquiv.

Section WeightedConsEquiv.
  Context {V W G1 G2 : Type} `{!DecEq V}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{!GraphCons V G1} `{!GraphConsLaws V G1}
          `{!WeightedCons V W G1} `{!WeightedConsLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}
          `{!GraphCons V G2} `{!GraphConsLaws V G2}
          `{!WeightedCons V W G2} `{!WeightedConsLaws V W G2}.
  Implicit Types (u v x y : V) (w : W).

  Lemma wequiv_gc_empty : wequiv (gc_empty : G1) (gc_empty : G2).
  Proof.
    split; [apply gequiv_gc_empty |].
    intros u v [Hu _]. exfalso. exact (vertex_gc_empty _ Hu).
  Qed.

  Lemma wequiv_gc_vertex (g1 : G1) (g2 : G2) v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (gc_vertex v g1) (gc_vertex v g2).
  Proof.
    intros W1 W2 E. split; [apply gequiv_gc_vertex; [exact W1 | exact W2 | apply E] |].
    intros x y _. rewrite (weight_gc_vertex g1 v x y W1), (weight_gc_vertex g2 v x y W2).
    apply wequiv_weight; assumption.
  Qed.

  Lemma wequiv_gc_edge (g1 : G1) (g2 : G2) u v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (gc_edge u v g1) (gc_edge u v g2).
  Proof.
    intros W1 W2 E. split; [apply gequiv_gc_edge; [exact W1 | exact W2 | apply E] |].
    intros x y _. rewrite (weight_gc_edge g1 u v x y W1), (weight_gc_edge g2 u v x y W2).
    apply wequiv_weight; assumption.
  Qed.

  Lemma wequiv_gc_weight (g1 : G1) (g2 : G2) w u v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (gc_weight w u v g1) (gc_weight w u v g2).
  Proof.
    intros W1 W2 E. pose proof E as [[Hv He] _]. split; [split |].
    - intro x. rewrite (vertex_gc_weight g1 w u v x W1), (vertex_gc_weight g2 w u v x W2). apply Hv.
    - intros x y. rewrite (edge_gc_weight g1 w u v x y W1), (edge_gc_weight g2 w u v x y W2),
                          He, (Hv u), (Hv v).
      reflexivity.
    - intros x y Hxy.
      pose proof (edge_vertex_l _ _ _ Hxy) as Hx.
      pose proof (edge_vertex_r _ _ _ (wf_gc_weight g1 w u v W1) Hxy) as Hy.
      apply (vertex_gc_weight g1 w u v _ W1) in Hx, Hy.
      destruct (dec_eq x u) as [-> | Nx]; [destruct (dec_eq y v) as [-> | Ny] |].
      + rewrite (weight_gc_weight g1 w u v W1 Hx Hy). symmetry.
        apply weight_gc_weight; [exact W2 | apply Hv, Hx | apply Hv, Hy].
      + rewrite (weight_gc_weight_other g1), (weight_gc_weight_other g2) by tauto.
        apply wequiv_weight; assumption.
      + rewrite (weight_gc_weight_other g1), (weight_gc_weight_other g2) by tauto.
        apply wequiv_weight; assumption.
  Qed.
End WeightedConsEquiv.

Section WeightedRemoveEquiv.
  Context {V W G1 G2 : Type}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{!GraphRemove V G1} `{!GraphRemoveLaws V G1} `{!WeightedRemoveLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}
          `{!GraphRemove V G2} `{!GraphRemoveLaws V G2} `{!WeightedRemoveLaws V W G2}.

  Lemma wequiv_gr_vertex (g1 : G1) (g2 : G2) v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (gr_vertex v g1) (gr_vertex v g2).
  Proof.
    intros W1 W2 E. split; [apply gequiv_gr_vertex; [exact W1 | exact W2 | apply E] |].
    intros x y Hxy. apply (edge_gr_vertex g1 v x y W1) in Hxy as (_ & Hx & Hy).
    rewrite (weight_gr_vertex g1 v x y W1 Hx Hy), (weight_gr_vertex g2 v x y W2 Hx Hy).
    apply wequiv_weight; assumption.
  Qed.
End WeightedRemoveEquiv.

Section WeightedRemoveEdgeEquiv.
  Context {V W G1 G2 : Type}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{!GraphRemoveEdge V G1} `{!GraphRemoveEdgeLaws V G1} `{!WeightedRemoveEdgeLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}
          `{!GraphRemoveEdge V G2} `{!GraphRemoveEdgeLaws V G2} `{!WeightedRemoveEdgeLaws V W G2}.

  Lemma wequiv_gr_edge (g1 : G1) (g2 : G2) u v :
    wf g1 -> wf g2 -> wequiv g1 g2 -> wequiv (gr_edge u v g1) (gr_edge u v g2).
  Proof.
    intros W1 W2 E. split; [apply gequiv_gr_edge; [exact W1 | exact W2 | apply E] |].
    intros x y Hxy. apply (edge_gr_edge g1 u v x y W1) in Hxy as (_ & Hn).
    rewrite (weight_gr_edge g1 u v x y W1 Hn), (weight_gr_edge g2 u v x y W2 Hn).
    apply wequiv_weight; assumption.
  Qed.
End WeightedRemoveEdgeEquiv.
