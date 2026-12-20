(** * Building an undirected graph from its vertices and edges

    [build vs es] (Convert.v) adds the vertices [vs], then the edges [es],
    each with its weight if it has one. With the constructions of an
    undirected graph [U], each edge goes both ways. [build_spec] says when the
    result is the same graph as a source [g1], of any representation:
    - [vs] lists the vertices of [g1];
    - each entry [(u, v, ow)] of [es] is an edge of [g1], with the weight [ow];
    - each edge of [g1] has an entry, in one direction or the other;
    - [g1] is undirected: its edges, and their weights, go both ways.

    So [es] may list an edge once, as the matrix of an undirected graph does
    in each direction (UndirectedMatrix.v), or once only, as a file does
    (algo/serde/GraphSerde.v).

    The lemmas are about [U]'s own operations ([U.has_vertex], [U.has_edge],
    [U.weight_of]): [U.add_edge] adds the edge both ways, which the directed
    laws of the spec do not allow. *)

From Stdlib Require Import List Bool.
Import ListNotations.
From Fungi.spec      Require Import Graph GraphCons GraphWeight GraphEquiv.
From Fungi.model     Require UGraph.
From Fungi.transform Require Import Convert.

Module Laws (U : UGraph.UndirectedSig).
  Module UI := UGraph.UndirectedInstances U.
  Import UI.

  Section Laws.
    Context {W : Type} {dec : DecEq U.elt}.
    Implicit Types (g : U.graph W) (u v x y : U.elt) (vs : list U.elt)
                   (e : U.elt * U.elt * option W) (es : list (U.elt * U.elt * option W)).

    (** The spec's view of [U] is [U]'s own. *)
    Lemma vertex_iff g v : vertex g v <-> U.has_vertex g v = true.
    Proof. exact (U.vertices_of_spec g v). Qed.

    Lemma edge_iff g u v : edge g u v <-> U.has_edge g u v = true.
    Proof.
      unfold edge. rewrite vertex_iff. cbn. rewrite U.neighbours_of_spec.
      split; [tauto |]. intro He. split; [apply (U.has_edge_vertex g u v He) | exact He].
    Qed.

    (** *** Vertices *)

    Lemma copy_vertices_vertex vs g x :
      U.has_vertex (copy_vertices vs g) x = true <-> U.has_vertex g x = true \/ In x vs.
    Proof.
      revert g. induction vs as [| v vs IH]; intro g; cbn; [tauto |].
      unfold copy_vertices in IH. rewrite IH. cbn. rewrite U.has_vertex_add_vertex.
      intuition congruence.
    Qed.

    Lemma copy_vertices_edge vs g x y :
      U.has_edge (copy_vertices vs g) x y = U.has_edge g x y.
    Proof.
      revert g. induction vs as [| v vs IH]; intro g; cbn; [reflexivity |].
      unfold copy_vertices in IH. rewrite IH. apply U.has_edge_add_vertex.
    Qed.

    Lemma empty_edge x y : U.has_edge (U.empty : U.graph W) x y = false.
    Proof.
      apply not_true_iff_false. intro He. apply U.has_edge_vertex in He as [Hx _].
      rewrite U.has_vertex_empty in Hx. discriminate.
    Qed.

    Lemma empty_weight vs x y : U.weight_of (copy_vertices vs (U.empty : U.graph W)) x y = None.
    Proof.
      destruct (U.weight_of _ x y) as [w |] eqn:Hw; [| reflexivity].
      apply U.weight_of_edge in Hw. rewrite copy_vertices_edge, empty_edge in Hw. discriminate.
    Qed.

    (** *** Edges *)

    (** The entry [e] is for the edge between [x] and [y]. *)
    Definition joins e x y : Prop :=
      x = fst (fst e) /\ y = snd (fst e) \/ x = snd (fst e) /\ y = fst (fst e).

    Lemma joins_dec e x y : joins e x y \/ ~ joins e x y.
    Proof.
      unfold joins.
      destruct (dec_eq x (fst (fst e))), (dec_eq y (snd (fst e))),
               (dec_eq x (snd (fst e))), (dec_eq y (fst (fst e))); tauto.
    Qed.

    Lemma copy_entry_vertex e g x :
      U.has_vertex (copy_entry g e) x = U.has_vertex g x.
    Proof.
      destruct e as [[u v] [w |]]; cbn;
        [apply U.has_vertex_add_weight | apply U.has_vertex_add_edge].
    Qed.

    Lemma copy_entry_edge e g x y :
      U.has_vertex g (fst (fst e)) = true -> U.has_vertex g (snd (fst e)) = true ->
      U.has_edge (copy_entry g e) x y = true <-> U.has_edge g x y = true \/ joins e x y.
    Proof.
      destruct e as [[u v] [w |]]; cbn; unfold gc_weight; intros Hu Hv;
        [rewrite U.has_edge_add_weight | rewrite U.has_edge_add_edge]; unfold joins; cbn; tauto.
    Qed.

    Lemma copy_entry_weight_other e g x y :
      ~ joins e x y -> U.weight_of (copy_entry g e) x y = U.weight_of g x y.
    Proof.
      destruct e as [[u v] [w |]]; cbn; intro Hn;
        [apply U.weight_of_add_weight_other, Hn | apply U.weight_of_add_edge].
    Qed.

    (* the weight of an entry, unless the graph already had one to keep *)
    Lemma copy_entry_weight e g x y :
      U.has_vertex g (fst (fst e)) = true -> U.has_vertex g (snd (fst e)) = true ->
      joins e x y -> U.weight_of g x y = None \/ U.weight_of g x y = snd e ->
      U.weight_of (copy_entry g e) x y = snd e.
    Proof.
      destruct e as [[u v] [w |]]; cbn; unfold gc_weight; intros Hu Hv Hj Hw.
      - destruct Hj as [[-> ->] | [-> ->]]; cbn; [| rewrite U.weight_of_sym];
          apply U.weight_of_add_weight; assumption.
      - rewrite U.weight_of_add_edge. destruct Hw as [Hw | Hw]; exact Hw.
    Qed.

    Lemma copy_entries_vertex es : forall g x,
      U.has_vertex (fold_left copy_entry es g) x = U.has_vertex g x.
    Proof.
      induction es as [| e es IH]; intros g x; [reflexivity |].
      cbn. rewrite IH. apply copy_entry_vertex.
    Qed.

    (** The ends of each entry are vertices of [g]. *)
    Definition ends_in g es : Prop :=
      forall e, In e es -> U.has_vertex g (fst (fst e)) = true /\ U.has_vertex g (snd (fst e)) = true.

    Lemma ends_in_step e es g : ends_in g (e :: es) -> ends_in (copy_entry g e) es.
    Proof. intros Hes e' Hin. rewrite !copy_entry_vertex. apply Hes. right. exact Hin. Qed.

    Lemma copy_entries_edge es : forall g x y, ends_in g es ->
      U.has_edge (fold_left copy_entry es g) x y = true <->
      U.has_edge g x y = true \/ exists e, In e es /\ joins e x y.
    Proof.
      induction es as [| e es IH]; intros g x y Hes.
      - cbn. split; [auto | intros [He | (e & [] & _)]; exact He].
      - cbn. rewrite (IH _ x y (ends_in_step e es g Hes)).
        destruct (Hes e (or_introl eq_refl)) as [Hu Hv].
        rewrite (copy_entry_edge e g x y Hu Hv). split.
        + intros [[He | Hj] | (e' & Hin & Hj)]; [auto | |]; right.
          * exists e. split; [left; reflexivity | exact Hj].
          * exists e'. split; [right; exact Hin | exact Hj].
        + intros [He | (e' & [<- | Hin] & Hj)]; [auto | auto |].
          right. exists e'. auto.
    Qed.

    (* if the entries for an edge all have the weight [ow], so does the edge *)
    Lemma copy_entries_weight es : forall g x y ow, ends_in g es ->
      (forall e, In e es -> joins e x y -> snd e = ow) ->
      U.weight_of g x y = ow \/ U.weight_of g x y = None /\ (exists e, In e es /\ joins e x y) ->
      U.weight_of (fold_left copy_entry es g) x y = ow.
    Proof.
      induction es as [| e es IH]; intros g x y ow Hes Hall Hw.
      - destruct Hw as [Hw | [_ (e & [] & _)]]. exact Hw.
      - cbn. apply IH; [apply ends_in_step, Hes | intros e' Hin; apply Hall; right; exact Hin |].
        destruct (Hes e (or_introl eq_refl)) as [Hu Hv].
        destruct (joins_dec e x y) as [Hj | Hn].
        + left. rewrite <- (Hall e (or_introl eq_refl) Hj).
          apply (copy_entry_weight e g x y Hu Hv Hj).
          rewrite (Hall e (or_introl eq_refl) Hj). tauto.
        + rewrite (copy_entry_weight_other e g x y Hn).
          destruct Hw as [Hw | [Hw (e' & [<- | Hin] & Hj)]]; [auto | contradiction |].
          right. split; [exact Hw | exists e'; auto].
    Qed.

    (** *** The same graph *)

    (** [build vs es] is the undirected graph [g1] when [vs] lists its vertices
        and [es] its edges, each with its weight, in at least one direction. *)
    Theorem build_spec {G1 : Type} `{GraphOps U.elt G1} `{Weighted U.elt W G1}
        (g1 : G1) vs es :
      (forall v, In v vs <-> vertex g1 v) ->
      (forall u v ow, In (u, v, ow) es -> edge g1 u v /\ weight g1 u v = ow) ->
      (forall u v, edge g1 u v -> exists ow, In (u, v, ow) es \/ In (v, u, ow) es) ->
      (forall u v, edge g1 u v -> edge g1 v u /\ weight g1 v u = weight g1 u v) ->
      wequiv g1 (build vs es : U.graph W).
    Proof.
      intros Hvs Hes Hall Hsym.
      change (build vs es : U.graph W)
        with (fold_left copy_entry es (copy_vertices vs (U.empty : U.graph W))).
      set (g0 := copy_vertices vs (U.empty : U.graph W)).
      assert (Hg0 : forall v, U.has_vertex g0 v = true <-> In v vs)
        by (intro v; unfold g0; rewrite copy_vertices_vertex, U.has_vertex_empty;
            intuition discriminate).
      assert (Hends : ends_in g0 es).
      { intros [[u v] ow] Hin. cbn. rewrite !Hg0, !Hvs.
        destruct (Hes u v ow Hin) as [He _]. split; [exact (proj1 He) |].
        exact (proj1 (proj1 (Hsym u v He))). }
      assert (Hjoin : forall e x y, In e es -> joins e x y -> edge g1 x y /\ weight g1 x y = snd e).
      { intros [[u v] ow] x y Hin [[-> ->] | [-> ->]]; cbn; destruct (Hes u v ow Hin) as [He Hw];
          [auto |]. destruct (Hsym u v He) as [He' Hw']. split; [exact He' | congruence]. }
      assert (Hentry : forall x y, edge g1 x y -> exists e, In e es /\ joins e x y).
      { intros x y He. destruct (Hall x y He) as [ow [Hin | Hin]].
        - exists (x, y, ow). split; [exact Hin | left; auto].
        - exists (y, x, ow). split; [exact Hin | right; auto]. }
      split; [split |].
      - intro v. rewrite vertex_iff, copy_entries_vertex, Hg0, Hvs. reflexivity.
      - intros x y. rewrite edge_iff, (copy_entries_edge es g0 x y Hends).
        unfold g0. rewrite copy_vertices_edge, empty_edge. split.
        + intro He. right. exact (Hentry x y He).
        + intros [He | (e & Hin & Hj)]; [discriminate |]. exact (proj1 (Hjoin e x y Hin Hj)).
      - intros x y He. symmetry. cbn.
        apply (copy_entries_weight es g0 x y (weight g1 x y) Hends).
        + intros e Hin Hj. symmetry. exact (proj2 (Hjoin e x y Hin Hj)).
        + right. split; [apply empty_weight | exact (Hentry x y He)].
    Qed.
  End Laws.
End Laws.
