(** * Converting a graph to another representation

    [convert g] rebuilds [g] in another representation, using only the
    operations of the spec: it adds the vertices of [g], then its edges with
    their weights. So it works between any two lawful representations.

    Three things are proved of it, for a well-formed [g]:
    - [convert_equiv]: [convert g] is the same graph: it has the same
      vertices, edges and weights;
    - [convert_gc_vertex], ..., [convert_gr_edge]: it commutes with every
      operation. Changing [g] and then converting gives the same graph as
      converting [g] and then making the change. [convert_run] is this for
      any sequence of operations;
    - [convert_convert]: converting back gives the graph that we started with.

    "The same graph" is [wequiv], not [=]. Two representations have different
    types, and even one can store a graph in several ways: an arc list may
    hold its arcs in any order, and more than once.

    Each theorem has its diagram above it. An arrow is a function, a dot is
    the graph that it gives, and [==] marks where two ways round meet: both
    give the same graph there, up to [wequiv].

    AdjArc.v applies this to [AdjGraph] and [ArcGraph]. GraphMatrix.v uses
    [build] for a matrix, which lists its edges by itself. *)

From Stdlib Require Import List Permutation.
Import ListNotations.
From Fungi.spec Require Import Graph GraphCons GraphWeight GraphEquiv GraphScript.

(** ** The conversion *)

Section Convert.
  Context {V W G1 G2 : Type}
          `{!GraphOps V G1} `{!Weighted V W G1}
          `{!GraphCons V G2} `{!WeightedCons V W G2}.

  (** [copy_vertices vs r]: [r] with the vertices [vs]. *)
  Definition copy_vertices (vs : list V) (r : G2) : G2 :=
    fold_left (fun r v => gc_vertex v r) vs r.

  (** [copy_edge g r (u, v)]: [r] with the edge [u -> v], and its weight in [g]
      if it has one. *)
  Definition copy_edge (g : G1) (r : G2) (e : V * V) : G2 :=
    match weight g (fst e) (snd e) with
    | Some w => gc_weight w (fst e) (snd e) r
    | None   => gc_edge (fst e) (snd e) r
    end.

  (** [convert g]: the graph [g], in the representation [G2]. *)
  Definition convert (g : G1) : G2 :=
    fold_left (copy_edge g) (edges g) (copy_vertices (vertices g) gc_empty).

  (** [copy_entry r (u, v, ow)]: [r] with the edge [u -> v], of weight [ow] if it
      is not [None]. *)
  Definition copy_entry (r : G2) (e : V * V * option W) : G2 :=
    match e with
    | (u, v, Some w) => gc_weight w u v r
    | (u, v, None)   => gc_edge u v r
    end.

  (** [build vs es]: the graph with the vertices [vs] and the edges [es], for a
      source that lists its edges with their weights. *)
  Definition build (vs : list V) (es : list (V * V * option W)) : G2 :=
    fold_left copy_entry es (copy_vertices vs gc_empty).
End Convert.

(** ** It is the same graph *)

Section Equiv.
  Context {V W G1 G2 : Type} `{!DecEq V}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}
          `{!GraphCons V G2} `{!GraphConsLaws V G2}
          `{!WeightedCons V W G2} `{!WeightedConsLaws V W G2}.
  Implicit Types (g : G1) (r : G2) (u v x y : V) (w : W).

  Lemma copy_vertices_spec vs r : wf r ->
    wf (copy_vertices vs r)
    /\ (forall x, vertex (copy_vertices vs r) x <-> vertex r x \/ In x vs)
    /\ (forall x y, edge (copy_vertices vs r) x y <-> edge r x y).
  Proof.
    revert r. induction vs as [| v vs IH]; intros r Hr; cbn.
    - split; [exact Hr |]. split; intros; tauto.
    - destruct (IH (gc_vertex v r) (wf_gc_vertex r v Hr)) as (Hwf & Hv & He).
      split; [exact Hwf |]. split.
      + intro x. rewrite Hv, (vertex_gc_vertex r v x Hr). intuition congruence.
      + intros x y. rewrite He. apply edge_gc_vertex, Hr.
  Qed.

  (* The edges copied so far have the weights that they have in [g]. *)
  Local Definition agrees g r : Prop := forall x y, edge r x y -> weight r x y = weight g x y.

  Lemma copy_edge_spec g r u v :
    wf r -> agrees g r -> vertex r u -> vertex r v ->
    wf (copy_edge g r (u, v))
    /\ (forall x, vertex (copy_edge g r (u, v)) x <-> vertex r x)
    /\ (forall x y, edge (copy_edge g r (u, v)) x y <-> edge r x y \/ (x = u /\ y = v))
    /\ agrees g (copy_edge g r (u, v)).
  Proof.
    intros Hr Ha Hu Hv. unfold copy_edge. cbn.
    destruct (weight g u v) as [w|] eqn:Hw.
    - assert (He : forall x y, edge (gc_weight w u v r) x y <-> edge r x y \/ (x = u /\ y = v)).
      { intros x y. rewrite (edge_gc_weight r w u v x y Hr). tauto. }
      split; [apply wf_gc_weight, Hr |].
      split; [intro x; apply vertex_gc_weight, Hr |]. split; [exact He |].
      intros x y Hxy. apply He in Hxy.
      destruct (dec_eq x u) as [-> | Nx]; [destruct (dec_eq y v) as [-> | Ny] |].
      + rewrite Hw. apply weight_gc_weight; assumption.
      + rewrite (weight_gc_weight_other r w u v u y Hr) by tauto. apply Ha. tauto.
      + rewrite (weight_gc_weight_other r w u v x y Hr) by tauto. apply Ha. tauto.
    - assert (He : forall x y, edge (gc_edge u v r) x y <-> edge r x y \/ (x = u /\ y = v)).
      { intros x y. rewrite (edge_gc_edge r u v x y Hr). tauto. }
      split; [apply wf_gc_edge, Hr |].
      split; [intro x; apply vertex_gc_edge, Hr |]. split; [exact He |].
      intros x y Hxy. rewrite (weight_gc_edge r u v x y Hr).
      apply He in Hxy as [Hxy | [-> ->]]; [apply Ha, Hxy |].
      (* a new edge had no weight in [r] *)
      destruct (weight r u v) as [w|] eqn:Hr'; [| symmetry; exact Hw].
      rewrite <- Hr'. apply Ha, (weight_edge r u v w Hr Hr').
  Qed.

  Lemma copy_edges_spec g es r :
    wf r -> agrees g r -> (forall u v, In (u, v) es -> vertex r u /\ vertex r v) ->
    wf (fold_left (copy_edge g) es r)
    /\ (forall x, vertex (fold_left (copy_edge g) es r) x <-> vertex r x)
    /\ (forall x y, edge (fold_left (copy_edge g) es r) x y <-> edge r x y \/ In (x, y) es)
    /\ agrees g (fold_left (copy_edge g) es r).
  Proof.
    revert r. induction es as [| [u v] es IH]; intros r Hr Ha Hes; cbn [fold_left].
    - split; [exact Hr |]. split; [reflexivity |]. split; [cbn; tauto | exact Ha].
    - destruct (Hes u v (or_introl eq_refl)) as [Hu Hv].
      destruct (copy_edge_spec g r u v Hr Ha Hu Hv) as (Hr' & Hv' & He' & Ha').
      destruct (IH _ Hr' Ha') as (Hwf & HV & HE & HA).
      { intros x y Hin. rewrite !Hv'. apply Hes. right. exact Hin. }
      split; [exact Hwf |]. split; [intro x; rewrite HV; apply Hv' |]. split; [| exact HA].
      intros x y. rewrite HE, He'. cbn [In].
      split; [intros [[K | [-> ->]] | K] | intros [K | [[= -> ->] | K]]]; auto.
  Qed.

  (* Any lists of the vertices and the edges of [g] will do. *)
  Lemma copy_spec g vs es :
    wf g -> (forall v, In v vs <-> vertex g v) -> (forall u v, In (u, v) es <-> edge g u v) ->
    let r := fold_left (copy_edge g) es (copy_vertices vs gc_empty) : G2 in
    wf r /\ wequiv g r.
  Proof.
    intros Hg Hvs Hes r. subst r.
    destruct (copy_vertices_spec vs gc_empty wf_gc_empty) as (Hr & Hv & He).
    destruct (copy_edges_spec g es (copy_vertices vs gc_empty)) as (Hwf & HV & HE & HA).
    - exact Hr.
    - intros x y Hxy. apply He in Hxy as [Hx _]. exfalso. exact (vertex_gc_empty x Hx).
    - intros u v Hin. apply Hes in Hin. rewrite !Hv, !Hvs.
      split; right; [exact (edge_vertex_l g u v Hin) | exact (edge_vertex_r g u v Hg Hin)].
    - split; [exact Hwf |]. split; [split |].
      + intro x. rewrite HV, Hv, Hvs. split; [auto |].
        intros [K | K]; [exfalso; exact (vertex_gc_empty x K) | exact K].
      + intros x y. rewrite HE, He, Hes. split; [auto |].
        intros [[K _] | K]; [exfalso; exact (vertex_gc_empty x K) | exact K].
      + intros x y Hxy. symmetry. apply HA, HE. right. apply Hes, Hxy.
  Qed.

  Lemma convert_spec g : wf g -> wf (convert g : G2) /\ wequiv g (convert g : G2).
  Proof.
    intro Hg. apply (copy_spec g (vertices g) (edges g) Hg); [reflexivity |].
    intros u v. apply in_edges.
  Qed.

  (** [build] gives the graph whose vertices and weighted edges it is given. *)
  Theorem build_spec g vs es :
    wf g -> (forall v, In v vs <-> vertex g v) ->
    (forall u v ow, In (u, v, ow) es <-> edge g u v /\ weight g u v = ow) ->
    wf (build vs es : G2) /\ wequiv g (build vs es : G2).
  Proof.
    intros Hg Hvs Hes.
    assert (E : forall es' r, (forall u v ow, In (u, v, ow) es' -> weight g u v = ow) ->
                fold_left copy_entry es' r = fold_left (copy_edge g) (map fst es') r).
    { induction es' as [| [[u v] ow] es' IH]; intros r Hw; [reflexivity |]. cbn.
      rewrite IH by (intros; apply Hw; right; assumption). f_equal.
      unfold copy_edge. cbn. rewrite (Hw u v ow (or_introl eq_refl)). reflexivity. }
    unfold build. rewrite E by (intros u v ow Hin; apply Hes, Hin).
    apply (copy_spec g vs (map fst es) Hg Hvs).
    intros u v. rewrite in_map_iff. split.
    - intros [[[x y] ow] [[= -> ->] Hin]]. apply (Hes u v ow), Hin.
    - intro He. exists (u, v, weight g u v). split; [reflexivity | apply Hes; auto].
  Qed.

  (** [convert g] is well formed. *)
  Theorem wf_convert g : wf g -> wf (convert g : G2).
  Proof. intro Hg. apply convert_spec, Hg. Qed.

  (** [convert g] has the vertices, edges and weights of [g]. *)
  Theorem convert_equiv g : wf g -> wequiv g (convert g : G2).
  Proof. intro Hg. apply convert_spec, Hg. Qed.

  (** *** Reading

      Reading [convert g] gives what reading [g] does. Lists may come in a
      different order. *)

  Corollary convert_weight g u v : wf g -> weight (convert g : G2) u v = weight g u v.
  Proof.
    intro Hg. symmetry.
    apply wequiv_weight; [exact Hg | apply wf_convert, Hg | apply convert_equiv, Hg].
  Qed.

  Corollary convert_vertices g : wf g -> Permutation (vertices g) (vertices (convert g : G2)).
  Proof.
    intro Hg. apply wequiv_vertices; [exact Hg | apply wf_convert, Hg | apply convert_equiv, Hg].
  Qed.

  Corollary convert_succs g u :
    wf g -> vertex g u -> Permutation (succs g u) (succs (convert g : G2) u).
  Proof.
    intro Hg. apply wequiv_succs; [exact Hg | apply wf_convert, Hg | apply convert_equiv, Hg].
  Qed.

  Corollary convert_preds `{!PredOps V G1} `{!PredLaws V G1} `{!PredOps V G2} `{!PredLaws V G2}
            g v :
    wf g -> vertex g v -> Permutation (preds g v) (preds (convert g : G2) v).
  Proof.
    intro Hg. apply wequiv_preds; [exact Hg | apply wf_convert, Hg | apply convert_equiv, Hg].
  Qed.
End Equiv.

(** ** It commutes with every operation *)

Section Commute.
  Context {V W G1 G2 : Type} `{!DecEq V}
          `{L1 : GraphLaws V G1} `{!Weighted V W G1} `{!WeightedLaws V W G1}
          `{!GraphCons V G1} `{!GraphConsLaws V G1}
          `{!WeightedCons V W G1} `{!WeightedConsLaws V W G1}
          `{!GraphRemove V G1} `{!GraphRemoveLaws V G1} `{!WeightedRemoveLaws V W G1}
          `{!GraphRemoveEdge V G1} `{!GraphRemoveEdgeLaws V G1} `{!WeightedRemoveEdgeLaws V W G1}
          `{L2 : GraphLaws V G2} `{!Weighted V W G2} `{!WeightedLaws V W G2}
          `{!GraphCons V G2} `{!GraphConsLaws V G2}
          `{!WeightedCons V W G2} `{!WeightedConsLaws V W G2}
          `{!GraphRemove V G2} `{!GraphRemoveLaws V G2} `{!WeightedRemoveLaws V W G2}
          `{!GraphRemoveEdge V G2} `{!GraphRemoveEdgeLaws V G2} `{!WeightedRemoveEdgeLaws V W G2}.
  Implicit Types (g : G1) (u v : V) (w : W) (o : graph_op V W) (ops : list (graph_op V W)).

  (** Converting commutes with any one operation [o], written [step o] here
      for [fun g => graph_step g o]:
<<
      g  --- step o ---->  .
      |                    |
      | convert            | convert
      v                    v
      .  --- step o ---->  ==
>>
*)
  Theorem convert_step g o :
    wf g -> wequiv (convert (graph_step g o) : G2) (graph_step (convert g) o).
  Proof.
    intro Hg. apply (wequiv_trans _ (graph_step g o) _).
    - apply wequiv_sym, convert_equiv, wf_graph_step, Hg.
    - apply wequiv_graph_step; [exact Hg | apply wf_convert, Hg | apply convert_equiv, Hg].
  Qed.

  (** Each operation in turn: the same square, with [step o] the operation
      named. AdjArc.v draws each of them. *)

  Corollary convert_gc_empty : wequiv (convert (gc_empty : G1) : G2) (gc_empty : G2).
  Proof.
    apply (wequiv_trans _ (gc_empty : G1) _); [| apply wequiv_gc_empty].
    apply wequiv_sym, convert_equiv, wf_gc_empty.
  Qed.

  Corollary convert_gc_vertex g v :
    wf g -> wequiv (convert (gc_vertex v g) : G2) (gc_vertex v (convert g)).
  Proof. exact (convert_step g (AddVertex v)). Qed.

  Corollary convert_gc_edge g u v :
    wf g -> wequiv (convert (gc_edge u v g) : G2) (gc_edge u v (convert g)).
  Proof. exact (convert_step g (AddEdge u v)). Qed.

  Corollary convert_gc_weight g w u v :
    wf g -> wequiv (convert (gc_weight w u v g) : G2) (gc_weight w u v (convert g)).
  Proof. exact (convert_step g (AddWeight w u v)). Qed.

  Corollary convert_gr_vertex g v :
    wf g -> wequiv (convert (gr_vertex v g) : G2) (gr_vertex v (convert g)).
  Proof. exact (convert_step g (RemoveVertex v)). Qed.

  Corollary convert_gr_edge g u v :
    wf g -> wequiv (convert (gr_edge u v g) : G2) (gr_edge u v (convert g)).
  Proof. exact (convert_step g (RemoveEdge u v)). Qed.

  (** *** Sequences of operations *)

  (** ...and with any sequence of operations: it does not matter at which point
      of a computation the graph is converted.
<<
      g  --- graph_run ops ---->  .
      |                           |
      | convert                   | convert
      v                           v
      .  --- graph_run ops ---->  ==
>>
*)
  Theorem convert_run ops g :
    wf g -> wequiv (convert (graph_run ops g) : G2) (graph_run ops (convert g)).
  Proof.
    intro Hg. apply (wequiv_trans _ (graph_run ops g) _).
    - apply wequiv_sym, convert_equiv, wf_graph_run, Hg.
    - apply wequiv_graph_run; [exact Hg | apply wf_convert, Hg | apply convert_equiv, Hg].
  Qed.

  (** *** Converting back *)

  (** Converting to [G2] and back gives the same graph.
<<
      g  ---- convert ----->  .
       \                      |
         \  identity          | convert
           \                  v
             -------------->  ==
>>
*)
  Theorem convert_convert g : wf g -> wequiv (convert (convert g : G2) : G1) g.
  Proof.
    intro Hg. apply (wequiv_trans _ (convert g : G2) _); apply wequiv_sym.
    - apply convert_equiv, wf_convert, Hg.
    - apply convert_equiv, Hg.
  Qed.
End Commute.
