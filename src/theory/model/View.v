(** * The view of a graph that an algorithm reads

    An algorithm should not depend on how a graph is stored. So it is written
    over a view: a few operations that any graph has, and laws that say what
    they mean. A graph that provides them can run every algorithm written over
    them, and the proofs hold for it.

    - [ViewSig] has the operations. It is what is extracted.
    - [LawfulViewSig] adds the laws, which the proofs use.
    - [DirectedView] and [UndirectedView] show that every directed and every
      undirected model has such a view.
    - [ViewInstances] makes a lawful view an instance of the spec's classes,
      for the proofs of the algorithms; [WeightedViewInstances] a weighted
      one, with its weights.
    - [WeightedViewSig] and [LawfulWeightedViewSig] add the weights of the
      edges, for the algorithms that need them, such as the spanning trees
      (algo/span). [DirectedView] and [UndirectedView] have them too.

    The view is [GraphOps] of the spec, as a module, with the [kind] of the
    graph: whether it is directed or undirected. An algorithm that needs more,
    such as the weights, can extend it with [Include]. *)

From Stdlib Require Import List.
From Fungi.spec  Require Import Graph GraphUndirected GraphWeight.
From Fungi.model Require Import Directed.
From Fungi.model Require UGraph.

(* no induction principle: it would be extracted *)
#[local] Unset Elimination Schemes.

(** How the arcs [u -> v] and [v -> u] are related. [OneWay]: they are two
    edges, and the graph is directed. [TwoWay]: they are one edge, [u - v], and
    the graph is undirected. The arcs are the same in both cases, so this can't
    be worked out from them: the graph has to say. *)
Inductive kind : Type :=
| OneWay
| TwoWay.

(** ** The operations *)

(** What an algorithm reads of a graph. From OCaml, use [View.S], which also
    has an order on the vertices. *)
Module Type ViewSig.
  (** The vertices. *)
  Parameter elt : Type.
  (** A graph with edge weights of the type it is given. *)
  Parameter graph : Type -> Type.

  (** Whether the graphs are directed or undirected. *)
  Parameter kind : kind.

  (** The vertices, each once. *)
  Parameter vertices_of : forall {W : Type}, graph W -> list elt.
  (** [succs_of g u]: the vertices that [u] has an edge to, each once, and each
      a vertex of [g]. In an undirected graph, they are the neighbours of
      [u]. *)
  Parameter succs_of    : forall {W : Type}, graph W -> elt -> list elt.
End ViewSig.

(** ** The laws *)

Module Type LawfulViewSig.
  Include ViewSig.

  (** Which values are graphs. *)
  Parameter inv : forall {W : Type}, graph W -> Prop.

  (* the spec's class, at the operations above *)
  #[local] Notation ops W := (@Build_GraphOps elt (graph W) (@vertices_of W) (@succs_of W)).

  Axiom laws : forall {W}, @GraphLaws elt (graph W) (ops W) (@inv W).
  (** In an undirected graph, every edge goes both ways. *)
  Axiom two_way : forall {W} (g : graph W),
    kind = TwoWay -> inv g -> @undirected elt (graph W) (ops W) g.
End LawfulViewSig.

(** ** Weights *)

(** A view with the weights of the edges. From OCaml, use [View.Weighted]. *)
Module Type WeightedViewSig.
  Include ViewSig.
  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight, or if there is no such edge. *)
  Parameter weight_of : forall {W : Type}, graph W -> elt -> elt -> option W.
End WeightedViewSig.

Module Type LawfulWeightedViewSig.
  Include LawfulViewSig.
  Parameter weight_of : forall {W : Type}, graph W -> elt -> elt -> option W.

  (** Only an edge has a weight. *)
  Axiom weight_edge : forall {W} (g : graph W) u v w, inv g ->
    weight_of g u v = Some w -> In u (vertices_of g) /\ In v (succs_of g u).
  (** In an undirected graph, an edge has the same weight both ways. *)
  Axiom weight_sym : forall {W} (g : graph W) u v,
    kind = TwoWay -> inv g -> weight_of g u v = weight_of g v u.
End LawfulWeightedViewSig.

(** ** Every model has one *)

Module DirectedView (G : DirectedSig) <: LawfulWeightedViewSig with Definition elt := G.elt.
  Definition elt           := G.elt.
  Definition graph         := G.graph.
  Definition kind          := OneWay.
  Definition vertices_of   := @G.vertices_of.
  Definition succs_of      := @G.succs_of.
  Definition inv           := @G.inv.

  Arguments vertices_of {W}.
  Arguments succs_of {W}.
  Arguments inv {W}.

  Definition laws {W} : @GraphLaws elt (graph W)
    (@Build_GraphOps elt (graph W) (@vertices_of W) (@succs_of W)) (@inv W) := @G.laws W.

  Lemma two_way {W} (g : graph W) : kind = TwoWay -> inv g ->
    @undirected elt (graph W)
      (@Build_GraphOps elt (graph W) (@vertices_of W) (@succs_of W)) g.
  Proof. discriminate. Qed.

  Definition weight_of := @G.weight_of.
  Arguments weight_of {W}.

  Lemma weight_edge {W} (g : graph W) u v w : inv g ->
    weight_of g u v = Some w -> In u (vertices_of g) /\ In v (succs_of g u).
  Proof. intros Hg Hw. exact (@weight_edge _ _ _ _ _ _ (@G.weighted_laws W) g u v w Hg Hw). Qed.

  Lemma weight_sym {W} (g : graph W) u v :
    kind = TwoWay -> inv g -> weight_of g u v = weight_of g v u.
  Proof. discriminate. Qed.
End DirectedView.

Module UndirectedView (U : UGraph.UndirectedSig) <: LawfulWeightedViewSig with Definition elt := U.elt.
  Definition elt           := U.elt.
  Definition graph         := U.graph.
  Definition kind          := TwoWay.
  Definition vertices_of   := @U.vertices_of.
  Definition succs_of      := @U.neighbours_of.
  (** Every [U.graph] is one: its type has no other values. *)
  Definition inv {W : Type} (_ : graph W) : Prop := True.

  Arguments vertices_of {W}.
  Arguments succs_of {W}.

  Section Laws.
    Context {W : Type}.

    #[local] Instance ops : GraphOps elt (graph W) :=
      @Build_GraphOps elt (graph W) (@vertices_of W) (@succs_of W).
    #[local] Instance gwf : GraphWf (graph W) := @inv W.

    Lemma edge_iff (g : graph W) u v : edge g u v <-> U.has_edge g u v = true.
    Proof.
      unfold edge, vertex. cbn. unfold vertices_of, succs_of.
      rewrite U.neighbours_of_spec, U.vertices_of_spec.
      split; [tauto |]. intro He. split; [apply (U.has_edge_vertex g u v He) | exact He].
    Qed.

    Lemma laws : GraphLaws elt (graph W).
    Proof.
      constructor.
      - intros g _. apply U.vertices_of_nodup.
      - intros g u _ _. apply U.neighbours_of_nodup.
      - intros g u v _ _ Hin. apply U.vertices_of_spec.
        apply U.neighbours_of_spec in Hin. apply (U.has_edge_vertex g u v Hin).
    Qed.

    Lemma two_way (g : graph W) : kind = TwoWay -> inv g -> undirected g.
    Proof. intros _ _ u v. rewrite !edge_iff, (U.has_edge_sym g u v). auto. Qed.
  End Laws.

  Definition weight_of := @U.weight_of.
  Arguments weight_of {W}.

  Lemma weight_edge {W} (g : graph W) u v w : inv g ->
    weight_of g u v = Some w -> In u (vertices_of g) /\ In v (succs_of g u).
  Proof.
    intros _ Hw. apply U.weight_of_edge in Hw. unfold vertices_of, succs_of.
    rewrite U.neighbours_of_spec, U.vertices_of_spec.
    split; [apply (U.has_edge_vertex g u v Hw) | exact Hw].
  Qed.

  Lemma weight_sym {W} (g : graph W) u v :
    kind = TwoWay -> inv g -> weight_of g u v = weight_of g v u.
  Proof. intros _ _. apply U.weight_of_sym. Qed.
End UndirectedView.

(** ** The spec's classes, for the proofs *)

(** A lawful view as the spec's [GraphOps], [GraphWf] and [GraphLaws]. The
    proofs of an algorithm, which are not extracted, use it as
    [Module I := ViewInstances G. Import I.], so that the instances stay in
    that module (see [DirectedInstances], Directed.v). *)
Module ViewInstances (G : LawfulViewSig).
  #[export] Hint Extern 0 (GraphOps _ (G.graph ?W)) =>
    exact (@Build_GraphOps G.elt (G.graph W) (@G.vertices_of W) (@G.succs_of W)) : typeclass_instances.
  #[export] Hint Extern 0 (GraphWf (G.graph ?W)) => exact (@G.inv W) : typeclass_instances.
  #[export] Existing Instance G.laws.
End ViewInstances.

(** A lawful weighted view as the spec's [Weighted] too (spec/GraphWeight.v),
    with the instances of [ViewInstances], in the same way:
    [Module I := WeightedViewInstances G. Import I.] *)
Module WeightedViewInstances (G : LawfulWeightedViewSig).
  Include ViewInstances G.
  #[export] Hint Extern 0 (Weighted _ _ (G.graph ?W)) => exact (@G.weight_of W) : typeclass_instances.
End WeightedViewInstances.
