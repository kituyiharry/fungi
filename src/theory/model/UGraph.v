(** * Undirected graphs, over any directed one

    [Make] turns a lawful directed graph into an undirected one, so that
    each directed model gives an undirected one with nothing proved twice:
    - [Make (AdjGraph.Make S M)]: adjacency sets;
    - [Make (ArcGraph.Make K)]: arc lists, the reference model.

    [MakeOrd (G) (O)] is the same, with an order on the vertices: it lists
    each edge once in one pass over the arcs, where [Make], with only
    equality, removes the vertices from a copy as it goes. [Ordgraph]'s
    undirected graph is [MakeOrd]. Both share [Core], all but the edges.

    The undirected edge [u - v] is stored as the two arcs [u -> v] and
    [v -> u], which every operation adds and removes together. So the graph
    takes the space of a directed one with both arcs, and adding or removing
    an edge costs twice as much.

    The type [graph] is abstract. The proof that a graph is symmetric is
    erased at run time, so if the type were visible, OCaml would accept any
    directed graph in its place. As it is, the only way to build a graph is
    with the operations below, which keep it symmetric. *)

From Stdlib Require Import List Bool Setoid.
Import ListNotations.
From Fungi.spec Require Import Graph GraphCons GraphWeight GraphUndirected.
From Fungi.model Require Export Directed.
From Fungi.model Require Import Sigs.

(** ** The interface *)

(** An undirected graph: the operations, and laws that determine what each one
    reads. They hold of every [graph]: there is no invariant to ask for, as the
    type has no graph that breaks it. *)
Module Type UndirectedSig.
  Parameter elt : Type.
  Parameter graph : Type -> Type.

  Parameter empty         : forall {W : Type}, graph W.
  Parameter add_vertex    : forall {W : Type}, elt -> graph W -> graph W.
  Parameter add_edge      : forall {W : Type}, elt -> elt -> graph W -> graph W.
  Parameter add_weight    : forall {W : Type}, W -> elt -> elt -> graph W -> graph W.
  Parameter remove_vertex : forall {W : Type}, elt -> graph W -> graph W.
  Parameter remove_edge   : forall {W : Type}, elt -> elt -> graph W -> graph W.

  Parameter has_vertex    : forall {W : Type}, graph W -> elt -> bool.
  Parameter has_edge      : forall {W : Type}, graph W -> elt -> elt -> bool.
  Parameter weight_of     : forall {W : Type}, graph W -> elt -> elt -> option W.
  Parameter vertices_of   : forall {W : Type}, graph W -> list elt.
  Parameter neighbours_of : forall {W : Type}, graph W -> elt -> list elt.
  Parameter edges_of      : forall {W : Type}, graph W -> list (elt * elt).
  Parameter wedges_of     : forall {W : Type}, graph W -> list (elt * elt * W).

  (** *** Edges have no direction, join vertices, and carry the weights *)

  Axiom has_edge_sym    : forall {W} (g : graph W) u v, has_edge g u v = has_edge g v u.
  Axiom weight_of_sym   : forall {W} (g : graph W) u v, weight_of g u v = weight_of g v u.
  Axiom has_edge_vertex : forall {W} (g : graph W) u v,
    has_edge g u v = true -> has_vertex g u = true /\ has_vertex g v = true.
  Axiom weight_of_edge  : forall {W} (g : graph W) u v w,
    weight_of g u v = Some w -> has_edge g u v = true.

  (** *** Construction *)

  Axiom has_vertex_empty : forall {W} v, has_vertex (@empty W) v = false.

  Axiom has_vertex_add_vertex : forall {W} (g : graph W) v x,
    has_vertex (add_vertex v g) x = true <-> has_vertex g x = true \/ x = v.
  Axiom has_edge_add_vertex   : forall {W} (g : graph W) v x y,
    has_edge (add_vertex v g) x y = has_edge g x y.
  Axiom weight_of_add_vertex  : forall {W} (g : graph W) v x y,
    weight_of (add_vertex v g) x y = weight_of g x y.

  Axiom has_vertex_add_edge : forall {W} (g : graph W) u v x,
    has_vertex (add_edge u v g) x = has_vertex g x.
  Axiom has_edge_add_edge   : forall {W} (g : graph W) u v x y,
    has_edge (add_edge u v g) x y = true <->
    has_edge g x y = true \/
    ((x = u /\ y = v \/ x = v /\ y = u) /\ has_vertex g u = true /\ has_vertex g v = true).
  Axiom weight_of_add_edge  : forall {W} (g : graph W) u v x y,
    weight_of (add_edge u v g) x y = weight_of g x y.

  Axiom has_vertex_add_weight : forall {W} (g : graph W) w u v x,
    has_vertex (add_weight w u v g) x = has_vertex g x.
  Axiom has_edge_add_weight   : forall {W} (g : graph W) w u v x y,
    has_edge (add_weight w u v g) x y = true <->
    has_edge g x y = true \/
    ((x = u /\ y = v \/ x = v /\ y = u) /\ has_vertex g u = true /\ has_vertex g v = true).
  Axiom weight_of_add_weight  : forall {W} (g : graph W) w u v,
    has_vertex g u = true -> has_vertex g v = true ->
    weight_of (add_weight w u v g) u v = Some w.
  Axiom weight_of_add_weight_other : forall {W} (g : graph W) w u v x y,
    ~ (x = u /\ y = v \/ x = v /\ y = u) ->
    weight_of (add_weight w u v g) x y = weight_of g x y.

  (** *** Removal *)

  Axiom has_vertex_remove_vertex : forall {W} (g : graph W) v x,
    has_vertex (remove_vertex v g) x = true <-> has_vertex g x = true /\ x <> v.
  Axiom has_edge_remove_vertex   : forall {W} (g : graph W) v x y,
    has_edge (remove_vertex v g) x y = true <-> has_edge g x y = true /\ x <> v /\ y <> v.
  Axiom weight_of_remove_vertex  : forall {W} (g : graph W) v x y,
    x <> v -> y <> v -> weight_of (remove_vertex v g) x y = weight_of g x y.

  Axiom has_vertex_remove_edge : forall {W} (g : graph W) u v x,
    has_vertex (remove_edge u v g) x = has_vertex g x.
  Axiom has_edge_remove_edge   : forall {W} (g : graph W) u v x y,
    has_edge (remove_edge u v g) x y = true <->
    has_edge g x y = true /\ ~ (x = u /\ y = v \/ x = v /\ y = u).
  Axiom weight_of_remove_edge  : forall {W} (g : graph W) u v x y,
    ~ (x = u /\ y = v \/ x = v /\ y = u) ->
    weight_of (remove_edge u v g) x y = weight_of g x y.

  (** *** Listing *)

  Axiom vertices_of_spec    : forall {W} (g : graph W) v,
    In v (vertices_of g) <-> has_vertex g v = true.
  Axiom vertices_of_nodup   : forall {W} (g : graph W), NoDup (vertices_of g).
  Axiom neighbours_of_spec  : forall {W} (g : graph W) u v,
    In v (neighbours_of g u) <-> has_edge g u v = true.
  Axiom neighbours_of_nodup : forall {W} (g : graph W) u, NoDup (neighbours_of g u).

  (** Each edge is listed, in one direction only, and once. *)
  Axiom edges_of_spec  : forall {W} (g : graph W) u v,
    has_edge g u v = true <-> In (u, v) (edges_of g) \/ In (v, u) (edges_of g).
  Axiom edges_of_once  : forall {W} (g : graph W) u v,
    In (u, v) (edges_of g) -> In (v, u) (edges_of g) -> u = v.
  Axiom edges_of_nodup : forall {W} (g : graph W), NoDup (edges_of g).
  Axiom wedges_of_spec : forall {W} (g : graph W) u v w,
    In (u, v, w) (wedges_of g) <-> In (u, v) (edges_of g) /\ weight_of g u v = Some w.
End UndirectedSig.

(** The spec's classes, at the operations of [U]: [vertices] is
    [U.vertices_of], [succs] is [U.neighbours_of], [weight] is [U.weight_of],
    and the constructions are [U]'s. As [DirectedInstances] (Directed.v): in a
    module that is not extracted, [Module UI := UndirectedInstances U. Import
    UI.] makes them available there, and not to those who import it.

    There are no law instances: [U.add_edge] adds the edge both ways, which
    the directed laws of [GraphConsLaws] do not allow. UndirectedBuild.v has
    what the constructions do instead. *)
Module UndirectedInstances (U : UndirectedSig).
  #[export] Hint Extern 0 (GraphOps _ (U.graph ?W)) =>
    exact (@Build_GraphOps U.elt (U.graph W) (@U.vertices_of W) (@U.neighbours_of W))
    : typeclass_instances.
  #[export] Hint Extern 0 (Weighted _ _ (U.graph ?W)) => exact (@U.weight_of W) : typeclass_instances.
  #[export] Hint Extern 0 (GraphCons _ (U.graph ?W)) =>
    exact (@Build_GraphCons U.elt (U.graph W) (@U.empty W) (@U.add_vertex W) (@U.add_edge W))
    : typeclass_instances.
  #[export] Hint Extern 0 (WeightedCons _ _ (U.graph ?W)) => exact (@U.add_weight W) : typeclass_instances.
End UndirectedInstances.

(** The undirected graph over [G], which can also be read as a [G.graph]. *)
Module Type UndirectedOf (G : DirectedSig).
  Include UndirectedSig with Definition elt := G.elt.

  Parameter to_directed   : forall {W : Type}, graph W -> G.graph W.

  Axiom to_directed_inv    : forall {W} (g : graph W), G.inv (to_directed g).
  Axiom to_directed_vertex : forall {W} (g : graph W) v,
    G.has_vertex (to_directed g) v = has_vertex g v.
  Axiom to_directed_edge   : forall {W} (g : graph W) u v,
    G.has_edge (to_directed g) u v = has_edge g u v.
  Axiom to_directed_weight : forall {W} (g : graph W) u v,
    G.weight_of (to_directed g) u v = weight_of g u v.
End UndirectedOf.

(** ** The construction *)

(** What [Make] and [MakeOrd] share: everything but [edges_of] and
    [wedges_of]. Use those, not this. *)
Module Core (G : DirectedSig).

  (* The spec's instances for [G]. As hints, they leave nothing behind in the
     extracted code. They are [DirectedInstances G] (Directed.v), written out
     because this module is extracted: see there. *)
  #[local] Hint Extern 0 (GraphOps _ (G.graph ?W)) =>
    exact (@Build_GraphOps G.elt (G.graph W) (@G.vertices_of W) (@G.succs_of W)) : typeclass_instances.
  #[local] Hint Extern 0 (GraphCons _ (G.graph ?W)) =>
    exact (@Build_GraphCons G.elt (G.graph W) (@G.empty W) (@G.add_vertex W) (@G.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (GraphWf (G.graph ?W)) => exact (@G.inv W) : typeclass_instances.
  #[local] Hint Extern 0 (Weighted _ _ (G.graph ?W)) => exact (@G.weight_of W) : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (G.graph ?W)) => exact (@G.add_weight W) : typeclass_instances.
  #[local] Hint Extern 0 (GraphRemove _ (G.graph ?W)) => exact (@G.remove_vertex W) : typeclass_instances.
  #[local] Hint Extern 0 (GraphRemoveEdge _ (G.graph ?W)) => exact (@G.remove_edge W) : typeclass_instances.
  #[local] Hint Extern 0 (DecEq G.elt) => exact G.eq_dec : typeclass_instances.
  #[local] Existing Instances G.laws G.weighted_laws G.cons_laws G.weighted_cons_laws
    G.remove_laws G.weighted_remove_laws G.remove_edge_laws G.weighted_remove_edge_laws.

  (** [d] is well formed, and symmetric with its weights. *)
  Definition ok {W : Type} (d : G.graph W) : Prop := uok (V := G.elt) (W := W) d.

  (** The directed operations, each edge with its reverse, keep a graph [ok]. *)
  Section Ok.
    Context {W : Type}.
    Implicit Types (d : G.graph W) (u v : G.elt) (w : W).

    Lemma ok_empty : ok (G.empty : G.graph W).
    Proof. exact (uok_empty (V := G.elt) (W := W) (G := G.graph W)). Qed.

    Lemma ok_add_vertex v d : ok d -> ok (G.add_vertex v d).
    Proof. exact (uok_vertex (V := G.elt) (W := W) (G := G.graph W) v d). Qed.

    Lemma ok_add_edge u v d : ok d -> ok (G.add_edge v u (G.add_edge u v d)).
    Proof. exact (uok_edge (V := G.elt) (W := W) (G := G.graph W) u v d). Qed.

    Lemma ok_add_weight w u v d : ok d -> ok (G.add_weight w v u (G.add_weight w u v d)).
    Proof. exact (uok_weight (V := G.elt) (W := W) (G := G.graph W) w u v d). Qed.

    Lemma ok_remove_vertex v d : ok d -> ok (G.remove_vertex v d).
    Proof. exact (uok_remove (V := G.elt) (W := W) (G := G.graph W) v d). Qed.

    Lemma ok_remove_edge u v d : ok d -> ok (G.remove_edge v u (G.remove_edge u v d)).
    Proof. exact (uok_remove_edge (V := G.elt) (W := W) (G := G.graph W) u v d). Qed.
  End Ok.

  (** The vertices. *)
  Definition elt : Type := G.elt.

  (** An undirected graph with edge weights of type [W]. An edge need not have
      a weight. *)
  Definition graph (W : Type) : Type := { d : G.graph W | ok d }.

  Section Ops.
    Context {W : Type}.
    Implicit Types (g : graph W) (u v x y : G.elt) (w : W).

    (** The graph with no vertices. *)
    Definition empty : graph W := exist _ G.empty ok_empty.

    (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, it
        keeps its edges. *)
    Definition add_vertex v g : graph W :=
      exist _ (G.add_vertex v (proj1_sig g)) (ok_add_vertex v _ (proj2_sig g)).

    (** [add_edge u v g]: [g] with an edge between [u] and [v]. If [u] or [v] is
        not a vertex, nothing is added. A new edge has no weight; an existing
        one keeps its own. *)
    Definition add_edge u v g : graph W :=
      exist _ (G.add_edge v u (G.add_edge u v (proj1_sig g))) (ok_add_edge u v _ (proj2_sig g)).

    (** [add_weight w u v g]: [g] with an edge of weight [w] between [u] and
        [v], replacing any weight it had. If [u] or [v] is not a vertex,
        nothing is added. *)
    Definition add_weight w u v g : graph W :=
      exist _ (G.add_weight w v u (G.add_weight w u v (proj1_sig g)))
              (ok_add_weight w u v _ (proj2_sig g)).

    (** [remove_vertex v g]: [g] without [v] and every edge that touches it. If
        [v] is not a vertex, nothing is removed. *)
    Definition remove_vertex v g : graph W :=
      exist _ (G.remove_vertex v (proj1_sig g)) (ok_remove_vertex v _ (proj2_sig g)).

    (** [remove_edge u v g]: [g] without the edge between [u] and [v], and
        without its weight. The vertices stay. If there is no such edge,
        nothing is removed. *)
    Definition remove_edge u v g : graph W :=
      exist _ (G.remove_edge v u (G.remove_edge u v (proj1_sig g)))
              (ok_remove_edge u v _ (proj2_sig g)).

    (** [has_vertex g v]: whether [v] is a vertex. *)
    Definition has_vertex g v : bool := G.has_vertex (proj1_sig g) v.

    (** [has_edge g u v]: whether there is an edge between [u] and [v]. *)
    Definition has_edge g u v : bool := G.has_edge (proj1_sig g) u v.

    (** [weight_of g u v]: the weight of the edge between [u] and [v]; [None] if
        it has no weight or there is no such edge. *)
    Definition weight_of g u v : option W := G.weight_of (proj1_sig g) u v.

    (** The vertices, each once, in the order of [G.vertices_of]. *)
    Definition vertices_of g : list G.elt := G.vertices_of (proj1_sig g).

    (** [neighbours_of g u]: the vertices that share an edge with [u], each
        once, in the order of [G.succs_of]; [[]] if [u] is not a vertex. [u]
        itself is one of them if it has an edge to itself. *)
    Definition neighbours_of g u : list G.elt :=
      if has_vertex g u then G.succs_of (proj1_sig g) u else [].

    (* the edges that touch [vs], each once: removing a vertex when its edges
       are listed leaves no edge to list from the other end *)
    Fixpoint edges_from (vs : list G.elt) (d : G.graph W) : list (G.elt * G.elt) :=
      match vs with
      | []      => []
      | u :: vs => map (fun v => (u, v)) (G.succs_of d u) ++ edges_from vs (G.remove_vertex u d)
      end.

    (* [weighted g es]: the edges [es] with their weights in [g]; those
       without one are left out *)
    Definition weighted g (es : list (G.elt * G.elt)) : list (G.elt * G.elt * W) :=
      flat_map (fun e => match weight_of g (fst e) (snd e) with
                         | Some w => [(e, w)]
                         | None   => []
                         end) es.

    (** The same graph as a directed one, with both arcs of every edge. It costs
        nothing. Use it to read the graph with functions on [G], not to change
        it: the result is a [G.graph] and there is no way back. *)
    Definition to_directed g : G.graph W := proj1_sig g.

    (** *** Proofs *)

    Lemma good g : ok (proj1_sig g).
    Proof. exact (proj2_sig g). Qed.

    Lemma good_wf g : wf (proj1_sig g).
    Proof. exact (proj1 (good g)). Qed.

    Lemma good_sym g : undirected (proj1_sig g).
    Proof. exact (proj1 (proj2 (good g))). Qed.

    Lemma hv_iff g v : has_vertex g v = true <-> vertex (proj1_sig g) v.
    Proof. apply G.has_vertex_spec. Qed.

    Lemma he_iff g u v : has_edge g u v = true <-> edge (proj1_sig g) u v.
    Proof. apply G.has_edge_spec. Qed.

    Lemma has_edge_sym g u v : has_edge g u v = has_edge g v u.
    Proof. apply eq_iff_eq_true. rewrite !he_iff. apply undirected_iff, good_sym. Qed.

    Lemma weight_of_sym g u v : weight_of g u v = weight_of g v u.
    Proof. exact (proj2 (proj2 (good g)) u v). Qed.

    Lemma has_edge_vertex g u v :
      has_edge g u v = true -> has_vertex g u = true /\ has_vertex g v = true.
    Proof.
      rewrite he_iff, !hv_iff. intro He.
      split; [exact (edge_vertex_l _ _ _ He) | exact (edge_vertex_r _ _ _ (good_wf g) He)].
    Qed.

    Lemma weight_of_edge g u v w : weight_of g u v = Some w -> has_edge g u v = true.
    Proof. rewrite he_iff. apply (weight_edge (proj1_sig g)), good_wf. Qed.

    Lemma has_vertex_empty v : has_vertex empty v = false.
    Proof.
      apply not_true_iff_false. rewrite hv_iff.
      exact (vertex_gc_empty (G := G.graph W) v).
    Qed.

    Lemma has_vertex_add_vertex g v x :
      has_vertex (add_vertex v g) x = true <-> has_vertex g x = true \/ x = v.
    Proof. rewrite !hv_iff. exact (vertex_gc_vertex _ v x (good_wf g)). Qed.

    Lemma has_edge_add_vertex g v x y : has_edge (add_vertex v g) x y = has_edge g x y.
    Proof.
      apply eq_iff_eq_true. rewrite !he_iff. exact (edge_gc_vertex _ v x y (good_wf g)).
    Qed.

    Lemma weight_of_add_vertex g v x y : weight_of (add_vertex v g) x y = weight_of g x y.
    Proof. exact (weight_gc_vertex _ v x y (good_wf g)). Qed.

    Lemma has_vertex_add_edge g u v x : has_vertex (add_edge u v g) x = has_vertex g x.
    Proof.
      apply eq_iff_eq_true. rewrite !hv_iff. exact (vertex_gc_uedge _ u v x (good_wf g)).
    Qed.

    Lemma has_edge_add_edge g u v x y :
      has_edge (add_edge u v g) x y = true <->
      has_edge g x y = true \/
      ((x = u /\ y = v \/ x = v /\ y = u) /\ has_vertex g u = true /\ has_vertex g v = true).
    Proof. rewrite !he_iff, !hv_iff. exact (edge_gc_uedge _ u v x y (good_wf g)). Qed.

    Lemma weight_of_add_edge g u v x y : weight_of (add_edge u v g) x y = weight_of g x y.
    Proof. exact (weight_gc_uedge _ u v x y (good_wf g)). Qed.

    Lemma has_vertex_add_weight g w u v x : has_vertex (add_weight w u v g) x = has_vertex g x.
    Proof.
      apply eq_iff_eq_true. rewrite !hv_iff. exact (vertex_gc_uweight _ w u v x (good_wf g)).
    Qed.

    Lemma has_edge_add_weight g w u v x y :
      has_edge (add_weight w u v g) x y = true <->
      has_edge g x y = true \/
      ((x = u /\ y = v \/ x = v /\ y = u) /\ has_vertex g u = true /\ has_vertex g v = true).
    Proof. rewrite !he_iff, !hv_iff. exact (edge_gc_uweight _ w u v x y (good_wf g)). Qed.

    Lemma weight_of_add_weight g w u v :
      has_vertex g u = true -> has_vertex g v = true ->
      weight_of (add_weight w u v g) u v = Some w.
    Proof.
      rewrite !hv_iff. intros Hu Hv.
      exact (weight_gc_uweight_hit _ w u v u v (good_wf g)
               (conj (or_introl (conj eq_refl eq_refl)) (conj Hu Hv))).
    Qed.

    Lemma weight_of_add_weight_other g w u v x y :
      ~ (x = u /\ y = v \/ x = v /\ y = u) ->
      weight_of (add_weight w u v g) x y = weight_of g x y.
    Proof.
      intro Hn. apply (weight_gc_uweight_miss _ w u v x y (good_wf g)).
      intros [Hxy _]. exact (Hn Hxy).
    Qed.

    Lemma has_vertex_remove_vertex g v x :
      has_vertex (remove_vertex v g) x = true <-> has_vertex g x = true /\ x <> v.
    Proof. rewrite !hv_iff. exact (vertex_gr_vertex _ v x (good_wf g)). Qed.

    Lemma has_edge_remove_vertex g v x y :
      has_edge (remove_vertex v g) x y = true <-> has_edge g x y = true /\ x <> v /\ y <> v.
    Proof. rewrite !he_iff. exact (edge_gr_vertex _ v x y (good_wf g)). Qed.

    Lemma weight_of_remove_vertex g v x y :
      x <> v -> y <> v -> weight_of (remove_vertex v g) x y = weight_of g x y.
    Proof. exact (weight_gr_vertex _ v x y (good_wf g)). Qed.

    Lemma has_vertex_remove_edge g u v x : has_vertex (remove_edge u v g) x = has_vertex g x.
    Proof.
      apply eq_iff_eq_true. rewrite !hv_iff. exact (vertex_gr_uedge _ u v x (good_wf g)).
    Qed.

    Lemma has_edge_remove_edge g u v x y :
      has_edge (remove_edge u v g) x y = true <->
      has_edge g x y = true /\ ~ (x = u /\ y = v \/ x = v /\ y = u).
    Proof. rewrite !he_iff. exact (edge_gr_uedge _ u v x y (good_wf g)). Qed.

    Lemma weight_of_remove_edge g u v x y :
      ~ (x = u /\ y = v \/ x = v /\ y = u) ->
      weight_of (remove_edge u v g) x y = weight_of g x y.
    Proof. exact (weight_gr_uedge _ u v x y (good_wf g)). Qed.

    Lemma vertices_of_spec g v : In v (vertices_of g) <-> has_vertex g v = true.
    Proof. symmetry. apply G.has_vertex_spec. Qed.

    Lemma vertices_of_nodup g : NoDup (vertices_of g).
    Proof. exact (vertices_nodup _ (good_wf g)). Qed.

    Lemma neighbours_of_spec g u v : In v (neighbours_of g u) <-> has_edge g u v = true.
    Proof.
      unfold neighbours_of. destruct (has_vertex g u) eqn:Hu.
      - rewrite he_iff. apply hv_iff in Hu.
        split; [intro H; exact (conj Hu H) | intros [_ H]; exact H].
      - split; [contradiction |]. intro He. apply has_edge_vertex in He as [He _]. congruence.
    Qed.

    Lemma neighbours_of_nodup g u : NoDup (neighbours_of g u).
    Proof.
      unfold neighbours_of. destruct (has_vertex g u) eqn:Hu; [| constructor].
      apply hv_iff in Hu. exact (succs_nodup _ u (good_wf g) Hu).
    Qed.

    (** [edges_of] is the spec's [uedges]. *)
    Lemma edges_from_uedges vs (d : G.graph W) : edges_from vs d = uedges_from vs d.
    Proof.
      revert d. induction vs as [| u vs IH]; intro d; [reflexivity |].
      cbn. rewrite IH. reflexivity.
    Qed.

    Lemma all_edges_uedges g : edges_from (vertices_of g) (proj1_sig g) = uedges (proj1_sig g).
    Proof. apply edges_from_uedges. Qed.

    Lemma edges_from_spec g u v :
      has_edge g u v = true <->
      In (u, v) (edges_from (vertices_of g) (proj1_sig g)) \/
      In (v, u) (edges_from (vertices_of g) (proj1_sig g)).
    Proof. rewrite he_iff, all_edges_uedges. exact (in_uedges _ u v (good_wf g) (good_sym g)). Qed.

    Lemma edges_from_once g u v :
      In (u, v) (edges_from (vertices_of g) (proj1_sig g)) ->
      In (v, u) (edges_from (vertices_of g) (proj1_sig g)) -> u = v.
    Proof. rewrite all_edges_uedges. exact (uedges_once _ u v (good_wf g) (good_sym g)). Qed.

    Lemma edges_from_nodup g : NoDup (edges_from (vertices_of g) (proj1_sig g)).
    Proof. rewrite all_edges_uedges. exact (uedges_nodup _ (good_wf g) (good_sym g)). Qed.

    Lemma in_weighted g es u v w :
      In (u, v, w) (weighted g es) <-> In (u, v) es /\ weight_of g u v = Some w.
    Proof.
      unfold weighted. rewrite in_flat_map. split.
      - intros [[a b] [Hin Hw]]. cbn [fst snd] in Hw.
        destruct (weight_of g a b) as [w'|] eqn:E; [| contradiction].
        destruct Hw as [Hw | []]. injection Hw as -> -> ->. split; assumption.
      - intros [Hin Hw]. exists (u, v). split; [exact Hin |].
        cbn [fst snd]. rewrite Hw. left. reflexivity.
    Qed.

    Lemma to_directed_inv g : G.inv (to_directed g).
    Proof. exact (good_wf g). Qed.

    Lemma to_directed_vertex g v : G.has_vertex (to_directed g) v = has_vertex g v.
    Proof. reflexivity. Qed.

    Lemma to_directed_edge g u v : G.has_edge (to_directed g) u v = has_edge g u v.
    Proof. reflexivity. Qed.

    Lemma to_directed_weight g u v : G.weight_of (to_directed g) u v = weight_of g u v.
    Proof. reflexivity. Qed.
  End Ops.
End Core.

(** The undirected graph over the directed graph [G]. Build one from [empty]
    with [add_vertex], [add_edge], [add_weight], [remove_vertex] and
    [remove_edge].

    An edge has no direction: [add_edge u v] and [add_edge v u] do the same,
    and so do [remove_edge u v] and [remove_edge v u]. Inside, each edge is
    kept as two arcs, so adding or removing one costs twice what it does in
    [G].

    The type [graph] is abstract, so a directed graph is never mistaken for
    an undirected one; [to_directed] goes the other way.

    Usage, from OCaml:
[[
      (* the usual way: over adjacency sets, from one order *)
      module Roads = Ordgraph.Make_undirected (String)

      (* over another directed graph *)
      module Arc_roads = Ugraph.Make (Arcgraph.Make (String))

      let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let w = Roads.weight_of r "b" "a"  (* Some 3 *)
]]
*)
Module Make (G : DirectedSig) : UndirectedOf G.
  Include Core G.

  Section Edges.
    Context {W : Type}.
    Implicit Types (g : graph W) (u v : G.elt) (w : W).

    (** The edges, each once and in one direction only: the edge between [u] and
        [v] is listed as [(u, v)] or as [(v, u)], from whichever comes first
        in [vertices_of]. To list each edge once, it removes the vertices one
        by one from a copy as it goes, so it costs more than [G] listing its
        arcs: see [MakeOrd] for one pass. *)
    Definition edges_of g : list (G.elt * G.elt) := edges_from (vertices_of g) (proj1_sig g).

    (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
        without a weight are left out. *)
    Definition wedges_of g : list (G.elt * G.elt * W) := weighted g (edges_of g).

    Lemma edges_of_spec g u v :
      has_edge g u v = true <-> In (u, v) (edges_of g) \/ In (v, u) (edges_of g).
    Proof. exact (edges_from_spec g u v). Qed.

    Lemma edges_of_once g u v : In (u, v) (edges_of g) -> In (v, u) (edges_of g) -> u = v.
    Proof. exact (edges_from_once g u v). Qed.

    Lemma edges_of_nodup g : NoDup (edges_of g).
    Proof. exact (edges_from_nodup g). Qed.

    Lemma wedges_of_spec g u v w :
      In (u, v, w) (wedges_of g) <-> In (u, v) (edges_of g) /\ weight_of g u v = Some w.
    Proof. exact (in_weighted g (edges_of g) u v w). Qed.
  End Edges.
End Make.

(** The undirected graph over [G], as [Make], with the vertices ordered by
    [O]: [edges_of] lists each edge once, from its smaller end, in one pass
    over the arcs. Usage, from OCaml:
[[
      (* what Ordgraph.Make_undirected (String) is *)
      module Roads = Ugraph.MakeOrd (Ordgraph.Make_ord (String)) (Ordgraph.Leb (String))
]]
*)
Module MakeOrd (G : DirectedSig) (O : LawfulOrderSig with Definition t := G.elt) : UndirectedOf G.
  Include Core G.

  Section Edges.
    Context {W : Type}.
    Implicit Types (g : graph W) (u v : G.elt) (w : W).

    (* the edges that [edges_of] lists from [u]: to its neighbours from [u] up *)
    Definition edges_at g u : list (G.elt * G.elt) :=
      map (fun v => (u, v)) (filter (O.leb u) (neighbours_of g u)).

    (** The edges, each once and in one direction only: the edge between [u] and
        [v] is listed as [(u, v)] if [O.leb u v], and as [(v, u)] if not, in
        the order of [vertices_of] and then of [neighbours_of]. *)
    Definition edges_of g : list (G.elt * G.elt) := flat_map (edges_at g) (vertices_of g).

    (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
        without a weight are left out. *)
    Definition wedges_of g : list (G.elt * G.elt * W) := weighted g (edges_of g).

    Lemma in_edges g u v : In (u, v) (edges_of g) <-> has_edge g u v = true /\ O.leb u v = true.
    Proof.
      unfold edges_of, edges_at. rewrite in_flat_map. split.
      - intros [x [_ Hin]]. apply in_map_iff in Hin as [y [E Hy]]. inversion E; subst.
        apply filter_In in Hy as [Hy Hl]. split; [apply neighbours_of_spec, Hy | exact Hl].
      - intros [He Hl]. exists u. split.
        + apply vertices_of_spec. exact (proj1 (has_edge_vertex g u v He)).
        + apply in_map_iff. exists v. split; [reflexivity |].
          apply filter_In. split; [apply neighbours_of_spec, He | exact Hl].
    Qed.

    Lemma edges_of_spec g u v :
      has_edge g u v = true <-> In (u, v) (edges_of g) \/ In (v, u) (edges_of g).
    Proof.
      rewrite !in_edges. split.
      - intro He. destruct (O.leb_total u v) as [L | L]; [left | right]; (split; [| exact L]).
        + exact He.
        + rewrite has_edge_sym. exact He.
      - intros [[He _] | [He _]]; [exact He | rewrite has_edge_sym; exact He].
    Qed.

    Lemma edges_of_once g u v : In (u, v) (edges_of g) -> In (v, u) (edges_of g) -> u = v.
    Proof. rewrite !in_edges. intros [_ L1] [_ L2]. exact (O.leb_antisym u v L1 L2). Qed.

    Lemma pairs_nodup (x : G.elt) (l : list G.elt) : NoDup l -> NoDup (map (fun v => (x, v)) l).
    Proof.
      induction 1 as [| y l Hy _ IH]; cbn; constructor; [| exact IH].
      intro Hin. apply in_map_iff in Hin as [z [E Hz]]. inversion E; subst. contradiction.
    Qed.

    Lemma edges_of_nodup g : NoDup (edges_of g).
    Proof.
      unfold edges_of. pose proof (vertices_of_nodup g) as N.
      induction (vertices_of g) as [| x vs IH]; cbn; [constructor |].
      inversion N as [| ? ? Hx Nvs]; subst.
      apply NoDup_app; [| exact (IH Nvs) |].
      - apply pairs_nodup, NoDup_filter, neighbours_of_nodup.
      - intros [a b] H1 H2. unfold edges_at in H1.
        apply in_map_iff in H1 as [? [E _]]. inversion E; subst.
        apply in_flat_map in H2 as [y [Hy H2]]. unfold edges_at in H2.
        apply in_map_iff in H2 as [? [E' _]]. inversion E'; subst. contradiction.
    Qed.

    Lemma wedges_of_spec g u v w :
      In (u, v, w) (wedges_of g) <-> In (u, v) (edges_of g) /\ weight_of g u v = Some w.
    Proof. exact (in_weighted g (edges_of g) u v w). Qed.
  End Edges.
End MakeOrd.
