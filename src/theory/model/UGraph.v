(** * Undirected graphs, over any directed one

    [Make] turns a lawful directed graph into an undirected one, so that
    each directed model gives an undirected one with nothing proved twice:
    - [Make (AdjGraph.Make S M)]: adjacency sets;
    - [Make (ArcGraph.Make K)]: arc lists, the reference model.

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

(** ** Interfaces *)

(** A directed graph: what [Make] needs of one. [Adjgraph.Make],
    [Arcgraph.Make] and [Ordgraph.Make_ord] all provide it. Its operations
    are specified by the laws of the spec, which those graphs are proved to
    satisfy. *)
Module Type DirectedSig.
  (** The vertices. *)
  Parameter elt : Type.
  (** A graph with edge weights of the type it is given. *)
  Parameter graph : Type -> Type.

  (** Equality of vertices. *)
  Parameter eq_dec : forall x y : elt, {x = y} + {x <> y}.

  (** The graph with no vertices. *)
  Parameter empty         : forall {W : Type}, graph W.
  (** [add_vertex v g]: [g] with the vertex [v]. *)
  Parameter add_vertex    : forall {W : Type}, elt -> graph W -> graph W.
  (** [add_edge u v g]: [g] with the edge [u -> v], if both are vertices. *)
  Parameter add_edge      : forall {W : Type}, elt -> elt -> graph W -> graph W.
  (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w], if both
      are vertices. *)
  Parameter add_weight    : forall {W : Type}, W -> elt -> elt -> graph W -> graph W.
  (** [remove_vertex v g]: [g] without [v] and its edges. *)
  Parameter remove_vertex : forall {W : Type}, elt -> graph W -> graph W.
  (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. *)
  Parameter remove_edge   : forall {W : Type}, elt -> elt -> graph W -> graph W.

  (** [has_vertex g v]: whether [v] is a vertex. *)
  Parameter has_vertex  : forall {W : Type}, graph W -> elt -> bool.
  (** [has_edge g u v]: whether [u -> v] is an edge. *)
  Parameter has_edge    : forall {W : Type}, graph W -> elt -> elt -> bool.
  (** The vertices, each once. *)
  Parameter vertices_of : forall {W : Type}, graph W -> list elt.
  (** [succs_of g u]: the successors of [u], each once. *)
  Parameter succs_of    : forall {W : Type}, graph W -> elt -> list elt.
  (** [weight_of g u v]: the weight of [u -> v], if it has one. *)
  Parameter weight_of   : forall {W : Type}, graph W -> elt -> elt -> option W.

  Parameter inv : forall {W : Type}, graph W -> Prop.

  Axiom has_vertex_spec : forall {W} (g : graph W) v,
    has_vertex g v = true <-> In v (vertices_of g).
  Axiom has_edge_spec : forall {W} (g : graph W) u v,
    has_edge g u v = true <-> In u (vertices_of g) /\ In v (succs_of g u).

  (* the spec's classes, at the operations above *)
  #[local] Notation ops W   := (@Build_GraphOps elt (graph W) (@vertices_of W) (@succs_of W)).
  #[local] Notation gcons W :=
    (@Build_GraphCons elt (graph W) (@empty W) (@add_vertex W) (@add_edge W)).

  Axiom laws : forall {W}, @GraphLaws elt (graph W) (ops W) (@inv W).
  Axiom weighted_laws : forall {W},
    @WeightedLaws elt W (graph W) (ops W) (@inv W) (@weight_of W).
  Axiom cons_laws : forall {W},
    @GraphConsLaws elt (graph W) (ops W) (@inv W) (gcons W).
  Axiom weighted_cons_laws : forall {W},
    @WeightedConsLaws elt W (graph W) (ops W) (@inv W) (@weight_of W) (gcons W) (@add_weight W).
  Axiom remove_laws : forall {W},
    @GraphRemoveLaws elt (graph W) (ops W) (@inv W) (@remove_vertex W).
  Axiom weighted_remove_laws : forall {W},
    @WeightedRemoveLaws elt W (graph W) (ops W) (@inv W) (@weight_of W) (@remove_vertex W).
  Axiom remove_edge_laws : forall {W},
    @GraphRemoveEdgeLaws elt (graph W) (ops W) (@inv W) (@remove_edge W).
  Axiom weighted_remove_edge_laws : forall {W},
    @WeightedRemoveEdgeLaws elt W (graph W) (ops W) (@inv W) (@weight_of W) (@remove_edge W).
End DirectedSig.

(** The undirected graph over [G]: the operations, and laws that determine
    what each one reads. They hold of every [graph]: there is no invariant to
    ask for, as the type has no graph that breaks it. *)
Module Type UndirectedOf (G : DirectedSig).
  Definition elt : Type := G.elt.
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
  Parameter to_directed   : forall {W : Type}, graph W -> G.graph W.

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

  (** *** The directed graph underneath *)

  Axiom to_directed_inv    : forall {W} (g : graph W), G.inv (to_directed g).
  Axiom to_directed_vertex : forall {W} (g : graph W) v,
    G.has_vertex (to_directed g) v = has_vertex g v.
  Axiom to_directed_edge   : forall {W} (g : graph W) u v,
    G.has_edge (to_directed g) u v = has_edge g u v.
  Axiom to_directed_weight : forall {W} (g : graph W) u v,
    G.weight_of (to_directed g) u v = weight_of g u v.
End UndirectedOf.

(** ** The construction *)

(** The undirected graph over the directed graph [G]. Build one from [empty]
    with [add_vertex], [add_edge], [add_weight], [remove_vertex] and
    [remove_edge].

    An edge has no direction: [add_edge u v] and [add_edge v u] do the same,
    and so do [remove_edge u v] and [remove_edge v u]. Inside, each edge is
    kept as two arcs, so adding or removing one costs twice what it does in
    [G].

    The type [graph] is abstract, so a directed graph is never mistaken for
    an undirected one; [to_directed] goes the other way. *)
Module Make (G : DirectedSig) : UndirectedOf G.

  (* The spec's instances for [G]. As hints, they leave nothing behind in the
     extracted code. *)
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

    (** The edges, each once and in one direction only: the edge between [u] and
        [v] is listed as [(u, v)] or as [(v, u)], from whichever comes first
        in [vertices_of]. To list each edge once, it removes the vertices one
        by one from a copy as it goes, so it costs more than [G] listing its
        arcs. *)
    Definition edges_of g : list (G.elt * G.elt) := edges_from (vertices_of g) (proj1_sig g).

    (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
        without a weight are left out. *)
    Definition wedges_of g : list (G.elt * G.elt * W) :=
      flat_map (fun e => match weight_of g (fst e) (snd e) with
                         | Some w => [(e, w)]
                         | None   => []
                         end) (edges_of g).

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

    Lemma edges_of_uedges g : edges_of g = uedges (proj1_sig g).
    Proof. apply edges_from_uedges. Qed.

    Lemma edges_of_spec g u v :
      has_edge g u v = true <-> In (u, v) (edges_of g) \/ In (v, u) (edges_of g).
    Proof. rewrite he_iff, edges_of_uedges. exact (in_uedges _ u v (good_wf g) (good_sym g)). Qed.

    Lemma edges_of_once g u v : In (u, v) (edges_of g) -> In (v, u) (edges_of g) -> u = v.
    Proof. rewrite edges_of_uedges. exact (uedges_once _ u v (good_wf g) (good_sym g)). Qed.

    Lemma edges_of_nodup g : NoDup (edges_of g).
    Proof. rewrite edges_of_uedges. exact (uedges_nodup _ (good_wf g) (good_sym g)). Qed.

    Lemma wedges_of_spec g u v w :
      In (u, v, w) (wedges_of g) <-> In (u, v) (edges_of g) /\ weight_of g u v = Some w.
    Proof.
      unfold wedges_of. rewrite in_flat_map. split.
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
End Make.
