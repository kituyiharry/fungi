(** * The interface of a directed graph

    What every directed model provides, for the functors that take any of
    them: [UGraph.Make], the undirected graph over one, and [AdjArc.Make], the
    conversions between two. *)

From Stdlib Require Import List.
From Fungi.spec Require Import Graph GraphCons GraphWeight.

(** A directed graph. [Adjgraph.Make], [Arcgraph.Make] and
    [Ordgraph.Make_ord] all provide one. Its operations are specified by the
    laws of the spec, which those graphs are proved to satisfy. *)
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

(** The spec's classes, at the operations of [G], and its laws, as instances.
    In a module that is not extracted, [Module I := DirectedInstances G.
    Import I.] makes them available there, and not to those who import it.

    A module that is extracted declares them [#[local]] instead (UGraph.Make,
    AdjArc.Make, GraphMatrix.Conversions): applying this functor would leave
    an empty module in the OCaml, and [Include] would hand the hints on to
    every module that imports it. *)
Module DirectedInstances (G : DirectedSig).
  #[export] Hint Extern 0 (GraphOps _ (G.graph ?W)) =>
    exact (@Build_GraphOps G.elt (G.graph W) (@G.vertices_of W) (@G.succs_of W)) : typeclass_instances.
  #[export] Hint Extern 0 (GraphCons _ (G.graph ?W)) =>
    exact (@Build_GraphCons G.elt (G.graph W) (@G.empty W) (@G.add_vertex W) (@G.add_edge W))
    : typeclass_instances.
  #[export] Hint Extern 0 (GraphWf (G.graph ?W)) => exact (@G.inv W) : typeclass_instances.
  #[export] Hint Extern 0 (Weighted _ _ (G.graph ?W)) => exact (@G.weight_of W) : typeclass_instances.
  #[export] Hint Extern 0 (WeightedCons _ _ (G.graph ?W)) => exact (@G.add_weight W) : typeclass_instances.
  #[export] Hint Extern 0 (GraphRemove _ (G.graph ?W)) => exact (@G.remove_vertex W) : typeclass_instances.
  #[export] Hint Extern 0 (GraphRemoveEdge _ (G.graph ?W)) => exact (@G.remove_edge W) : typeclass_instances.
  #[export] Existing Instances G.laws G.weighted_laws G.cons_laws G.weighted_cons_laws
    G.remove_laws G.weighted_remove_laws G.remove_edge_laws G.weighted_remove_edge_laws.
End DirectedInstances.
