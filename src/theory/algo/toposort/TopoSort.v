(** * Topological sort

    A topological order of a directed graph lists each of its vertices once,
    with every edge going forward: if there is an edge [u -> v], [u] comes
    before [v]. A graph has one exactly when it has no cycle, when it is a
    DAG.

    - [topo_order g l]: [l] is a topological order of [g], with [forward]
      from Cycle.v.
    - [Order] is the sort. It is the search of FindCycle.v, which lists each
      vertex when everything after it is listed, the order of
      [Graph.toposort]. If the search finds a cycle, that cycle shows that
      there is no order.
    - [TopoSort] runs it on any graph that has the view of View.v. Its
      [toposort] gives an order, or a cycle.

    What is proved, for every well-formed graph of any lawful representation,
    with [cycle] and [acyclic] from Cycle.v:
    - [topo_order_acyclic]: a graph with a topological order is a DAG;
    - [forward_reaches]: in a topological order, every vertex that can be
      reached from [x] comes after [x];
    - [toposort_sorted] and [toposort_cycle]: the sort gives a topological
      order, or a cycle;
    - [order_sound], [order_none] and [order_spec]: the same, for [order],
      which gives the order alone;
    - [dag_iff_order]: so a graph is a DAG exactly when it has a topological
      order.

    [TopoSortLaws] states these for the extracted functions.

    The order follows the arcs of the view. An undirected graph holds each
    edge as two arcs, one each way, so one with an edge has no order: its
    [toposort] gives a cycle of two vertices, the two ends of an edge. *)

From Stdlib Require Import List Relation_Operators.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphEquiv.
From Fungi.model Require Import Sigs View.
From Fungi.algo.acyclic Require Export Cycle.
From Fungi.algo.acyclic Require FindCycle.

(** ** Topological orders *)

Section Orders.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (g : G) (x y : V) (l : list V).

  (** [topo_order g l]: [l] lists each vertex of [g] once, and every edge
      goes forward. *)
  Definition topo_order g l : Prop :=
    NoDup l /\ (forall x, vertex g x <-> In x l) /\ forward g l.

  (** Whatever can be reached from [x] comes after it. *)
  Lemma forward_reaches g l : forward g l ->
    forall l1 x l2, l = l1 ++ x :: l2 -> forall y, clos_trans V (edge g) x y -> In y l2.
  Proof.
    intros Hf l1 x l2 E y Hr. revert l1 l2 E.
    induction Hr as [x y He | x z y _ IH1 _ IH2]; intros l1 l2 E.
    - exact (Hf l1 x l2 E y He).
    - destruct (in_split _ _ (IH1 l1 l2 E)) as (a & b & ->).
      assert (In y b) by (apply (IH2 (l1 ++ x :: a)); rewrite E, <- app_assoc; reflexivity).
      apply in_app_iff. right. right. assumption.
  Qed.

  (** The first vertex of a walk is a vertex. *)
  Lemma reaches_vertex g x y : clos_trans V (edge g) x y -> vertex g x.
  Proof. induction 1 as [x y He | x z y _ IH _ _]; [exact (proj1 He) | exact IH]. Qed.

  (** A graph with a topological order is a DAG. *)
  Theorem topo_order_acyclic {dec : DecEq V} g l : topo_order g l -> acyclic OneWay g.
  Proof.
    intros (Hn & Hv & Hf). apply acyclic_reaches. intros x Hr.
    pose proof (reaches_vertex g x x Hr) as Hx.
    apply Hv, in_split in Hx as (l1 & l2 & E).
    pose proof (forward_reaches g l Hf l1 x l2 E x Hr) as Hin.
    rewrite E in Hn. apply (NoDup_remove_2 _ _ _ Hn), in_app_iff. now right.
  Qed.

End Orders.

(** It does not matter how the graph is stored. *)
Theorem topo_order_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
  (g1 : G1) (g2 : G2) (l : list V) :
  gequiv g1 g2 -> topo_order g1 l <-> topo_order g2 l.
Proof.
  intros [Hv He]. unfold topo_order, forward.
  split; intros (Hn & Hl & Hf); (split; [exact Hn | split]).
  - intro x. rewrite <- Hv. apply Hl.
  - intros l1 x l2 E y Hy. apply (Hf l1 x l2 E y), He, Hy.
  - intro x. rewrite Hv. apply Hl.
  - intros l1 x l2 E y Hy. apply (Hf l1 x l2 E y), He, Hy.
Qed.

(** ** The sort *)

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** What the sort gives: a topological order, or a cycle, which shows that
    there is none. *)
Inductive sorting (V : Type) : Type :=
| Sorted (order : list V)
| Cyclic (cycle : list V).
Arguments Sorted {V}.
Arguments Cyclic {V}.

(** The sort, with sets [S] of vertices. *)
Module Order (S : SetSig).
  Module Run := FindCycle.Search S.

  (** [sort vs succs]: a topological order of the graph with the vertices
      [vs] and the successors [succs], or a cycle of it. *)
  Definition sort (vs : list S.elt) (succs : S.elt -> list S.elt) : sorting S.elt :=
    match Run.run OneWay vs succs with
    | FindCycle.Found c   => Cyclic c
    | FindCycle.Clear _ l => Sorted l
    end.
End Order.

(** ** It is right *)

(** The sort, run on a graph of any lawful representation, and its proof. *)
Module OrderLaws (S : SetSig).
  Include Order S.
  Module Any := FindCycle.SearchLaws S.

  Section Correct.
    Context {G : Type} {dec : DecEq S.elt}
            {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.

    (** A topological order of [g], or a cycle. *)
    Definition toposort (g : G) : sorting S.elt := sort (vertices g) (succs g).

    (** A topological order of [g], if it has one. *)
    Definition order (g : G) : option (list S.elt) :=
      match toposort g with Sorted l => Some l | Cyclic _ => None end.

    Variable (g : G).
    Hypothesis Hwf : wf g.

    (** What the sort gives is a topological order... *)
    Theorem toposort_sorted l : toposort g = Sorted l -> topo_order g l.
    Proof.
      unfold toposort, sort. destruct (Run.run _ _ _) as [c | d l'] eqn:E; [discriminate |].
      intro Es. injection Es as <-.
      destruct (Any.run_clear OneWay g Hwf d l' E) as (Hn & Hv & Hf).
      exact (conj Hn (conj Hv (Hf eq_refl))).
    Qed.

    (** ... or a cycle, which shows that there is none. *)
    Theorem toposort_cycle c : toposort g = Cyclic c -> cycle OneWay g c.
    Proof.
      unfold toposort, sort. destruct (Run.run _ _ _) as [c' | d l] eqn:E; [| discriminate].
      intro Es. injection Es as <-. exact (Any.run_found OneWay g Hwf c' E).
    Qed.

    (** So it gives an order exactly when the graph is a DAG. *)
    Theorem toposort_spec : (exists l, toposort g = Sorted l) <-> acyclic OneWay g.
    Proof.
      split.
      - intros [l E]. exact (topo_order_acyclic g l (toposort_sorted l E)).
      - intro Ha. destruct (toposort g) as [l | c] eqn:E; [now exists l |].
        exfalso. exact (Ha c (toposort_cycle c E)).
    Qed.

    (** What [order] gives is a topological order. *)
    Theorem order_sound l : order g = Some l -> topo_order g l.
    Proof.
      unfold order. destruct (toposort g) eqn:E; [| discriminate].
      intro Es. injection Es as <-. exact (toposort_sorted _ E).
    Qed.

    (** If it gives nothing, the graph has a cycle. *)
    Theorem order_none : order g = None -> ~ acyclic OneWay g.
    Proof.
      unfold order. destruct (toposort g) as [l | c] eqn:E; [discriminate |].
      intros _ Ha. exact (Ha c (toposort_cycle c E)).
    Qed.

    (** It gives an order exactly when the graph is a DAG. *)
    Theorem order_spec : (exists l, order g = Some l) <-> acyclic OneWay g.
    Proof.
      rewrite <- toposort_spec. unfold order.
      destruct (toposort g) as [l | c]; split; intros [l' E]; try discriminate.
      - now exists l.
      - now exists l.
    Qed.

    (** So a graph is a DAG exactly when it has a topological order. *)
    Theorem dag_iff_order : acyclic OneWay g <-> exists l, topo_order g l.
    Proof.
      split.
      - intro Ha. apply toposort_spec in Ha as [l E]. exists l. exact (toposort_sorted l E).
      - intros [l Hl]. exact (topo_order_acyclic g l Hl).
    Qed.
  End Correct.
End OrderLaws.

(** ** Over a view of the graph *)

(** Sorting the graph [G], with sets [S] of its vertices. From OCaml, use
    [Toposort.Make], which makes the sets from the order in the view. *)
Module TopoSort (S : SetSig) (G : ViewSig with Definition elt := S.elt).
  Module Run := Order S.

  (** [toposort g]: [Sorted l], with [l] the vertices of [g], each once, with
      every edge going from a vertex to one after it; or [Cyclic c], with [c]
      the vertices of a cycle of [g], following its arcs, in order, each once.
      The order is that of a depth-first search, through the vertices of [g]
      in the order of the view, each listed when all its successors are. An
      undirected graph with an edge has the cycle [[u; v]], one edge both
      ways. *)
  Definition toposort {W : Type} (g : G.graph W) : sorting S.elt :=
    Run.sort (G.vertices_of g) (G.succs_of g).

  (** [order g]: the order of [toposort g]; [None] if [g] has a cycle. *)
  Definition order {W : Type} (g : G.graph W) : option (list S.elt) :=
    match toposort g with Sorted l => Some l | Cyclic _ => None end.

  (** [is_dag g]: whether [g] has no cycle, following its arcs. *)
  Definition is_dag {W : Type} (g : G.graph W) : bool :=
    match toposort g with Sorted _ => true | Cyclic _ => false end.
End TopoSort.

(** The extracted functions are right, for every graph that keeps the laws of
    the view. [DirectedView] and [UndirectedView] give one for each model. *)
Module TopoSortLaws (S : SetSig) (G : LawfulViewSig with Definition elt := S.elt).
  Include TopoSort S G.
  Module Any := OrderLaws S.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.
  Module SF := SetFacts S.

  (** The sets tell vertices apart, so the view need not. *)
  #[local] Instance eq_dec : DecEq S.elt := SF.eq_dec.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (l c : list S.elt).

    (** [toposort] gives a topological order... *)
    Theorem toposort_sorted g l : G.inv g -> toposort g = Sorted l -> topo_order g l.
    Proof. exact (fun Hwf => Any.toposort_sorted g Hwf l). Qed.

    (** ... or a cycle, which shows that there is none. *)
    Theorem toposort_cycle g c : G.inv g -> toposort g = Cyclic c -> cycle OneWay g c.
    Proof. exact (fun Hwf => Any.toposort_cycle g Hwf c). Qed.

    (** So it gives an order exactly when the graph is a DAG. *)
    Theorem toposort_spec g : G.inv g ->
      (exists l, toposort g = Sorted l) <-> acyclic OneWay g.
    Proof. exact (fun Hwf => Any.toposort_spec g Hwf). Qed.

    (** What [order] gives is a topological order. *)
    Theorem order_sound g l : G.inv g -> order g = Some l -> topo_order g l.
    Proof. exact (fun Hwf => Any.order_sound g Hwf l). Qed.

    (** [order] gives an order exactly when the graph is a DAG. *)
    Theorem order_spec g : G.inv g -> (exists l, order g = Some l) <-> acyclic OneWay g.
    Proof. exact (fun Hwf => Any.order_spec g Hwf). Qed.

    (** [is_dag] says yes exactly when the graph is a DAG. *)
    Theorem is_dag_spec g : G.inv g -> is_dag g = true <-> acyclic OneWay g.
    Proof.
      intro Hwf. rewrite <- (toposort_spec g Hwf). unfold is_dag.
      destruct (toposort g) as [l | c]; split.
      - intros _. now exists l.
      - reflexivity.
      - discriminate.
      - intros [? E]. discriminate.
    Qed.
  End Laws.
End TopoSortLaws.
