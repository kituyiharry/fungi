(** * The weighted edges of a graph, for the spanning trees

    What Kruskal's and Prim's algorithms (Kruskal.v, Prim.v) share:
    - [wedges_from]: the weighted edges of a graph, read through its view
      (View.v), as [(u, v, w)];
    - [EdgeOrder]: edges as the elements of a heap, lightest first, and
      [EdgeOrderSig], what the algorithms take as such;
    - [Edges]: the edges of a view, and the [cost] of a list of them, the
      sum of their weights;
    - [ViewEdges]: what the laws of a view say of those edges: their ends are
      vertices, and in an undirected graph, each one is there both ways; and
      when each edge has a weight, [conn] over them is the spec's
      [reachable] ([conn_reachable]). *)

From Stdlib Require Import List Bool Relation_Operators.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphUndirected GraphPath GraphWeight.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs View.
From Fungi.algo.span Require Export Forest.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The weighted edges of a graph *)

Section WEdges.
  Context {V W G : Type} (vertices_of : G -> list V) (succs_of : G -> V -> list V)
          (weight_of : G -> V -> V -> option W).

  (** The edges [(u, v, w)] of [g] that have a weight [w], in the order of
      the vertices and their successors. An edge with no weight is left
      out. An undirected graph has each edge both ways. *)
  Definition wedges_from (g : G) : list (V * V * W) :=
    flat_map (fun u => flat_map (fun v => match weight_of g u v with
                                          | Some w => [(u, v, w)]
                                          | None   => []
                                          end) (succs_of g u)) (vertices_of g).

  Lemma in_wedges_from g u v w : In (u, v, w) (wedges_from g) <->
    In u (vertices_of g) /\ In v (succs_of g u) /\ weight_of g u v = Some w.
  Proof.
    unfold wedges_from. rewrite in_flat_map. split.
    - intros [x [Hx Hin]]. apply in_flat_map in Hin. destruct Hin as [y [Hy Hin]].
      destruct (weight_of g x y) as [w'|] eqn:Hw; [| contradiction].
      destruct Hin as [E | []]. injection E as -> -> ->. auto.
    - intros (Hu & Hv & Hw). exists u. split; [exact Hu |]. apply in_flat_map.
      exists v. split; [exact Hv |]. rewrite Hw. left. reflexivity.
  Qed.
End WEdges.

(** ** Edges as the elements of a heap *)

(** Edges ordered by their weights, lightest first, as the elements of a heap
    (spec/FibHeap.v). Two edges are equal when their ends and weights are.
    The heap that Kruskal's and Prim's algorithms take is made from it, such
    as [support.FibHeap.Laws (EdgeOrder NatWeight NatEq)] in ListImpl.v. *)
Module EdgeOrder (W : LawfulWeightSig) (V : EqSig) <: FibHeap.LawfulElemSig.
  Definition t : Type := (V.t * V.t * W.t)%type.
  Definition leb (x y : t) : bool := W.leb (snd x) (snd y).
  Definition equal (x y : t) : bool :=
    V.equal (fst (fst x)) (fst (fst y)) && V.equal (snd (fst x)) (snd (fst y))
    && (W.leb (snd x) (snd y) && W.leb (snd y) (snd x)).

  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. apply W.leb_total. Qed.

  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. apply W.leb_trans. Qed.

  Lemma equal_spec x y : equal x y = true <-> x = y.
  Proof.
    destruct x as [[a b] w], y as [[a' b'] w']. unfold equal. cbn.
    rewrite !andb_true_iff, !V.equal_spec. split.
    - intros [[-> ->] [H1 H2]]. rewrite (W.leb_antisym _ _ H1 H2). reflexivity.
    - intro E. injection E as -> -> ->. destruct (W.leb_total w' w'); tauto.
  Qed.
End EdgeOrder.

(** What the algorithms take as the elements of their heap: edges, ordered
    by their weights, as [EdgeOrder] does. A heap of them is a
    [LawfulPQueueOf] of such a module: [FibHeap.Laws (EdgeOrder W V)]. The
    algorithms take both, rather than making the heap themselves, so that
    Rocq can compute with them. *)
Module Type EdgeOrderSig (W : WeightSig) (V : EqSig) := FibHeap.LawfulElemSig
  with Definition t := (V.t * V.t * W.t)%type
  with Definition leb := fun x y : V.t * V.t * W.t => W.leb (snd x) (snd y).

(** The edges of the graphs of a view [G], with vertices [V] and weights
    [W]. *)
Module Edges (W : LawfulWeightSig) (V : EqSig) (G : WeightedViewSig with Definition elt := V.t).
  (** An edge [(u, v, w)], from [u] to [v], of weight [w]. *)
  Definition edge : Type := (V.t * V.t * W.t)%type.

  (** The weighted edges of [g]: each edge [(u, v, w)] that has a weight [w].
      An undirected graph has each edge both ways, [(u, v, w)] and
      [(v, u, w)]. *)
  Definition wedges_of (g : G.graph W.t) : list edge :=
    wedges_from (@G.vertices_of W.t) (@G.succs_of W.t) (@G.weight_of W.t) g.

  (** The cost of a list of edges: the sum of their weights. *)
  Definition cost (es : list edge) : W.t := fold_right (fun e acc => W.add (snd e) acc) W.zero es.
End Edges.

(** ** What the laws of a view say of its edges *)

Module ViewEdges (G : LawfulWeightedViewSig).
  Module I := WeightedViewInstances G.
  Import I.

  Section Laws.
    Context {W : Type}.

    #[local] Notation wedges g := (wedges_from (@G.vertices_of W) (@G.succs_of W) (@G.weight_of W) g).

    (** An edge, from the view. *)
    Definition gedge (g : G.graph W) (u v : G.elt) : Prop :=
      In u (G.vertices_of g) /\ In v (G.succs_of g u).

    (** The ends of an edge are vertices. *)
    Lemma wedges_vertex (g : G.graph W) e : G.inv g -> In e (wedges g) ->
      In (src e) (G.vertices_of g) /\ In (dst e) (G.vertices_of g).
    Proof.
      intros Hg He. destruct e as [[u v] w]. apply in_wedges_from in He.
      destruct He as (Hu & Hv & _). cbn. split; [exact Hu |].
      exact (@succs_closed _ _ _ _ (@G.laws W) g u v Hg Hu Hv).
    Qed.

    (** Every edge that has a weight is there. *)
    Lemma in_wedges (g : G.graph W) u v w : G.inv g ->
      In (u, v, w) (wedges g) <-> G.weight_of g u v = Some w.
    Proof.
      intro Hg. rewrite in_wedges_from. split; [tauto |].
      intro Hw. destruct (G.weight_edge g u v w Hg Hw). auto.
    Qed.

    (** In an undirected graph, every edge is there both ways, with the same
        weight. *)
    Lemma wedges_sym (g : G.graph W) u v w : G.kind = TwoWay -> G.inv g ->
      In (u, v, w) (wedges g) -> In (v, u, w) (wedges g).
    Proof.
      intros Hk Hg. rewrite !in_wedges by exact Hg.
      rewrite (G.weight_sym g u v Hk Hg). auto.
    Qed.

    (** If every edge has a weight, the edges join the vertices that the
        graph does: [clos_refl_sym_trans] of its edges, whatever their
        directions. *)
    Lemma conn_wedges (g : G.graph W) :
      (forall u v, gedge g u v -> G.weight_of g u v <> None) ->
      forall x y, conn (wedges g) x y <-> clos_refl_sym_trans _ (gedge g) x y.
    Proof.
      intros Hall x y. split; intro H.
      - induction H as [a b [w Hin] | a | a b _ IH | a b c _ IH1 _ IH2].
        + apply rst_step. apply in_wedges_from in Hin. unfold gedge. tauto.
        + apply rst_refl.
        + apply rst_sym, IH.
        + exact (rst_trans _ _ _ _ _ IH1 IH2).
      - induction H as [a b Hab | a | a b _ IH | a b c _ IH1 _ IH2].
        + destruct (G.weight_of g a b) as [w|] eqn:Hw; [| exfalso; exact (Hall a b Hab Hw)].
          apply rst_step. exists w. apply in_wedges_from. destruct Hab. auto.
        + apply conn_refl.
        + apply conn_sym, IH.
        + exact (conn_trans _ _ _ _ IH1 IH2).
    Qed.

    (** In the spec's words: in an undirected graph whose every edge has a
        weight, two vertices are joined by its edges ([conn], Forest.v)
        exactly when one is [reachable] from the other (spec/GraphPath.v). *)
    Lemma conn_reachable (g : G.graph W) x y : G.kind = TwoWay -> G.inv g -> all_weighted g ->
      conn (wedges g) x y <-> reachable g [x] y.
    Proof.
      intros Hk Hg Ha. split.
      - induction 1 as [a b [w Hin] | a | a b _ IH | a b c _ IH1 _ IH2].
        + apply in_wedges_from in Hin as (Ha' & Hb & _).
          apply reach_edge with a; [apply reach_start; left; reflexivity |]. split; assumption.
        + apply reach_start. left. reflexivity.
        + exact (reachable_sym g a b (G.two_way g Hk Hg) IH).
        + exact (reachable_trans g a b c IH1 IH2).
      - rewrite reachable_one. induction 1 as [a b He | a | a b c _ IH1 _ IH2].
        + destruct (Ha a b He) as [w Hw]. apply rst_step. exists w.
          apply in_wedges_from. destruct He as [Hu Hv]. auto.
        + apply conn_refl.
        + exact (conn_trans _ _ _ _ IH1 IH2).
    Qed.
  End Laws.
End ViewEdges.
