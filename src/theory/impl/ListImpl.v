(** * Implementations of the models' interfaces

    [AdjGraph.Make] is proved against the specs [SetSig] and [MapSig] (Sigs.v),
    whose laws are axioms of the module types. Implementing them
    here, with lists, shows the axioms are consistent: [NatGraph] is the
    model applied to these, and its law instances depend on no axiom
    ([Print Assumptions NatGraph.cons_laws] reports a closed context).

    These are simple rather than fast; the OCaml library uses balanced
    trees instead (see AdjGraph.v).

    [NatArcGraph] does the same for [ArcGraph.Make], whose interface
    [EqSig] is a boolean equality. The sets and maps are built on one too:
    [NatEq], the vertices of every model here.

    [NatAdjArc] converts between the two (AdjArc.v).

    [NatUndirected] and [NatArcUndirected] are the undirected graphs over
    both ([UGraph.Make]). [NatOrder] orders [nat] for [UGraph.MakeOrd], and
    [NatOrdUndirected] is the undirected graph over adjacency sets that lists
    each edge once from its smaller end.

    [ListVec] implements the vectors of Matrix.v. [NatMatrix] is the matrix
    over it, and [NatAdjMatrix], [NatArcMatrix] and [NatMatrices] are the
    conversions of both graphs to and from it (GraphMatrix.v).
    [NatUndirectedMatrix] and [NatArcUndirectedMatrix] are those of their
    undirected graphs (UndirectedMatrix.v).

    [NatView], [NatArcView] and [NatUndirectedView] are the views of three of
    these graphs (View.v), and [NatCycles], [NatArcCycles] and
    [NatUndirectedCycles] are the functions that find a cycle through each
    (algo/acyclic/FindCycle.v). [NatSearch] finds one in any graph.
    [NatTopoSearch] sorts any graph topologically, and [NatTopo] and [NatArcTopo]
    sort the two directed graphs (algo/toposort/TopoSort.v).
    [NatCliqueSearch] lists the maximal cliques of any graph, and
    [NatCliques] and [NatUndirectedCliques] those of the directed and
    undirected adjacency-set graphs (algo/clique/Clique.v).
    [NatTrailSearch] finds an Eulerian trail or circuit of any graph, and
    [NatTrails] and [NatUndirectedTrails] those of the directed and undirected
    adjacency-set graphs (algo/euler/Euler.v).
    [NatTarjan] and [NatKosaraju] find the strongly connected components of
    any graph, and [NatComponents] those of the adjacency-set graph, with
    their numbers and the edges between them (algo/scc).
    [NatAugment] finds a matching that saturates a list of vertices, or a
    part of it that breaks Hall's condition, in any graph, and [NatHall]
    and [NatUndirectedHall] in the adjacency-set graphs, directed and
    undirected; [NatGaleShapley] finds a stable matching from any
    preferences, and [NatStable] and [NatUndirectedStable] from the weights
    of those graphs, with [NatScore], [nat] in its order (algo/matching).
    [NatBfs] and [NatDfs] traverse the adjacency-set graph, breadth-first and
    depth-first (algo/traverse/Traversal.v), and [NatBfsSearch] and
    [NatDfsSearch] traverse any graph.

    [ZNum] implements the numbers of Sigs.v with integers, and
    [NatLaplacian] and [NatUndirectedLaplacian] take the Laplacian of the
    adjacency-set graphs with integer weights, directed and undirected
    (algo/laplacian/GraphLaplacian.v).

    [BoolSemiring], [MinPlus] and [CountSemiring] are three semirings
    (Sigs.v), which choose what a path algorithm computes: whether there is a
    path, the length of a shortest one, and how many there are. [BoolPaths],
    [MinPaths] and [CountPaths] are their facts (Algebra.v).

    [NatLabel] writes a [nat] as hexadecimal text, and reads back only what it
    writes. [NatSerde] and [NatUndirectedSerde] write the adjacency-set graphs
    as documents, and read them back (algo/serde/GraphSerde.v). [BoolLabel]
    is the label of [bool] from [GraphSerde.FiniteLabel].

    [NatElem] orders [nat] as the elements of a heap, and [NatHeap] is the
    Fibonacci heap of them (support/FibHeap.v). [DistElem] are pairs of a
    vertex and its distance, ordered by distance alone, as a shortest-path
    algorithm would keep them, and [DistHeap] is their heap.

    [ListArray] implements the persistent arrays of Sigs.v with lists, and
    [NatUnionFind] is the union-find of [nat] over [NatMap] and it
    (support/UnionFind.v).

    [NatWeight] implements the weights of Sigs.v with [nat], [NatEdge] orders
    edges of [nat] by them, and [NatEdgeHeap] is the Fibonacci heap of those.
    [NatKruskal] and [NatUndirectedKruskal] find minimum spanning forests of
    the adjacency-set graphs, directed and undirected, and [NatPrim] minimum
    spanning trees of the undirected ones (algo/span).

    [ZWeight] implements the weights of the shortest paths (algo/path/Walks.v)
    with the integers, which may be below zero. [ZDist] orders the pairs of a
    distance and a vertex, and [ZDistHeap] is their Fibonacci heap.
    [ZPaths] and [ZUndirectedPaths] find shortest paths from a vertex, by
    Dijkstra's algorithm and Bellman-Ford, in the adjacency-set graphs,
    directed and undirected (algo/path/Single.v); [ZAllPaths] between every
    two vertices, by Floyd-Warshall and Johnson's algorithm, in the
    directed ones (algo/path/All.v). [ZFlow] and [ZUndirectedFlow] find
    maximum flows and minimum cuts, by Edmonds-Karp, Ford-Fulkerson and
    Dinitz, in the same graphs, the weights as capacities (algo/flow/Flow.v),
    and
    [NatHallFlow] has Hall's condition as a maximum flow
    (algo/flow/HallFlow.v), and [NatFlowMatching] maximum matchings by
    maximum flows (algo/flow/FlowMatching.v).

    [NatUGraph] and [NatArcUGraph] are their undirected graphs ([ugraph],
    GraphUndirected.v), with the same check. *)

From Stdlib Require Import List PeanoNat Lia.
From Stdlib Require ZArith String HexString.
Import ListNotations.

From Fungi.spec  Require Import Graph GraphEquiv GraphUndirected.
From Fungi.model Require Import Sigs AdjGraph.
From Fungi.model Require        ArcGraph UGraph Matrix View Algebra.
From Fungi.transform Require    AdjArc GraphMatrix UndirectedMatrix.
From Fungi.algo.acyclic Require FindCycle.
From Fungi.algo.toposort Require TopoSort.
From Fungi.algo.clique Require Clique.
From Fungi.algo.euler Require Euler.
From Fungi.algo.scc Require Kosaraju Tarjan Scc.
From Fungi.algo.matching Require Augment GaleShapley Matching.
From Stdlib Require Orders.
From Fungi.algo.traverse Require Frontier Traversal.
From Fungi.algo.laplacian Require GraphLaplacian.
From Fungi.algo.serde Require GraphSerde.
From Fungi.spec Require FibHeap.
From Fungi.support Require FibHeap UnionFind.
From Fungi.algo.span Require Edges Kruskal Prim.
From Fungi.algo.path Require Relax Single All.
From Fungi.algo.flow Require Flow HallFlow FlowMatching.
From Fungi.algo.scc Require OnlineConnectivity.
From Fungi.algo.flow Require OnlineFlow OnlineMatching.
From Fungi.algo.path Require OnlinePaths.
From Fungi.algo.span Require OnlineSpanning.
From Fungi.algo.toposort Require OnlineTopoSort.

(** The vertices of the models below: [nat], with its boolean equality. The
    list implementations take any [EqSig]. *)
Module NatEq <: EqSig.
  Definition t          := nat.
  Definition equal      := Nat.eqb.
  Definition equal_spec := Nat.eqb_eq.
End NatEq.

(** Sets as lists, possibly with duplicates; [elements] removes them. *)
Module ListSet (K : EqSig) <: SetSig with Definition elt := K.t.
  Definition elt := K.t.
  Definition eq_dec : forall x y : K.t, {x = y} + {x <> y} := dec_of_eqb K.equal K.equal_spec.
  Definition t := list K.t.

  Definition empty : t := [].
  Definition add (x : elt) (s : t) : t := x :: s.
  Definition remove (y : elt) (s : t) : t :=
    filter (fun x => if eq_dec x y then false else true) s.
  Definition mem (x : elt) (s : t) : bool := if in_dec eq_dec x s then true else false.
  Definition elements (s : t) : list elt := nodup eq_dec s.

  Lemma mem_empty x : mem x empty = false.
  Proof. reflexivity. Qed.

  Lemma mem_add x y s : mem x (add y s) = true <-> x = y \/ mem x s = true.
  Proof.
    unfold mem, add.
    destruct (in_dec eq_dec x (y :: s)) as [H|H], (in_dec eq_dec x s) as [H'|H'];
      simpl in H; intuition congruence.
  Qed.

  Lemma mem_remove x y s : mem x (remove y s) = true <-> x <> y /\ mem x s = true.
  Proof.
    unfold mem, remove.
    destruct (in_dec eq_dec x (filter _ s)) as [H|H], (in_dec eq_dec x s) as [H'|H'];
      rewrite filter_In in H; destruct (eq_dec x y); intuition congruence.
  Qed.

  Lemma elements_spec x s : In x (elements s) <-> mem x s = true.
  Proof.
    unfold elements, mem. rewrite nodup_In.
    destruct (in_dec eq_dec x s); intuition congruence.
  Qed.

  Lemma elements_nodup s : NoDup (elements s).
  Proof. apply NoDup_nodup. Qed.
End ListSet.

(** Maps as association lists; [add] shadows earlier bindings, and
    [bindings] keeps only the first binding of each key. *)
Module ListMap (K : EqSig) <: MapSig with Definition key := K.t.
  Definition key := K.t.
  Definition eq_dec : forall x y : K.t, {x = y} + {x <> y} := dec_of_eqb K.equal K.equal_spec.
  Definition t (A : Type) := list (K.t * A).

  Definition empty {A : Type} : t A := [].
  Definition add {A : Type} (k : key) (v : A) (m : t A) : t A := (k, v) :: m.
  Definition remove {A : Type} (k : key) (m : t A) : t A :=
    filter (fun '(k', _) => if eq_dec k' k then false else true) m.
  Fixpoint find_opt {A : Type} (k : key) (m : t A) : option A :=
    match m with
    | [] => None
    | (k', v) :: m' => if eq_dec k k' then Some v else find_opt k m'
    end.
  Fixpoint bindings {A : Type} (m : t A) : list (key * A) :=
    match m with
    | [] => []
    | (k, v) :: m' => (k, v) :: remove k (bindings m')
    end.

  Lemma find_empty A k : find_opt k (@empty A) = None.
  Proof. reflexivity. Qed.

  Lemma find_add_eq A k (v : A) m : find_opt k (add k v m) = Some v.
  Proof. simpl. destruct (eq_dec k k); [reflexivity | contradiction]. Qed.

  Lemma find_add_neq A k k' (v : A) m : k <> k' -> find_opt k (add k' v m) = find_opt k m.
  Proof. intro H. simpl. destruct (eq_dec k k'); [contradiction | reflexivity]. Qed.

  Lemma find_remove_eq A k (m : t A) : find_opt k (remove k m) = None.
  Proof.
    induction m as [| [k' v] m IH]; [reflexivity |]. unfold remove in *. cbn.
    destruct (eq_dec k' k) as [-> | Hne]; [exact IH |].
    cbn. destruct (eq_dec k k') as [E | _]; [congruence | exact IH].
  Qed.

  Lemma find_remove_neq A k k' (m : t A) : k <> k' -> find_opt k (remove k' m) = find_opt k m.
  Proof.
    intro H. induction m as [| [k'' v] m IH]; [reflexivity |]. unfold remove in *. cbn.
    destruct (eq_dec k'' k') as [-> | Hne].
    - destruct (eq_dec k k') as [E | _]; [contradiction | exact IH].
    - cbn. destruct (eq_dec k k''); [reflexivity | exact IH].
  Qed.

  Lemma in_remove A k k' (v : A) m : In (k', v) (remove k m) <-> In (k', v) m /\ k' <> k.
  Proof.
    unfold remove. rewrite filter_In. cbn.
    destruct (eq_dec k' k); split; intros [H1 H2]; split; congruence.
  Qed.

  Lemma bindings_spec A k (v : A) m : In (k, v) (bindings m) <-> find_opt k m = Some v.
  Proof.
    induction m as [| [k' v'] m IH]; cbn [bindings find_opt].
    - split; [contradiction | discriminate].
    - cbn [In]. rewrite in_remove, IH.
      destruct (eq_dec k k') as [E | Hne]; [subst k' |].
      + split.
        * intros [E | [_ C]]; [injection E as ->; reflexivity | contradiction C; reflexivity].
        * intro E. injection E as ->. left. reflexivity.
      + split.
        * intros [E | [H _]]; [injection E as E _; congruence | exact H].
        * intro H. right. split; [exact H | exact Hne].
  Qed.

  (** [filter] keeps the keys of a list distinct. *)
  Lemma nodup_map_filter {B C : Type} (f : B -> C) p (l : list B) :
    NoDup (map f l) -> NoDup (map f (filter p l)).
  Proof.
    induction l as [| a l IH]; cbn; [auto |].
    intro H. apply NoDup_cons_iff in H as [Hn Hd].
    destruct (p a); cbn; [| exact (IH Hd)].
    constructor; [| exact (IH Hd)].
    intro Hin. apply Hn. apply in_map_iff in Hin as [x [Ex Hx]].
    apply in_map_iff. exists x. split; [exact Ex |]. apply filter_In in Hx. apply Hx.
  Qed.

  Lemma bindings_nodup A (m : t A) : NoDup (map fst (bindings m)).
  Proof.
    induction m as [| [k v] m IH]; cbn [bindings map]; [constructor |].
    constructor.
    - rewrite in_map_iff. intros [[k' v'] [E H]]. cbn in E. subst k'.
      apply in_remove in H as [_ C]. contradiction C. reflexivity.
    - unfold remove. apply nodup_map_filter, IH.
  Qed.
End ListMap.

(** Persistent arrays as lists: [set] and [push] copy, which is slow, but
    keeps the old list as it was. *)
Module ListArray <: PArraySig.
  Definition t (A : Type) := list A.

  Definition empty {A : Type} : t A := [].
  Definition length {A : Type} (a : t A) : nat := List.length a.
  Definition get {A : Type} (a : t A) (i : nat) (d : A) : A := nth i a d.
  Fixpoint set {A : Type} (a : t A) (i : nat) (v : A) : t A :=
    match a, i with
    | [], _ => []
    | _ :: a', O => v :: a'
    | x :: a', S i' => x :: set a' i' v
    end.
  Definition push {A : Type} (a : t A) (v : A) : t A := a ++ [v].

  Lemma length_empty A : length (@empty A) = 0.
  Proof. reflexivity. Qed.

  Lemma get_out A (a : t A) i d : length a <= i -> get a i d = d.
  Proof. apply nth_overflow. Qed.

  Lemma get_default A (a : t A) i d d' : i < length a -> get a i d = get a i d'.
  Proof. apply nth_indep. Qed.

  Lemma length_set A (a : t A) i v : length (set a i v) = length a.
  Proof.
    unfold length. revert i. induction a as [| x a IH]; intro i; [reflexivity |].
    destruct i; cbn; [reflexivity | rewrite IH; reflexivity].
  Qed.

  Lemma get_set_eq A (a : t A) i v d : i < length a -> get (set a i v) i d = v.
  Proof.
    unfold length, get. revert i. induction a as [| x a IH]; intros i H; cbn in H; [lia |].
    destruct i; cbn; [reflexivity | apply IH; lia].
  Qed.

  Lemma get_set_neq A (a : t A) i j v d : i <> j -> get (set a i v) j d = get a j d.
  Proof.
    unfold get. revert i j. induction a as [| x a IH]; intros i j H; [reflexivity |].
    destruct i, j; cbn; [contradiction | reflexivity | reflexivity | apply IH; lia].
  Qed.

  Lemma length_push A (a : t A) v : length (push a v) = S (length a).
  Proof. unfold length, push. rewrite length_app. cbn. lia. Qed.

  Lemma get_push_eq A (a : t A) v d : get (push a v) (length a) d = v.
  Proof. unfold get, push, length. rewrite app_nth2 by lia. rewrite Nat.sub_diag. reflexivity. Qed.

  Lemma get_push_neq A (a : t A) i v d : i <> length a -> get (push a v) i d = get a i d.
  Proof.
    unfold get, push, length. intro H. destruct (Nat.lt_ge_cases i (List.length a)) as [Hlt | Hge].
    - apply app_nth1. exact Hlt.
    - rewrite !nth_overflow; [reflexivity | lia |]. rewrite length_app. cbn. lia.
  Qed.
End ListArray.

(** The model over [nat] vertices, with every law proved outright. *)
Module NatSet   := ListSet NatEq.
Module NatMap   := ListMap NatEq.
Module NatGraph := AdjGraph.Make NatSet NatMap.

(** The arc-list model over [nat] vertices. *)
Module NatArcGraph := ArcGraph.Make NatEq.

(** The undirected graph over each ([UGraph.Make], which is extracted): both
    models are a [DirectedSig]. *)
Module NatUndirected    := UGraph.Make NatGraph.
Module NatArcUndirected := UGraph.Make NatArcGraph.

(** The order on [nat], as [UGraph.MakeOrd] takes it, and the undirected
    graph over adjacency sets that lists each edge from its smaller end (what
    OCaml's [Ordgraph.Make_undirected] is). *)
Module NatOrder <: LawfulOrderSig with Definition t := nat.
  Definition t := nat.
  Definition leb := Nat.leb.
  Lemma leb_total : forall x y, leb x y = true \/ leb y x = true.
  Proof. intros x y. unfold leb. rewrite !Nat.leb_le. lia. Qed.
  Lemma leb_antisym : forall x y, leb x y = true -> leb y x = true -> x = y.
  Proof. intros x y. unfold leb. rewrite !Nat.leb_le. lia. Qed.
End NatOrder.

Module NatOrdUndirected := UGraph.MakeOrd NatGraph NatOrder.

(** The conversions between the two models, which commute with every
    operation. *)
Module NatAdjArc := AdjArc.Make NatGraph NatArcGraph.

(** Vectors as lists. *)
Module ListVec <: Matrix.VecSig.
  Definition t (A : Type) : Type := list A.

  Definition length {A : Type} (v : t A) : nat := List.length v.
  Definition get {A : Type} (v : t A) (i : nat) (H : i < length v) : A :=
    match nth_error v i as o return nth_error v i = o -> A with
    | Some x => fun _ => x
    | None   => fun E => False_rect A (proj2 (nth_error_Some v i) H E)
    end eq_refl.
  Definition init {A : Type} (n : nat) (f : nat -> A) : t A := map f (seq 0 n).
  Definition of_list {A : Type} (l : list A) : t A := l.
  Definition to_list {A : Type} (v : t A) : list A := v.

  Lemma length_init A n (f : nat -> A) : length (init n f) = n.
  Proof. unfold length, init. rewrite length_map. apply length_seq. Qed.

  Lemma to_list_of_list A (l : list A) : to_list (of_list l) = l.
  Proof. reflexivity. Qed.

  Lemma length_to_list A (v : t A) : List.length (to_list v) = length v.
  Proof. reflexivity. Qed.

  Lemma get_to_list A (v : t A) i H : nth_error (to_list v) i = Some (get v i H).
  Proof.
    assert (K : forall o (E : nth_error v i = o),
              o = Some (match o as o return nth_error v i = o -> A with
                        | Some x => fun _ => x
                        | None   => fun E => False_rect A (proj2 (nth_error_Some v i) H E)
                        end E)).
    { intros [x |] E; [reflexivity |]. exfalso. exact (proj2 (nth_error_Some v i) H E). }
    exact (K _ eq_refl).
  Qed.

  Lemma get_init A n (f : nat -> A) i H : get (init n f) i H = f i.
  Proof.
    pose proof (get_to_list A (init n f) i H) as E. unfold to_list, init in E.
    rewrite nth_error_map in E.
    assert (Hi : i < n) by (rewrite <- (length_init A n f); exact H).
    rewrite (nth_error_nth' _ 0) in E by (rewrite length_seq; exact Hi).
    rewrite (seq_nth _ _ Hi) in E. cbn in E. injection E as E. symmetry. exact E.
  Qed.
End ListVec.

(** The matrix over lists, and its conversions to and from the two graphs. *)
Module NatMatrix     := Matrix.Make ListVec.
Module NatMatrixView := Matrix.View NatMatrix.
Module NatAdjMatrix  := GraphMatrix.Laws NatMatrix NatGraph.
Module NatArcMatrix  := GraphMatrix.Laws NatMatrix NatArcGraph.
Module NatMatrices   := GraphMatrix.AdjArcMatrix NatMatrix NatGraph NatArcGraph.

(** ...and to and from the two undirected ones. *)
Module NatUndirectedMatrix    := UndirectedMatrix.Laws NatMatrix NatUndirected.
Module NatArcUndirectedMatrix := UndirectedMatrix.Laws NatMatrix NatArcUndirected.

(** The views that algorithms read the graphs through. *)
Module NatView           := View.DirectedView NatGraph.
Module NatArcView        := View.DirectedView NatArcGraph.
Module NatUndirectedView := View.UndirectedView NatUndirected.

(** Finding cycles: in any representation with vertices in [nat], and in each of
    the graphs above. *)
Module NatSearch           := FindCycle.SearchLaws NatSet.
Module NatCycles           := FindCycle.CyclesLaws NatSet NatView.
Module NatArcCycles        := FindCycle.CyclesLaws NatSet NatArcView.
Module NatUndirectedCycles := FindCycle.CyclesLaws NatSet NatUndirectedView.

(** Topological sorts: of any representation with vertices in [nat], and of
    the two directed graphs above. *)
Module NatTopoSearch := TopoSort.OrderLaws NatSet.
Module NatTopo       := TopoSort.TopoSortLaws NatSet NatView.
Module NatArcTopo    := TopoSort.TopoSortLaws NatSet NatArcView.

(** Maximal cliques: of any representation with vertices in [nat], and of the
    directed and undirected adjacency-set graphs above. *)
Module NatCliqueSearch      := Clique.BronKerboschLaws NatSet NatMap.
Module NatCliques           := Clique.CliquesLaws NatSet NatMap NatView.
Module NatUndirectedCliques := Clique.CliquesLaws NatSet NatMap NatUndirectedView.

(** Eulerian trails and circuits: of any representation with vertices in
    [nat], and of the directed and undirected adjacency-set graphs above. *)
Module NatTrailSearch      := Euler.HierholzerLaws NatSet NatMap.
Module NatTrails           := Euler.TrailsLaws NatSet NatMap NatView.
Module NatUndirectedTrails := Euler.TrailsLaws NatSet NatMap NatUndirectedView.

(** Strongly connected components: of any representation with vertices in
    [nat], by Tarjan's algorithm and Kosaraju's, and of the adjacency-set
    graph above. *)
Module NatTarjan     := Tarjan.TarjanLaws NatSet NatMap.
Module NatKosaraju   := Kosaraju.KosarajuLaws NatSet NatMap.
Module NatComponents := Scc.ComponentsLaws NatSet NatMap NatView.

(** Traversals, with a queue and with a stack: in any representation with
    vertices in [nat], and in the adjacency-set graph. *)
Module NatBfsSearch := Traversal.SearchLaws NatSet Frontier.FifoLaws.
Module NatDfsSearch := Traversal.SearchLaws NatSet Frontier.LifoLaws.
Module NatBfs       := Traversal.TraverseLaws NatSet Frontier.FifoLaws NatView.
Module NatDfs       := Traversal.TraverseLaws NatSet Frontier.LifoLaws NatView.

(** Integers, as the numbers of a Laplacian. *)
Module ZNum <: LawfulNumSig.
  Definition t    : Type := BinInt.Z.
  Definition zero : t := BinInt.Z.zero.
  Definition one  : t := BinInt.Z.one.
  Definition add  : t -> t -> t := BinInt.Z.add.
  Definition sub  : t -> t -> t := BinInt.Z.sub.

  Lemma add_comm x y : add x y = add y x.
  Proof. apply BinInt.Z.add_comm. Qed.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.
  Proof. apply BinInt.Z.add_assoc. Qed.
  Lemma add_0_l x : add zero x = x.
  Proof. reflexivity. Qed.
  Lemma add_0_r x : add x zero = x.
  Proof. apply BinInt.Z.add_0_r. Qed.
  Lemma add_neg x : add x (sub zero x) = zero.
  Proof. apply BinInt.Z.add_opp_diag_r. Qed.
  Lemma sub_def x y : sub x y = add x (sub zero y).
  Proof. reflexivity. Qed.
End ZNum.

(** The Laplacian of the adjacency-set graph, directed and undirected, with
    integer weights. *)
Module NatLaplacian           := GraphLaplacian.DirectedLaws ListVec NatMatrix ZNum NatGraph.
Module NatUndirectedLaplacian := GraphLaplacian.UndirectedLaws ListVec NatMatrix ZNum NatUndirected.

(** *** Semirings: what a path algorithm computes *)

(** Whether there is a path: [or] over the paths of [and] along each. *)
Module BoolSemiring <: LawfulSemiringSig.
  Definition t    : Type := bool.
  Definition zero : t := false.
  Definition add  : t -> t -> t := orb.
  Definition one  : t := true.
  Definition mul  : t -> t -> t := andb.

  Ltac solve := intros; repeat match goal with x : t |- _ => destruct x end; reflexivity.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. solve. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. solve. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. solve. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. solve. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. solve. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. solve. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. solve. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z). Proof. solve. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z). Proof. solve. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. solve. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. solve. Qed.
End BoolSemiring.

(** The length of a shortest path: [min] over the paths of [+] along each.
    [None] is infinity, the length when there is no path. *)
Module MinPlus <: LawfulSemiringSig.
  Definition t    : Type := option nat.
  Definition zero : t := None.
  Definition add (x y : t) : t :=
    match x, y with
    | None, _ => y
    | _, None => x
    | Some a, Some b => Some (Nat.min a b)
    end.
  Definition one  : t := Some 0.
  Definition mul (x y : t) : t :=
    match x, y with
    | Some a, Some b => Some (a + b)
    | _, _ => None
    end.

  Ltac solve :=
    intros; repeat match goal with x : t |- _ => destruct x end;
    cbn; try reflexivity; f_equal; lia.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. solve. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. solve. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. solve. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. solve. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. solve. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. solve. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. solve. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z). Proof. solve. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z). Proof. solve. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. solve. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. solve. Qed.
End MinPlus.

(** How many paths there are: [+] over the paths of [*] along each, with
    weight 1 on each edge. *)
Module CountSemiring <: LawfulSemiringSig.
  Definition t    : Type := nat.
  Definition zero : t := 0.
  Definition add  : t -> t -> t := Nat.add.
  Definition one  : t := 1.
  Definition mul  : t -> t -> t := Nat.mul.

  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.         Proof. apply Nat.add_assoc. Qed.
  Lemma add_0_l x : add zero x = x.                                   Proof. reflexivity. Qed.
  Lemma add_0_r x : add x zero = x.                                   Proof. apply Nat.add_0_r. Qed.
  Lemma add_comm x y : add x y = add y x.                             Proof. apply Nat.add_comm. Qed.
  Lemma mul_assoc x y z : mul x (mul y z) = mul (mul x y) z.         Proof. apply Nat.mul_assoc. Qed.
  Lemma mul_1_l x : mul one x = x.                                    Proof. apply Nat.mul_1_l. Qed.
  Lemma mul_1_r x : mul x one = x.                                    Proof. apply Nat.mul_1_r. Qed.
  Lemma mul_add_distr_l x y z : mul x (add y z) = add (mul x y) (mul x z).
  Proof. apply Nat.mul_add_distr_l. Qed.
  Lemma mul_add_distr_r x y z : mul (add x y) z = add (mul x z) (mul y z).
  Proof. apply Nat.mul_add_distr_r. Qed.
  Lemma mul_0_l x : mul zero x = zero.                                Proof. reflexivity. Qed.
  Lemma mul_0_r x : mul x zero = zero.                                Proof. apply Nat.mul_0_r. Qed.
End CountSemiring.

Module BoolPaths  := Algebra.SemiringFacts BoolSemiring.
Module MinPaths   := Algebra.SemiringFacts MinPlus.
Module CountPaths := Algebra.SemiringFacts CountSemiring.

(** *** Writing graphs out *)

(** A [nat] as hexadecimal text, such as ["0x1f"]. It reads back only what it
    writes: ["31"] and ["0x01f"] are not read. *)
Module NatLabel <: GraphSerde.LawfulLabelSig.
  Definition t : Type := nat.
  Definition to_label (n : t) : String.string := HexString.of_nat n.
  Definition of_label (s : String.string) : option t :=
    let n := HexString.to_nat s in
    if String.eqb (HexString.of_nat n) s then Some n else None.

  Lemma of_to_label n : of_label (to_label n) = Some n.
  Proof.
    unfold of_label, to_label. rewrite HexString.to_nat_of_nat, String.eqb_refl. reflexivity.
  Qed.
End NatLabel.

Module NatSerde           := GraphSerde.Laws NatLabel NatLabel NatGraph.
Module NatUndirectedSerde := GraphSerde.UndirectedLaws NatLabel NatLabel NatUndirected.

(** [bool] as a finite type, printed by hand, and its label from
    [FiniteLabel]: the laws are checked by computation. For a printer from
    QuickChick's [QCDerive Show], see test/rocq/theory/SerdeLabels.v. *)
Module BoolFinite <: GraphSerde.LawfulFiniteSig.
  Import String.StringSyntax.
  Local Open Scope string_scope.
  Definition t : Type := bool.
  Definition show (b : t) : String.string := if b then "true" else "false".
  Definition all : list t := [true; false].

  Lemma all_spec : forall x, In x all.
  Proof. intros []; cbn; tauto. Qed.

  Lemma show_nodup : NoDup (map show all).
  Proof. apply GraphSerde.strings_nodup. vm_compute. reflexivity. Qed.
End BoolFinite.

Module BoolLabel := GraphSerde.FiniteLabel BoolFinite.

(** [nat], least first, as the elements of a heap. *)
Module NatElem <: spec.FibHeap.LawfulElemSig.
  Definition t : Type := nat.
  Definition leb : t -> t -> bool := Nat.leb.
  Definition equal : t -> t -> bool := Nat.eqb.

  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.

  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.

  Definition equal_spec := Nat.eqb_eq.
End NatElem.

Module NatHeap := support.FibHeap.Laws NatElem.

(** A vertex and its distance, nearest first: two vertices at the same
    distance have the same priority, but are different elements. *)
Module DistElem <: spec.FibHeap.LawfulElemSig.
  Definition t : Type := nat * nat.
  Definition leb (a b : t) : bool := Nat.leb (snd a) (snd b).
  Definition equal (a b : t) : bool := Nat.eqb (fst a) (fst b) && Nat.eqb (snd a) (snd b).

  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.

  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.

  Lemma equal_spec x y : equal x y = true <-> x = y.
  Proof.
    destruct x as [u d], y as [v e]. unfold equal. cbn.
    rewrite Bool.andb_true_iff, !Nat.eqb_eq. split; [intros [-> ->]; reflexivity | intro H; inversion H; auto].
  Qed.
End DistElem.

Module DistHeap := support.FibHeap.Laws DistElem.

(** [nat] in disjoint classes: the union-find over the list maps. *)
Module NatUnionFind := support.UnionFind.Laws NatEq NatMap ListArray.

(** [nat] as weights, for the spanning trees: added, and in their order. *)
Module NatWeight <: LawfulWeightSig with Definition t := nat.
  Definition t := nat.
  Definition zero := 0.
  Definition add := Nat.add.
  Definition leb := Nat.leb.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.
  Proof. apply Nat.add_assoc. Qed.
  Lemma add_0_l x : add zero x = x.
  Proof. reflexivity. Qed.
  Lemma add_0_r x : add x zero = x.
  Proof. apply Nat.add_0_r. Qed.
  Lemma add_comm x y : add x y = add y x.
  Proof. apply Nat.add_comm. Qed.
  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.
  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.
  Lemma leb_antisym x y : leb x y = true -> leb y x = true -> x = y.
  Proof. unfold leb. rewrite !Nat.leb_le. lia. Qed.
  Lemma add_leb_mono x y z : leb x y = true -> leb (add x z) (add y z) = true.
  Proof. unfold leb, add. rewrite !Nat.leb_le. lia. Qed.
  (* the online forest needs it (algo/span/OnlineSpanning.v) *)
  Lemma add_leb_cancel x y z : leb (add x z) (add y z) = true -> leb x y = true.
  Proof. unfold leb, add. rewrite !Nat.leb_le. lia. Qed.
End NatWeight.

(** Kruskal's algorithm over the directed graphs and the undirected ones,
    with the union-find above and the Fibonacci heap; Prim's over the
    undirected ones, with the list sets. *)
Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
Module NatKruskal           := Kruskal.KruskalLaws NatWeight NatEq NatUnionFind NatEdge NatEdgeHeap NatView.
Module NatUndirectedKruskal := Kruskal.KruskalLaws NatWeight NatEq NatUnionFind NatEdge NatEdgeHeap NatUndirectedView.
Module NatPrim              := Prim.PrimLaws NatWeight NatEq NatSet NatEdge NatEdgeHeap NatUndirectedView.

(** Matchings: Hall's theorem through augmenting paths, in any graph and in
    the adjacency-set graphs, directed and undirected; and stable matchings,
    with [nat] weights in their order, the heavier the better liked. *)
Module NatAugment     := Augment.AugmentLaws NatSet NatMap.
Module NatGaleShapley := GaleShapley.GaleShapleyLaws NatSet NatMap.
Module NatHall           := Matching.HallLaws NatSet NatMap NatView.
Module NatUndirectedHall := Matching.HallLaws NatSet NatMap NatUndirectedView.

Module NatScore <: Orders.TotalTransitiveLeBool'.
  Definition t := nat.
  Definition leb := Nat.leb.
  Infix "<=?" := leb (at level 70, no associativity).
  Lemma leb_total : forall x y, (x <=? y) = true \/ (y <=? x) = true.
  Proof. intros x y. unfold leb. rewrite !Nat.leb_le. lia. Qed.
  Lemma leb_trans : forall x y z, leb x y = true -> leb y z = true -> leb x z = true.
  Proof. intros x y z. unfold leb. rewrite !Nat.leb_le. lia. Qed.
End NatScore.

Module NatStable           := Matching.StableLaws NatScore NatSet NatMap NatView.
Module NatUndirectedStable := Matching.StableLaws NatScore NatSet NatMap NatUndirectedView.

(** Integers, as weights that may be below zero: for the shortest paths. *)
Module ZWeight <: Walks.LawfulPathWeightSig with Definition t := BinInt.Z.
  Definition t    : Type := BinInt.Z.
  Definition zero : t := BinInt.Z.zero.
  Definition add  : t -> t -> t := BinInt.Z.add.
  Definition leb  : t -> t -> bool := BinInt.Z.leb.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.
  Proof. apply BinInt.Z.add_assoc. Qed.
  Lemma add_0_l x : add zero x = x.
  Proof. reflexivity. Qed.
  Lemma add_0_r x : add x zero = x.
  Proof. apply BinInt.Z.add_0_r. Qed.
  Lemma add_comm x y : add x y = add y x.
  Proof. apply BinInt.Z.add_comm. Qed.
  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. unfold leb. rewrite !BinInt.Z.leb_le. lia. Qed.
  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. unfold leb. rewrite !BinInt.Z.leb_le. lia. Qed.
  Lemma leb_antisym x y : leb x y = true -> leb y x = true -> x = y.
  Proof. unfold leb. rewrite !BinInt.Z.leb_le. lia. Qed.
  Lemma add_leb_mono x y z : leb x y = true -> leb (add x z) (add y z) = true.
  Proof. unfold leb, add. rewrite !BinInt.Z.leb_le. lia. Qed.
  Lemma add_leb_cancel x y z : leb (add x z) (add y z) = true -> leb x y = true.
  Proof. unfold leb, add. rewrite !BinInt.Z.leb_le. lia. Qed.
  (** Johnson's algorithm subtracts too (algo/path/Johnson.v). *)
  Definition sub  : t -> t -> t := BinInt.Z.sub.
  Lemma sub_add x y : add (sub x y) y = x.
  Proof. unfold add, sub. lia. Qed.
End ZWeight.

(** The shortest paths from a vertex, by Dijkstra's algorithm and by
    Bellman-Ford, over the directed graphs and the undirected ones, with
    integer weights, the list sets and maps, and the Fibonacci heap of pairs
    of a distance and a vertex. *)
Module ZDist      := Relax.QOrder ZWeight NatEq.
Module ZDistHeap  := support.FibHeap.Laws ZDist.
Module ZPaths           := Single.SingleSourceLaws ZWeight NatEq NatSet NatMap ZDist ZDistHeap NatView.
Module ZUndirectedPaths := Single.SingleSourceLaws ZWeight NatEq NatSet NatMap ZDist ZDistHeap NatUndirectedView.

(** The shortest paths between every two vertices, by Floyd-Warshall and by
    Johnson's algorithm, over the directed graphs (algo/path/All.v). *)
Module ZAllPaths := All.AllPairsLaws ZWeight NatEq NatSet NatMap ZDist ZDistHeap NatView.

(** Maximum flows and minimum cuts, by Edmonds-Karp, Ford-Fulkerson and
    Dinitz, with integer capacities, over the directed graphs and the
    undirected ones (algo/flow/Flow.v); Hall's condition as a maximum flow
    (algo/flow/HallFlow.v); and maximum matchings by maximum flows
    (algo/flow/FlowMatching.v). *)
Module ZFlow           := Flow.FlowLaws ZWeight NatSet NatMap NatView.
Module ZUndirectedFlow := Flow.FlowLaws ZWeight NatSet NatMap NatUndirectedView.
Module NatHallFlow     := HallFlow.HallFlow NatSet NatMap.
Module NatFlowMatching := FlowMatching.FlowMatchingLaws NatSet NatMap.

(** The online variants, kept up to date as the graph changes: connectivity
    over the union-find, and the maximum flows, the maximum matchings, the
    shortest paths between every two vertices, the minimum spanning forests
    and the topological orders, each over the offline algorithm above that
    it continues. *)
Module NatConnectivity   := OnlineConnectivity.ConnectivityLaws NatUndirected NatEq NatUnionFind NatSet NatMap.
Module ZOnlineFlow       := OnlineFlow.OnlineFlowLaws ZWeight NatSet NatMap NatGraph.
Module NatOnlineMatching := OnlineMatching.OnlineMatchingLaws NatSet NatMap NatUndirected.
Module ZOnlinePaths      := OnlinePaths.OnlinePathsLaws ZWeight NatEq NatSet NatMap ZDist ZDistHeap NatGraph.
Module NatOnlineSpanning := OnlineSpanning.OnlineSpanningLaws NatWeight NatEq NatUnionFind NatEdge NatEdgeHeap NatUndirected.
Module NatOnlineTopo     := OnlineTopoSort.OnlineTopoSortLaws NatSet NatGraph.

(** With integer capacities, Ford-Fulkerson ends: [fuel] more than the
    capacity out of [s], less the value of [f], is enough. *)
Section FordFulkersonTotal.
Import ZArith.

Lemma ZFlow_times_one n : ZFlow.AL.times n 1%Z = Z.of_nat n.
Proof.
  induction n as [| n IH]; [reflexivity |].
  change (ZFlow.AL.times (S n) 1%Z) with (Z.add 1 (ZFlow.AL.times n 1%Z)). rewrite IH. lia.
Qed.

Theorem ZFlow_ford_fulkerson_total g s t f fuel : NatView.inv g ->
  (ZFlow.N.cut_cap (NatView.vertices_of g) (ZFlow.cap g) (ZFlow.AL.in_cut [s])
     - ZFlow.N.value (NatView.vertices_of g) s (ZFlow.flow_of f) < Z.of_nat fuel)%Z ->
  Augmenting.finished (ZFlow.ford_fulkerson g s t f fuel).
Proof.
  intros Hg Hlt. apply (ZFlow.ford_fulkerson_total g Hg s t f fuel 1%Z).
  - intros x Hx. change (Z.leb x 0 = false) in Hx. change (Z.leb 1 x = true).
    apply Z.leb_gt in Hx. apply Z.leb_le. lia.
  - rewrite ZFlow_times_one. change (Z.leb (Z.add (ZFlow.N.value (NatView.vertices_of g) s (ZFlow.flow_of f))
      (Z.of_nat fuel)) (ZFlow.N.cut_cap (NatView.vertices_of g) (ZFlow.cap g) (ZFlow.AL.in_cut [s])) = false).
    apply Z.leb_gt. lia.
Qed.
End FordFulkersonTotal.

(** The two models agree: the same construction script builds equivalent
    graphs with each, by [gequiv_gc_run]. *)
Section Agree.
  Import ArcGraph NatGraph NatArcGraph.

  (* For both graphs to be equivalent, they should be constructed the same way *)
  Theorem equiv_adj_arc (ops : list (gc_op nat)) :
    gequiv (gc_run ops : NatArcGraph.graph nat) (gc_run ops : NatGraph.graph nat).
  Proof. apply gequiv_gc_run. Qed.
End Agree.

(** ** Undirected graphs over the list models

    [ugraph G] keeps the undirected graphs of a lawful [G]. Over the two
    models above, its instances are concrete: each definition below is the
    instance Rocq finds, and none depends on an axiom. *)
Section Undirected.
  Import ArcGraph NatGraph NatArcGraph.

  Definition NatUGraph    : Type := ugraph nat nat (NatGraph.graph nat).
  Definition NatArcUGraph : Type := ugraph nat nat (NatArcGraph.graph nat).

  Definition nat_ugraph_laws          : GraphLaws nat NatUGraph               := _.
  Definition nat_ugraph_pred_laws     : PredLaws nat NatUGraph                := _.
  Definition nat_ugraph_weighted_laws : WeightedLaws nat nat NatUGraph        := _.
  Definition nat_ugraph_remove_laws   : GraphRemoveLaws nat NatUGraph         := _.
  Definition nat_ugraph_undirected    : Undirected nat NatUGraph              := _.
  Definition nat_ugraph_wundirected   : WeightedUndirected nat nat NatUGraph  := _.

  Definition nat_arc_ugraph_laws          : GraphLaws nat NatArcUGraph              := _.
  Definition nat_arc_ugraph_pred_laws     : PredLaws nat NatArcUGraph               := _.
  Definition nat_arc_ugraph_weighted_laws : WeightedLaws nat nat NatArcUGraph       := _.
  Definition nat_arc_ugraph_remove_laws   : GraphRemoveLaws nat NatArcUGraph        := _.
  Definition nat_arc_ugraph_undirected    : Undirected nat NatArcUGraph             := _.
  Definition nat_arc_ugraph_wundirected   : WeightedUndirected nat nat NatArcUGraph := _.

  (** The undirected [equiv_adj_arc]: the same undirected script builds
      equivalent graphs with each model. *)
  Theorem equiv_adj_arc_undirected (ops : list (gc_op nat)) :
    gequiv (ugc_run ops : NatArcGraph.graph nat) (ugc_run ops : NatGraph.graph nat).
  Proof. apply gequiv_ugc_run. Qed.

  (** [NatUGraph] agrees with [ArcGraph]: an undirected script run in the
      undirected type ([urun]) builds the same graph as the arc lists do. *)
  Theorem equiv_uadj_arc (ops : list (gc_op nat)) :
    gequiv (urun ops : NatUGraph) (ugc_run ops : NatArcGraph.graph nat).
  Proof. apply gequiv_urun. Qed.

  (** ...and with ArcGraph's own undirected type. *)
  Theorem equiv_uadj_uarc (ops : list (gc_op nat)) :
    gequiv (urun ops : NatUGraph) (urun ops : NatArcUGraph).
  Proof.
    apply (gequiv_trans _ (ugc_run ops : NatArcGraph.graph nat) _).
    - apply equiv_uadj_arc.
    - apply gequiv_sym, gequiv_urun.
  Qed.
End Undirected.
