(** * The matrix of a graph

    A graph as a square matrix, for algorithms that work by index, such as
    Floyd-Warshall:
<<
      vertices_of m = [a; b; c]        get m i j    0         1        2
                                              0   NoEdge   Edge 3   NoEdge
        a --3--> b --> c                      1   NoEdge   NoEdge   Edge _
                                              2   NoEdge   NoEdge   NoEdge
>>
    Index [i] stands for the [i]th vertex, and the cell at [i], [j] is the edge
    from the [i]th vertex to the [j]th.

    A matrix is built in one go, from a graph (GraphMatrix.v) or from another
    matrix ([mapi]). It has no operation to add or remove a vertex or an edge:
    change the graph, and make its matrix again.

    - [MatSig] is what an algorithm needs of a matrix. Write algorithms as
      functors over it, and they do not depend on how the matrix is stored.
    - [Make] implements it with any vector ([VecSig]), such as OCaml's
      [Array]. [VecFacts] reads a vector, and a vector of vectors, as lists.
    - [View] reads a matrix as a graph of the spec, so that "the matrix of [g]"
      can be compared with [g] itself. *)

From Stdlib Require Import List Bool PeanoNat Compare_dec Lia.
Import ListNotations.
From Fungi.spec Require Import Graph GraphWeight.

(** ** Interfaces *)

(** A cell of the matrix: no edge, or an edge with the weight that it has, if
    it has one. *)
Inductive cell (W : Type) : Type :=
| NoEdge
| Edge (w : option W).
Arguments NoEdge {W}. Arguments Edge {W}.

(** A vector: what [Make] needs to store a matrix. OCaml's [Array] provides it
    as it is. It is never changed in place. *)
Module Type VecSig.
  (** A vector of elements of the type it is given. *)
  Parameter t : Type -> Type.

  (** The number of elements. *)
  Parameter length  : forall {A : Type}, t A -> nat.
  (* [get] asks for a proof that [i] is in range, as there may be no other [A]
     to return. Extraction erases it. *)
  (** [get v i]: the element at [i], which must be in range. *)
  Parameter get     : forall {A : Type} (v : t A) (i : nat), i < length v -> A.
  (** [init n f]: the vector [f 0], ..., [f (n - 1)]. *)
  Parameter init    : forall {A : Type}, nat -> (nat -> A) -> t A.
  (** The vector of the elements of a list, in order. *)
  Parameter of_list : forall {A : Type}, list A -> t A.
  (** The elements, in order. *)
  Parameter to_list : forall {A : Type}, t A -> list A.

  Axiom length_init     : forall A n (f : nat -> A), length (init n f) = n.
  Axiom get_init        : forall A n (f : nat -> A) i H, get (init n f) i H = f i.
  Axiom to_list_of_list : forall A (l : list A), to_list (of_list l) = l.
  Axiom length_to_list  : forall A (v : t A), List.length (to_list v) = length v.
  Axiom get_to_list     : forall A (v : t A) i H, nth_error (to_list v) i = Some (get v i H).
End VecSig.

(** Reading a vector without a proof that the index is in range, to state
    theorems about what an algorithm returns, such as the rows of numbers of
    the Laplacian (GraphLaplacian.v). Not extracted: it is not run. *)
Module VecFacts (Vec : VecSig).
  (** [elem l i j]: the [j]th element of the [i]th vector of [l], if there is
      one. *)
  Definition elem {A : Type} (l : Vec.t (Vec.t A)) (i j : nat) : option A :=
    match nth_error (Vec.to_list l) i with
    | Some row => nth_error (Vec.to_list row) j
    | None     => None
    end.

  (** The [i]th element of [init n f] is [f i], if [i < n]. *)
  Lemma nth_init {A : Type} n (f : nat -> A) i :
    nth_error (Vec.to_list (Vec.init n f)) i = if lt_dec i n then Some (f i) else None.
  Proof.
    destruct (lt_dec i n) as [Hi | Hi].
    - assert (H : i < Vec.length (Vec.init n f)) by (rewrite Vec.length_init; exact Hi).
      rewrite (Vec.get_to_list _ _ _ H), Vec.get_init. reflexivity.
    - apply nth_error_None. rewrite Vec.length_to_list, Vec.length_init. lia.
  Qed.

  (** The [j]th element of the [i]th row of a vector of vectors made with
      [init]. *)
  Lemma elem_init {A : Type} n (f : nat -> nat -> A) i j :
    elem (Vec.init n (fun i => Vec.init n (f i))) i j =
    if lt_dec i n then if lt_dec j n then Some (f i j) else None else None.
  Proof.
    unfold elem. rewrite nth_init. destruct (lt_dec i n); [| reflexivity].
    apply nth_init.
  Qed.
End VecFacts.

(** A matrix: what an algorithm needs of one. *)
Module Type MatSig.
  (** A matrix over vertices of the first type, with edge weights of the
      second. *)
  Parameter t : Type -> Type -> Type.

  (** The number of vertices: indexes go from [0] to [size m - 1]. *)
  Parameter size        : forall {V W : Type}, t V W -> nat.
  (** The vertices, in the order of their indexes. *)
  Parameter vertices_of : forall {V W : Type}, t V W -> list V.
  (** [get m i j]: the edge from the [i]th vertex to the [j]th; [NoEdge] if an
      index is too large. *)
  Parameter get         : forall {V W : Type}, t V W -> nat -> nat -> cell W.
  (** [make vs f]: the matrix over the vertices [vs], with the cell [f u v] from
      [u] to [v]. *)
  Parameter make        : forall {V W : Type}, list V -> (V -> V -> cell W) -> t V W.
  (** [mapi f m]: the matrix over the same vertices, with [f i j c] in place of
      each cell [c]. The weights may change type. *)
  Parameter mapi        : forall {V W W' : Type},
    (nat -> nat -> cell W -> cell W') -> t V W -> t V W'.

  Axiom size_spec     : forall V W (m : t V W), size m = length (vertices_of m).
  Axiom get_outside   : forall V W (m : t V W) i j,
    ~ (i < size m /\ j < size m) -> get m i j = NoEdge.

  Axiom vertices_make : forall V W vs (f : V -> V -> cell W), vertices_of (make vs f) = vs.
  Axiom get_make      : forall V W vs (f : V -> V -> cell W) i j u v,
    nth_error vs i = Some u -> nth_error vs j = Some v -> get (make vs f) i j = f u v.

  Axiom vertices_mapi : forall V W W' (f : nat -> nat -> cell W -> cell W') (m : t V W),
    vertices_of (mapi f m) = vertices_of m.
  Axiom get_mapi      : forall V W W' (f : nat -> nat -> cell W -> cell W') (m : t V W) i j,
    i < size m -> j < size m -> get (mapi f m) i j = f i j (get m i j).
End MatSig.

(** ** A matrix over any vector *)

(** The matrix as a vector of rows. From OCaml, use [Matrix], which is this over
    [Array] with its representation hidden. *)
Module Make (Vec : VecSig) <: MatSig.
  (** The vertices by index, and the rows. *)
  Record matrix (V W : Type) := mkmatrix {
    verts : Vec.t V;                 (** The vertices. *)
    rows  : Vec.t (Vec.t (cell W))   (** The cells, by source and then target. *)
  }.
  Arguments mkmatrix {V W}. Arguments verts {V W}. Arguments rows {V W}.

  (** A matrix over vertices [V], with edge weights [W]. *)
  Definition t : Type -> Type -> Type := matrix.

  (** The number of vertices. *)
  Definition size {V W} (m : t V W) : nat := Vec.length (verts m).

  (** The vertices, in the order of their indexes. *)
  Definition vertices_of {V W} (m : t V W) : list V := Vec.to_list (verts m).

  (** [get m i j]: the cell at [i], [j]; [NoEdge] if an index is too large. *)
  Definition get {V W} (m : t V W) (i j : nat) : cell W :=
    if lt_dec i (size m) then
      if lt_dec j (size m) then
        match lt_dec i (Vec.length (rows m)) with
        | left Hi =>
            let row := Vec.get (rows m) i Hi in
            match lt_dec j (Vec.length row) with
            | left Hj => Vec.get row j Hj
            | right _ => NoEdge
            end
        | right _ => NoEdge
        end
      else NoEdge
    else NoEdge.

  (** [make vs f]: the matrix over [vs], with the cell [f u v] from [u] to
      [v]. *)
  Definition make {V W} (vs : list V) (f : V -> V -> cell W) : t V W :=
    mkmatrix (Vec.of_list vs)
             (Vec.of_list (map (fun u => Vec.of_list (map (f u) vs)) vs)).

  (** [mapi f m]: [m] with [f i j c] in place of each cell [c]. *)
  Definition mapi {V W W'} (f : nat -> nat -> cell W -> cell W') (m : t V W) : t V W' :=
    mkmatrix (verts m)
             (Vec.init (size m) (fun i => Vec.init (size m) (fun j => f i j (get m i j)))).

  Lemma size_spec V W (m : t V W) : size m = length (vertices_of m).
  Proof. symmetry. apply Vec.length_to_list. Qed.

  Lemma get_outside V W (m : t V W) i j :
    ~ (i < size m /\ j < size m) -> get m i j = NoEdge.
  Proof.
    intro H. unfold get. destruct (lt_dec i (size m)); [| reflexivity].
    destruct (lt_dec j (size m)); [| reflexivity]. exfalso. auto.
  Qed.

  (* the element of a vector that was made from a list *)
  Lemma get_of_list A (l : list A) i H : nth_error l i = Some (Vec.get (Vec.of_list l) i H).
  Proof. rewrite <- Vec.get_to_list. rewrite Vec.to_list_of_list. reflexivity. Qed.

  Lemma length_of_list A (l : list A) : Vec.length (Vec.of_list l) = length l.
  Proof. rewrite <- Vec.length_to_list, Vec.to_list_of_list. reflexivity. Qed.

  Lemma vertices_make V W vs (f : V -> V -> cell W) : vertices_of (make vs f) = vs.
  Proof. apply Vec.to_list_of_list. Qed.

  Lemma get_make V W vs (f : V -> V -> cell W) i j u v :
    nth_error vs i = Some u -> nth_error vs j = Some v -> get (make vs f) i j = f u v.
  Proof.
    intros Hu Hv.
    assert (Li : i < length vs) by (apply nth_error_Some; congruence).
    assert (Lj : j < length vs) by (apply nth_error_Some; congruence).
    unfold get, size. cbn [make verts rows]. rewrite length_of_list.
    destruct (lt_dec i (length vs)); [| contradiction].
    destruct (lt_dec j (length vs)); [| contradiction].
    destruct (lt_dec i _) as [Hi | Hi]; [| rewrite length_of_list, length_map in Hi; contradiction].
    cbv zeta. pose proof (get_of_list _ _ _ Hi) as Hrow.
    rewrite nth_error_map, Hu in Hrow. cbn in Hrow. injection Hrow as Hrow.
    destruct (lt_dec j _) as [Hj | Hj].
    - revert Hj. rewrite <- Hrow. intro Hj. pose proof (get_of_list _ _ _ Hj) as Hc.
      rewrite nth_error_map, Hv in Hc. cbn in Hc. injection Hc as Hc. symmetry. exact Hc.
    - exfalso. apply Hj. rewrite <- Hrow, length_of_list, length_map. exact Lj.
  Qed.

  Lemma vertices_mapi V W W' (f : nat -> nat -> cell W -> cell W') (m : t V W) :
    vertices_of (mapi f m) = vertices_of m.
  Proof. reflexivity. Qed.

  Lemma get_mapi V W W' (f : nat -> nat -> cell W -> cell W') (m : t V W) i j :
    i < size m -> j < size m -> get (mapi f m) i j = f i j (get m i j).
  Proof.
    intros Li Lj. unfold get at 1. change (size (mapi f m)) with (size m). cbn [mapi rows].
    destruct (lt_dec i (size m)); [| contradiction].
    destruct (lt_dec j (size m)); [| contradiction].
    destruct (lt_dec i _) as [Hi | Hi]; [| rewrite Vec.length_init in Hi; contradiction].
    cbv zeta. rewrite Vec.get_init.
    destruct (lt_dec j _) as [Hj | Hj]; [| rewrite Vec.length_init in Hj; contradiction].
    apply Vec.get_init.
  Qed.
End Make.

(** ** Indexes *)

(** [index_from i vs]: each vertex of [vs] with its index, counting from [i]. *)
Fixpoint index_from {V : Type} (i : nat) (vs : list V) : list (nat * V) :=
  match vs with
  | []      => []
  | v :: vs => (i, v) :: index_from (S i) vs
  end.

Lemma in_index_from {V : Type} (vs : list V) k i v :
  In (i, v) (index_from k vs) <-> exists j, i = k + j /\ nth_error vs j = Some v.
Proof.
  revert k. induction vs as [| x vs IH]; intro k; cbn.
  - split; [contradiction | intros ([| j] & _ & E); discriminate].
  - rewrite IH. split.
    + intros [[= <- <-] | (j & -> & E)].
      * exists 0. split; [lia | reflexivity].
      * exists (S j). split; [lia | exact E].
    + intros ([| j] & -> & E); cbn in E.
      * left. injection E as ->. f_equal. lia.
      * right. exists j. split; [lia | exact E].
Qed.

(** [entries vs get]: the edges of the matrix with the vertices [vs] and the
    cells [get i j], with their weights, row by row. *)
Definition entries {V W : Type} (vs : list V) (get : nat -> nat -> cell W)
  : list (V * V * option W) :=
  let ivs := index_from 0 vs in
  flat_map (fun iu =>
    flat_map (fun jv =>
      match get (fst iu) (fst jv) with
      | Edge ow => [(snd iu, snd jv, ow)]
      | NoEdge  => []
      end) ivs) ivs.

Section IndexOf.
  Context {V : Type} `{!DecEq V}.

  (** [index_of v vs]: the first index of [v] in [vs]. *)
  Fixpoint index_of (v : V) (vs : list V) : option nat :=
    match vs with
    | []      => None
    | x :: vs => if dec_eq v x then Some 0 else option_map S (index_of v vs)
    end.

  Lemma index_of_some v vs i : index_of v vs = Some i -> nth_error vs i = Some v.
  Proof.
    revert i. induction vs as [| x vs IH]; intros i; cbn; [discriminate |].
    destruct (dec_eq v x) as [-> | _]; [intros [= <-]; reflexivity |].
    destruct (index_of v vs) as [j|]; cbn; [| discriminate].
    intros [= <-]. apply IH. reflexivity.
  Qed.

  Lemma index_of_in v vs : In v vs -> exists i, index_of v vs = Some i.
  Proof.
    induction vs as [| x vs IH]; cbn; [contradiction |]. intro Hin.
    destruct (dec_eq v x) as [_ | Hne]; [exists 0; reflexivity |].
    destruct IH as [i Hi]; [destruct Hin; [congruence | assumption] |].
    exists (S i). rewrite Hi. reflexivity.
  Qed.

  Lemma index_of_nth v vs i : NoDup vs -> nth_error vs i = Some v -> index_of v vs = Some i.
  Proof.
    intros Hnd Hi. destruct (index_of_in v vs (nth_error_In _ _ Hi)) as [j Hj].
    rewrite Hj. f_equal. apply (proj1 (NoDup_nth_error vs) Hnd).
    - apply nth_error_Some. rewrite (index_of_some _ _ _ Hj). discriminate.
    - rewrite (index_of_some _ _ _ Hj), Hi. reflexivity.
  Qed.
End IndexOf.

(** ** A matrix is a graph *)

(** The spec's read-only classes for a matrix, with their laws. A matrix is
    well formed when it has no vertex twice. These look a vertex up by scanning
    the list of vertices: they are here to state theorems, not to be run. *)
Module View (Mat : MatSig).
  (** A matrix is symmetric when the cell at [i], [j] is the one at [j], [i]:
      the matrix of an undirected graph is (UndirectedMatrix.v). *)
  Definition symmetric {V W : Type} (m : Mat.t V W) : Prop :=
    forall i j, Mat.get m i j = Mat.get m j i.

  Section Ops.
    Context {V W : Type} `{!DecEq V}.
    Implicit Types (m : Mat.t V W) (u v : V).

    (** [at_ m u v]: the cell from the vertex [u] to the vertex [v]. *)
    Definition at_ m u v : cell W :=
      match index_of u (Mat.vertices_of m), index_of v (Mat.vertices_of m) with
      | Some i, Some j => Mat.get m i j
      | _, _           => NoEdge
      end.

    (** Whether a cell holds an edge. *)
    Definition is_edge (c : cell W) : bool :=
      match c with NoEdge => false | Edge _ => true end.
  End Ops.

  #[export] Instance ops {V W : Type} `{!DecEq V} : GraphOps V (Mat.t V W) := {
    vertices m := Mat.vertices_of m;
    succs m u  := filter (fun v => is_edge (at_ m u v)) (Mat.vertices_of m)
  }.
  #[export] Instance gwf {V W : Type} : GraphWf (Mat.t V W) :=
    fun m => NoDup (Mat.vertices_of m).
  #[export] Instance pops {V W : Type} `{!DecEq V} : PredOps V (Mat.t V W) :=
    fun m v => filter (fun u => is_edge (at_ m u v)) (Mat.vertices_of m).
  #[export] Instance wops {V W : Type} `{!DecEq V} : Weighted V W (Mat.t V W) :=
    fun m u v => match at_ m u v with NoEdge => None | Edge ow => ow end.

  Section Proofs.
    Context {V W : Type} `{!DecEq V}.
    Implicit Types (m : Mat.t V W) (u v : V).

    Lemma at_vertex m u v ow :
      at_ m u v = Edge ow -> In u (Mat.vertices_of m) /\ In v (Mat.vertices_of m).
    Proof.
      unfold at_. destruct (index_of u _) as [i|] eqn:Hi; [| discriminate].
      destruct (index_of v _) as [j|] eqn:Hj; [| discriminate]. intros _.
      split; eapply nth_error_In, index_of_some; eassumption.
    Qed.

    (** The edges are the cells that hold one. *)
    Lemma edge_at m u v : edge m u v <-> exists ow, at_ m u v = Edge ow.
    Proof.
      unfold edge, vertex. cbn. rewrite filter_In. split.
      - intros (_ & _ & He). destruct (at_ m u v) as [| ow]; [discriminate |].
        exists ow. reflexivity.
      - intros [ow He]. destruct (at_vertex m u v ow He) as [Hu Hv].
        rewrite He. auto.
    Qed.

    (** ...and their weights are the weights in the cells. *)
    Lemma at_edge m u v ow : at_ m u v = Edge ow <-> edge m u v /\ weight m u v = ow.
    Proof.
      unfold weight, wops. rewrite edge_at. split.
      - intro He. rewrite He. split; [exists ow; reflexivity | reflexivity].
      - intros [[ow' He] Hw]. rewrite He in Hw |- *. congruence.
    Qed.

    (** Reading by index is reading by vertex. *)
    Lemma at_index m i j u v :
      wf m ->
      nth_error (Mat.vertices_of m) i = Some u -> nth_error (Mat.vertices_of m) j = Some v ->
      at_ m u v = Mat.get m i j.
    Proof.
      intros Hm Hu Hv. unfold at_.
      rewrite (index_of_nth u _ i Hm Hu), (index_of_nth v _ j Hm Hv). reflexivity.
    Qed.

    Lemma at_make vs (f : V -> V -> cell W) u v :
      In u vs -> In v vs -> at_ (Mat.make vs f) u v = f u v.
    Proof.
      intros Hu Hv. unfold at_. rewrite Mat.vertices_make.
      destruct (index_of_in u vs Hu) as [i Hi], (index_of_in v vs Hv) as [j Hj].
      rewrite Hi, Hj. apply Mat.get_make; apply index_of_some; assumption.
    Qed.

    Lemma in_entries m u v ow :
      wf m ->
      In (u, v, ow) (entries (Mat.vertices_of m) (Mat.get m)) <->
      edge m u v /\ weight m u v = ow.
    Proof.
      intro Hm. rewrite <- at_edge. unfold entries. rewrite in_flat_map. split.
      - intros ([i x] & Hi & Hin). apply in_flat_map in Hin as ([j y] & Hj & Hin).
        apply in_index_from in Hi as (i' & -> & Hi), Hj as (j' & -> & Hj). cbn in Hin.
        destruct (Mat.get m i' j') as [| c] eqn:Hc; [contradiction |].
        destruct Hin as [[= -> -> ->] | []].
        rewrite (at_index m i' j' u v Hm Hi Hj). exact Hc.
      - unfold at_. destruct (index_of u _) as [i|] eqn:Hi; [| discriminate].
        destruct (index_of v _) as [j|] eqn:Hj; [| discriminate]. intro Hc.
        apply index_of_some in Hi, Hj.
        exists (i, u). split; [apply in_index_from; exists i; auto |].
        apply in_flat_map. exists (j, v). split; [apply in_index_from; exists j; auto |].
        cbn. rewrite Hc. left. reflexivity.
    Qed.
  End Proofs.

  #[export] Instance laws {V W : Type} `{!DecEq V} : GraphLaws V (Mat.t V W).
  Proof.
    constructor.
    - intros m Hm. exact Hm.
    - intros m u Hm _. apply NoDup_filter, Hm.
    - intros m u v _ _ Hin. apply filter_In in Hin as [Hv _]. exact Hv.
  Qed.

  #[export] Instance pred_laws {V W : Type} `{!DecEq V} : PredLaws V (Mat.t V W).
  Proof.
    constructor.
    - intros m v Hm _. apply NoDup_filter, Hm.
    - intros m u v _ Hv. unfold edge, vertex, preds, pops. cbn. rewrite !filter_In.
      unfold vertex in Hv. cbn in Hv. tauto.
  Qed.

  #[export] Instance weighted_laws {V W : Type} `{!DecEq V} : WeightedLaws V W (Mat.t V W).
  Proof.
    constructor. intros m u v w _ Hw. apply edge_at. unfold weight, wops in Hw.
    destruct (at_ m u v) as [| ow]; [discriminate | exists ow; reflexivity].
  Qed.
End View.
