(** * Between an undirected graph and its matrix

    An undirected edge [u - v] fills two cells, [u] to [v] and [v] to [u], with
    the same weight: the matrix is [symmetric] (Matrix.v).

    - [UndirectedConversions] has the two functions. [to_matrix] is the matrix
      of a graph. [of_matrix] is the graph of a matrix, or [None] if no
      undirected graph has that matrix.
    - [Laws] proves that the matrix of a graph is symmetric ([to_matrix_sym]),
      that converting there and back gives the same graph ([of_to_matrix],
      [to_of_matrix]), and exactly when [of_matrix] gives one
      ([of_matrix_some]).

    GraphMatrix.v does the same for directed graphs, whose matrix can be any. *)

From Stdlib Require Import List Bool Compare_dec Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphWeight GraphEquiv.
From Fungi.model Require Import Matrix.
From Fungi.model Require UGraph.
From Fungi.transform Require Import Convert.
From Fungi.transform Require UndirectedBuild.

(** ** Checking that a matrix is symmetric *)

(** [cell_equal equal c d]: whether two cells are the same, with [equal] to
    compare weights. *)
Definition cell_equal {W : Type} (equal : W -> W -> bool) (c d : cell W) : bool :=
  match c, d with
  | NoEdge, NoEdge               => true
  | Edge None, Edge None         => true
  | Edge (Some x), Edge (Some y) => equal x y
  | _, _                         => false
  end.

(** [is_symmetric equal vs get]: whether the matrix with the vertices [vs] and
    the cells [get i j] has the same cell at [i], [j] as at [j], [i]. *)
Definition is_symmetric {V W : Type} (equal : W -> W -> bool)
    (vs : list V) (get : nat -> nat -> cell W) : bool :=
  let ivs := index_from 0 vs in
  forallb (fun iu =>
    forallb (fun jv =>
      cell_equal equal (get (fst iu) (fst jv)) (get (fst jv) (fst iu))) ivs) ivs.

(** ** The conversions *)

(** The conversions between the undirected graph [U] and the matrix [Mat]. From
    OCaml, use [Convert.Make_matrix_undirected], which is this with [Matrix]
    for [Mat]. *)
Module UndirectedConversions (Mat : MatSig) (U : UGraph.UndirectedSig).

  (** [to_matrix g]: the matrix of [g], which has every edge both ways. Index
      [i] is the [i]th vertex of [U.vertices_of g]. It looks up every pair of
      vertices in [g]. *)
  Definition to_matrix {W : Type} (g : U.graph W) : Mat.t U.elt W :=
    Mat.make (U.vertices_of g)
      (fun u v => if U.has_edge g u v then Edge (U.weight_of g u v) else NoEdge).

  (** [add_vertices vs g]: [g] with the vertices [vs]. *)
  Definition add_vertices {W : Type} (vs : list U.elt) (g : U.graph W) : U.graph W :=
    fold_left (fun g v => U.add_vertex v g) vs g.

  (** [add_entries es g]: [g] with the edges [es], and their weights. *)
  Definition add_entries {W : Type} (es : list (U.elt * U.elt * option W)) (g : U.graph W)
    : U.graph W :=
    fold_left (fun g e =>
      match snd e with
      | Some w => U.add_weight w (fst (fst e)) (snd (fst e)) g
      | None   => U.add_edge (fst (fst e)) (snd (fst e)) g
      end) es g.

  (** [of_matrix equal m]: the graph with the vertices, edges and weights of
      [m]. It is [None] if [m] is not symmetric, with [equal] to compare
      weights, or has a vertex twice: no undirected graph has that matrix. *)
  Definition of_matrix {W : Type} (equal : W -> W -> bool) (m : Mat.t U.elt W)
    : option (U.graph W) :=
    let vs := Mat.vertices_of m in
    if is_symmetric equal vs (Mat.get m) then
      let g := add_vertices vs U.empty in
      (* a vertex that comes twice is added once *)
      if lt_dec (length (U.vertices_of g)) (Mat.size m) then None
      else Some (add_entries (entries vs (Mat.get m)) g)
    else None.
End UndirectedConversions.

(** ** It is the same graph *)

Module Laws (Mat : MatSig) (U : UGraph.UndirectedSig).
  Include UndirectedConversions Mat U.
  Module MatView := View Mat.
  Module UB := UndirectedBuild.Laws U.
  Import MatView UB UB.UI.

  Section Laws.
    Context {W : Type} {dec : DecEq U.elt}.
    Implicit Types (g : U.graph W) (m : Mat.t U.elt W) (u v x y : U.elt) (i j : nat).

    (* the same vertices, edges and weights *)
    #[local] Notation "g == h" := (wequiv (V := U.elt) (W := W) g h) (at level 70).

    (** A matrix is well formed when it has no vertex twice. *)
    Definition mat_wf m : Prop := NoDup (Mat.vertices_of m).

    (** *** From a graph to its matrix *)

    (** The indexes follow the order of the vertices in the graph. *)
    Theorem to_matrix_vertices g : Mat.vertices_of (to_matrix g) = U.vertices_of g.
    Proof. apply Mat.vertices_make. Qed.

    Theorem to_matrix_wf g : mat_wf (to_matrix g).
    Proof. unfold mat_wf. rewrite to_matrix_vertices. apply U.vertices_of_nodup. Qed.

    (** The matrix of an undirected graph is symmetric. *)
    Theorem to_matrix_sym g : symmetric (to_matrix g).
    Proof.
      intros i j.
      destruct (nth_error (U.vertices_of g) i) as [u |] eqn:Hi;
        [destruct (nth_error (U.vertices_of g) j) as [v |] eqn:Hj |].
      - unfold to_matrix.
        rewrite (Mat.get_make _ _ _ _ i j u v Hi Hj), (Mat.get_make _ _ _ _ j i v u Hj Hi).
        rewrite (U.has_edge_sym g u v), (U.weight_of_sym g u v). reflexivity.
      - apply nth_error_None in Hj.
        rewrite !Mat.get_outside; [reflexivity | |];
          rewrite Mat.size_spec, to_matrix_vertices; lia.
      - apply nth_error_None in Hi.
        rewrite !Mat.get_outside; [reflexivity | |];
          rewrite Mat.size_spec, to_matrix_vertices; lia.
    Qed.

    Lemma at_to_matrix g u v ow :
      at_ (to_matrix g) u v = Edge ow <-> edge g u v /\ weight g u v = ow.
    Proof.
      rewrite edge_iff. split.
      - intro He. destruct (at_vertex _ _ _ _ He) as [Hu Hv].
        rewrite to_matrix_vertices in Hu, Hv. unfold to_matrix in He.
        rewrite (at_make _ _ u v Hu Hv) in He.
        destruct (U.has_edge g u v); [| discriminate].
        split; [reflexivity | injection He as <-; reflexivity].
      - intros [He Hw]. destruct (U.has_edge_vertex g u v He) as [Hu Hv].
        apply U.vertices_of_spec in Hu, Hv. unfold to_matrix.
        rewrite (at_make _ _ u v Hu Hv), He. f_equal. exact Hw.
    Qed.

    (** The matrix holds the same graph. *)
    Theorem to_matrix_equiv g : g == to_matrix g.
    Proof.
      split; [split |].
      - intro v. unfold vertex. cbn. rewrite to_matrix_vertices. reflexivity.
      - intros u v. rewrite edge_at. split.
        + intro He. exists (weight g u v). apply at_to_matrix; auto.
        + intros [ow He]. apply (at_to_matrix g u v ow) in He. apply He.
      - intros u v He. symmetry.
        exact (proj2 (proj1 (at_edge _ u v _) (proj2 (at_to_matrix g u v _) (conj He eq_refl)))).
    Qed.

    (** *** Adding vertices and edges one by one

        [add_vertices] and [add_entries] are [build] (Convert.v), whose lemmas
        are in UndirectedBuild.v. *)

    Lemma add_vertices_vertex vs g x :
      U.has_vertex (add_vertices vs g) x = true <-> U.has_vertex g x = true \/ In x vs.
    Proof. exact (copy_vertices_vertex vs g x). Qed.

    Lemma add_entries_build vs es :
      add_entries es (add_vertices vs (U.empty : U.graph W)) = build vs es.
    Proof.
      unfold build. change (copy_vertices vs gc_empty) with (add_vertices vs (U.empty : U.graph W)).
      generalize (add_vertices vs (U.empty : U.graph W)) as g.
      induction es as [| [[u v] [w |]] es IH]; intro g; [reflexivity | apply IH | apply IH].
    Qed.

    (** *** From a matrix to its graph *)

    Section Equal.
      Context (equal : W -> W -> bool).

      Lemma is_symmetric_iff m :
        is_symmetric equal (Mat.vertices_of m) (Mat.get m) = true <->
        forall i j, i < Mat.size m -> j < Mat.size m ->
                    cell_equal equal (Mat.get m i j) (Mat.get m j i) = true.
      Proof.
        unfold is_symmetric. rewrite forallb_forall. split.
        - intros H i j Hi Hj. rewrite Mat.size_spec in Hi, Hj.
          destruct (nth_error (Mat.vertices_of m) i) as [u |] eqn:Hu;
            [| apply nth_error_None in Hu; lia].
          destruct (nth_error (Mat.vertices_of m) j) as [v |] eqn:Hv;
            [| apply nth_error_None in Hv; lia].
          assert (Hiu : In (i, u) (index_from 0 (Mat.vertices_of m)))
            by (apply in_index_from; exists i; auto).
          pose proof (H _ Hiu) as Hrow. rewrite forallb_forall in Hrow.
          apply (Hrow (j, v)). apply in_index_from. exists j. auto.
        - intros H [i u] Hi. apply forallb_forall. intros [j v] Hj.
          apply in_index_from in Hi as (i' & -> & Hi), Hj as (j' & -> & Hj). cbn.
          apply H; rewrite Mat.size_spec; apply nth_error_Some; congruence.
      Qed.

      Lemma is_symmetric_sound m :
        (forall a b, equal a b = true -> a = b) ->
        is_symmetric equal (Mat.vertices_of m) (Mat.get m) = true -> symmetric m.
      Proof.
        intros Heq H i j. rewrite is_symmetric_iff in H.
        destruct (lt_dec i (Mat.size m)) as [Hi | Hi];
          [destruct (lt_dec j (Mat.size m)) as [Hj | Hj] |];
          [| rewrite !Mat.get_outside by lia; reflexivity
           | rewrite !Mat.get_outside by lia; reflexivity].
        specialize (H i j Hi Hj).
        destruct (Mat.get m i j) as [| [a |]], (Mat.get m j i) as [| [b |]];
          cbn in H; try discriminate; try reflexivity.
        apply Heq in H as ->. reflexivity.
      Qed.

      Lemma is_symmetric_complete m :
        (forall a, equal a a = true) ->
        symmetric m -> is_symmetric equal (Mat.vertices_of m) (Mat.get m) = true.
      Proof.
        intros Hrefl Hs. apply is_symmetric_iff. intros i j _ _. rewrite (Hs i j).
        destruct (Mat.get m j i) as [| [a |]]; cbn; auto.
      Qed.

      (* counting the vertices finds one that comes twice *)
      Lemma count_iff m :
        ~ length (U.vertices_of (add_vertices (Mat.vertices_of m) (U.empty : U.graph W)))
            < Mat.size m <-> mat_wf m.
      Proof.
        unfold mat_wf. rewrite Mat.size_spec.
        set (vs := Mat.vertices_of m). set (us := U.vertices_of _).
        assert (Hin : forall v, In v us <-> In v vs).
        { intro v. unfold us. rewrite U.vertices_of_spec, add_vertices_vertex, U.has_vertex_empty.
          intuition discriminate. }
        assert (Hus : NoDup us) by apply U.vertices_of_nodup. split.
        - intro Hlen. apply (NoDup_incl_NoDup Hus); [lia |]. intros v. apply Hin.
        - intros Hvs Hlen. assert (Hle : length vs <= length us); [| lia].
          apply (NoDup_incl_length Hvs). intros v. apply Hin.
      Qed.

      Lemma at_sym m u v : symmetric m -> at_ m u v = at_ m v u.
      Proof.
        intro Hs. unfold at_.
        destruct (index_of u _), (index_of v _); try reflexivity. apply Hs.
      Qed.

      Lemma build_equiv m :
        mat_wf m -> symmetric m ->
        m == add_entries (entries (Mat.vertices_of m) (Mat.get m))
                         (add_vertices (Mat.vertices_of m) U.empty).
      Proof.
        intros Hm Hs. rewrite add_entries_build. apply build_spec.
        - intro v. reflexivity.
        - intros u v ow Hin. apply (in_entries m u v ow Hm), Hin.
        - intros u v He. exists (weight m u v). left. apply (in_entries m u v _ Hm). auto.
        - intros u v He. split.
          + apply edge_at in He as [ow Hc]. apply edge_at. exists ow.
            rewrite (at_sym m v u Hs). exact Hc.
          + unfold weight, wops. rewrite (at_sym m v u Hs). reflexivity.
      Qed.

      (** When [of_matrix] gives a graph, it is the graph of [m], and nothing of
          [m] was lost. There is nothing to check first. *)
      Theorem of_matrix_equiv m g :
        (forall a b, equal a b = true -> a = b) ->
        of_matrix equal m = Some g -> m == g.
      Proof.
        intros Heq. unfold of_matrix.
        destruct (is_symmetric _ _ _) eqn:Hs; [| discriminate].
        destruct (lt_dec _ _) as [| Hlen]; [discriminate |]. intros [= <-].
        apply build_equiv; [apply count_iff, Hlen | apply (is_symmetric_sound m Heq Hs)].
      Qed.

      (** It gives one exactly when [m] is symmetric and has no vertex twice. *)
      Theorem of_matrix_some m :
        (forall a b, equal a b = true <-> a = b) ->
        (exists g, of_matrix equal m = Some g) <-> symmetric m /\ mat_wf m.
      Proof.
        intro Heq. unfold of_matrix. split.
        - intros [g Hg]. destruct (is_symmetric _ _ _) eqn:Hs; [| discriminate].
          destruct (lt_dec _ _) as [| Hlen]; [discriminate |].
          split; [| apply count_iff, Hlen].
          apply is_symmetric_sound; [| exact Hs]. intros a b. apply Heq.
        - intros [Hs Hm].
          rewrite (is_symmetric_complete m (fun a => proj2 (Heq a a) eq_refl) Hs).
          destruct (lt_dec _ _) as [Hlen |]; [| eexists; reflexivity].
          exfalso. exact (proj2 (count_iff m) Hm Hlen).
      Qed.

      (** *** There and back *)

      (** Converting a graph to its matrix always converts back, to the same
          graph.
<<
        g  ------ to_matrix ------>  .
         \                           |
           \  identity               | of_matrix equal
             \                       v
               ------------------->  ==
>>
*)
      Theorem of_to_matrix g :
        (forall a b, equal a b = true <-> a = b) ->
        exists g', of_matrix equal (to_matrix g) = Some g' /\ g' == g.
      Proof.
        intro Heq.
        destruct (proj2 (of_matrix_some (to_matrix g) Heq)
                    (conj (to_matrix_sym g) (to_matrix_wf g))) as [g' Hg'].
        exists g'. split; [exact Hg' |].
        apply (wequiv_trans _ (to_matrix g) _); apply wequiv_sym.
        - exact (of_matrix_equiv _ g' (fun a b => proj1 (Heq a b)) Hg').
        - apply to_matrix_equiv.
      Qed.

      (** ...and a matrix that converts to a graph is the matrix of that graph.
<<
        m  ---- of_matrix equal ----->  .
         \                              |
           \  identity                  | to_matrix
             \                          v
               ---------------------->  ==
>>
*)
      Theorem to_of_matrix m g :
        (forall a b, equal a b = true -> a = b) ->
        of_matrix equal m = Some g -> to_matrix g == m.
      Proof.
        intros Heq Hg. apply (wequiv_trans _ g _); apply wequiv_sym.
        - apply to_matrix_equiv.
        - exact (of_matrix_equiv m g Heq Hg).
      Qed.
    End Equal.
  End Laws.
End Laws.
