(** * Between a graph and its matrix

    - [Conversions] has the two functions: [to_matrix], the matrix of a graph,
      and [of_matrix], the graph of a matrix. They work for any directed graph,
      so for adjacency sets and for arc lists alike.
    - [Laws] proves that both keep the vertices, edges and weights, and that
      converting there and back gives the same graph.
    - [AdjArcMatrix] puts the three formats together: whichever way round you
      convert between adjacency sets, arc lists and matrices, you get the same
      graph.

    Each theorem has its diagram above it, drawn as in AdjArc.v: an arrow is a
    function, a dot is the graph that it gives, and [==] marks where two ways
    round meet. *)

From Stdlib Require Import List Bool.
Import ListNotations.
From Fungi.spec      Require Import Graph GraphCons GraphWeight GraphEquiv.
From Fungi.model     Require Import Directed Matrix.
From Fungi.transform Require Import Convert.
From Fungi.transform Require        AdjArc.

(** ** The conversions *)

(** The conversions between the graph [G] and the matrix [Mat]. From OCaml, use
    [Convert.Make_matrix], which is this with [Matrix] for [Mat]. *)
Module Conversions (Mat : MatSig) (G : DirectedSig).

  #[local] Hint Extern 0 (GraphCons _ (G.graph ?W)) =>
    exact (@Build_GraphCons G.elt (G.graph W) (@G.empty W) (@G.add_vertex W) (@G.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (G.graph ?W)) => exact (@G.add_weight W) : typeclass_instances.

  (** [to_matrix g]: the matrix of [g]. Index [i] is the [i]th vertex of
      [G.vertices_of g]. It looks up every pair of vertices in [g], so it is fast
      when lookups in [g] are, as with adjacency sets. *)
  Definition to_matrix {W : Type} (g : G.graph W) : Mat.t G.elt W :=
    Mat.make (G.vertices_of g)
      (fun u v => if G.has_edge g u v then Edge (G.weight_of g u v) else NoEdge).

  (** [entries m]: the edges of [m] with their weights, row by row. *)
  Definition entries {V W : Type} (m : Mat.t V W) : list (V * V * option W) :=
    let vs := index_from 0 (Mat.vertices_of m) in
    flat_map (fun iu =>
      flat_map (fun jv =>
        match Mat.get m (fst iu) (fst jv) with
        | Edge ow => [(snd iu, snd jv, ow)]
        | NoEdge  => []
        end) vs) vs.

  (** [of_matrix m]: the graph with the vertices, edges and weights of [m]. [m]
      must not have a vertex twice; the matrix of a graph never does. *)
  Definition of_matrix {W : Type} (m : Mat.t G.elt W) : G.graph W :=
    Eval cbv beta iota delta
      [build copy_entry copy_vertices gc_empty gc_vertex gc_edge gc_weight]
    in build (Mat.vertices_of m) (entries m).
End Conversions.

(** ** It is the same graph *)

Module Laws (Mat : MatSig) (G : DirectedSig).
  Include Conversions Mat G.
  Module MatView := View Mat.
  Import MatView.

  (* The spec's instances for [G], as in UGraph.v. *)
  #[local] Hint Extern 0 (GraphOps _ (G.graph ?W)) =>
    exact (@Build_GraphOps G.elt (G.graph W) (@G.vertices_of W) (@G.succs_of W)) : typeclass_instances.
  #[local] Hint Extern 0 (GraphCons _ (G.graph ?W)) =>
    exact (@Build_GraphCons G.elt (G.graph W) (@G.empty W) (@G.add_vertex W) (@G.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (GraphWf (G.graph ?W)) => exact (@G.inv W) : typeclass_instances.
  #[local] Hint Extern 0 (Weighted _ _ (G.graph ?W)) => exact (@G.weight_of W) : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (G.graph ?W)) => exact (@G.add_weight W) : typeclass_instances.
  #[local] Existing Instances G.laws G.weighted_laws G.cons_laws G.weighted_cons_laws.

  Section Laws.
    (* Seeing a matrix as a graph takes an equality on vertices. Any will do:
       below, two graphs with equalities of their own share a matrix. *)
    Context {W : Type} {dec : DecEq G.elt}.
    Implicit Types (g : G.graph W) (m : Mat.t G.elt W) (u v : G.elt) (i j : nat).

    (* the same vertices, edges and weights *)
    #[local] Notation "g == h" := (wequiv (V := G.elt) (W := W) g h) (at level 70).

    (** A matrix is well formed when it has no vertex twice. *)
    Definition mat_wf m : Prop := NoDup (Mat.vertices_of m).

    (** *** From a graph to its matrix *)

    (** The indexes follow the order of the vertices in the graph. *)
    Theorem to_matrix_vertices g : Mat.vertices_of (to_matrix g) = G.vertices_of g.
    Proof. apply Mat.vertices_make. Qed.

    (** What each cell holds. *)
    Theorem to_matrix_get g i j u v :
      nth_error (G.vertices_of g) i = Some u -> nth_error (G.vertices_of g) j = Some v ->
      Mat.get (to_matrix g) i j =
        if G.has_edge g u v then Edge (G.weight_of g u v) else NoEdge.
    Proof.
      intros Hu Hv. unfold to_matrix. rewrite (Mat.get_make _ _ _ _ i j u v Hu Hv). reflexivity.
    Qed.

    Theorem to_matrix_wf g : G.inv g -> mat_wf (to_matrix g).
    Proof.
      intro Hg. unfold mat_wf. rewrite to_matrix_vertices.
      exact (vertices_nodup (G := G.graph W) g Hg).
    Qed.

    Lemma at_to_matrix g u v ow :
      G.inv g -> at_ (to_matrix g) u v = Edge ow <-> edge g u v /\ weight g u v = ow.
    Proof.
      intro Hg. split.
      - intro He. destruct (at_vertex _ _ _ _ He) as [Hu Hv].
        rewrite to_matrix_vertices in Hu, Hv. unfold to_matrix in He.
        rewrite (at_make _ _ u v Hu Hv) in He.
        destruct (G.has_edge g u v) eqn:Huv; [| discriminate].
        split; [apply G.has_edge_spec, Huv | injection He as <-; reflexivity].
      - intros [He Hw]. unfold to_matrix.
        rewrite (at_make _ _ u v (edge_vertex_l g u v He) (edge_vertex_r g u v Hg He)).
        rewrite (proj2 (G.has_edge_spec g u v) He). f_equal. exact Hw.
    Qed.

    Theorem to_matrix_equiv g : G.inv g -> g == to_matrix g.
    Proof.
      intro Hg. split; [split |].
      - intro v. unfold vertex. cbn. rewrite to_matrix_vertices. reflexivity.
      - intros u v. rewrite edge_at. split.
        + intro He. exists (weight g u v). apply at_to_matrix; auto.
        + intros [ow He]. apply (at_to_matrix g u v ow Hg) in He. apply He.
      - intros u v He. symmetry.
        exact (proj2 (proj1 (at_edge _ u v _) (proj2 (at_to_matrix g u v _ Hg) (conj He eq_refl)))).
    Qed.

    (** *** From a matrix to its graph *)

    Lemma in_entries m u v ow :
      mat_wf m -> In (u, v, ow) (entries m) <-> edge m u v /\ weight m u v = ow.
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

    Lemma of_matrix_spec m : mat_wf m -> G.inv (of_matrix m) /\ m == of_matrix m.
    Proof.
      intro Hm.
      refine (build_spec (L1 := MatView.laws) (G2 := G.graph W) m
                (Mat.vertices_of m) (entries m) Hm _ _).
      - intro v. reflexivity.
      - intros u v ow. apply in_entries, Hm.
    Qed.

    Theorem of_matrix_inv m : mat_wf m -> G.inv (of_matrix m).
    Proof. intro Hm. apply of_matrix_spec, Hm. Qed.

    Theorem of_matrix_equiv m : mat_wf m -> m == of_matrix m.
    Proof. intro Hm. apply of_matrix_spec, Hm. Qed.

    (** *** There and back *)

    (**
<<
        g  ------ to_matrix ------>  .
         \                           |
           \  identity               | of_matrix
             \                       v
               ------------------->  ==
>>
*)
    Theorem of_to_matrix g : G.inv g -> of_matrix (to_matrix g) == g.
    Proof.
      intro Hg. apply (wequiv_trans _ (to_matrix g) _); apply wequiv_sym.
      - apply of_matrix_equiv, to_matrix_wf, Hg.
      - apply to_matrix_equiv, Hg.
    Qed.

    (**
<<
        m  ------ of_matrix ------>  .
         \                           |
           \  identity               | to_matrix
             \                       v
               ------------------->  ==
>>
*)
    Theorem to_of_matrix m : mat_wf m -> to_matrix (of_matrix m) == m.
    Proof.
      intro Hm. apply (wequiv_trans _ (of_matrix m) _); apply wequiv_sym.
      - apply to_matrix_equiv, of_matrix_inv, Hm.
      - apply of_matrix_equiv, Hm.
    Qed.
  End Laws.
End Laws.

(** ** Adjacency sets, arc lists and matrices *)

(** The conversions between all three. Every triangle below commutes, so a
    matrix can be made from whichever graph is at hand; from adjacency sets it
    is faster. *)
Module AdjArcMatrix (Mat : MatSig) (Adj : DirectedSig)
                    (Arc : DirectedSig with Definition elt := Adj.elt).
  Module AM := Laws Mat Adj.
  Module RM := Laws Mat Arc.
  Module AR := AdjArc.Make Adj Arc.
  Module MatView := View Mat.
  Import MatView.

  #[local] Hint Extern 0 (GraphOps _ (Adj.graph ?W)) =>
    exact (@Build_GraphOps Adj.elt (Adj.graph W) (@Adj.vertices_of W) (@Adj.succs_of W)) : typeclass_instances.
  #[local] Hint Extern 0 (GraphCons _ (Adj.graph ?W)) =>
    exact (@Build_GraphCons Adj.elt (Adj.graph W) (@Adj.empty W) (@Adj.add_vertex W) (@Adj.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (GraphWf (Adj.graph ?W)) => exact (@Adj.inv W) : typeclass_instances.
  #[local] Hint Extern 0 (Weighted _ _ (Adj.graph ?W)) => exact (@Adj.weight_of W) : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (Adj.graph ?W)) => exact (@Adj.add_weight W) : typeclass_instances.
  #[local] Existing Instances Adj.laws Adj.weighted_laws Adj.cons_laws Adj.weighted_cons_laws.

  #[local] Hint Extern 0 (GraphOps _ (Arc.graph ?W)) =>
    exact (@Build_GraphOps Arc.elt (Arc.graph W) (@Arc.vertices_of W) (@Arc.succs_of W)) : typeclass_instances.
  #[local] Hint Extern 0 (GraphCons _ (Arc.graph ?W)) =>
    exact (@Build_GraphCons Arc.elt (Arc.graph W) (@Arc.empty W) (@Arc.add_vertex W) (@Arc.add_edge W))
    : typeclass_instances.
  #[local] Hint Extern 0 (GraphWf (Arc.graph ?W)) => exact (@Arc.inv W) : typeclass_instances.
  #[local] Hint Extern 0 (Weighted _ _ (Arc.graph ?W)) => exact (@Arc.weight_of W) : typeclass_instances.
  #[local] Hint Extern 0 (WeightedCons _ _ (Arc.graph ?W)) => exact (@Arc.add_weight W) : typeclass_instances.
  #[local] Existing Instances Arc.laws Arc.weighted_laws Arc.cons_laws Arc.weighted_cons_laws.

  #[local] Hint Extern 0 (DecEq _) => exact Adj.eq_dec : typeclass_instances.

  Section AdjArcMatrix.
    Context {W : Type}.
    Implicit Types (a : Adj.graph W) (r : Arc.graph W) (m : Mat.t Adj.elt W).

    #[local] Notation "g == h" := (wequiv (V := Adj.elt) (W := W) g h) (at level 70).

    (** [adj_to_matrix a]: the matrix of the adjacency sets [a]. *)
    Definition adj_to_matrix a : Mat.t Adj.elt W := AM.to_matrix a.
    (** [matrix_to_adj m]: the adjacency sets of the matrix [m]. *)
    Definition matrix_to_adj m : Adj.graph W     := AM.of_matrix m.
    (** [arc_to_matrix r]: the matrix of the arc lists [r]. *)
    Definition arc_to_matrix r : Mat.t Adj.elt W := RM.to_matrix r.
    (** [matrix_to_arc m]: the arc lists of the matrix [m]. *)
    Definition matrix_to_arc m : Arc.graph W     := RM.of_matrix m.
    (* ...and [adj_to_arc] and [arc_to_adj], from AdjArc.v. *)
    Definition adj_to_arc a : Arc.graph W        := AR.adj_to_arc a.
    Definition arc_to_adj r : Adj.graph W        := AR.arc_to_adj r.

    (** *** To a matrix, through the other graph *)

    (**
<<
        a  -------- adj_to_arc -------->  .
         \                                |
           \  adj_to_matrix               | arc_to_matrix
             \                            v
               ------------------------>  ==
>>
*)
    Theorem adj_to_arc_then_arc_to_matrix a :
      Adj.inv a -> arc_to_matrix (adj_to_arc a) == adj_to_matrix a.
    Proof.
      intro Hx. apply (wequiv_trans _ (adj_to_arc a) _); [| apply (wequiv_trans _ a _)].
      - apply wequiv_sym. exact (RM.to_matrix_equiv (adj_to_arc a) (AR.adj_to_arc_inv a Hx)).
      - apply wequiv_sym. exact (AR.adj_to_arc_equiv a Hx).
      - exact (AM.to_matrix_equiv a Hx).
    Qed.

    (**
<<
        r  -------- arc_to_adj -------->  .
         \                                |
           \  arc_to_matrix               | adj_to_matrix
             \                            v
               ------------------------>  ==
>>
*)
    Theorem arc_to_adj_then_adj_to_matrix r :
      Arc.inv r -> adj_to_matrix (arc_to_adj r) == arc_to_matrix r.
    Proof.
      intro Hx. apply (wequiv_trans _ (arc_to_adj r) _); [| apply (wequiv_trans _ r _)].
      - apply wequiv_sym. exact (AM.to_matrix_equiv (arc_to_adj r) (AR.arc_to_adj_inv r Hx)).
      - apply wequiv_sym. exact (AR.arc_to_adj_equiv r Hx).
      - exact (RM.to_matrix_equiv r Hx).
    Qed.

    (** *** To the other graph, through a matrix *)

    (**
<<
        a  ----- adj_to_matrix ----->  .
         \                             |
           \  adj_to_arc               | matrix_to_arc
             \                         v
               --------------------->  ==
>>
*)
    Theorem adj_to_matrix_then_matrix_to_arc a :
      Adj.inv a -> matrix_to_arc (adj_to_matrix a) == adj_to_arc a.
    Proof.
      intro Hx. apply (wequiv_trans _ (adj_to_matrix a) _); [| apply (wequiv_trans _ a _)].
      - apply wequiv_sym. exact (RM.of_matrix_equiv (adj_to_matrix a) (AM.to_matrix_wf a Hx)).
      - apply wequiv_sym. exact (AM.to_matrix_equiv a Hx).
      - exact (AR.adj_to_arc_equiv a Hx).
    Qed.

    (**
<<
        r  ----- arc_to_matrix ----->  .
         \                             |
           \  arc_to_adj               | matrix_to_adj
             \                         v
               --------------------->  ==
>>
*)
    Theorem arc_to_matrix_then_matrix_to_adj r :
      Arc.inv r -> matrix_to_adj (arc_to_matrix r) == arc_to_adj r.
    Proof.
      intro Hx. apply (wequiv_trans _ (arc_to_matrix r) _); [| apply (wequiv_trans _ r _)].
      - apply wequiv_sym. exact (AM.of_matrix_equiv (arc_to_matrix r) (RM.to_matrix_wf r Hx)).
      - apply wequiv_sym. exact (RM.to_matrix_equiv r Hx).
      - exact (AR.arc_to_adj_equiv r Hx).
    Qed.

    (** *** From a matrix, through the other graph *)

    (**
<<
        m  ------ matrix_to_adj ------->  .
         \                                |
           \  matrix_to_arc               | adj_to_arc
             \                            v
               ------------------------>  ==
>>
*)
    Theorem matrix_to_adj_then_adj_to_arc m :
      AM.mat_wf m -> adj_to_arc (matrix_to_adj m) == matrix_to_arc m.
    Proof.
      intro Hx. apply (wequiv_trans _ (matrix_to_adj m) _); [| apply (wequiv_trans _ m _)].
      - apply wequiv_sym. exact (AR.adj_to_arc_equiv (matrix_to_adj m) (AM.of_matrix_inv m Hx)).
      - apply wequiv_sym. exact (AM.of_matrix_equiv m Hx).
      - exact (RM.of_matrix_equiv m Hx).
    Qed.

    (**
<<
        m  ------ matrix_to_arc ------->  .
         \                                |
           \  matrix_to_adj               | arc_to_adj
             \                            v
               ------------------------>  ==
>>
*)
    Theorem matrix_to_arc_then_arc_to_adj m :
      AM.mat_wf m -> arc_to_adj (matrix_to_arc m) == matrix_to_adj m.
    Proof.
      intro Hx. apply (wequiv_trans _ (matrix_to_arc m) _); [| apply (wequiv_trans _ m _)].
      - apply wequiv_sym. exact (AR.arc_to_adj_equiv (matrix_to_arc m) (RM.of_matrix_inv m Hx)).
      - apply wequiv_sym. exact (RM.of_matrix_equiv m Hx).
      - exact (AM.of_matrix_equiv m Hx).
    Qed.
  End AdjArcMatrix.
End AdjArcMatrix.
