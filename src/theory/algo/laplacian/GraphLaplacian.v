(** * The Laplacian of a graph

    The Laplacian of a graph is the square matrix [L = D - A]. [A] is its
    adjacency matrix, with the number for the edge from the [i]th vertex to
    the [j]th at [i], [j], and [D] has the degree of each vertex on its
    diagonal: the sum of the numbers in its row of [A]. With weight 7 on
    [1 -> 2], and no weight on the other edges:
<<
       1 --7--> 2             L       1    2    3    4
       |        |                1    8   -7   -1    0     7 + 1 leave 1
       v        v                2    0    1    0   -1
       3 -----> 4                3    0    0    1   -1
                                 4    0    0    0    0     none leave 4
>>
    - An edge counts as its weight, or as [one] if it has none; no edge counts
      as [zero].
    - The degree of a vertex adds up the edges that leave it: in a directed
      graph, its out-degree. For the Laplacian of the in-degrees, take that of
      the transposed matrix.
    - An edge from a vertex to itself adds to its degree, and is subtracted
      again: it does not change the Laplacian.
    - The matrix of an undirected graph is symmetric, so its Laplacian is too:
      it is the usual Laplacian of the graph.

    - [Make] computes it from any matrix ([MatSig], Matrix.v), with numbers of
      any [NumSig] (Sigs.v), such as OCaml's [Int] or [Float], as a vector of
      rows ([VecSig]), such as OCaml's [Array].
    - [Laws] proves, for numbers with the laws of [LawfulNumSig]:
      [laplacian_get], what each entry of the result is; [entry_row_sum], that
      each row sums to zero; [entry_sym] and [entry_col_sum], that the
      Laplacian of a symmetric matrix is symmetric, and that its columns sum to
      zero; and [entry_graph], that each entry is [laplacian_of] the graph:
      the degree of a vertex adds up the edges to its successors
      ([out_degree]), whatever the order of the vertices.
      [laplacian_of_wequiv]: the same graph in two representations has the
      same Laplacian.
    - [DirectedLaws] and [UndirectedLaws] state these for the matrix that
      [to_matrix] makes of a graph (GraphMatrix.v, UndirectedMatrix.v). *)

From Stdlib Require Import List Bool Arith PeanoNat Compare_dec Permutation Lia.
Import ListNotations.
From Fungi.spec      Require Import Graph GraphWeight GraphEquiv.
From Fungi.model     Require Import Sigs Matrix Directed.
From Fungi.model     Require UGraph.
From Fungi.transform Require GraphMatrix UndirectedMatrix.

(** ** Computing it *)

(** The Laplacian of a matrix [Mat] with numbers [N], into vectors [Vec]. From
    OCaml, use [Laplacian.Make], which is this with [Array] and [Matrix]. *)
Module Make (Vec : VecSig) (Mat : MatSig) (N : NumSig).

  (** [value c]: the number for a cell: [zero] for no edge, [one] for an edge
      that has no weight, and the weight of one that has. *)
  Definition value (c : cell N.t) : N.t :=
    match c with
    | NoEdge        => N.zero
    | Edge None     => N.one
    | Edge (Some w) => w
    end.

  (* [sum_from f acc i k]: [acc + f i + ... + f (i + k - 1)], in a loop *)
  Fixpoint sum_from (f : nat -> N.t) (acc : N.t) (i k : nat) : N.t :=
    match k with
    | O   => acc
    | S k => sum_from f (N.add acc (f i)) (S i) k
    end.

  (** [sum n f]: [f 0 + ... + f (n - 1)], added from the left. *)
  Definition sum (n : nat) (f : nat -> N.t) : N.t := sum_from f N.zero 0 n.

  (** [degree m i]: the degree of the [i]th vertex: the sum of the numbers in
      its row. *)
  Definition degree {V : Type} (m : Mat.t V N.t) (i : nat) : N.t :=
    sum (Mat.size m) (fun j => value (Mat.get m i j)).

  (* the entry at [i], [j], from the degree [d] of [i] and the number [a] at
     [i], [j]. [zero - a], not [-a], which with floats would make [-0.] of
     [0.]. [Init.Nat.eqb], not [Nat.eqb], which is [PeanoNat.Nat.eqb]: an alias
     inside the module [PeanoNat.Nat], which extraction would write out empty
     once it has replaced [eqb] with OCaml's [(=)] (see Extract.v). *)
  Definition entry_of (d : N.t) (i j : nat) (a : N.t) : N.t :=
    if Init.Nat.eqb i j then N.sub d a else N.sub N.zero a.

  (** [entry m i j]: the entry of the Laplacian at [i], [j]: on the diagonal,
      the degree of [i] minus the number at [i], [i]; elsewhere, minus the
      number at [i], [j]. It adds up row [i] for the degree: for every entry,
      use [laplacian], which adds up each row once. *)
  Definition entry {V : Type} (m : Mat.t V N.t) (i j : nat) : N.t :=
    entry_of (degree m i) i j (value (Mat.get m i j)).

  (** [laplacian m]: the Laplacian of [m], as its rows: the [j]th number of
      the [i]th row is [entry m i j]. It takes time in the square of the
      number of vertices. *)
  Definition laplacian {V : Type} (m : Mat.t V N.t) : Vec.t (Vec.t N.t) :=
    let n := Mat.size m in
    Vec.init n (fun i =>
      let d := degree m i in
      Vec.init n (fun j => entry_of d i j (value (Mat.get m i j)))).
End Make.

(** ** What it is *)

Module Laws (Vec : VecSig) (Mat : MatSig) (N : LawfulNumSig).
  Include Make Vec Mat N.
  Include VecFacts Vec.
  Module MatView := View Mat.
  Import MatView.

  (* minus *)
  Local Notation neg x := (N.sub N.zero x).

  (** *** Numbers *)

  Lemma add_0_r x : N.add x N.zero = x.
  Proof. rewrite N.add_comm. apply N.add_0_l. Qed.

  Lemma neg_zero : neg N.zero = N.zero.
  Proof. rewrite <- (N.add_0_l (neg N.zero)). apply N.add_neg. Qed.

  (** The inverse is unique. *)
  Lemma neg_unique x y : N.add x y = N.zero -> neg x = y.
  Proof.
    intro H. transitivity (N.add (neg x) (N.add x y)).
    - rewrite H. symmetry. apply add_0_r.
    - rewrite N.add_assoc, (N.add_comm (neg x) x), N.add_neg. apply N.add_0_l.
  Qed.

  Lemma neg_add x y : neg (N.add x y) = N.add (neg x) (neg y).
  Proof.
    apply neg_unique.
    rewrite <- N.add_assoc, (N.add_assoc y), (N.add_comm y (neg x)), <- (N.add_assoc (neg x)).
    rewrite N.add_neg, add_0_r. apply N.add_neg.
  Qed.

  Lemma add_swap x y z w : N.add (N.add x y) (N.add z w) = N.add (N.add x z) (N.add y w).
  Proof.
    rewrite <- !N.add_assoc. f_equal. rewrite !N.add_assoc. f_equal. apply N.add_comm.
  Qed.

  (** *** Sums *)

  Lemma sum_from_S f acc i k :
    sum_from f acc i (S k) = N.add (sum_from f acc i k) (f (i + k)).
  Proof.
    revert acc i. induction k as [| k IH]; intros acc i.
    - cbn. rewrite Nat.add_0_r. reflexivity.
    - change (sum_from f acc i (S (S k))) with (sum_from f (N.add acc (f i)) (S i) (S k)).
      rewrite IH, Nat.add_succ_r. reflexivity.
  Qed.

  Lemma sum_0 f : sum 0 f = N.zero.
  Proof. reflexivity. Qed.

  Lemma sum_S n f : sum (S n) f = N.add (sum n f) (f n).
  Proof. unfold sum. rewrite sum_from_S. reflexivity. Qed.

  Lemma sum_ext n f g : (forall j, j < n -> f j = g j) -> sum n f = sum n g.
  Proof.
    induction n as [| n IH]; intro H; [reflexivity |]. rewrite !sum_S.
    f_equal; [apply IH; intros j Hj; apply H; lia | apply H; lia].
  Qed.

  Lemma sum_zero n f : (forall j, j < n -> f j = N.zero) -> sum n f = N.zero.
  Proof.
    induction n as [| n IH]; intro H; [reflexivity |].
    rewrite sum_S, (H n (Nat.lt_succ_diag_r n)), IH; [apply N.add_0_l |].
    intros j Hj. apply H. lia.
  Qed.

  Lemma sum_add n f g : sum n (fun j => N.add (f j) (g j)) = N.add (sum n f) (sum n g).
  Proof.
    induction n as [| n IH]; [symmetry; apply N.add_0_l |].
    rewrite !sum_S, IH. apply add_swap.
  Qed.

  Lemma sum_neg n f : sum n (fun j => neg (f j)) = neg (sum n f).
  Proof.
    induction n as [| n IH]; [symmetry; apply neg_zero |].
    rewrite !sum_S, IH, neg_add. reflexivity.
  Qed.

  (** [x] at [i], and [zero] everywhere else, adds up to [x]. *)
  Lemma sum_delta n i x :
    i < n -> sum n (fun j => if Nat.eqb i j then x else N.zero) = x.
  Proof.
    induction n as [| n IH]; intro Hi; [lia |]. rewrite sum_S.
    destruct (Nat.eq_dec i n) as [-> | Hne].
    - rewrite Nat.eqb_refl, sum_zero; [apply N.add_0_l |].
      intros j Hj. destruct (Nat.eqb_spec n j); [lia | reflexivity].
    - rewrite IH by lia. destruct (Nat.eqb_spec i n); [contradiction | apply add_0_r].
  Qed.

  (** *** Each entry *)

  (* [elem l i j], the [j]th number of the [i]th row of [l], is in [VecFacts]
     (Matrix.v). *)

  (** The [j]th number of the [i]th row of [laplacian m] is [entry m i j]... *)
  Theorem laplacian_get {V : Type} (m : Mat.t V N.t) i j :
    i < Mat.size m -> j < Mat.size m -> elem (laplacian m) i j = Some (entry m i j).
  Proof.
    intros Hi Hj. unfold laplacian. cbv zeta. rewrite elem_init.
    destruct (lt_dec i _); [| contradiction]. destruct (lt_dec j _); [reflexivity | contradiction].
  Qed.

  (** ...and there is none past the last vertex. *)
  Theorem laplacian_outside {V : Type} (m : Mat.t V N.t) i j :
    ~ (i < Mat.size m /\ j < Mat.size m) -> elem (laplacian m) i j = None.
  Proof.
    intro Hn. unfold laplacian. cbv zeta. rewrite elem_init.
    destruct (lt_dec i _) as [Hi |]; [| reflexivity].
    destruct (lt_dec j _) as [Hj |]; [exfalso; auto | reflexivity].
  Qed.

  (** *** Rows and columns *)

  (** Each row sums to zero: the degree is the sum of the rest of the row. *)
  Theorem entry_row_sum {V : Type} (m : Mat.t V N.t) i :
    i < Mat.size m -> sum (Mat.size m) (entry m i) = N.zero.
  Proof.
    intro Hi.
    assert (E : forall j, j < Mat.size m ->
                entry m i j = N.add (if Nat.eqb i j then degree m i else N.zero)
                                    (neg (value (Mat.get m i j)))).
    { intros j _. unfold entry, entry_of.
      destruct (Nat.eqb i j); apply N.sub_def. }
    rewrite (sum_ext (Mat.size m) _ _ E), sum_add, sum_delta, sum_neg by exact Hi.
    apply N.add_neg.
  Qed.

  (* [symmetric m], that the cell at [i], [j] is the one at [j], [i], is in
     [View] (Matrix.v). *)

  (** The Laplacian of a symmetric matrix is symmetric... *)
  Theorem entry_sym {V : Type} (m : Mat.t V N.t) i j :
    symmetric m -> entry m i j = entry m j i.
  Proof.
    intro Hs. unfold entry, entry_of. rewrite Nat.eqb_sym.
    destruct (Nat.eqb_spec j i) as [-> | _]; [reflexivity |]. rewrite Hs. reflexivity.
  Qed.

  (** ...so its columns sum to zero too. *)
  Theorem entry_col_sum {V : Type} (m : Mat.t V N.t) j :
    symmetric m -> j < Mat.size m -> sum (Mat.size m) (fun i => entry m i j) = N.zero.
  Proof.
    intros Hs Hj. rewrite (sum_ext _ _ (entry m j) (fun i _ => entry_sym m i j Hs)).
    exact (entry_row_sum m j Hj).
  Qed.

  (** *** In terms of the graph *)

  Section Graph.
    Context {V G : Type} {dec : DecEq V} `{GraphOps V G} `{Weighted V N.t G}.
    Implicit Types (g : G) (u v : V).

    (** [sum_list l]: the sum of the numbers of [l]. *)
    Definition sum_list (l : list N.t) : N.t := fold_right N.add N.zero l.

    (** [edge_value g u v]: the number for the edge [u -> v]: its weight, or
        [one] if it has none. *)
    Definition edge_value g u v : N.t :=
      match weight g u v with Some w => w | None => N.one end.

    (** [adj g u v]: the number for [u -> v] in the adjacency matrix: that of
        the edge if there is one, and [zero] if not. *)
    Definition adj g u v : N.t :=
      if in_dec dec_eq v (succs g u) then edge_value g u v else N.zero.

    (** [out_degree g u]: the sum of the edges that leave [u]. *)
    Definition out_degree g u : N.t := sum_list (map (edge_value g u) (succs g u)).

    (** [laplacian_of g u v]: the Laplacian of [g] at [u], [v]. *)
    Definition laplacian_of g u v : N.t :=
      if dec_eq u v then N.sub (out_degree g u) (adj g u u) else neg (adj g u v).
  End Graph.

  Lemma sum_list_app l1 l2 : sum_list (l1 ++ l2) = N.add (sum_list l1) (sum_list l2).
  Proof.
    unfold sum_list. induction l1 as [| x l1 IH]; cbn; [symmetry; apply N.add_0_l |].
    rewrite IH. apply N.add_assoc.
  Qed.

  Lemma sum_list_perm l1 l2 : Permutation l1 l2 -> sum_list l1 = sum_list l2.
  Proof.
    unfold sum_list. induction 1; cbn.
    - reflexivity.
    - rewrite IHPermutation. reflexivity.
    - rewrite !N.add_assoc, (N.add_comm y x). reflexivity.
    - rewrite IHPermutation1. exact IHPermutation2.
  Qed.

  (** Adding by index is adding the list. *)
  Lemma sum_nth {A : Type} (l : list A) (f : nat -> N.t) (g : A -> N.t) :
    (forall j a, nth_error l j = Some a -> f j = g a) -> sum (length l) f = sum_list (map g l).
  Proof.
    induction l as [| a l IH] using rev_ind; intro H; [reflexivity |].
    rewrite length_app, Nat.add_1_r, sum_S, map_app, sum_list_app. f_equal.
    - apply IH. intros j b Hj. apply H. rewrite nth_error_app1; [exact Hj |].
      apply nth_error_Some. congruence.
    - unfold sum_list. cbn. rewrite add_0_r. apply H.
      rewrite nth_error_app2, Nat.sub_diag by lia. reflexivity.
  Qed.

  (** Adding what [p] keeps is adding everything, with [zero] for the rest. *)
  Lemma sum_list_filter {A : Type} (p : A -> bool) (f g : A -> N.t) l :
    (forall x, In x l -> f x = if p x then g x else N.zero) ->
    sum_list (map f l) = sum_list (map g (filter p l)).
  Proof.
    unfold sum_list. induction l as [| x l IH]; intro H; [reflexivity |]. cbn.
    rewrite (H x (or_introl eq_refl)), IH by (intros y Hy; apply H; right; exact Hy).
    destruct (p x); [reflexivity | apply N.add_0_l].
  Qed.

  (** **** The same graph, the same Laplacian *)

  Section Transfer.
    Context {V G1 G2 : Type} {dec : DecEq V}
            `{GraphOps V G1} `{Weighted V N.t G1} `{GraphOps V G2} `{Weighted V N.t G2}.
    Implicit Types (u v : V).

    Lemma succs_wequiv (g1 : G1) (g2 : G2) u v :
      wequiv g1 g2 -> vertex g1 u -> In v (succs g1 u) <-> In v (succs g2 u).
    Proof.
      intros [[Hv He] _] Hu. split; intro Hin.
      - exact (proj2 (proj1 (He u v) (conj Hu Hin))).
      - exact (proj2 (proj2 (He u v) (conj (proj1 (Hv u) Hu) Hin))).
    Qed.

    Lemma edge_value_wequiv (g1 : G1) (g2 : G2) u v :
      wequiv g1 g2 -> vertex g1 u -> In v (succs g1 u) -> edge_value g1 u v = edge_value g2 u v.
    Proof. intros [_ Hw] Hu Hin. unfold edge_value. rewrite (Hw u v (conj Hu Hin)). reflexivity. Qed.

    Lemma adj_wequiv (g1 : G1) (g2 : G2) u v : wequiv g1 g2 -> vertex g1 u -> adj g1 u v = adj g2 u v.
    Proof.
      intros He Hu. unfold adj.
      destruct (in_dec dec_eq v (succs g1 u)) as [I1 | I1], (in_dec dec_eq v (succs g2 u)) as [I2 | I2].
      - exact (edge_value_wequiv g1 g2 u v He Hu I1).
      - exfalso. apply I2, (succs_wequiv g1 g2 u v He Hu), I1.
      - exfalso. apply I1, (succs_wequiv g1 g2 u v He Hu), I2.
      - reflexivity.
    Qed.

    (** The order of the successors does not matter. *)
    Lemma out_degree_wequiv (g1 : G1) (g2 : G2) u :
      NoDup (succs g1 u) -> NoDup (succs g2 u) -> wequiv g1 g2 -> vertex g1 u ->
      out_degree g1 u = out_degree g2 u.
    Proof.
      intros N1 N2 He Hu. unfold out_degree.
      rewrite (map_ext_in _ (edge_value g2 u) (succs g1 u)
                 (fun v Hin => edge_value_wequiv g1 g2 u v He Hu Hin)).
      apply sum_list_perm, Permutation_map, NoDup_Permutation; [exact N1 | exact N2 |].
      intro v. exact (succs_wequiv g1 g2 u v He Hu).
    Qed.

    (** Two graphs with the same vertices, edges and weights have the same
        Laplacian, whatever they are made of. *)
    Theorem laplacian_of_wequiv (g1 : G1) (g2 : G2) u v :
      NoDup (succs g1 u) -> NoDup (succs g2 u) -> wequiv g1 g2 -> vertex g1 u ->
      laplacian_of g1 u v = laplacian_of g2 u v.
    Proof.
      intros N1 N2 He Hu. unfold laplacian_of.
      rewrite (out_degree_wequiv g1 g2 u N1 N2 He Hu),
              (adj_wequiv g1 g2 u u He Hu), (adj_wequiv g1 g2 u v He Hu).
      reflexivity.
    Qed.
  End Transfer.

  (** **** A matrix, read as a graph *)

  Section Matrix.
    Context {V : Type} {dec : DecEq V}.
    Implicit Types (m : Mat.t V N.t) (u v : V).

    Lemma value_adj m i j u v :
      wf m -> nth_error (Mat.vertices_of m) i = Some u -> nth_error (Mat.vertices_of m) j = Some v ->
      value (Mat.get m i j) = adj m u v.
    Proof.
      intros Hm Hi Hj. rewrite <- (at_index m i j u v Hm Hi Hj). unfold adj.
      destruct (in_dec dec_eq v (succs m u)) as [Hin | Hin].
      - assert (He : edge m u v) by (split; [exact (nth_error_In _ _ Hi) | exact Hin]).
        apply edge_at in He as [ow Hc].
        pose proof (proj2 (proj1 (at_edge m u v ow) Hc)) as Hw.
        unfold edge_value. rewrite Hw, Hc. destruct ow; reflexivity.
      - destruct (at_ m u v) as [| ow] eqn:Hc; [reflexivity |]. exfalso. apply Hin.
        exact (proj2 (proj2 (edge_at m u v) (ex_intro _ ow Hc))).
    Qed.

    (** The degree of the [i]th vertex adds up the edges that leave it. *)
    Theorem degree_out_degree m i u :
      wf m -> nth_error (Mat.vertices_of m) i = Some u -> degree m i = out_degree m u.
    Proof.
      intros Hm Hi. unfold degree. rewrite Mat.size_spec.
      rewrite (sum_nth _ _ (adj m u)) by (intros j v Hj; exact (value_adj m i j u v Hm Hi Hj)).
      unfold out_degree.
      change (succs m u) with (filter (fun v => is_edge (at_ m u v)) (Mat.vertices_of m)).
      apply sum_list_filter. intros v _. unfold adj.
      destruct (in_dec dec_eq v (succs m u)) as [Hin | Hin].
      - change (succs m u) with (filter (fun v => is_edge (at_ m u v)) (Mat.vertices_of m)) in Hin.
        apply filter_In in Hin as [_ ->]. reflexivity.
      - destruct (is_edge (at_ m u v)) eqn:E; [| reflexivity]. exfalso. apply Hin.
        change (succs m u) with (filter (fun v => is_edge (at_ m u v)) (Mat.vertices_of m)).
        apply filter_In. split; [| exact E].
        destruct (at_ m u v) as [| ow] eqn:Hc; [discriminate |].
        exact (proj2 (at_vertex m u v ow Hc)).
    Qed.

    (** Each entry is the Laplacian of the graph that the matrix holds, at the
        vertices of its indexes. *)
    Theorem entry_graph m i j u v :
      wf m -> nth_error (Mat.vertices_of m) i = Some u -> nth_error (Mat.vertices_of m) j = Some v ->
      entry m i j = laplacian_of m u v.
    Proof.
      intros Hm Hi Hj. unfold entry, entry_of, laplacian_of.
      rewrite (value_adj m i j u v Hm Hi Hj), (degree_out_degree m i u Hm Hi).
      destruct (Nat.eqb_spec i j) as [<- | Hij], (dec_eq u v) as [<- | Huv].
      - reflexivity.
      - exfalso. apply Huv. congruence.
      - exfalso. apply Hij.
        apply (proj1 (NoDup_nth_error _) Hm); [apply nth_error_Some; congruence | congruence].
      - reflexivity.
    Qed.

    Lemma succs_nodup_matrix m u : wf m -> NoDup (succs m u).
    Proof. intro Hm. apply NoDup_filter, Hm. Qed.
  End Matrix.
End Laws.

(** ** The Laplacian of a directed graph *)

Module DirectedLaws (Vec : VecSig) (Mat : MatSig) (N : LawfulNumSig) (G : DirectedSig).
  Module L  := Laws Vec Mat N.
  Module GM := GraphMatrix.Laws Mat G.
  Import L.MatView GM.GI.

  Section Laws.
    Context {dec : DecEq G.elt}.
    Implicit Types (g : G.graph N.t) (u v : G.elt).

    (** The [j]th number of the [i]th row of the Laplacian of the matrix of
        [g] is the Laplacian of [g] at its [i]th and [j]th vertices. *)
    Theorem laplacian_to_matrix g i j u v :
      G.inv g ->
      nth_error (G.vertices_of g) i = Some u -> nth_error (G.vertices_of g) j = Some v ->
      L.elem (L.laplacian (GM.to_matrix g)) i j = Some (L.laplacian_of g u v).
    Proof.
      intros Hg Hi Hj.
      assert (Hs : Mat.size (GM.to_matrix g) = length (G.vertices_of g))
        by (rewrite Mat.size_spec, GM.to_matrix_vertices; reflexivity).
      assert (Hm : wf (GM.to_matrix g)) by exact (GM.to_matrix_wf g Hg).
      assert (Hi' : nth_error (Mat.vertices_of (GM.to_matrix g)) i = Some u)
        by (rewrite GM.to_matrix_vertices; exact Hi).
      assert (Hj' : nth_error (Mat.vertices_of (GM.to_matrix g)) j = Some v)
        by (rewrite GM.to_matrix_vertices; exact Hj).
      rewrite L.laplacian_get by (rewrite Hs; apply nth_error_Some; congruence).
      f_equal. rewrite (L.entry_graph _ i j u v Hm Hi' Hj'). symmetry.
      assert (Hu : vertex g u) by exact (nth_error_In _ _ Hi).
      apply (L.laplacian_of_wequiv g (GM.to_matrix g) u v).
      - exact (succs_nodup g u Hg Hu).
      - exact (L.succs_nodup_matrix _ u Hm).
      - exact (GM.to_matrix_equiv g Hg).
      - exact Hu.
    Qed.

    (** Each row of it sums to zero. *)
    Theorem laplacian_to_matrix_row g i :
      i < length (G.vertices_of g) ->
      L.sum (Mat.size (GM.to_matrix g)) (L.entry (GM.to_matrix g) i) = N.zero.
    Proof.
      intro Hi. apply L.entry_row_sum.
      rewrite Mat.size_spec, GM.to_matrix_vertices. exact Hi.
    Qed.
  End Laws.
End DirectedLaws.

(** ** The Laplacian of an undirected graph *)

Module UndirectedLaws (Vec : VecSig) (Mat : MatSig) (N : LawfulNumSig) (U : UGraph.UndirectedSig).
  Module L  := Laws Vec Mat N.
  Module UM := UndirectedMatrix.Laws Mat U.
  Import L.MatView UM.UI.

  Section Laws.
    Context {dec : DecEq U.elt}.
    Implicit Types (g : U.graph N.t) (u v : U.elt).

    (** The Laplacian of an undirected graph is symmetric... *)
    Theorem laplacian_to_matrix_sym g i j :
      L.entry (UM.to_matrix g) i j = L.entry (UM.to_matrix g) j i.
    Proof. apply L.entry_sym. intros i' j'. exact (UM.to_matrix_sym g i' j'). Qed.

    (** ...its rows sum to zero... *)
    Theorem laplacian_to_matrix_row g i :
      i < length (U.vertices_of g) ->
      L.sum (Mat.size (UM.to_matrix g)) (L.entry (UM.to_matrix g) i) = N.zero.
    Proof.
      intro Hi. apply L.entry_row_sum.
      rewrite Mat.size_spec, UM.to_matrix_vertices. exact Hi.
    Qed.

    (** ...and so do its columns. *)
    Theorem laplacian_to_matrix_col g j :
      j < length (U.vertices_of g) ->
      L.sum (Mat.size (UM.to_matrix g)) (fun i => L.entry (UM.to_matrix g) i j) = N.zero.
    Proof.
      intro Hj. apply L.entry_col_sum.
      - intros i' j'. exact (UM.to_matrix_sym g i' j').
      - rewrite Mat.size_spec, UM.to_matrix_vertices. exact Hj.
    Qed.

    (** The [j]th number of the [i]th row is the Laplacian of [g] at its [i]th
        and [j]th vertices: on the diagonal, the sum of the edges of the
        vertex, but one to itself. *)
    Theorem laplacian_to_matrix g i j u v :
      nth_error (U.vertices_of g) i = Some u -> nth_error (U.vertices_of g) j = Some v ->
      L.elem (L.laplacian (UM.to_matrix g)) i j = Some (L.laplacian_of g u v).
    Proof.
      intros Hi Hj.
      assert (Hs : Mat.size (UM.to_matrix g) = length (U.vertices_of g))
        by (rewrite Mat.size_spec, UM.to_matrix_vertices; reflexivity).
      assert (Hm : wf (UM.to_matrix g)) by exact (UM.to_matrix_wf g).
      assert (Hi' : nth_error (Mat.vertices_of (UM.to_matrix g)) i = Some u)
        by (rewrite UM.to_matrix_vertices; exact Hi).
      assert (Hj' : nth_error (Mat.vertices_of (UM.to_matrix g)) j = Some v)
        by (rewrite UM.to_matrix_vertices; exact Hj).
      rewrite L.laplacian_get by (rewrite Hs; apply nth_error_Some; congruence).
      f_equal. rewrite (L.entry_graph _ i j u v Hm Hi' Hj'). symmetry.
      apply (L.laplacian_of_wequiv g (UM.to_matrix g) u v).
      - exact (U.neighbours_of_nodup g u).
      - exact (L.succs_nodup_matrix _ u Hm).
      - exact (UM.to_matrix_equiv g).
      - exact (nth_error_In _ _ Hi).
    Qed.
  End Laws.
End UndirectedLaws.
