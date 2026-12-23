(** * Shortest paths between every two vertices, over a view of a graph

    Floyd-Warshall (Floyd.v) and Johnson's algorithm (Johnson.v), over the
    weighted view of a graph (model/View.v), giving the same [table]: for
    each vertex, the tree of its shortest paths, as the single-source
    algorithms give (Single.v). [path tb s t] reads from it a shortest walk
    from [s] to [t], and [distance tb s t] its cost. An edge with no weight
    is not used. A vertex that [s] does not reach has no [path] from [s].

    Both fail the same way: with a closed walk of negative cost anywhere in
    the graph, as with one the shortest walks are not all defined.

    - [AllPairs] is the code, extracted to OCaml.
    - [AllPairsLaws] proves it, for every graph [g] of the view, with [wt]
      its weights ([G.weight_of g]):
      - [fw_path], [johnson_path]: a [path] is a shortest walk;
      - [fw_reach], [johnson_reach]: there is a [path] from [s] to [t]
        exactly when a walk from [s] reaches [t];
      - [fw_distance], [johnson_distance]: [distance] is the cost of the
        [path];
      - [fw_cycle], [fw_neg_iff], [johnson_cycle], [johnson_neg_iff]: each
        fails exactly when some closed walk costs less than [zero], and
        then gives one, unless the list is empty (see BellmanFord.v);
      - [agree]: where both give a table, the distances are the same;
      - [agree_single]: and the same as Bellman-Ford's from each vertex
        (Single.v). *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs View.
From Fungi.algo.path Require Export Floyd Johnson Single.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** The shortest paths between every two vertices of the graphs of [G], with
    weights [W] (which can be subtracted), vertices [V], a set [S] and a map
    [M] of them, and for Johnson's algorithm a heap [H] of the pairs
    [(distance, vertex)] ordered by [Q]. For example, as ListImpl.v does:
<<
    Module ZAllPaths := All.AllPairsLaws ZWeight NatEq NatSet NatMap
                          ZDist ZDistHeap NatView.
>>
    [AllPairsLaws] takes the same arguments, with their laws, and has the
    proofs too; [AllPairs] has the code only. *)
Module AllPairs (W : PathGroupSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.PQueueOf Q)
    (G : WeightedViewSig with Definition elt := V.t).
  Module F := Floyd W V M.
  Module J := Johnson W V S M Q H.

  (** The edges from [u] that have a weight, as pairs [(v, w)]. *)
  Definition adj (g : G.graph W.t) (u : V.t) : list (V.t * W.t) :=
    fold_right (fun v acc => match G.weight_of g u v with
                             | Some w => (v, w) :: acc
                             | None   => acc
                             end) [] (G.succs_of g u).

  (** For each vertex, its distance from each vertex it reaches, as a
      weight and a number of edges, and its predecessor. *)
  Definition table : Type := F.table.

  (** [floyd_warshall g]: the shortest paths between every two vertices; or a
      closed walk of negative cost, if there is one, as its vertices, the
      first one again at the end. In time [O(n^3)], [n] being the number of
      vertices, with a map whose operations take [O(log n)] more. *)
  Definition floyd_warshall (g : G.graph W.t) : table + list V.t :=
    F.floyd_warshall (G.vertices_of g) (adj g).

  (** [johnson g]: the same, by Johnson's algorithm. In time
      [O(n m log m)], [m] being the number of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]: faster than
      [floyd_warshall] when there are few edges. *)
  Definition johnson (g : G.graph W.t) : table + list V.t :=
    J.johnson (G.vertices_of g) (adj g).

  (** [path tb s t]: a shortest walk from [s] to [t], as its vertices, [s]
      first, and its cost; [None] if no walk from [s] reaches [t]. *)
  Definition path (tb : table) (s t : V.t) : option (list V.t * W.t) := F.path s (F.row tb s) t.

  (** [distance tb s t]: the cost of a shortest walk from [s] to [t]; [None]
      if no walk from [s] reaches [t]. *)
  Definition distance (tb : table) (s t : V.t) : option W.t := F.distance (F.row tb s) t.
End AllPairs.

(** ** What is proved *)

Module AllPairsLaws (W : LawfulPathGroupSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf Q)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include AllPairs W V S M Q H G.
  Module FL := FloydLaws W V M.
  Module JL := JohnsonLaws W V S M Q H.
  Module SL := SingleSourceLaws W V S M Q H G.
  Import FL.WK.

  Section Laws.
    Variable g : G.graph W.t.
    Hypothesis Hg : G.inv g.

    #[local] Notation wt := (G.weight_of g).
    #[local] Notation vs := (G.vertices_of g).

    Lemma adj_spec u v w : In (v, w) (adj g u) <-> wt u v = Some w.
    Proof. exact (SL.adj_spec g Hg u v w). Qed.

    Lemma wt_vs u v w : wt u v = Some w -> In u vs /\ In v vs.
    Proof. exact (SL.wt_vs g Hg u v w). Qed.

    (** Every row is a shortest-path tree (Relax.v). *)
    Definition rows_ok (tb : table) : Prop :=
      forall s, FL.good wt s (F.row tb s) /\ FL.feasible wt (F.row tb s).

    Lemma fw_rows tb : floyd_warshall g = inl tb -> rows_ok tb.
    Proof. intro E. exact (FL.fw_ok vs (adj g) wt adj_spec wt_vs tb E). Qed.

    Lemma johnson_rows tb : johnson g = inl tb -> rows_ok tb.
    Proof. intro E. exact (JL.jo_ok vs (adj g) wt adj_spec wt_vs tb E). Qed.

    (** Two shortest-path trees from [s] give the same distances. *)
    Lemma ok_same s d1 d2 t : FL.good wt s d1 -> FL.feasible wt d1 -> FL.good wt s d2 -> FL.feasible wt d2 ->
      FL.distance d1 t = FL.distance d2 t.
    Proof.
      intros G1 F1 G2 F2. rewrite (FL.ok_distance wt s d1 G1 F1 t), (FL.ok_distance wt s d2 G2 F2 t).
      destruct (FL.path s d1 t) as [[q1 c1] |] eqn:P1.
      - pose proof (FL.ok_path wt s d1 G1 F1 t q1 c1 P1) as S1.
        destruct (FL.ok_path_some wt s d2 G2 F2 t (ex_intro _ q1 (ex_intro _ c1 (proj1 S1)))) as (q2 & c2 & P2).
        rewrite P2. cbn. f_equal.
        exact (SL.shortest_cost g s t q1 c1 q2 c2 S1 (FL.ok_path wt s d2 G2 F2 t q2 c2 P2)).
      - destruct (FL.path s d2 t) as [[q2 c2] |] eqn:P2; [exfalso | reflexivity].
        destruct (FL.ok_path_some wt s d1 G1 F1 t
                    (ex_intro _ q2 (ex_intro _ c2 (proj1 (FL.ok_path wt s d2 G2 F2 t q2 c2 P2)))))
          as (q1 & c1 & P1').
        congruence.
    Qed.

    Section Rows.
      Variable tb : table.
      Hypothesis Hok : rows_ok tb.

      Lemma rows_path s t q c : path tb s t = Some (q, c) -> shortest wt s t q c.
      Proof. destruct (Hok s) as [Hgd Hf]. exact (FL.ok_path wt s (F.row tb s) Hgd Hf t q c). Qed.

      Lemma rows_reach s t : (exists q c, path tb s t = Some (q, c)) <-> exists q c, walk wt s t q c.
      Proof.
        destruct (Hok s) as [Hgd Hf]. split.
        - intros (q & c & Hp). exists q, c. exact (proj1 (FL.ok_path wt s (F.row tb s) Hgd Hf t q c Hp)).
        - exact (FL.ok_path_some wt s (F.row tb s) Hgd Hf t).
      Qed.

      Lemma rows_distance s t : distance tb s t = option_map snd (path tb s t).
      Proof. destruct (Hok s) as [Hgd Hf]. exact (FL.ok_distance wt s (F.row tb s) Hgd Hf t). Qed.
    End Rows.

    (** **** Floyd-Warshall *)

    (** A [path] is a shortest walk. *)
    Theorem fw_path tb s t q c : floyd_warshall g = inl tb -> path tb s t = Some (q, c) -> shortest wt s t q c.
    Proof. intro E. exact (rows_path tb (fw_rows tb E) s t q c). Qed.

    (** There is a [path] from [s] to [t] exactly when a walk from [s]
        reaches [t]. *)
    Theorem fw_reach tb s t : floyd_warshall g = inl tb ->
      (exists q c, path tb s t = Some (q, c)) <-> exists q c, walk wt s t q c.
    Proof. intro E. exact (rows_reach tb (fw_rows tb E) s t). Qed.

    (** [distance] is the cost of the [path]. *)
    Theorem fw_distance tb s t : floyd_warshall g = inl tb -> distance tb s t = option_map snd (path tb s t).
    Proof. intro E. exact (rows_distance tb (fw_rows tb E) s t). Qed.

    (** A list that [floyd_warshall] gives: some closed walk costs less than
        [zero], and the list, if it is not empty, is one. *)
    Theorem fw_cycle c : floyd_warshall g = inr c ->
      neg_walk wt /\ (c <> [] -> exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof. intro E. exact (FL.fw_cycle vs (adj g) wt adj_spec wt_vs c E). Qed.

    (** [floyd_warshall] fails exactly when some closed walk costs less than
        [zero]. *)
    Theorem fw_neg_iff : neg_walk wt <-> exists c, floyd_warshall g = inr c.
    Proof. exact (FL.fw_neg_iff vs (adj g) wt adj_spec wt_vs). Qed.

    (** **** Johnson's algorithm *)

    Theorem johnson_path tb s t q c : johnson g = inl tb -> path tb s t = Some (q, c) -> shortest wt s t q c.
    Proof. intro E. exact (rows_path tb (johnson_rows tb E) s t q c). Qed.

    Theorem johnson_reach tb s t : johnson g = inl tb ->
      (exists q c, path tb s t = Some (q, c)) <-> exists q c, walk wt s t q c.
    Proof. intro E. exact (rows_reach tb (johnson_rows tb E) s t). Qed.

    Theorem johnson_distance tb s t : johnson g = inl tb -> distance tb s t = option_map snd (path tb s t).
    Proof. intro E. exact (rows_distance tb (johnson_rows tb E) s t). Qed.

    Theorem johnson_cycle c : johnson g = inr c ->
      neg_walk wt /\ (c <> [] -> exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof. intro E. exact (JL.jo_cycle vs (adj g) wt adj_spec wt_vs c E). Qed.

    Theorem johnson_neg_iff : neg_walk wt <-> exists c, johnson g = inr c.
    Proof. exact (JL.jo_neg_iff vs (adj g) wt adj_spec wt_vs). Qed.

    (** **** Both *)

    (** Where both give a table, the distances are the same. *)
    Theorem agree tb1 tb2 s t : floyd_warshall g = inl tb1 -> johnson g = inl tb2 ->
      distance tb1 s t = distance tb2 s t.
    Proof.
      intros E1 E2. destruct (fw_rows tb1 E1 s) as [G1 F1]. destruct (johnson_rows tb2 E2 s) as [G2 F2].
      exact (ok_same s _ _ t G1 F1 G2 F2).
    Qed.

    (** And the same as Bellman-Ford's from [s] (Single.v). *)
    Theorem agree_single tb r s t : floyd_warshall g = inl tb -> SL.bellman_ford g s = inl r ->
      distance tb s t = SL.distance r t.
    Proof.
      intros E1 E2. destruct (fw_rows tb E1 s) as [G1 F1].
      destruct (SL.bellman_ford_tree g Hg s r E2) as (_ & G2 & F2).
      exact (ok_same s _ _ t G1 F1 G2 F2).
    Qed.
  End Laws.
End AllPairsLaws.
