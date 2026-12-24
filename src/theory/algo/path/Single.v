(** * Single-source shortest paths, over a view of a graph

    Dijkstra's algorithm (Dijkstra.v) and Bellman-Ford (BellmanFord.v),
    over the weighted view of a graph (model/View.v), giving the same
    [tree]: the start, and for each vertex reached, its distance and its
    predecessor. [path] reads from it a shortest walk, and [distance] its
    cost. An edge with no weight is not used. A vertex that is not reached
    has no [path]: its distance is infinite, as none is given.

    Each fails in its own way: [dijkstra] gives an edge of weight below
    [zero] if there is one, and [bellman_ford] a closed walk of negative cost
    that the start reaches, if there is one, as with such a walk the shortest
    walks are not defined.

    - [SingleSource] is the code, extracted to OCaml.
    - [SingleSourceLaws] proves it, for every graph [g] of the view, with
      [wt] its weights ([G.weight_of g]):
      - [dijkstra_path], [bellman_ford_path]: a [path] is a shortest walk;
      - [dijkstra_reach], [bellman_ford_reach]: a vertex has a [path]
        exactly when a walk from the start reaches it; when every edge has a
        weight, exactly when it is [reachable] from the start
        ([dijkstra_reachable], [bellman_ford_reachable]);
      - [dijkstra_distance], [bellman_ford_distance]: [distance] is the
        cost of the [path];
      - [dijkstra_negative], [dijkstra_nonneg]: [dijkstra] fails exactly when
        an edge weighs less than [zero], and then gives one;
      - [bellman_ford_cycle], [bellman_ford_neg_iff]: [bellman_ford] fails
        exactly when the start reaches a closed walk of negative cost, and
        then gives one, unless the list is empty (see BellmanFord.v);
      - [agree]: where both give a tree, the distances are the same. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphPath GraphWeight.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs View.
From Fungi.algo.path Require Export Dijkstra BellmanFord.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** The shortest paths over the graphs of [G], with weights [W], vertices
    [V], a set [S] and a map [M] of them, and for Dijkstra's algorithm a heap
    [H] of the pairs [(distance, vertex)] ordered by [Q]. For example, as
    ListImpl.v does:
<<
    Module ZQ     := Relax.QOrder ZWeight NatEq.
    Module ZHeap  := support.FibHeap.Laws ZQ.
    Module ZPaths := Single.SingleSourceLaws ZWeight NatEq NatSet NatMap
                       ZQ ZHeap NatDirectedView.
>>
    [SingleSourceLaws] takes the same arguments, with their laws, and has the
    proofs too; [SingleSource] has the code only. *)
Module SingleSource (W : WeightSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.PQueueOf Q)
    (G : WeightedViewSig with Definition elt := V.t).
  Module D := Dijkstra W V S M Q H.
  Module B := BellmanFord W V M.

  (** The edges from [u] that have a weight, as pairs [(v, w)]. *)
  Definition adj (g : G.graph W.t) (u : V.t) : list (V.t * W.t) :=
    fold_right (fun v acc => match G.weight_of g u v with
                             | Some w => (v, w) :: acc
                             | None   => acc
                             end) [] (G.succs_of g u).

  (** The start, and for each vertex reached, its distance (a weight and a
      number of edges) and its predecessor. *)
  Definition tree : Type := (V.t * D.tree)%type.

  (** The start. *)
  Definition source (r : tree) : V.t := fst r.

  (** [dijkstra g s]: the shortest paths from [s]; or an edge [(u, v)] of [g]
      of weight below [zero], if there is one. In time [O((n + m) log m)],
      [n] being the number of vertices and [m] of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]. *)
  Definition dijkstra (g : G.graph W.t) (s : V.t) : tree + (V.t * V.t) :=
    match D.dijkstra (G.vertices_of g) (adj g) s with
    | inl d => inl (s, d)
    | inr e => inr e
    end.

  (** [bellman_ford g s]: the shortest paths from [s]; or a closed walk of
      negative cost that [s] reaches, if there is one, as its vertices, the
      first one again at the end. In time [O(n m)], with a map whose
      operations take [O(log n)] more. *)
  Definition bellman_ford (g : G.graph W.t) (s : V.t) : tree + list V.t :=
    match B.bellman_ford (G.vertices_of g) (adj g) s with
    | inl d => inl (s, d)
    | inr c => inr c
    end.

  (** [path r t]: a shortest walk from the start to [t], as its vertices, the
      start first, and its cost; [None] if no walk from the start reaches
      [t]. *)
  Definition path (r : tree) (t : V.t) : option (list V.t * W.t) := D.path (fst r) (snd r) t.

  (** [distance r t]: the cost of a shortest walk from the start to [t];
      [None] if no walk from the start reaches [t]. *)
  Definition distance (r : tree) (t : V.t) : option W.t := D.distance (snd r) t.
End SingleSource.

(** ** What is proved *)

Module SingleSourceLaws (W : LawfulPathWeightSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf Q)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include SingleSource W V S M Q H G.
  Module DL := DijkstraLaws W V S M Q H.
  Module BL := BellmanFordLaws W V M.
  Module I := WeightedViewInstances G.
  Import I DL.WK.

  Section Laws.
    Variable g : G.graph W.t.
    Hypothesis Hg : G.inv g.

    #[local] Notation wt := (G.weight_of g).
    #[local] Notation vs := (G.vertices_of g).

    Lemma adj_spec u v w : In (v, w) (adj g u) <-> wt u v = Some w.
    Proof.
      unfold adj. split.
      - generalize (G.succs_of g u) as l. induction l as [| x l IH]; cbn; [tauto |].
        destruct (G.weight_of g u x) as [w' |] eqn:E; [| exact IH].
        intros [F | Hin]; [injection F as -> ->; exact E | exact (IH Hin)].
      - intro Hw. destruct (G.weight_edge g u v w Hg Hw) as [_ Hin]. revert Hin.
        generalize (G.succs_of g u) as l. induction l as [| x l IH]; intros Hin; [destruct Hin |].
        cbn. destruct Hin as [-> | Hin].
        + rewrite Hw. left. reflexivity.
        + destruct (G.weight_of g u x); [right |]; exact (IH Hin).
    Qed.

    Lemma wt_vs u v w : wt u v = Some w -> In u vs /\ In v vs.
    Proof.
      intro Hw. destruct (G.weight_edge g u v w Hg Hw) as [Hu Hv]. split; [exact Hu |].
      exact (@succs_closed _ _ _ _ (@G.laws W.t) g u v Hg Hu Hv).
    Qed.

    (** Only an edge has a weight. *)
    Lemma wt_edge u v w : wt u v = Some w -> edge g u v.
    Proof. exact (G.weight_edge g u v w Hg). Qed.

    (** In the spec's words: when every edge has a weight, a walk from [s]
        reaches [t] exactly when [t] is [reachable] from [s]. *)
    Lemma walk_iff_reachable s t : all_weighted g ->
      (exists q c, walk wt s t q c) <-> reachable g [s] t.
    Proof.
      intro Ha. split.
      - intros (q & c & Hw). exact (walk_to_reachable wt g s t q c wt_edge Hw).
      - exact (reachable_to_walk wt g s t Ha).
    Qed.

    (** Two shortest walks cost the same. *)
    Lemma shortest_cost s t q c q' c' : shortest wt s t q c -> shortest wt s t q' c' -> c = c'.
    Proof.
      intros [Hw H1] [Hw' H2]. apply W.leb_antisym; [exact (H1 _ _ Hw') | exact (H2 _ _ Hw)].
    Qed.

    (** **** Dijkstra's algorithm *)

    Lemma dijkstra_tree s r : dijkstra g s = inl r ->
      source r = s /\ DL.good wt s (snd r) /\ DL.feasible wt (snd r).
    Proof.
      unfold dijkstra. destruct (D.dijkstra vs (adj g) s) as [d |] eqn:E; [| discriminate].
      intro F. injection F as <-. split; [reflexivity |].
      exact (DL.dijkstra_ok vs (adj g) wt s adj_spec wt_vs d E).
    Qed.

    (** A [path] is a shortest walk. *)
    Theorem dijkstra_path s r t q c : dijkstra g s = inl r -> path r t = Some (q, c) -> shortest wt s t q c.
    Proof.
      intro Hr. destruct (dijkstra_tree s r Hr) as (Hs & Hgood & Hfeas).
      destruct r as [s' d]. cbn in Hs, Hgood, Hfeas. subst s'.
      exact (DL.ok_path wt s d Hgood Hfeas t q c).
    Qed.

    (** A vertex has a [path] exactly when a walk from the start reaches it. *)
    Theorem dijkstra_reach s r t : dijkstra g s = inl r ->
      (exists q c, path r t = Some (q, c)) <-> exists q c, walk wt s t q c.
    Proof.
      intro Hr. destruct (dijkstra_tree s r Hr) as (Hs & Hgood & Hfeas).
      destruct r as [s' d]. cbn in Hs, Hgood, Hfeas. subst s'. split.
      - intros (q & c & Hp). exists q, c. exact (proj1 (DL.ok_path wt s d Hgood Hfeas t q c Hp)).
      - exact (DL.ok_path_some wt s d Hgood Hfeas t).
    Qed.

    (** The same, in the spec's words, when every edge has a weight: a vertex
        has a [path] exactly when it is [reachable] from the start. *)
    Corollary dijkstra_reachable s r t : all_weighted g -> dijkstra g s = inl r ->
      (exists q c, path r t = Some (q, c)) <-> reachable g [s] t.
    Proof. intros Ha Hr. rewrite (dijkstra_reach s r t Hr). exact (walk_iff_reachable s t Ha). Qed.

    (** [distance] is the cost of the [path]. *)
    Theorem dijkstra_distance s r t : dijkstra g s = inl r -> distance r t = option_map snd (path r t).
    Proof.
      intro Hr. destruct (dijkstra_tree s r Hr) as (Hs & Hgood & Hfeas).
      destruct r as [s' d]. cbn in Hs, Hgood, Hfeas. subst s'.
      exact (DL.ok_distance wt s d Hgood Hfeas t).
    Qed.

    (** An edge that [dijkstra] gives weighs less than [zero]. *)
    Theorem dijkstra_negative s u v : dijkstra g s = inr (u, v) ->
      exists w, wt u v = Some w /\ W.leb W.zero w = false.
    Proof.
      unfold dijkstra. destruct (D.dijkstra vs (adj g) s) as [d | [u' v']] eqn:E; [discriminate |].
      intro F. injection F as <- <-. exact (DL.dijkstra_neg vs (adj g) wt s adj_spec u' v' E).
    Qed.

    (** With no weight below [zero], [dijkstra] gives a tree. *)
    Theorem dijkstra_nonneg s : (forall u v w, wt u v = Some w -> W.leb W.zero w = true) ->
      exists r, dijkstra g s = inl r.
    Proof.
      intro Hnn. destruct (dijkstra g s) as [r | [u v]] eqn:E; [eauto |].
      destruct (dijkstra_negative s u v E) as (w & Hw & Hneg). rewrite (Hnn u v w Hw) in Hneg. discriminate.
    Qed.

    (** **** Bellman-Ford *)

    Lemma bellman_ford_tree s r : bellman_ford g s = inl r ->
      source r = s /\ BL.good wt s (snd r) /\ BL.feasible wt (snd r).
    Proof.
      unfold bellman_ford. destruct (B.bellman_ford vs (adj g) s) as [d |] eqn:E; [| discriminate].
      intro F. injection F as <-. split; [reflexivity |].
      exact (BL.bf_ok vs (adj g) wt s adj_spec wt_vs d E).
    Qed.

    (** A [path] is a shortest walk. *)
    Theorem bellman_ford_path s r t q c : bellman_ford g s = inl r -> path r t = Some (q, c) ->
      shortest wt s t q c.
    Proof.
      intro Hr. destruct (bellman_ford_tree s r Hr) as (Hs & Hgood & Hfeas).
      destruct r as [s' d]. cbn in Hs, Hgood, Hfeas. subst s'.
      exact (BL.ok_path wt s d Hgood Hfeas t q c).
    Qed.

    (** A vertex has a [path] exactly when a walk from the start reaches it. *)
    Theorem bellman_ford_reach s r t : bellman_ford g s = inl r ->
      (exists q c, path r t = Some (q, c)) <-> exists q c, walk wt s t q c.
    Proof.
      intro Hr. destruct (bellman_ford_tree s r Hr) as (Hs & Hgood & Hfeas).
      destruct r as [s' d]. cbn in Hs, Hgood, Hfeas. subst s'. split.
      - intros (q & c & Hp). exists q, c. exact (proj1 (BL.ok_path wt s d Hgood Hfeas t q c Hp)).
      - exact (BL.ok_path_some wt s d Hgood Hfeas t).
    Qed.

    Corollary bellman_ford_reachable s r t : all_weighted g -> bellman_ford g s = inl r ->
      (exists q c, path r t = Some (q, c)) <-> reachable g [s] t.
    Proof. intros Ha Hr. rewrite (bellman_ford_reach s r t Hr). exact (walk_iff_reachable s t Ha). Qed.

    (** [distance] is the cost of the [path]. *)
    Theorem bellman_ford_distance s r t : bellman_ford g s = inl r -> distance r t = option_map snd (path r t).
    Proof.
      intro Hr. destruct (bellman_ford_tree s r Hr) as (Hs & Hgood & Hfeas).
      destruct r as [s' d]. cbn in Hs, Hgood, Hfeas. subst s'.
      exact (BL.ok_distance wt s d Hgood Hfeas t).
    Qed.

    (** A list that [bellman_ford] gives: the start reaches a closed walk of
        negative cost, and the list, if it is not empty, is one. *)
    Theorem bellman_ford_cycle s c : bellman_ford g s = inr c ->
      neg_cycle wt s /\
      (c <> [] -> exists x q a cc, walk wt s x q a /\ walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof.
      unfold bellman_ford. destruct (B.bellman_ford vs (adj g) s) as [d | c'] eqn:E; [discriminate |].
      intro F. injection F as <-. exact (BL.bf_cycle vs (adj g) wt s adj_spec wt_vs c' E).
    Qed.

    (** [bellman_ford] fails exactly when the start reaches a closed walk of
        negative cost. *)
    Theorem bellman_ford_neg_iff s : neg_cycle wt s <-> exists c, bellman_ford g s = inr c.
    Proof.
      split.
      - intro Hn. destruct (bellman_ford g s) as [r | c] eqn:E; [exfalso | eauto].
        destruct (bellman_ford_tree s r E) as (_ & Hgood & Hfeas).
        exact (BL.ok_no_neg wt s (snd r) Hgood Hfeas Hn).
      - intros (c & E). exact (proj1 (bellman_ford_cycle s c E)).
    Qed.

    (** **** Both *)

    (** Where both give a tree, the distances are the same. *)
    Theorem agree s r1 r2 t : dijkstra g s = inl r1 -> bellman_ford g s = inl r2 ->
      distance r1 t = distance r2 t.
    Proof.
      intros H1 H2. rewrite (dijkstra_distance s r1 t H1), (bellman_ford_distance s r2 t H2).
      destruct (path r1 t) as [[q1 c1] |] eqn:P1.
      - pose proof (dijkstra_path s r1 t q1 c1 H1 P1) as S1.
        destruct (proj2 (bellman_ford_reach s r2 t H2) (ex_intro _ q1 (ex_intro _ c1 (proj1 S1))))
          as (q2 & c2 & P2).
        rewrite P2. cbn. f_equal. exact (shortest_cost s t q1 c1 q2 c2 S1 (bellman_ford_path s r2 t q2 c2 H2 P2)).
      - destruct (path r2 t) as [[q2 c2] |] eqn:P2; [exfalso | reflexivity].
        destruct (proj2 (dijkstra_reach s r1 t H1) (ex_intro _ q2 (ex_intro _ c2 (proj1 (bellman_ford_path s r2 t q2 c2 H2 P2)))))
          as (q1 & c1 & P1'). congruence.
    Qed.
  End Laws.
End SingleSourceLaws.
