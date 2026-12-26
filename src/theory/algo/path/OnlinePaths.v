(** * Shortest paths between every two vertices, kept up to date

    A directed graph with weights, and the table of its shortest paths that
    Floyd-Warshall gives (algo/path/Floyd.v): for each vertex, the tree of
    its shortest paths. When an edge [u -> v] of weight [w] is added, or
    the weight of one goes down to [w], each row [i] that reaches [u] takes
    [v] at its distance to [u] plus [w], if that is less, and then, through
    [v], every vertex that row [v] reaches ([through_edge]): the distance
    from [i] to [j] becomes the least of what it was and

<<
      d(i, u) + w + d(v, j)
>>

    which is all a new edge can change. That takes [O(n^2)] for [n]
    vertices, with a map whose operations take [O(log n)] more, where
    Floyd-Warshall would take [O(n^3)] again. The new edge makes a closed
    walk of negative cost exactly when [d(v, u) + w] is less than [zero];
    [insert] then gives that walk, [v] to [u] and back along the edge.

    Adding a vertex, or an edge with no weight, changes no distance.
    Removing a vertex or an edge, or raising a weight, can make distances
    longer, which this cannot undo: those run Floyd-Warshall again
    ([rebuild]). So does every change once a closed walk of negative cost
    has been found and the graph loses something; while it only grows, the
    walk stays negative, and the table stays failed.

    - [OnlinePaths] is the code, extracted to OCaml. It is a functor over
      the weights, the vertices, a map of them, a directed graph
      ([DirectedSig], model/Directed.v), and Floyd-Warshall itself, as
      [FloydDefs]: OCaml gives it [Allpairs.Floyd], the Floyd-Warshall
      that [Shortest.All] runs. So [rebuild] is the offline algorithm, and
      [through_edge] uses its [improve] and [pivot].
    - [OnlinePathsLaws] proves it. [ok n] says what the offline spec says of
      Floyd-Warshall's results (All.v): each row of the table is a
      shortest-path tree, [good] and [feasible] (Relax.v), for the weights
      of the graph as it is now; or some closed walk costs less than
      [zero], and the list, if not empty, is one. Every operation keeps it
      ([ok_add_weight], ...), the heart of it being [through_edge_ok]. So:
      - [path_spec], [path_reach], [distance_spec]: what Floyd-Warshall's
        [path] and [distance] are proved to give, [path] and [distance] give
        too;
      - [online_offline]: it fails exactly when Floyd-Warshall, run offline
        on the same graph, fails, and otherwise has the same distances
        between every two vertices.

    How it is proved: for a row [r] of [i], [through_edge] gives a row that
    no edge can improve ([feasible]), as the new edge only goes from [u],
    whose distance does not change, and each edge from a vertex reached
    through [v] is one that row [v] has already used. Each of its distances
    is the cost of some walk, or more ([squeeze]): with [feasible], no walk
    costs less than the distance, so the walk costs it exactly, and the row
    is [good]. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec Require Import Graph GraphCons GraphWeight.
From Fungi.spec Require FibHeap.
From Fungi.model Require Import Sigs View Directed.
From Fungi.algo.path Require Import Walks Relax Floyd Johnson All.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The offline algorithm *)

(** What the online code takes of Floyd-Warshall: its table, a tree of
    shortest paths for each vertex, the operations on rows that it is made
    of, and the algorithm itself. [Floyd.Floyd W V M] has them. *)
Module Type FloydDefs (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  (** A distance: a weight, and a number of edges. *)
  Definition dist : Type := (W.t * nat)%type.
  (** For each vertex reached, its distance, and its predecessor. *)
  Definition tree : Type := M.t (dist * V.t).
  (** For each vertex, the tree from it. *)
  Definition table : Type := M.t tree.
  Parameter row : table -> V.t -> tree.
  Parameter improve : V.t -> dist -> V.t -> tree -> tree.
  Parameter pivot : V.t -> tree -> tree -> tree.
  Parameter path : V.t -> tree -> V.t -> option (list V.t * W.t).
  Parameter distance : tree -> V.t -> option W.t.
  Parameter floyd_warshall : list V.t -> (V.t -> list (V.t * W.t)) -> table + list V.t.
End FloydDefs.

(** ** The code *)

Module OnlinePaths (W : PathGroupSig) (V : EqSig) (M : MapSig with Definition key := V.t)
    (G : DirectedSig with Definition elt := V.t) (F : FloydDefs W V M).

  (** The edges from [u] that have a weight, as pairs [(v, w)]: what
      Floyd-Warshall takes, as [All.AllPairs.adj]. *)
  Definition adj (g : G.graph W.t) (u : V.t) : list (V.t * W.t) :=
    fold_right (fun v acc => match G.weight_of g u v with
                             | Some w => (v, w) :: acc
                             | None   => acc
                             end) [] (G.succs_of g u).

  (** A graph, and its table of shortest paths; or a closed walk of
      negative cost in it. *)
  Record t : Type := Paths { graph : G.graph W.t; state : F.table + list V.t }.

  (** [rebuild g]: [g], with Floyd-Warshall's table, in [O(n^3)]. *)
  Definition rebuild (g : G.graph W.t) : t := Paths g (F.floyd_warshall (G.vertices_of g) (adj g)).

  (** The graph with no vertices. *)
  Definition empty : t := rebuild G.empty.

  (** Row [ri], with the edge [u -> v] of weight [w], [rv] being row [v]
      before it: [v] through [u], then every vertex through [v]. Nothing
      changes in a row that does not reach [u]. *)
  Definition through_edge (u v : V.t) (w : W.t) (rv ri : F.tree) : F.tree :=
    match M.find_opt u ri with
    | Some (du, _) => F.pivot v rv (F.improve v (dplus W.add du w) u ri)
    | None         => ri
    end.

  (** Every row of [vs], with the edge [u -> v] of weight [w]. *)
  Definition rows_through (vs : list V.t) (u v : V.t) (w : W.t) (tb : F.table) : F.table :=
    let rv := F.row tb v in
    fold_left (fun acc i => M.add i (through_edge u v w rv (F.row tb i)) acc) vs tb.

  (** [insert vs u v w tb]: the table [tb], of a graph with the vertices
      [vs], with the edge [u -> v] of weight [w]; or, if that edge closes a
      walk of negative cost, that walk: from [v] to [u], then back to [v]. *)
  Definition insert (vs : list V.t) (u v : V.t) (w : W.t) (tb : F.table) : F.table + list V.t :=
    let rv := F.row tb v in
    match M.find_opt u rv with
    | Some (dvu, _) =>
        if W.leb W.zero (W.add (fst dvu) w) then inl (rows_through vs u v w tb)
        else inr (match F.path v rv u with Some (q, _) => q ++ [v] | None => [] end)
    | None => inl (rows_through vs u v w tb)
    end.

  (** [of_graph g]: [g], with its shortest paths. *)
  Definition of_graph (g : G.graph W.t) : t := rebuild g.

  (** [add_vertex v n]: [n] with the vertex [v], which no walk reaches yet:
      no distance changes. *)
  Definition add_vertex (v : V.t) (n : t) : t := Paths (G.add_vertex v (graph n)) (state n).

  (** [add_edge u v n]: [n] with the edge [u -> v], with no weight: the
      shortest paths only use edges that have one, so none changes. *)
  Definition add_edge (u v : V.t) (n : t) : t := Paths (G.add_edge u v (graph n)) (state n).

  (** [add_weight w u v n]: [n] with the edge [u -> v] of weight [w]. A new
      edge, or a weight that goes down, updates the table in [O(n^2)]; a
      weight that goes up builds it again. *)
  Definition add_weight (w : W.t) (u v : V.t) (n : t) : t :=
    let g := graph n in
    let g' := G.add_weight w u v g in
    let grow := Paths g' (match state n with
                          | inl tb => insert (G.vertices_of g') u v w tb
                          | inr c  => inr c
                          end) in
    if G.has_vertex g u && G.has_vertex g v then
      match G.weight_of g u v with
      | Some w0 => if W.leb w w0 then grow else rebuild g'
      | None    => grow
      end
    else Paths g' (state n).

  (** [remove_vertex v n]: [n] without [v] and its edges, its table built
      again. *)
  Definition remove_vertex (v : V.t) (n : t) : t := rebuild (G.remove_vertex v (graph n)).

  (** [remove_edge u v n]: [n] without the edge [u -> v], its table built
      again. *)
  Definition remove_edge (u v : V.t) (n : t) : t := rebuild (G.remove_edge u v (graph n)).

  (** [path n s t]: a shortest walk from [s] to [t], and its cost; [None]
      if no walk reaches [t], or if some closed walk costs less than
      [zero]. *)
  Definition path (n : t) (s t : V.t) : option (list V.t * W.t) :=
    match state n with
    | inl tb => F.path s (F.row tb s) t
    | inr _  => None
    end.

  (** [distance n s t]: the cost of a shortest walk from [s] to [t]. *)
  Definition distance (n : t) (s t : V.t) : option W.t :=
    match state n with
    | inl tb => F.distance (F.row tb s) t
    | inr _  => None
    end.

  (** A closed walk of negative cost, if there is one: then there are no
      shortest walks. *)
  Definition negative_cycle (n : t) : option (list V.t) :=
    match state n with
    | inl _ => None
    | inr c => Some c
    end.
End OnlinePaths.

(** ** What is proved *)

Module OnlinePathsLaws (W : LawfulPathGroupSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf Q)
    (G : DirectedSig with Definition elt := V.t).
  Module DV := DirectedView G.
  Module AL := AllPairsLaws W V S M Q H DV.
  Module FL := AL.FL.
  Include OnlinePaths W V M G FL.
  Import FL.WK.

  #[local] Notation lle := (lexleb W.leb).
  #[local] Notation dadd a w := (dplus W.add a w).
  #[local] Notation dsum a b := (psum W.add a b).

  (** **** Distances *)

  Lemma dsum_assoc a b c : dsum (dsum a b) c = dsum a (dsum b c).
  Proof. unfold psum. cbn. f_equal; [rewrite W.add_assoc; reflexivity | lia]. Qed.

  Lemma add_le2 a b c d : W.leb a b = true -> W.leb c d = true -> W.leb (W.add a c) (W.add b d) = true.
  Proof.
    intros H1 H2. apply (W.leb_trans _ (W.add b c)); [apply W.add_leb_mono, H1 |].
    rewrite (W.add_comm b c), (W.add_comm b d). apply W.add_leb_mono, H2.
  Qed.

  (** A distance, then one of [zero] or more, is no nearer. *)
  Lemma dsum_le a x : W.leb W.zero (fst x) = true -> lle a (dsum a x) = true.
  Proof.
    intro H. destruct x as [x k]. cbn in H. unfold lexleb, psum. cbn.
    rewrite (le_add_nonneg _ _ H).
    destruct (W.leb (W.add (fst a) x) (fst a)); [apply Nat.leb_le; lia | reflexivity].
  Qed.

  (** A lighter last edge is no further. *)
  Lemma lle_dadd_w a w1 w2 : W.leb w1 w2 = true -> lle (dadd a w1) (dadd a w2) = true.
  Proof.
    intro H. unfold lexleb, dplus. cbn. rewrite (add_comm_leb _ _ (fst a) H).
    destruct (W.leb (W.add (fst a) w2) (W.add (fst a) w1)); [apply Nat.leb_le; lia | reflexivity].
  Qed.

  (** [improve] changes no other vertex. *)
  Lemma improve_other j x p d z : z <> j -> M.find_opt z (FL.improve j x p d) = M.find_opt z d.
  Proof.
    intro Hz. unfold FL.improve. destruct (M.find_opt j d) as [[c q] |].
    - destruct (lexleb W.leb c x); [reflexivity | apply M.find_add_neq, Hz].
    - apply M.find_add_neq, Hz.
  Qed.

  (** **** Walks along feasible rows *)

  Section Feasible.
    Variable wt : V.t -> V.t -> option W.t.
    Variable d : FL.tree.
    Hypothesis Hf : FL.feasible wt d.

    (** A row that no edge can improve has the end of every walk at most as
        far as its start plus the walk: its cost and its number of edges. *)
    Lemma feas_walk l : forall x e c, M.find_opt x d = Some e -> cost_from wt x W.zero l = Some c ->
      exists e', M.find_opt (last l x) d = Some e' /\ lle (fst e') (dsum (fst e) (c, length l)) = true.
    Proof.
      induction l as [| y l IH]; intros x e c He Hc.
      - cbn in Hc. injection Hc as <-. exists e. split; [exact He |]. rewrite dsum_0. apply lle_refl.
      - cbn [cost_from] in Hc. destruct (wt x y) as [w1 |] eqn:E1; [| discriminate].
        rewrite cost_from_acc in Hc. destruct (cost_from wt y W.zero l) as [c1 |] eqn:Ec1; [| discriminate].
        cbn in Hc. injection Hc as <-.
        destruct (Hf x y w1 e E1 He) as (ey & Hey & Hley).
        destruct (IH y ey c1 Hey Ec1) as (e' & He' & Hle'). rewrite last_cons_d.
        exists e'. split; [exact He' |]. apply (lle_trans _ _ _ Hle').
        apply (lle_trans _ (dsum (dadd (fst e) w1) (c1, length l))); [apply lle_dsum_l, Hley |].
        destruct e as [[a k] pe]. unfold psum, dplus. cbn.
        rewrite W.add_0_l, W.add_assoc. replace (k + Datatypes.S (length l)) with (Datatypes.S (k + length l)) by lia.
        apply lle_refl.
    Qed.
  End Feasible.

  (** **** The same weights *)

  Section Ext.
    Variables wt wt' : V.t -> V.t -> option W.t.
    Hypothesis Heq : forall x y, wt' x y = wt x y.

    Lemma cost_from_ext l : forall x acc, cost_from wt' x acc l = cost_from wt x acc l.
    Proof.
      induction l as [| y l IH]; intros x acc; cbn; [reflexivity |].
      rewrite Heq. destruct (wt x y); [apply IH | reflexivity].
    Qed.

    Lemma walk_ext s t q c : walk wt s t q c -> walk wt' s t q c.
    Proof.
      intros (Hh & Hl & Hc). split; [exact Hh |]. split; [exact Hl |].
      destruct q as [| x l]; [discriminate |]. cbn in Hc |- *. rewrite cost_from_ext. exact Hc.
    Qed.

    Lemma row_ext i d : FL.good wt i d -> FL.feasible wt d -> FL.good wt' i d /\ FL.feasible wt' d.
    Proof.
      intros (Hr & Hw & Hp) Hf. split; [split; [exact Hr | split] |].
      - intros z x p Hz. destruct (Hw z x p Hz) as (q & Hq & Hl). exists q. split; [apply walk_ext, Hq | exact Hl].
      - intros z x p Hz. destruct (Hp z x p Hz) as [H | (w1 & y & q & E & H1 & H2)]; [left; exact H | right].
        exists w1, y, q. rewrite Heq. auto.
      - intros x y w1 e E He. rewrite Heq in E. exact (Hf x y w1 e E He).
    Qed.
  End Ext.

  (** **** One row, with an edge added *)

  Section Insert.
    Variables (wt wt' : V.t -> V.t -> option W.t) (u v : V.t) (w : W.t).
    (** [wt'] is [wt] with [u -> v] of weight [w], new or lighter than it
        was. *)
    Hypothesis Huv : wt' u v = Some w.
    Hypothesis Hother : forall x y, ~ (x = u /\ y = v) -> wt' x y = wt x y.
    Hypothesis Hless : forall w0, wt u v = Some w0 -> W.leb w w0 = true.

    Lemma wt_le x y c : wt x y = Some c -> exists c', wt' x y = Some c' /\ W.leb c' c = true.
    Proof.
      intro E. destruct (FL.eq_dec x u) as [Ex | Hx]; [destruct (FL.eq_dec y v) as [Ey | Hy] |].
      - subst x y. exists w. split; [exact Huv | exact (Hless c E)].
      - exists c. rewrite Hother by (intros [_ F]; exact (Hy F)). split; [exact E | apply leb_refl].
      - exists c. rewrite Hother by (intros [F _]; exact (Hx F)). split; [exact E | apply leb_refl].
    Qed.

    Lemma cost_from_le l : forall x acc acc' c, W.leb acc' acc = true -> cost_from wt x acc l = Some c ->
      exists c', cost_from wt' x acc' l = Some c' /\ W.leb c' c = true.
    Proof.
      induction l as [| y l IH]; intros x acc acc' c Ha E; cbn in E |- *.
      - injection E as <-. exists acc'. split; [reflexivity | exact Ha].
      - destruct (wt x y) as [w1 |] eqn:E1; [| discriminate].
        destruct (wt_le x y w1 E1) as (w1' & E1' & Hw1). rewrite E1'.
        apply (IH y (W.add acc w1)); [apply add_le2; assumption | exact E].
    Qed.

    (** Every walk is still one, and costs no more. *)
    Lemma walk_le s t q c : walk wt s t q c -> exists c', walk wt' s t q c' /\ W.leb c' c = true.
    Proof.
      intros (Hh & Hl & Hc). destruct q as [| x l]; [discriminate |].
      cbn in Hc. destruct (cost_from_le l x W.zero W.zero c (leb_refl _) Hc) as (c' & Hc' & Hle).
      exists c'. split; [split; [exact Hh | split; [exact Hl | exact Hc']] | exact Hle].
    Qed.

    (** A row that no edge of [wt'] can improve, with [i] at [zero] or
        less, whose distances are each at least that of the predecessor
        plus the edge from it, and each at least the cost of a walk with as
        many edges, is a shortest-path tree: no walk costs less than its
        distance, so the walk costs it exactly. *)
    Lemma squeeze i d : FL.feasible wt' d ->
      (exists e, M.find_opt i d = Some e /\ lle (fst e) (W.zero, 0) = true /\
                 (fst e = (W.zero, 0) -> e = ((W.zero, 0), i))) ->
      (forall z x p, M.find_opt z d = Some (x, p) ->
         (z = i /\ x = (W.zero, 0) /\ p = i) \/
         exists w1 y q, wt' p z = Some w1 /\ M.find_opt p d = Some (y, q) /\ lle (dadd y w1) x = true) ->
      (forall z x p, M.find_opt z d = Some (x, p) ->
         exists q c, walk wt' i z q c /\ W.leb c (fst x) = true /\ length q = Datatypes.S (snd x)) ->
      FL.good wt' i d.
    Proof.
      intros Hf Hroot Hpred Hwalk. split; [exact Hroot |]. split; [| exact Hpred].
      intros z x p Hz. destruct (Hwalk z x p Hz) as (q & c & Hq & Hc & Hlen).
      exists q. split; [| exact Hlen].
      destruct Hroot as (e & He & Hle & _).
      assert (Hdi : FL.dw d i = Some (fst (fst e))) by (unfold FL.dw, FL.distance; rewrite He; destruct e; reflexivity).
      destruct (potential wt' (FL.dw d) (FL.dw_feasible wt' d Hf) i z q c _ Hdi (lle_fst _ _ Hle) Hq)
        as (y & Hy & Hyc).
      unfold FL.dw, FL.distance in Hy. rewrite Hz in Hy. injection Hy as Ey. subst y.
      rewrite <- (W.leb_antisym _ _ Hc Hyc). exact Hq.
    Qed.

    (** Row [v] before the edge. *)
    Variable rv : FL.tree.
    Hypotheses (Hgv : FL.good wt v rv) (Hfv : FL.feasible wt rv).
    (** The edge closes no walk of negative cost. *)
    Hypothesis Hnn : forall dvu p, M.find_opt u rv = Some (dvu, p) -> W.leb W.zero (W.add (fst dvu) w) = true.

    Lemma rv_root : M.find_opt v rv = Some ((W.zero, 0), v).
    Proof. exact (FL.ok_root wt v rv Hgv Hfv). Qed.

    (** A closed walk from [v] costs [zero] or more. *)
    Lemma closed_nonneg q c : walk wt v v q c -> W.leb W.zero c = true.
    Proof.
      intro Hq. destruct (W.leb W.zero c) eqn:E; [reflexivity | exfalso].
      apply (FL.ok_no_neg wt v rv Hgv Hfv). exists v, [v], W.zero, q, c.
      split; [apply walk_one |]. split; [exact Hq | exact E].
    Qed.

    Lemma w_nonneg_loop : u = v -> W.leb W.zero w = true.
    Proof.
      intros Euv. pose proof Hnn as Hn. rewrite Euv in Hn. specialize (Hn _ _ rv_root).
      cbn [fst] in Hn. rewrite W.add_0_l in Hn. exact Hn.
    Qed.

    Lemma rv_walk z x p : M.find_opt z rv = Some (x, p) ->
      exists q, walk wt v z q (fst x) /\ length q = Datatypes.S (snd x).
    Proof. intro Hz. destruct Hgv as (_ & Hw & _). exact (Hw z x p Hz). Qed.

    (** In a row that no edge can improve, a vertex is at most as far as
        [v], then on as row [v] has it. *)
    Lemma triangle d a pa z b p : FL.feasible wt d -> M.find_opt v d = Some (a, pa) -> M.find_opt z rv = Some (b, p) ->
      exists e, M.find_opt z d = Some e /\ lle (fst e) (dsum a b) = true.
    Proof.
      intros Hf Ha Hb. destruct (rv_walk z b p Hb) as (q & (Hh & Hl & Hc) & Hlen).
      destruct q as [| x l]; [discriminate |]. cbn in Hh. injection Hh as Ex. subst x.
      cbn [cost] in Hc. rewrite last_cons_d in Hl.
      destruct (feas_walk wt d Hf l v (a, pa) (fst b) Ha Hc) as (e & He & Hle). rewrite Hl in He.
      exists e. split; [exact He |]. cbn in Hlen. injection Hlen as Hlen. rewrite Hlen in Hle. destruct b. exact Hle.
    Qed.

    (** Row [i] before the edge. *)
    Variable i : V.t.
    Variable r : FL.tree.
    Hypotheses (Hgi : FL.good wt i r) (Hfi : FL.feasible wt r).

    Lemma old_walk z x p : M.find_opt z r = Some (x, p) ->
      exists q c, walk wt' i z q c /\ W.leb c (fst x) = true /\ length q = Datatypes.S (snd x).
    Proof.
      intro Hz. destruct Hgi as (_ & Hw & _). destruct (Hw z x p Hz) as (q & Hq & Hlen).
      destruct (walk_le _ _ _ _ Hq) as (c & Hq' & Hc). exists q, c. auto.
    Qed.

    (** A row that does not reach [u] does not change. *)
    Lemma through_none : M.find_opt u r = None -> FL.good wt' i r /\ FL.feasible wt' r.
    Proof.
      intro Hu.
      assert (Hf : FL.feasible wt' r).
      { intros x y w1 e Hw1 He. destruct (FL.eq_dec x u) as [Ex | Hx]; [subst x; congruence |].
        rewrite Hother in Hw1 by (intros [F _]; exact (Hx F)). exact (Hfi x y w1 e Hw1 He). }
      split; [| exact Hf]. apply squeeze; [exact Hf | exact (proj1 Hgi) | | exact old_walk].
      intros z x p Hz. destruct Hgi as (_ & _ & Hpred).
      destruct (Hpred z x p Hz) as [Hs | (w1 & y & q & Hw1 & Hp & Hle)]; [left; exact Hs | right].
      destruct (FL.eq_dec p u) as [Ep | Hp']; [subst p; congruence |].
      exists w1, y, q. rewrite Hother by (intros [F _]; exact (Hp' F)). auto.
    Qed.

    (** A row that reaches [u], at [du]: [v] through [u], then every vertex
        through [v]. *)
    Lemma through_some du pu : M.find_opt u r = Some (du, pu) ->
      FL.good wt' i (FL.pivot v rv (FL.improve v (dadd du w) u r)) /\
      FL.feasible wt' (FL.pivot v rv (FL.improve v (dadd du w) u r)).
    Proof.
      intro Hu. set (r1 := FL.improve v (dadd du w) u r).
      assert (Hr1v : exists a pa, M.find_opt v r1 = Some (a, pa) /\ lle a (dadd du w) = true /\
                       (M.find_opt v r = Some (a, pa) \/ (a, pa) = (dadd du w, u))).
      { destruct (FL.improve_le v (dadd du w) u r) as ([a pa] & Ha & Hle).
        exists a, pa. split; [exact Ha |]. split; [exact Hle |].
        destruct (FL.improve_cases v (dadd du w) u r v (a, pa) Ha) as [H | (_ & E & _)]; [left; exact H | right; exact E]. }
      destruct Hr1v as (a & pa & Hva & Hale & Hacase).
      set (r' := fold_left (FL.through v a) (M.bindings rv) r1).
      assert (Hpiv : FL.pivot v rv r1 = r') by (unfold FL.pivot; rewrite Hva; reflexivity). rewrite Hpiv.
      (* what the new row has *)
      assert (Hdle : FL.dle r' r).
      { exact (FL.dle_trans _ _ _ (FL.fold_dle v a (M.bindings rv) r1) (FL.improve_dle v (dadd du w) u r)). }
      assert (Hv' : M.find_opt v r' = Some (a, pa)) by (unfold r'; rewrite FL.fold_x; exact Hva).
      assert (Hlow : forall j b p, M.find_opt j rv = Some (b, p) -> j <> v ->
                       exists e, M.find_opt j r' = Some e /\ lle (fst e) (dsum a b) = true).
      { intros j b p Hj Hjv. apply (FL.fold_le v a (M.bindings rv) r1 j b p); [apply M.bindings_spec, Hj | exact Hjv]. }
      assert (Hcases : forall z e, M.find_opt z r' = Some e ->
                M.find_opt z r1 = Some e \/
                (z <> v /\ exists b, In (z, (b, snd e)) (M.bindings rv) /\ fst e = dsum a b /\
                   forall e0, M.find_opt z r1 = Some e0 -> lle (fst e0) (fst e) = false))
        by (intros z e Hz; exact (FL.fold_cases v a (M.bindings rv) r1 z e Hz)).
      assert (Hr1 : forall z e, M.find_opt z r1 = Some e ->
                M.find_opt z r = Some e \/
                (z = v /\ e = (dadd du w, u) /\ forall e0, M.find_opt v r = Some e0 -> lle (fst e0) (dadd du w) = false))
        by (intros z e Hz; exact (FL.improve_cases v (dadd du w) u r z e Hz)).
      (* [u] does not move *)
      assert (Hu' : M.find_opt u r' = Some (du, pu)).
      { destruct (Hdle u (du, pu) Hu) as (e & He & _). rewrite He. f_equal.
        destruct (Hcases u e He) as [H1 | (Huv' & b & Hin & Hb & Hs)].
        - destruct (Hr1 u e H1) as [H2 | (Euv & Ee & Hs)]; [congruence |]. exfalso.
          pose proof (Hs (du, pu)) as F. rewrite <- Euv in F. specialize (F Hu). cbn [fst] in F.
          rewrite (dadd_le du w (w_nonneg_loop Euv)) in F. discriminate.
        - exfalso. apply M.bindings_spec in Hin. unfold r1 in Hs. rewrite improve_other in Hs by exact Huv'.
          specialize (Hs (du, pu) Hu). cbn [fst] in Hs. rewrite Hb in Hs.
          destruct Hacase as [Hold | Enew].
          + destruct (triangle r a pa u b (snd e) Hfi Hold Hin) as (e1 & He1 & Hle1).
            rewrite Hu in He1. injection He1 as Ee1. subst e1. cbn [fst] in Hle1. congruence.
          + injection Enew as Ea _. subst a. rewrite dadd_dsum, dsum_assoc, dsum_le in Hs; [discriminate |].
            cbn. rewrite W.add_0_l, W.add_comm. exact (Hnn b (snd e) Hin). }
      assert (Hfeas : FL.feasible wt' r').
      { intros x y w1 e Hw1 He. destruct (FL.eq_dec x v) as [Ex | Hxv].
        - subst x. rewrite Hv' in He. injection He as Ee. subst e.
          destruct (FL.eq_dec y v) as [Ey | Hyv].
          + subst y. exists (a, pa). split; [exact Hv' |]. apply dadd_le.
            destruct (FL.eq_dec u v) as [Euv | Huv'].
            * pose proof Huv as Hw. rewrite Euv in Hw. rewrite Hw in Hw1. injection Hw1 as Ew. subst w1.
              exact (w_nonneg_loop Euv).
            * rewrite Hother in Hw1 by (intros [F _]; exact (Huv' (eq_sym F))).
              pose proof (closed_nonneg _ _ (walk_snoc wt v v v [v] W.zero w1 (walk_one wt v) Hw1)) as Hc.
              rewrite W.add_0_l in Hc. exact Hc.
          + rewrite Hother in Hw1 by (intros [_ F]; exact (Hyv F)).
            destruct (Hfv v y w1 _ Hw1 rv_root) as ([b p] & Hb & Hle).
            destruct (Hlow y b p Hb Hyv) as (e' & He' & Hle'). exists e'. split; [exact He' |].
            cbn [fst] in Hle |- *. apply (lle_trans _ _ _ Hle'). rewrite dadd_dsum. apply lle_dsum_r, Hle.
        - destruct (FL.eq_dec x u) as [Ex | Hxu].
          + subst x. rewrite Hu' in He. injection He as Ee. subst e.
            destruct (FL.eq_dec y v) as [Ey | Hyv].
            * subst y. rewrite Huv in Hw1. injection Hw1 as Ew. subst w1.
              exists (a, pa). split; [exact Hv' | exact Hale].
            * rewrite Hother in Hw1 by (intros [_ F]; exact (Hyv F)).
              destruct (Hfi u y w1 (du, pu) Hw1 Hu) as (e1 & He1 & Hle1).
              destruct (Hdle y e1 He1) as (e2 & He2 & Hle2). exists e2. split; [exact He2 | exact (lle_trans _ _ _ Hle2 Hle1)].
          + rewrite Hother in Hw1 by (intros [F _]; exact (Hxu F)).
            destruct (Hcases x e He) as [H1 | (_ & b & Hin & Hb & _)].
            * unfold r1 in H1. rewrite improve_other in H1 by exact Hxv.
              destruct (Hfi x y w1 e Hw1 H1) as (e1 & He1 & Hle1).
              destruct (Hdle y e1 He1) as (e2 & He2 & Hle2). exists e2. split; [exact He2 | exact (lle_trans _ _ _ Hle2 Hle1)].
            * apply M.bindings_spec in Hin. destruct (FL.eq_dec y v) as [Ey | Hyv].
              -- subst y. exists (a, pa). split; [exact Hv' |]. rewrite Hb, dsum_dadd. apply dsum_le. cbn.
                 destruct (rv_walk x b (snd e) Hin) as (q & Hq & _).
                 exact (closed_nonneg _ _ (walk_snoc wt v x v q (fst b) w1 Hq Hw1)).
              -- destruct (Hfv x y w1 (b, snd e) Hw1 Hin) as ([b' p'] & Hb' & Hle).
                 destruct (Hlow y b' p' Hb' Hyv) as (e' & He' & Hle'). exists e'. split; [exact He' |].
                 apply (lle_trans _ _ _ Hle'). rewrite Hb, dsum_dadd. apply lle_dsum_r, Hle. }
      split; [| exact Hfeas]. apply squeeze; [exact Hfeas | | |].
      - (* [i] at [zero] *)
        pose proof (FL.ok_root wt i r Hgi Hfi) as Hi. destruct (Hdle i _ Hi) as (e & He & Hle).
        exists e. split; [exact He |]. split; [exact Hle |]. intro E.
        destruct (Hcases i e He) as [H1 | (Hiv & b & _ & _ & Hs)].
        + destruct (Hr1 i e H1) as [H2 | (Eiv & Ee & Hs)]; [rewrite Hi in H2; injection H2 as E2; exact (eq_sym E2) |].
          exfalso.
          rewrite Eiv in Hi. specialize (Hs _ Hi). rewrite Ee in E. cbn [fst] in E, Hs.
          rewrite E, lle_refl in Hs. discriminate.
        + exfalso. unfold r1 in Hs. rewrite improve_other in Hs by exact Hiv. specialize (Hs _ Hi). cbn [fst] in Hs.
          rewrite E, lle_refl in Hs. discriminate.
      - (* each one through its predecessor *)
        intros z x p Hz. destruct (Hcases z (x, p) Hz) as [H1 | (Hzv & b & Hin & Hb & _)].
        + destruct (Hr1 z (x, p) H1) as [H2 | (Ezv & Ee & _)].
          * destruct Hgi as (_ & _ & Hpred).
            destruct (Hpred z x p H2) as [Hs | (w1 & y & q & Hw1 & Hp & Hle)]; [left; exact Hs | right].
            destruct (wt_le p z w1 Hw1) as (w1' & Hw1' & Hlew).
            destruct (Hdle p (y, q) Hp) as ([y2 q2] & Hp2 & Hle2).
            exists w1', y2, q2. split; [exact Hw1' |]. split; [exact Hp2 |].
            apply (lle_trans _ (dadd y w1')); [exact (lle_dadd _ _ w1' Hle2) |].
            exact (lle_trans _ _ _ (lle_dadd_w y _ _ Hlew) Hle).
          * injection Ee as Ex Ep. subst x p z. right. exists w, du, pu.
            split; [exact Huv |]. split; [exact Hu' | apply lle_refl].
        + cbn [fst snd] in Hin, Hb. apply M.bindings_spec in Hin. right.
          destruct Hgv as (_ & _ & Hpredv).
          destruct (Hpredv z b p Hin) as [(E & _) | (w1 & yb & qb & Hw1 & Hp & Hle)]; [contradiction |].
          rewrite <- (Hother p z) in Hw1 by (intros [_ F]; exact (Hzv F)).
          destruct (FL.eq_dec p v) as [Ep | Hpv].
          * subst p. rewrite rv_root in Hp. injection Hp as Eyb Eqb. subst yb qb. exists w1, a, pa.
            split; [exact Hw1 |]. split; [exact Hv' |]. rewrite Hb, dadd_dsum. apply lle_dsum_r, Hle.
          * destruct (Hlow p yb qb Hp Hpv) as ([y2 q2] & Hp2 & Hle2). exists w1, y2, q2.
            split; [exact Hw1 |]. split; [exact Hp2 |]. rewrite Hb.
            apply (lle_trans _ (dadd (dsum a yb) w1)); [exact (lle_dadd _ _ w1 Hle2) |].
            rewrite dsum_dadd. apply lle_dsum_r, Hle.
      - (* each one the cost of a walk, or more *)
        assert (Hnew : exists q c, walk wt' i v q c /\ W.leb c (fst (dadd du w)) = true /\
                                   length q = Datatypes.S (snd (dadd du w))).
        { destruct (old_walk u du pu Hu) as (q & c & Hq & Hc & Hlen).
          exists (q ++ [v]), (W.add c w). split; [exact (walk_snoc wt' i u v q c w Hq Huv) |].
          split; [cbn; apply W.add_leb_mono, Hc |]. rewrite length_app, Hlen. cbn. lia. }
        assert (Hwa : exists q c, walk wt' i v q c /\ W.leb c (fst a) = true /\ length q = Datatypes.S (snd a)).
        { destruct Hacase as [Hold | Enew]; [exact (old_walk v a pa Hold) |].
          injection Enew as Ea _. subst a. exact Hnew. }
        intros z x p Hz. destruct (Hcases z (x, p) Hz) as [H1 | (Hzv & b & Hin & Hb & _)].
        + destruct (Hr1 z (x, p) H1) as [H2 | (Ezv & Ee & _)]; [exact (old_walk z x p H2) |].
          injection Ee as Ex Ep. subst x p z. exact Hnew.
        + cbn [fst snd] in Hin, Hb. apply M.bindings_spec in Hin.
          destruct Hwa as (qa & ca & Hqa & Hca & Hla).
          destruct (rv_walk z b p Hin) as (qb & Hqb & Hlb). destruct (walk_le _ _ _ _ Hqb) as (cb & Hqb' & Hcb).
          destruct (walk_app wt' i v z qa qb ca cb Hqa Hqb') as [Hw Hl].
          exists (qa ++ tl qb), (W.add ca cb). split; [exact Hw |]. rewrite Hb.
          split; [exact (add_le2 _ _ _ _ Hca Hcb) |].
          unfold psum. cbn [snd]. rewrite length_app in Hl |- *. lia.
    Qed.

    Lemma through_ok : FL.good wt' i (through_edge u v w rv r) /\ FL.feasible wt' (through_edge u v w rv r).
    Proof.
      unfold through_edge. destruct (M.find_opt u r) as [[du pu] |] eqn:Hu.
      - exact (through_some du pu Hu).
      - exact (through_none Hu).
    Qed.
  End Insert.

  (** So [through_edge] gives a shortest-path tree from [i], for the new
      weights, if the edge closes no walk of negative cost. *)
  Theorem through_edge_ok wt wt' u v w rv i r :
    wt' u v = Some w -> (forall x y, ~ (x = u /\ y = v) -> wt' x y = wt x y) ->
    (forall w0, wt u v = Some w0 -> W.leb w w0 = true) ->
    FL.good wt v rv -> FL.feasible wt rv ->
    (forall dvu p, M.find_opt u rv = Some (dvu, p) -> W.leb W.zero (W.add (fst dvu) w) = true) ->
    FL.good wt i r -> FL.feasible wt r ->
    FL.good wt' i (through_edge u v w rv r) /\ FL.feasible wt' (through_edge u v w rv r).
  Proof. intros. eapply through_ok; eassumption. Qed.

  Lemma neg_lower c c' : W.leb W.zero c = false -> W.leb c' c = true -> W.leb W.zero c' = false.
  Proof.
    intros Hn Hle. destruct (W.leb W.zero c') eqn:E; [| reflexivity].
    rewrite (W.leb_trans _ _ _ E Hle) in Hn. discriminate.
  Qed.

  (** **** Every row *)

  (** Every row is a shortest-path tree, for the weights of [g]: what
      Floyd-Warshall's table is (All.v). *)
  Definition rows_ok (g : G.graph W.t) (tb : FL.table) : Prop :=
    forall s, FL.good (G.weight_of g) s (FL.row tb s) /\ FL.feasible (G.weight_of g) (FL.row tb s).

  (** Some closed walk costs less than [zero], and [c], if not empty, is
      one: what Floyd-Warshall's list is. *)
  Definition cycle_ok (g : G.graph W.t) (c : list V.t) : Prop :=
    neg_walk (G.weight_of g) /\
    (c <> [] -> exists x cc, walk (G.weight_of g) x x c cc /\ W.leb W.zero cc = false).

  (** The invariant. *)
  Definition ok (n : t) : Prop :=
    G.inv (graph n) /\
    match state n with
    | inl tb => rows_ok (graph n) tb
    | inr c  => cycle_ok (graph n) c
    end.

  Lemma row_through vs u v w tb i : FL.row (rows_through vs u v w tb) i =
    if in_dec FL.eq_dec i vs then through_edge u v w (FL.row tb v) (FL.row tb i) else FL.row tb i.
  Proof.
    unfold rows_through, FL.row at 1.
    rewrite (FL.find_fold_add (fun k => through_edge u v w (FL.row tb v) (FL.row tb k)) vs tb i).
    destruct (in_dec FL.eq_dec i vs); reflexivity.
  Qed.

  Section Graph.
    Variable g : G.graph W.t.
    Hypothesis Hg : G.inv g.

    Lemma adj_spec u v w : In (v, w) (adj g u) <-> G.weight_of g u v = Some w.
    Proof. exact (AL.adj_spec g Hg u v w). Qed.

    Lemma wt_vs : weights_within (G.vertices_of g) (G.weight_of g).
    Proof. intros u v w E. exact (AL.wt_vs g Hg u v w E). Qed.

    Lemma ok_rebuild : ok (rebuild g).
    Proof.
      split; [exact Hg |]. cbn. destruct (FL.floyd_warshall (G.vertices_of g) (adj g)) as [tb | c] eqn:E.
      - intro s. exact (FL.fw_ok _ _ _ adj_spec wt_vs tb E s).
      - exact (FL.fw_cycle _ _ _ adj_spec wt_vs c E).
    Qed.

    (** A row from a vertex that is not one of [g] has only that vertex. *)
    Lemma row_outside tb s u : rows_ok g tb -> ~ In s (G.vertices_of g) -> In u (G.vertices_of g) ->
      M.find_opt u (FL.row tb s) = None.
    Proof.
      intros Hok Hs Hu. destruct (M.find_opt u (FL.row tb s)) as [[x p] |] eqn:E; [exfalso | reflexivity].
      destruct (Hok s) as [(_ & Hw & _) _]. destruct (Hw u x p E) as (q & Hq & _).
      destruct (walk_cons _ s u q _ Hq) as (l & El). subst q.
      destruct (Nat.le_gt_cases 2 (length (s :: l))) as [H2 | H2].
      - exact (Hs (walk_in _ _ wt_vs s u _ _ s Hq H2 (or_introl eq_refl))).
      - destruct l; [| cbn in H2; lia]. destruct (walk_one_inv _ s u _ Hq) as [Eu _]. subst u. exact (Hs Hu).
    Qed.
  End Graph.

  Lemma wt_add_vertex (g : G.graph W.t) v x y : G.inv g -> G.weight_of (G.add_vertex v g) x y = G.weight_of g x y.
  Proof. intro Hg. exact (@weight_gc_vertex _ _ _ _ _ _ _ _ G.weighted_cons_laws g v x y Hg). Qed.

  Lemma wt_add_edge (g : G.graph W.t) u v x y : G.inv g -> G.weight_of (G.add_edge u v g) x y = G.weight_of g x y.
  Proof. intro Hg. exact (@weight_gc_edge _ _ _ _ _ _ _ _ G.weighted_cons_laws g u v x y Hg). Qed.

  Lemma wt_add_weight (g : G.graph W.t) w u v : G.inv g -> In u (G.vertices_of g) -> In v (G.vertices_of g) ->
    G.weight_of (G.add_weight w u v g) u v = Some w.
  Proof. intros Hg Hu Hv. exact (@weight_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws g w u v Hg Hu Hv). Qed.

  Lemma wt_add_weight_other (g : G.graph W.t) w u v x y : G.inv g ->
    ~ (x = u /\ y = v /\ In u (G.vertices_of g) /\ In v (G.vertices_of g)) ->
    G.weight_of (G.add_weight w u v g) x y = G.weight_of g x y.
  Proof. intros Hg H. exact (@weight_gc_weight_other _ _ _ _ _ _ _ _ G.weighted_cons_laws g w u v x y Hg H). Qed.

  Lemma vs_add_weight (g : G.graph W.t) w u v x : G.inv g ->
    In x (G.vertices_of (G.add_weight w u v g)) <-> In x (G.vertices_of g).
  Proof. intro Hg. exact (@vertex_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws g w u v x Hg). Qed.

  (** The same state, for a graph with the same weights. *)
  Lemma ok_same_weights n g' : ok n -> G.inv g' -> (forall x y, G.weight_of g' x y = G.weight_of (graph n) x y) ->
    ok (Paths g' (state n)).
  Proof.
    intros [Hg Hs] Hg' Heq. split; [exact Hg' |]. cbn. destruct (state n) as [tb | c].
    - intro s. destruct (Hs s) as [Hgd Hf]. exact (row_ext _ _ Heq s _ Hgd Hf).
    - destruct Hs as [(x & cy & cc & Hw & Hn) Hc]. split.
      + exists x, cy, cc. split; [exact (walk_ext _ _ Heq _ _ _ _ Hw) | exact Hn].
      + intro Hne. destruct (Hc Hne) as (y & c' & Hw' & Hn'). exists y, c'. split; [exact (walk_ext _ _ Heq _ _ _ _ Hw') | exact Hn'].
  Qed.

  (** **** The operations *)

  Lemma ok_empty : ok empty.
  Proof. apply ok_rebuild. exact (@wf_gc_empty _ _ _ _ _ G.cons_laws). Qed.

  Lemma ok_of_graph g : G.inv g -> ok (of_graph g).
  Proof. apply ok_rebuild. Qed.

  Lemma ok_add_vertex v n : ok n -> ok (add_vertex v n).
  Proof.
    intros Hn. pose proof (proj1 Hn) as Hg. apply (ok_same_weights n); [exact Hn | |].
    - exact (@wf_gc_vertex _ _ _ _ _ G.cons_laws _ v Hg).
    - intros x y. exact (wt_add_vertex _ v x y Hg).
  Qed.

  Lemma ok_add_edge u v n : ok n -> ok (add_edge u v n).
  Proof.
    intros Hn. pose proof (proj1 Hn) as Hg. apply (ok_same_weights n); [exact Hn | |].
    - exact (@wf_gc_edge _ _ _ _ _ G.cons_laws _ u v Hg).
    - intros x y. exact (wt_add_edge _ u v x y Hg).
  Qed.

  Lemma ok_remove_vertex v n : ok n -> ok (remove_vertex v n).
  Proof. intros [Hg _]. apply ok_rebuild. exact (@wf_gr_vertex _ _ _ _ _ G.remove_laws _ v Hg). Qed.

  Lemma ok_remove_edge u v n : ok n -> ok (remove_edge u v n).
  Proof. intros [Hg _]. apply ok_rebuild. exact (@wf_gr_edge _ _ _ _ _ G.remove_edge_laws _ u v Hg). Qed.

  (** An edge [u -> v] of weight [w], new or lighter than it was, between
      two vertices: [insert] keeps the invariant. *)
  Lemma ok_grow w u v n : ok n -> In u (G.vertices_of (graph n)) -> In v (G.vertices_of (graph n)) ->
    (forall w0, G.weight_of (graph n) u v = Some w0 -> W.leb w w0 = true) ->
    ok (Paths (G.add_weight w u v (graph n))
              (match state n with
               | inl tb => insert (G.vertices_of (G.add_weight w u v (graph n))) u v w tb
               | inr c  => inr c
               end)).
  Proof.
    intros [Hg Hs] Hu Hv Hless. set (g := graph n) in *. set (g' := G.add_weight w u v g).
    assert (Hg' : G.inv g') by exact (@wf_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v Hg).
    assert (Huv : G.weight_of g' u v = Some w) by exact (wt_add_weight g w u v Hg Hu Hv).
    assert (Hother : forall x y, ~ (x = u /\ y = v) -> G.weight_of g' x y = G.weight_of g x y).
    { intros x y H. apply wt_add_weight_other; [exact Hg |]. intros (Ex & Ey & _). exact (H (conj Ex Ey)). }
    (* a walk is still one, and costs no more *)
    assert (Hwalk : forall s t q c, walk (G.weight_of g) s t q c ->
                      exists c', walk (G.weight_of g') s t q c' /\ W.leb c' c = true)
      by exact (walk_le _ _ u v w Huv Hother Hless).
    split; [exact Hg' |]. cbn [state]. destruct (state n) as [tb | c].
    - unfold insert. cbv zeta.
      assert (Hrows : (forall dvu p, M.find_opt u (FL.row tb v) = Some (dvu, p) -> W.leb W.zero (W.add (fst dvu) w) = true) ->
                      rows_ok g' (rows_through (G.vertices_of g') u v w tb)).
      { intros Hnn s. rewrite row_through. destruct (in_dec FL.eq_dec s (G.vertices_of g')) as [Hin | Hout].
        - destruct (Hs v) as [Hgv Hfv]. destruct (Hs s) as [Hgs Hfs].
          exact (through_edge_ok _ _ u v w _ s _ Huv Hother Hless Hgv Hfv Hnn Hgs Hfs).
        - assert (Hnone : M.find_opt u (FL.row tb s) = None).
          { apply (row_outside g Hg tb s u Hs); [| exact Hu]. intro F. apply Hout. apply vs_add_weight; [exact Hg | exact F]. }
          destruct (Hs s) as [Hgs Hfs]. destruct (Hs v) as [Hgv Hfv].
          pose proof (through_edge_ok _ _ u v w _ s _ Huv Hother Hless Hgv Hfv Hnn Hgs Hfs) as H.
          unfold through_edge in H. rewrite Hnone in H. exact H. }
      destruct (M.find_opt u (FL.row tb v)) as [[dvu pvu] |] eqn:Eu.
      + destruct (W.leb W.zero (W.add (fst dvu) w)) eqn:En.
        * apply Hrows. intros dvu' p' E'. injection E' as Ed Ep. subst dvu'. exact En.
        * (* the edge closes a walk of negative cost *)
          destruct (Hs v) as [Hgv Hfv]. destruct Hgv as (_ & Hwv & _).
          destruct (Hwv u dvu pvu Eu) as (q & Hq & _).
          destruct (Hwalk _ _ _ _ Hq) as (c' & Hq' & Hc').
          pose proof (walk_snoc _ v u v q c' w Hq' Huv) as Hcyc.
          assert (Hneg : W.leb W.zero (W.add c' w) = false)
            by (apply (neg_lower (W.add (fst dvu) w)); [exact En | apply W.add_leb_mono, Hc']).
          split; [exists v, (q ++ [v]), (W.add c' w); split; [exact Hcyc | exact Hneg] |].
          intro Hne. destruct (FL.path v (FL.row tb v) u) as [[q2 c2] |] eqn:Ep; [| contradiction].
          destruct (Hs v) as [Hgv2 Hfv2].
          pose proof (FL.ok_path _ v _ Hgv2 Hfv2 u q2 c2 Ep) as ((Hh & Hl & Hc) & _).
          unfold FL.path in Ep. rewrite Eu in Ep. destruct (FL.back v (FL.row tb v) (snd dvu) u []); [| discriminate].
          injection Ep as Eq Ec. subst c2.
          destruct (Hwalk _ _ _ _ (conj Hh (conj Hl Hc))) as (c3 & Hq3 & Hc3).
          exists v, (W.add c3 w). split; [exact (walk_snoc _ v u v q2 c3 w Hq3 Huv) |].
          apply (neg_lower (W.add (fst dvu) w)); [exact En | apply W.add_leb_mono, Hc3].
      + apply Hrows. intros dvu' p' E'. discriminate.
    - destruct Hs as [(x & cy & cc & Hw & Hn) Hc]. split.
      + destruct (Hwalk _ _ _ _ Hw) as (c' & Hw' & Hle). exists x, cy, c'. split; [exact Hw' | exact (neg_lower _ _ Hn Hle)].
      + intro Hne. destruct (Hc Hne) as (y & c1 & Hw1 & Hn1). destruct (Hwalk _ _ _ _ Hw1) as (c' & Hw' & Hle).
        exists y, c'. split; [exact Hw' | exact (neg_lower _ _ Hn1 Hle)].
  Qed.

  Lemma ok_add_weight w u v n : ok n -> ok (add_weight w u v n).
  Proof.
    intros Hn. pose proof (proj1 Hn) as Hg. unfold add_weight. cbv zeta.
    destruct (G.has_vertex (graph n) u && G.has_vertex (graph n) v) eqn:Ehv.
    - apply andb_true_iff in Ehv as [Hu Hv]. apply G.has_vertex_spec in Hu, Hv.
      destruct (G.weight_of (graph n) u v) as [w0 |] eqn:E0.
      + destruct (W.leb w w0) eqn:Hle.
        * apply ok_grow; [exact Hn | exact Hu | exact Hv |]. intros w1 E1. rewrite E0 in E1. injection E1 as Ew. subst w1. exact Hle.
        * apply ok_rebuild. exact (@wf_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v Hg).
      + apply ok_grow; [exact Hn | exact Hu | exact Hv |]. intros w1 E1. rewrite E0 in E1. discriminate.
    - apply (ok_same_weights n); [exact Hn | exact (@wf_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v Hg) |].
      intros x y. apply wt_add_weight_other; [exact Hg |]. intros (_ & _ & Hu & Hv).
      apply G.has_vertex_spec in Hu, Hv. rewrite Hu, Hv in Ehv. discriminate.
  Qed.

  (** **** What the queries give *)

  Section Queries.
    Variable n : t.
    Hypothesis Hn : ok n.
    #[local] Notation wt := (G.weight_of (graph n)).

    (** A walk that [path] gives is a shortest one. *)
    Theorem path_spec s t q c : path n s t = Some (q, c) -> shortest wt s t q c.
    Proof.
      unfold path. destruct Hn as [_ Hs]. destruct (state n) as [tb | cy]; [| discriminate].
      destruct (Hs s) as [Hgd Hf]. exact (FL.ok_path wt s _ Hgd Hf t q c).
    Qed.

    (** [path] gives a walk exactly when some walk reaches [t], unless some
        closed walk costs less than [zero]. *)
    Theorem path_reach s t : negative_cycle n = None ->
      (exists q c, path n s t = Some (q, c)) <-> exists q c, walk wt s t q c.
    Proof.
      unfold path, negative_cycle. destruct Hn as [_ Hs]. destruct (state n) as [tb | cy]; [intros _ | discriminate].
      destruct (Hs s) as [Hgd Hf]. split.
      - intros (q & c & Hp). exists q, c. exact (proj1 (FL.ok_path wt s _ Hgd Hf t q c Hp)).
      - exact (FL.ok_path_some wt s _ Hgd Hf t).
    Qed.

    Theorem distance_spec s t : distance n s t = option_map snd (path n s t).
    Proof.
      unfold distance, path. destruct Hn as [_ Hs]. destruct (state n) as [tb | cy]; [| reflexivity].
      destruct (Hs s) as [Hgd Hf]. exact (FL.ok_distance wt s _ Hgd Hf t).
    Qed.

    (** It finds a closed walk of negative cost exactly when there is one;
        and what it gives, if not empty, is one. *)
    Theorem negative_spec : neg_walk wt <-> exists c, negative_cycle n = Some c.
    Proof.
      unfold negative_cycle. destruct Hn as [_ Hs]. destruct (state n) as [tb | cy].
      - split; [| intros (c & E); discriminate]. intros (x & cy & c & Hw & Hneg). exfalso.
        destruct (Hs x) as [Hgd Hf]. apply (FL.ok_no_neg wt x _ Hgd Hf).
        exists x, [x], W.zero, cy, c. split; [apply walk_one |]. split; [exact Hw | exact Hneg].
      - split; [intros _; exists cy; reflexivity | intros _; exact (proj1 Hs)].
    Qed.

    Theorem cycle_spec c : negative_cycle n = Some c -> c <> [] ->
      exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false.
    Proof.
      unfold negative_cycle. destruct Hn as [_ Hs]. destruct (state n) as [tb | cy]; [discriminate |].
      intro E. injection E as Ec. subst c. exact (proj2 Hs).
    Qed.

    (** **** Online and offline *)

    (** Against Floyd-Warshall on the same graph (All.v): it fails exactly
        when that fails, and otherwise gives the same distances between
        every two vertices. *)
    Theorem online_offline :
      ((exists c, negative_cycle n = Some c) <-> exists c, AL.floyd_warshall (graph n) = inr c) /\
      forall tb s t, AL.floyd_warshall (graph n) = inl tb -> distance n s t = AL.distance tb s t.
    Proof.
      pose proof (proj1 Hn) as Hg. split.
      - rewrite <- negative_spec. exact (AL.fw_neg_iff (graph n) Hg).
      - intros tb s t E. pose proof (AL.fw_rows (graph n) Hg tb E s) as [Hg2 Hf2].
        unfold distance. destruct Hn as [_ Hs]. destruct (state n) as [tb' | cy] eqn:Es.
        + destruct (Hs s) as [Hg1 Hf1]. exact (AL.ok_same (graph n) s _ _ t Hg1 Hf1 Hg2 Hf2).
        + exfalso. assert (Hneg : neg_walk wt) by exact (proj1 Hs).
          apply (AL.FL.fw_no_neg _ _ _ (AL.adj_spec (graph n) Hg) (AL.wt_vs (graph n) Hg) tb E Hneg).
    Qed.
  End Queries.
End OnlinePathsLaws.
