(** * Kruskal's algorithm: a minimum spanning forest

    Kruskal's algorithm looks at the edges of a graph from the lightest to the
    heaviest, and keeps each one that joins two trees of the forest it has so
    far: one that joins two vertices of the same tree would make a cycle. A
    union-find holds the trees, as the classes of their vertices, and a heap
    gives the edges lightest first.

    - [Kruskal] is the algorithm, extracted to OCaml. It is a functor over the
      weights ([LawfulWeightSig], model/Sigs.v), an equality on the vertices,
      a union-find of them (spec/UnionFind.v), the edges ordered by weight
      ([EdgeOrderSig], Edges.v) and a heap of them ([LawfulPQueueOf],
      spec/FibHeap.v), and the view of a graph with its weights
      ([WeightedViewSig], View.v). So the union-find and the heap can be any
      that keep their laws.
      [kruskal_edges vs es] runs it on a list of edges [es] between the
      vertices [vs]: [kruskal g] on those of a graph [g], and the online
      forest (OnlineSpanning.v) on its forest and a new edge.
    - [KruskalLaws] proves it, for every graph [g] that keeps the laws of its
      view ([kruskal_msf]): [kruskal g] is a minimum spanning forest of the
      weighted edges of [g] ([msf], Forest.v). That is:
      - [kruskal_sub]: its edges are edges of [g];
      - [kruskal_forest]: it has no cycle;
      - [kruskal_conn]: it joins the vertices that the edges of [g] join;
      - [kruskal_min]: no other such forest costs less.
      [kruskal_edges_msf] is the same for [kruskal_edges vs es], for any
      edges [es] whose ends are in [vs].
      With [conn_wedges] (Edges.v), if every edge of [g] has a weight, the
      vertices it joins are those that [g] joins.

    It needs no more of [g]: a directed graph is taken as undirected, each
    edge [u -> v] as an edge between [u] and [v]. A graph that is not
    connected gets a tree for each of its parts, and a vertex with no edges
    is a tree of its own, with no edge in the result. An edge with no weight
    is left out.

    How it is proved: Kruskal's algorithm only adds an edge as the cut
    property allows ([cut_property], Forest.v), for the cut around the tree
    of one of its ends. Each edge that it passes over joins two vertices that
    the forest joins already, so at the end the forest joins all that the
    edges do. *)

From Stdlib Require Import List Bool Permutation.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.spec  Require FibHeap UnionFind.
From Fungi.model Require Import Sigs View UnionFind FibHeap.
From Fungi.algo.span Require Export Forest Edges.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The algorithm *)

(** Kruskal's algorithm over the graphs of [G], with weights [W], vertices
    [V], the union-find [U] and a heap [H] of the edges ordered by [E]. For
    example, as ListImpl.v does:
<<
    Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
    Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
    Module NatKruskal  := Kruskal.KruskalLaws NatWeight NatEq NatUnionFind
                            NatEdge NatEdgeHeap NatView.
>>
    [KruskalLaws] takes the same arguments, with their laws, and has the
    proofs too; [Kruskal] has the code only. *)
Module Kruskal (W : LawfulWeightSig) (V : EqSig) (U : spec.UnionFind.UnionFindOf V)
    (E : EdgeOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf E)
    (G : WeightedViewSig with Definition elt := V.t).
  Include Edges W V G.

  (** [singletons vs]: a union-find with each of [vs] in a class of its own:
      the forest with no edges. *)
  Definition singletons (vs : list V.t) : U.t := fold_left (fun u v => U.add v u) vs U.empty.

  (** [choose n h u acc]: go on with the edges of [h], lightest first. [u]
      has the trees of the forest so far, whose edges are [acc], the last one
      first. An edge between two trees is added, and joins them; one inside a
      tree is passed over. [n] is the number of edges in [h]. *)
  Fixpoint choose (n : nat) (h : H.t) (u : U.t) (acc : list edge) : list edge :=
    match n with
    | O => acc
    | S n =>
      match H.delete_min h with
      | None => acc
      | Some (e, h) =>
        if U.same (fst (fst e)) (snd (fst e)) u then choose n h u acc
        else choose n h (U.union (fst (fst e)) (snd (fst e)) u) (e :: acc)
      end
    end.

  (** [kruskal_edges vs es]: a minimum spanning forest of the edges [es],
      whose ends are among the vertices [vs], in the order in which they were
      chosen, the lightest first. [kruskal] runs it on the edges of a graph;
      the online forest (OnlineSpanning.v) on those of its forest and the
      new ones. *)
  Definition kruskal_edges (vs : list V.t) (es : list edge) : list edge :=
    rev (choose (length es) (fold_left (fun h e => H.insert e h) es H.empty)
                (singletons vs) []).

  (** [kruskal g]: a minimum spanning forest of [g], as its edges [(u, v, w)],
      in the order in which they were chosen, the lightest first. Each is an
      edge [u -> v] of [g] of weight [w]. *)
  Definition kruskal (g : G.graph W.t) : list edge :=
    kruskal_edges (G.vertices_of g) (wedges_of g).
End Kruskal.

(** ** What is proved *)

Module KruskalLaws (W : LawfulWeightSig) (V : EqSig) (U : spec.UnionFind.LawfulUnionFindOf V)
    (E : EdgeOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf E)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include Kruskal W V U E H G.

  Module MF := MinForest W.
  Module VE := ViewEdges G.
  Module HF := spec.FibHeap.PQueueFacts E H.

  #[local] Instance vdec : DecEq V.t := dec_of_eqb V.equal V.equal_spec.

  (** [cost] is the sum of Forest.v. *)
  Lemma cost_spec es : cost es = MF.cost es.
  Proof. reflexivity. Qed.

  (** [singletons vs] holds each of [vs], alone. *)
  Lemma singletons_from vs u : U.inv u ->
    U.inv (fold_left (fun u v => U.add v u) vs u) /\
    forall a b, U.same a b (fold_left (fun u v => U.add v u) vs u) = true <->
                U.same a b u = true \/ (In a vs /\ a = b).
  Proof.
    revert u. induction vs as [| v vs IH]; intros u Hu; cbn.
    - split; [exact Hu |]. intros a b. tauto.
    - destruct (IH (U.add v u) (U.inv_add v u Hu)) as [Hi Hs]. split; [exact Hi |].
      intros a b. rewrite Hs, (U.same_add v u a b Hu). unfold part_add.
      split; [intros [[H | [-> ->]] | [Ha ->]]; auto |].
      intros [H | [[<- | Ha] ->]]; auto.
  Qed.

  (** Over any list of edges [E] whose ends are among the vertices [vs]. *)
  Section Edges.
    Variable vs : list V.t.
    Variable E : list edge.
    Hypothesis ends_vertex : forall e, In e E -> In (src e) vs /\ In (dst e) vs.

    (** The invariant of [choose]: [h] has edges of [E], [u] holds the trees
        of the forest [T], the edges of [E] that are not in [h] any more
        join vertices that [T] joins, and [T] is a forest that can be grown
        into a minimum one. *)
    Definition ok (h : H.t) (u : U.t) (T : list edge) : Prop :=
      H.inv h /\ U.inv u /\
      (forall a b, U.same a b u = true <-> In a vs /\ In b vs /\ conn T a b) /\
      incl (H.elements h) E /\
      (forall e, In e E -> conn T (src e) (dst e) \/ In e (H.elements h)) /\
      incl T E /\ forest T /\ MF.promising E T.

    Lemma ok_init : ok (fold_left (fun h e => H.insert e h) E H.empty) (singletons vs) [].
    Proof.
      destruct (HF.insert_all E H.empty H.inv_empty) as [Hi Hp].
      rewrite H.elements_empty, app_nil_r in Hp.
      destruct (singletons_from vs U.empty U.inv_empty) as [Hu Hs].
      split; [exact Hi |]. split; [exact Hu |]. split; [| split; [| split; [| split]]].
      - intros a b. rewrite (Hs a b), (U.same_empty a b), conn_nil. unfold part_empty.
        split; [intros [[] | [Ha ->]]; auto | intros (Ha & _ & ->); auto].
      - intros e He. apply (Permutation_in _ Hp He).
      - intros e He. right. apply (Permutation_in _ (Permutation_sym Hp) He).
      - intros e [].
      - split; [apply forest_nil | apply MF.promising_nil].
    Qed.

    (** Once every edge has been looked at, the forest is a minimum spanning
        one. *)
    Lemma ok_done h u T : ok h u T -> H.elements h = [] -> MF.msf E T.
    Proof.
      intros (_ & _ & _ & _ & Hc & Hi & Hf & Hp) He. apply MF.promising_msf; [| exact Hp].
      split; [exact Hi |]. split; [exact Hf |]. apply conn_sub.
      intros e Hin. destruct (Hc e Hin) as [H | H]; [exact H | rewrite He in H; contradiction].
    Qed.

    (** An edge inside a tree is passed over. *)
    Lemma ok_same h u T e h' : ok h u T -> H.delete_min h = Some (e, h') ->
      U.same (src e) (dst e) u = true -> ok h' u T.
    Proof.
      intros (Hh & Hu & Hs & Hhe & Hc & Hrest) Hd Hsame.
      destruct (HF.pop h e h' Hh Hd) as (_ & Hp & Hh').
      apply Hs in Hsame. destruct Hsame as (_ & _ & Hsame).
      split; [exact Hh' |]. split; [exact Hu |]. split; [exact Hs |].
      split; [| split; [| exact Hrest]].
      - intros f Hf. apply Hhe, (Permutation_in _ (Permutation_sym Hp)). right. exact Hf.
      - intros f Hf. destruct (Hc f Hf) as [H | H]; [left; exact H |].
        apply (Permutation_in _ Hp) in H. destruct H as [<- | H]; [left; exact Hsame | right; exact H].
    Qed.

    (** An edge between two trees is added, as the cut around the tree of one
        of its ends allows. *)
    Lemma ok_union h u T e h' : ok h u T -> H.delete_min h = Some (e, h') ->
      U.same (src e) (dst e) u = false -> ok h' (U.union (src e) (dst e) u) (e :: T).
    Proof.
      intros (Hh & Hu & Hs & Hhe & Hc & HiT & HfT & HpT) Hd Hsame.
      destruct (HF.pop h e h' Hh Hd) as ([_ Hmin] & Hp & Hh').
      assert (HeE : In e E) by (apply Hhe, (Permutation_in _ (Permutation_sym Hp)); left; reflexivity).
      destruct (ends_vertex e HeE) as [Ha Hb].
      assert (Hn : ~ conn T (src e) (dst e)).
      { intro H. assert (Hy : U.same (src e) (dst e) u = true) by (apply Hs; auto).
        rewrite Hy in Hsame. discriminate. }
      assert (Hsub : incl T (e :: T)) by (intros t Ht; right; exact Ht).
      split; [exact Hh' |]. split; [apply U.inv_union, Hu |].
      split; [| split; [| split; [| split; [| split]]]].
      - intros a b. rewrite (U.same_union _ _ u a b Hu), conn_cons. unfold part_union.
        rewrite !Hs. tauto.
      - intros f Hf. apply Hhe, (Permutation_in _ (Permutation_sym Hp)). right. exact Hf.
      - intros f Hf. destruct (Hc f Hf) as [H | H]; [left; exact (conn_incl _ _ Hsub _ _ H) |].
        apply (Permutation_in _ Hp) in H. destruct H as [<- | H]; [| right; exact H].
        left. apply conn_edge. left. reflexivity.
      - intros f [<- | Hf]; [exact HeE | exact (HiT _ Hf)].
      - exact (forest_cons _ _ HfT Hn).
      - (* the cut around the tree of [src e] *)
        set (c := fun x => if conn_dec T (src e) x then true else false).
        assert (Hc' : forall x y, conn T x y -> c x = c y).
        { intros x y Hxy. unfold c.
          destruct (conn_dec T (src e) x) as [H1 | H1], (conn_dec T (src e) y) as [H2 | H2];
            try reflexivity; exfalso.
          - exact (H2 (conn_trans _ _ _ _ H1 Hxy)).
          - exact (H1 (conn_trans _ _ _ _ H2 (conn_sym _ _ _ Hxy))). }
        assert (Hce : c (src e) <> c (dst e)).
        { unfold c. destruct (conn_dec T (src e) (src e)) as [_ | N]; [| exfalso; exact (N (conn_refl _ _))].
          destruct (conn_dec T (src e) (dst e)) as [H | _]; [contradiction | discriminate]. }
        apply (MF.cut_property c); [exact HpT | | exact HeE | exact Hce |].
        + intros t Ht. apply Hc', conn_edge, Ht.
        + intros f Hf Hcf. destruct (Hc f Hf) as [H | H]; [exfalso; exact (Hcf (Hc' _ _ H)) |].
          exact (Hmin f H).
    Qed.

    Lemma choose_msf n : forall h u T, ok h u T -> n = length (H.elements h) ->
      MF.msf E (choose n h u T).
    Proof.
      induction n as [| n IH]; intros h u T Hok Hn; cbn.
      - apply (ok_done h u T Hok). destruct (H.elements h); [reflexivity | discriminate].
      - destruct (H.delete_min h) as [[e h'] |] eqn:Hd.
        + assert (Hh : H.inv h) by apply Hok.
          destruct (HF.pop h e h' Hh Hd) as (_ & Hp & _).
          assert (Hn' : n = length (H.elements h')).
          { apply Permutation_length in Hp. cbn in Hp. congruence. }
          change (fst (fst e)) with (src e). change (snd (fst e)) with (dst e).
          destruct (U.same (src e) (dst e) u) eqn:Hs.
          * exact (IH h' u T (ok_same h u T e h' Hok Hd Hs) Hn').
          * exact (IH h' _ _ (ok_union h u T e h' Hok Hd Hs) Hn').
        + apply (ok_done h u T Hok). apply H.delete_min_none, Hd.
    Qed.

    (** [kruskal_edges vs E] is a minimum spanning forest of [E]. *)
    Theorem kruskal_edges_msf : MF.msf E (kruskal_edges vs E).
    Proof.
      unfold kruskal_edges. apply (MF.msf_perm _ (choose (length E)
        (fold_left (fun h e => H.insert e h) E H.empty) (singletons vs) [])).
      - apply Permutation_rev.
      - apply choose_msf; [exact ok_init |].
        destruct (HF.insert_all E H.empty H.inv_empty) as [_ Hp].
        rewrite H.elements_empty, app_nil_r in Hp. symmetry. apply Permutation_length, Hp.
    Qed.
  End Edges.

  Section Proofs.
    Variable g : G.graph W.t.
    Hypothesis Hg : G.inv g.

    #[local] Notation E  := (wedges_of g).

    (** [kruskal g] is a minimum spanning forest of the edges of [g]. *)
    Theorem kruskal_msf : MF.msf E (kruskal g).
    Proof. apply kruskal_edges_msf. intros e He. apply VE.wedges_vertex; assumption. Qed.

    (** Its edges are edges of [g]. *)
    Corollary kruskal_sub e : In e (kruskal g) -> In e E.
    Proof. apply (proj1 (proj1 kruskal_msf)). Qed.

    (** It has no cycle. *)
    Corollary kruskal_forest : forest (kruskal g).
    Proof. apply (proj1 (proj2 (proj1 kruskal_msf))). Qed.

    (** It joins the vertices that the edges of [g] join, and no others. *)
    Corollary kruskal_conn x y : conn (kruskal g) x y <-> conn E x y.
    Proof. apply spanning_conn, (proj1 kruskal_msf). Qed.

    (** No other spanning forest of the edges of [g] costs less. *)
    Corollary kruskal_min F : spanning E F -> W.leb (cost (kruskal g)) (cost F) = true.
    Proof. apply (proj2 kruskal_msf). Qed.
  End Proofs.
End KruskalLaws.
