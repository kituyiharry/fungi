(** * Prim's algorithm: a minimum spanning tree

    Prim's algorithm grows one tree from a start vertex. At each step it adds
    the lightest edge from the tree to a vertex not in it yet, until no edge
    leaves the tree. A heap holds the edges from the tree, and a set the
    vertices in it. An edge in the heap whose end has come into the tree
    since it went in is passed over when it comes out.

    - [Prim] is the algorithm, extracted to OCaml. It is a functor over the
      weights ([LawfulWeightSig], model/Sigs.v), an equality on the vertices,
      a set of them ([SetSig]), the edges ordered by weight ([EdgeOrderSig],
      Edges.v) and a heap of them ([LawfulPQueueOf], spec/FibHeap.v), and the
      view of a graph with its weights ([WeightedViewSig], View.v). So the set
      and the heap can be any that keep their laws.
    - [PrimLaws] proves it, for every undirected graph [g] that keeps the
      laws of its view, and every vertex [s] of [g] ([prim_msf]): [prim g s]
      is a minimum spanning forest of the edges of [g] that [s] can reach
      ([component], Forest.v): when every edge has a weight, those that
      leave a vertex [reachable] from [s] ([component_reachable]). It is a
      tree: it joins [s] to every vertex that
      the edges of [g] join it to, and to no other ([prim_conn]). If [g] is
      connected, it is a minimum spanning tree of [g]
      ([prim_msf_connected]). [prim_missing]: from a vertex that [g] does
      not have, it is empty.

    The graph must be undirected: [G.kind = TwoWay]. Prim's algorithm only
    follows the edges out of its tree, and on a directed graph, an edge into
    the tree may be lighter: then what it finds may not be minimum, nor join
    all that the edges do. Kruskal's algorithm (Kruskal.v) has no such
    limit.

    How it is proved: each edge that Prim's algorithm adds is the lightest
    across the cut around its tree, so the cut property ([cut_property],
    Forest.v) allows it. In an undirected graph, every edge across the cut
    is there both ways, and the way out of the tree is in the heap. When no
    edge leaves the tree, the tree holds every vertex that [s] can reach.

    The number of steps is at most the number of vertices, as each adds one
    to the tree: [fuel] is their list, and is never used up. *)

From Stdlib Require Import List Bool Permutation Arith Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphPath GraphWeight.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs View FibHeap.
From Fungi.algo.span Require Export Forest Edges.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The algorithm *)

(** Prim's algorithm over the graphs of [G], with weights [W], vertices [V],
    a set [S] of them, and a heap [H] of the edges ordered by [E]. For
    example, as ListImpl.v does, over an undirected view:
<<
    Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
    Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
    Module NatPrim     := Prim.PrimLaws NatWeight NatEq NatSet
                            NatEdge NatEdgeHeap NatUndirectedView.
>>
    [PrimLaws] takes the same arguments, with their laws, and has the proofs
    too; [Prim] has the code only. *)
Module Prim (W : LawfulWeightSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (E : EdgeOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf E)
    (G : WeightedViewSig with Definition elt := V.t).
  Include Edges W V G.

  (** [push g v seen h n]: [h], with each edge of [g] from [v] to a vertex
      that is not in [seen], and has a weight. [n] is the number of edges in
      [h], and the second result is the number in the new heap. *)
  Definition push (g : G.graph W.t) (v : V.t) (seen : S.t) (h : H.t) (n : nat) : H.t * nat :=
    fold_left (fun hn x =>
                 if S.mem x seen then hn
                 else match G.weight_of g v x with
                      | Some w => (H.insert (v, x, w) (fst hn), Datatypes.S (snd hn))
                      | None   => hn
                      end) (G.succs_of g v) (h, n).

  (** [next n h seen]: the lightest edge of [h] to a vertex not in [seen], if
      there is one, and what is left of [h]. The lighter ones, to vertices in
      [seen], are dropped. [n] is the number of edges in [h], and the last
      result is the number left. *)
  Fixpoint next (n : nat) (h : H.t) (seen : S.t) : option (edge * H.t * nat) :=
    match n with
    | O => None
    | Datatypes.S n =>
      match H.delete_min h with
      | None => None
      | Some (e, h) => if S.mem (snd (fst e)) seen then next n h seen else Some (e, h, n)
      end
    end.

  (** [grow g fuel h n seen acc]: go on growing the tree whose vertices are
      [seen], and whose edges are [acc], the last one first. [h] has the
      edges from the tree, [n] of them. [fuel] is a list at least as long as
      the number of vertices still to be added: its elements are not used,
      only its length, to show that it ends. *)
  Fixpoint grow (g : G.graph W.t) (fuel : list V.t) (h : H.t) (n : nat) (seen : S.t)
      (acc : list edge) : list edge :=
    match fuel with
    | [] => acc
    | _ :: fuel =>
      match next n h seen with
      | None => acc
      | Some (e, h, n) =>
        let v    := snd (fst e) in
        let seen := S.add v seen in
        let hn   := push g v seen h n in
        grow g fuel (fst hn) (snd hn) seen (e :: acc)
      end
    end.

  (** [prim g s]: a minimum spanning tree of the part of [g] around [s], as
      its edges [(u, v, w)], in the order in which they were added. Each is an
      edge [u -> v] of [g] of weight [w], [u] being in the tree before it, and
      [v] the vertex it adds. Empty if [s] is not a vertex of [g]. [g] must be
      undirected. *)
  Definition prim (g : G.graph W.t) (s : V.t) : list edge :=
    if existsb (V.equal s) (G.vertices_of g) then
      let seen := S.add s S.empty in
      let hn   := push g s seen H.empty 0 in
      rev (grow g (G.vertices_of g) (fst hn) (snd hn) seen [])
    else [].
End Prim.

(** ** What is proved *)

Module PrimLaws (W : LawfulWeightSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (E : EdgeOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf E)
    (G : LawfulWeightedViewSig with Definition elt := V.t).
  Include Prim W V S E H G.

  Module MF := MinForest W.
  Module VE := ViewEdges G.
  Import VE.I.
  Module HF := spec.FibHeap.PQueueFacts E H.

  #[local] Instance vdec : DecEq V.t := dec_of_eqb V.equal V.equal_spec.

  (** [cost] is the sum of Forest.v. *)
  Lemma cost_spec es : cost es = MF.cost es.
  Proof. reflexivity. Qed.

  Section Proofs.
    Variable g : G.graph W.t.
    Hypothesis Hg : G.inv g.

    #[local] Notation E  := (wedges_of g).
    #[local] Notation vs := (G.vertices_of g).

    (** [push] adds the edges from [v] to the vertices not in [seen]. *)
    Lemma push_spec v seen h n : H.inv h -> n = length (H.elements h) ->
      H.inv (fst (push g v seen h n)) /\
      snd (push g v seen h n) = length (H.elements (fst (push g v seen h n))) /\
      forall f, In f (H.elements (fst (push g v seen h n))) <->
        In f (H.elements h) \/
        (src f = v /\ In (dst f) (G.succs_of g v) /\ S.mem (dst f) seen = false /\
         G.weight_of g v (dst f) = Some (wt f)).
    Proof.
      unfold push. generalize (G.succs_of g v) as xs.
      intro xs. revert h n. induction xs as [| x xs IH]; intros h n Hh Hn; cbn.
      - split; [exact Hh |]. split; [exact Hn |]. intro f. intuition.
      - destruct (S.mem x seen) eqn:Hx; [| destruct (G.weight_of g v x) as [w|] eqn:Hw].
        + destruct (IH h n Hh Hn) as (Hi & Hl & Hm). split; [exact Hi |]. split; [exact Hl |].
          intro f. rewrite Hm. split; [intros [H | (H1 & H2 & H3 & H4)]; auto 6 |].
          intros [H | (H1 & [H2 | H2] & H3 & H4)]; [auto | | auto 6].
          rewrite <- H2, Hx in H3. discriminate.
        + cbn. assert (Hh' : H.inv (H.insert (v, x, w) h)) by apply H.inv_insert, Hh.
          assert (Hp : Permutation (H.elements (H.insert (v, x, w) h)) ((v, x, w) :: H.elements h))
            by apply H.elements_insert.
          destruct (IH (H.insert (v, x, w) h) (Datatypes.S n) Hh') as (Hi & Hl & Hm).
          { rewrite (Permutation_length Hp). cbn. congruence. }
          split; [exact Hi |]. split; [exact Hl |].
          intro f. rewrite Hm. split.
          * intros [H | H]; [| right; destruct H as (H1 & H2 & H3 & H4); auto 6].
            apply (Permutation_in _ Hp) in H. destruct H as [<- | H]; [| left; exact H].
            right. cbn. auto 6.
          * intros [H | (H1 & [H2 | H2] & H3 & H4)].
            -- left. apply (Permutation_in _ (Permutation_sym Hp)). right. exact H.
            -- left. apply (Permutation_in _ (Permutation_sym Hp)). left.
               destruct f as [[a b] w']. cbn in H1, H2, H4. subst a b.
               rewrite Hw in H4. injection H4 as ->. reflexivity.
            -- right. auto 6.
        + destruct (IH h n Hh Hn) as (Hi & Hl & Hm). split; [exact Hi |]. split; [exact Hl |].
          intro f. rewrite Hm. split; [intros [H | (H1 & H2 & H3 & H4)]; auto 6 |].
          intros [H | (H1 & [H2 | H2] & H3 & H4)]; [auto | | auto 6].
          rewrite <- H2, Hw in H4. discriminate.
    Qed.

    (** [next] gives the lightest edge to a vertex not in [seen]. *)
    Lemma next_some n h seen e h' n' : H.inv h -> n = length (H.elements h) ->
      next n h seen = Some (e, h', n') ->
      H.inv h' /\ n' = length (H.elements h') /\ S.mem (dst e) seen = false /\
      In e (H.elements h) /\ incl (H.elements h') (H.elements h) /\
      (forall f, In f (H.elements h) -> S.mem (dst f) seen = false ->
                 (f = e \/ In f (H.elements h')) /\ W.leb (wt e) (wt f) = true).
    Proof.
      revert h. induction n as [| n IH]; intros h Hh Hn Hx; cbn in Hx; [discriminate |].
      destruct (H.delete_min h) as [[m h1] |] eqn:Hd; [| discriminate].
      destruct (HF.pop h m h1 Hh Hd) as ([_ Hmin] & Hp & Hh1).
      assert (Hn1 : n = length (H.elements h1)) by (apply Permutation_length in Hp; cbn in Hp; congruence).
      destruct (S.mem (snd (fst m)) seen) eqn:Hm.
      - destruct (IH h1 Hh1 Hn1 Hx) as (Hi & Hl & He & Hin & Hinc & Hf).
        split; [exact Hi |]. split; [exact Hl |]. split; [exact He |].
        assert (Hsub : incl (H.elements h1) (H.elements h))
          by (intros f Hf'; apply (Permutation_in _ (Permutation_sym Hp)); right; exact Hf').
        split; [exact (Hsub _ Hin) |]. split; [intros f Hf'; exact (Hsub _ (Hinc _ Hf')) |].
        intros f Hf' Hfs. apply (Permutation_in _ Hp) in Hf'. destruct Hf' as [<- | Hf'].
        + unfold dst in Hfs. rewrite Hm in Hfs. discriminate.
        + exact (Hf f Hf' Hfs).
      - injection Hx as <- <- <-. split; [exact Hh1 |]. split; [exact Hn1 |]. split; [exact Hm |].
        split; [apply (Permutation_in _ (Permutation_sym Hp)); left; reflexivity |].
        split; [intros f Hf'; apply (Permutation_in _ (Permutation_sym Hp)); right; exact Hf' |].
        intros f Hf' _. split; [| exact (Hmin f Hf')].
        apply (Permutation_in _ Hp) in Hf'. destruct Hf' as [<- | Hf']; [left | right]; auto.
    Qed.

    (** If [next] finds none, every edge of [h] goes to a vertex in [seen]. *)
    Lemma next_none n h seen : H.inv h -> n = length (H.elements h) -> next n h seen = None ->
      forall f, In f (H.elements h) -> S.mem (dst f) seen = true.
    Proof.
      revert h. induction n as [| n IH]; intros h Hh Hn Hx f Hf; cbn in Hx.
      - destruct (H.elements h); [contradiction | discriminate].
      - destruct (H.delete_min h) as [[m h1] |] eqn:Hd.
        + destruct (HF.pop h m h1 Hh Hd) as (_ & Hp & Hh1).
          assert (Hn1 : n = length (H.elements h1)) by (apply Permutation_length in Hp; cbn in Hp; congruence).
          destruct (S.mem (snd (fst m)) seen) eqn:Hm; [| discriminate].
          apply (Permutation_in _ Hp) in Hf. destruct Hf as [<- | Hf]; [exact Hm |].
          exact (IH h1 Hh1 Hn1 Hx f Hf).
        + apply H.delete_min_none in Hd. rewrite Hd in Hf. contradiction.
    Qed.

    Variable s : V.t.
    Hypothesis Hs : In s vs.
    Hypothesis Hk : G.kind = TwoWay.

    #[local] Notation C := (component E s).

    (** The invariant of [grow]. [h] has edges of [g] from the tree, and every
        edge from the tree to a vertex not in it. The vertices of the tree
        are [seen]: [s] and the vertex that each edge of [T] added, which are
        as many as there are steps already taken. [T] is a forest of edges
        around [s], that can be grown into a minimum one. *)
    Definition ok (fuel : list V.t) (h : H.t) (n : nat) (seen : S.t) (T : list edge) : Prop :=
      H.inv h /\ n = length (H.elements h) /\
      (forall f, In f (H.elements h) -> In f E /\ S.mem (src f) seen = true) /\
      (forall f, In f E -> S.mem (src f) seen = true -> S.mem (dst f) seen = false ->
                 In f (H.elements h)) /\
      (forall x, S.mem x seen = true <-> In x (s :: map dst T)) /\
      NoDup (s :: map dst T) /\ length fuel + length T = length vs /\
      (forall x, S.mem x seen = true -> conn T s x) /\
      (forall t, In t T -> S.mem (src t) seen = true /\ S.mem (dst t) seen = true) /\
      incl T C /\ forest T /\ MF.promising C T.

    Lemma mem_add_iff x y st : S.mem x (S.add y st) = true <-> x = y \/ S.mem x st = true.
    Proof. apply S.mem_add. Qed.

    Lemma ok_init : ok vs (fst (push g s (S.add s S.empty) H.empty 0))
                          (snd (push g s (S.add s S.empty) H.empty 0)) (S.add s S.empty) [].
    Proof.
      assert (Hm : forall x, S.mem x (S.add s S.empty) = true <-> x = s).
      { intro x. rewrite mem_add_iff, S.mem_empty. intuition discriminate. }
      destruct (push_spec s (S.add s S.empty) H.empty 0 H.inv_empty) as (Hi & Hl & Hin).
      { rewrite H.elements_empty. reflexivity. }
      split; [exact Hi |]. split; [exact Hl |]. split; [| split; [| split; [| split; [| split; [| split]]]]].
      - intros f Hf. apply Hin in Hf. rewrite H.elements_empty in Hf.
        destruct Hf as [[] | (H1 & H2 & H3 & H4)].
        split; [| apply Hm, H1].
        destruct f as [[a b] w]. cbn in *. subst. apply in_wedges_from. auto.
      - intros f Hf Hsf Hdf. apply Hin. right. apply Hm in Hsf.
        destruct f as [[a b] w]. apply in_wedges_from in Hf. cbn in *. subst.
        destruct Hf as (_ & H2 & H3). auto.
      - intro x. rewrite Hm. cbn. intuition.
      - constructor; [intros [] | constructor].
      - apply Nat.add_0_r.
      - intros x Hx. apply Hm in Hx. subst. apply conn_refl.
      - split; [intros t [] |]. split; [intros t [] |].
        split; [apply forest_nil | apply MF.promising_nil].
    Qed.

    (* an edge of [E] with an end in [seen] and the other not crosses the cut *)
    Lemma cut_crosses seen (f : edge) : S.mem (src f) seen <> S.mem (dst f) seen ->
      (S.mem (src f) seen = true /\ S.mem (dst f) seen = false) \/
      (S.mem (src f) seen = false /\ S.mem (dst f) seen = true).
    Proof. destruct (S.mem (src f) seen), (S.mem (dst f) seen); auto; contradiction. Qed.

    (** When no edge leaves the tree, it is a minimum spanning forest of the
        edges around [s]. *)
    Lemma ok_done fuel h n seen T : ok fuel h n seen T ->
      (forall f, In f (H.elements h) -> S.mem (dst f) seen = true) -> MF.msf C T.
    Proof.
      intros (Hh & _ & _ & Hall & Hseen & _ & _ & HsT & _ & HiT & HfT & HpT) Hnone.
      (* no edge of [E] crosses the cut around [seen] *)
      assert (Hcl : forall f, In f E -> S.mem (src f) seen = S.mem (dst f) seen).
      { intros f Hf. destruct (S.mem (src f) seen) eqn:Ha, (S.mem (dst f) seen) eqn:Hb;
          try reflexivity; exfalso.
        - pose proof (Hnone f (Hall f Hf Ha Hb)) as Hc. congruence.
        - destruct f as [[a b] w]. cbn in Ha, Hb.
          assert (Hf' : In (b, a, w) E) by exact (VE.wedges_sym g a b w Hk Hg Hf).
          pose proof (Hnone _ (Hall _ Hf' Hb Ha)) as Hc. cbn in Hc. congruence. }
      assert (Hss : S.mem s seen = true) by (apply Hseen; left; reflexivity).
      (* so the tree has every vertex that [s] can reach *)
      assert (Hin : forall x, conn E s x -> conn T s x).
      { intros x Hx. apply HsT. pose proof (conn_cut (fun y => S.mem y seen) E Hcl s x Hx) as Hc.
        cbn beta in Hc. congruence. }
      apply MF.promising_msf; [| exact HpT].
      split; [exact HiT |]. split; [exact HfT |].
      apply conn_sub. intros f Hf. apply in_component in Hf. destruct Hf as [HfE Hsf].
      apply (conn_trans _ _ s); [apply conn_sym, Hin, Hsf |].
      apply Hin. apply (conn_trans _ _ (src f)); [exact Hsf | apply conn_edge, HfE].
    Qed.

    (** A step adds the lightest edge across the cut around the tree, as the
        cut property allows. *)
    Lemma ok_step x fuel h n seen T e h' n' :
      ok (x :: fuel) h n seen T -> next n h seen = Some (e, h', n') ->
      ok fuel (fst (push g (dst e) (S.add (dst e) seen) h' n'))
              (snd (push g (dst e) (S.add (dst e) seen) h' n')) (S.add (dst e) seen) (e :: T).
    Proof.
      intros (Hh & Hn & Hhe & Hall & Hseen & Hnd & Hlen & HsT & HeT & HiT & HfT & HpT) Hx.
      destruct (next_some n h seen e h' n' Hh Hn Hx) as (Hh' & Hn' & Hde & Hein & Hinc & Hlight).
      set (v := dst e) in *. set (seen' := S.add v seen).
      destruct (Hhe e Hein) as [HeE Hse].
      destruct (push_spec v seen' h' n' Hh' Hn') as (Hi & Hl & Hpush).
      assert (Hm' : forall y, S.mem y seen' = true <-> y = v \/ S.mem y seen = true)
        by (intro y; apply mem_add_iff).
      assert (Hsub : incl T (e :: T)) by (intros t Ht; right; exact Ht).
      assert (HTE : incl T E) by (intros t Ht; exact (proj1 (proj1 (in_component E s t) (HiT t Ht)))).
      assert (HsrcT : conn T s (src e)) by apply HsT, Hse.
      assert (HeC : In e C) by (apply in_component; split; [exact HeE | exact (conn_incl _ _ HTE _ _ HsrcT)]).
      assert (HTnc : forall t, In t T -> S.mem (src t) seen = S.mem (dst t) seen)
        by (intros t Ht; destruct (HeT t Ht) as [H1 H2]; congruence).
      split; [exact Hi |]. split; [exact Hl |].
      split; [| split; [| split; [| split; [| split; [| split; [| split; [| split; [| split]]]]]]]].
      - intros f Hf. apply Hpush in Hf. destruct Hf as [Hf | (H1 & H2 & H3 & H4)].
        + destruct (Hhe f (Hinc f Hf)) as [HfE Hsf]. split; [exact HfE | apply Hm'; right; exact Hsf].
        + split; [| apply Hm'; left; exact H1].
          destruct f as [[a b] w]. cbn in *. subst a. apply in_wedges_from.
          split; [exact (proj2 (VE.wedges_vertex g e Hg HeE)) | auto].
      - intros f Hf Hsf Hdf. apply Hpush. apply Hm' in Hsf.
        assert (Hdv : dst f <> v) by (intro E'; rewrite E' in Hdf; assert (S.mem v seen' = true) by (apply Hm'; left; reflexivity); congruence).
        assert (Hds : S.mem (dst f) seen = false)
          by (destruct (S.mem (dst f) seen) eqn:Hd; [| reflexivity];
              assert (S.mem (dst f) seen' = true) by (apply Hm'; right; exact Hd); congruence).
        destruct Hsf as [Hsv | Hsf].
        + right. destruct f as [[a b] w]. apply in_wedges_from in Hf. cbn in *. subst a.
          destruct Hf as (_ & H2 & H3). auto.
        + left. destruct (Hlight f (Hall f Hf Hsf Hds) Hds) as [[-> | Hf'] _];
            [exfalso; exact (Hdv eq_refl) | exact Hf'].
      - intro y. rewrite Hm', Hseen. cbn. split.
        + intros [-> | [H | H]]; [right; left; reflexivity | left; exact H | right; right; exact H].
        + intros [H | [H | H]]; [right; left; exact H | left; symmetry; exact H | right; right; exact H].
      - assert (Hvn : ~ In v (s :: map dst T)) by (intro H; apply Hseen in H; congruence).
        inversion Hnd as [| ? ? Hs' Hnd']; subst. cbn.
        constructor; [intros [Hsv | H]; [apply Hvn; left; symmetry; exact Hsv | exact (Hs' H)] |].
        constructor; [intro H; apply Hvn; right; exact H | exact Hnd'].
      - cbn [length] in Hlen |- *. lia.
      - intros y Hy. apply Hm' in Hy. destruct Hy as [-> | Hy]; [| exact (conn_incl _ _ Hsub _ _ (HsT y Hy))].
        apply (conn_trans _ _ (src e)); [exact (conn_incl _ _ Hsub _ _ HsrcT) | apply conn_edge; left; reflexivity].
      - intros t [<- | Ht]; [split; apply Hm'; [right; exact Hse | left; reflexivity] |].
        destruct (HeT t Ht) as [H1 H2]. split; apply Hm'; right; assumption.
      - intros t [<- | Ht]; [exact HeC | exact (HiT t Ht)].
      - apply forest_cons; [exact HfT |]. intro Hc.
        pose proof (conn_cut (fun y => S.mem y seen) T HTnc _ _ Hc) as Hc'. cbn beta in Hc'.
        rewrite Hse in Hc'. exact (diff_true_false (eq_trans Hc' Hde)).
      - apply (MF.cut_property (fun y => S.mem y seen)); [exact HpT | exact HTnc | exact HeC | |].
        + exact (fun E' => diff_true_false (eq_trans (eq_sym Hse) (eq_trans E' Hde))).
        + intros f Hf Hcf. cbn beta in Hcf. apply in_component in Hf. destruct Hf as [HfE _].
          destruct (cut_crosses seen f Hcf) as [[Ha Hb] | [Ha Hb]].
          * exact (proj2 (Hlight f (Hall f HfE Ha Hb) Hb)).
          * destruct f as [[a b] w]. cbn in Ha, Hb |- *.
            assert (Hf' : In (b, a, w) E) by exact (VE.wedges_sym g a b w Hk Hg HfE).
            exact (proj2 (Hlight _ (Hall _ Hf' Hb Ha) Ha)).
    Qed.

    Lemma grow_msf fuel : forall h n seen T, ok fuel h n seen T -> MF.msf C (grow g fuel h n seen T).
    Proof.
      induction fuel as [| x fuel IH]; intros h n seen T Hok; cbn.
      - (* the fuel is never used up: the tree would have more vertices than [g] *)
        exfalso. destruct Hok as (_ & _ & _ & _ & _ & Hnd & Hlen & _ & _ & HiT & _).
        assert (Hle : length (s :: map dst T) <= length vs).
        { apply NoDup_incl_length; [exact Hnd |]. intros y [<- | Hy]; [exact Hs |].
          apply in_map_iff in Hy. destruct Hy as [t [<- Ht]].
          exact (proj2 (VE.wedges_vertex g t Hg (proj1 (proj1 (in_component E s t) (HiT t Ht))))). }
        cbn [length] in Hle, Hlen. rewrite length_map, <- Hlen in Hle.
        exact (Nat.nle_succ_diag_l _ Hle).
      - destruct (next n h seen) as [[[e h'] n'] |] eqn:Hx.
        + apply IH. exact (ok_step x fuel h n seen T e h' n' Hok Hx).
        + apply (ok_done (x :: fuel) h n seen T Hok).
          exact (next_none n h seen (proj1 Hok) (proj1 (proj2 Hok)) Hx).
    Qed.

    (** [prim g s] is a minimum spanning forest of the edges of [g] around [s]:
        a minimum spanning tree of the part of [g] that [s] is in. *)
    Theorem prim_msf : MF.msf C (prim g s).
    Proof.
      unfold prim.
      assert (Hex : existsb (V.equal s) vs = true)
        by (apply existsb_exists; exists s; split; [exact Hs | apply V.equal_spec; reflexivity]).
      rewrite Hex. cbv zeta.
      eapply MF.msf_perm; [apply Permutation_rev |]. apply grow_msf, ok_init.
    Qed.

    (** Its edges are edges of [g], around [s]. *)
    Corollary prim_sub e : In e (prim g s) -> In e E /\ conn E s (src e).
    Proof. intro He. apply in_component, (proj1 (proj1 prim_msf)), He. Qed.

    (** In the spec's words, when every edge has a weight: the edges around
        [s] are those that leave a vertex [reachable] from [s]. *)
    Corollary component_reachable e : all_weighted g ->
      In e C <-> In e E /\ reachable g [s] (src e).
    Proof. intro Ha. rewrite in_component, (VE.conn_reachable g s (src e) Hk Hg Ha). reflexivity. Qed.

    (** It has no cycle. *)
    Corollary prim_forest : forest (prim g s).
    Proof. apply (proj1 (proj2 (proj1 prim_msf))). Qed.

    (** It joins [s] to every vertex that the edges of [g] join it to, and to
        no other. *)
    Corollary prim_conn x : conn (prim g s) s x <-> conn E s x.
    Proof. rewrite (spanning_conn _ _ (proj1 prim_msf)). apply component_conn. Qed.

    (** No other spanning forest of the edges around [s] costs less. *)
    Corollary prim_min F : spanning C F -> W.leb (cost (prim g s)) (cost F) = true.
    Proof. apply (proj2 prim_msf). Qed.

    (** If [s] is joined to every vertex, [prim g s] is a minimum spanning tree
        of [g]: of all its edges. *)
    Corollary prim_msf_connected : (forall x, In x vs -> conn E s x) -> MF.msf E (prim g s).
    Proof.
      intro Hall. rewrite <- (component_all E s); [exact prim_msf |].
      intros e He. apply Hall, (VE.wedges_vertex g e Hg He).
    Qed.
  End Proofs.

  (** From a vertex that [g] does not have, there is no tree. *)
  Theorem prim_missing g s : ~ In s (G.vertices_of g) -> prim g s = [].
  Proof.
    intro Hn. unfold prim. destruct (existsb (V.equal s) (G.vertices_of g)) eqn:Hex; [| reflexivity].
    apply existsb_exists in Hex. destruct Hex as [x [Hx Hsx]].
    apply V.equal_spec in Hsx. subst. contradiction.
  Qed.
End PrimLaws.
