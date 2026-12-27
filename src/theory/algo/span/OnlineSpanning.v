(** * Minimum spanning forests, kept up to date

    An undirected graph with weights, and a minimum spanning forest of it,
    as Kruskal's algorithm gives (Kruskal.v). When an edge [u - v] of weight
    [w] is added, or the weight of one goes down to [w], the new minimum
    spanning forest is one of the old forest and the new edge ([grow]).
    Each edge that the forest left out stays out, by the cycle property
    below. And the forest and the new edge need no sorting: if the forest
    does not join [u] and [v], the new edge joins their trees; else it
    takes the place of the heaviest edge on the path from [u] to [v], if
    that one is heavier ([insert]). The forest is kept as a [DynForestOf]
    (DynForest.v), which finds that edge: in [O(k log n)] for a tree of [k]
    vertices with [AdjForest], in [O(log n)] amortized with a link-cut tree
    ([LinkCut]).

    Adding a vertex, or an edge with no weight, changes no weighted edge, so
    the forest stays. So does removing an edge or a vertex that no edge of
    the forest touches. Removing one that the forest uses, or raising a
    weight, runs Kruskal's algorithm again on the whole graph ([rebuild]).

    - [Cycles] proves the cycle property, over any list of weighted edges,
      as Forest.v does the cut property ([msf_cross]): a minimum spanning
      forest has, across every cut that an edge [f] crosses, an edge no
      heavier than [f]. So [msf_union]: if [T] is a minimum spanning forest
      of [E], one of [D ++ T] is one of [D ++ E]. It needs weights whose
      sums can be cancelled ([CancelLaws], algo/path/Walks.v), as [Int] and
      [Z] can: with sums that saturate, it is false. And the converse,
      [cycle_optimal]: a spanning forest is a minimum one if every edge it
      left out is no lighter than each edge of the forest on the way
      between its ends. So the three cases of [insert] ([msf_link],
      [msf_keep], [msf_swap]) give a minimum spanning forest of the forest
      and the new edge.
    - [OnlineSpanning] is the code, extracted to OCaml. It is a functor over
      the weights, an equality on the vertices, an undirected graph
      ([UndirectedSig], model/UGraph.v), and Kruskal's algorithm itself, as
      [KruskalOf]: OCaml gives it [Spanning.Kruskal], the one that
      [Span.Make] runs, so [rebuild] is the offline algorithm; and a forest
      that changes, as [DynForestOf]: OCaml gives it [Spanning.LinkCut]
      (LinkCut.v), over [Parray]; [Spanning.AdjForest] fits too.
    - [OnlineSpanningLaws] proves it. [ok n] says what Kruskal's algorithm
      is proved to give ([kruskal_msf], Kruskal.v): the forest is a minimum
      spanning forest of the weighted edges of the graph; and that the
      [DynForestOf] holds it ([F.rep]). Every operation
      keeps it ([ok_add_weight], ...). So:
      - [forest_msf], [forest_conn]: the forest is a minimum spanning
        forest, and joins the vertices that the graph joins;
      - [online_offline]: it costs the same as the forest that Kruskal's
        algorithm, run offline on the same graph, gives. *)

From Stdlib Require Import List Bool Permutation Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.spec  Require FibHeap UnionFind.
From Fungi.model Require Import Sigs View UGraph UnionFind.
From Fungi.algo.span Require Import Forest Edges Kruskal DynForest.
From Fungi.algo.path Require Walks.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The cycle property *)

Module Cycles (Import W : Walks.LawfulPathWeightSig).
  Module MF := MinForest W.

  Section Cycle.
    Context {V : Type} `{dV : DecEq V}.

    #[local] Notation edge := (V * V * W.t)%type.

    #[local] Instance wdec : DecEq W.t := MF.weight_dec.
    #[local] Instance edge_dec : DecEq edge.
    Proof. intros x y. repeat decide equality; apply dec_eq. Defined.

    Lemma leb_refl x : leb x x = true.
    Proof. destruct (leb_total x x); assumption. Qed.

    (* taking an element out of a list, and putting it back *)
    Lemma in_rest {A} (l1 l2 : list A) d x : In x (l1 ++ d :: l2) -> x <> d -> In x (l1 ++ l2).
    Proof.
      intros H Hx. apply in_app_or in H. apply in_or_app.
      destruct H as [H | [<- | H]]; [left; exact H | contradiction | right; exact H].
    Qed.

    Lemma rest_in {A} (l1 l2 : list A) d x : In x (l1 ++ l2) -> In x (l1 ++ d :: l2).
    Proof.
      intro H. apply in_app_or in H. apply in_or_app.
      destruct H as [H | H]; [left; exact H | right; right; exact H].
    Qed.

    (** The side of a cut: whether [R] joins [a] to [x]. *)
    Definition side (R : list edge) (a x : V) : bool := if conn_dec R a x then true else false.

    Lemma side_conn R a x y : conn R x y -> side R a x = side R a y.
    Proof.
      intro Hxy. unfold side.
      destruct (conn_dec R a x) as [H1 | H1], (conn_dec R a y) as [H2 | H2]; try reflexivity; exfalso.
      - exact (H2 (conn_trans _ _ _ _ H1 Hxy)).
      - exact (H1 (conn_trans _ _ _ _ H2 (conn_sym _ _ _ Hxy))).
    Qed.

    Lemma side_apart R a b : ~ conn R a b -> side R a a <> side R a b.
    Proof.
      intro Hn. unfold side.
      destruct (conn_dec R a a) as [_ | N]; [| exfalso; exact (N (conn_refl _ _))].
      destruct (conn_dec R a b) as [H | _]; [contradiction | discriminate].
    Qed.

    (** The cycle property. [c] splits the vertices in two. A minimum
        spanning forest [T] of [E] has, across every cut that an edge [f] of
        [E] crosses, an edge no heavier than [f]: else the lightest of them
        could be swapped for [f]. *)
    Theorem msf_cross (c : V -> bool) E T f :
      MF.msf E T -> In f E -> c (src f) <> c (dst f) ->
      exists t, In t T /\ c (src t) <> c (dst t) /\ leb (wt t) (wt f) = true.
    Proof.
      intros [(HiT & HfT & HsT) Hmin] HfE Hcf.
      destruct (in_dec dec_eq f T) as [HfT' | HfT'].
      { exists f. split; [exact HfT' |]. split; [exact Hcf | apply leb_refl]. }
      (* the edges of [T] that cross the cut, and those that do not *)
      set (cross := fun x : edge => negb (Bool.eqb (c (src x)) (c (dst x)))).
      set (D := filter cross T). set (L := filter (fun x => negb (cross x)) T).
      assert (HL : forall x, In x L -> c (src x) = c (dst x)).
      { intros x Hx. unfold L, cross in Hx. apply filter_In in Hx.
        destruct Hx as [_ Hx]. rewrite negb_involutive in Hx. apply eqb_prop, Hx. }
      assert (HD : forall x, In x D -> In x T /\ c (src x) <> c (dst x)).
      { intros x Hx. unfold D, cross in Hx. apply filter_In in Hx. destruct Hx as [Hx Hy].
        split; [exact Hx |]. intro E'. rewrite E', eqb_reflx in Hy. discriminate. }
      assert (HDL : incl T (D ++ L)).
      { intros x Hx. apply in_or_app. unfold D, L.
        destruct (cross x) eqn:Hy; [left | right]; apply filter_In; rewrite ?Hy; auto. }
      assert (HDL' : incl (D ++ L) T).
      { intros x Hx. apply in_app_or in Hx. unfold D, L in Hx.
        destruct Hx as [Hx | Hx]; apply filter_In in Hx; apply Hx. }
      (* [T] joins the ends of [f], but its edges that do not cross do not *)
      assert (Hj : conn (D ++ L) (src f) (dst f)).
      { apply (conn_incl T _ HDL), HsT, conn_edge, HfE. }
      assert (Hnj : ~ conn L (src f) (dst f)) by (intro H'; exact (Hcf (conn_cut c L HL _ _ H'))).
      destruct (exchange D L _ _ Hj Hnj) as (d & M0 & HdD & HiM0 & HdM0 & Hway).
      destruct (HD d HdD) as [HdT Hcd].
      destruct (in_split d T HdT) as (T1 & T2 & ET).
      set (R := T1 ++ T2).
      assert (HnT : NoDup T) by apply HfT.
      assert (HRT : incl R T) by (intros x Hx; rewrite ET; apply rest_in, Hx).
      assert (HM0R : incl M0 R).
      { intros x Hx. assert (Hx' : In x T) by exact (HDL' _ (HiM0 _ Hx)).
        rewrite ET in Hx'. apply (in_rest T1 T2 d); [exact Hx' |]. intros ->. contradiction. }
      assert (Hbr : ~ conn R (src d) (dst d)) by exact (proj2 HfT T1 d T2 ET).
      assert (HnR : ~ conn R (src f) (dst f)).
      { intro H'. apply Hbr.
        destruct Hway as [[H1 H2] | [H1 H2]]; apply (conn_incl _ _ HM0R) in H1, H2.
        - apply (conn_trans _ _ (src f)); [apply conn_sym, H1 |].
          apply (conn_trans _ _ (dst f)); [exact H' | apply conn_sym, H2].
        - apply (conn_trans _ _ (dst f)); [exact H2 |].
          apply (conn_trans _ _ (src f)); [apply conn_sym, H' | exact H1]. }
      (* so [f] can take the place of [d] *)
      assert (Hsp : spanning E (f :: R)).
      { split; [| split].
        - intros x [<- | Hx]; [exact HfE | exact (HiT _ (HRT _ Hx))].
        - apply forest_cons; [| exact HnR].
          apply (forest_incl T); [exact HfT | rewrite ET in HnT; exact (NoDup_remove_1 _ _ _ HnT) | exact HRT].
        - intros x y Hxy. apply (conn_sub T); [| exact (HsT _ _ Hxy)].
          intros t Ht. rewrite ET in Ht. apply in_app_or in Ht.
          assert (HiR : incl R (f :: R)) by (intros z Hz; right; exact Hz).
          assert (Hf' : conn (f :: R) (src f) (dst f)) by (apply conn_edge; left; reflexivity).
          destruct Ht as [Ht | [<- | Ht]];
            [apply conn_edge; right; apply in_or_app; left; exact Ht | |
             apply conn_edge; right; apply in_or_app; right; exact Ht].
          destruct Hway as [[H1 H2] | [H1 H2]]; apply (conn_incl _ _ HM0R), (conn_incl _ _ HiR) in H1, H2.
          + apply (conn_trans _ _ (src f)); [apply conn_sym, H1 |].
            apply (conn_trans _ _ (dst f)); [exact Hf' | apply conn_sym, H2].
          + apply (conn_trans _ _ (dst f)); [exact H2 |].
            apply (conn_trans _ _ (src f)); [apply conn_sym, Hf' | exact H1]. }
      exists d. split; [exact HdT |]. split; [exact Hcd |].
      pose proof (Hmin _ Hsp) as Hc.
      assert (HpT : Permutation T (d :: R)) by (rewrite ET; apply Permutation_sym, Permutation_middle).
      rewrite (MF.cost_perm _ _ HpT), !MF.cost_cons in Hc.
      exact (add_leb_cancel _ _ _ Hc).
    Qed.

    (** An edge of a minimum spanning forest is no heavier than any edge
        between the same two vertices. *)
    Corollary msf_parallel (E T : list edge) (k f : edge) : MF.msf E T -> In k T -> In f E ->
      (src f = src k /\ dst f = dst k) \/ (src f = dst k /\ dst f = src k) ->
      leb (wt k) (wt f) = true.
    Proof.
      intros HT HkT HfE Hends. pose proof HT as [(_ & HfT & _) _].
      destruct (in_split k T HkT) as (T1 & T2 & ET).
      assert (Hbr : ~ conn (T1 ++ T2) (src k) (dst k)) by exact (proj2 HfT T1 k T2 ET).
      set (c := side (T1 ++ T2) (src k)).
      assert (Hck : c (src k) <> c (dst k)) by exact (side_apart _ _ _ Hbr).
      assert (Hcf : c (src f) <> c (dst f)).
      { destruct Hends as [[-> ->] | [-> ->]]; [exact Hck | intro H; apply Hck; symmetry; exact H]. }
      destruct (msf_cross c E T f HT HfE Hcf) as (t & HtT & Hct & Hle).
      (* the only edge of [T] across the cut is [k] *)
      destruct (dec_eq t k) as [-> | Htk]; [exact Hle |].
      exfalso. apply Hct, side_conn, conn_edge. rewrite ET in HtT. exact (in_rest T1 T2 k t HtT Htk).
    Qed.

    (** A minimum spanning forest of [E] is one of fewer edges [E'] that
        hold it, and join all that [E] joins. *)
    Lemma msf_sub (E E' T : list edge) : MF.msf E T -> incl T E' -> incl E' E ->
      (forall x y, conn E x y -> conn E' x y) -> MF.msf E' T.
    Proof.
      intros [(_ & HfT & HsT) Hm] HTE' HE'E Hc.
      split; [split; [exact HTE' | split; [exact HfT |]] |].
      - intros x y Hxy. apply HsT, (conn_incl _ _ HE'E), Hxy.
      - intros F (HiF & HfF & HsF). apply Hm.
        split; [intros z Hz; apply HE'E, HiF, Hz | split; [exact HfF |]].
        intros x y Hxy. apply HsF, Hc, Hxy.
    Qed.

    (* the edges of [F'] that are not in [X] *)
    Definition outside (X : list edge) (x : edge) : bool := if in_dec dec_eq x X then false else true.

    (** A spanning forest of [D ++ E] can be made one of [D ++ T], for a
        minimum spanning forest [T] of [E], that costs no more: each edge of
        [E] that is not in [T] is swapped for one of [T] across the same
        cut, which is no heavier. *)
    Lemma swap_down (D E T : list edge) : MF.msf E T -> forall F', spanning (D ++ E) F' ->
      exists F'', spanning (D ++ T) F'' /\ leb (MF.cost F'') (MF.cost F') = true.
    Proof.
      intros HT. pose proof HT as [(HiT & HfT & HsT) _].
      assert (HTE : forall x y, conn (D ++ T) x y -> conn (D ++ E) x y).
      { apply conn_incl. intros z Hz. apply in_app_or in Hz. apply in_or_app.
        destruct Hz; [left | right; apply HiT]; assumption. }
      intros F'. remember (length (filter (outside (D ++ T)) F')) as n eqn:Hn. revert F' Hn.
      induction n as [| n IH]; intros F' Hn HF'.
      - (* every edge of [F'] is in [D ++ T] *)
        exists F'. split; [| apply leb_refl].
        destruct HF' as (Hi & Hf & Hs). split; [| split; [exact Hf |]].
        + intros x Hx. destruct (in_dec dec_eq x (D ++ T)) as [H | H]; [exact H |].
          exfalso. assert (Hin : In x (filter (outside (D ++ T)) F')).
          { apply filter_In. split; [exact Hx |]. unfold outside.
            destruct (in_dec dec_eq x (D ++ T)); [contradiction | reflexivity]. }
          destruct (filter (outside (D ++ T)) F'); [contradiction | discriminate].
        + intros x y Hxy. apply Hs, HTE, Hxy.
      - (* an edge [e] of [F'] is not in [D ++ T]: it is in [E], not in [T] *)
        destruct (filter (outside (D ++ T)) F') as [| e rest] eqn:Ef; [discriminate |].
        assert (He : In e (filter (outside (D ++ T)) F')) by (rewrite Ef; left; reflexivity).
        apply filter_In in He. destruct He as [HeF' Hout].
        assert (HeDT : ~ In e (D ++ T)).
        { unfold outside in Hout. destruct (in_dec dec_eq e (D ++ T)); [discriminate | assumption]. }
        destruct HF' as (HiF' & HfF' & HsF').
        assert (HeE : In e E).
        { destruct (in_app_or _ _ _ (HiF' _ HeF')) as [H | H]; [| exact H].
          exfalso. apply HeDT, in_or_app. left. exact H. }
        destruct (in_split e F' HeF') as (F1 & F2 & EF').
        set (M := F1 ++ F2).
        assert (HMF' : incl M F') by (intros x Hx; rewrite EF'; apply rest_in, Hx).
        assert (HnF' : NoDup F') by apply HfF'.
        assert (HbM : ~ conn M (src e) (dst e)) by exact (proj2 HfF' F1 e F2 EF').
        set (c := side M (src e)).
        destruct (msf_cross c E T e HT HeE (side_apart _ _ _ HbM)) as (t & HtT & Hct & Hle).
        assert (Hbt : ~ conn M (src t) (dst t)) by (intro H; exact (Hct (side_conn _ _ _ _ H))).
        (* [t] joins the two trees that taking [e] out of [F'] leaves *)
        assert (HpF' : Permutation F' (e :: M)) by (rewrite EF'; apply Permutation_sym, Permutation_middle).
        assert (HF'eM : forall x y, conn F' x y -> conn (e :: M) x y).
        { apply conn_incl. intros z Hz. apply (Permutation_in _ HpF' Hz). }
        assert (Hjt : conn (e :: M) (src t) (dst t)).
        { apply HF'eM, HsF', conn_edge, in_or_app. right. exact (HiT _ HtT). }
        apply conn_cons in Hjt. unfold part_union in Hjt.
        assert (Hiu : incl M (t :: M)) by (intros z Hz; right; exact Hz).
        assert (Ht' : conn (t :: M) (src t) (dst t)) by (apply conn_edge; left; reflexivity).
        assert (Hje : conn (t :: M) (src e) (dst e)).
        { destruct Hjt as [H | [[H1 H2] | [H1 H2]]]; [contradiction | |];
            apply (conn_incl _ _ Hiu) in H1, H2.
          - apply (conn_trans _ _ (src t)); [apply conn_sym, H1 |].
            apply (conn_trans _ _ (dst t)); [exact Ht' | apply conn_sym, H2].
          - apply (conn_trans _ _ (dst t)); [exact H2 |].
            apply (conn_trans _ _ (src t)); [apply conn_sym, Ht' | exact H1]. }
        assert (HsF'' : spanning (D ++ E) (t :: M)).
        { split; [| split].
          - intros x [<- | Hx]; [apply in_or_app; right; exact (HiT _ HtT) | exact (HiF' _ (HMF' _ Hx))].
          - apply forest_cons; [| exact Hbt].
            apply (forest_incl F'); [exact HfF' | rewrite EF' in HnF'; exact (NoDup_remove_1 _ _ _ HnF') | exact HMF'].
          - intros x y Hxy. apply (conn_sub (e :: M)); [| exact (HF'eM _ _ (HsF' _ _ Hxy))].
            intros z [<- | Hz]; [exact Hje | apply conn_edge; right; exact Hz]. }
        (* one edge fewer outside [D ++ T] *)
        assert (Hout_t : outside (D ++ T) t = false).
        { unfold outside. destruct (in_dec dec_eq t (D ++ T)) as [_ | N]; [reflexivity |].
          exfalso. apply N, in_or_app. right. exact HtT. }
        assert (Hm : length (filter (outside (D ++ T)) F') = S (length (filter (outside (D ++ T)) M))).
        { rewrite EF'. unfold M. rewrite !filter_app, !length_app. cbn [filter]. rewrite Hout.
          cbn [length]. lia. }
        assert (Hn' : n = length (filter (outside (D ++ T)) (t :: M))).
        { cbn [filter]. rewrite Hout_t. rewrite <- Ef in Hn. rewrite Hm in Hn. injection Hn as Hn. exact Hn. }
        destruct (IH (t :: M) Hn' HsF'') as (F'' & HF'' & Hc).
        exists F''. split; [exact HF'' |].
        apply (leb_trans _ (MF.cost (t :: M))); [exact Hc |].
        rewrite (MF.cost_perm _ _ HpF'), !MF.cost_cons. apply add_leb_mono, Hle.
    Qed.

    (** If [T] is a minimum spanning forest of [E], one of [D ++ T] is one
        of [D ++ E]: to add the edges [D], the edges of [E] that [T] left
        out are not needed. *)
    Theorem msf_union (E T D F : list edge) : MF.msf E T -> MF.msf (D ++ T) F -> MF.msf (D ++ E) F.
    Proof.
      intros HT [(HiF & HfF & HsF) HmF]. pose proof HT as [(HiT & _ & HsT) _].
      assert (HET : forall x y, conn (D ++ E) x y -> conn (D ++ T) x y).
      { apply conn_sub. intros e He. apply in_app_or in He. destruct He as [He | He].
        - apply conn_edge, in_or_app. left. exact He.
        - apply (conn_incl T); [intros z Hz; apply in_or_app; right; exact Hz |]. apply HsT, conn_edge, He. }
      split; [split; [| split; [exact HfF |]] |].
      - intros z Hz. apply in_or_app. destruct (in_app_or _ _ _ (HiF _ Hz)) as [H | H];
          [left; exact H | right; exact (HiT _ H)].
      - intros x y Hxy. apply HsF, HET, Hxy.
      - intros F' HF'. destruct (swap_down D E T HT F' HF') as (F'' & HF'' & Hc).
        apply (leb_trans _ (MF.cost F'')); [apply HmF, HF'' | exact Hc].
    Qed.

    (** The converse of the cycle property. A spanning forest [T] of [X] is
        a minimum one if every edge [x] of [X] that [T] left out is at least
        as heavy as each edge [t] of [T] that is on the way between its ends
        (without [t], [T] parts them). Each edge [t] of [T] is then the
        lightest across the cut around one side of [t]: the cut property
        ([MF.cut_property]) adds them one by one. *)
    Theorem cycle_optimal (X T : list edge) : spanning X T ->
      (forall x, In x X -> ~ In x T -> forall T1 t T2, T = T1 ++ t :: T2 ->
         ~ conn (T1 ++ T2) (src x) (dst x) -> leb (wt t) (wt x) = true) ->
      MF.msf X T.
    Proof.
      intros HT Hopt. apply MF.promising_msf; [exact HT |].
      destruct HT as (HiT & HfT & HsT).
      assert (Hgrow : forall l, NoDup l -> incl l T -> MF.promising X l).
      { induction l as [| t l IH]; intros Hn Hl; [apply MF.promising_nil |].
        apply NoDup_cons_iff in Hn. destruct Hn as [Htl Hnl].
        assert (HtT : In t T) by (apply Hl; left; reflexivity).
        destruct (in_split t T HtT) as (T1 & T2 & ET).
        assert (Hbr : ~ conn (T1 ++ T2) (src t) (dst t)) by exact (proj2 HfT T1 t T2 ET).
        assert (HRin : forall y, In y T -> y <> t -> In y (T1 ++ T2)).
        { intros y Hy Hyt. rewrite ET in Hy. exact (in_rest T1 T2 t y Hy Hyt). }
        apply (MF.cut_property (side (T1 ++ T2) (src t)) X l t).
        - apply IH; [exact Hnl | intros y Hy; apply Hl; right; exact Hy].
        - intros y Hy. apply side_conn, conn_edge, HRin; [apply Hl; right; exact Hy |].
          intros ->. contradiction.
        - apply HiT, HtT.
        - exact (side_apart _ _ _ Hbr).
        - intros x HxX Hcx. destruct (in_dec dec_eq x T) as [HxT | HxT].
          + destruct (dec_eq x t) as [-> | Hxt]; [apply leb_refl |].
            exfalso. apply Hcx, side_conn, conn_edge, HRin; assumption.
          + apply (Hopt x HxX HxT T1 t T2 ET). intro H. apply Hcx, side_conn, H. }
      apply Hgrow; [apply HfT | intros y Hy; exact Hy].
    Qed.

    (** The three ways to take a new edge [u - v] of weight [w], both ways,
        into a forest [T]: below, [T] with the new edge is a minimum
        spanning forest of [T] and the new edge. With [msf_union], it is
        then one of the whole graph and the new edge. *)

    (** The new edge joins two trees: it is added. *)
    Lemma msf_link (T : list edge) (u v : V) (w : W.t) : forest T -> ~ conn T u v ->
      MF.msf ((u, v, w) :: (v, u, w) :: T) ((u, v, w) :: T).
    Proof.
      intros HfT Huv.
      assert (Hf : conn ((u, v, w) :: T) u v) by exact (conn_edge ((u, v, w) :: T) (u, v, w) (or_introl eq_refl)).
      apply cycle_optimal.
      - split; [| split].
        + intros x [<- | Hx]; [left; reflexivity | right; right; exact Hx].
        + apply forest_cons; [exact HfT | exact Huv].
        + apply conn_sub. intros x [<- | [<- | Hx]]; [exact Hf | apply conn_sym, Hf |].
          apply conn_edge. right. exact Hx.
      - intros x [<- | [<- | Hx]] Hn T1 t T2 ET Hc;
          [exfalso; apply Hn; left; reflexivity | | exfalso; apply Hn; right; exact Hx].
        destruct (dec_eq t (u, v, w)) as [-> | Htf]; [exact (leb_refl w) |].
        exfalso. apply Hc. apply conn_sym. apply (conn_edge _ (u, v, w)).
        apply (in_rest T1 T2 t); [rewrite <- ET; left; reflexivity | intro E; apply Htf; symmetry; exact E].
    Qed.

    (** [T] already joins [u] and [v], each edge of [T] on the way is no
        heavier than [w] (or [u] is [v]): [T] stays. *)
    Lemma msf_keep (T : list edge) (u v : V) (w : W.t) : forest T ->
      (u = v \/ exists p e, incl p T /\ NoDup p /\ wpath u p v /\ In e p /\
         (forall x, In x p -> leb (wt x) (wt e) = true) /\ leb (wt e) w = true) ->
      MF.msf ((u, v, w) :: (v, u, w) :: T) T.
    Proof.
      intros HfT Hk.
      assert (Huv : conn T u v).
      { destruct Hk as [<- | (p & e & Hp & _ & Hw & _)]; [apply conn_refl |].
        exact (conn_incl _ _ Hp _ _ (wpath_conn _ _ _ Hw)). }
      assert (Hsep : forall T1 x T2, T = T1 ++ x :: T2 -> ~ conn (T1 ++ T2) u v -> leb (wt x) w = true).
      { intros T1 x T2 ET Hc.
        destruct Hk as [<- | (p & e & Hp & Hn & Hw & He & Hle & Hew)]; [exfalso; apply Hc, conn_refl |].
        destruct (in_dec dec_eq x p) as [Hx | Hx]; [exact (leb_trans _ _ _ (Hle x Hx) Hew) |].
        exfalso. apply Hc. apply (conn_incl p); [| exact (wpath_conn _ _ _ Hw)].
        intros y Hy. apply (in_rest T1 T2 x); [rewrite <- ET; exact (Hp y Hy) | intros ->; contradiction]. }
      apply cycle_optimal.
      - split; [| split; [exact HfT |]].
        + intros x Hx. right. right. exact Hx.
        + apply conn_sub. intros x [<- | [<- | Hx]]; [exact Huv | apply conn_sym, Huv | apply conn_edge, Hx].
      - intros x [<- | [<- | Hx]] Hn T1 t T2 ET Hc; [| | contradiction].
        + exact (Hsep T1 t T2 ET Hc).
        + apply (Hsep T1 t T2 ET). intro H. apply Hc, conn_sym, H.
    Qed.

    (** [T] joins [u] and [v], and the heaviest edge [e] on the way is
        heavier than [w]: the new edge takes its place. *)
    Lemma msf_swap (T : list edge) (u v : V) (w : W.t) (p : list edge) (e : edge) (T1 T2 : list edge) : forest T -> T = T1 ++ e :: T2 -> incl p T -> NoDup p ->
      wpath u p v -> In e p -> (forall x, In x p -> leb (wt x) (wt e) = true) -> leb (wt e) w = false ->
      MF.msf ((u, v, w) :: (v, u, w) :: T) ((u, v, w) :: T1 ++ T2).
    Proof.
      intros HfT ET Hp Hn Hw He Hle Hew.
      assert (HR : ~ conn (T1 ++ T2) u v) by exact (path_bridge T p u v T1 e T2 HfT ET Hp Hn Hw He).
      assert (HnT : NoDup T) by apply HfT.
      assert (HRT : incl (T1 ++ T2) T) by (intros y Hy; rewrite ET; apply rest_in, Hy).
      assert (HfR : forest (T1 ++ T2)).
      { apply (forest_incl T); [exact HfT | rewrite ET in HnT; exact (NoDup_remove_1 _ _ _ HnT) | exact HRT]. }
      assert (Huv : conn T u v) by exact (conn_incl _ _ Hp _ _ (wpath_conn _ _ _ Hw)).
      assert (Hf : conn ((u, v, w) :: T1 ++ T2) u v) by exact (conn_edge ((u, v, w) :: T1 ++ T2) (u, v, w) (or_introl eq_refl)).
      assert (HiR : incl (T1 ++ T2) ((u, v, w) :: T1 ++ T2)) by (intros y Hy; right; exact Hy).
      (* the ends of [e] are joined round the new edge *)
      assert (Hee : conn ((u, v, w) :: T1 ++ T2) (src e) (dst e)).
      { assert (H : conn (e :: T1 ++ T2) u v).
        { apply (conn_incl T); [| exact Huv]. intros y Hy. rewrite ET in Hy. apply in_app_or in Hy.
          destruct Hy as [Hy | [<- | Hy]];
            [right; apply in_or_app; left; exact Hy | left; reflexivity | right; apply in_or_app; right; exact Hy]. }
        apply conn_cons in H. unfold part_union in H.
        destruct H as [H | [[H1 H2] | [H1 H2]]]; [contradiction | |]; apply (conn_incl _ _ HiR) in H1, H2.
        - apply (conn_trans _ _ u); [apply conn_sym, H1 |]. apply (conn_trans _ _ v); [exact Hf | apply conn_sym, H2].
        - apply (conn_trans _ _ v); [exact H2 |]. apply (conn_trans _ _ u); [apply conn_sym, Hf | exact H1]. }
      apply cycle_optimal.
      - split; [| split].
        + intros x [<- | Hx]; [left; reflexivity | right; right; exact (HRT x Hx)].
        + apply forest_cons; [exact HfR | exact HR].
        + apply conn_sub. intros x [<- | [<- | Hx]]; [exact Hf | apply conn_sym, Hf |].
          destruct (dec_eq x e) as [-> | Hxe]; [exact Hee |].
          apply conn_edge. right. rewrite ET in Hx. exact (in_rest T1 T2 e x Hx Hxe).
      - intros x Hx Hn' A t B EA Hc.
        assert (Hft : t <> (u, v, w) -> In (u, v, w) (A ++ B)).
        { intros Htf. apply (in_rest A B t); [rewrite <- EA; left; reflexivity | intro E; apply Htf; symmetry; exact E]. }
        destruct Hx as [<- | [<- | HxT]]; [exfalso; apply Hn'; left; reflexivity | |].
        + destruct (dec_eq t (u, v, w)) as [-> | Htf]; [exact (leb_refl w) |].
          exfalso. apply Hc. apply conn_sym. exact (conn_edge _ _ (Hft Htf)).
        + destruct (dec_eq x e) as [-> | Hxe];
            [| exfalso; apply Hn'; right; rewrite ET in HxT; exact (in_rest T1 T2 e x HxT Hxe)].
          destruct (dec_eq t (u, v, w)) as [-> | Htf].
          * change (wt (u, v, w)) with w. destruct (leb_total (wt e) w) as [H | H]; [congruence | exact H].
          * destruct (in_dec dec_eq t p) as [Htp | Htp]; [exact (Hle t Htp) |].
            exfalso. apply Hc. apply (path_around _ p u v e Hn Hw He).
            -- intros y Hy Hye. apply (in_rest A B t).
               ++ rewrite <- EA. right. assert (HyT := Hp y Hy). rewrite ET in HyT. exact (in_rest T1 T2 e y HyT Hye).
               ++ intros ->. contradiction.
            -- exact (conn_edge _ _ (Hft Htf)).
    Qed.
  End Cycle.
End Cycles.

(** ** The offline algorithm *)

(** What the online code takes of Kruskal's algorithm: a minimum spanning
    forest of a list of edges, whose ends are among a list of vertices.
    [Kruskal.Kruskal] has it, as [kruskal_edges]. *)
Module Type KruskalOf (W : WeightSig) (V : EqSig).
  Parameter kruskal_edges : list V.t -> list (V.t * V.t * W.t) -> list (V.t * V.t * W.t).
End KruskalOf.

(** ** The code *)

Module OnlineSpanning (W : WeightSig) (V : EqSig) (U : UndirectedSig with Definition elt := V.t)
    (K : KruskalOf W V) (F : DynForestOf W V).
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  Definition edge : Type := (V.t * V.t * W.t)%type.

  (** The edges of [g] that have a weight, each both ways: those that
      Kruskal's algorithm takes ([Edges.wedges_of] of the view). *)
  Definition wedges (g : U.graph W.t) : list edge :=
    wedges_from (@U.vertices_of W.t) (@U.neighbours_of W.t) (@U.weight_of W.t) g.

  (** A graph, and a minimum spanning forest of it, as [F] holds it. *)
  Record t : Type := Span { graph : U.graph W.t; dyn : F.t }.

  (** The edges of the forest. *)
  Definition forest (n : t) : list edge := F.edges (dyn n).

  (** [of_edges T]: the forest [T], as [F] holds it. *)
  Definition of_edges (T : list edge) : F.t := fold_right F.link F.empty T.

  (** [rebuild g]: [g], with the forest that Kruskal's algorithm gives, in
      [O(m log m)] for [m] edges. *)
  Definition rebuild (g : U.graph W.t) : t :=
    Span g (of_edges (K.kruskal_edges (U.vertices_of g) (wedges g))).

  (** The graph with no vertices. *)
  Definition empty : t := rebuild U.empty.

  (** [of_graph g]: [g], with a minimum spanning forest. *)
  Definition of_graph (g : U.graph W.t) : t := rebuild g.

  (** [insert u v w d]: a minimum spanning forest of the forest [d] and the
      edge [u - v] of weight [w], both ways. If [d] does not join [u] and
      [v], the new edge joins their trees. Else, if the heaviest edge [e] on
      the path from [u] to [v] in [d] ([F.path_max]) is heavier than [w],
      the new edge takes its place; else [d] stays. *)
  Definition insert (u v : V.t) (w : W.t) (d : F.t) : F.t :=
    if V.equal u v then d else
    let r := F.path_max u v d in
    match fst r with
    | None => F.link (u, v, w) (snd r)
    | Some e => if W.leb (snd e) w then snd r else F.link (u, v, w) (F.cut e (snd r))
    end.

  (** [grow g' u v w n]: the graph [g'], with the forest of [n] grown by the
      edge [u - v] of weight [w] ([insert]). *)
  Definition grow (g' : U.graph W.t) (u v : V.t) (w : W.t) (n : t) : t :=
    Span g' (insert u v w (dyn n)).

  (** [add_vertex v n]: [n] with the vertex [v]; the forest stays. *)
  Definition add_vertex (v : V.t) (n : t) : t := Span (U.add_vertex v (graph n)) (dyn n).

  (** [add_edge u v n]: [n] with the edge [u - v], with no weight: Kruskal's
      algorithm leaves it out, so the forest stays. *)
  Definition add_edge (u v : V.t) (n : t) : t := Span (U.add_edge u v (graph n)) (dyn n).

  (** [add_weight w u v n]: [n] with the weight [w] on the edge [u - v].
      If the edge is new, or lighter than it was, the forest is grown with
      it ([grow]). If it weighs the same, the forest stays; if it is
      heavier, the forest is rebuilt. If [u] or [v] is not a vertex, the
      graph does not change. *)
  Definition add_weight (w : W.t) (u v : V.t) (n : t) : t :=
    let g' := U.add_weight w u v (graph n) in
    if U.has_vertex (graph n) u && U.has_vertex (graph n) v then
      match U.weight_of (graph n) u v with
      | Some w0 =>
          if W.leb w0 w then (if W.leb w w0 then Span g' (dyn n) else rebuild g')
          else grow g' u v w n
      | None => grow g' u v w n
      end
    else Span g' (dyn n).

  (** [remove_vertex v n]: [n] without [v] and its edges. If an edge of the
      forest has the end [v] ([F.touches]), the forest is rebuilt; else it
      stays. *)
  Definition remove_vertex (v : V.t) (n : t) : t :=
    let g' := U.remove_vertex v (graph n) in
    if F.touches v (dyn n) then rebuild g' else Span g' (dyn n).

  (** [remove_edge u v n]: [n] without the edge [u - v]. If it is an edge
      of the forest ([F.joins]), the forest is rebuilt; else it stays. *)
  Definition remove_edge (u v : V.t) (n : t) : t :=
    let g' := U.remove_edge u v (graph n) in
    if F.joins u v (dyn n) then rebuild g' else Span g' (dyn n).

  (** [cost n]: the sum of the weights of the forest. *)
  Definition cost (n : t) : W.t := fold_right (fun e acc => W.add (snd e) acc) W.zero (forest n).
End OnlineSpanning.

(** ** What is proved *)

Module OnlineSpanningLaws (W : Walks.LawfulPathWeightSig) (V : EqSig)
    (UF : spec.UnionFind.LawfulUnionFindOf V) (E : EdgeOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf E)
    (U : UndirectedSig with Definition elt := V.t) (F : LawfulDynForestOf W V).
  Module G  := UndirectedView U.
  Module KL := KruskalLaws W V UF E H G.
  Include OnlineSpanning W V U KL F.
  Module C  := Cycles W.
  Module MF := C.MF.
  Module VE := ViewEdges G.

  #[local] Instance vdec : DecEq V.t := dec_of_eqb V.equal V.equal_spec.

  (** The invariant: [F] holds a minimum spanning forest [T] of the
      weighted edges of the graph. *)
  Definition ok (n : t) : Prop := exists T, MF.msf (wedges (graph n)) T /\ F.rep (dyn n) T.

  Lemma in_wedges (g : U.graph W.t) e : In e (wedges g) <-> U.weight_of g (src e) (dst e) = Some (wt e).
  Proof. destruct e as [[u v] w]. exact (VE.in_wedges g u v w I). Qed.

  (* [u] and [v] are the ends of [e], one way or the other *)
  Definition ends_are (u v : V.t) (e : edge) : Prop :=
    (src e = u /\ dst e = v) \/ (src e = v /\ dst e = u).

  Lemma ends_are_dec u v e : {ends_are u v e} + {~ ends_are u v e}.
  Proof.
    unfold ends_are.
    destruct (dec_eq (src e) u), (dec_eq (dst e) v), (dec_eq (src e) v), (dec_eq (dst e) u);
      ((left; tauto) || (right; tauto)).
  Qed.

  (* the weight of an edge, either way *)
  Lemma weight_ends (g : U.graph W.t) u v e : ends_are u v e ->
    U.weight_of g (src e) (dst e) = U.weight_of g u v.
  Proof. intros [[-> ->] | [-> ->]]; [reflexivity | apply U.weight_of_sym]. Qed.

  (* an edge with a weight is between vertices *)
  Lemma weight_vertex (g : U.graph W.t) x y w : U.weight_of g x y = Some w ->
    U.has_vertex g x = true /\ U.has_vertex g y = true.
  Proof. intro Hw. apply U.has_edge_vertex, (U.weight_of_edge g x y w Hw). Qed.

  Lemma wedges_vertex (g : U.graph W.t) e : In e (wedges g) -> In (src e) (U.vertices_of g) /\ In (dst e) (U.vertices_of g).
  Proof.
    intro He. apply in_wedges in He. destruct (weight_vertex g _ _ _ He) as [H1 H2].
    rewrite !U.vertices_of_spec. auto.
  Qed.

  (** **** Kruskal's algorithm *)

  Lemma rep_of_edges T : Forest.forest T -> F.rep (of_edges T) T.
  Proof.
    induction T as [| e T IH]; intro HT; [apply F.rep_empty |].
    unfold of_edges. cbn [fold_right]. fold (of_edges T).
    assert (HT' : Forest.forest T).
    { apply (Forest.forest_incl (e :: T)); [exact HT | | intros x Hx; right; exact Hx].
      exact (proj2 (proj1 (NoDup_cons_iff e T) (proj1 HT))). }
    exact (F.rep_link _ _ e (IH HT') HT' (proj2 HT [] e T eq_refl)).
  Qed.

  Lemma ok_rebuild (g : U.graph W.t) : ok (rebuild g).
  Proof.
    pose proof (KL.kruskal_msf g I) as HK. eexists. split; [exact HK |].
    apply rep_of_edges, (proj1 (proj2 (proj1 HK))).
  Qed.

  (** The same forest, for a graph with the same weights. *)
  Lemma ok_same n (g' : U.graph W.t) : ok n -> (forall x y, U.weight_of g' x y = U.weight_of (graph n) x y) ->
    ok (Span g' (dyn n)).
  Proof.
    intros (T & Hn & Hd) Hw. exists T. split; [| exact Hd]. cbn. apply (C.msf_sub (wedges (graph n))); [exact Hn | | |].
    - intros e He. apply in_wedges. rewrite Hw. apply in_wedges, (proj1 (proj1 Hn)), He.
    - intros e He. apply in_wedges in He. rewrite Hw in He. apply in_wedges, He.
    - apply conn_incl. intros e He. apply in_wedges. rewrite Hw. apply in_wedges, He.
  Qed.

  (** **** The operations *)

  Lemma ok_empty : ok empty.
  Proof. apply ok_rebuild. Qed.

  Lemma ok_of_graph (g : U.graph W.t) : ok (of_graph g).
  Proof. apply ok_rebuild. Qed.

  Lemma ok_add_vertex v n : ok n -> ok (add_vertex v n).
  Proof. intro Hn. apply (ok_same n); [exact Hn |]. intros x y. apply U.weight_of_add_vertex. Qed.

  Lemma ok_add_edge u v n : ok n -> ok (add_edge u v n).
  Proof. intro Hn. apply (ok_same n); [exact Hn |]. intros x y. apply U.weight_of_add_edge. Qed.

  (** **** Taking a new edge *)

  (** [insert] gives a minimum spanning forest of [T] and the new edge, both
      ways, as [F] holds it. *)
  Lemma insert_ok u v w T d : Forest.forest T -> F.rep d T ->
    exists T', MF.msf ((u, v, w) :: (v, u, w) :: T) T' /\ F.rep (insert u v w d) T'.
  Proof.
    intros HT Hd. unfold insert. cbv zeta.
    destruct (V.equal u v) eqn:Euv.
    { apply V.equal_spec in Euv. subst v. exists T.
      split; [apply C.msf_keep; [exact HT | left; reflexivity] | exact Hd]. }
    assert (Huv : u <> v) by (intro E; apply V.equal_spec in E; congruence).
    pose proof (F.rep_path_max d T u v Hd HT) as Hd'.
    destruct (fst (F.path_max u v d)) as [e |] eqn:Em.
    - destruct (F.path_max_some d T u v e Hd HT Em) as (p & Hp & Hn & Hw & He & Hle).
      destruct (W.leb (snd e) w) eqn:Hew.
      + exists T. split; [| exact Hd']. apply C.msf_keep; [exact HT |]. right. exists p, e.
        exact (conj Hp (conj Hn (conj Hw (conj He (conj Hle Hew))))).
      + destruct (in_split e T (Hp e He)) as (T1 & T2 & ET).
        exists ((u, v, w) :: T1 ++ T2).
        assert (HR : ~ conn (T1 ++ T2) u v) by exact (path_bridge T p u v T1 e T2 HT ET Hp Hn Hw He).
        assert (HfR : Forest.forest (T1 ++ T2)).
        { apply (Forest.forest_incl T); [exact HT | rewrite ET in HT; exact (NoDup_remove_1 _ _ _ (proj1 HT)) |].
          intros y Hy. rewrite ET. apply C.rest_in, Hy. }
        split; [exact (C.msf_swap T u v w p e T1 T2 HT ET Hp Hn Hw He Hle Hew) |].
        apply (F.rep_link _ _ (u, v, w)); [| exact HfR | exact HR].
        rewrite ET in Hd', HT. apply F.rep_cut; assumption.
    - pose proof (F.path_max_none d T u v Hd HT Huv Em) as Hc. exists ((u, v, w) :: T).
      split; [exact (C.msf_link T u v w HT Hc) | exact (F.rep_link _ _ (u, v, w) Hd' HT Hc)].
  Qed.

  Section AddWeight.
    Variables (w : W.t) (u v : V.t) (n : t) (T : list edge).
    Hypothesis Hn : MF.msf (wedges (graph n)) T.
    Hypothesis Hdyn : F.rep (dyn n) T.
    Hypothesis Hu : U.has_vertex (graph n) u = true.
    Hypothesis Hv : U.has_vertex (graph n) v = true.

    #[local] Notation g  := (graph n).
    #[local] Notation g' := (U.add_weight w u v (graph n)).
    #[local] Notation D  := [(u, v, w); (v, u, w)].

    Lemma wt_new e : ends_are u v e -> U.weight_of g' (src e) (dst e) = Some w.
    Proof. intro He. rewrite (weight_ends _ _ _ _ He). exact (U.weight_of_add_weight g w u v Hu Hv). Qed.

    Lemma wt_old e : ~ ends_are u v e -> U.weight_of g' (src e) (dst e) = U.weight_of g (src e) (dst e).
    Proof. intro He. apply U.weight_of_add_weight_other. exact He. Qed.

    (* the edges of [g']: those of [D], and those of [g] between other ends *)
    Lemma in_wedges' e : In e (wedges g') <-> In e D \/ (~ ends_are u v e /\ In e (wedges g)).
    Proof.
      destruct (ends_are_dec u v e) as [He | He].
      - rewrite in_wedges, (wt_new e He). split.
        + intro Ew. injection Ew as Ew. left.
          destruct e as [[a b] c]. unfold ends_are, src, dst, wt in *. cbn in *. subst c.
          destruct He as [[-> ->] | [-> ->]]; [left | right; left]; reflexivity.
        + intros [Hd | [N _]]; [| contradiction].
          destruct Hd as [<- | [<- | []]]; reflexivity.
      - rewrite in_wedges, (wt_old e He), <- in_wedges. split; [intro H; right; auto |].
        intros [Hd | [_ H]]; [| exact H]. exfalso. apply He.
        destruct Hd as [<- | [<- | []]]; unfold ends_are; cbn; auto.
    Qed.

    Lemma D_ends e : In e D -> ends_are u v e.
    Proof. intros [<- | [<- | []]]; unfold ends_are; cbn; auto. Qed.

    (* the forest grown with the new edge *)
    Lemma grow_msf : exists T', MF.msf (D ++ wedges g) T' /\ F.rep (dyn (grow g' u v w n)) T'.
    Proof.
      destruct (insert_ok u v w T (dyn n) (proj1 (proj2 (proj1 Hn))) Hdyn) as (T' & HM & HR).
      exists T'. split; [apply (C.msf_union _ T); [exact Hn | exact HM] | exact HR].
    Qed.

    (** If a minimum spanning forest of the graph and the new edge has no
        edge between [u] and [v] but those of [D] (which holds when the new
        edge is no heavier than the old one, if any), the grown forest is a
        minimum spanning forest of [g']. *)
    Lemma ok_grow : (forall T', MF.msf (D ++ wedges g) T' -> forall e, In e T' -> ends_are u v e -> In e D) ->
      ok (grow g' u v w n).
    Proof.
      intro Hk. destruct grow_msf as (T' & HM & HR). exists T'. split; [| exact HR].
      change (MF.msf (wedges g') T').
      apply (C.msf_sub (D ++ wedges g)); [exact HM | | |].
      - intros e He. apply in_wedges'. destruct (ends_are_dec u v e) as [Ee | Ee]; [left; exact (Hk T' HM e He Ee) |].
        right. split; [exact Ee |]. destruct (in_app_or _ _ _ (proj1 (proj1 HM) _ He)) as [Hd | Hd]; [| exact Hd].
        exfalso. exact (Ee (D_ends e Hd)).
      - intros e He. apply in_wedges' in He. apply in_or_app. destruct He as [Hd | [_ Hd]]; [left | right]; exact Hd.
      - (* the edges of [g] between [u] and [v] are joined by the new one *)
        assert (Huv : conn (wedges g') u v).
        { apply (conn_edge _ (u, v, w)). apply in_wedges'. left. left. reflexivity. }
        apply conn_sub. intros e He. apply in_app_or in He.
        destruct (ends_are_dec u v e) as [Ee | Ee].
        + destruct Ee as [[-> ->] | [-> ->]]; [exact Huv | apply conn_sym, Huv].
        + apply conn_edge, in_wedges'. destruct He as [Hd | Hd]; [left; exact Hd | right; auto].
    Qed.
  End AddWeight.

  (* the weights stay when [u] or [v] is not a vertex *)
  Lemma wt_missing w u v (g : U.graph W.t) x y :
    U.has_vertex g u && U.has_vertex g v = false ->
    U.weight_of (U.add_weight w u v g) x y = U.weight_of g x y.
  Proof.
    intro Hm. destruct (ends_are_dec u v (x, y, w)) as [Ee | Ee].
    - assert (Hn : forall (h : U.graph W.t), (forall a b, U.has_edge h a b = true -> U.has_edge g a b = true) ->
                     U.weight_of h x y = None).
      { intros h Hh. destruct (U.weight_of h x y) as [c |] eqn:Hc; [| reflexivity]. exfalso.
        destruct (U.has_edge_vertex g x y (Hh _ _ (U.weight_of_edge h x y c Hc))) as [H1 H2].
        destruct Ee as [[Ex Ey] | [Ex Ey]]; cbn in Ex, Ey; subst x y; rewrite H1, H2 in Hm;
          rewrite ?andb_true_r in Hm; discriminate. }
      rewrite (Hn g (fun a b H => H)), Hn; [reflexivity |].
      intros a b Hab. apply U.has_edge_add_weight in Hab.
      destruct Hab as [Hab | (_ & H1 & H2)]; [exact Hab |]. rewrite H1, H2 in Hm. discriminate.
    - apply U.weight_of_add_weight_other. exact Ee.
  Qed.

  Lemma ok_add_weight w u v n : ok n -> ok (add_weight w u v n).
  Proof.
    intros (T & Hn & Hdy). unfold add_weight.
    assert (Hok : ok n) by (exists T; exact (conj Hn Hdy)).
    destruct (U.has_vertex (graph n) u) eqn:Hu; [destruct (U.has_vertex (graph n) v) eqn:Hv |]; cbn [andb];
      [| apply (ok_same n); [exact Hok |]; intros x y; apply wt_missing; rewrite Hu, Hv; reflexivity
       | apply (ok_same n); [exact Hok |]; intros x y; apply wt_missing; rewrite Hu; reflexivity].
    (* the edges of [g] between [u] and [v] weigh [w0] *)
    assert (Hold : forall e, In e (wedges (graph n)) -> ends_are u v e -> U.weight_of (graph n) u v = Some (wt e)).
    { intros e He Ee. apply in_wedges in He. rewrite <- (weight_ends _ _ _ _ Ee). exact He. }
    destruct (U.weight_of (graph n) u v) as [w0 |] eqn:Hw0.
    - destruct (W.leb w0 w) eqn:H1; [destruct (W.leb w w0) eqn:H2 |].
      + (* the same weight *)
        assert (Ew : w0 = w) by exact (W.leb_antisym _ _ H1 H2). subst w0.
        apply (ok_same n); [exact Hok |]. intros x y.
        destruct (ends_are_dec u v (x, y, w)) as [Ee | Ee].
        * pose proof (wt_new w u v n Hu Hv (x, y, w) Ee) as E1. cbn in E1. rewrite E1.
          pose proof (weight_ends (graph n) u v (x, y, w) Ee) as E2. cbn in E2. rewrite E2, Hw0. reflexivity.
        * exact (wt_old w u v n (x, y, w) Ee).
      + apply ok_rebuild.
      + (* lighter: the old edge cannot stay in the forest *)
        apply (ok_grow w u v n T Hn Hdy Hu Hv). intros T' HM e He Ee.
        assert (HeDE : In e ([(u, v, w); (v, u, w)] ++ wedges (graph n))) by exact (proj1 (proj1 HM) _ He).
        apply in_app_or in HeDE. destruct HeDE as [Hd | Hd]; [exact Hd |]. exfalso.
        assert (Hle : W.leb (wt e) w = true).
        { apply (C.msf_parallel _ _ e (u, v, w) HM He); [left; reflexivity |].
          unfold ends_are in Ee. cbn. destruct Ee as [[-> ->] | [-> ->]]; auto. }
        pose proof (Hold e Hd Ee) as Ew. rewrite ?Hw0 in Ew. injection Ew as Ew.
        rewrite <- Ew in Hle. rewrite Hle in H1. discriminate.
    - (* new: no edge of [g] is between [u] and [v] *)
      apply (ok_grow w u v n T Hn Hdy Hu Hv). intros T' HM e He Ee.
      assert (HeDE : In e ([(u, v, w); (v, u, w)] ++ wedges (graph n))) by exact (proj1 (proj1 HM) _ He).
      apply in_app_or in HeDE. destruct HeDE as [Hd | Hd]; [exact Hd |].
      pose proof (Hold e Hd Ee) as Ew. rewrite ?Hw0 in Ew. discriminate.
  Qed.

  (* a forest with no edge at [v] joins it to itself only *)
  Lemma conn_avoid (T : list edge) v y : (forall e, In e T -> src e <> v /\ dst e <> v) ->
    conn T v y -> y = v.
  Proof.
    intros Ht Hc. set (c := fun x => V.equal x v).
    assert (Hcut : forall e, In e T -> c (src e) = c (dst e)).
    { intros e He. destruct (Ht e He) as [H1 H2]. unfold c.
      destruct (V.equal (src e) v) eqn:E1; [apply V.equal_spec in E1; contradiction |].
      destruct (V.equal (dst e) v) eqn:E2; [apply V.equal_spec in E2; contradiction |]. reflexivity. }
    pose proof (conn_cut c T Hcut _ _ Hc) as E'. unfold c in E'.
    assert (Hv : V.equal v v = true) by (apply V.equal_spec; reflexivity).
    rewrite Hv in E'. symmetry in E'. apply V.equal_spec, E'.
  Qed.

  Lemma ok_remove_vertex v n : ok n -> ok (remove_vertex v n).
  Proof.
    intros (T & Hn & Hdy). unfold remove_vertex. destruct (F.touches v (dyn n)) eqn:Ht; [apply ok_rebuild |].
    pose proof (proj1 (proj2 (proj1 Hn))) as HT.
    assert (Hnt : forall e, In e T -> src e <> v /\ dst e <> v).
    { intros e He. split; intro E';
        (assert (Hx : F.touches v (dyn n) = true) by (apply (F.touches_spec _ T v Hdy HT); exists e; auto));
        congruence. }
    set (g' := U.remove_vertex v (graph n)).
    (* an edge with the end [v] has no weight in [g'] *)
    assert (Hgone : forall x y, (x = v \/ y = v) -> U.weight_of g' x y = None).
    { intros x y Hxy. destruct (U.weight_of g' x y) as [c |] eqn:Hc; [| reflexivity]. exfalso.
      apply U.weight_of_edge, U.has_edge_remove_vertex in Hc. destruct Hc as (_ & H1 & H2).
      destruct Hxy; contradiction. }
    assert (Hkeep : forall e : edge, ~ (src e = v \/ dst e = v) -> U.weight_of g' (src e) (dst e) = U.weight_of (graph n) (src e) (dst e)).
    { intros e He. apply U.weight_of_remove_vertex; intro E'; apply He; auto. }
    exists T. split; [| exact Hdy]. cbn. apply (C.msf_sub (wedges (graph n))); [exact Hn | | |].
    - intros e He. apply in_wedges. rewrite Hkeep; [apply in_wedges, (proj1 (proj1 Hn)), He |].
      intros [E' | E']; [exact (proj1 (Hnt e He) E') | exact (proj2 (Hnt e He) E')].
    - intros e He. apply in_wedges in He. apply in_wedges.
      destruct (dec_eq (src e) v) as [Ev | Ev]; [rewrite (Hgone _ _ (or_introl Ev)) in He; discriminate |].
      destruct (dec_eq (dst e) v) as [Ew | Ew]; [rewrite (Hgone _ _ (or_intror Ew)) in He; discriminate |].
      rewrite <- Hkeep; [exact He | tauto].
    - apply conn_sub. intros e He.
      destruct (dec_eq (src e) v) as [Ev | Ev]; [destruct (dec_eq (dst e) v) as [Ew | Ew] |].
      + rewrite Ev, Ew. apply conn_refl.
      + (* the forest joins [v] to another vertex, with no edge at [v] *)
        exfalso. apply Ew. apply (conn_avoid T); [exact Hnt |].
        rewrite <- Ev. apply (proj2 (proj2 (proj1 Hn))), conn_edge, He.
      + destruct (dec_eq (dst e) v) as [Ew | Ew].
        * exfalso. apply Ev. apply (conn_avoid T); [exact Hnt |].
          rewrite <- Ew. apply conn_sym, (proj2 (proj2 (proj1 Hn))), conn_edge, He.
        * apply conn_edge, in_wedges. rewrite Hkeep by tauto. apply in_wedges, He.
  Qed.

  Lemma ok_remove_edge u v n : ok n -> ok (remove_edge u v n).
  Proof.
    intros (T & Hn & Hdy). unfold remove_edge. destruct (F.joins u v (dyn n)) eqn:Ht; [apply ok_rebuild |].
    pose proof (proj1 (proj2 (proj1 Hn))) as HT.
    assert (Hnt : forall e, In e T -> ~ ends_are u v e).
    { intros e He Ee.
      assert (Hx : F.joins u v (dyn n) = true) by (apply (F.joins_spec _ T u v Hdy HT); exists e; auto). congruence. }
    set (g' := U.remove_edge u v (graph n)).
    assert (Hgone : forall e : edge, ends_are u v e -> U.weight_of g' (src e) (dst e) = None).
    { intros e Ee. destruct (U.weight_of g' (src e) (dst e)) as [c |] eqn:Hc; [| reflexivity]. exfalso.
      apply U.weight_of_edge, U.has_edge_remove_edge in Hc. destruct Hc as [_ N]. exact (N Ee). }
    assert (Hkeep : forall e : edge, ~ ends_are u v e -> U.weight_of g' (src e) (dst e) = U.weight_of (graph n) (src e) (dst e)).
    { intros e Ee. apply U.weight_of_remove_edge, Ee. }
    assert (HTE' : incl T (wedges g')).
    { intros e He. apply in_wedges. rewrite Hkeep by exact (Hnt e He). apply in_wedges, (proj1 (proj1 Hn)), He. }
    exists T. split; [| exact Hdy]. cbn. apply (C.msf_sub (wedges (graph n))); [exact Hn | exact HTE' | |].
    - intros e He. apply in_wedges in He. apply in_wedges.
      destruct (ends_are_dec u v e) as [Ee | Ee]; [rewrite (Hgone e Ee) in He; discriminate |].
      rewrite <- Hkeep; [exact He | exact Ee].
    - apply conn_sub. intros e He. destruct (ends_are_dec u v e) as [Ee | Ee].
      + (* the forest, which stays, joins its ends *)
        apply (conn_incl _ _ HTE'), (proj2 (proj2 (proj1 Hn))), conn_edge, He.
      + apply conn_edge, in_wedges. rewrite Hkeep by exact Ee. apply in_wedges, He.
  Qed.

  (** **** What the forest is *)

  (** It is a minimum spanning forest of the weighted edges of the graph,
      each both ways. *)
  Theorem forest_msf n : ok n -> MF.msf (wedges (graph n)) (forest n).
  Proof.
    intros (T & Hn & Hd). apply (MF.msf_perm _ T); [| exact Hn].
    apply Permutation_sym, (F.edges_perm _ _ Hd (proj1 (proj2 (proj1 Hn)))).
  Qed.

  (** Its edges are edges of the graph, with their weights. *)
  Corollary forest_sub n e : ok n -> In e (forest n) -> U.weight_of (graph n) (src e) (dst e) = Some (wt e).
  Proof. intros Hn He. apply in_wedges, (proj1 (proj1 (forest_msf n Hn))), He. Qed.

  (** It joins the vertices that the weighted edges of the graph join. *)
  Corollary forest_conn n x y : ok n -> conn (forest n) x y <-> conn (wedges (graph n)) x y.
  Proof. intro Hn. apply spanning_conn, (proj1 (forest_msf n Hn)). Qed.

  (** It costs the same as the forest that Kruskal's algorithm gives, run
      offline on the same graph. *)
  Theorem online_offline n : ok n -> cost n = KL.cost (KL.kruskal (graph n)).
  Proof.
    intro Hn. destruct (MF.msf_cost _ _ _ (forest_msf n Hn) (KL.kruskal_msf (graph n) I)) as [H1 H2].
    exact (W.leb_antisym _ _ H1 H2).
  Qed.
End OnlineSpanningLaws.
