(** * Spanning forests, and what makes one minimum

    The theory behind Kruskal's and Prim's algorithms (Kruskal.v, Prim.v),
    over any list of weighted edges. It is not tied to a graph or to either
    algorithm, so it can be used for others.

    An edge is [(u, v, w)]: its ends [u] and [v], and its weight [w], as in
    [wedges] (spec/GraphWeight.v). Here its direction does not matter: the
    edge joins [u] and [v] both ways. A list of edges may join the same two
    vertices more than once, or a vertex to itself.

    - [conn es x y]: [x] and [y] are joined by a path of edges of [es], one
      way or the other: the least equivalence that holds for the ends of each
      edge. [conn_cons] says what one more edge adds, and [conn_dec] decides
      it, given an equality on vertices.
    - [forest es]: [es] has no cycle, and no edge twice. It is defined as:
      each edge is a bridge, which the others do not join already.
    - [spanning E F]: [F] is a forest of edges of [E] that joins all that [E]
      joins: a spanning forest of [E]. When [E] is connected, it is a
      spanning tree.
    - [MinForest] adds the weights ([LawfulWeightSig], model/Sigs.v): the
      [cost] of a list of edges is the sum of their weights, and [msf E T]
      says that [T] is a minimum spanning forest of [E]: a spanning forest,
      whose cost is at most that of every other one.

    What is proved, in [MinForest]:
    - [cut_property]: the lightest edge across a cut can be added. Split the
      vertices in two, by [c : V -> bool]. If [T] can be grown into a
      minimum spanning forest ([promising E T]), and no edge of [T] crosses
      the cut, then [e :: T] can too, for an edge [e] of [E] that crosses it
      and is at most as heavy as every edge of [E] that does. Kruskal's
      algorithm takes the cut around one tree of its forest, and Prim's the
      one around its tree.
    - [promising_msf]: a promising forest that joins all that [E] joins is a
      minimum spanning forest of [E]. So an algorithm that only ever adds
      edges as the cut property allows, until it spans, finds one.
    - [msf_cost]: all the minimum spanning forests of [E] have the same cost.
    - [component E s]: the edges of [E] that [s] can reach. Its minimum
      spanning forest is the minimum spanning tree of the part of [E] around
      [s], which Prim's algorithm finds.

    The proofs need to decide whether two edges are equal, so they take an
    equality on vertices ([DecEq], spec/Graph.v), and [MinForest] gets one
    on weights from the order, which is antisymmetric. *)

From Stdlib Require Import List Bool Permutation Relation_Operators.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.model Require Import Sigs UnionFind.

(** ** Connections *)

Section Conn.
  Context {V W : Type}.

  (** The ends and the weight of an edge. *)
  Definition src (e : V * V * W) : V := fst (fst e).
  Definition dst (e : V * V * W) : V := snd (fst e).
  Definition wt  (e : V * V * W) : W := snd e.

  (** [step es x y]: an edge of [es] goes from [x] to [y]. *)
  Definition step (es : list (V * V * W)) (x y : V) : Prop :=
    exists w, In (x, y, w) es.

  (** [conn es x y]: [x] and [y] are joined by edges of [es], whatever their
      directions. Every vertex is joined to itself, by no edges. *)
  Definition conn (es : list (V * V * W)) : V -> V -> Prop :=
    clos_refl_sym_trans V (step es).

  Lemma conn_refl es x : conn es x x.
  Proof. apply rst_refl. Qed.

  Lemma conn_sym es x y : conn es x y -> conn es y x.
  Proof. apply rst_sym. Qed.

  Lemma conn_trans es x y z : conn es x y -> conn es y z -> conn es x z.
  Proof. apply rst_trans. Qed.

  (** An edge joins its ends. *)
  Lemma conn_edge es e : In e es -> conn es (src e) (dst e).
  Proof. destruct e as [[u v] w]. intro H. apply rst_step. exists w. exact H. Qed.

  (** If the ends of each edge of [es] are joined in [es'], all that [es]
      joins is joined in [es']. *)
  Lemma conn_sub es es' : (forall e, In e es -> conn es' (src e) (dst e)) ->
    forall x y, conn es x y -> conn es' x y.
  Proof.
    intros Hs x y H. induction H as [x y [w Hin] | x | x y _ IH | x y z _ IH1 _ IH2].
    - exact (Hs _ Hin).
    - apply conn_refl.
    - apply conn_sym, IH.
    - exact (conn_trans _ _ _ _ IH1 IH2).
  Qed.

  (** More edges join more. *)
  Lemma conn_incl es es' : incl es es' -> forall x y, conn es x y -> conn es' x y.
  Proof. intros Hi. apply conn_sub. intros e He. apply conn_edge, Hi, He. Qed.

  (** No edges join only a vertex to itself. *)
  Lemma conn_nil x y : conn [] x y <-> x = y.
  Proof.
    split; [| intros ->; apply conn_refl].
    intro H. induction H as [x y [w []] | x | x y _ IH | x y z _ IH1 _ IH2];
      congruence.
  Qed.

  (** "Joined" is an equivalence: a partition, in the sense of
      model/UnionFind.v, in which every vertex is held. *)
  Lemma per_conn es : per (conn es).
  Proof. split; [apply conn_sym | apply conn_trans]. Qed.

  (** What one more edge [e] joins: what was joined, and what is joined to its
      ends. That is [part_union] of model/UnionFind.v, as a union-find joins
      the classes of the ends: Kruskal's algorithm relies on it. *)
  Lemma conn_cons e es x y :
    conn (e :: es) x y <-> part_union (src e) (dst e) (conn es) x y.
  Proof.
    split.
    - intro H. destruct (per_union (src e) (dst e) _ (per_conn es)) as [Hs Ht].
      induction H as [x y [w Hin] | x | x y _ IH | x y z _ IH1 _ IH2].
      + destruct Hin as [He | Hin].
        * subst e. right. left. split; apply conn_refl.
        * left. apply rst_step. exists w. exact Hin.
      + left. apply conn_refl.
      + exact (Hs _ _ IH).
      + exact (Ht _ _ _ IH1 IH2).
    - assert (Hi : incl es (e :: es)) by (intros f Hf; right; exact Hf).
      assert (He : conn (e :: es) (src e) (dst e)) by (apply conn_edge; left; reflexivity).
      intros [H | [[Hx Hy] | [Hx Hy]]].
      + exact (conn_incl _ _ Hi _ _ H).
      + apply (conn_trans _ _ (src e)); [exact (conn_incl _ _ Hi _ _ Hx) |].
        apply (conn_trans _ _ (dst e)); [exact He | exact (conn_incl _ _ Hi _ _ Hy)].
      + apply (conn_trans _ _ (dst e)); [exact (conn_incl _ _ Hi _ _ Hx) |].
        apply (conn_trans _ _ (src e)); [apply conn_sym, He | exact (conn_incl _ _ Hi _ _ Hy)].
  Qed.

  (** What is joined depends only on which edges there are. *)
  Lemma conn_same es es' : incl es es' -> incl es' es ->
    forall x y, conn es x y <-> conn es' x y.
  Proof. intros H1 H2 x y. split; apply conn_incl; assumption. Qed.

  (** A cut [c] that no edge of [es] crosses splits nothing that [es]
      joins. *)
  Lemma conn_cut (c : V -> bool) es :
    (forall e, In e es -> c (src e) = c (dst e)) ->
    forall x y, conn es x y -> c x = c y.
  Proof.
    intros Hc x y H. induction H as [x y [w Hin] | x | x y _ IH | x y z _ IH1 _ IH2].
    - exact (Hc _ Hin).
    - reflexivity.
    - symmetry. exact IH.
    - congruence.
  Qed.

  (** With an equality on vertices, whether two vertices are joined can be
      decided: one edge at a time, by [conn_cons]. *)
  Lemma conn_dec `{dV : DecEq V} es x y : {conn es x y} + {~ conn es x y}.
  Proof.
    revert x y. induction es as [| e es IH]; intros x y.
    - destruct (dec_eq x y) as [E | N].
      + left. apply conn_nil, E.
      + right. rewrite conn_nil. exact N.
    - unfold part_union in *.
      destruct (IH x y) as [H | N]; [left; apply conn_cons; left; exact H |].
      destruct (IH x (src e)) as [Hx | Nx];
      [destruct (IH (dst e) y) as [Hy | Ny];
       [left; apply conn_cons; right; left; split; assumption |] |];
      (destruct (IH x (dst e)) as [Hx' | Nx'];
       [destruct (IH (src e) y) as [Hy' | Ny'];
        [left; apply conn_cons; right; right; split; assumption |] |]);
      right; rewrite conn_cons; unfold part_union; tauto.
  Qed.

  (** ** Bridges *)

  (** The exchange behind the cut property. If [D ++ L] joins [u] and [v]
      but [L] does not, then some edge [d] of [D] is on the way: the other
      edges [M] join [u] to one end of [d], and its other end to [v]. *)
  Lemma exchange `{dV : DecEq V} D L u v :
    conn (D ++ L) u v -> ~ conn L u v ->
    exists d M, In d D /\ incl M (D ++ L) /\ ~ In d M /\
      ((conn M u (src d) /\ conn M (dst d) v) \/ (conn M u (dst d) /\ conn M (src d) v)).
  Proof.
    induction D as [| d D IH]; intros Hc Hn; [contradiction |].
    destruct (conn_dec (D ++ L) u v) as [Hc' | Hn'].
    - destruct (IH Hc' Hn) as (d' & M & Hd & Hi & Hm & Hj).
      exists d', M. split; [right; exact Hd |]. split; [| split; [exact Hm | exact Hj]].
      intros x Hx. right. exact (Hi _ Hx).
    - exists d, (D ++ L). split; [left; reflexivity |].
      split; [intros x Hx; right; exact Hx |].
      apply conn_cons in Hc. unfold part_union in Hc.
      split; [| tauto].
      intro Hd. apply Hn'. apply (conn_incl (d :: D ++ L)).
      + intros x [<- | Hx]; [exact Hd | exact Hx].
      + apply conn_cons. exact Hc.
  Qed.

  (** ** Forests *)

  (** [forest es]: no edge is in [es] twice, and each one is a bridge: the
      others do not join its ends. That is: [es] has no cycle. *)
  Definition forest (es : list (V * V * W)) : Prop :=
    NoDup es /\
    forall l1 e l2, es = l1 ++ e :: l2 -> ~ conn (l1 ++ l2) (src e) (dst e).

  Lemma forest_nil : forest [].
  Proof. split; [constructor |]. intros [] e l2 E; discriminate. Qed.

  (** Some of the edges of a forest are a forest, in any order. *)
  Lemma forest_incl F F' : forest F -> NoDup F' -> incl F' F -> forest F'.
  Proof.
    intros [HnF HbF] Hn' Hi. split; [exact Hn' |]. intros l1 e l2 E Hc. subst F'.
    destruct (in_split e F) as (m1 & m2 & EF); [apply Hi, in_elt |].
    apply (HbF m1 e m2 EF). revert Hc. apply conn_incl.
    intros x Hx.
    assert (HxF : In x F) by (apply Hi; apply in_app_or in Hx; apply in_or_app;
                              destruct Hx; [left | right; right]; assumption).
    rewrite EF in HxF. apply in_app_or in HxF. apply in_or_app.
    destruct HxF as [H1 | [<- | H2]]; [left; exact H1 | | right; exact H2].
    exfalso. exact (NoDup_remove_2 _ _ _ Hn' Hx).
  Qed.

  (** An edge between two vertices that a forest does not join yet makes a
      bigger forest. *)
  Lemma forest_cons F e : forest F -> ~ conn F (src e) (dst e) -> forest (e :: F).
  Proof.
    intros [Hn Hb] He. split.
    - constructor; [| exact Hn]. intro Hin. apply He, conn_edge, Hin.
    - intros [| x l1] f l2 E; injection E as E1 E2; subst.
      + exact He.
      + intro Hc. apply conn_cons in Hc. unfold part_union in Hc.
        assert (Hi : incl (l1 ++ l2) (l1 ++ f :: l2))
          by (intros y Hy; apply in_app_or in Hy; apply in_or_app;
              destruct Hy; [left | right; right]; assumption).
        assert (Hf : conn (l1 ++ f :: l2) (src f) (dst f)) by apply conn_edge, in_elt.
        destruct Hc as [Hc | [[Hx Hy] | [Hx Hy]]].
        * exact (Hb l1 f l2 eq_refl Hc).
        * apply He. apply (conn_trans _ _ (src f)); [apply conn_sym, (conn_incl _ _ Hi _ _ Hx) |].
          apply (conn_trans _ _ (dst f)); [exact Hf | apply conn_sym, (conn_incl _ _ Hi _ _ Hy)].
        * apply He. apply (conn_trans _ _ (dst f)); [exact (conn_incl _ _ Hi _ _ Hy) |].
          apply (conn_trans _ _ (src f)); [apply conn_sym, Hf | exact (conn_incl _ _ Hi _ _ Hx)].
  Qed.

  (** A forest is one in any order. *)
  Lemma forest_perm F F' : Permutation F F' -> forest F -> forest F'.
  Proof.
    intros Hp Hf. apply (forest_incl F); [exact Hf | | ].
    - apply (Permutation_NoDup Hp), (proj1 Hf).
    - intros x Hx. apply (Permutation_in _ (Permutation_sym Hp) Hx).
  Qed.

  (** ** Spanning forests *)

  (** [spanning E F]: [F] is a forest of edges of [E], which joins all that
      [E] joins. *)
  Definition spanning (E F : list (V * V * W)) : Prop :=
    incl F E /\ forest F /\ forall x y, conn E x y -> conn F x y.

  (** A spanning forest joins exactly what [E] joins. *)
  Lemma spanning_conn E F : spanning E F -> forall x y, conn F x y <-> conn E x y.
  Proof. intros (Hi & _ & Hc) x y. split; [apply conn_incl, Hi | apply Hc]. Qed.

  Lemma spanning_perm E F F' : Permutation F F' -> spanning E F -> spanning E F'.
  Proof.
    intros Hp (Hi & Hf & Hc). split; [| split].
    - intros x Hx. apply Hi, (Permutation_in _ (Permutation_sym Hp) Hx).
    - exact (forest_perm _ _ Hp Hf).
    - intros x y H. apply (conn_incl F); [intros z Hz; apply (Permutation_in _ Hp Hz) |].
      apply Hc, H.
  Qed.

  (** ** The part around a vertex *)

  (** [component E s]: the edges of [E] whose ends [s] is joined to. *)
  Definition component `{dV : DecEq V} (E : list (V * V * W)) (s : V) : list (V * V * W) :=
    filter (fun e => if conn_dec E s (src e) then true else false) E.

  Lemma in_component `{dV : DecEq V} E s e : In e (component E s) <-> In e E /\ conn E s (src e).
  Proof.
    unfold component. rewrite filter_In.
    destruct (conn_dec E s (src e)); split; intros [H1 H2]; try split; auto; discriminate.
  Qed.

  (** If [s] is joined to the ends of every edge, that is all of [E]. *)
  Lemma component_all `{dV : DecEq V} E s : (forall e, In e E -> conn E s (src e)) ->
    component E s = E.
  Proof.
    intro Hall. unfold component.
    assert (Hl : forall l, incl l E ->
      filter (fun e => if conn_dec E s (src e) then true else false) l = l).
    { induction l as [| e l IH]; intro Hi; cbn; [reflexivity |].
      destruct (conn_dec E s (src e)) as [_ | N].
      - f_equal. apply IH. intros x Hx. apply Hi. right. exact Hx.
      - exfalso. apply N, Hall, Hi. left. reflexivity. }
    apply Hl. intros x Hx. exact Hx.
  Qed.

  (** It joins [s] to the same vertices as [E] does. *)
  Lemma component_conn `{dV : DecEq V} E s x : conn (component E s) s x <-> conn E s x.
  Proof.
    split; [apply conn_incl; intros e He; apply in_component in He; apply He |].
    assert (Hk : forall a b, conn E a b -> conn E s a -> conn (component E s) a b).
    { intros a b H. induction H as [a b [w Hin] | a | a b H IH | a b c H1 IH1 H2 IH2]; intro Hs.
      - apply (conn_edge _ (a, b, w)), in_component. split; [exact Hin | exact Hs].
      - apply conn_refl.
      - apply conn_sym, IH. apply (conn_trans _ _ b); [exact Hs | apply conn_sym, H].
      - apply (conn_trans _ _ b); [exact (IH1 Hs) |].
        apply IH2. apply (conn_trans _ _ a); [exact Hs | exact H1]. }
    intro H. apply (Hk s x H), conn_refl.
  Qed.
End Conn.

(** ** Minimum spanning forests *)

Module MinForest (Import W : LawfulWeightSig).

  (** An equality on weights, from the order: [x] and [y] are equal when each
      is at most the other. *)
  #[local] Instance weight_dec : DecEq W.t :=
    dec_of_eqb (fun x y => leb x y && leb y x) (fun x y =>
      conj (fun H => match andb_prop _ _ H with conj H1 H2 => leb_antisym x y H1 H2 end)
           (fun E => match E with eq_refl =>
                       match leb_total x x with
                       | or_introl H | or_intror H => andb_true_intro (conj H H)
                       end end)).

  Section Min.
    Context {V : Type} `{dV : DecEq V}.

    #[local] Notation edge := (V * V * W.t)%type.

    (* equality on edges, from those on vertices and weights *)
    #[local] Instance edge_dec : DecEq edge.
    Proof. intros x y. repeat decide equality; apply dec_eq. Defined.

    (** The cost of a list of edges: the sum of their weights. *)
    Definition cost (es : list edge) : W.t := fold_right (fun e acc => add (wt e) acc) zero es.

    (** [msf E T]: [T] is a minimum spanning forest of [E]. *)
    Definition msf (E T : list edge) : Prop :=
      spanning E T /\ forall F, spanning E F -> leb (cost T) (cost F) = true.

    (** [promising E T]: [T] can be grown into a minimum spanning forest of
        [E]. It does not say that one exists: every spanning forest [F] has
        one that holds [T] and costs no more. *)
    Definition promising (E T : list edge) : Prop :=
      forall F, spanning E F -> exists F', spanning E F' /\ incl T F' /\ leb (cost F') (cost F) = true.

    Lemma leb_refl x : leb x x = true.
    Proof. destruct (leb_total x x); assumption. Qed.

    (** The order of the edges does not change the cost. *)
    Lemma cost_cons e l : cost (e :: l) = add (wt e) (cost l).
    Proof. reflexivity. Qed.

    Lemma cost_perm l l' : Permutation l l' -> cost l = cost l'.
    Proof.
      intro Hp. induction Hp as [| e l l' _ IH | e f l | l l' l'' _ IH1 _ IH2];
        rewrite ?cost_cons.
      - reflexivity.
      - rewrite IH. reflexivity.
      - rewrite !add_assoc, (add_comm (wt f) (wt e)). reflexivity.
      - congruence.
    Qed.

    Lemma promising_nil E : promising E [].
    Proof. intros F HF. exists F. split; [exact HF | split; [intros x [] | apply leb_refl]]. Qed.

    Lemma promising_perm E T T' : Permutation T T' -> promising E T -> promising E T'.
    Proof.
      intros Hp HT F HF. destruct (HT F HF) as (F' & HF' & Hi & Hc). exists F'.
      split; [exact HF' |]. split; [| exact Hc].
      intros x Hx. apply Hi, (Permutation_in _ (Permutation_sym Hp) Hx).
    Qed.

    (** The cut property. [c] splits the vertices in two. If [T] is
        promising, and none of its edges crosses the cut, then [e :: T] is
        promising too, for an edge [e] of [E] that crosses the cut, and that
        is at most as heavy as every edge of [E] that crosses it. *)
    Theorem cut_property (c : V -> bool) E T e :
      promising E T ->
      (forall t, In t T -> c (src t) = c (dst t)) ->
      In e E -> c (src e) <> c (dst e) ->
      (forall f, In f E -> c (src f) <> c (dst f) -> leb (wt e) (wt f) = true) ->
      promising E (e :: T).
    Proof.
      intros HT HcT HeE Hce Hmin F HF.
      destruct (HT F HF) as (F' & (HiF' & HfF' & HsF') & HTF' & HcF').
      destruct (in_dec dec_eq e F') as [HeF' | HeF'].
      { (* [e] is there already *)
        exists F'. split; [split; [exact HiF' | split; assumption] |].
        split; [intros x [<- | Hx]; [exact HeF' | exact (HTF' _ Hx)] | exact HcF']. }
      (* the edges of [F'] that cross the cut, and those that do not *)
      set (cross := fun f : edge => negb (Bool.eqb (c (src f)) (c (dst f)))).
      set (D := filter cross F'). set (L := filter (fun f => negb (cross f)) F').
      assert (HL : forall f, In f L -> c (src f) = c (dst f)).
      { intros f Hf. unfold L, cross in Hf. apply filter_In in Hf.
        destruct Hf as [_ Hf]. rewrite negb_involutive in Hf. apply eqb_prop, Hf. }
      assert (HD : forall f, In f D -> In f F' /\ c (src f) <> c (dst f)).
      { intros f Hf. unfold D, cross in Hf. apply filter_In in Hf. destruct Hf as [Hf Hx].
        split; [exact Hf |]. intro E'. rewrite E', eqb_reflx in Hx. discriminate. }
      assert (HDL : incl F' (D ++ L)).
      { intros f Hf. apply in_or_app. unfold D, L.
        destruct (cross f) eqn:Hx; [left | right]; apply filter_In; rewrite ?Hx; auto. }
      assert (HDL' : incl (D ++ L) F').
      { intros f Hf. apply in_app_or in Hf. unfold D, L in Hf.
        destruct Hf as [Hf | Hf]; apply filter_In in Hf; apply Hf. }
      (* [F'] joins the ends of [e], but its edges that do not cross do not *)
      assert (Hj : conn (D ++ L) (src e) (dst e)).
      { apply (conn_incl F' _ HDL), HsF', conn_edge, HeE. }
      assert (Hnj : ~ conn L (src e) (dst e)) by (intro H'; exact (Hce (conn_cut c L HL _ _ H'))).
      destruct (exchange D L _ _ Hj Hnj) as (d & M0 & HdD & HiM0 & HdM0 & Hway).
      destruct (HD d HdD) as [HdF' Hcd].
      destruct (in_split d F' HdF') as (F1 & F2 & EF').
      set (M := F1 ++ F2).
      assert (HMF' : incl M F').
      { intros x Hx. rewrite EF'. apply in_app_or in Hx. apply in_or_app.
        destruct Hx; [left | right; right]; assumption. }
      assert (HnF' : NoDup F') by apply HfF'.
      assert (HM0M : incl M0 M).
      { intros x Hx. assert (Hx' : In x F') by exact (HDL' _ (HiM0 _ Hx)).
        rewrite EF' in Hx'. apply in_app_or in Hx'. apply in_or_app.
        destruct Hx' as [H1 | [<- | H2]]; [left; exact H1 | contradiction | right; exact H2]. }
      assert (Hbr : ~ conn M (src d) (dst d)).
      { apply (proj2 HfF' F1 d F2 EF'). }
      assert (HnM : ~ conn M (src e) (dst e)).
      { intro H'. apply Hbr.
        destruct Hway as [[H1 H2] | [H1 H2]]; apply (conn_incl _ _ HM0M) in H1, H2.
        - apply (conn_trans _ _ (src e)); [apply conn_sym, H1 |].
          apply (conn_trans _ _ (dst e)); [exact H' | apply conn_sym, H2].
        - apply (conn_trans _ _ (dst e)); [exact H2 |].
          apply (conn_trans _ _ (src e)); [apply conn_sym, H' | exact H1]. }
      assert (HpF' : Permutation F' (d :: M)) by (rewrite EF'; apply Permutation_sym, Permutation_middle).
      exists (e :: M). split; [split; [| split] |].
      - intros x [<- | Hx]; [exact HeE | exact (HiF' _ (HMF' _ Hx))].
      - apply forest_cons; [| exact HnM].
        apply (forest_incl F'); [exact HfF' | rewrite EF' in HnF'; exact (NoDup_remove_1 _ _ _ HnF') | exact HMF'].
      - intros x y Hxy. apply (conn_sub F'); [| exact (HsF' _ _ Hxy)].
        intros f Hf. rewrite EF' in Hf. apply in_app_or in Hf.
        assert (HiM : incl M (e :: M)) by (intros z Hz; right; exact Hz).
        assert (He' : conn (e :: M) (src e) (dst e)) by (apply conn_edge; left; reflexivity).
        destruct Hf as [Hf | [<- | Hf]];
          [apply conn_edge; right; apply in_or_app; left; exact Hf | | apply conn_edge; right; apply in_or_app; right; exact Hf].
        destruct Hway as [[H1 H2] | [H1 H2]]; apply (conn_incl _ _ HM0M), (conn_incl _ _ HiM) in H1, H2.
        + apply (conn_trans _ _ (src e)); [apply conn_sym, H1 |].
          apply (conn_trans _ _ (dst e)); [exact He' | apply conn_sym, H2].
        + apply (conn_trans _ _ (dst e)); [exact H2 |].
          apply (conn_trans _ _ (src e)); [apply conn_sym, He' | exact H1].
      - split.
        + intros x [<- | Hx]; [left; reflexivity |]. right.
          assert (Hx' : In x F') by exact (HTF' _ Hx).
          rewrite EF' in Hx'. apply in_app_or in Hx'. apply in_or_app.
          destruct Hx' as [H1 | [<- | H2]]; [left; exact H1 | | right; exact H2].
          exfalso. exact (Hcd (HcT _ Hx)).
        + rewrite (cost_perm _ _ HpF'), cost_cons in HcF'. rewrite cost_cons.
          apply (leb_trans _ (add (wt d) (cost M))); [| exact HcF'].
          apply add_leb_mono, Hmin; [exact (HiF' _ HdF') | exact Hcd].
    Qed.

    (** A promising spanning forest is a minimum one. *)
    Theorem promising_msf E T : spanning E T -> promising E T -> msf E T.
    Proof.
      intros HsT HT. split; [exact HsT |]. intros F HF.
      destruct (HT F HF) as (F' & (HiF' & HfF' & HsF') & HTF' & HcF').
      destruct HsT as (HiT & HfT & HcT).
      (* [F'] has no edge but those of [T] *)
      assert (HF'T : incl F' T).
      { intros f Hf. destruct (in_dec dec_eq f T) as [HfT' | HfT']; [exact HfT' |].
        exfalso. destruct (in_split f F' Hf) as (F1 & F2 & EF').
        apply (proj2 HfF' F1 f F2 EF'). apply (conn_incl T).
        - intros t Ht. assert (Ht' : In t F') by exact (HTF' _ Ht).
          rewrite EF' in Ht'. apply in_app_or in Ht'. apply in_or_app.
          destruct Ht' as [H1 | [<- | H2]]; [left; exact H1 | contradiction | right; exact H2].
        - apply HcT, conn_edge, HiF', Hf. }
      assert (Hp : Permutation T F').
      { apply NoDup_Permutation; [apply HfT | apply HfF' |].
        intro x. split; [apply HTF' | apply HF'T]. }
      rewrite (cost_perm _ _ Hp). exact HcF'.
    Qed.

    (** The minimum spanning forests all cost the same. *)
    Corollary msf_cost E T T' : msf E T -> msf E T' ->
      leb (cost T) (cost T') = true /\ leb (cost T') (cost T) = true.
    Proof. intros [HT HmT] [HT' HmT']. split; [apply HmT, HT' | apply HmT', HT]. Qed.

    Lemma msf_perm E T T' : Permutation T T' -> msf E T -> msf E T'.
    Proof.
      intros Hp [Hs Hm]. split; [exact (spanning_perm _ _ _ Hp Hs) |].
      intros F HF. rewrite <- (cost_perm _ _ Hp). apply Hm, HF.
    Qed.
  End Min.
End MinForest.
