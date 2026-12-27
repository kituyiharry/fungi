(** * Link-cut trees: the laws

    [LinkCutLaws] is a [LawfulDynForestOf] (DynForest.v), as [AdjForestLaws]
    is: [link], [cut] and [path_max] of LinkCut.v do what the interface
    says.

    - [rep f T] ([repr]): the links of the array are those from the node of
      each edge of [T] to the nodes of its ends ([half]); each vertex of an
      edge has a node, with no edge; each edge of [T] has a node, one only;
      [eidx] knows the node of each edge, from either end; and the free
      nodes are blank and linked to nothing.
    - [nconn_conn], [conn_nconn]: two vertices are joined in [T] if and only
      if their nodes are joined by the links. [walk_wpath]: a path of links
      from the node of [u] to that of [v], with no node twice, gives a path
      of edges of [T] from [u] to [v], with no edge twice, through the same
      edges. So [path_ok] (LinkCutPaths.v) gives [path_max_none] and
      [path_max_some].
    - [rep_link]: the new node of [e] is linked to nothing ([edge_node_ok]),
      so [hang] can link it to the node of one end; and to that of the
      other, as the ends of [e] are apart in [T]. [rep_cut]: in a forest,
      [e] is the only edge between its ends, so [eidx] gives its node; both
      of its links are taken out ([unhang_ok]), and the node, linked to
      nothing, is made blank ([good_reset]). *)

From Stdlib Require Import List Bool Arith Permutation Lia Relations.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.algo.span Require Import Forest DynForest LinkCutTree LinkCut LinkCutSplay LinkCutPaths.

Module LinkCutLaws (W : LawfulWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t) (A : PArraySig) <: LawfulDynForestOf W V.
  Include LinkCutPaths W V M A.

  (** **** What a forest holds *)

  (** [e] is between [x] and [y], one way or the other. *)
  Definition ends (x y : V.t) (e : edge) : Prop := (src e = x /\ dst e = y) \/ (dst e = x /\ src e = y).

  (** [i] is the node of the vertex [x]; of the edge [e]. *)
  Definition vnode (f : lct) (x : V.t) (i : nat) : Prop := M.find_opt x (verts f) = Some i.
  Definition enode (f : lct) (e : edge) (i : nat) : Prop := key (rd (nodes f) i) = Some e.

  (** [half f T i j]: [i] is the node of an edge of [T], [j] the node of one
      of its ends. *)
  Definition half (f : lct) (T : list edge) (i j : nat) : Prop :=
    exists e x, In e T /\ enode f e i /\ (x = src e \/ x = dst e) /\ vnode f x j.

  (** [rep f T]: the splay trees of [f] hold the forest in which each edge
      of [T] is a node, linked to the nodes of its ends; and the maps know
      the nodes. *)
  Record repr (f : lct) (T : list edge) : Prop := {
    rp_good : exists S, good (nodes f) S /\ forall i j, adj S i j <-> half f T i j \/ half f T j i;
    rp_vert : forall x i, vnode f x i -> i < A.length (nodes f) /\ key (rd (nodes f) i) = None;
    rp_vinj : forall x y i, vnode f x i -> vnode f y i -> x = y;
    rp_ekey : forall e i, enode f e i -> In e T;
    rp_einj : forall e i j, enode f e i -> enode f e j -> i = j;
    rp_has : forall e, In e T -> exists i, enode f e i;
    rp_eidx : forall x y i, M.find_opt y (inner (eidx f) x) = Some i <-> exists e, In e T /\ ends x y e /\ enode f e i;
    rp_ends : forall e, In e T -> (exists i, vnode f (src e) i) /\ (exists i, vnode f (dst e) i);
    rp_fnodup : NoDup (free f);
    rp_free : forall i, In i (free f) -> i < A.length (nodes f) /\ key (rd (nodes f) i) = None /\ forall x, ~ vnode f x i }.

  Definition rep : lct -> list edge -> Prop := repr.

  Lemma veq_dec (x y : V.t) : {x = y} + {x <> y}.
  Proof. exact (dec_of_eqb V.equal V.equal_spec x y). Qed.

  Lemma key_lt a i e : key (rd a i) = Some e -> i < A.length a.
  Proof.
    intro H. destruct (Nat.lt_ge_cases i (A.length a)) as [L | L]; [exact L |].
    unfold rd in H. rewrite A.get_out in H by exact L. discriminate.
  Qed.

  Lemma vnode_fun f x i j : vnode f x i -> vnode f x j -> i = j.
  Proof. unfold vnode. congruence. Qed.

  Lemma enode_fun f e e' i : enode f e i -> enode f e' i -> e = e'.
  Proof. unfold enode. congruence. Qed.

  (** A node is not both. *)
  Lemma vnode_enode f T x e i : rep f T -> vnode f x i -> ~ enode f e i.
  Proof. intros R Hv He. destruct (rp_vert _ _ R x i Hv) as [_ K]. unfold enode in He. congruence. Qed.

  (** **** The edges *)

  Lemma collect_eq a k acc : collect a k acc = flat_map (fun i => kl (rd a i)) (seq 0 k) ++ acc.
  Proof.
    revert acc. induction k as [| k IH]; intro acc; [reflexivity |]. cbn [collect]. rewrite IH, seq_S, flat_map_app, <- app_assoc.
    cbn [flat_map Nat.add]. f_equal. unfold kl. destruct (key (rd a k)); reflexivity.
  Qed.

  Lemma in_keys a xs e : In e (flat_map (fun i => kl (rd a i)) xs) <-> exists i, In i xs /\ key (rd a i) = Some e.
  Proof.
    rewrite in_flat_map. unfold kl. split.
    - intros (i & Hi & H). destruct (key (rd a i)) as [e' |] eqn:E; [| destruct H].
      destruct H as [<- | []]. exists i. auto.
    - intros (i & Hi & H). exists i. rewrite H. split; [exact Hi | left; reflexivity].
  Qed.

  Lemma nodup_keys a xs : NoDup xs ->
    (forall i j e, In i xs -> In j xs -> key (rd a i) = Some e -> key (rd a j) = Some e -> i = j) ->
    NoDup (flat_map (fun i => kl (rd a i)) xs).
  Proof.
    induction xs as [| x xs IH]; intros Hn Hinj; [constructor |]. apply NoDup_cons_iff in Hn. destruct Hn as [Hx Hn].
    cbn [flat_map]. apply nodup_app_intro.
    - unfold kl. destruct (key (rd a x)); repeat constructor. intros [].
    - apply IH; [exact Hn |]. intros i j e Hi Hj. apply Hinj; right; assumption.
    - intros e He H. unfold kl in He. destruct (key (rd a x)) as [e' |] eqn:E; [| destruct He].
      destruct He as [<- | []]. apply in_keys in H. destruct H as (j & Hj & Ej).
      apply Hx. rewrite (Hinj x j e' (or_introl eq_refl) (or_intror Hj) E Ej). exact Hj.
  Qed.

  Theorem edges_perm : forall f T, rep f T -> forest T -> Permutation (edges f) T.
  Proof.
    intros f T R [HnT _]. unfold edges. rewrite collect_eq, app_nil_r. apply NoDup_Permutation; [| exact HnT |].
    - apply nodup_keys; [apply seq_NoDup |]. intros i j e _ _ Hi Hj. exact (rp_einj _ _ R e i j Hi Hj).
    - intro e. rewrite in_keys. split.
      + intros (i & _ & H). exact (rp_ekey _ _ R e i H).
      + intro H. destruct (rp_has _ _ R e H) as [i Hi]. exists i. split; [| exact Hi].
        apply in_seq. pose proof (key_lt _ _ _ Hi). lia.
  Qed.

  Theorem touches_spec : forall f T v, rep f T -> forest T ->
    touches v f = true <-> exists e, In e T /\ (src e = v \/ dst e = v).
  Proof.
    intros f T v R _. unfold touches. destruct (M.bindings (inner (eidx f) v)) as [| [k i] bs] eqn:Eb; split.
    - discriminate.
    - intros (e & He & Hv). destruct (rp_has _ _ R e He) as [i Hi].
      assert (Hf : exists y, M.find_opt y (inner (eidx f) v) = Some i).
      { destruct Hv as [Hv | Hv]; [exists (dst e) | exists (src e)]; apply (rp_eidx _ _ R); exists e;
          (split; [exact He | split; [unfold ends; auto | exact Hi]]). }
      destruct Hf as [y Hy]. apply M.bindings_spec in Hy. rewrite Eb in Hy. destruct Hy.
    - intros _. assert (H : In (k, i) (M.bindings (inner (eidx f) v))) by (rewrite Eb; left; reflexivity).
      apply M.bindings_spec, (rp_eidx _ _ R) in H. destruct H as (e & He & [[H1 _] | [H1 _]] & _);
        exists e; auto.
    - reflexivity.
  Qed.

  Theorem joins_spec : forall f T u v, rep f T -> forest T ->
    joins u v f = true <-> exists e, In e T /\ ((src e = u /\ dst e = v) \/ (src e = v /\ dst e = u)).
  Proof.
    intros f T u v R _. unfold joins. destruct (M.find_opt v (inner (eidx f) u)) as [i |] eqn:E; split.
    - intros _. apply (rp_eidx _ _ R) in E. destruct E as (e & He & [[H1 H2] | [H1 H2]] & _); exists e; auto.
    - reflexivity.
    - discriminate.
    - intros (e & He & H). destruct (rp_has _ _ R e He) as [i Hi].
      assert (E' : M.find_opt v (inner (eidx f) u) = Some i).
      { apply (rp_eidx _ _ R). exists e. split; [exact He | split; [| exact Hi]]. unfold ends. tauto. }
      congruence.
  Qed.

  (** **** The empty forest *)

  Lemma rd_empty i : rd A.empty i = blank.
  Proof. unfold rd. apply A.get_out. rewrite A.length_empty. lia. Qed.

  Lemma inner_empty x : inner M.empty x = M.empty.
  Proof. unfold inner. rewrite M.find_empty. reflexivity. Qed.

  Theorem rep_empty : rep empty [].
  Proof.
    split.
    - exists []. split.
      + split; try (intros; contradiction); [constructor | intros i Hi; cbn in Hi; rewrite A.length_empty in Hi; lia |].
        intro i. constructor. intros j [].
      + intros i j. unfold adj, half. split; [intros [[] | []] |]. intros [(e & _ & [] & _) | (e & _ & [] & _)].
    - intros x i H. unfold vnode in H. cbn in H. rewrite M.find_empty in H. discriminate.
    - intros x y i H. unfold vnode in H. cbn in H. rewrite M.find_empty in H. discriminate.
    - intros e i H. unfold enode in H. cbn in H. rewrite rd_empty in H. discriminate.
    - intros e i j H. unfold enode in H. cbn in H. rewrite rd_empty in H. discriminate.
    - intros e [].
    - intros x y i. cbn. rewrite inner_empty, M.find_empty. split; [discriminate | intros (e & [] & _)].
    - intros e [].
    - constructor.
    - intros i [].
  Qed.
  (** **** Paths of nodes and of edges *)

  Definition hchar f T S : Prop := forall i j, adj S i j <-> half f T i j \/ half f T j i.

  Lemma step_adj S i j : step (ledges S) i j -> adj S i j.
  Proof. intros [[] H]. left. apply in_ledges, H. Qed.

  (** A node of [x]: its vertex, or the node of an edge from [x]. *)
  Definition nv f T i x : Prop := vnode f x i \/ exists e, In e T /\ enode f e i /\ x = src e.

  (** The forest of nodes joins what [T] joins. *)
  Lemma nconn_conn f T S : rep f T -> hchar f T S -> forall i j x y, nconn S i j -> nv f T i x -> nv f T j y -> conn T x y.
  Proof.
    intros R Hc i j x y H. apply clos_rst_rst1n in H. revert x. induction H as [i | i k j Hik _ IH]; intros x Hx Hy.
    - destruct Hx as [Hx | (e & He & Ee & ->)], Hy as [Hy | (e' & He' & Ee' & ->)].
      + rewrite (rp_vinj _ _ R x y i Hx Hy). apply conn_refl.
      + exfalso. exact (vnode_enode _ _ _ _ _ R Hx Ee').
      + exfalso. exact (vnode_enode _ _ _ _ _ R Hy Ee).
      + rewrite (enode_fun _ _ _ _ Ee Ee'). apply conn_refl.
    - assert (Ha : adj S i k) by (destruct Hik as [Hik | Hik]; [exact (step_adj _ _ _ Hik) | apply adj_sym, step_adj, Hik]).
      apply Hc in Ha. destruct Ha as [(e & x' & He & Ee & Hx' & Vk) | (e & x' & He & Ee & Hx' & Vi)].
      + assert (Ex : x = src e).
        { destruct Hx as [Hx | (e0 & _ & E0 & ->)]; [exfalso; exact (vnode_enode _ _ _ _ _ R Hx Ee) |].
          rewrite (enode_fun _ _ _ _ E0 Ee). reflexivity. }
        apply (conn_trans _ _ x'); [| apply IH; [left; exact Vk | exact Hy]].
        subst x. destruct Hx' as [-> | ->]; [apply conn_refl | apply conn_edge, He].
      + assert (Ex : x = x').
        { destruct Hx as [Hx | (e0 & _ & E0 & _)]; [exact (rp_vinj _ _ R x x' i Hx Vi) |].
          exfalso. exact (vnode_enode _ _ _ _ _ R Vi E0). }
        subst x. apply (conn_trans _ _ (src e)); [| apply IH; [right; exists e; auto | exact Hy]].
        destruct Hx' as [-> | ->]; [apply conn_refl | apply conn_sym, conn_edge, He].
  Qed.

  (** [T] joins what the forest of nodes joins. *)
  Lemma conn_nconn f T S : rep f T -> hchar f T S -> forall u v, conn T u v ->
    u = v \/ exists iu iv, vnode f u iu /\ vnode f v iv /\ nconn S iu iv.
  Proof.
    intros R Hc u v H. apply clos_rst_rst1n in H. induction H as [u | u y v Huy _ IH]; [left; reflexivity |].
    assert (He : exists e, In e T /\ ((src e = u /\ dst e = y) \/ (src e = y /\ dst e = u))).
    { destruct Huy as [[w H] | [w H]];
        [exists (u, y, w); split; [exact H | cbn; auto] | exists (y, u, w); split; [exact H | cbn; auto]]. }
    destruct He as (e & He & Hends). destruct (rp_ends _ _ R e He) as [[i1 V1] [i2 V2]].
    destruct (rp_has _ _ R e He) as [k Ek].
    assert (N12 : nconn S i1 i2).
    { apply (conn_trans _ _ k); [apply conn_sym | ]; apply adj_nconn, Hc; left; exists e;
        [exists (src e) | exists (dst e)]; auto. }
    assert (Nuy : exists iu iy, vnode f u iu /\ vnode f y iy /\ nconn S iu iy).
    { destruct Hends as [[E1 E2] | [E1 E2]]; rewrite <- E1, <- E2.
      - exists i1, i2. split; [exact V1 | split; [exact V2 | exact N12]].
      - exists i2, i1. split; [exact V2 | split; [exact V1 | apply conn_sym, N12]]. }
    destruct Nuy as (iu & iy & Vu & Vy & Nuy). right. destruct IH as [<- | (iy' & iv & Vy' & Vv & N)].
    - exists iu, iy. auto.
    - rewrite (vnode_fun _ _ _ _ Vy' Vy) in N. exists iu, iv. split; [exact Vu | split; [exact Vv |]].
      exact (conn_trans _ _ _ _ Nuy N).
  Qed.

  Lemma isolated_nconn S i j : (forall k, ~ adj S i k) -> nconn S i j -> i = j.
  Proof.
    intros Hi H. apply clos_rst_rst1n in H. destruct H as [| k j Hik _]; [reflexivity |].
    exfalso. apply (Hi k). destruct Hik as [Hik | Hik]; [exact (step_adj _ _ _ Hik) | apply adj_sym, step_adj, Hik].
  Qed.

  (** A walk from a vertex to a vertex: the edges of its nodes, a path. *)
  Lemma walk_wpath f T S : rep f T -> hchar f T S -> forall n ns i j x y, length ns <= n -> NoDup (i :: ns) ->
    vnode f x i -> walk S i ns j -> vnode f y j -> wpath x (flat_map (fun k => kl (rd (nodes f) k)) ns) y.
  Proof.
    intros R Hc n. induction n as [| n IH]; intros ns i j x y Hl Hn Vx W Vy.
    { destruct ns; [| cbn in Hl; lia]. cbn in W |- *. subst j. exact (rp_vinj _ _ R x y i Vx Vy). }
    destruct ns as [| k ns]; [cbn in W |- *; subst j; exact (rp_vinj _ _ R x y i Vx Vy) |].
    destruct W as [Hik W]. apply Hc in Hik.
    destruct Hik as [(e & x' & _ & Ee & _ & _) | (e & x' & He & Ee & Hx' & Vi)]; [exfalso; exact (vnode_enode _ _ _ _ _ R Vx Ee) |].
    rewrite <- (rp_vinj _ _ R x x' i Vx Vi) in Hx'.
    destruct ns as [| i2 ns]; [cbn in W; subst j; exfalso; exact (vnode_enode _ _ _ _ _ R Vy Ee) |].
    destruct W as [Hk2 W]. apply Hc in Hk2.
    destruct Hk2 as [(e2 & x2 & _ & E2 & Hx2 & V2) | (e2 & x2 & _ & _ & _ & Vk)]; [| exfalso; exact (vnode_enode _ _ _ _ _ R Vk Ee)].
    rewrite (enode_fun _ _ _ _ E2 Ee) in Hx2.
    assert (Nx : x2 <> x).
    { intros ->. apply NoDup_cons_iff in Hn. apply (proj1 Hn). rewrite (vnode_fun _ _ _ _ Vx V2). right. left. reflexivity. }
    assert (Hrest : wpath x2 (flat_map (fun k => kl (rd (nodes f) k)) ns) y).
    { apply (IH ns i2 j x2 y); [cbn in Hl; lia | | exact V2 | exact W | exact Vy].
      apply NoDup_cons_iff in Hn. destruct Hn as [_ Hn]. apply NoDup_cons_iff in Hn. exact (proj2 Hn). }
    cbn [flat_map]. unfold kl at 1 2. rewrite Ee, (proj2 (rp_vert _ _ R x2 i2 V2)). cbn [app].
    destruct Hx' as [Ex | Ex], Hx2 as [E2' | E2']; subst.
    - contradiction.
    - left. split; [reflexivity | exact Hrest].
    - right. split; [reflexivity | exact Hrest].
    - contradiction.
  Qed.

  (** **** The heaviest edge of a path *)

  Lemma rep_nodes f T S a' S' : rep f T -> hchar f T S -> kept (nodes f) a' -> good a' S' ->
    (forall i j, adj S' i j <-> adj S i j) -> rep (Lct a' (verts f) (eidx f) (free f)) T.
  Proof.
    intros R Hc [L K] G' A'.
    assert (Ee : forall e i, enode (Lct a' (verts f) (eidx f) (free f)) e i <-> enode f e i)
      by (intros e i; unfold enode; cbn [nodes]; rewrite K; reflexivity).
    assert (Ev : forall x i, vnode (Lct a' (verts f) (eidx f) (free f)) x i <-> vnode f x i) by reflexivity.
    assert (Eh : forall i j, half (Lct a' (verts f) (eidx f) (free f)) T i j <-> half f T i j).
    { intros i j. unfold half. split; intros (e & x & H1 & H2 & H3 & H4); exists e, x; (split; [exact H1 |]);
        (split; [apply Ee, H2 | split; [exact H3 | exact H4]]). }
    split.
    - exists S'. split; [exact G' |]. intros i j. rewrite A', (Hc i j), !Eh. reflexivity.
    - intros x i Hv. cbn [nodes]. rewrite L, K. exact (rp_vert _ _ R x i Hv).
    - exact (rp_vinj _ _ R).
    - intros e i H. apply Ee in H. exact (rp_ekey _ _ R e i H).
    - intros e i j Hi Hj. apply Ee in Hi, Hj. exact (rp_einj _ _ R e i j Hi Hj).
    - intros e He. destruct (rp_has _ _ R e He) as [i Hi]. exists i. apply Ee, Hi.
    - intros x y i. cbn [eidx]. rewrite (rp_eidx _ _ R). split; intros (e & H1 & H2 & H3); exists e; (split; [exact H1 | split; [exact H2 | apply Ee, H3]]).
    - exact (rp_ends _ _ R).
    - exact (rp_fnodup _ _ R).
    - intros i Hi. cbn [nodes free]. rewrite L, K. exact (rp_free _ _ R i Hi).
  Qed.

  Theorem rep_path_max : forall f T u v, rep f T -> forest T -> rep (snd (path_max u v f)) T.
  Proof.
    intros f T u v R _. unfold path_max. destruct (V.equal u v); [exact R |].
    destruct (M.find_opt u (verts f)) as [iu |] eqn:Eu; [| exact R].
    destruct (M.find_opt v (verts f)) as [iv |] eqn:Ev; [| exact R]. cbn [snd].
    destruct (rp_good _ _ R) as (S & G & Hc).
    destruct (path_ok (nodes f) S iu iv G (proj1 (rp_vert _ _ R u iu Eu)) (proj1 (rp_vert _ _ R v iv Ev)))
      as (S' & G' & A' & K' & _ & _).
    exact (rep_nodes f T S _ S' R Hc K' G' A').
  Qed.

  Theorem path_max_none : forall f T u v, rep f T -> forest T -> u <> v -> fst (path_max u v f) = None -> ~ conn T u v.
  Proof.
    intros f T u v R _ Huv. destruct (rp_good _ _ R) as (S & G & Hc).
    assert (Hcn : conn T u v -> exists iu iv, vnode f u iu /\ vnode f v iv /\ nconn S iu iv)
      by (intro H; destruct (conn_nconn f T S R Hc u v H) as [E | H']; [contradiction | exact H']).
    unfold path_max. destruct (V.equal u v) eqn:Eq; [apply V.equal_spec in Eq; contradiction |].
    destruct (M.find_opt u (verts f)) as [iu |] eqn:Eu;
      [| intros _ H; destruct (Hcn H) as (iu & iv & Vu & _); unfold vnode in Vu; congruence].
    destruct (M.find_opt v (verts f)) as [iv |] eqn:Ev;
      [| intros _ H; destruct (Hcn H) as (iu' & iv & _ & Vv & _); unfold vnode in Vv; congruence].
    cbn [fst].
    destruct (path_ok (nodes f) S iu iv G (proj1 (rp_vert _ _ R u iu Eu)) (proj1 (rp_vert _ _ R v iv Ev)))
      as (S' & G' & A' & K' & Hsome & Hnone).
    destruct (Nat.eqb_spec (fst (find_root (evert (nodes f) iu) iv)) iu) as [E | N].
    - intro Ha. destruct (Hsome E) as (ns & W & _ & Gs). rewrite Ha in Gs. cbn [agg_ok] in Gs.
      exfalso. destruct ns as [| k ns].
      + cbn in W. subst iv. apply Huv. exact (rp_vinj _ _ R u v iu Eu Ev).
      + destruct W as [Hk _]. apply Hc in Hk.
        destruct Hk as [(e & x & _ & Ee & _ & _) | (e & x & _ & Ee & _ & _)];
          [exact (vnode_enode _ _ _ _ _ R Eu Ee) |].
        cbn [flat_map] in Gs. apply app_eq_nil in Gs. destruct Gs as [_ Gs]. apply app_eq_nil in Gs.
        destruct Gs as [Gs _]. unfold kl in Gs. unfold enode in Ee. rewrite Ee in Gs. discriminate.
    - intros _ H. destruct (Hcn H) as (iu' & iv' & Vu & Vv & Nc).
      rewrite (vnode_fun _ _ _ _ Vu Eu), (vnode_fun _ _ _ _ Vv Ev) in Nc. exact (Hnone N Nc).
  Qed.

  Theorem path_max_some : forall f T u v e, rep f T -> forest T -> fst (path_max u v f) = Some e ->
    exists p, incl p T /\ NoDup p /\ wpath u p v /\ In e p /\ forall x, In x p -> W.leb (wt x) (wt e) = true.
  Proof.
    intros f T u v e R _. destruct (rp_good _ _ R) as (S & G & Hc).
    unfold path_max. destruct (V.equal u v); [discriminate |].
    destruct (M.find_opt u (verts f)) as [iu |] eqn:Eu; [| discriminate].
    destruct (M.find_opt v (verts f)) as [iv |] eqn:Ev; [| discriminate]. cbn [fst].
    destruct (path_ok (nodes f) S iu iv G (proj1 (rp_vert _ _ R u iu Eu)) (proj1 (rp_vert _ _ R v iv Ev)))
      as (S' & G' & A' & K' & Hsome & _).
    destruct (Nat.eqb_spec (fst (find_root (evert (nodes f) iu) iv)) iu) as [E | N]; [| discriminate].
    intro Ha. destruct (Hsome E) as (ns & W & Hn & Gs). rewrite Ha in Gs. destruct Gs as [Hin Hle].
    cbn [flat_map] in Hin, Hle.
    assert (Ku : kl (rd (nodes f) iu) = []) by (unfold kl; rewrite (proj2 (rp_vert _ _ R u iu Eu)); reflexivity).
    rewrite Ku in Hin, Hle. cbn [app] in Hin, Hle. set (p := flat_map (fun i => kl (rd (nodes f) i)) ns) in *.
    exists p. split; [| split; [| split; [| split; [exact Hin | exact Hle]]]].
    - intros x Hx. apply in_keys in Hx. destruct Hx as (i & _ & Hi). exact (rp_ekey _ _ R x i Hi).
    - apply nodup_keys; [exact (proj2 (proj1 (NoDup_cons_iff _ _) Hn)) |].
      intros i j x _ _ Hi Hj. exact (rp_einj _ _ R x i j Hi Hj).
    - exact (walk_wpath f T S R Hc (length ns) ns iu iv u v (le_n _) Hn Eu W Ev).
  Qed.
  (** **** New nodes *)

  Lemma rd_push_eq a n0 : rd (A.push a n0) (A.length a) = n0.
  Proof. apply A.get_push_eq. Qed.

  Lemma rd_push_neq a n0 i : i <> A.length a -> rd (A.push a n0) i = rd a i.
  Proof. intro H. apply A.get_push_neq, H. Qed.

  (** A node on its own. *)
  Definition fresh (n0 : node) : Prop :=
    par n0 = None /\ lc n0 = None /\ rc n0 = None /\ rev n0 = false /\ agg_ok (agg n0) (kl n0).

  Lemma fresh_blank : fresh blank.
  Proof. repeat split. Qed.

  Lemma enc_single a i n0 : fresh n0 -> rd a i = n0 -> i < A.length a -> enc a (Br Lf i false Lf) None.
  Proof.
    intros (H1 & H2 & H3 & H4 & H5) E Hi. cbn [enc]. rewrite E. split; [exact Hi |].
    do 4 (split; [assumption |]). split; [| split; exact I].
    rewrite keys_br. cbn [keys ids flat_map app]. rewrite app_nil_r, E. exact H5.
  Qed.

  Lemma sids_snoc (S : list sp) (x : sp) : sids (S ++ [x]) = sids S ++ ids (fst x).
  Proof. unfold sids. rewrite flat_map_app. cbn. rewrite app_nil_r. reflexivity. Qed.

  Lemma links_snoc (S : list sp) i : links (S ++ [(Br Lf i false Lf, None)]) = links S.
  Proof. unfold links. rewrite flat_map_app. cbn. rewrite !app_nil_r. reflexivity. Qed.

  Lemma good_push a S n0 : good a S -> fresh n0 ->
    good (A.push a n0) (S ++ [(Br Lf (A.length a) false Lf, None)]).
  Proof.
    intros G Hf. pose proof (links_snoc S (A.length a)) as El.
    assert (Hs : sids (S ++ [(Br Lf (A.length a) false Lf, None)]) = sids S ++ [A.length a]) by (rewrite sids_snoc; reflexivity).
    split.
    - intros t p H. apply in_app_or in H. destruct H as [H | [E | []]].
      + apply (enc_frame a); [| rewrite A.length_push; lia | exact (g_enc _ _ G _ _ H)].
        intros i Hi. apply rd_push_neq. intros ->. pose proof (enc_bound _ _ _ _ (g_enc _ _ G _ _ H) Hi). lia.
      + injection E as <- <-. apply (enc_single _ _ n0 Hf); [apply rd_push_eq | rewrite A.length_push; lia].
    - rewrite Hs. apply nodup_app_intro; [exact (g_nodup _ _ G) | repeat constructor; intros [] |].
      intros i Hi [<- | []]. pose proof (sids_bound _ _ _ G Hi). lia.
    - intros i Hi. rewrite Hs. rewrite A.length_push in Hi. apply in_or_app.
      destruct (Nat.eq_dec i (A.length a)) as [-> | N]; [right; left; reflexivity | left; apply (g_cover _ _ G); lia].
    - intros t z H. apply in_app_or in H. destruct H as [H | [E | []]]; [| discriminate].
      destruct (g_pp _ _ G t z H) as [H1 H2]. split; [rewrite Hs; apply in_or_app; left; exact H1 | exact H2].
    - intro i. apply (acc_sub (up S)); [| apply (g_acc _ _ G)]. intros j k H. unfold up in *. rewrite El in H. exact H.
  Qed.

  (** A node that is not linked is a splay tree of its own. *)
  Lemma isolated_entry a S i : good a S -> i < A.length a -> (forall j, ~ adj S i j) ->
    exists b R, Permutation S ((Br Lf i b Lf, None) :: R).
  Proof.
    intros G Hi Hiso. apply (g_cover _ _ G), in_sids in Hi. destruct Hi as (t & p & H & Hi).
    assert (Hp : incl (pairs (ord t) p) (links S)) by (intros [n m] Hnm; apply in_links; exists t, p; auto).
    apply in_ord in Hi. destruct (ord t) as [| h rest] eqn:Eo; [destruct Hi |].
    assert (Hc : incl (chain h rest) (links S)) by (intros ij Hij; apply Hp; destruct p; cbn [pairs]; [right |]; exact Hij).
    assert (Er : rest = []).
    { destruct rest as [| k rest]; [reflexivity | exfalso]. destruct Hi as [<- | Hi].
      - apply (Hiso k). right. apply Hc. left. reflexivity.
      - apply in_split in Hi. destruct Hi as (s1 & s2 & Es).
        assert (Hin : In (i, last (h :: s1) h) (chain h (k :: rest))).
        { apply in_chain. rewrite Es. exists (removelast (h :: s1)), s2.
          rewrite app_comm_cons, (app_removelast_last h (l := h :: s1)) at 1 by discriminate.
          rewrite <- app_assoc. reflexivity. }
        exact (Hiso _ (or_introl (Hc _ Hin))). }
    subst rest. destruct Hi as [<- | []].
    assert (Ep : p = None).
    { destruct p as [z |]; [exfalso; apply (Hiso z); left; apply Hp; left; reflexivity | reflexivity]. }
    subst p. destruct (ord_single t h Eo) as [b ->]. apply in_split in H. destruct H as (S1 & S2 & ->).
    exists b, (S1 ++ S2). apply Permutation_sym, Permutation_middle.
  Qed.

  (** A node on its own, written over: the same forest. *)
  Lemma good_reset a S i n0 : good a S -> i < A.length a -> (forall j, ~ adj S i j) -> fresh n0 ->
    exists S', good (A.set a i n0) S' /\ forall j k, adj S' j k <-> adj S j k.
  Proof.
    intros G Hi Hiso Hf. destruct (isolated_entry _ _ _ G Hi Hiso) as (b & R & P).
    pose proof (good_perm _ _ _ P G) as G1.
    assert (Hout : forall j, In j (sids R) -> j <> i)
      by (intros j Hj ->; exact (good_apart _ _ _ _ i G1 (in_br_x _ _ _ _) Hj)).
    exists ((Br Lf i false Lf, None) :: R).
    assert (El : links ((Br Lf i false Lf, None) :: R) = links ((Br Lf i b Lf, None) :: R))
      by (rewrite !links_cons, !ord_one; reflexivity).
    split.
    - split.
      + intros t p [E | H].
        * injection E as <- <-. apply (enc_single _ _ n0 Hf); [apply rd_set_eq, Hi | rewrite length_set; exact Hi].
        * apply (enc_frame a); [| rewrite length_set; lia | apply (g_enc _ _ G1); right; exact H].
          intros j Hj. apply rd_set_neq. intro E. apply (Hout j); [apply in_sids; exists t, p; auto | symmetry; exact E].
      + exact (g_nodup _ _ G1).
      + intros j Hj. rewrite length_set in Hj. exact (g_cover _ _ G1 j Hj).
      + intros t z [E | H]; [discriminate | exact (g_pp _ _ G1 t z (or_intror H))].
      + intro j. apply (acc_sub (up ((Br Lf i b Lf, None) :: R))); [| apply (g_acc _ _ G1)].
        intros k m H. unfold up in *. rewrite El in H. exact H.
    - intros j k. unfold adj at 1. rewrite El. fold (adj ((Br Lf i b Lf, None) :: R) j k).
      symmetry. apply adj_perm, links_perm, P.
  Qed.

  (** **** The maps *)

  Lemma inner_put_eq m x y i : inner (put x y i m) x = M.add y i (inner m x).
  Proof. unfold put, inner at 1. rewrite M.find_add_eq. reflexivity. Qed.

  Lemma inner_put_neq m x x' y i : x' <> x -> inner (put x y i m) x' = inner m x'.
  Proof. intro H. unfold put, inner at 1. rewrite M.find_add_neq by exact H. reflexivity. Qed.

  Lemma inner_unput_eq m x y : inner (unput x y m) x = M.remove y (inner m x).
  Proof. unfold unput, inner at 1. rewrite M.find_add_eq. reflexivity. Qed.

  Lemma inner_unput_neq m x x' y : x' <> x -> inner (unput x y m) x' = inner m x'.
  Proof. intro H. unfold unput, inner at 1. rewrite M.find_add_neq by exact H. reflexivity. Qed.

  (** **** Vertices *)

  Lemma vertex_ok f T x : rep f T ->
    rep (snd (vertex x f)) T /\ vnode (snd (vertex x f)) x (fst (vertex x f)) /\
    (forall y j, vnode f y j -> vnode (snd (vertex x f)) y j) /\
    eidx (snd (vertex x f)) = eidx f /\ free (snd (vertex x f)) = free f /\
    A.length (nodes f) <= A.length (nodes (snd (vertex x f))) /\
    (forall i, i < A.length (nodes f) -> rd (nodes (snd (vertex x f))) i = rd (nodes f) i).
  Proof.
    intro R. unfold vertex. destruct (M.find_opt x (verts f)) as [i |] eqn:E.
    { cbn [fst snd]. split; [exact R | split; [exact E | split; [auto | split; [reflexivity | split; [reflexivity | split; [lia | auto]]]]]]. }
    cbn [fst snd]. set (n := A.length (nodes f)). set (f' := Lct (A.push (nodes f) blank) (M.add x n (verts f)) (eidx f) (free f)).
    assert (Vf : forall y j, vnode f' y j <-> (y = x /\ j = n) \/ vnode f y j).
    { intros y j. unfold vnode. cbn [verts f']. destruct (veq_dec y x) as [-> | N].
      - rewrite M.find_add_eq, E. split; [intro H; injection H as <-; left; auto | intros [[_ <-] | H]; [reflexivity | discriminate]].
      - rewrite M.find_add_neq by exact N. split; [intro H; right; exact H | intros [[H _] | H]; [contradiction | exact H]]. }
    assert (Vlt : forall y j, vnode f y j -> j < n) by (intros y j H; exact (proj1 (rp_vert _ _ R y j H))).
    assert (Rd : forall i, i < n -> rd (nodes f') i = rd (nodes f) i) by (intros i Hi; apply rd_push_neq; lia).
    assert (Ef : forall e i, enode f' e i <-> enode f e i).
    { intros e i. unfold enode. cbn [nodes f']. destruct (Nat.eq_dec i n) as [-> | N].
      - rewrite rd_push_eq. unfold rd. rewrite A.get_out by lia. reflexivity.
      - rewrite rd_push_neq by exact N. reflexivity. }
    assert (Ends : forall e y, In e T -> (y = src e \/ y = dst e) -> y <> x).
    { intros e y He Hy ->. destruct (rp_ends _ _ R e He) as [[i1 V1] [i2 V2]].
      destruct Hy as [-> | ->]; unfold vnode in *; congruence. }
    assert (Eh : forall i j, half f' T i j <-> half f T i j).
    { intros i j. unfold half. split; intros (e & y & He & Ee & Hy & Vy); exists e, y;
        (split; [exact He | split; [apply Ef, Ee | split; [exact Hy |]]]).
      - apply Vf in Vy. destruct Vy as [[-> _] | Vy]; [exfalso; exact (Ends e x He Hy eq_refl) | exact Vy].
      - apply Vf. right. exact Vy. }
    split; [| split; [apply Vf; left; auto | split; [intros y j H; apply Vf; right; exact H |
              split; [reflexivity | split; [reflexivity | split; [cbn; rewrite A.length_push; lia | exact Rd]]]]]].
    destruct (rp_good _ _ R) as (S & G & Hc).
    split.
    - exists (S ++ [(Br Lf n false Lf, None)]). split; [exact (good_push _ _ _ G fresh_blank) |].
      intros i j. unfold adj. rewrite links_snoc. fold (adj S i j). rewrite (Hc i j), !Eh. reflexivity.
    - intros y j H. apply Vf in H. cbn [nodes f']. rewrite A.length_push. destruct H as [[-> ->] | H].
      + split; [lia |]. rewrite rd_push_eq. reflexivity.
      + pose proof (Vlt y j H). rewrite rd_push_neq by lia. split; [lia | exact (proj2 (rp_vert _ _ R y j H))].
    - intros y z j Hy Hz. apply Vf in Hy, Hz. destruct Hy as [[-> ->] | Hy], Hz as [[-> E2] | Hz].
      + reflexivity.
      + pose proof (Vlt z n Hz). lia.
      + pose proof (Vlt y j Hy). lia.
      + exact (rp_vinj _ _ R y z j Hy Hz).
    - intros e i H. apply Ef in H. exact (rp_ekey _ _ R e i H).
    - intros e i j Hi Hj. apply Ef in Hi, Hj. exact (rp_einj _ _ R e i j Hi Hj).
    - intros e He. destruct (rp_has _ _ R e He) as [i Hi]. exists i. apply Ef, Hi.
    - intros y z i. cbn [eidx f']. rewrite (rp_eidx _ _ R).
      split; intros (e & H1 & H2 & H3); exists e; (split; [exact H1 | split; [exact H2 | apply Ef, H3]]).
    - intros e He. destruct (rp_ends _ _ R e He) as [[i1 V1] [i2 V2]].
      split; [exists i1 | exists i2]; apply Vf; right; assumption.
    - exact (rp_fnodup _ _ R).
    - intros i Hi. destruct (rp_free _ _ R i Hi) as (H1 & H2 & H3). cbn [nodes free f'].
      rewrite A.length_push, rd_push_neq by lia. split; [lia | split; [exact H2 |]].
      intros y Hy. apply Vf in Hy. destruct Hy as [[_ ->] | Hy]; [lia | exact (H3 y Hy)].
  Qed.
  (** **** Edges *)

  Lemma isolated_free f T S i : rep f T -> hchar f T S -> key (rd (nodes f) i) = None -> (forall x, ~ vnode f x i) ->
    forall j, ~ adj S i j.
  Proof.
    intros R Hc K Nv j H. apply Hc in H. destruct H as [(e & x & _ & Ee & _ & _) | (e & x & _ & _ & _ & Vx)].
    - unfold enode in Ee. congruence.
    - exact (Nv x Vx).
  Qed.

  Lemma edge_node_ok f T e : rep f T -> ~ In e T ->
    verts (snd (edge_node e f)) = verts f /\ eidx (snd (edge_node e f)) = eidx f /\
    (exists S3, good (nodes (snd (edge_node e f))) S3 /\ hchar f T S3 /\ forall j, ~ adj S3 (fst (edge_node e f)) j) /\
    key (rd (nodes (snd (edge_node e f))) (fst (edge_node e f))) = Some e /\
    fst (edge_node e f) < A.length (nodes (snd (edge_node e f))) /\
    (forall i, i <> fst (edge_node e f) -> rd (nodes (snd (edge_node e f))) i = rd (nodes f) i) /\
    A.length (nodes f) <= A.length (nodes (snd (edge_node e f))) /\
    (forall x, ~ vnode f x (fst (edge_node e f))) /\ key (rd (nodes f) (fst (edge_node e f))) = None /\
    NoDup (free (snd (edge_node e f))) /\
    (forall i, In i (free (snd (edge_node e f))) -> In i (free f) /\ i <> fst (edge_node e f)).
  Proof.
    intros R HeT. destruct (rp_good _ _ R) as (S & G & Hc).
    set (nE := Node None None None false (Some e) (Some e)).
    assert (Fr : fresh nE) by (repeat split; [left; reflexivity | intros k [<- | []]; apply leb_refl]).
    unfold edge_node. fold nE. destruct (free f) as [| i fr] eqn:Efr; cbn [fst snd nodes verts eidx free].
    - set (n := A.length (nodes f)).
      assert (Kn : key (rd (nodes f) n) = None) by (unfold rd; rewrite A.get_out by lia; reflexivity).
      split; [reflexivity | split; [reflexivity | split; [| split; [rewrite rd_push_eq; reflexivity | split; [rewrite A.length_push; lia |]]]]].
      + exists (S ++ [(Br Lf n false Lf, None)]). split; [exact (good_push _ _ _ G Fr) |].
        split; [intros i j; unfold adj; rewrite links_snoc; apply Hc |].
        intros j H. unfold adj in H. rewrite links_snoc in H. destruct H as [H | H].
        * pose proof (sids_bound _ _ _ G (links_fst _ _ _ H)). lia.
        * pose proof (sids_bound _ _ _ G (links_snd _ _ _ _ G H)). lia.
      + split; [intros i Hi; apply rd_push_neq, Hi | split; [rewrite A.length_push; lia | split; [| split; [exact Kn | split; [constructor | intros i []]]]]].
        intros x Hx. pose proof (proj1 (rp_vert _ _ R x n Hx)). lia.
    - assert (Hi : In i (free f)) by (rewrite Efr; left; reflexivity).
      destruct (rp_free _ _ R i Hi) as (Hil & Ki & Nvi).
      destruct (good_reset _ _ i nE G Hil (isolated_free f T S i R Hc Ki Nvi) Fr) as (S3 & G3 & A3).
      pose proof (rp_fnodup _ _ R) as Hn. rewrite Efr in Hn. apply NoDup_cons_iff in Hn. destruct Hn as [Hni Hn].
      split; [reflexivity | split; [reflexivity | split; [| split; [rewrite rd_set_eq by exact Hil; reflexivity | split; [rewrite length_set; exact Hil |]]]]].
      + exists S3. split; [exact G3 | split; [intros j k; rewrite A3; apply Hc |]].
        intros j H. apply A3 in H. exact (isolated_free f T S i R Hc Ki Nvi j H).
      + split; [intros j Hj; apply rd_set_neq; congruence | split; [rewrite length_set; lia | split; [exact Nvi | split; [exact Ki | split; [exact Hn |]]]]].
        intros j Hj. split; [right; exact Hj | intros ->; contradiction].
  Qed.

  Lemma find_put2 (a b : V.t) k m x y j : a <> b ->
    M.find_opt y (inner (put a b k (put b a k m)) x) = Some j <->
    (((x = a /\ y = b) \/ (x = b /\ y = a)) /\ j = k) \/
    (~ ((x = a /\ y = b) \/ (x = b /\ y = a)) /\ M.find_opt y (inner m x) = Some j).
  Proof.
    intro Hab. destruct (veq_dec x a) as [-> | Na].
    - rewrite inner_put_eq, inner_put_neq by exact Hab. destruct (veq_dec y b) as [-> | Nb].
      + rewrite M.find_add_eq. split; [intro H; injection H as ->; left; auto |].
        intros [[_ ->] | [N _]]; [reflexivity | exfalso; apply N; left; auto].
      + rewrite M.find_add_neq by exact Nb. split; [intro H; right; split; [intros [[_ E] | [E _]]; congruence | exact H] |].
        intros [[[[_ E] | [E _]] _] | [_ H]]; [congruence | congruence | exact H].
    - destruct (veq_dec x b) as [-> | Nb].
      + rewrite inner_put_neq by exact Na. rewrite inner_put_eq. destruct (veq_dec y a) as [-> | Nya].
        * rewrite M.find_add_eq. split; [intro H; injection H as ->; left; auto |].
          intros [[_ ->] | [N _]]; [reflexivity | exfalso; apply N; right; auto].
        * rewrite M.find_add_neq by exact Nya. split; [intro H; right; split; [intros [[E _] | [_ E]]; congruence | exact H] |].
          intros [[[[E _] | [_ E]] _] | [_ H]]; [congruence | congruence | exact H].
      + rewrite !inner_put_neq by assumption. split; [intro H; right; split; [intros [[E _] | [E _]]; congruence | exact H] |].
        intros [[[[E _] | [E _]] _] | [_ H]]; [congruence | congruence | exact H].
  Qed.

  Theorem rep_link : forall f T e, rep f T -> forest T -> ~ conn T (src e) (dst e) -> rep (link e f) (e :: T).
  Proof.
    intros f T e R _ Hc.
    assert (HeT : ~ In e T) by (intro H; apply Hc, conn_edge, H).
    assert (Hab : src e <> dst e) by (intro E; apply Hc; rewrite E; apply conn_refl).
    unfold link. change (fst (fst e)) with (src e). change (snd (fst e)) with (dst e).
    destruct (vertex_ok f T (src e) R) as (R1 & V1 & M1 & E1 & F1 & L1 & D1).
    destruct (vertex (src e) f) as [ia f1] eqn:Ev1. cbn [fst snd] in *.
    destruct (vertex_ok f1 T (dst e) R1) as (R2 & V2 & M2 & E2 & F2 & L2 & D2).
    destruct (vertex (dst e) f1) as [ib f2] eqn:Ev2. cbn [fst snd] in *.
    pose proof (M2 _ _ V1) as V1'.
    destruct (edge_node_ok f2 T e R2 HeT) as (Vr3 & Er3 & (S3 & G3 & H3 & Iso) & Kx & Hx & D3 & L3 & NVx & Kx0 & FN3 & F3).
    destruct (edge_node e f2) as [ix f3] eqn:Ee. cbn [fst snd] in *.
    set (a3 := nodes f3) in *.
    assert (Hia : ia < A.length a3) by (pose proof (proj1 (rp_vert _ _ R2 _ _ V1')); lia).
    assert (Hib : ib < A.length a3) by (pose proof (proj1 (rp_vert _ _ R2 _ _ V2)); lia).
    assert (N34 : ~ nconn S3 ix ib).
    { intro N. apply (isolated_nconn _ _ _ Iso) in N. subst ib. exact (NVx _ V2). }
    destruct (hang_ok a3 S3 ix ib G3 Hx Hib N34) as (S4 & G4 & A4 & K4).
    set (a4 := hang a3 ix ib) in *.
    assert (N45 : ~ nconn S4 ia ix).
    { assert (Sub : forall i j, nconn S4 i j -> conn ((ix, ib, tt) :: ledges S3) i j).
      { apply conn_sub. intros [[i j] []] Hl. apply in_ledges in Hl. cbn [src dst fst].
        assert (Hadj : adj S4 i j) by (left; exact Hl). apply A4 in Hadj.
        destruct Hadj as [H | [[-> ->] | [-> ->]]].
        - apply (conn_incl (ledges S3)); [intros x Hx'; right; exact Hx' |]. apply adj_nconn, H.
        - apply (conn_edge _ (ix, ib, tt)). left. reflexivity.
        - apply conn_sym, (conn_edge _ (ix, ib, tt)). left. reflexivity. }
      intro N. apply Sub, conn_cons in N. cbn [src dst fst snd] in N.
      assert (Nx : ~ nconn S3 ia ix) by (intro N'; apply conn_sym, (isolated_nconn _ _ _ Iso) in N'; subst ia; exact (NVx _ V1')).
      destruct N as [N | [[N1 _] | [N1 _]]]; [exact (Nx N) | exact (Nx N1) |].
      apply Hc. exact (nconn_conn f2 T S3 R2 H3 ia ib (src e) (dst e) N1 (or_introl V1') (or_introl V2)). }
    destruct (hang_ok a4 S4 ia ix G4 ltac:(destruct K4 as [L4 _]; lia) ltac:(destruct K4 as [L4 _]; lia) N45)
      as (S5 & G5 & A5 & K5).
    set (a5 := hang a4 ia ix) in *.
    set (f4 := Lct a5 (verts f3) (put (src e) (dst e) ix (put (dst e) (src e) ix (eidx f3))) (free f3)).
    destruct (kept_trans _ _ _ K4 K5) as [L5 K5'].
    assert (Ev4 : forall x i, vnode f4 x i <-> vnode f2 x i) by (intros x i; unfold vnode; cbn [verts f4]; rewrite Vr3; reflexivity).
    assert (Kk : forall k, key (rd a5 k) = if Nat.eqb k ix then Some e else key (rd (nodes f2) k)).
    { intro k. rewrite K5'. destruct (Nat.eqb_spec k ix) as [-> | N]; [exact Kx | rewrite D3 by exact N; reflexivity]. }
    assert (Ee4 : forall e' k, enode f4 e' k <-> (e' = e /\ k = ix) \/ enode f2 e' k).
    { intros e' k. unfold enode. cbn [nodes f4]. rewrite Kk. destruct (Nat.eqb_spec k ix) as [-> | N].
      - rewrite Kx0. split; [intro H; injection H as ->; left; auto | intros [[-> _] | H]; [reflexivity | discriminate]].
      - split; [intro H; right; exact H | intros [[_ E] | H]; [contradiction | exact H]]. }
    assert (Eh4 : forall i j, half f4 (e :: T) i j <-> half f2 T i j \/ (i = ix /\ (j = ia \/ j = ib))).
    { intros i j. unfold half. split.
      - intros (e' & x & He' & Ee' & Hx' & Vx). apply Ev4 in Vx. apply Ee4 in Ee'.
        destruct Ee' as [[-> ->] | Ee'].
        + right. split; [reflexivity |]. destruct Hx' as [-> | ->]; [left; exact (vnode_fun _ _ _ _ Vx V1') | right; exact (vnode_fun _ _ _ _ Vx V2)].
        + left. exists e', x. split; [exact (rp_ekey _ _ R2 _ _ Ee') | auto].
      - intros [(e' & x & He' & Ee' & Hx' & Vx) | [-> [-> | ->]]].
        + exists e', x. split; [right; exact He' | split; [apply Ee4; right; exact Ee' | split; [exact Hx' | apply Ev4, Vx]]].
        + exists e, (src e). split; [left; reflexivity | split; [apply Ee4; left; auto | split; [left; reflexivity | apply Ev4, V1']]].
        + exists e, (dst e). split; [left; reflexivity | split; [apply Ee4; left; auto | split; [right; reflexivity | apply Ev4, V2]]]. }
    assert (Hab' : forall e', In e' T -> ~ ((src e' = src e /\ dst e' = dst e) \/ (dst e' = src e /\ src e' = dst e))).
    { intros e' He' [[E1' E2'] | [E1' E2']]; apply Hc; rewrite <- E1', <- E2'; [apply conn_edge | apply conn_sym, conn_edge]; exact He'. }
    split.
    - exists S5. split; [exact G5 |]. intros i j. rewrite (A5 i j), (A4 i j), (H3 i j), !Eh4. tauto.
    - intros x i Hv. apply Ev4 in Hv. destruct (rp_vert _ _ R2 x i Hv) as [Hl Hk]. cbn [nodes f4].
      split; [lia |]. rewrite Kk. destruct (Nat.eqb_spec i ix) as [-> | _]; [exfalso; exact (NVx x Hv) | exact Hk].
    - intros x y i Hx' Hy'. apply Ev4 in Hx', Hy'. exact (rp_vinj _ _ R2 x y i Hx' Hy').
    - intros e' i H. apply Ee4 in H. destruct H as [[-> _] | H]; [left; reflexivity | right; exact (rp_ekey _ _ R2 _ _ H)].
    - intros e' i j Hi Hj. apply Ee4 in Hi, Hj. destruct Hi as [[-> ->] | Hi], Hj as [[E' ->] | Hj].
      + reflexivity.
      + exfalso. exact (HeT (rp_ekey _ _ R2 _ _ Hj)).
      + subst e'. exfalso. exact (HeT (rp_ekey _ _ R2 _ _ Hi)).
      + exact (rp_einj _ _ R2 _ _ _ Hi Hj).
    - intros e' [<- | He'].
      + exists ix. apply Ee4. left. auto.
      + destruct (rp_has _ _ R2 e' He') as [k Hk]. exists k. apply Ee4. right. exact Hk.
    - intros x y j. cbn [eidx f4]. rewrite (find_put2 _ _ _ _ _ _ _ Hab). rewrite Er3. split.
      + intros [[He ->] | [_ H]].
        * exists e. split; [left; reflexivity | split; [| apply Ee4; left; auto]]. unfold ends. destruct He as [[-> ->] | [-> ->]]; auto.
        * apply (rp_eidx _ _ R2) in H. destruct H as (e' & H1 & H2 & H3'). exists e'.
          split; [right; exact H1 | split; [exact H2 | apply Ee4; right; exact H3']].
      + intros (e' & He' & Hends & Ee'). apply Ee4 in Ee'. destruct Ee' as [[-> ->] | Ee'].
        * left. split; [| reflexivity]. destruct Hends as [[<- <-] | [<- <-]]; auto.
        * assert (He'T : In e' T) by exact (rp_ekey _ _ R2 _ _ Ee').
          right. split.
          -- intros [[-> ->] | [-> ->]]; apply (Hab' e' He'T); destruct Hends as [[E1' E2'] | [E1' E2']]; auto.
          -- apply (rp_eidx _ _ R2). exists e'. auto.
    - intros e' [<- | He'].
      + split; [exists ia; apply Ev4, V1' | exists ib; apply Ev4, V2].
      + destruct (rp_ends _ _ R2 e' He') as [[i1 Hi1] [i2 Hi2]]. split; [exists i1 | exists i2]; apply Ev4; assumption.
    - exact FN3.
    - intros i Hi. destruct (F3 i Hi) as [Hi2 Ni]. destruct (rp_free _ _ R2 i Hi2) as (H1 & H2 & H4).
      cbn [nodes f4]. split; [lia | split; [rewrite Kk; destruct (Nat.eqb_spec i ix); [contradiction | exact H2] |]].
      intros x Hv. apply Ev4 in Hv. exact (H4 x Hv).
  Qed.
  Lemma find_unput2 (a b : V.t) m x y j : a <> b ->
    M.find_opt y (inner (unput a b (unput b a m)) x) = Some j <->
    ~ ((x = a /\ y = b) \/ (x = b /\ y = a)) /\ M.find_opt y (inner m x) = Some j.
  Proof.
    intro Hab. destruct (veq_dec x a) as [-> | Na].
    - rewrite inner_unput_eq, inner_unput_neq by exact Hab. destruct (veq_dec y b) as [-> | Nb].
      + rewrite M.find_remove_eq. split; [discriminate | intros [N _]; exfalso; apply N; left; auto].
      + rewrite M.find_remove_neq by exact Nb. split; [intro H; split; [intros [[_ E] | [E _]]; congruence | exact H] | intros [_ H]; exact H].
    - destruct (veq_dec x b) as [-> | Nb].
      + rewrite inner_unput_neq by exact Na. rewrite inner_unput_eq. destruct (veq_dec y a) as [-> | Nya].
        * rewrite M.find_remove_eq. split; [discriminate | intros [N _]; exfalso; apply N; right; auto].
        * rewrite M.find_remove_neq by exact Nya. split; [intro H; split; [intros [[E _] | [_ E]]; congruence | exact H] | intros [_ H]; exact H].
      + rewrite !inner_unput_neq by assumption. split; [intro H; split; [intros [[E _] | [E _]]; congruence | exact H] | intros [_ H]; exact H].
  Qed.

  Theorem rep_cut : forall f T1 e T2, rep f (T1 ++ e :: T2) -> forest (T1 ++ e :: T2) -> rep (cut e f) (T1 ++ T2).
  Proof.
    intros f T1 e T2 R [HnT HbT]. set (T := T1 ++ e :: T2) in *. set (T' := T1 ++ T2).
    assert (He : In e T) by (apply in_elt).
    assert (Hbr : ~ conn T' (src e) (dst e)) by exact (HbT T1 e T2 eq_refl).
    assert (HeT' : ~ In e T') by exact (NoDup_remove_2 _ _ _ HnT).
    assert (Hab : src e <> dst e) by (intro E; apply Hbr; rewrite E; apply conn_refl).
    assert (Uniq : forall e', In e' T -> ((src e' = src e /\ dst e' = dst e) \/ (dst e' = src e /\ src e' = dst e)) -> e' = e).
    { intros e' He' Hends. destruct (in_app_or _ _ _ He') as [H | [H | H]]; [| exact (eq_sym H) |];
        exfalso; apply Hbr; destruct Hends as [[E1 E2] | [E1 E2]]; rewrite <- E1, <- E2;
        solve [apply conn_edge; apply in_or_app; auto | apply conn_sym, conn_edge; apply in_or_app; auto]. }
    assert (InT' : forall e', In e' T -> e' <> e -> In e' T') by (intros e' H N; exact (in_without _ _ _ _ H N)).
    assert (InT : forall e', In e' T' -> In e' T).
    { intros e' H. unfold T. apply in_app_or in H. apply in_or_app. destruct H; [left | right; right]; assumption. }
    destruct (rp_good _ _ R) as (S & G & Hc).
    destruct (rp_ends _ _ R e He) as [[ia Va] [ib Vb]].
    destruct (rp_has _ _ R e He) as [ix Ex].
    assert (Eix : M.find_opt (dst e) (inner (eidx f) (src e)) = Some ix)
      by (apply (rp_eidx _ _ R); exists e; split; [exact He | split; [left; auto | exact Ex]]).
    assert (Nia : ia <> ix) by (intros ->; exact (vnode_enode _ _ _ _ _ R Va Ex)).
    assert (Nib : ib <> ix) by (intros ->; exact (vnode_enode _ _ _ _ _ R Vb Ex)).
    assert (Nab : ia <> ib) by (intros ->; apply Hab; exact (rp_vinj _ _ R _ _ _ Va Vb)).
    assert (Hix : forall j, half f T ix j <-> j = ia \/ j = ib).
    { intro j. unfold half. split.
      - intros (e' & x & He' & Ee' & Hx & Vx). rewrite (enode_fun _ _ _ _ Ee' Ex) in Hx.
        destruct Hx as [-> | ->]; [left; exact (vnode_fun _ _ _ _ Vx Va) | right; exact (vnode_fun _ _ _ _ Vx Vb)].
      - intros [-> | ->]; exists e; [exists (src e) | exists (dst e)]; auto. }
    assert (Hnot : forall j, ~ half f T j ix) by (intros j (e' & x & _ & _ & _ & Vx); exact (vnode_enode _ _ _ _ _ R Vx Ex)).
    unfold cut. change (fst (fst e)) with (src e). change (snd (fst e)) with (dst e). rewrite Va, Vb, Eix.
    (* the two links of [ix] taken out *)
    destruct (unhang_ok (nodes f) S ia ix G ltac:(apply Hc; right; apply Hix; left; reflexivity)) as (S1 & G1 & A1 & K1).
    set (a1 := unhang (nodes f) ia ix) in *.
    assert (Hadj1 : adj S1 ix ib).
    { apply A1. split; [apply Hc; left; apply Hix; right; reflexivity |].
      intros [[E1 _] | [_ E2]]; [exact (Nia (eq_sym E1)) | exact (Nab (eq_sym E2))]. }
    destruct (unhang_ok a1 S1 ix ib G1 Hadj1) as (S2 & G2 & A2 & K2).
    set (a2 := unhang a1 ix ib) in *.
    destruct (kept_trans _ _ _ K1 K2) as [L2 K2'].
    assert (Hx2 : ix < A.length a2) by (rewrite L2; exact (key_lt _ _ _ Ex)).
    assert (Iso : forall j, ~ adj S2 ix j).
    { intros j H. apply A2 in H. destruct H as [H N2]. apply A1 in H. destruct H as [H N1]. apply Hc in H.
      destruct H as [H | H]; [| exact (Hnot j H)]. apply Hix in H. destruct H as [-> | ->]; auto. }
    destruct (good_reset a2 S2 ix blank G2 Hx2 Iso fresh_blank) as (S3 & G3 & A3).
    set (a3 := A.set a2 ix blank).
    set (f' := Lct a3 (verts f) (unput (src e) (dst e) (unput (dst e) (src e) (eidx f))) (ix :: free f)).
    assert (Kk : forall k, key (rd a3 k) = if Nat.eqb k ix then None else key (rd (nodes f) k)).
    { intro k. unfold a3. destruct (Nat.eqb_spec k ix) as [-> | N]; [rewrite rd_set_eq by exact Hx2; reflexivity |].
      rewrite rd_set_neq by congruence. apply K2'. }
    assert (Ee' : forall e' k, enode f' e' k <-> enode f e' k /\ k <> ix).
    { intros e' k. unfold enode. cbn [nodes f']. rewrite Kk. destruct (Nat.eqb_spec k ix) as [-> | N].
      - split; [discriminate | intros [_ N]; contradiction].
      - split; [intro H; split; [exact H | exact N] | intros [H _]; exact H]. }
    assert (Ev' : forall x i, vnode f' x i <-> vnode f x i) by reflexivity.
    assert (Eh' : forall i j, half f' T' i j <-> half f T i j /\ i <> ix).
    { intros i j. unfold half. split.
      - intros (e' & x & H1 & H2 & H3 & H4). apply Ee' in H2. destruct H2 as [H2 N].
        split; [exists e', x; split; [apply InT, H1 | auto] | exact N].
      - intros [(e' & x & H1 & H2 & H3 & H4) N]. exists e', x. split; [| split; [apply Ee'; auto | auto]].
        apply InT'; [exact H1 |]. intros ->. exact (N (rp_einj _ _ R _ _ _ H2 Ex)). }
    split.
    - exists S3. split; [exact G3 |]. intros i j. rewrite (A3 i j), (A2 i j), (A1 i j), (Hc i j), !Eh'.
      destruct (Nat.eq_dec i ix) as [-> | Ni].
      + rewrite (Hix j). split; [| intros [[_ N] | [H _]]; [contradiction | exfalso; exact (Hnot j H)]].
        intros [[[[-> | ->] | H] N1] N2]; [exfalso; apply N1; auto | exfalso; apply N2; auto | exfalso; exact (Hnot j H)].
      + destruct (Nat.eq_dec j ix) as [-> | Nj].
        * rewrite (Hix i). split; [| intros [[H _] | [_ N]]; [exfalso; exact (Hnot i H) | contradiction]].
          intros [[[H | [-> | ->]] N1] N2]; [exfalso; exact (Hnot i H) | exfalso; apply N1; auto | exfalso; apply N2; auto].
        * split; [intros [[H _] _]; destruct H; [left | right]; split; assumption |].
          intros [[H _] | [H _]]; (split; [split; [auto |] |]); intros [[E1 E2] | [E1 E2]]; congruence.
    - intros x i Hv. destruct (rp_vert _ _ R x i Hv) as [Hl Hk]. cbn [nodes f']. unfold a3.
      rewrite length_set, L2. split; [exact Hl |]. rewrite Kk.
      destruct (Nat.eqb_spec i ix) as [-> | _]; [reflexivity | exact Hk].
    - exact (rp_vinj _ _ R).
    - intros e' k H. apply Ee' in H. destruct H as [H N]. apply InT'; [exact (rp_ekey _ _ R _ _ H) |].
      intros ->. exact (N (rp_einj _ _ R _ _ _ H Ex)).
    - intros e' i j Hi Hj. apply Ee' in Hi, Hj. exact (rp_einj _ _ R _ _ _ (proj1 Hi) (proj1 Hj)).
    - intros e' H. destruct (rp_has _ _ R e' (InT _ H)) as [k Hk]. exists k. apply Ee'. split; [exact Hk |].
      intros ->. rewrite (enode_fun _ _ _ _ Hk Ex) in H. exact (HeT' H).
    - intros x y j. cbn [eidx f']. rewrite (find_unput2 _ _ _ _ _ _ Hab). split.
      + intros [N H]. apply (rp_eidx _ _ R) in H. destruct H as (e' & H1 & H2 & H3).
        assert (Ne : e' <> e) by (intros ->; apply N; destruct H2 as [[E1 E2] | [E1 E2]]; auto).
        exists e'. split; [exact (InT' _ H1 Ne) | split; [exact H2 | apply Ee'; split; [exact H3 |]]].
        intros ->. exact (Ne (enode_fun _ _ _ _ H3 Ex)).
      + intros (e' & H1 & H2 & H3). apply Ee' in H3. destruct H3 as [H3 _]. split.
        * intros Hxy. apply HeT'. rewrite <- (Uniq e' (InT _ H1)); [exact H1 |].
          destruct Hxy as [[-> ->] | [-> ->]]; destruct H2 as [[E1 E2] | [E1 E2]]; auto.
        * apply (rp_eidx _ _ R). exists e'. split; [exact (InT _ H1) | auto].
    - intros e' H. apply (rp_ends _ _ R), InT, H.
    - constructor; [| exact (rp_fnodup _ _ R)]. intro H. destruct (rp_free _ _ R ix H) as (_ & K & _).
      unfold enode in Ex. congruence.
    - intros i [<- | Hi].
      + cbn [nodes f']. unfold a3. rewrite length_set. split; [exact Hx2 |]. rewrite Kk, Nat.eqb_refl.
        split; [reflexivity |]. intros x Hv. exact (vnode_enode _ _ _ _ _ R Hv Ex).
      + destruct (rp_free _ _ R i Hi) as (H1 & H2 & H3). cbn [nodes f']. unfold a3. rewrite length_set, L2.
        split; [exact H1 | split; [rewrite Kk; destruct (Nat.eqb_spec i ix); [reflexivity | exact H2] | exact H3]].
  Qed.
End LinkCutLaws.
