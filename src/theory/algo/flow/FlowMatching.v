(** * Maximum matchings, by maximum flows

    HallFlow.v reads a matching off any flow of the unit network
    ([flow_matching]), and a maximum one off a maximum flow
    ([max_flow_matching]). This runs it: [max_matching vs succs ls] builds
    the unit network, finds a maximum flow by Dinitz's algorithm
    (Dinitz.v), with as many phases as are proved enough, and gives the
    pairs [(l, r)] with a unit of flow along [Lft l -> Rgt r].

    - [max_matching_spec]: what it gives is a matching of [g], its pairs
      from [ls], and no other matching with its pairs from [ls] has more.
    - [max_matching_hall]: so it has [length ls] pairs exactly when Hall's
      condition holds on [ls] (Bipartite.v), and saturates [ls] then
      ([max_matching_saturates]).

    The network's nodes are [node V] (HallFlow.v): [NodeSet] and [NodeMap]
    are the sets and maps of them, from those of [V]. Its capacities are
    [one] on the pairs of the network, in weights [W] that the code takes
    ([UnitGroupSig]); the proofs take the integers ([ZUnit]), as
    HallFlow.v does.

    Augment.v finds a matching that saturates [ls], if any, by augmenting
    paths in [g] itself; this finds a maximum one, saturating or not. *)

From Stdlib Require Import List Bool ZArith Lia.
Import ListNotations.
From Fungi.spec Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.matching Require Import Bipartite.
From Fungi.algo.path Require Import Johnson.
From Fungi.algo.flow Require Import Network Augmenting Layers EdmondsKarp Dinitz.
From Fungi.algo.flow Require HallFlow.
Import HallFlow (node, Src, Snk, Lft, Rgt).

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The capacities *)

Module Type UnitOp (Import W : PathGroupSig).
  Parameter one : t.
End UnitOp.

(** The capacities of the unit network: weights that can be subtracted
    ([PathGroupSig]), with [one], the capacity of each of its pairs. *)
Module Type UnitGroupSig := PathGroupSig <+ UnitOp.

(** The integers, with [1]: the weights of the proofs. *)
Module ZUnit.
  Include HallFlow.ZGroup.
  Definition one : t := 1%Z.
End ZUnit.

(** ** Sets and maps of nodes *)

Lemma nodup_map_inj {A B : Type} (f : A -> B) (l : list A) :
  (forall x y, f x = f y -> x = y) -> NoDup l -> NoDup (map f l).
Proof.
  intros Hf. induction 1 as [| x l Hx _ IH]; constructor; [| exact IH].
  intro Hin. apply in_map_iff in Hin as (y & E & Hy). rewrite (Hf _ _ E) in Hy. contradiction.
Qed.

(** A set of nodes: whether it has the source, the sink, and the sets of
    vertices whose left and right copies it has. *)
Module NodeSet (S : SetSig) <: SetSig with Definition elt := node S.elt.
  Definition elt : Type := node S.elt.

  Record nodes_set : Type := NSet { has_src : bool; has_snk : bool; lfts : S.t; rgts : S.t }.
  Definition t : Type := nodes_set.

  Definition empty : t := NSet false false S.empty S.empty.

  Definition add (x : elt) (s : t) : t :=
    match x with
    | Src   => NSet true (has_snk s) (lfts s) (rgts s)
    | Snk   => NSet (has_src s) true (lfts s) (rgts s)
    | Lft v => NSet (has_src s) (has_snk s) (S.add v (lfts s)) (rgts s)
    | Rgt v => NSet (has_src s) (has_snk s) (lfts s) (S.add v (rgts s))
    end.

  Definition remove (x : elt) (s : t) : t :=
    match x with
    | Src   => NSet false (has_snk s) (lfts s) (rgts s)
    | Snk   => NSet (has_src s) false (lfts s) (rgts s)
    | Lft v => NSet (has_src s) (has_snk s) (S.remove v (lfts s)) (rgts s)
    | Rgt v => NSet (has_src s) (has_snk s) (lfts s) (S.remove v (rgts s))
    end.

  Definition mem (x : elt) (s : t) : bool :=
    match x with
    | Src   => has_src s
    | Snk   => has_snk s
    | Lft v => S.mem v (lfts s)
    | Rgt v => S.mem v (rgts s)
    end.

  Definition elements (s : t) : list elt :=
    (if has_src s then [Src] else []) ++ (if has_snk s then [Snk] else []) ++
    map Lft (S.elements (lfts s)) ++ map Rgt (S.elements (rgts s)).

  Lemma mem_empty x : mem x empty = false.
  Proof. destruct x; cbn; [reflexivity | reflexivity | apply S.mem_empty | apply S.mem_empty]. Qed.

  Lemma mem_add x y s : mem x (add y s) = true <-> x = y \/ mem x s = true.
  Proof. destruct x, y; cbn; rewrite ?S.mem_add; firstorder congruence. Qed.

  Lemma mem_remove x y s : mem x (remove y s) = true <-> x <> y /\ mem x s = true.
  Proof. destruct x, y; cbn; rewrite ?S.mem_remove; firstorder congruence. Qed.

  Lemma in_if (b : bool) (a x : elt) : In x (if b then [a] else []) <-> b = true /\ x = a.
  Proof. destruct b; cbn; firstorder congruence. Qed.

  Lemma elements_spec x s : In x (elements s) <-> mem x s = true.
  Proof.
    unfold elements. rewrite !in_app_iff, !in_if, !in_map_iff.
    destruct x as [| | v | v]; cbn.
    - split; [intros [[E _] | [[_ E] | [(w & E & _) | (w & E & _)]]]; congruence |].
      intro E. left. split; [exact E | reflexivity].
    - split; [intros [[_ E] | [[E _] | [(w & E & _) | (w & E & _)]]]; congruence |].
      intro E. right. left. split; [exact E | reflexivity].
    - split.
      + intros [[_ E] | [[_ E] | [(w & E & Hw) | (w & E & _)]]]; try discriminate.
        injection E as <-. apply S.elements_spec, Hw.
      + intro E. right. right. left. exists v. split; [reflexivity | apply S.elements_spec, E].
    - split.
      + intros [[_ E] | [[_ E] | [(w & E & _) | (w & E & Hw)]]]; try discriminate.
        injection E as <-. apply S.elements_spec, Hw.
      + intro E. right. right. right. exists v. split; [reflexivity | apply S.elements_spec, E].
  Qed.

  Lemma elements_nodup s : NoDup (elements s).
  Proof.
    unfold elements. apply NoDup_app; [| apply NoDup_app; [| apply NoDup_app |] |].
    - destruct (has_src s); repeat constructor. intros [].
    - destruct (has_snk s); repeat constructor. intros [].
    - apply nodup_map_inj; [congruence | apply S.elements_nodup].
    - apply nodup_map_inj; [congruence | apply S.elements_nodup].
    - intros x H1 H2. apply in_map_iff in H1 as (? & <- & _). apply in_map_iff in H2 as (? & E & _). discriminate.
    - intros x H1 H2. apply in_if in H1 as [_ ->]. rewrite in_app_iff, !in_map_iff in H2.
      destruct H2 as [(? & E & _) | (? & E & _)]; discriminate.
    - intros x H1 H2. apply in_if in H1 as [_ ->]. rewrite !in_app_iff, in_if, !in_map_iff in H2.
      destruct H2 as [[_ E] | [(? & E & _) | (? & E & _)]]; discriminate.
  Qed.
End NodeSet.

(** A map from nodes: what the source and the sink are bound to, and the
    maps from the vertices for their left and right copies. *)
Module NodeMap (M : MapSig) <: MapSig with Definition key := node M.key.
  Definition key : Type := node M.key.

  Record nodes_map (A : Type) : Type := NMap { at_src : option A; at_snk : option A; at_lft : M.t A; at_rgt : M.t A }.
  Arguments NMap {A}.
  Arguments at_src {A}.
  Arguments at_snk {A}.
  Arguments at_lft {A}.
  Arguments at_rgt {A}.
  Definition t : Type -> Type := nodes_map.

  Definition empty {A : Type} : t A := NMap None None M.empty M.empty.

  Definition add {A : Type} (k : key) (v : A) (m : t A) : t A :=
    match k with
    | Src   => NMap (Some v) (at_snk m) (at_lft m) (at_rgt m)
    | Snk   => NMap (at_src m) (Some v) (at_lft m) (at_rgt m)
    | Lft x => NMap (at_src m) (at_snk m) (M.add x v (at_lft m)) (at_rgt m)
    | Rgt x => NMap (at_src m) (at_snk m) (at_lft m) (M.add x v (at_rgt m))
    end.

  Definition remove {A : Type} (k : key) (m : t A) : t A :=
    match k with
    | Src   => NMap None (at_snk m) (at_lft m) (at_rgt m)
    | Snk   => NMap (at_src m) None (at_lft m) (at_rgt m)
    | Lft x => NMap (at_src m) (at_snk m) (M.remove x (at_lft m)) (at_rgt m)
    | Rgt x => NMap (at_src m) (at_snk m) (at_lft m) (M.remove x (at_rgt m))
    end.

  Definition find_opt {A : Type} (k : key) (m : t A) : option A :=
    match k with
    | Src   => at_src m
    | Snk   => at_snk m
    | Lft x => M.find_opt x (at_lft m)
    | Rgt x => M.find_opt x (at_rgt m)
    end.

  Definition binding {A : Type} (k : key) (o : option A) : list (key * A) :=
    match o with Some v => [(k, v)] | None => [] end.

  Definition bindings {A : Type} (m : t A) : list (key * A) :=
    binding Src (at_src m) ++ binding Snk (at_snk m) ++
    map (fun p => (Lft (fst p), snd p)) (M.bindings (at_lft m)) ++
    map (fun p => (Rgt (fst p), snd p)) (M.bindings (at_rgt m)).

  Lemma find_empty A k : find_opt k (@empty A) = None.
  Proof. destruct k; cbn; [reflexivity | reflexivity | apply M.find_empty | apply M.find_empty]. Qed.

  Lemma find_add_eq A k (v : A) m : find_opt k (add k v m) = Some v.
  Proof. destruct k; cbn; [reflexivity | reflexivity | apply M.find_add_eq | apply M.find_add_eq]. Qed.

  Lemma find_add_neq A k k' (v : A) m : k <> k' -> find_opt k (add k' v m) = find_opt k m.
  Proof.
    intro H. destruct k, k'; cbn; try reflexivity; try (exfalso; apply H; reflexivity);
      apply M.find_add_neq; congruence.
  Qed.

  Lemma find_remove_eq A k (m : t A) : find_opt k (remove k m) = None.
  Proof. destruct k; cbn; [reflexivity | reflexivity | apply M.find_remove_eq | apply M.find_remove_eq]. Qed.

  Lemma find_remove_neq A k k' (m : t A) : k <> k' -> find_opt k (remove k' m) = find_opt k m.
  Proof.
    intro H. destruct k, k'; cbn; try reflexivity; try (exfalso; apply H; reflexivity);
      apply M.find_remove_neq; congruence.
  Qed.

  Lemma in_binding {A : Type} k k' (o : option A) v : In (k', v) (binding k o) <-> k' = k /\ o = Some v.
  Proof. destruct o; cbn; firstorder congruence. Qed.

  Lemma in_side {A : Type} (h : M.key -> key) (l : list (M.key * A)) x v :
    (forall a b, h a = h b -> a = b) -> In (h x, v) (map (fun p => (h (fst p), snd p)) l) <-> In (x, v) l.
  Proof.
    intro Hh. rewrite in_map_iff. split.
    - intros ([a b] & E & Hab). cbn in E. injection E as E1 ->. apply Hh in E1. subst a. exact Hab.
    - intro H. exists (x, v). split; [reflexivity | exact H].
  Qed.

  Lemma not_side {A : Type} (h : M.key -> key) (l : list (M.key * A)) k v :
    (forall a, h a <> k) -> ~ In (k, v) (map (fun p => (h (fst p), snd p)) l).
  Proof. intros Hh H. apply in_map_iff in H as ([a b] & E & _). injection E as E _. exact (Hh a E). Qed.

  Lemma bindings_spec A k (v : A) m : In (k, v) (bindings m) <-> find_opt k m = Some v.
  Proof.
    unfold bindings. rewrite !in_app_iff, !in_binding. destruct k as [| | x | x]; cbn.
    - pose proof (not_side Lft (M.bindings (at_lft m)) Src v ltac:(discriminate)).
      pose proof (not_side Rgt (M.bindings (at_rgt m)) Src v ltac:(discriminate)). firstorder congruence.
    - pose proof (not_side Lft (M.bindings (at_lft m)) Snk v ltac:(discriminate)).
      pose proof (not_side Rgt (M.bindings (at_rgt m)) Snk v ltac:(discriminate)). firstorder congruence.
    - rewrite in_side by congruence. rewrite <- M.bindings_spec.
      pose proof (not_side Rgt (M.bindings (at_rgt m)) (Lft x) v ltac:(discriminate)). firstorder congruence.
    - rewrite in_side by congruence. rewrite <- M.bindings_spec.
      pose proof (not_side Lft (M.bindings (at_lft m)) (Rgt x) v ltac:(discriminate)). firstorder congruence.
  Qed.

  Lemma fst_binding {A : Type} k (o : option A) : map fst (binding k o) = if o then [k] else [].
  Proof. destruct o; reflexivity. Qed.

  Lemma fst_side {A : Type} (h : M.key -> key) (l : list (M.key * A)) :
    map fst (map (fun p => (h (fst p), snd p)) l) = map h (map fst l).
  Proof. rewrite !map_map. reflexivity. Qed.

  Lemma bindings_nodup A (m : t A) : NoDup (map fst (bindings m)).
  Proof.
    unfold bindings. rewrite !map_app, !fst_binding, !fst_side.
    assert (Hif : forall (o : option A) (k x : key), In x (if o then [k] else []) -> x = k).
    { intros [] k x H; [destruct H as [-> | []]; reflexivity | destruct H]. }
    apply NoDup_app; [| apply NoDup_app; [| apply NoDup_app |] |].
    - destruct (at_src m); repeat constructor. intros [].
    - destruct (at_snk m); repeat constructor. intros [].
    - apply nodup_map_inj; [congruence | apply M.bindings_nodup].
    - apply nodup_map_inj; [congruence | apply M.bindings_nodup].
    - intros x H1 H2. apply in_map_iff in H1 as (? & <- & _). apply in_map_iff in H2 as (? & E & _). discriminate.
    - intros x H1 H2. apply Hif in H1. subst x. rewrite in_app_iff, !in_map_iff in H2.
      destruct H2 as [(? & E & _) | (? & E & _)]; discriminate.
    - intros x H1 H2. apply Hif in H1. subst x. rewrite !in_app_iff, !in_map_iff in H2.
      destruct H2 as [H2 | [(? & E & _) | (? & E & _)]]; [apply Hif in H2 | |]; discriminate.
  Qed.
End NodeMap.

(** ** The code *)

(** [max_matching vs succs ls], for the graph with vertices [vs] and
    successors [succs], from sets [S] and maps [M] of its vertices. For
    example, as ListImpl.v does:
<<
    Module NatFlowMatching := FlowMatching.FlowMatchingLaws NatSet NatMap.
>>
    [FlowMatchingLaws] takes the integers for [W], with [1] for [one]. *)
Module FlowMatching (W : UnitGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt).
  Module NS := NodeSet S.
  Module NM := NodeMap M.
  Module A := Augmenting W NS NM.
  Module Bfs := Layers.Layers NS.

  Definition set_of (l : list S.elt) : S.t := fold_left (fun s x => S.add x s) l S.empty.

  (** For each vertex, the set of its successors. *)
  Definition adjacency (vs : list S.elt) (succs : S.elt -> list S.elt) : M.t S.t :=
    fold_left (fun m u => M.add u (set_of (succs u)) m) vs M.empty.

  (** The unit network (HallFlow.v): its nodes, its pairs, and their
      capacities, [one] each. *)
  Definition unit_nodes (vs : list S.elt) : list (node S.elt) := Src :: Snk :: map Lft vs ++ map Rgt vs.

  Definition unit_succs (succs : S.elt -> list S.elt) (ls : list S.elt) (u : node S.elt) : list (node S.elt) :=
    match u with
    | Src   => map Lft ls
    | Snk   => []
    | Lft l => map Rgt (succs l)
    | Rgt _ => [Snk]
    end.

  Definition unit_weight (vset lset : S.t) (adj : M.t S.t) (u v : node S.elt) : option W.t :=
    match u, v with
    | Src, Lft l   => if S.mem l lset then Some W.one else None
    | Lft l, Rgt r => match M.find_opt l adj with Some rs => if S.mem r rs then Some W.one else None | None => None end
    | Rgt r, Snk   => if S.mem r vset then Some W.one else None
    | _, _         => None
    end.

  (** The pairs [(l, r)] with a flow of [one] along [Lft l -> Rgt r]. *)
  Definition matched (succs : S.elt -> list S.elt) (ls : list S.elt) (f : A.flow) : list (S.elt * S.elt) :=
    flat_map (fun l => map (fun r => (l, r)) (filter (fun r => A.eqw (A.fget f (Lft l) (Rgt r)) W.one) (succs l))) ls.

  (** A flow of the unit network. *)
  Definition flow : Type := A.flow.

  (** No flow. *)
  Definition no_flow : flow := NM.empty.

  (** [max_flow_from vs succs ls f]: Dinitz's algorithm on the unit
      network, from the flow [f], with as many phases as are proved
      enough. Algorithms that keep a matching up to date as the graph
      changes (OnlineMatching.v) start it from the flow they
      had. *)
  Definition max_flow_from (vs : list S.elt) (succs : S.elt -> list S.elt) (ls : list S.elt) (f : flow)
      : outcome flow (node S.elt) :=
    let nodes := unit_nodes vs in
    A.dinitz Bfs.visits nodes (unit_succs succs ls) (unit_weight (set_of vs) (set_of ls) (adjacency vs succs))
      Src Snk f (length nodes).

  (** [max_matching vs succs ls]: a matching with as many pairs from [ls]
      as any, read off a maximum flow of the unit network. [ls] should be
      vertices, each once. It takes [V] phases of Dinitz's algorithm at
      most, with [O(log V)] more for the sets and maps. *)
  Definition max_matching (vs : list S.elt) (succs : S.elt -> list S.elt) (ls : list S.elt) : list (S.elt * S.elt) :=
    match max_flow_from vs succs ls no_flow with
    | Maximum f _ => matched succs ls f
    | _           => []
    end.
End FlowMatching.

(** ** What is proved *)

Module FlowMatchingLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include FlowMatching ZUnit S M.
  Module DZ := DinitzLaws ZUnit NS NM.
  Module AL := DZ.EK.AL.
  Module VB := LayersLaws NS.
  Module HF := HallFlow.HallFlow S M.

  #[local] Instance elt_dec : DecEq S.elt := HF.elt_dec.

  Lemma set_of_fold x l s : S.mem x (fold_left (fun s x => S.add x s) l s) = true <-> In x l \/ S.mem x s = true.
  Proof.
    revert s. induction l as [| y l IH]; intro s; cbn [fold_left In]; [tauto |].
    rewrite IH, S.mem_add. intuition congruence.
  Qed.

  Lemma set_of_spec x l : S.mem x (set_of l) = true <-> In x l.
  Proof. unfold set_of. rewrite set_of_fold, S.mem_empty. intuition discriminate. Qed.

  Lemma set_of_mem x l : S.mem x (set_of l) = HallFlow.mem x l.
  Proof.
    destruct (HallFlow.mem x l) eqn:E.
    - apply set_of_spec, HallFlow.mem_spec, E.
    - apply not_true_iff_false. rewrite set_of_spec. apply HallFlow.mem_false, E.
  Qed.

  Lemma adjacency_fold (succs : S.elt -> list S.elt) (l : S.elt) (xs : list S.elt) m :
    M.find_opt l (fold_left (fun m u => M.add u (set_of (succs u)) m) xs m) =
    if HallFlow.mem l xs then Some (set_of (succs l)) else M.find_opt l m.
  Proof.
    revert m. induction xs as [| x xs IH]; intro m; cbn [fold_left].
    - destruct (HallFlow.mem l []) eqn:E; [apply HallFlow.mem_spec in E; destruct E | reflexivity].
    - rewrite IH. destruct (HallFlow.mem l xs) eqn:E1, (HallFlow.mem l (x :: xs)) eqn:E2.
      + reflexivity.
      + apply HallFlow.mem_spec in E1. apply HallFlow.mem_false in E2. exfalso. apply E2. right. exact E1.
      + apply HallFlow.mem_false in E1. apply HallFlow.mem_spec in E2. destruct E2 as [-> | E2]; [| contradiction].
        apply M.find_add_eq.
      + apply HallFlow.mem_false in E1, E2. rewrite M.find_add_neq; [reflexivity |]. intros ->. apply E2. left. reflexivity.
  Qed.

  Lemma adjacency_spec (vs : list S.elt) (succs : S.elt -> list S.elt) (l : S.elt) :
    M.find_opt l (adjacency vs succs) = if HallFlow.mem l vs then Some (set_of (succs l)) else None.
  Proof. unfold adjacency. rewrite adjacency_fold, M.find_empty. reflexivity. Qed.

  Lemma filter_all {B : Type} (p : B -> bool) l : (forall x, In x l -> p x = true) -> filter p l = l.
  Proof.
    induction l as [| x l IH]; intro H; cbn; [reflexivity |]. rewrite (H x (or_introl eq_refl)), IH; [reflexivity |].
    intros y Hy. apply H. right. exact Hy.
  Qed.

  Section Laws.
    Context {G : Type} {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Variables (g : G) (ls : list S.elt).
    Hypotheses (Hwf : wf g) (Hls : NoDup ls) (Hlsv : incl ls (vertices g)).

    Local Notation vs := (vertices g).
    Local Notation nodes := (unit_nodes vs).
    Local Notation usuccs := (unit_succs (succs g) ls).
    Local Notation wt := (unit_weight (set_of vs) (set_of ls) (adjacency vs (succs g))).
    Local Notation feasible F := (HallFlow.N.feasible (HallFlow.nodes g) (HallFlow.ucap g ls) Src Snk F).
    Local Notation value F := (HallFlow.N.value (HallFlow.nodes g) Src F).

    Lemma lft_node l : In l vs -> In (Lft l) nodes.
    Proof. intro Hl. right. right. apply in_or_app. left. apply in_map. exact Hl. Qed.

    Lemma rgt_node r : In r vs -> In (Rgt r) nodes.
    Proof. intro Hr. right. right. apply in_or_app. right. apply in_map. exact Hr. Qed.

    Lemma Hvs : NoDup nodes.
    Proof. exact (HallFlow.nodes_nodup g Hwf). Qed.

    Lemma Hsnd u : In u nodes -> NoDup (usuccs u).
    Proof.
      destruct u as [| | l | r]; cbn [unit_succs]; intro Hu.
      - apply nodup_map_inj; [congruence | exact Hls].
      - constructor.
      - apply nodup_map_inj; [congruence |]. apply (succs_nodup g l Hwf). exact (HallFlow.lft_in g l Hu).
      - repeat constructor. intros [].
    Qed.

    Lemma Hcl u v : In u nodes -> In v (usuccs u) -> In v nodes.
    Proof.
      destruct u as [| | l | r]; cbn [unit_succs]; intros Hu Hv.
      - apply in_map_iff in Hv as (l & <- & Hl). apply lft_node, Hlsv, Hl.
      - destruct Hv.
      - apply in_map_iff in Hv as (r & <- & Hr). apply rgt_node.
        exact (succs_closed g l r Hwf (HallFlow.lft_in g l Hu) Hr).
      - destruct Hv as [<- | []]. right. left. reflexivity.
    Qed.

    Lemma Hwt u v w : wt u v = Some w -> In u nodes /\ In v (usuccs u).
    Proof.
      destruct u as [| | l | r], v as [| | l' | r']; cbn [unit_weight]; intro E; try discriminate.
      - destruct (S.mem l' (set_of ls)) eqn:El; [| discriminate]. apply set_of_spec in El.
        split; [left; reflexivity | apply in_map, El].
      - rewrite adjacency_spec in E. destruct (HallFlow.mem l vs) eqn:El; [| discriminate].
        destruct (S.mem r' (set_of (succs g l))) eqn:Er; [| discriminate].
        apply HallFlow.mem_spec in El. apply set_of_spec in Er. split; [apply lft_node, El | apply in_map, Er].
      - destruct (S.mem r (set_of vs)) eqn:Er; [| discriminate]. apply set_of_spec in Er.
        split; [apply rgt_node, Er | left; reflexivity].
    Qed.

    (** The network of the matching is one ([net_ok], Augmenting.v). *)
    Lemma Hnet : net_ok nodes usuccs wt.
    Proof. split; [exact Hvs | exact Hsnd | exact Hcl | exact Hwt]. Qed.

    (** The capacities are those of HallFlow.v. *)
    Lemma cap_ucap u v : AL.cap wt u v = HallFlow.ucap g ls u v.
    Proof.
      unfold AL.cap. destruct u as [| | l | r], v as [| | l' | r']; cbn [unit_weight HallFlow.ucap]; try reflexivity.
      - rewrite set_of_mem. destruct (HallFlow.mem _ _); reflexivity.
      - rewrite adjacency_spec. destruct (HallFlow.mem l vs); [| reflexivity]. cbn [andb].
        rewrite set_of_mem. destruct (HallFlow.mem _ _); reflexivity.
      - rewrite set_of_mem. destruct (HallFlow.mem _ _); reflexivity.
    Qed.

    Lemma feasible_iff F : AL.N.feasible nodes (AL.cap wt) Src Snk F <-> feasible F.
    Proof.
      split; intros [H1 H2 H3]; constructor; try exact H1; try exact H3; intros u v.
      - rewrite <- cap_ucap. exact (H2 u v).
      - rewrite cap_ucap. exact (H2 u v).
    Qed.

    Lemma no_flow_feasible : AL.N.feasible nodes (AL.cap wt) Src Snk (AL.fget NM.empty).
    Proof.
      assert (E : forall u v, AL.fget NM.empty u v = 0%Z).
      { intros u v. unfold AL.fget. rewrite NM.find_empty. reflexivity. }
      constructor.
      - intros u v. rewrite E. reflexivity.
      - intros u v. rewrite E. apply (AL.cap_nonneg wt).
      - intros v _ _ _. unfold AL.N.outflow, AL.N.inflow. rewrite !AL.N.sum_zero; [reflexivity | |]; intros x _; apply E.
    Qed.

    (** [max_matching] reads its pairs off a maximum flow. *)
    Lemma max_matching_flow : exists F, feasible F /\ (forall F', feasible F' -> (value F' <= value F)%Z) /\
      max_matching vs (succs g) ls = HallFlow.fms g ls F.
    Proof.
      unfold max_matching, max_flow_from, no_flow. cbv zeta.
      pose proof (DZ.dinitz_spec nodes usuccs wt Hnet Bfs.visits Src Snk NM.empty (length nodes)
                    VB.visits_ok_layers VB.levels_ok_layers VB.closer_ok_layers) as Hspec.
      pose proof (DZ.dinitz_total nodes usuccs wt Hnet Bfs.visits Src Snk NM.empty (length nodes)
                    VB.visits_ok_layers VB.levels_ok_layers VB.closer_ok_layers (le_n _)) as Htot.
      change (match AL.dinitz Bfs.visits nodes usuccs wt Src Snk NM.empty (length nodes) with
              | Stopped _ => False | _ => True end) in Htot.
      change (A.dinitz Bfs.visits) with (AL.dinitz Bfs.visits).
      destruct (AL.dinitz _ _ _ _ _ _ _ _) as [f cut | f |].
      - destruct Hspec as (Hf & _ & _ & _ & Hmax & _). exists (AL.fget f). split; [| split].
        + apply feasible_iff, Hf.
        + intros F' HF'. apply Z.leb_le. apply Hmax. apply feasible_iff, HF'.
        + unfold matched, HallFlow.fms. apply flat_map_ext. intro l. f_equal. apply filter_ext. intro r.
          unfold A.eqw. change ZUnit.leb with Z.leb. change ZUnit.one with 1%Z.
          change (A.fget f (Lft l) (Rgt r)) with (AL.fget f (Lft l) (Rgt r)).
          generalize (AL.fget f (Lft l) (Rgt r)). intro x.
          destruct (Z.leb_spec x 1), (Z.leb_spec 1 x), (Z.eqb_spec x 1); first [reflexivity | lia].
      - contradiction.
      - exfalso. destruct Hspec as [E | [E | [E | E]]].
        + discriminate.
        + apply E. left. reflexivity.
        + apply E. right. left. reflexivity.
        + exact (E no_flow_feasible).
    Qed.

    (** What [max_matching] gives is a matching, with its pairs from [ls],
        and no matching with its pairs from [ls] has more. *)
    Theorem max_matching_spec :
      let ms := max_matching vs (succs g) ls in
      matching g ms /\ (forall l r, In (l, r) ms -> In l ls) /\
      forall ms', matching g ms' -> (forall l r, In (l, r) ms' -> In l ls) -> length ms' <= length ms.
    Proof.
      cbv zeta. destruct max_matching_flow as (F & HF & Hmax & ->).
      destruct (HallFlow.max_flow_matching g ls Hwf Hls Hlsv F HF Hmax) as (H1 & H2 & H3).
      split; [exact H1 |]. split; [exact H2 |]. intros ms' Hm Hl.
      specialize (H3 ms' Hm). unfold HallFlow.ms' in H3. rewrite filter_all in H3; [exact H3 |].
      intros [l r] Hin. apply HallFlow.mem_spec. exact (Hl l r Hin).
    Qed.

    (** It has [length ls] pairs exactly when Hall's condition holds. *)
    Theorem max_matching_hall : hall_condition g ls <-> length (max_matching vs (succs g) ls) = length ls.
    Proof.
      destruct max_matching_flow as (F & HF & Hmax & ->).
      rewrite (HF.hall_max_flow g ls Hwf Hls Hlsv F HF Hmax).
      destruct (HallFlow.flow_matching g ls Hwf Hls Hlsv F HF) as (_ & _ & ->). lia.
    Qed.

    (** And then it saturates [ls]. *)
    Theorem max_matching_saturates : hall_condition g ls -> saturates (max_matching vs (succs g) ls) ls.
    Proof.
      intros Hh. apply max_matching_hall in Hh. destruct max_matching_spec as (Hm & Hl & _).
      set (ms := max_matching vs (succs g) ls) in *.
      assert (Hincl : incl (map fst ms) ls).
      { intros l Hin. apply in_map_iff in Hin as ([a b] & E & Hab). cbn in E. subst a. exact (Hl l b Hab). }
      intros l Hin. assert (Hl' : In l (map fst ms)).
      { destruct (in_dec dec_eq l (map fst ms)) as [Hx | Hx]; [exact Hx | exfalso].
        assert (Hsub : incl (map fst ms) (remove dec_eq l ls)).
        { intros x Hx'. apply in_in_remove; [intros ->; contradiction | exact (Hincl x Hx')]. }
        pose proof (NoDup_incl_length (match_left _ _ Hm) Hsub) as Hlen.
        pose proof (remove_length_lt dec_eq ls l Hin) as Hlt. rewrite length_map in Hlen. lia. }
      apply in_map_iff in Hl' as ([a r] & E & Hr). cbn in E. subst a. exists r. exact Hr.
    Qed.
  End Laws.
End FlowMatchingLaws.
