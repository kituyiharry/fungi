(** * Matchings as flows

    A matching problem is a flow problem. From a graph [g] and the vertices
    [ls] to match, the unit network ([nodes], [ucap]) has a source [Src], a
    sink [Snk], and two copies of each vertex, one on the left ([Lft]) and
    one on the right ([Rgt]). Every pair has capacity [1] or [0]:
    - [Src -> Lft l], for each [l] of [ls];
    - [Lft l -> Rgt r], for each edge [l -> r] of [g];
    - [Rgt r -> Snk], for each vertex [r].
    The two copies keep the sides apart, so the graph need not be bipartite:
    as in Bipartite.v of the matchings, a vertex may be on the left of one
    pair and on the right of another.

    - [flow_upper]: no flow is worth more than [length ls], which is the
      capacity of the cut around the source.
    - [matching_flow]: a matching that saturates [ls] gives a flow worth
      [length ls]: one unit along each of its pairs.
    - [flow_hall]: a flow worth [length ls] gives Hall's condition on
      [ls]. Any [s] of [ls], and [t] that covers it, make a cut: the
      source, the left copies of [s], the right copies of [t]. Its capacity
      is [length ls - length s + length t] at most, and no flow is worth
      more ([weak_duality]).
    - [HallFlow], with Hall's theorem (matching/Augment.v): Hall's condition
      holds on [ls] exactly when some flow is worth [length ls]
      ([hall_flow]), so exactly when a maximum flow, such as the one that
      [max_flow] finds (Augmenting.v), is worth that
      ([hall_max_flow]). Matching by flows and matching by augmenting
      paths decide the same thing.

    The flows here are any functions from pairs of nodes to integers: the
    theorems hold of every flow, not only of those the algorithm builds. *)

From Stdlib Require Import List Bool ZArith Lia Permutation.
Import ListNotations.
From Fungi.spec Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Import Walks Johnson.
From Fungi.algo.matching Require Import Bipartite.
From Fungi.algo.matching Require Augment.
From Fungi.algo.flow Require Import Network.

Local Open Scope Z_scope.

(** ** Integers *)

(** The integers, as capacities and flows. *)
Module ZGroup <: LawfulPathGroupSig.
  Definition t    : Type := Z.
  Definition zero : t := 0.
  Definition add  : t -> t -> t := Z.add.
  Definition leb  : t -> t -> bool := Z.leb.
  Definition sub  : t -> t -> t := Z.sub.
  Lemma add_assoc x y z : add x (add y z) = add (add x y) z.
  Proof. apply Z.add_assoc. Qed.
  Lemma add_0_l x : add zero x = x.
  Proof. reflexivity. Qed.
  Lemma add_0_r x : add x zero = x.
  Proof. apply Z.add_0_r. Qed.
  Lemma add_comm x y : add x y = add y x.
  Proof. apply Z.add_comm. Qed.
  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. unfold leb. rewrite !Z.leb_le. lia. Qed.
  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. unfold leb. rewrite !Z.leb_le. lia. Qed.
  Lemma leb_antisym x y : leb x y = true -> leb y x = true -> x = y.
  Proof. unfold leb. rewrite !Z.leb_le. lia. Qed.
  Lemma add_leb_mono x y z : leb x y = true -> leb (add x z) (add y z) = true.
  Proof. unfold leb, add. rewrite !Z.leb_le. lia. Qed.
  Lemma add_leb_cancel x y z : leb (add x z) (add y z) = true -> leb x y = true.
  Proof. unfold leb, add. rewrite !Z.leb_le. lia. Qed.
  Lemma sub_add x y : add (sub x y) y = x.
  Proof. unfold add, sub. lia. Qed.
End ZGroup.

Module N := Network ZGroup.

(** ** Sums of integers *)

Section Sums.
  Context {A : Type}.
  Implicit Types (l : list A) (h k : A -> Z) (p : A -> bool).

  Definition ind (b : bool) : Z := if b then 1 else 0.

  Lemma sum_nil h : N.sum [] h = 0.
  Proof. reflexivity. Qed.

  Lemma sum_cons x l h : N.sum (x :: l) h = h x + N.sum l h.
  Proof. reflexivity. Qed.

  Lemma sum_app l1 l2 h : N.sum (l1 ++ l2) h = N.sum l1 h + N.sum l2 h.
  Proof. induction l1 as [| x l IH]; cbn [app]; rewrite ?sum_cons, ?IH; cbn; lia. Qed.

  Lemma sum_zero l h : (forall x, In x l -> h x = 0) -> N.sum l h = 0.
  Proof. exact (N.sum_zero l h). Qed.

  Lemma sum_ext l h k : (forall x, In x l -> h x = k x) -> N.sum l h = N.sum l k.
  Proof. exact (N.sum_ext l h k). Qed.

  Lemma sum_plus l h k : N.sum l (fun x => h x + k x) = N.sum l h + N.sum l k.
  Proof. exact (N.sum_add l h k). Qed.

  Lemma sum_le l h k : (forall x, In x l -> h x <= k x) -> N.sum l h <= N.sum l k.
  Proof.
    induction l as [| x l IH]; intro H; [cbn; lia |]. rewrite !sum_cons.
    pose proof (H x (or_introl eq_refl)). pose proof (IH (fun y Hy => H y (or_intror Hy))). lia.
  Qed.

  Lemma sum_filter l p h : N.sum (filter p l) h = N.sum l (fun x => if p x then h x else 0).
  Proof.
    induction l as [| x l IH]; [reflexivity |]. cbn [filter].
    rewrite (sum_cons x l). cbv beta. destruct (p x); rewrite ?sum_cons, IH; lia.
  Qed.

  Lemma sum_ind_length l p : N.sum l (fun x => ind (p x)) = Z.of_nat (length (filter p l)).
  Proof.
    induction l as [| x l IH]; [reflexivity |]. rewrite sum_cons, IH. cbn [filter].
    destruct (p x); cbn [ind length]; lia.
  Qed.

  Lemma sum_ind_none l p : (forall x, In x l -> p x = false) -> N.sum l (fun x => ind (p x)) = 0.
  Proof. intro H. apply sum_zero. intros x Hx. rewrite (H x Hx). reflexivity. Qed.

  Lemma sum_ind_one l p x0 : NoDup l -> In x0 l -> p x0 = true ->
    (forall x, In x l -> p x = true -> x = x0) -> N.sum l (fun x => ind (p x)) = 1.
  Proof.
    induction l as [| a l IH]; intros Hnd Hx0 Hp Hu; [destruct Hx0 |].
    apply NoDup_cons_iff in Hnd as [Ha Hnd]. rewrite sum_cons. destruct Hx0 as [-> | Hx0].
    - rewrite Hp, sum_ind_none; [reflexivity |]. intros x Hx.
      destruct (p x) eqn:E; [| reflexivity]. rewrite (Hu x (or_intror Hx) E) in Hx. contradiction.
    - destruct (p a) eqn:E.
      + pose proof (Hu a (or_introl eq_refl) E) as ->. contradiction.
      + rewrite IH; [reflexivity | exact Hnd | exact Hx0 | exact Hp |].
        intros x Hx. exact (Hu x (or_intror Hx)).
  Qed.

  Lemma sum_map {B : Type} (f : B -> A) (l : list B) h : N.sum (map f l) h = N.sum l (fun x => h (f x)).
  Proof. induction l as [| x l IH]; [reflexivity |]. cbn [map]. rewrite !sum_cons, IH. reflexivity. Qed.

  Context `{DecEq A}.

  Definition mem (x : A) l : bool := if in_dec dec_eq x l then true else false.

  Lemma mem_spec x l : mem x l = true <-> In x l.
  Proof. unfold mem. destruct (in_dec dec_eq x l); split; congruence || tauto. Qed.

  Lemma mem_false x l : mem x l = false <-> ~ In x l.
  Proof. rewrite <- not_true_iff_false, mem_spec. tauto. Qed.

  (** Counting the vertices of [m] among those of [l]. *)
  Lemma count_mem l m : NoDup l -> NoDup m -> incl m l -> N.sum l (fun x => ind (mem x m)) = Z.of_nat (length m).
  Proof.
    intros Hl Hm Hml. rewrite sum_ind_length. f_equal. apply Permutation_length, NoDup_Permutation.
    - apply NoDup_filter, Hl.
    - exact Hm.
    - intro x. rewrite filter_In, mem_spec. split; [tauto |]. intro Hx. split; [exact (Hml x Hx) | exact Hx].
  Qed.

  Lemma count_mem_le l m : NoDup l -> N.sum l (fun x => ind (mem x m)) <= Z.of_nat (length m).
  Proof.
    intro Hl. rewrite sum_ind_length. apply Nat2Z.inj_le, NoDup_incl_length; [apply NoDup_filter, Hl |].
    intros x Hx. apply filter_In in Hx as [_ Hx]. apply mem_spec, Hx.
  Qed.
End Sums.

(** ** The unit network *)

Inductive node (V : Type) : Type :=
| Src
| Snk
| Lft (v : V)
| Rgt (v : V).
Arguments Src {V}.
Arguments Snk {V}.
Arguments Lft {V}.
Arguments Rgt {V}.

Section Unit.
  Context {V G : Type} `{GraphLaws V G} `{DecEq V}.
  Variables (g : G) (ls : list V).
  Hypotheses (Hwf : wf g) (Hls : NoDup ls) (Hlsv : incl ls (vertices g)).

  Local Notation vs := (vertices g).

  (** The nodes of the network. *)
  Definition nodes : list (node V) := Src :: Snk :: map Lft vs ++ map Rgt vs.

  (** The capacities: [1] on the pairs above, [0] on the others. *)
  Definition ucap (u v : node V) : Z :=
    match u, v with
    | Src, Lft l   => ind (mem l ls)
    | Lft l, Rgt r => ind (mem l vs && mem r (succs g l))
    | Rgt r, Snk   => ind (mem r vs)
    | _, _         => 0
    end.

  Local Notation feasible f := (N.feasible nodes ucap Src Snk f).
  Local Notation value f := (N.value nodes Src f).

  Lemma vs_nodup : NoDup vs.
  Proof. exact (vertices_nodup g Hwf). Qed.

  Lemma nodup_map_inj {B : Type} (f : V -> B) (l : list V) :
    (forall x y, f x = f y -> x = y) -> NoDup l -> NoDup (map f l).
  Proof.
    intros Hf. induction 1 as [| x l Hx _ IH]; constructor; [| exact IH].
    intro Hin. apply in_map_iff in Hin as (y & E & Hy). rewrite (Hf _ _ E) in Hy. contradiction.
  Qed.

  Lemma nodes_nodup : NoDup nodes.
  Proof.
    unfold nodes. pose proof vs_nodup as Hvs. constructor; [| constructor].
    - intros [E | Hin]; [discriminate |]. rewrite in_app_iff, !in_map_iff in Hin.
      destruct Hin as [(? & E & _) | (? & E & _)]; discriminate.
    - rewrite in_app_iff, !in_map_iff. intros [(? & E & _) | (? & E & _)]; discriminate.
    - apply NoDup_app.
      + apply nodup_map_inj; [intros x y E; injection E; tauto | exact Hvs].
      + apply nodup_map_inj; [intros x y E; injection E; tauto | exact Hvs].
      + intros x Hx Hx'. apply in_map_iff in Hx as (a & <- & _). apply in_map_iff in Hx' as (b & E & _).
        discriminate.
  Qed.

  Lemma src_in : In Src nodes.
  Proof. left. reflexivity. Qed.

  Lemma lft_in l : In (Lft l) nodes -> In l vs.
  Proof.
    intros [E | [E | Hin]]; [discriminate | discriminate |].
    apply in_app_iff in Hin as [Hin | Hin]; apply in_map_iff in Hin as (x & E & Hx);
      [injection E as <-; exact Hx | discriminate].
  Qed.

  Lemma rgt_in r : In (Rgt r) nodes -> In r vs.
  Proof.
    intros [E | [E | Hin]]; [discriminate | discriminate |].
    apply in_app_iff in Hin as [Hin | Hin]; apply in_map_iff in Hin as (x & E & Hx);
      [discriminate | injection E as <-; exact Hx].
  Qed.

  Lemma sum_nodes (h : node V -> Z) :
    N.sum nodes h = h Src + h Snk + N.sum vs (fun v => h (Lft v)) + N.sum vs (fun v => h (Rgt v)).
  Proof. unfold nodes. rewrite !sum_cons, sum_app, !sum_map. lia. Qed.

  Lemma cut_cap_ind S : N.cut_cap nodes ucap S =
    N.sum nodes (fun u => if S u then N.sum nodes (fun v => if negb (S v) then ucap u v else 0) else 0).
  Proof.
    unfold N.cut_cap, N.inside, N.outside. rewrite sum_filter. apply sum_ext. intros u _.
    destruct (S u); [apply sum_filter | reflexivity].
  Qed.

  Lemma ind_nonneg b : 0 <= ind b.
  Proof. destruct b; cbn; lia. Qed.

  Lemma ind_le a b : (a = true -> b = true) -> ind a <= ind b.
  Proof. destruct a, b; cbn; intuition (try discriminate; lia). Qed.

  Lemma edge_cap l r : edge g l r -> mem l vs && mem r (succs g l) = true.
  Proof. intros [Hl Hr]. apply andb_true_iff. split; apply mem_spec; assumption. Qed.

  (** *** No flow is worth more than [length ls] *)

  Definition src_only (x : node V) : bool := match x with Src => true | _ => false end.

  Lemma cut_src : N.cut_cap nodes ucap src_only = Z.of_nat (length ls).
  Proof.
    rewrite cut_cap_ind, sum_nodes. cbn -[N.sum ind mem nodes].
    rewrite sum_nodes. cbn -[N.sum ind mem nodes].
    rewrite !(sum_zero vs (fun _ => 0)) by reflexivity.
    rewrite (count_mem vs ls vs_nodup Hls Hlsv). lia.
  Qed.

  Theorem flow_upper f : feasible f -> value f <= Z.of_nat (length ls).
  Proof.
    intro Hf. rewrite <- cut_src. apply Z.leb_le.
    exact (N.weak_duality nodes ucap Src Snk nodes_nodup src_in f src_only Hf (conj eq_refl eq_refl)).
  Qed.

  (** *** A matching gives a flow *)

  Section FromMatching.
    Variable ms : list (V * V).
    Hypotheses (Hm : matching g ms) (Hsat : saturates ms ls).

    (** The pairs of [ms] with their left vertex in [ls]. *)
    Definition ms' : list (V * V) := filter (fun p => mem (fst p) ls) ms.

    Definition pmem (l r : V) : bool :=
      existsb (fun p => (if dec_eq (fst p) l then true else false) && (if dec_eq (snd p) r then true else false)) ms'.

    Lemma pmem_spec l r : pmem l r = true <-> In (l, r) ms'.
    Proof.
      unfold pmem. rewrite existsb_exists. split.
      - intros ([a b] & Hab & E). cbn in E.
        destruct (dec_eq a l), (dec_eq b r); try discriminate. subst. exact Hab.
      - intro Hin. exists (l, r). split; [exact Hin |]. cbn.
        destruct (dec_eq l l), (dec_eq r r); cbn; try reflexivity; congruence.
    Qed.

    Lemma in_ms' l r : In (l, r) ms' <-> In (l, r) ms /\ In l ls.
    Proof. unfold ms'. rewrite filter_In, mem_spec. reflexivity. Qed.

    Lemma nodup_map_filter (h : V * V -> V) p (l : list (V * V)) :
      NoDup (map h l) -> NoDup (map h (filter p l)).
    Proof.
      induction l as [| x l IH]; [constructor |]. cbn. intro Hnd. apply NoDup_cons_iff in Hnd as [Hx Hnd].
      destruct (p x); [| exact (IH Hnd)]. cbn. constructor; [| exact (IH Hnd)].
      intro Hin. apply Hx. apply in_map_iff in Hin as (y & E & Hy). apply filter_In in Hy as [Hy _].
      rewrite <- E. apply in_map, Hy.
    Qed.

    Lemma ms'_fst : NoDup (map fst ms').
    Proof. apply nodup_map_filter, (match_left _ _ Hm). Qed.

    Lemma ms'_snd : NoDup (map snd ms').
    Proof. apply nodup_map_filter, (match_right _ _ Hm). Qed.

    Lemma ms'_edge l r : In (l, r) ms' -> edge g l r.
    Proof. intro H'. apply in_ms' in H' as [H' _]. exact (match_edge _ _ Hm l r H'). Qed.

    (** One unit along each pair. *)
    Definition mflow (u v : node V) : Z :=
      match u, v with
      | Src, Lft l   => ind (mem l ls)
      | Lft l, Rgt r => ind (pmem l r)
      | Rgt r, Snk   => ind (mem r (map snd ms'))
      | _, _         => 0
      end.

    Lemma mflow_feasible : feasible mflow.
    Proof.
      constructor.
      - intros [| | l | r] [| | l' | r']; cbn -[ind mem pmem]; try reflexivity; apply Z.leb_le; apply ind_nonneg.
      - intros [| | l | r] [| | l' | r']; cbn -[ind mem pmem]; try reflexivity; apply Z.leb_le.
        + apply ind_le. tauto.
        + apply ind_le. intro E. apply pmem_spec, ms'_edge, edge_cap in E. exact E.
        + apply ind_le. intro E. apply mem_spec in E. apply in_map_iff in E as ([l r0] & E & Hin).
          cbn in E. subst r0. apply ms'_edge in Hin as [Hl Hr]. apply mem_spec.
          exact (succs_closed g l r Hwf Hl Hr).
      - intros [| | l | r] Hv Hs Ht; [congruence | congruence | |].
        + apply lft_in in Hv. unfold N.outflow, N.inflow. rewrite !sum_nodes. cbn -[N.sum ind mem pmem].
          rewrite !(sum_zero vs (fun _ => 0)) by reflexivity.
          destruct (mem l ls) eqn:E.
          * apply mem_spec in E. destruct (Hsat l E) as [r0 Hr0].
            assert (Hp0 : In (l, r0) ms') by (apply in_ms'; split; assumption).
            rewrite (sum_ind_one vs (pmem l) r0 vs_nodup).
            -- cbn. lia.
            -- destruct (ms'_edge l r0 Hp0) as [Hl Hr]. exact (succs_closed g l r0 Hwf Hl Hr).
            -- apply pmem_spec, Hp0.
            -- intros r _ Er. apply pmem_spec in Er. exact (nodup_fst_pair ms' l r r0 ms'_fst Er Hp0).
          * rewrite sum_ind_none; [cbn; lia |]. intros r _. apply not_true_iff_false. intro Er.
            apply pmem_spec, in_ms' in Er as [_ Hl]. apply mem_false in E. contradiction.
        + apply rgt_in in Hv. unfold N.outflow, N.inflow. rewrite !sum_nodes. cbn -[N.sum ind mem pmem].
          rewrite !(sum_zero vs (fun _ => 0)) by reflexivity.
          destruct (mem r (map snd ms')) eqn:E.
          * apply mem_spec, in_map_iff in E as ([l0 r0] & E & Hp0). cbn in E. subst r0.
            rewrite (sum_ind_one vs (fun l => pmem l r) l0 vs_nodup).
            -- cbn. lia.
            -- exact (proj1 (ms'_edge l0 r Hp0)).
            -- apply pmem_spec, Hp0.
            -- intros l _ El. apply pmem_spec in El. exact (nodup_snd_pair ms' l l0 r ms'_snd El Hp0).
          * rewrite sum_ind_none; [cbn; lia |]. intros l _. apply not_true_iff_false. intro El.
            apply pmem_spec in El. apply mem_false in E. apply E. apply in_map_iff. exists (l, r). auto.
    Qed.

    Lemma mflow_value : value mflow = Z.of_nat (length ls).
    Proof.
      unfold N.value, N.outflow, N.inflow. rewrite !sum_nodes. cbn -[N.sum ind mem pmem].
      rewrite !(sum_zero vs (fun _ => 0)) by reflexivity.
      rewrite (count_mem vs ls vs_nodup Hls Hlsv). unfold ZGroup.sub. lia.
    Qed.
  End FromMatching.

  Theorem matching_flow ms : matching g ms -> saturates ms ls ->
    exists f, feasible f /\ value f = Z.of_nat (length ls).
  Proof. intros Hm Hs. exists (mflow ms). split; [exact (mflow_feasible ms Hm Hs) | apply mflow_value]. Qed.

  (** *** A flow worth [length ls] gives Hall's condition *)

  Definition cut_of (s t : list V) (x : node V) : bool :=
    match x with
    | Src   => true
    | Snk   => false
    | Lft l => mem l s
    | Rgt r => mem r t
    end.

  Lemma cut_of_cap s t : covers g s t ->
    N.cut_cap nodes ucap (cut_of s t) =
    N.sum vs (fun x => if mem x s then 0 else ind (mem x ls)) + N.sum vs (fun r => if mem r t then ind (mem r vs) else 0).
  Proof.
    intro Hcov. rewrite cut_cap_ind, sum_nodes. cbn -[N.sum ind mem nodes].
    rewrite sum_nodes. cbn -[N.sum ind mem nodes].
    rewrite (sum_zero vs (fun v => if negb (mem v t) then 0 else 0)) by (intros x _; destruct (negb (mem x t)); reflexivity).
    rewrite (sum_ext vs (fun v => if negb (mem v s) then ind (mem v ls) else 0)
                        (fun x => if mem x s then 0 else ind (mem x ls))) by (intros x _; destruct (mem x s); reflexivity).
    rewrite (sum_zero vs (fun l => if mem l s then _ else 0)).
    2: { intros l _. destruct (mem l s) eqn:Es; [| reflexivity]. rewrite sum_nodes. cbn -[N.sum ind mem nodes].
         rewrite (sum_zero vs (fun v => if negb (mem v s) then 0 else 0)) by (intros x _; destruct (negb (mem x s)); reflexivity).
         rewrite (sum_zero vs (fun r => if negb (mem r t) then _ else 0)); [lia |].
         intros r _. destruct (mem r t) eqn:Et; cbn [negb]; [reflexivity |].
         destruct (mem l vs && mem r (succs g l)) eqn:Ee; [| reflexivity]. exfalso.
         apply andb_true_iff in Ee as [Hl Hr]. apply mem_spec in Hl, Hr, Es. apply mem_false in Et.
         exact (Et (Hcov l r Es (conj Hl Hr))). }
    rewrite (sum_ext vs (fun r => if mem r t then _ else 0) (fun r => if mem r t then ind (mem r vs) else 0)).
    2: { intros r _. destruct (mem r t); [| reflexivity]. rewrite sum_nodes. cbn -[N.sum ind mem nodes].
         rewrite (sum_zero vs (fun v => if negb (mem v s) then 0 else 0)) by (intros x _; destruct (negb (mem x s)); reflexivity).
         rewrite (sum_zero vs (fun v => if negb (mem v t) then 0 else 0)) by (intros x _; destruct (negb (mem x t)); reflexivity).
         lia. }
    change ZGroup.t with Z. lia.
  Qed.

  Theorem flow_hall f : feasible f -> value f = Z.of_nat (length ls) -> hall_condition g ls.
  Proof.
    intros Hf Hv s t Hs Hsl Hcov.
    pose proof (N.weak_duality nodes ucap Src Snk nodes_nodup src_in f (cut_of s t) Hf (conj eq_refl eq_refl)) as W.
    apply Z.leb_le in W. rewrite Hv, cut_of_cap in W by exact Hcov.
    assert (Hsv : incl s vs) by (intros x Hx; exact (Hlsv x (Hsl x Hx))).
    assert (HA : N.sum vs (fun x => ind (mem x ls)) =
                 N.sum vs (fun x => ind (mem x s)) + N.sum vs (fun x => if mem x s then 0 else ind (mem x ls))).
    { rewrite <- sum_plus. apply sum_ext. intros x _. destruct (mem x s) eqn:E; cbn [ind]; [| lia].
      apply mem_spec in E. assert (E' : mem x ls = true) by (apply mem_spec, Hsl, E). rewrite E'. reflexivity. }
    rewrite (count_mem vs ls vs_nodup Hls Hlsv), (count_mem vs s vs_nodup Hs Hsv) in HA.
    assert (HB : N.sum vs (fun r => if mem r t then ind (mem r vs) else 0) <= Z.of_nat (length t)).
    { eapply Z.le_trans; [| exact (count_mem_le vs t vs_nodup)]. apply sum_le. intros r _.
      destruct (mem r t), (mem r vs); cbn; lia. }
    lia.
  Qed.
End Unit.

(** ** With Hall's theorem *)

Module HallFlow (S : SetSig) (M : MapSig with Definition key := S.elt).
  Module AL := Augment.AugmentLaws S M.

  #[local] Instance elt_dec : DecEq S.elt := AL.SF.eq_dec.

  Section Laws.
    Context {G : Type} {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Variables (g : G) (ls : list S.elt).
    Hypotheses (Hwf : wf g) (Hls : NoDup ls) (Hlsv : incl ls (vertices g)).

    Local Notation feasible f := (N.feasible (nodes g) (ucap g ls) Src Snk f).
    Local Notation value f := (N.value (nodes g) Src f).

    (** Hall's condition holds on [ls] exactly when a flow of the unit
        network is worth [length ls]. *)
    Theorem hall_flow : hall_condition g ls <-> exists f, feasible f /\ value f = Z.of_nat (length ls).
    Proof.
      rewrite (AL.hall_theorem g Hwf ls). split.
      - intros (ms & Hm & Hs). exact (matching_flow g ls Hwf Hls Hlsv ms Hm Hs).
      - intros (f & Hf & Hv). apply (AL.hall_theorem g Hwf ls). exact (flow_hall g ls Hwf Hls Hlsv f Hf Hv).
    Qed.

    (** So a maximum flow decides it: Hall's condition holds exactly when a
        maximum flow is worth [length ls]. *)
    Theorem hall_max_flow f : feasible f -> (forall f', feasible f' -> value f' <= value f) ->
      hall_condition g ls <-> value f = Z.of_nat (length ls).
    Proof.
      intros Hf Hmax. rewrite hall_flow. split.
      - intros (f' & Hf' & Hv). pose proof (Hmax f' Hf'). pose proof (flow_upper g ls Hwf Hls Hlsv f Hf). lia.
      - intro Hv. exists f. split; assumption.
    Qed.
  End Laws.
End HallFlow.
