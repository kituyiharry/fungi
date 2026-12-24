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
    - [flow_matching]: a flow gives a matching, from [ls], with as many
      pairs as the flow is worth: the pairs [(l, r)] with a unit of flow
      along [Lft l -> Rgt r] ([fms]). The capacities are [0] and [1], so
      each flow is too, and what comes into [Rgt r], or leaves [Lft l], is
      [1] at most. [matching_value]: a matching gives a flow worth its
      pairs from [ls]. So a maximum flow gives a maximum matching
      ([max_flow_matching]); FlowMatching.v runs it.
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

(** The nodes of the unit network: the source, the sink, and a left and a
    right copy of each vertex. *)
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
    Hypothesis Hm : matching g ms.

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

    Lemma ms'_vertex l : In l (map fst ms') -> In l vs.
    Proof. intro H'. apply in_map_iff in H' as ([a b] & E & Hab). cbn in E. subst a. exact (proj1 (ms'_edge l b Hab)). Qed.

    (** One unit along each pair. *)
    Definition mflow (u v : node V) : Z :=
      match u, v with
      | Src, Lft l   => ind (mem l (map fst ms'))
      | Lft l, Rgt r => ind (pmem l r)
      | Rgt r, Snk   => ind (mem r (map snd ms'))
      | _, _         => 0
      end.

    Lemma mflow_feasible : feasible mflow.
    Proof.
      constructor.
      - intros [| | l | r] [| | l' | r']; cbn -[ind mem pmem]; try reflexivity; apply Z.leb_le; apply ind_nonneg.
      - intros [| | l | r] [| | l' | r']; cbn -[ind mem pmem]; try reflexivity; apply Z.leb_le.
        + apply ind_le. intro E. apply mem_spec in E. apply mem_spec.
          apply in_map_iff in E as ([a b] & E & Hab). cbn in E. subst a. exact (proj2 (proj1 (in_ms' l' b) Hab)).
        + apply ind_le. intro E. apply pmem_spec, ms'_edge, edge_cap in E. exact E.
        + apply ind_le. intro E. apply mem_spec in E. apply in_map_iff in E as ([l r0] & E & Hin).
          cbn in E. subst r0. apply ms'_edge in Hin as [Hl Hr]. apply mem_spec.
          exact (succs_closed g l r Hwf Hl Hr).
      - intros [| | l | r] Hv Hs Ht; [congruence | congruence | |].
        + apply lft_in in Hv. unfold N.outflow, N.inflow. rewrite !sum_nodes. cbn -[N.sum ind mem pmem].
          rewrite !(sum_zero vs (fun _ => 0)) by reflexivity.
          destruct (mem l (map fst ms')) eqn:E.
          * apply mem_spec, in_map_iff in E as ([l1 r0] & E & Hp0). cbn in E. subst l1.
            rewrite (sum_ind_one vs (pmem l) r0 vs_nodup).
            -- cbn. lia.
            -- destruct (ms'_edge l r0 Hp0) as [Hl Hr]. exact (succs_closed g l r0 Hwf Hl Hr).
            -- apply pmem_spec, Hp0.
            -- intros r _ Er. apply pmem_spec in Er. exact (nodup_fst_pair ms' l r r0 ms'_fst Er Hp0).
          * rewrite sum_ind_none; [cbn; lia |]. intros r _. apply not_true_iff_false. intro Er.
            apply pmem_spec in Er. apply mem_false in E. apply E. apply in_map_iff. exists (l, r). auto.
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

    Lemma mflow_value : value mflow = Z.of_nat (length ms').
    Proof.
      unfold N.value, N.outflow, N.inflow. rewrite !sum_nodes. cbn -[N.sum ind mem pmem].
      rewrite !(sum_zero vs (fun _ => 0)) by reflexivity.
      rewrite (count_mem vs (map fst ms') vs_nodup ms'_fst ms'_vertex), length_map. unfold ZGroup.sub. lia.
    Qed.
  End FromMatching.

  (** A matching gives a flow worth as many of its pairs as start in [ls]. *)
  Theorem matching_value ms : matching g ms -> exists f, feasible f /\ value f = Z.of_nat (length (ms' ms)).
  Proof. intros Hm. exists (mflow ms). split; [exact (mflow_feasible ms Hm) | exact (mflow_value ms Hm)]. Qed.

  Theorem matching_flow ms : matching g ms -> saturates ms ls ->
    exists f, feasible f /\ value f = Z.of_nat (length ls).
  Proof.
    intros Hm Hs. destruct (matching_value ms Hm) as (f & Hf & Hv). exists f. split; [exact Hf |]. rewrite Hv.
    f_equal. rewrite <- (length_map fst). apply Nat.le_antisymm.
    - apply NoDup_incl_length; [exact (ms'_fst ms Hm) |]. intros l Hl.
      apply in_map_iff in Hl as ([a b] & E & Hab). cbn in E. subst a. exact (proj2 (proj1 (in_ms' ms l b) Hab)).
    - apply NoDup_incl_length; [exact Hls |]. intros l Hl. destruct (Hs l Hl) as [r Hr].
      apply in_map_iff. exists (l, r). split; [reflexivity |]. apply in_ms'. split; assumption.
  Qed.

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
  (** *** A flow gives a matching *)

  Lemma one_le {A : Type} (l : list A) (h : A -> Z) y :
    (forall z, 0 <= h z) -> In y l -> h y <= N.sum l h.
  Proof.
    intros Hh. induction l as [| z l IH]; [intros [] |]. rewrite sum_cons. intros [<- | Hy].
    - pose proof (N.sum_nonneg l h ltac:(intros x _; apply Z.leb_le, Hh)) as Hs. apply Z.leb_le in Hs.
      change ZGroup.zero with 0 in Hs. lia.
    - specialize (IH Hy). specialize (Hh z). lia.
  Qed.

  Lemma two_le {A : Type} (l : list A) (h : A -> Z) x y :
    (forall z, 0 <= h z) -> In x l -> In y l -> x <> y -> h x + h y <= N.sum l h.
  Proof.
    intros Hh. induction l as [| z l IH]; [intros [] |]. rewrite sum_cons. intros Hx Hy Hxy.
    destruct Hx as [<- | Hx], Hy as [<- | Hy].
    - contradiction.
    - pose proof (one_le l h y Hh Hy). lia.
    - pose proof (one_le l h x Hh Hx). lia.
    - specialize (IH Hx Hy Hxy). specialize (Hh z). lia.
  Qed.

  Lemma nodup_unique (k : V * V -> V) (L : list (V * V)) :
    NoDup L -> (forall p q, In p L -> In q L -> k p = k q -> p = q) -> NoDup (map k L).
  Proof.
    induction 1 as [| p L Hp _ IH]; intros Hu; cbn; constructor.
    - intro Hin. apply in_map_iff in Hin as (q & E & Hq).
      rewrite (Hu q p (or_intror Hq) (or_introl eq_refl) E) in Hq. contradiction.
    - apply IH. intros a b Ha Hb. apply Hu; right; assumption.
  Qed.

  Lemma nodup_flat_pairs (l : list V) (h : V -> list V) :
    NoDup l -> (forall x, In x l -> NoDup (h x)) -> NoDup (flat_map (fun x => map (fun r => (x, r)) (h x)) l).
  Proof.
    induction 1 as [| x l Hx _ IH]; intros Hh; cbn; [constructor |]. apply NoDup_app.
    - apply (nodup_map_inj (fun r => (x, r))); [intros a b E; injection E; tauto | apply Hh; left; reflexivity].
    - apply IH. intros y Hy. apply Hh. right. exact Hy.
    - intros [a b] Hq1 Hq2. apply in_map_iff in Hq1 as (r & E & _). injection E as Ea Eb. subst a.
      apply in_flat_map in Hq2 as (y & Hy & Hq2). apply in_map_iff in Hq2 as (r' & E & _). injection E as Ey _.
      subst y. exact (Hx Hy).
  Qed.

  Lemma length_flat_pairs (l : list V) (h : V -> list V) :
    Z.of_nat (length (flat_map (fun x => map (fun r => (x, r)) (h x)) l)) = N.sum l (fun x => Z.of_nat (length (h x))).
  Proof.
    induction l as [| x l IH]; [reflexivity |]. cbn [flat_map]. rewrite length_app, Nat2Z.inj_add, IH, sum_cons, length_map.
    reflexivity.
  Qed.

  Lemma ucap_le1 u v : ucap u v <= 1.
  Proof. destruct u, v; cbn -[ind]; try lia; destruct (_ : bool); cbn; lia. Qed.

  Section ToMatching.
    Variable f : node V -> node V -> Z.
    Hypothesis Hf : feasible f.

    Lemma f_nonneg u v : 0 <= f u v.
    Proof. apply Z.leb_le. exact (N.feasible_nonneg _ _ _ _ _ Hf u v). Qed.

    Lemma f_cap u v : f u v <= ucap u v.
    Proof. apply Z.leb_le. exact (N.feasible_cap _ _ _ _ _ Hf u v). Qed.

    Lemma f_off u v : ucap u v = 0 -> f u v = 0.
    Proof. intro E. pose proof (f_nonneg u v). pose proof (f_cap u v). lia. Qed.

    (** With capacities [0] and [1], each flow is [0] or [1]. *)
    Lemma f_ind u v : f u v = ind (Z.eqb (f u v) 1).
    Proof.
      pose proof (f_nonneg u v). pose proof (f_cap u v). pose proof (ucap_le1 u v).
      destruct (Z.eqb_spec (f u v) 1); cbn; lia.
    Qed.

    Lemma kept_at x : In x nodes -> x <> Src -> x <> Snk -> N.sum nodes (fun y => f x y) = N.sum nodes (fun y => f y x).
    Proof. intros Hx Hs Ht. exact (N.feasible_kept _ _ _ _ _ Hf x Hx Hs Ht). Qed.

    Lemma lft_node l : In l vs -> In (Lft l) nodes.
    Proof. intro Hl. right. right. apply in_or_app. left. apply in_map. exact Hl. Qed.

    Lemma rgt_node r : In r vs -> In (Rgt r) nodes.
    Proof. intro Hr. right. right. apply in_or_app. right. apply in_map. exact Hr. Qed.

    (** What leaves [Lft l] came from the source. *)
    Lemma out_lft l : In l vs -> N.sum vs (fun r => f (Lft l) (Rgt r)) = f Src (Lft l).
    Proof.
      intro Hl. pose proof (kept_at (Lft l) (lft_node l Hl) ltac:(discriminate) ltac:(discriminate)) as K.
      rewrite !sum_nodes in K.
      rewrite (f_off (Lft l) Src eq_refl), (f_off (Lft l) Snk eq_refl), (f_off Snk (Lft l) eq_refl) in K.
      rewrite (sum_zero vs (fun v => f (Lft l) (Lft v))) in K by (intros v _; apply f_off; reflexivity).
      rewrite (sum_zero vs (fun v => f (Lft v) (Lft l))) in K by (intros v _; apply f_off; reflexivity).
      rewrite (sum_zero vs (fun v => f (Rgt v) (Lft l))) in K by (intros v _; apply f_off; reflexivity).
      lia.
    Qed.

    (** What comes into [Rgt r] goes to the sink. *)
    Lemma in_rgt r : In r vs -> N.sum vs (fun l => f (Lft l) (Rgt r)) = f (Rgt r) Snk.
    Proof.
      intro Hr. pose proof (kept_at (Rgt r) (rgt_node r Hr) ltac:(discriminate) ltac:(discriminate)) as K.
      rewrite !sum_nodes in K.
      rewrite (f_off (Rgt r) Src eq_refl), (f_off Src (Rgt r) eq_refl), (f_off Snk (Rgt r) eq_refl) in K.
      rewrite (sum_zero vs (fun v => f (Rgt r) (Lft v))) in K by (intros v _; apply f_off; reflexivity).
      rewrite (sum_zero vs (fun v => f (Rgt r) (Rgt v))) in K by (intros v _; apply f_off; reflexivity).
      rewrite (sum_zero vs (fun v => f (Rgt v) (Rgt r))) in K by (intros v _; apply f_off; reflexivity).
      lia.
    Qed.

    Lemma one_edge l r : f (Lft l) (Rgt r) = 1 -> In l vs /\ In r (succs g l).
    Proof.
      intro E. pose proof (f_cap (Lft l) (Rgt r)) as C. rewrite E in C. cbn -[ind mem] in C.
      destruct (mem l vs && mem r (succs g l)) eqn:B; cbn in C; [| lia].
      apply andb_true_iff in B as [B1 B2]. apply mem_spec in B1, B2. split; assumption.
    Qed.

    (** The pairs [(l, r)] with a unit of flow along [Lft l -> Rgt r]. *)
    Definition fms : list (V * V) :=
      flat_map (fun l => map (fun r => (l, r)) (filter (fun r => Z.eqb (f (Lft l) (Rgt r)) 1) (succs g l))) ls.

    Lemma in_fms l r : In (l, r) fms <-> In l ls /\ f (Lft l) (Rgt r) = 1.
    Proof.
      unfold fms. rewrite in_flat_map. split.
      - intros (l' & Hl' & H'). apply in_map_iff in H' as (r' & E & H'). injection E as <- <-.
        apply filter_In in H' as [_ E]. apply Z.eqb_eq in E. split; assumption.
      - intros [Hl E]. exists l. split; [exact Hl |]. apply in_map_iff. exists r. split; [reflexivity |].
        apply filter_In. split; [exact (proj2 (one_edge l r E)) | apply Z.eqb_eq, E].
    Qed.

    Lemma fms_nodup : NoDup fms.
    Proof.
      apply nodup_flat_pairs; [exact Hls |]. intros l Hl. apply NoDup_filter.
      exact (succs_nodup g l Hwf (Hlsv l Hl)).
    Qed.

    Lemma fms_matching : matching g fms.
    Proof.
      constructor.
      - intros l r H'. apply in_fms in H' as [_ E]. exact (one_edge l r E).
      - apply nodup_unique; [exact fms_nodup |]. intros [l r1] [l' r2] Hq1 Hq2 El. cbn in El. subst l'.
        apply in_fms in Hq1 as [Hl E1], Hq2 as [_ E2].
        destruct (dec_eq r1 r2) as [-> | Ne]; [reflexivity | exfalso].
        destruct (one_edge l r1 E1) as [Hlv Hr1], (one_edge l r2 E2) as [_ Hr2].
        pose proof (two_le vs (fun r => f (Lft l) (Rgt r)) r1 r2 (fun z => f_nonneg _ _)
                      (succs_closed g l r1 Hwf Hlv Hr1) (succs_closed g l r2 Hwf Hlv Hr2) Ne) as T.
        cbn beta in T. rewrite E1, E2, out_lft in T by exact Hlv.
        pose proof (f_cap Src (Lft l)) as C. pose proof (ucap_le1 Src (Lft l)). lia.
      - apply nodup_unique; [exact fms_nodup |]. intros [l1 r] [l2 r'] Hq1 Hq2 Er. cbn in Er. subst r'.
        apply in_fms in Hq1 as [_ E1], Hq2 as [_ E2].
        destruct (dec_eq l1 l2) as [-> | Ne]; [reflexivity | exfalso].
        destruct (one_edge l1 r E1) as [Hl1 Hr], (one_edge l2 r E2) as [Hl2 _].
        pose proof (two_le vs (fun l => f (Lft l) (Rgt r)) l1 l2 (fun z => f_nonneg _ _) Hl1 Hl2 Ne) as T.
        cbn beta in T. rewrite E1, E2, in_rgt in T by exact (succs_closed g l1 r Hwf Hl1 Hr).
        pose proof (f_cap (Rgt r) Snk) as C. pose proof (ucap_le1 (Rgt r) Snk). lia.
    Qed.

    Lemma fms_value : value f = Z.of_nat (length fms).
    Proof.
      unfold fms. rewrite length_flat_pairs.
      rewrite (sum_ext ls _ (fun l => f Src (Lft l))).
      2: { intros l Hl. pose proof (Hlsv l Hl) as Hlv. rewrite <- sum_ind_length, <- (out_lft l Hlv).
           rewrite (N.sum_support vs (succs g l) (fun r => f (Lft l) (Rgt r)) vs_nodup (succs_nodup g l Hwf Hlv)).
           - apply sum_ext. intros r _. rewrite (f_ind (Lft l) (Rgt r)) at 2. reflexivity.
           - intros r Hr. exact (succs_closed g l r Hwf Hlv Hr).
           - intros r _ Hr. apply f_off. cbn -[ind mem].
             destruct (mem l vs && mem r (succs g l)) eqn:B; [| reflexivity].
             apply andb_true_iff in B as [_ B]. apply mem_spec in B. contradiction. }
      rewrite <- (N.sum_support vs ls (fun l => f Src (Lft l)) vs_nodup Hls Hlsv).
      2: { intros l _ Hl. apply f_off. cbn -[ind mem]. apply mem_false in Hl. rewrite Hl. reflexivity. }
      unfold N.value, N.outflow, N.inflow. rewrite !sum_nodes.
      rewrite (f_off Src Src eq_refl), (f_off Src Snk eq_refl), (f_off Snk Src eq_refl).
      rewrite (sum_zero vs (fun v => f Src (Rgt v))) by (intros v _; apply f_off; reflexivity).
      rewrite (sum_zero vs (fun v => f (Lft v) Src)) by (intros v _; apply f_off; reflexivity).
      rewrite (sum_zero vs (fun v => f (Rgt v) Src)) by (intros v _; apply f_off; reflexivity).
      unfold ZGroup.sub. lia.
    Qed.
  End ToMatching.

  (** A flow gives a matching, from [ls], with as many pairs as the flow is
      worth. *)
  Theorem flow_matching f : feasible f ->
    matching g (fms f) /\ (forall l r, In (l, r) (fms f) -> In l ls) /\ value f = Z.of_nat (length (fms f)).
  Proof.
    intro Hf. split; [exact (fms_matching f Hf) |]. split; [| exact (fms_value f Hf)].
    intros l r H'. exact (proj1 (proj1 (in_fms f Hf l r) H')).
  Qed.

  (** So a maximum flow gives a maximum matching: no matching has more
      pairs from [ls]. *)
  Theorem max_flow_matching f : feasible f -> (forall f', feasible f' -> value f' <= value f) ->
    matching g (fms f) /\ (forall l r, In (l, r) (fms f) -> In l ls) /\
    forall ms, matching g ms -> (length (ms' ms) <= length (fms f))%nat.
  Proof.
    intros Hf Hmax. destruct (flow_matching f Hf) as (Hq1 & Hq2 & Hq3). split; [exact Hq1 |]. split; [exact Hq2 |].
    intros ms Hm. destruct (matching_value ms Hm) as (f' & Hf' & Hv). pose proof (Hmax f' Hf') as L. lia.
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
      - intros (ms & Hm & Hs). exact (matching_flow g ls Hwf Hls ms Hm Hs).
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
