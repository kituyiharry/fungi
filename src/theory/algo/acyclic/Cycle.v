(** * Cycles, and graphs that have none

    This file says what a cycle is, for any representation of a graph: it uses
    only [vertex] and [edge]. FindCycle.v has an algorithm that finds one, and
    the proof that it is right.

    A cycle leaves a vertex, follows edges through other vertices, visits none
    of them twice, and comes back to where it started. In a directed graph
    that is all there is to say. An undirected graph needs one more rule. It
    holds the edge [u - v] as the two arcs [u -> v] and [v -> u], so going
    there and back along one edge would count as a cycle, and no undirected
    graph with an edge would be acyclic:

<<
      1 -> 2 -> 1    two arcs of a directed graph: a cycle
      1 -- 2         one undirected edge: not a cycle
>>

    The arcs are the same in both cases. What differs is how they are meant,
    so [cycle] and [acyclic] take a [kind] that says which it is (View.v).

    - [cycle k g c]: [c] is a cycle of [g].
    - [acyclic k g]: [g] has no cycle.
    - [cycleb k g c]: whether [c] is a cycle of [g], as a [bool].

    Two theorems check the definition against others that do not mention
    "visits no vertex twice":
    - [acyclic_reaches]: a directed graph is acyclic exactly when no vertex
      can be reached from itself.
    - [acyclic_circuit]: a graph of either kind is acyclic exactly when there
      is no way to leave a vertex and come back without using an edge twice.

    [acyclic_gequiv] says that it does not matter how the graph is stored. *)

From Stdlib Require Import List Bool Arith Lia ListDec Relation_Operators.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphCons GraphEquiv GraphUndirected.
From Fungi.model Require Export View.

(** ** Definitions *)

Section Defs.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (k : kind) (g : G) (u v x : V) (l c : list V).

  (** [walk g u l]: there is an edge from [u] to the first vertex of [l], and
      from each vertex of [l] to the next. *)
  Fixpoint walk g u l : Prop :=
    match l with
    | []     => True
    | v :: l => edge g u v /\ walk g v l
    end.

  (** [cycle k g c]: [c] lists the vertices of a cycle in order, each once.
      There is an edge from each to the next, and from the last to the first.
      So [[x]] is a cycle if [x] has an edge to itself.

      With [TwoWay], [[x; y]] is not a cycle: it goes along one edge and back.
      A cycle of three vertices or more can't do that, as it never visits a
      vertex twice. *)
  Definition cycle k g c : Prop :=
    match c with
    | []     => False
    | x :: l => walk g x (l ++ [x]) /\ NoDup c /\ (k = TwoWay -> length c <> 2)
    end.

  (** [acyclic k g]: [g] has no cycle. A directed graph like this is called a
      DAG, and an undirected one a forest. *)
  Definition acyclic k g : Prop := forall c, ~ cycle k g c.
End Defs.

(** ** Walks *)

Section Walk.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (k : kind) (g : G) (u v x : V) (l c : list V).

  (** A walk through [v] is a walk to [v], then one from it. *)
  Lemma walk_split g u l1 v l2 :
    walk g u (l1 ++ v :: l2) <-> walk g u (l1 ++ [v]) /\ walk g v l2.
  Proof.
    revert u. induction l1 as [| x l1 IH]; intro u; cbn; [tauto |].
    rewrite IH. tauto.
  Qed.

  (** Every vertex of a cycle is a vertex of the graph. *)
  Lemma cycle_vertex k g c x : cycle k g c -> In x c -> vertex g x.
  Proof.
    destruct c as [| a l]; [contradiction |]. intros [Hw _] Hx.
    assert (K : forall l u, walk g u (l ++ [a]) -> In x (u :: l) -> vertex g x).
    { clear. induction l as [| b l IH]; intros u Hw Hx; cbn in Hw; destruct Hw as [He Hw].
      - destruct Hx as [<- | []]. exact (edge_vertex_l _ _ _ He).
      - destruct Hx as [<- | Hx]; [exact (edge_vertex_l _ _ _ He) | exact (IH b Hw Hx)]. }
    exact (K l a Hw Hx).
  Qed.

  (** A cycle can start at any of its vertices. *)
  Lemma cycle_rotate k g l1 v l2 : cycle k g (l1 ++ v :: l2) -> cycle k g (v :: l2 ++ l1).
  Proof.
    destruct l1 as [| x l1]; [rewrite app_nil_r; auto |].
    cbn [app cycle]. intros (Hw & Hn & Hk).
    rewrite <- app_assoc in Hw. cbn in Hw. apply walk_split in Hw as [H1 H2].
    repeat split.
    - rewrite <- app_assoc. cbn [app]. apply walk_split. split; [| exact H1]. exact H2.
    - exact (Permutation.Permutation_NoDup
               (Permutation.Permutation_app_comm (x :: l1) (v :: l2)) Hn).
    - intros E. specialize (Hk E). cbn in *. rewrite !length_app in *. cbn in *. lia.
  Qed.

  (** A vertex on a cycle has an edge to a vertex on that cycle. In an
      undirected graph it has two, so one of them is not the [p] that we came
      from. This is why the search below can ignore [p]. *)
  Lemma cycle_next {dec : DecEq V} k g c v (p : option V) :
    (k = TwoWay -> undirected g) -> cycle k g c -> In v c -> p <> Some v ->
    exists w, edge g v w /\ In w c /\ (k = TwoWay -> p <> Some w).
  Proof.
    intros Hs Hc Hv Hp. apply in_split in Hv as (l1 & l2 & ->).
    apply cycle_rotate in Hc. set (l := l2 ++ l1) in *.
    assert (Hin : forall w, In w (v :: l) -> In w (l1 ++ v :: l2)).
    { intro w. unfold l. cbn. rewrite !in_app_iff. cbn. tauto. }
    destruct Hc as (Hw & Hn & Hk).
    destruct l as [| a l'].
    - (* an edge to itself *)
      exists v. cbn in Hw. split; [apply Hw | split; [apply Hin; now left | auto]].
    - cbn in Hw. destruct Hw as [Ha Hw].
      destruct (exists_last (l := a :: l') ltac:(discriminate)) as (m & b & E).
      assert (Hb : edge g b v).
      { destruct m as [| a' m]; cbn in E; injection E as -> ->.
        - cbn in Hw. apply Hw.
        - rewrite <- app_assoc in Hw. apply walk_split in Hw. apply Hw. }
      assert (Hba : In b (a :: l')) by (rewrite E; apply in_app_iff; right; now left).
      destruct k.
      + exists a. split; [exact Ha | split; [apply Hin; right; now left | discriminate]].
      + assert (Hab : a <> b).
        { intros ->. apply (Hk eq_refl). destruct m as [| a' m]; cbn in E;
            [injection E as -> | injection E as -> ->].
          - reflexivity.
          - exfalso. apply NoDup_cons_iff in Hn as [_ Hn]. apply NoDup_cons_iff in Hn as [Hn _].
            apply Hn, in_app_iff. right. now left. }
        destruct p as [q |]; [destruct (dec_eq q a) as [-> | Hq] |].
        * exists b. split; [exact (Hs eq_refl _ _ Hb) |].
          split; [apply Hin; right; exact Hba | intros _ E'; injection E' as ->; now apply Hab].
        * exists a. split; [exact Ha |].
          split; [apply Hin; right; now left | intros _ E'; injection E' as ->; now apply Hq].
        * exists a. split; [exact Ha | split; [apply Hin; right; now left | discriminate]].
  Qed.
End Walk.

(** ** Checking a cycle *)

Section Check.
  Context {V G : Type} {dec : DecEq V} `{GraphOps V G}.

  Fixpoint walkb (g : G) (u : V) (l : list V) : bool :=
    match l with
    | []     => true
    | v :: l => (if in_dec dec_eq u (vertices g) then true else false)
                && (if in_dec dec_eq v (succs g u) then true else false) && walkb g v l
    end.

  (* not the library's [NoDup_dec], which is opaque: extraction warns about it *)
  Fixpoint nodupb (l : list V) : bool :=
    match l with
    | []     => true
    | x :: l => (if in_dec dec_eq x l then false else true) && nodupb l
    end.

  (** [cycleb k g c]: whether [c] is a cycle of [g]. *)
  Definition cycleb (k : kind) (g : G) (c : list V) : bool :=
    match c with
    | []     => false
    | x :: l => walkb g x (l ++ [x]) && nodupb c
                && match k with OneWay => true | TwoWay => negb (length c =? 2) end
    end.

  Lemma walkb_spec g u l : walkb g u l = true <-> walk g u l.
  Proof.
    revert u. induction l as [| v l IH]; intro u; cbn; [tauto |].
    rewrite !andb_true_iff, IH. unfold edge, vertex.
    destruct (in_dec dec_eq u (vertices g)), (in_dec dec_eq v (succs g u)); intuition discriminate.
  Qed.

  Lemma nodupb_spec l : nodupb l = true <-> NoDup l.
  Proof.
    induction l as [| x l IH]; cbn; [split; [constructor | reflexivity] |].
    rewrite andb_true_iff, IH, NoDup_cons_iff.
    destruct (in_dec dec_eq x l); intuition discriminate.
  Qed.

  Theorem cycleb_spec k g c : cycleb k g c = true <-> cycle k g c.
  Proof.
    destruct c as [| x l]; [split; [discriminate | contradiction] |].
    unfold cycleb, cycle. rewrite !andb_true_iff, walkb_spec, nodupb_spec.
    assert (Hk : match k with OneWay => true | TwoWay => negb (length (x :: l) =? 2) end = true
                 <-> (k = TwoWay -> length (x :: l) <> 2)).
    { destruct k; [split; [discriminate | reflexivity] |].
      rewrite negb_true_iff, Nat.eqb_neq. tauto. }
    rewrite Hk. tauto.
  Qed.
End Check.

(** ** The edges decide, and nothing else does *)

Section Mono.
  Context {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}.

  Lemma walk_mono (g1 : G1) (g2 : G2) u l :
    (forall x y, edge g1 x y -> edge g2 x y) -> walk g1 u l -> walk g2 u l.
  Proof.
    intro He. revert u. induction l as [| v l IH]; intros u; cbn; [auto |].
    intros [H1 H2]. split; [apply He, H1 | apply IH, H2].
  Qed.

  Lemma cycle_mono k (g1 : G1) (g2 : G2) c :
    (forall x y, edge g1 x y -> edge g2 x y) -> cycle k g1 c -> cycle k g2 c.
  Proof.
    destruct c as [| x l]; [auto |]. intros He [Hw Hr].
    split; [exact (walk_mono _ _ _ _ He Hw) | exact Hr].
  Qed.

  (** A graph with fewer edges has no more cycles. *)
  Theorem acyclic_mono k (g1 : G1) (g2 : G2) :
    (forall x y, edge g1 x y -> edge g2 x y) -> acyclic k g2 -> acyclic k g1.
  Proof. intros He Ha c Hc. exact (Ha c (cycle_mono k g1 g2 c He Hc)). Qed.
End Mono.

(** The same graph in two representations has the same cycles... *)
Theorem cycle_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
    k (g1 : G1) (g2 : G2) c : gequiv g1 g2 -> cycle k g1 c <-> cycle k g2 c.
Proof. intros [_ He]. split; apply cycle_mono; intros x y; apply He. Qed.

(** ...so both are acyclic, or neither is. *)
Theorem acyclic_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
    k (g1 : G1) (g2 : G2) : gequiv g1 g2 -> acyclic k g1 <-> acyclic k g2.
Proof. intros [_ He]. split; apply acyclic_mono; intros x y; apply He. Qed.

(** ** The two kinds *)

Section Kinds.
  Context {V G : Type} `{GraphOps V G}.

  (** An undirected cycle is also a directed one, around the same arcs. *)
  Theorem acyclic_one_two (g : G) : acyclic OneWay g -> acyclic TwoWay g.
  Proof.
    intros Ha c Hc. apply (Ha c). destruct c as [| x l]; [exact Hc |].
    destruct Hc as (Hw & Hn & _). split; [exact Hw | split; [exact Hn | discriminate]].
  Qed.

  (** The converse fails as soon as an undirected graph has an edge: read as a
      directed graph, it has a cycle. So an algorithm for directed graphs gives
      the wrong answer on an undirected one. *)
  Theorem undirected_one_way {dec : DecEq V} (g : G) u v :
    undirected g -> edge g u v -> ~ acyclic OneWay g.
  Proof.
    intros Hs He Ha. destruct (dec_eq u v) as [<- | Hne].
    - apply (Ha [u]). repeat split; [apply He | apply He | constructor; [auto | constructor] | discriminate].
    - apply (Ha [u; v]). split; [| split; [| discriminate]].
      + cbn. split; [exact He | split; [exact (Hs _ _ He) | exact I]].
      + constructor; [intros [E | []]; now apply Hne | constructor; [auto | constructor]].
  Qed.
End Kinds.

(** ** Building a graph *)

Section Build.
  Context {V G : Type} `{GraphOps V G} `{GraphWf G}.

  Lemma acyclic_empty `{!GraphCons V G} `{!GraphConsLaws V G} k : acyclic k (gc_empty : G).
  Proof.
    intros [| x l] Hc; [exact Hc |].
    exact (vertex_gc_empty x (cycle_vertex _ _ _ x Hc (or_introl eq_refl))).
  Qed.

  (** A new vertex has no edges, so it is on no cycle. *)
  Lemma acyclic_gc_vertex `{!GraphCons V G} `{!GraphConsLaws V G} k (g : G) v :
    wf g -> acyclic k (gc_vertex v g) <-> acyclic k g.
  Proof. intro Hwf. split; apply acyclic_mono; intros x y; apply edge_gc_vertex, Hwf. Qed.

  (** Removing a vertex or an edge can't make a cycle. *)
  Lemma acyclic_gr_vertex `{!GraphRemove V G} `{!GraphRemoveLaws V G} k (g : G) v :
    wf g -> acyclic k g -> acyclic k (gr_vertex v g).
  Proof. intro Hwf. apply acyclic_mono. intros x y He. apply (edge_gr_vertex g v x y Hwf) in He. apply He. Qed.

  Lemma acyclic_gr_edge `{!GraphRemoveEdge V G} `{!GraphRemoveEdgeLaws V G} k (g : G) u v :
    wf g -> acyclic k g -> acyclic k (gr_edge u v g).
  Proof. intro Hwf. apply acyclic_mono. intros x y He. apply (edge_gr_edge g u v x y Hwf) in He. apply He. Qed.
End Build.

(** ** Is this the right definition?

    A cycle visits no vertex twice, which is easy to check but not what one
    first thinks of. Here are two other definitions, and the proof that they
    agree with it. *)

Section Adequacy.
  Context {V G : Type} {dec : DecEq V} `{GraphOps V G}.
  Implicit Types (k : kind) (g : G) (u v x : V) (l c : list V).

  (** Going round from [x] and visiting [a] twice, there is a shorter way
      round from [a]. Taking shorter ones until no vertex comes twice gives a
      cycle. [P] is whatever the shorter one keeps. *)
  Lemma shorten (P : V -> list V -> Prop) :
    (forall x l l1 a l2 l3, x :: l = l1 ++ a :: l2 ++ a :: l3 -> P x l -> P a l2) ->
    forall x l, P x l -> exists a m, P a m /\ NoDup (a :: m).
  Proof.
    intros Hcut x l. remember (length l) as n eqn:E. revert x l E.
    induction n as [n IH] using (well_founded_induction Wf_nat.lt_wf). intros x l E HP.
    destruct (NoDup_dec dec_eq (x :: l)) as [Hn | Hn]; [exists x, l; auto |].
    apply not_NoDup in Hn; [| intros a b; destruct (dec_eq a b); [left | right]; assumption].
    destruct Hn as (a & l1 & l2 & l3 & Hl).
    apply (IH (length l2)) with (x := a) (l := l2); [| reflexivity | exact (Hcut _ _ _ _ _ _ Hl HP)].
    apply (f_equal (@length V)) in Hl. cbn in Hl. rewrite !length_app in Hl. cbn in Hl.
    rewrite length_app in Hl. cbn in Hl. lia.
  Qed.

  (** The closed walk from [x] through [l] contains the one from [a]. *)
  Lemma closed_cut g x l l1 a l2 l3 :
    x :: l = l1 ++ a :: l2 ++ a :: l3 -> walk g x (l ++ [x]) -> walk g a (l2 ++ [a]).
  Proof.
    intros E Hw. destruct l1 as [| y l1]; cbn in E; injection E as -> ->.
    - rewrite <- app_assoc in Hw. cbn in Hw. apply walk_split in Hw. apply Hw.
    - rewrite <- app_assoc in Hw. cbn in Hw. apply walk_split in Hw as [_ Hw].
      rewrite <- app_assoc in Hw. cbn in Hw. apply walk_split in Hw. apply Hw.
  Qed.

  (** *** Directed graphs: nothing reaches itself *)

  (** [clos_trans], from Rocq's library, is "in one step or more". *)
  Lemma reaches_walk g u v :
    clos_trans V (edge g) u v <-> exists l, walk g u (l ++ [v]).
  Proof.
    split.
    - induction 1 as [u v He | u x v _ [l1 H1] _ [l2 H2]].
      + exists []. cbn. auto.
      + exists (l1 ++ x :: l2). rewrite <- app_assoc. cbn. apply walk_split. auto.
    - intros [l Hw]. revert u Hw. induction l as [| x l IH]; intros u [He Hw].
      + apply t_step, He.
      + apply (t_trans _ _ _ x _ (t_step _ _ _ _ He)). apply IH, Hw.
  Qed.

  (** A directed graph is acyclic exactly when no vertex reaches itself. *)
  Theorem acyclic_reaches g :
    acyclic OneWay g <-> forall v, ~ clos_trans V (edge g) v v.
  Proof.
    split.
    - intros Ha v Hr. apply reaches_walk in Hr as [l Hw].
      destruct (shorten (fun x l => walk g x (l ++ [x]))
                  (fun x l l1 a l2 l3 E => closed_cut g x l l1 a l2 l3 E) v l Hw)
        as (a & m & Hm & Hn).
      apply (Ha (a :: m)). split; [exact Hm | split; [exact Hn | discriminate]].
    - intros Hr [| x l] Hc; [exact Hc |]. apply (Hr x), reaches_walk.
      exists l. apply Hc.
  Qed.

  (** *** Either kind: no way round without using an edge twice *)

  (** [same_edge k e e']: the arcs [e] and [e'] are one edge. For an undirected
      graph, an arc and its reverse are. *)
  Definition same_edge k (e e' : V * V) : Prop :=
    e = e' \/ (k = TwoWay /\ e = (snd e', fst e')).

  (** [steps u l]: the arcs used by the walk from [u] through [l]. *)
  Fixpoint steps u l : list (V * V) :=
    match l with
    | []     => []
    | v :: l => (u, v) :: steps v l
    end.

  (** [circuit k g x l]: leaving [x], going through [l] and back to [x] uses no
      edge twice. It may visit a vertex more than once. *)
  Definition circuit k g x l : Prop :=
    walk g x (l ++ [x]) /\
    ForallOrdPairs (fun e e' => ~ same_edge k e e') (steps x (l ++ [x])).

  Lemma steps_split u l1 v l2 : steps u (l1 ++ v :: l2) = steps u (l1 ++ [v]) ++ steps v l2.
  Proof. revert u. induction l1 as [| x l1 IH]; intro u; cbn; [| rewrite IH]; reflexivity. Qed.

  Lemma steps_in u l a b : In (a, b) (steps u l) -> In a (u :: l) /\ In b l.
  Proof.
    revert u. induction l as [| v l IH]; intro u; cbn; [contradiction |].
    intros [E | Hin]; [injection E as -> ->; auto | destruct (IH v Hin); cbn in *; tauto].
  Qed.

  Lemma pairs_app_l {A} (R : A -> A -> Prop) (l1 l2 : list A) :
    ForallOrdPairs R (l1 ++ l2) -> ForallOrdPairs R l1.
  Proof.
    induction l1 as [| a l1 IH]; cbn; intro Hp; [constructor |].
    inversion Hp as [| ? ? Ha Hl]; subst. apply Forall_app in Ha as [Ha _].
    constructor; auto.
  Qed.

  Lemma pairs_app_r {A} (R : A -> A -> Prop) (l1 l2 : list A) :
    ForallOrdPairs R (l1 ++ l2) -> ForallOrdPairs R l2.
  Proof. induction l1 as [| a l1 IH]; cbn; intro Hp; [exact Hp | inversion Hp; auto]. Qed.

  Lemma pairs_snoc {A} (R : A -> A -> Prop) (l : list A) e :
    ForallOrdPairs R l -> (forall a, In a l -> R a e) -> ForallOrdPairs R (l ++ [e]).
  Proof.
    induction 1 as [| a l Ha Hl IH]; intro He; cbn; [constructor; constructor |].
    constructor.
    - apply Forall_app. split; [exact Ha | constructor; [apply He; now left | constructor]].
    - apply IH. intros b Hb. apply He. now right.
  Qed.

  Lemma circuit_cut k g x l l1 a l2 l3 :
    x :: l = l1 ++ a :: l2 ++ a :: l3 -> circuit k g x l -> circuit k g a l2.
  Proof.
    intros E [Hw Hp]. split; [exact (closed_cut g x l l1 a l2 l3 E Hw) |].
    destruct l1 as [| y l1]; cbn in E; injection E as -> ->.
    - rewrite <- app_assoc in Hp. cbn in Hp. rewrite steps_split in Hp.
      exact (pairs_app_l _ _ _ Hp).
    - rewrite <- app_assoc in Hp. cbn in Hp. rewrite steps_split in Hp.
      apply pairs_app_r in Hp.
      rewrite <- app_assoc in Hp. cbn in Hp. rewrite steps_split in Hp.
      exact (pairs_app_l _ _ _ Hp).
  Qed.

  (** A walk that visits no vertex twice uses no edge twice. *)
  Lemma steps_distinct k u l :
    NoDup (u :: l) -> ForallOrdPairs (fun e e' => ~ same_edge k e e') (steps u l).
  Proof.
    revert u. induction l as [| v l IH]; intros u Hn; cbn; [constructor |].
    apply NoDup_cons_iff in Hn as [Hu Hn]. constructor; [| exact (IH v Hn)].
    apply Forall_forall. intros [a b] Hin Hs. apply steps_in in Hin as [Ha Hb].
    destruct Hs as [E | [_ E]]; cbn in E; injection E as -> ->; apply Hu; [exact Ha | now right].
  Qed.

  Lemma cycle_circuit k g x l : cycle k g (x :: l) -> circuit k g x l.
  Proof.
    intros (Hw & Hn & Hk). split; [exact Hw |].
    destruct (exists_last (l := x :: l) ltac:(discriminate)) as (m & z & E).
    (* the last edge, from [z] back to [x], is none of the others *)
    assert (Es : steps x (l ++ [x]) = steps x l ++ [(z, x)]).
    { destruct m as [| y m]; cbn in E; injection E as -> ->; [reflexivity |].
      rewrite <- app_assoc. cbn. rewrite steps_split. reflexivity. }
    rewrite Es. apply pairs_snoc; [exact (steps_distinct k x l Hn) |].
    intros [a b] Hin Hs. pose proof Hn as Hn'. apply NoDup_cons_iff in Hn' as [Hx Hl].
    pose proof (steps_in _ _ _ _ Hin) as [_ Hb].
    destruct Hs as [E' | [Ek E']]; cbn in E'; injection E' as -> ->; [exact (Hx Hb) |].
    (* only the first edge leaves [x], so it goes to [z], and [l] is [[z]] *)
    destruct l as [| y l]; [contradiction |]. cbn in Hin. destruct Hin as [E' | Hin].
    - injection E' as E'. apply (Hk Ek).
      destruct m as [| m1 [| m2 m]]; cbn in E; [discriminate E | |].
      + injection E as _ _ ->. reflexivity.
      + exfalso. injection E as _ _ E. apply NoDup_cons_iff in Hl as [Hy _]. apply Hy.
        rewrite E, E'. apply in_app_iff. right. now left.
    - apply Hx. apply (steps_in _ _ _ _ Hin).
  Qed.

  (** A graph of either kind is acyclic exactly when it has no circuit. *)
  Theorem acyclic_circuit k g : acyclic k g <-> forall x l, ~ circuit k g x l.
  Proof.
    split.
    - intros Ha x l Hc.
      destruct (shorten (circuit k g)
                  (fun x l l1 a l2 l3 E => circuit_cut k g x l l1 a l2 l3 E) x l Hc)
        as (a & m & [Hm Hp] & Hn).
      apply (Ha (a :: m)). split; [exact Hm | split; [exact Hn |]].
      (* there and back along one edge uses it twice *)
      intros Ek Hlen. destruct m as [| b [| ? ?]]; try discriminate Hlen.
      cbn in Hp. inversion Hp as [| ? ? Hf _]; subst. inversion Hf as [| ? ? Hd _]; subst.
      apply Hd. right. auto.
    - intros Hr [| x l] Hc; [exact Hc |]. exact (Hr x l (cycle_circuit k g x l Hc)).
  Qed.
End Adequacy.
