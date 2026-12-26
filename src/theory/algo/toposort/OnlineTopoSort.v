(** * Topological orders, kept up to date

    A directed graph, and a topological order of it, as the sort of
    TopoSort.v gives; or a cycle, which shows that it has none. When an edge
    [u -> v] is added and [u] comes before [v] already, the order stays.
    Otherwise only the vertices from [v] to [u] in the order can move, as in
    the algorithm of Pearce and Kelly: those that [v] reaches among them
    ([mark]) go after the others, each part in the order it had. If [v]
    reaches [u], the new edge closes a cycle, and the sort runs again, to
    give one ([rebuild]). So adding an edge reads the order and the edges out
    of the vertices that [v] reaches before [u], where the sort reads every
    edge.

    Adding a vertex puts it first, with no edges. Removing a vertex or an
    edge keeps the order, less the vertex, as an order of a graph with fewer
    edges. Once there is a cycle, adding keeps it, and removing runs the
    sort again.

    - [OnlineTopoSort] is the code, extracted to OCaml. It is a functor over
      sets of the vertices, a directed graph ([DirectedSig],
      model/Directed.v), and the sort itself, as [TopoSortOf]: OCaml gives
      it [Topological.TopoSort], the sort that [Toposort.Make] runs.
    - [OnlineTopoSortLaws] proves it. [ok n] says what the sort is proved to
      give ([toposort_sorted], [toposort_cycle], TopoSort.v): a topological
      order of the graph as it is now, or a cycle of it. Every operation
      keeps it ([ok_add_edge], ...), the heart of it being [reorder]. So:
      - [order_sorted], [order_cyclic], [is_dag_spec]: what the sort is
        proved to give, this gives too;
      - [online_offline]: it finds a cycle exactly when the sort, run
        offline on the same graph, does;
      - [try_add_edge_spec]: [try_add_edge] refuses an edge exactly when it
        would close a cycle. *)

From Stdlib Require Import List Bool Permutation.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphCons GraphWeight GraphEquiv.
From Fungi.model Require Import Sigs View Directed.
From Fungi.algo.toposort Require Import TopoSort.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The offline algorithm *)

(** What the online code takes of the sort: a topological order of a graph,
    or a cycle. [TopoSort.TopoSort] has it. *)
Module Type TopoSortOf (S : SetSig) (G : DirectedSig with Definition elt := S.elt).
  Parameter toposort : forall {W : Type}, G.graph W -> sorting S.elt.
End TopoSortOf.

(** ** The code *)

Module OnlineTopoSort (S : SetSig) (G : DirectedSig with Definition elt := S.elt) (T : TopoSortOf S G).

  (** A graph, and a topological order of it, or a cycle. *)
  Record t (W : Type) : Type := Topo { graph : G.graph W; order : sorting S.elt }.
  Arguments Topo {W}.
  Arguments graph {W}.
  Arguments order {W}.

  (** [rebuild g]: [g], with what the sort gives, in [O(n + m)]. *)
  Definition rebuild {W : Type} (g : G.graph W) : t W := Topo g (T.toposort g).

  (** The graph with no vertices, and its order, which lists none. A
      value, so that OCaml keeps it polymorphic. *)
  Definition empty {W : Type} : t W := Topo G.empty (Sorted []).

  (** [of_graph g]: [g], with a topological order, or a cycle. *)
  Definition of_graph {W : Type} (g : G.graph W) : t W := rebuild g.

  (** [split x l]: [Some (a, b)] if [l] is [a ++ x :: b], [x] not in [a]. *)
  Fixpoint split (x : S.elt) (l : list S.elt) : option (list S.elt * list S.elt) :=
    match l with
    | [] => None
    | y :: l =>
        if G.eq_dec y x then Some ([], l)
        else match split x l with
             | Some (a, b) => Some (y :: a, b)
             | None => None
             end
    end.

  (** [add_all ys s]: [s] with [ys]. *)
  Definition add_all (ys : list S.elt) (s : S.t) : S.t := fold_left (fun s y => S.add y s) ys s.

  (** One step of [mark]: if [x] is marked, so are its successors. *)
  Definition step {W : Type} (g : G.graph W) (s : S.t) (x : S.elt) : S.t :=
    if S.mem x s then add_all (G.succs_of g x) s else s.

  (** [mark g r s]: [s] with the vertices of [r] that its vertices reach in
      [g], through [r]. In an order of [g], an edge goes forward, so going
      through [r] once, in order, is enough. *)
  Definition mark {W : Type} (g : G.graph W) (r : list S.elt) (s : S.t) : S.t :=
    fold_left (step g) r s.

  (** [link u v g' n]: [n], whose graph is now [g'], which has one more
      edge, [u -> v], if both are vertices. *)
  Definition link {W : Type} (u v : S.elt) (g' : G.graph W) (n : t W) : t W :=
    let g := graph n in
    if G.has_vertex g u && G.has_vertex g v then
      match order n with
      | Cyclic c => Topo g' (Cyclic c)
      | Sorted l =>
          match split v l with
          | None => rebuild g'
          | Some (a, b) =>
              match split u b with
              | None => if G.eq_dec u v then rebuild g' else Topo g' (Sorted l)
              | Some (b1, b2) =>
                  (* from [v] to [u]: what [v] reaches among them goes last *)
                  let r := v :: b1 ++ [u] in
                  let f := mark g r (S.add v S.empty) in
                  if S.mem u f then rebuild g'
                  else Topo g' (Sorted (a ++ filter (fun x => negb (S.mem x f)) r
                                          ++ filter (fun x => S.mem x f) r ++ b2))
              end
          end
      end
    else Topo g' (order n).

  (** [add_vertex v n]: [n] with the vertex [v], first in the order if it
      is new. *)
  Definition add_vertex {W : Type} (v : S.elt) (n : t W) : t W :=
    let g' := G.add_vertex v (graph n) in
    if G.has_vertex (graph n) v then Topo g' (order n)
    else match order n with
         | Sorted l => Topo g' (Sorted (v :: l))
         | Cyclic c => Topo g' (Cyclic c)
         end.

  (** [add_edge u v n]: [n] with the edge [u -> v], if both are vertices.
      If [u] comes after [v], the vertices from [v] to [u] are reordered; if
      the edge closes a cycle, the sort runs again, and gives one. *)
  Definition add_edge {W : Type} (u v : S.elt) (n : t W) : t W :=
    link u v (G.add_edge u v (graph n)) n.

  (** [add_weight w u v n]: the same, the edge with the weight [w]. *)
  Definition add_weight {W : Type} (w : W) (u v : S.elt) (n : t W) : t W :=
    link u v (G.add_weight w u v (graph n)) n.

  (** [remove_vertex v n]: [n] without [v] and its edges. The order stays,
      without [v]; a cycle may be gone, so the sort runs again. *)
  Definition remove_vertex {W : Type} (v : S.elt) (n : t W) : t W :=
    let g' := G.remove_vertex v (graph n) in
    match order n with
    | Sorted l => Topo g' (Sorted (filter (fun x => if G.eq_dec x v then false else true) l))
    | Cyclic _ => rebuild g'
    end.

  (** [remove_edge u v n]: [n] without the edge [u -> v]. The order stays;
      a cycle may be gone, so the sort runs again. *)
  Definition remove_edge {W : Type} (u v : S.elt) (n : t W) : t W :=
    let g' := G.remove_edge u v (graph n) in
    match order n with
    | Sorted l => Topo g' (Sorted l)
    | Cyclic _ => rebuild g'
    end.

  (** [try_add_edge u v n]: [add_edge u v n], unless the edge would close a
      cycle, or [n] has one already: then [None]. *)
  Definition try_add_edge {W : Type} (u v : S.elt) (n : t W) : option (t W) :=
    let n' := add_edge u v n in
    match order n' with
    | Sorted _ => Some n'
    | Cyclic _ => None
    end.

  (** [is_dag n]: whether the graph has no cycle. *)
  Definition is_dag {W : Type} (n : t W) : bool :=
    match order n with Sorted _ => true | Cyclic _ => false end.
End OnlineTopoSort.

(** ** Orders of lists *)

Section Before.
  Context {A : Type}.
  Implicit Types (l r a c : list A) (x y z : A).

  (** [before l x y]: [x] comes before [y] in [l]. *)
  Definition before l x y : Prop := exists l1 l2, l = l1 ++ x :: l2 /\ In y l2.

  Lemma before_nil x y : ~ before [] x y.
  Proof. intros (l1 & l2 & E & _). destruct l1; discriminate. Qed.

  Lemma before_cons z l x y : before (z :: l) x y <-> (z = x /\ In y l) \/ before l x y.
  Proof.
    split.
    - intros ([| w l1] & l2 & E & Hy); cbn in E; injection E as E1 E2; subst.
      + left. split; [reflexivity | exact Hy].
      + right. exists l1, l2. split; [reflexivity | exact Hy].
    - intros [[-> Hy] | (l1 & l2 & -> & Hy)].
      + exists [], l. split; [reflexivity | exact Hy].
      + exists (z :: l1), l2. split; [reflexivity | exact Hy].
  Qed.

  Lemma before_app l1 l2 x y :
    before (l1 ++ l2) x y <-> before l1 x y \/ (In x l1 /\ In y l2) \/ before l2 x y.
  Proof.
    induction l1 as [| z l1 IH]; cbn [app].
    - split; [intro H; right; right; exact H |].
      intros [H | [[[] _] | H]]; [destruct (before_nil x y H) | exact H].
    - rewrite !before_cons, IH, in_app_iff. cbn [In]. tauto.
  Qed.

  Lemma before_in l x y : before l x y -> In x l /\ In y l.
  Proof.
    intros (l1 & l2 & -> & Hy). split; apply in_or_app; right; [left; reflexivity | right; exact Hy].
  Qed.

  Lemma before_filter (p : A -> bool) l x y : before l x y -> p x = true -> p y = true -> before (filter p l) x y.
  Proof.
    induction l as [| z l IH]; [intro H; destruct (before_nil x y H) |].
    intros Hb Hx Hy. rewrite before_cons in Hb. cbn [filter].
    destruct Hb as [[-> Hin] | Hb].
    - rewrite Hx. apply before_cons. left. split; [reflexivity |]. apply filter_In. split; assumption.
    - destruct (p z); [apply before_cons; right |]; exact (IH Hb Hx Hy).
  Qed.

  (* a list with no duplicates, cut in two *)
  Lemma nodup_app_l l1 l2 : NoDup (l1 ++ l2) -> NoDup l1.
  Proof.
    induction l1 as [| z l1 IH]; intro Hn; [constructor |].
    apply NoDup_cons_iff in Hn as [Hz Hn]. constructor; [| exact (IH Hn)].
    intro H. apply Hz, in_or_app. left. exact H.
  Qed.

  Lemma nodup_app_r l1 l2 : NoDup (l1 ++ l2) -> NoDup l2.
  Proof. induction l1 as [| z l1 IH]; intro Hn; [exact Hn |]. apply IH. exact (proj2 (proj1 (NoDup_cons_iff _ _) Hn)). Qed.

  Lemma nodup_disj l1 l2 x : NoDup (l1 ++ l2) -> In x l1 -> In x l2 -> False.
  Proof.
    induction l1 as [| z l1 IH]; [intros _ [] |]. intros Hn [<- | Hx] Hy.
    - apply NoDup_cons_iff in Hn as [Hz _]. apply Hz, in_or_app. right. exact Hy.
    - exact (IH (proj2 (proj1 (NoDup_cons_iff _ _) Hn)) Hx Hy).
  Qed.

  (** With no duplicates, [x] and [y] are not each before the other. *)
  Lemma before_asym l x y : NoDup l -> before l x y -> before l y x -> False.
  Proof.
    induction l as [| z l IH]; [intros _ H; destruct (before_nil x y H) |].
    intros Hn H1 H2. apply NoDup_cons_iff in Hn as [Hz Hn]. rewrite before_cons in H1, H2.
    destruct H1 as [[Ex Hy] | H1], H2 as [[Ey Hx] | H2].
    - subst. exact (Hz Hx).
    - subst. exact (Hz (proj2 (before_in _ _ _ H2))).
    - subst. exact (Hz (proj2 (before_in _ _ _ H1))).
    - exact (IH Hn H1 H2).
  Qed.

  (** In [a ++ r ++ c] with no duplicates, two vertices of [r] are in the
      same order in [r]. *)
  Lemma before_sub a r c x y : NoDup (a ++ r ++ c) -> before (a ++ r ++ c) x y -> In x r -> In y r -> before r x y.
  Proof.
    intros Hn Hb Hx Hy. pose proof (nodup_app_r _ _ Hn) as Hrc.
    apply before_app in Hb. destruct Hb as [Hb | [[Ha _] | Hb]].
    - exfalso. apply (nodup_disj a (r ++ c) x Hn (proj1 (before_in _ _ _ Hb))). apply in_or_app. left. exact Hx.
    - exfalso. apply (nodup_disj a (r ++ c) x Hn Ha). apply in_or_app. left. exact Hx.
    - apply before_app in Hb. destruct Hb as [Hb | [[_ Hc] | Hb]]; [exact Hb | |].
      + exfalso. exact (nodup_disj r c y Hrc Hy Hc).
      + exfalso. exact (nodup_disj r c x Hrc Hx (proj1 (before_in _ _ _ Hb))).
  Qed.

  (** The parts of [r] that [m] says no to and yes to, together, are [r]. *)
  Lemma perm_partition (m : A -> bool) r : Permutation r (filter (fun x => negb (m x)) r ++ filter m r).
  Proof.
    induction r as [| z r IH]; [reflexivity |]. cbn [filter]. destruct (m z); cbn [negb].
    - apply Permutation_cons_app, IH.
    - apply perm_skip, IH.
  Qed.

  (** The heart of it: reordering [r], in [a ++ r ++ c]. [E] is the order
      that [a ++ r ++ c] keeps, [E'] the same with the edge [u -> v], [u]
      and [v] in [r]. The vertices of [r] that [m] marks go after the others,
      each part in its order: what [E] reaches from a marked vertex in [r]
      is marked, [v] is, and [u] is not. *)
  Lemma reorder (E E' : A -> A -> Prop) (m : A -> bool) a r c u v :
    (forall x y, E x y -> before (a ++ r ++ c) x y) ->
    (forall x y, In x r -> m x = true -> E x y -> In y r -> m y = true) ->
    (forall x y, E' x y -> E x y \/ (x = u /\ y = v)) ->
    In u r -> In v r -> m u = false -> m v = true ->
    forall x y, E' x y ->
      before (a ++ filter (fun x => negb (m x)) r ++ filter m r ++ c) x y.
  Proof.
    intros Hfw Hcl HE Hu Hv Hmu Hmv x y Hxy.
    set (K := filter (fun x => negb (m x)) r). set (F := filter m r).
    assert (HK : forall z, In z r -> m z = false -> In z K).
    { intros z Hz Hm. apply filter_In. rewrite Hm. auto. }
    assert (HF : forall z, In z r -> m z = true -> In z F).
    { intros z Hz Hm. apply filter_In. auto. }
    (* [x] in [K], [y] in [F] or [c]: [x] first *)
    assert (Hmid : forall z w, In z K -> In w (F ++ c) -> before (a ++ K ++ F ++ c) z w).
    { intros z w Hz Hw. apply before_app. right. right. apply before_app. right. left. auto. }
    assert (Hr : forall z, In z r -> In z K \/ In z F).
    { intros z Hz. destruct (m z) eqn:Hm; [right; apply HF | left; apply HK]; assumption. }
    destruct (HE x y Hxy) as [Hold | [-> ->]].
    - pose proof (Hfw x y Hold) as Hb. apply before_app in Hb. destruct Hb as [H | [[Ha Hy] | H]].
      + apply before_app. left. exact H.
      + apply before_app. right. left. split; [exact Ha |].
        apply in_app_iff in Hy. apply in_app_iff. destruct Hy as [Hy | Hy].
        * destruct (Hr y Hy) as [H | H]; [left | right; apply in_app_iff; left]; exact H.
        * right. apply in_app_iff. right. exact Hy.
      + apply before_app in H. destruct H as [H | [[Hx Hy] | H]].
        * destruct (before_in _ _ _ H) as [Hx Hy].
          destruct (m x) eqn:Hmx.
          -- (* both marked *)
             assert (Hmy : m y = true) by exact (Hcl x y Hx Hmx Hold Hy).
             apply before_app. right. right. apply before_app. right. right.
             apply before_app. left. apply before_filter; assumption.
          -- destruct (m y) eqn:Hmy.
             ++ apply Hmid; [apply HK; assumption | apply in_app_iff; left; apply HF; assumption].
             ++ apply before_app. right. right. apply before_app. left.
                apply before_filter; [exact H | rewrite Hmx; reflexivity | rewrite Hmy; reflexivity].
        * destruct (Hr x Hx) as [H | H].
          -- apply Hmid; [exact H | apply in_app_iff; right; exact Hy].
          -- apply before_app. right. right. apply before_app. right. right.
             apply before_app. right. left. auto.
        * apply before_app. right. right. apply before_app. right. right.
          apply before_app. right. right. exact H.
    - apply Hmid; [apply HK; assumption | apply in_app_iff; left; apply HF; assumption].
  Qed.
End Before.

(** ** What is proved *)

Module OnlineTopoSortLaws (S : SetSig) (G : DirectedSig with Definition elt := S.elt).
  Module DV := DirectedView G.
  Module TL := TopoSortLaws S DV.
  Include OnlineTopoSort S G TL.
  Module I := DirectedInstances G.
  Import I.

  #[local] Instance vdec : DecEq S.elt := G.eq_dec.

  (** The invariant: [order n] is a topological order of the graph, or a
      cycle of it. *)
  Definition ok {W : Type} (n : t W) : Prop :=
    G.inv (graph n) /\
    match order n with
    | Sorted l => topo_order (graph n) l
    | Cyclic c => cycle OneWay (graph n) c
    end.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (n : t W) (l : list S.elt).

    (** **** Orders as [before] *)

    Lemma forward_before g l x y : forward g l -> edge g x y -> In x l -> before l x y.
    Proof.
      intros Hf He Hx. destruct (in_split x l Hx) as (l1 & l2 & E).
      exists l1, l2. split; [exact E | exact (Hf l1 x l2 E y He)].
    Qed.

    Lemma before_forward g l : NoDup l -> (forall x y, edge g x y -> before l x y) -> forward g l.
    Proof.
      intros Hn Hb l1 x l2 E y He. pose proof (Hb x y He) as H. rewrite E in H, Hn.
      apply before_app in H. destruct H as [H | [[Hx _] | H]].
      - exfalso. apply (nodup_disj l1 (x :: l2) x Hn (proj1 (before_in _ _ _ H))). left. reflexivity.
      - exfalso. apply (nodup_disj l1 (x :: l2) x Hn Hx). left. reflexivity.
      - apply before_cons in H. destruct H as [[_ Hy] | H]; [exact Hy |].
        exfalso. pose proof (nodup_app_r _ _ Hn) as Hn'. apply NoDup_cons_iff in Hn' as [Hx _].
        exact (Hx (proj1 (before_in _ _ _ H))).
    Qed.

    (* the edges of a topological order go forward *)
    Lemma topo_before g l x y : topo_order g l -> edge g x y -> before l x y.
    Proof.
      intros (_ & Hv & Hf) He. apply (forward_before g); [exact Hf | exact He |].
      apply Hv, (proj1 He).
    Qed.

    (** A topological order of a graph with the same vertices and fewer
        edges. *)
    Lemma topo_fewer g g' l : topo_order g l -> (forall x, vertex g' x <-> vertex g x) ->
      (forall x y, edge g' x y -> edge g x y) -> topo_order g' l.
    Proof.
      intros Hl Hv He. pose proof Hl as (Hn & Hl' & _). split; [exact Hn |]. split.
      - intro x. rewrite Hv. apply Hl'.
      - apply before_forward; [exact Hn |]. intros x y Hxy. exact (topo_before g l x y Hl (He x y Hxy)).
    Qed.

    (** **** Splitting and marking *)

    Lemma split_some x l a b : split x l = Some (a, b) -> l = a ++ x :: b.
    Proof.
      revert a b. induction l as [| y l IH]; intros a b; cbn; [discriminate |].
      destruct (G.eq_dec y x) as [-> | _]; [intro E; injection E as <- <-; reflexivity |].
      destruct (split x l) as [[a' b'] |] eqn:Es; [| discriminate].
      intro E. injection E as <- <-. rewrite (IH a' b' eq_refl). reflexivity.
    Qed.

    Lemma split_none x l : split x l = None -> ~ In x l.
    Proof.
      induction l as [| y l IH]; cbn; [auto |].
      destruct (G.eq_dec y x) as [_ | Hne]; [discriminate |].
      destruct (split x l) as [[a b] |]; [discriminate |]. intros _ [E | H]; [exact (Hne E) | exact (IH eq_refl H)].
    Qed.

    Lemma add_all_spec ys s x : S.mem x (add_all ys s) = true <-> In x ys \/ S.mem x s = true.
    Proof.
      unfold add_all. revert s. induction ys as [| y ys IH]; intro s; cbn [fold_left In].
      - tauto.
      - rewrite IH, S.mem_add. split.
        + intros [H | [H | H]]; [left; right; exact H | left; left; symmetry; exact H | right; exact H].
        + intros [[H | H] | H]; [right; left; symmetry; exact H | left; exact H | right; right; exact H].
    Qed.

    Lemma mark_mono g r s x : S.mem x s = true -> S.mem x (mark g r s) = true.
    Proof.
      unfold mark. revert s. induction r as [| z r IH]; intros s Hx; cbn [fold_left]; [exact Hx |].
      apply IH. unfold step. destruct (S.mem z s); [apply add_all_spec; right |]; exact Hx.
    Qed.

    Lemma mark_new g r s y : S.mem y (mark g r s) = true ->
      S.mem y s = true \/ exists z, In z r /\ In y (G.succs_of g z).
    Proof.
      unfold mark. revert s. induction r as [| z r IH]; intros s Hy; cbn [fold_left] in Hy; [left; exact Hy |].
      destruct (IH _ Hy) as [H | (z' & Hz' & Hy')]; [| right; exists z'; split; [right |]; assumption].
      unfold step in H. destruct (S.mem z s); [| left; exact H].
      apply add_all_spec in H. destruct H as [H | H]; [right; exists z; split; [left |]; auto | left; exact H].
    Qed.

    Lemma mark_split g P x Q s : mark g (P ++ x :: Q) s = mark g Q (step g (mark g P s) x).
    Proof. unfold mark. rewrite fold_left_app. reflexivity. Qed.

    Lemma step_mem g s x : S.mem x s = true -> step g s x = add_all (G.succs_of g x) s.
    Proof. intro H. unfold step. rewrite H. reflexivity. Qed.

    Lemma step_not g s x : S.mem x s = false -> step g s x = s.
    Proof. intro H. unfold step. rewrite H. reflexivity. Qed.

    (** What is marked has its successors in [r] marked, as long as the
        edges within [r] go forward in it. *)
    Lemma mark_closed g r s x y : NoDup r ->
      (forall z w, In z r -> In w r -> In w (G.succs_of g z) -> before r z w) ->
      In x r -> S.mem x (mark g r s) = true -> In y (G.succs_of g x) -> In y r ->
      S.mem y (mark g r s) = true.
    Proof.
      intros Hn Hord Hx Hm Hy Hyr. destruct (in_split x r Hx) as (P & Q & Er).
      rewrite Er in Hm |- *. rewrite mark_split in Hm |- *.
      destruct (S.mem x (mark g P s)) eqn:Hx'.
      - rewrite (step_mem g _ x Hx'). apply (mark_mono g Q). apply add_all_spec. left. exact Hy.
      - exfalso. rewrite (step_not g _ x Hx') in Hm.
        destruct (mark_new g Q _ x Hm) as [H | (z & Hz & Hxz)]; [congruence |].
        assert (Hzr : In z r) by (rewrite Er; apply in_or_app; right; right; exact Hz).
        apply (before_asym r x z Hn).
        + rewrite Er. apply before_app. right. right. apply before_cons. left. auto.
        + exact (Hord z x Hzr Hx Hxz).
    Qed.

    (** **** Kept by every operation *)

    Lemma ok_rebuild g : G.inv g -> ok (rebuild g).
    Proof.
      intro Hg. unfold rebuild. split; [exact Hg |]. cbn [order graph]. destruct (TL.toposort g) as [l | c] eqn:E.
      - exact (TL.toposort_sorted g l Hg E).
      - exact (TL.toposort_cycle g c Hg E).
    Qed.

    (** The same order, for a graph with the same vertices and edges. *)
    Lemma ok_same n g' : ok n -> G.inv g' -> (forall x, vertex g' x <-> vertex (graph n) x) ->
      (forall x y, edge g' x y <-> edge (graph n) x y) -> ok (Topo g' (order n)).
    Proof.
      intros [_ Ho] Hg' Hv He. split; [exact Hg' |]. cbn [order graph].
      assert (Heq : gequiv g' (graph n)) by (split; [exact Hv | exact He]).
      destruct (order n) as [l | c].
      - apply (topo_order_gequiv g' (graph n) l Heq), Ho.
      - apply (cycle_gequiv OneWay g' (graph n) c Heq), Ho.
    Qed.

    Lemma ok_empty : ok (@empty W).
    Proof.
      pose proof (@vertex_gc_empty _ _ _ _ _ (@G.cons_laws W)) as Hv.
      split; [exact (@wf_gc_empty _ _ _ _ _ G.cons_laws) |]. cbn [order graph empty].
      split; [constructor | split].
      - intro x. split; [intro H; destruct (Hv x H) | intros []].
      - apply before_forward; [constructor |]. intros x y [Hx _]. destruct (Hv x Hx).
    Qed.

    Lemma ok_of_graph g : G.inv g -> ok (of_graph g).
    Proof. apply ok_rebuild. Qed.

    Lemma ok_add_vertex v n : ok n -> ok (add_vertex v n).
    Proof.
      intros [Hg Ho]. unfold add_vertex.
      set (g' := G.add_vertex v (graph n)).
      assert (Hg' : G.inv g') by exact (@wf_gc_vertex _ _ _ _ _ G.cons_laws _ v Hg).
      assert (Hv : forall x, vertex g' x <-> vertex (graph n) x \/ x = v)
        by exact (fun x => @vertex_gc_vertex _ _ _ _ _ G.cons_laws _ v x Hg).
      assert (He : forall x y, edge g' x y <-> edge (graph n) x y)
        by exact (fun x y => @edge_gc_vertex _ _ _ _ _ G.cons_laws _ v x y Hg).
      destruct (G.has_vertex (graph n) v) eqn:Hin.
      - apply G.has_vertex_spec in Hin. apply (ok_same n); [split; assumption | exact Hg' | | exact He].
        intro x. rewrite Hv. split; [intros [H | ->]; [exact H | exact Hin] | auto].
      - assert (Hout : ~ vertex (graph n) v) by (intro H; pose proof (proj2 (G.has_vertex_spec _ v) H); congruence).
        destruct (order n) as [l | c]; (split; [exact Hg' |]); cbn [order graph].
        + destruct Ho as (Hn & Hl & Hf). split; [| split].
          * constructor; [intro H; apply Hout, Hl, H | exact Hn].
          * intro x. rewrite Hv, Hl. cbn [In].
            split; intros [H | H]; [right; exact H | left; symmetry; exact H | right; symmetry; exact H | left; exact H].
          * apply before_forward; [constructor; [intro H; apply Hout, Hl, H | exact Hn] |].
            intros x y Hxy. apply He in Hxy. apply before_cons. right.
            exact (topo_before (graph n) l x y (conj Hn (conj Hl Hf)) Hxy).
        + apply (cycle_mono OneWay (graph n) g'); [intros x y Hxy; apply He; exact Hxy | exact Ho].
    Qed.

    (** The heart of it: [link] keeps the invariant, for a graph [g'] with
        the vertices of [g] and the edges of [g], with [u -> v] if both are
        vertices. *)
    Lemma ok_link u v (g' : G.graph W) n : ok n -> G.inv g' ->
      (forall x, vertex g' x <-> vertex (graph n) x) ->
      (forall x y, edge g' x y <-> edge (graph n) x y \/ (x = u /\ y = v /\ vertex (graph n) u /\ vertex (graph n) v)) ->
      ok (link u v g' n).
    Proof.
      intros [Hg Ho] Hg' Hv He. set (g := graph n) in *. unfold link. fold g. cbv zeta.
      destruct (G.has_vertex g u && G.has_vertex g v) eqn:Huv.
      2:{ (* not both vertices: the same edges *)
        apply (ok_same n); [split; assumption | exact Hg' | exact Hv |].
        intros x y. rewrite He. split; [| intro H; left; exact H]. intros [H | (_ & _ & Hu & Hw)]; [exact H |].
        exfalso. pose proof (proj2 (G.has_vertex_spec _ u) Hu) as E1. pose proof (proj2 (G.has_vertex_spec _ v) Hw) as E2.
        rewrite E1, E2 in Huv. discriminate. }
      apply andb_true_iff in Huv. destruct Huv as [Hu0 Hw0].
      assert (Hu : vertex g u) by exact (proj1 (G.has_vertex_spec g u) Hu0).
      assert (Hw : vertex g v) by exact (proj1 (G.has_vertex_spec g v) Hw0).
      assert (Hmore : forall x y, edge g x y -> edge g' x y) by (intros x y H; apply He; left; exact H).
      destruct (order n) as [l | c] eqn:Eo.
      2:{ split; [exact Hg' |]. apply (cycle_mono OneWay g g'); [exact Hmore | exact Ho]. }
      pose proof Ho as (Hn & Hl & Hf).
      destruct (split v l) as [[a b] |] eqn:Hs1; [| apply ok_rebuild, Hg'].
      apply split_some in Hs1.
      destruct (split u b) as [[b1 b2] |] eqn:Hs2.
      - apply split_some in Hs2.
        set (r := v :: b1 ++ [u]).
        set (f := mark g r (S.add v S.empty)).
        destruct (S.mem u f) eqn:Hmu; [apply ok_rebuild, Hg' |].
        assert (El : l = a ++ r ++ b2) by (rewrite Hs1, Hs2; unfold r; cbn; rewrite <- app_assoc; reflexivity).
        assert (Hnl : NoDup (a ++ r ++ b2)) by (rewrite <- El; exact Hn).
        assert (Hnr : NoDup r) by exact (nodup_app_l _ _ (nodup_app_r _ _ Hnl)).
        assert (Hur : In u r) by (unfold r; right; apply in_or_app; right; left; reflexivity).
        assert (Hvr : In v r) by (unfold r; left; reflexivity).
        assert (Hpl : Permutation (a ++ r ++ b2)
                        (a ++ filter (fun x => negb (S.mem x f)) r ++ filter (fun x => S.mem x f) r ++ b2)).
        { apply Permutation_app_head. rewrite app_assoc. apply Permutation_app_tail, perm_partition. }
        assert (Hnl' : NoDup (a ++ filter (fun x => negb (S.mem x f)) r ++ filter (fun x => S.mem x f) r ++ b2))
          by exact (Permutation_NoDup Hpl Hnl).
        split; [exact Hg' |]. cbn [order graph]. split; [exact Hnl' | split].
        + intro x. rewrite Hv, Hl, El. split; intro H.
          * exact (Permutation_in _ Hpl H).
          * exact (Permutation_in _ (Permutation_sym Hpl) H).
        + apply before_forward; [exact Hnl' |].
          apply (reorder (edge g) (edge g') (fun x => S.mem x f) a r b2 u v).
          * intros x y Hxy. rewrite <- El. exact (topo_before g l x y Ho Hxy).
          * intros x y Hx Hmx Hxy Hy. apply (mark_closed g r _ x y Hnr); [| exact Hx | exact Hmx | exact (proj2 Hxy) | exact Hy].
            intros z w Hz Hw' Hzw. apply (before_sub a r b2); [exact Hnl | | exact Hz | exact Hw'].
            rewrite <- El. apply (topo_before g l z w Ho). split; [| exact Hzw].
            apply Hl. rewrite El. apply in_or_app. right. apply in_or_app. left. exact Hz.
          * intros x y Hxy. apply He in Hxy. destruct Hxy as [H | (-> & -> & _)]; [left; exact H | right; auto].
          * exact Hur.
          * exact Hvr.
          * exact Hmu.
          * apply mark_mono. apply S.mem_add. left. reflexivity.
      - apply split_none in Hs2.
        destruct (G.eq_dec u v) as [_ | Hne]; [apply ok_rebuild, Hg' |].
        (* [u] comes before [v] already *)
        split; [exact Hg' |]. cbn [order graph]. split; [exact Hn | split].
        + intro x. rewrite Hv. apply Hl.
        + apply before_forward; [exact Hn |]. intros x y Hxy. apply He in Hxy.
          destruct Hxy as [H | (-> & -> & _)]; [exact (topo_before g l x y Ho H) |].
          rewrite Hs1. apply before_app. right. left. split; [| left; reflexivity].
          apply Hl in Hu. rewrite Hs1 in Hu. apply in_app_or in Hu.
          destruct Hu as [H | [E | H]]; [exact H | congruence | contradiction].
    Qed.

    Lemma ok_add_edge u v n : ok n -> ok (add_edge u v n).
    Proof.
      intro Hn. pose proof (proj1 Hn) as Hg. apply ok_link; [exact Hn | | |].
      - exact (@wf_gc_edge _ _ _ _ _ G.cons_laws _ u v Hg).
      - exact (fun x => @vertex_gc_edge _ _ _ _ _ G.cons_laws _ u v x Hg).
      - exact (fun x y => @edge_gc_edge _ _ _ _ _ G.cons_laws _ u v x y Hg).
    Qed.

    Lemma ok_add_weight (w : W) u v n : ok n -> ok (add_weight w u v n).
    Proof.
      intro Hn. pose proof (proj1 Hn) as Hg. apply ok_link; [exact Hn | | |].
      - exact (@wf_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v Hg).
      - exact (fun x => @vertex_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v x Hg).
      - exact (fun x y => @edge_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v x y Hg).
    Qed.

    Lemma ok_remove_vertex v n : ok n -> ok (remove_vertex v n).
    Proof.
      intros [Hg Ho]. unfold remove_vertex.
      set (g' := G.remove_vertex v (graph n)).
      assert (Hg' : G.inv g') by exact (@wf_gr_vertex _ _ _ _ _ G.remove_laws _ v Hg).
      destruct (order n) as [l | c]; [| apply ok_rebuild, Hg'].
      destruct Ho as (Hn & Hl & Hf).
      set (p := fun x => if G.eq_dec x v then false else true).
      assert (Hp : forall x, p x = true <-> x <> v).
      { intro x. unfold p. destruct (G.eq_dec x v) as [E | N]; split; intro H;
          [discriminate | contradiction | exact N | reflexivity]. }
      assert (Hn' : NoDup (filter p l)) by exact (NoDup_filter p Hn).
      split; [exact Hg' |]. cbn [order graph]. split; [exact Hn' | split].
      - intro x. transitivity (vertex (graph n) x /\ x <> v);
          [exact (@vertex_gr_vertex _ _ _ _ _ G.remove_laws _ v x Hg) |].
        rewrite Hl, filter_In, Hp. reflexivity.
      - apply before_forward; [exact Hn' |]. intros x y Hxy.
        apply (@edge_gr_vertex _ _ _ _ _ G.remove_laws _ v x y Hg) in Hxy. destruct Hxy as (Hxy & Hx & Hy).
        apply before_filter; [exact (topo_before _ l x y (conj Hn (conj Hl Hf)) Hxy) | apply Hp, Hx | apply Hp, Hy].
    Qed.

    Lemma ok_remove_edge u v n : ok n -> ok (remove_edge u v n).
    Proof.
      intros [Hg Ho]. unfold remove_edge.
      set (g' := G.remove_edge u v (graph n)).
      assert (Hg' : G.inv g') by exact (@wf_gr_edge _ _ _ _ _ G.remove_edge_laws _ u v Hg).
      destruct (order n) as [l | c]; [| apply ok_rebuild, Hg'].
      split; [exact Hg' |]. cbn [order graph]. apply (topo_fewer (graph n)); [exact Ho | |].
      - intro x. exact (@vertex_gr_edge _ _ _ _ _ G.remove_edge_laws _ u v x Hg).
      - intros x y Hxy. apply (@edge_gr_edge _ _ _ _ _ G.remove_edge_laws _ u v x y Hg) in Hxy. exact (proj1 Hxy).
    Qed.

    (** **** What the order is *)

    (** An order is a topological order of the graph... *)
    Theorem order_sorted n l : ok n -> order n = Sorted l -> topo_order (graph n) l.
    Proof. intros [_ Ho] E. rewrite E in Ho. exact Ho. Qed.

    (** ... and a cycle a cycle of it, which shows that there is none. *)
    Theorem order_cyclic n c : ok n -> order n = Cyclic c -> cycle OneWay (graph n) c.
    Proof. intros [_ Ho] E. rewrite E in Ho. exact Ho. Qed.

    (** [is_dag] says yes exactly when the graph has no cycle. *)
    Theorem is_dag_spec n : ok n -> is_dag n = true <-> acyclic OneWay (graph n).
    Proof.
      intros [_ Ho]. unfold is_dag. destruct (order n) as [l | c]; split.
      - intros _. exact (topo_order_acyclic (graph n) l Ho).
      - reflexivity.
      - discriminate.
      - intro Ha. exfalso. exact (Ha c Ho).
    Qed.

    (** It finds a cycle exactly when the sort, run offline on the same
        graph, does. *)
    Theorem online_offline n : ok n -> is_dag n = TL.is_dag (graph n).
    Proof.
      intro Hn. pose proof (is_dag_spec n Hn) as H1. pose proof (TL.is_dag_spec (graph n) (proj1 Hn)) as H2.
      destruct (is_dag n), (TL.is_dag (graph n)); try reflexivity; exfalso.
      - assert (E : false = true) by (apply H2, H1; reflexivity). discriminate.
      - assert (E : false = true) by (apply H1, H2; reflexivity). discriminate.
    Qed.

    Lemma graph_link u v (g' : G.graph W) n : graph (link u v g' n) = g'.
    Proof.
      unfold link, rebuild. cbv zeta.
      repeat match goal with
             | |- context [if ?b then _ else _] => destruct b
             | |- context [match ?x with Sorted _ => _ | Cyclic _ => _ end] => destruct x
             | |- context [match ?x with Some _ => _ | None => _ end] => destruct x as [[? ?] |]
             end; reflexivity.
    Qed.

    (** [try_add_edge] refuses an edge exactly when the graph with it has a
        cycle; otherwise it adds it. *)
    Theorem try_add_edge_spec u v n : ok n ->
      (try_add_edge u v n = None <-> ~ acyclic OneWay (G.add_edge u v (graph n))) /\
      (forall n', try_add_edge u v n = Some n' -> n' = add_edge u v n).
    Proof.
      intro Hn. pose proof (ok_add_edge u v n Hn) as [_ Ho]. unfold try_add_edge. cbv zeta.
      assert (Eg : graph (add_edge u v n) = G.add_edge u v (graph n)) by apply graph_link.
      rewrite Eg in Ho. split.
      - destruct (order (add_edge u v n)) as [l | c]; split.
        + discriminate.
        + intro Ha. exfalso. exact (Ha (topo_order_acyclic _ l Ho)).
        + intros _ Ha. exact (Ha c Ho).
        + reflexivity.
      - intro n'. destruct (order (add_edge u v n)); [intro E; injection E as <-; reflexivity | discriminate].
    Qed.
  End Laws.
End OnlineTopoSortLaws.
