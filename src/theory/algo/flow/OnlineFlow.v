(** * A maximum flow, kept up to date as the network changes

    A directed graph, the capacities of its edges, a source and a sink, and
    the result of Dinitz's algorithm on them (algo/flow/Flow.v): a maximum
    flow and a minimum cut. When the network changes, the algorithm starts
    again from the flow it had, not from nothing ([update]). Adding a
    vertex, an edge, or capacity leaves that flow a flow of the new network
    ([warm_grow]), so the algorithm only has to find the paths that the
    change opened: after adding one edge, a phase or two, where starting
    from nothing would take up to [V]. A change that takes capacity away,
    such as removing an edge, may leave a flow that is too much for the new
    network: Dinitz's algorithm then rejects it, and [update] starts from
    nothing instead. Either way the result is a maximum flow of the network
    as it is.

    - [OnlineFlow] is the code, extracted to OCaml. It is a functor over the
      weights, the vertices, a directed graph ([DirectedSig], model/Directed.v)
      and the offline algorithm itself, as [MaxFlowOf]: its flows, the flow
      [no_flow], and [dinitz]. OCaml gives it [Maxflow.Flow], the module
      that [Flow] (algorithms/flow/flow.ml) uses; the online code has no
      algorithm of its own.
    - [OnlineFlowLaws] proves it, with [Flow.FlowLaws] as the offline
      algorithm. [ok n] says that the result of [n] is what the offline
      algorithm's spec asks of a result for its network: a maximum flow and
      a minimum cut, or a rejection when the source is the sink, or either
      is not a vertex ([maximal]). [create] gives an [ok] network, and every
      change keeps it ([ok_update], [ok_add_vertex], ...). So:
      - [online_offline]: the network is rejected exactly when Dinitz's
        algorithm, run from nothing on the same graph, rejects it, and
        otherwise both flows are worth the same: the online result is the
        offline one, up to which maximum flow it is;
      - [warm_grow]: after a change that only adds (a vertex, an edge,
        capacity), the flow it had is still a flow, so the offline algorithm
        does not reject it, and [update] goes on from it. *)

From Stdlib Require Import List Bool Permutation.
Import ListNotations.
From Fungi.spec Require Import Graph GraphCons GraphWeight.
From Fungi.model Require Import Sigs View Directed.
From Fungi.algo.path Require Import Johnson.
From Fungi.algo.flow Require Import Network Augmenting Flow.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The offline algorithm *)

(** What the online code takes of the offline algorithm: its flows, the
    empty one, and Dinitz's algorithm from a given flow, for at most so many
    phases. [Flow.Flow W S M (DirectedView G)] is one. *)
Module Type MaxFlowOf (W : PathGroupSig) (S : SetSig) (G : DirectedSig with Definition elt := S.elt).
  Parameter flow : Type.
  Parameter no_flow : flow.
  Parameter dinitz : G.graph W.t -> S.elt -> S.elt -> flow -> nat -> outcome flow S.elt.
End MaxFlowOf.

(** ** The code *)

Module OnlineFlow (W : PathGroupSig) (S : SetSig) (G : DirectedSig with Definition elt := S.elt)
    (F : MaxFlowOf W S G).

  (** A network: a graph, whose weights are the capacities, a source, a
      sink, and what Dinitz's algorithm gave for them. *)
  Record t : Type := Net {
    graph  : G.graph W.t;
    source : S.elt;
    sink   : S.elt;
    result : outcome F.flow S.elt }.

  (** The flow of a result; [no_flow] if it has none. *)
  Definition current (r : outcome F.flow S.elt) : F.flow :=
    match r with
    | Maximum f _ => f
    | Stopped f   => f
    | Rejected    => F.no_flow
    end.

  (** As many phases as Dinitz's algorithm needs: [V] ([dinitz_total],
      Flow.v). *)
  Definition phases (g : G.graph W.t) : nat := length (G.vertices_of g).

  (** Dinitz's algorithm on [g] from the flow [f]; from nothing if [f] is
      not a flow of [g]. *)
  Definition solve (g : G.graph W.t) (s t : S.elt) (f : F.flow) : outcome F.flow S.elt :=
    match F.dinitz g s t f (phases g) with
    | Rejected => F.dinitz g s t F.no_flow (phases g)
    | r        => r
    end.

  (** [create g src snk]: the network [g] from [src] to [snk], with a
      maximum flow. *)
  Definition create (g : G.graph W.t) (src snk : S.elt) : t := Net g src snk (solve g src snk F.no_flow).

  (** [update g n]: the network [n], with the graph [g] instead, and a
      maximum flow found from the one [n] had. *)
  Definition update (g : G.graph W.t) (n : t) : t :=
    Net g (source n) (sink n) (solve g (source n) (sink n) (current (result n))).

  (** [add_vertex v n]: [n] with the vertex [v]. *)
  Definition add_vertex (v : S.elt) (n : t) : t := update (G.add_vertex v (graph n)) n.

  (** [add_edge u v n]: [n] with the edge [u -> v], with no capacity until it
      has a weight. *)
  Definition add_edge (u v : S.elt) (n : t) : t := update (G.add_edge u v (graph n)) n.

  (** [add_weight w u v n]: [n] with the capacity [w] on [u -> v]. More than
      it had, the flow goes on from where it was; less, it may start again. *)
  Definition add_weight (w : W.t) (u v : S.elt) (n : t) : t := update (G.add_weight w u v (graph n)) n.

  (** [remove_vertex v n]: [n] without [v] and its edges. *)
  Definition remove_vertex (v : S.elt) (n : t) : t := update (G.remove_vertex v (graph n)) n.

  (** [remove_edge u v n]: [n] without the edge [u -> v]. *)
  Definition remove_edge (u v : S.elt) (n : t) : t := update (G.remove_edge u v (graph n)) n.
End OnlineFlow.

(** ** What is proved *)

Module OnlineFlowLaws (W : LawfulPathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : DirectedSig with Definition elt := S.elt).
  Module DV := DirectedView G.
  Module FL := FlowLaws W S M DV.
  Include OnlineFlow W S G FL.
  Module DI := DirectedInstances G.
  Import DI.

  Section Laws.
    Variable g : G.graph W.t.

    #[local] Notation vs := (G.vertices_of g).
    #[local] Notation feasible s t f := (FL.AL.N.feasible vs (FL.cap g) s t (FL.flow_of f)).
    #[local] Notation fvalue s f := (FL.AL.N.value vs s (FL.flow_of f)).

    (** What the offline spec asks of a result, beyond being worth as much
        as where it started: a maximum flow and a minimum cut; or, if there
        is none to find, a rejection. *)
    Definition maximal (s t : S.elt) (r : outcome FL.flow S.elt) : Prop :=
      match r with
      | Maximum f cut =>
          In s vs /\ In t vs /\ feasible s t f /\
          FL.AL.N.is_cut s t (FL.AL.in_cut cut) /\ fvalue s f = FL.AL.N.cut_cap vs (FL.cap g) (FL.AL.in_cut cut) /\
          (forall h, FL.AL.N.feasible vs (FL.cap g) s t h -> W.leb (FL.AL.N.value vs s h) (fvalue s f) = true) /\
          (forall S', FL.AL.N.is_cut s t S' ->
             W.leb (FL.AL.N.cut_cap vs (FL.cap g) (FL.AL.in_cut cut)) (FL.AL.N.cut_cap vs (FL.cap g) S') = true)
      | Stopped _ => False
      | Rejected => s = t \/ ~ In s vs \/ ~ In t vs
      end.

    (** Dinitz's algorithm rejects what is not a network from a vertex to
        another. *)
    Lemma dinitz_accepts s t f k : FL.dinitz g s t f k <> Rejected -> s <> t /\ In s vs /\ In t vs.
    Proof.
      unfold FL.dinitz, FL.A.dinitz. cbv zeta.
      match goal with |- context [if ?b then _ else _] => destruct b eqn:E end;
        [intro H; exfalso; apply H; reflexivity |].
      intros _. rewrite !orb_false_iff, !negb_false_iff in E. destruct E as [[[E1 E2] E3] _].
      split; [| split].
      - intro Est. subst t. pose proof (proj2 (FL.AL.same_spec s s) eq_refl) as Hss.
        unfold FL.AL.same in Hss. unfold FL.A.same in E1. congruence.
      - exact (proj1 (FL.AL.set_of_spec _ _) E2).
      - exact (proj1 (FL.AL.set_of_spec _ _) E3).
    Qed.

    Hypothesis Hg : G.inv g.

    (** Dinitz's algorithm, from a flow, gives what the spec asks, or
        rejects the flow; from nothing it never does. *)
    Lemma dinitz_maximal s t f :
      FL.dinitz g s t f (phases g) = Rejected /\ ~ feasible s t f \/ maximal s t (FL.dinitz g s t f (phases g)).
    Proof.
      pose proof (FL.dinitz_spec g Hg s t f (phases g)) as Hspec.
      pose proof (FL.dinitz_total g Hg s t f (phases g) (le_n _)) as Htot.
      destruct (FL.dinitz g s t f (phases g)) as [f' cut | f' |] eqn:E.
      - right. destruct (dinitz_accepts s t f (phases g)) as (_ & Hs & Ht); [rewrite E; discriminate |].
        destruct Hspec as (Hf & _ & Hrest). exact (conj Hs (conj Ht (conj Hf Hrest))).
      - destruct Htot.
      - destruct Hspec as [Hst | [Hs | [Ht | Hn]]].
        + right. left. exact Hst.
        + right. right. left. exact Hs.
        + right. right. right. exact Ht.
        + left. split; [reflexivity | exact Hn].
    Qed.

    (** [solve] gives what the spec asks, whatever flow it starts from. *)
    Theorem solve_maximal s t f : maximal s t (solve g s t f).
    Proof.
      unfold solve. destruct (dinitz_maximal s t f) as [[E _] | H].
      - rewrite E. destruct (dinitz_maximal s t FL.no_flow) as [[_ Hn] | H]; [| exact H].
        exfalso. exact (Hn (FL.no_flow_feasible g s t)).
      - destruct (FL.dinitz g s t f (phases g)) as [f' cut | f' |] eqn:E; [exact H | destruct H |].
        destruct (dinitz_maximal s t FL.no_flow) as [[_ Hn] | H']; [| exact H'].
        exfalso. exact (Hn (FL.no_flow_feasible g s t)).
    Qed.
  End Laws.

  (** The invariant: the graph keeps its laws, and the result is what the
      spec asks for it. *)
  Definition ok (n : t) : Prop := G.inv (graph n) /\ maximal (graph n) (source n) (sink n) (result n).

  Lemma ok_create g s t : G.inv g -> ok (create g s t).
  Proof. intro Hg. split; [exact Hg | apply solve_maximal, Hg]. Qed.

  (** Any change keeps it, as long as the graph keeps its laws. *)
  Lemma ok_update g n : G.inv g -> ok (update g n).
  Proof. intro Hg. split; [exact Hg | apply solve_maximal, Hg]. Qed.

  Lemma ok_add_vertex v n : ok n -> ok (add_vertex v n).
  Proof. intros [Hg _]. apply ok_update. exact (@wf_gc_vertex _ _ _ _ _ G.cons_laws _ v Hg). Qed.

  Lemma ok_add_edge u v n : ok n -> ok (add_edge u v n).
  Proof. intros [Hg _]. apply ok_update. exact (@wf_gc_edge _ _ _ _ _ G.cons_laws _ u v Hg). Qed.

  Lemma ok_add_weight w u v n : ok n -> ok (add_weight w u v n).
  Proof. intros [Hg _]. apply ok_update. exact (@wf_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v Hg). Qed.

  Lemma ok_remove_vertex v n : ok n -> ok (remove_vertex v n).
  Proof. intros [Hg _]. apply ok_update. exact (@wf_gr_vertex _ _ _ _ _ G.remove_laws _ v Hg). Qed.

  Lemma ok_remove_edge u v n : ok n -> ok (remove_edge u v n).
  Proof. intros [Hg _]. apply ok_update. exact (@wf_gr_edge _ _ _ _ _ G.remove_edge_laws _ u v Hg). Qed.

  (** **** Online and offline *)

  (** The network is rejected exactly when Dinitz's algorithm, run from
      nothing on its graph, rejects it; and otherwise, the online flow and
      the offline one are worth the same. *)
  Theorem online_offline n : ok n ->
    let r := FL.dinitz (graph n) (source n) (sink n) FL.no_flow (phases (graph n)) in
    (result n = Rejected <-> r = Rejected) /\
    forall f cut f' cut', result n = Maximum f cut -> r = Maximum f' cut' ->
      FL.value (graph n) f (source n) = FL.value (graph n) f' (source n).
  Proof.
    intros [Hg Hm]. cbv zeta.
    destruct n as [g s t r]. cbn [graph source sink result] in *.
    destruct (dinitz_maximal g Hg s t FL.no_flow) as [[_ Hn] | Hoff];
      [exfalso; exact (Hn (FL.no_flow_feasible g s t)) |].
    destruct r as [f cut | f |], (FL.dinitz g s t FL.no_flow (phases g)) as [f' cut' | f' |];
      cbn [maximal] in Hm, Hoff; try contradiction.
    - split; [split; discriminate |]. intros f1 cut1 f2 cut2 E1 E2.
      injection E1 as <- <-. injection E2 as <- <-.
      destruct Hm as (Hs & _ & Hf & _ & _ & Hmax & _). destruct Hoff as (_ & _ & Hf' & _ & _ & Hmax' & _).
      rewrite (FL.value_spec g Hg s t f Hf Hs), (FL.value_spec g Hg s t f' Hf' Hs).
      apply W.leb_antisym; [apply Hmax', Hf | apply Hmax, Hf'].
    - exfalso. destruct Hm as (Hs & Ht & _ & Hcut & _).
      destruct Hoff as [Est | [Hs' | Ht']]; [| contradiction | contradiction].
      subst t. destruct Hcut as [H1 H2]. congruence.
    - exfalso. destruct Hoff as (Hs & Ht & _ & Hcut & _).
      destruct Hm as [Est | [Hs' | Ht']]; [| contradiction | contradiction].
      subst t. destruct Hcut as [H1 H2]. congruence.
    - split; [split; reflexivity |]. intros f1 cut1 f2 cut2 E1 _. discriminate.
  Qed.

  (** The weights after each change, as G's laws give them. *)
  Lemma wt_add_vertex (g : G.graph W.t) v x y : G.inv g -> G.weight_of (G.add_vertex v g) x y = G.weight_of g x y.
  Proof. intro Hg. exact (@weight_gc_vertex _ _ _ _ _ _ _ _ G.weighted_cons_laws g v x y Hg). Qed.

  Lemma wt_add_edge (g : G.graph W.t) u v x y : G.inv g -> G.weight_of (G.add_edge u v g) x y = G.weight_of g x y.
  Proof. intro Hg. exact (@weight_gc_edge _ _ _ _ _ _ _ _ G.weighted_cons_laws g u v x y Hg). Qed.

  Lemma wt_add_weight (g : G.graph W.t) w u v : G.inv g -> In u (G.vertices_of g) -> In v (G.vertices_of g) ->
    G.weight_of (G.add_weight w u v g) u v = Some w.
  Proof. intros Hg Hu Hv. exact (@weight_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws g w u v Hg Hu Hv). Qed.

  Lemma wt_add_weight_other (g : G.graph W.t) w u v x y : G.inv g ->
    ~ (x = u /\ y = v /\ In u (G.vertices_of g) /\ In v (G.vertices_of g)) ->
    G.weight_of (G.add_weight w u v g) x y = G.weight_of g x y.
  Proof. intros Hg H. exact (@weight_gc_weight_other _ _ _ _ _ _ _ _ G.weighted_cons_laws g w u v x y Hg H). Qed.

  (** **** Changes that only add *)

  Module N := FL.AL.N.

  (** A flow stays one when vertices are added and capacities go up: the
      flow is [zero] wherever there was no capacity, so the new vertices
      have nothing going in or out. *)
  Section Grow.
    Variables (vs vs' : list S.elt) (c c' : S.elt -> S.elt -> W.t) (s t : S.elt).
    Hypotheses (Hnd : NoDup vs) (Hnd' : NoDup vs') (Hincl : incl vs vs').
    Hypothesis Hcap : forall x y, W.leb (c x y) (c' x y) = true.
    Hypothesis Hout : forall x y, ~ In x vs \/ ~ In y vs -> c x y = W.zero.

    Lemma feasible_grow f : N.feasible vs c s t f -> N.feasible vs' c' s t f.
    Proof.
      intros [Hnn Hc Hk].
      assert (Hz : forall x y, ~ In x vs \/ ~ In y vs -> f x y = W.zero).
      { intros x y H. apply W.leb_antisym; [rewrite <- (Hout x y H); apply Hc | apply Hnn]. }
      set (extra := filter (fun y => if in_dec G.eq_dec y vs then false else true) vs').
      assert (Hex : forall y, In y extra <-> In y vs' /\ ~ In y vs).
      { intro y. unfold extra. rewrite filter_In. destruct (in_dec G.eq_dec y vs); intuition discriminate. }
      assert (Hperm : Permutation (vs ++ extra) vs').
      { apply NoDup_Permutation.
        - apply NoDup_app; [exact Hnd | apply NoDup_filter, Hnd' |]. intros a Ha Hb. apply Hex in Hb. tauto.
        - exact Hnd'.
        - intro x. rewrite in_app_iff, Hex. split; [intros [H | [H _]]; [apply Hincl, H | exact H] |].
          intro H. destruct (in_dec G.eq_dec x vs); tauto. }
      assert (Hsum : forall h, (forall y, ~ In y vs -> h y = W.zero) -> N.sum vs' h = N.sum vs h).
      { intros h Hh. rewrite <- (N.sum_perm _ _ h Hperm), N.sum_app.
        transitivity (W.add (N.sum vs h) W.zero); [| apply W.add_0_r].
        f_equal. apply N.sum_zero. intros y Hy. apply Hh, Hex, Hy. }
      constructor; [exact Hnn | intros u v; exact (W.leb_trans _ _ _ (Hc u v) (Hcap u v)) |].
      intros v Hv Hvs Hvt. unfold N.outflow, N.inflow.
      destruct (in_dec G.eq_dec v vs) as [Hin | Hnot].
      - rewrite (Hsum (fun u => f v u)), (Hsum (fun u => f u v)); [exact (Hk v Hin Hvs Hvt) | |];
          intros y Hy; apply Hz; [left | right]; exact Hy.
      - rewrite !N.sum_zero; [reflexivity | |]; intros y _; apply Hz; [right | left]; exact Hnot.
    Qed.
  End Grow.

  (** The capacities where there is no vertex are [zero]. *)
  Lemma cap_out g x y : G.inv g -> ~ In x (G.vertices_of g) \/ ~ In y (G.vertices_of g) -> FL.cap g x y = W.zero.
  Proof.
    intros Hg H. unfold FL.cap, FL.AL.cap, DV.weight_of. destruct (G.weight_of g x y) as [w |] eqn:E; [| reflexivity].
    exfalso. destruct (FL.Hwt g Hg x y w E) as [Hx Hy].
    destruct H as [H | H]; apply H; [exact Hx | exact (FL.Hcl g Hg x y Hx Hy)].
  Qed.

  (** So, from a graph to one with more vertices and capacities that are
      at least what they were, a flow of the first is a flow of the
      second. *)
  Theorem warm_grow g g' s t f : G.inv g -> G.inv g' ->
    incl (G.vertices_of g) (G.vertices_of g') ->
    (forall x y, W.leb (FL.cap g x y) (FL.cap g' x y) = true) ->
    N.feasible (G.vertices_of g) (FL.cap g) s t (FL.flow_of f) ->
    N.feasible (G.vertices_of g') (FL.cap g') s t (FL.flow_of f).
  Proof.
    intros Hg Hg' Hincl Hcap. apply feasible_grow; [exact (FL.Hvs g Hg) | exact (FL.Hvs g' Hg') | exact Hincl
      | exact Hcap | intros x y; apply cap_out, Hg].
  Qed.

  (** And Dinitz's algorithm, from it, does not reject it: [update] goes on
      from the flow it had, and does not start again. *)
  Theorem warm_update n g' f cut : ok n -> result n = Maximum f cut -> G.inv g' ->
    incl (G.vertices_of (graph n)) (G.vertices_of g') ->
    (forall x y, W.leb (FL.cap (graph n) x y) (FL.cap g' x y) = true) ->
    FL.dinitz g' (source n) (sink n) f (phases g') <> Rejected.
  Proof.
    intros [Hg Hm] Er Hg' Hincl Hcap E. rewrite Er in Hm. destruct Hm as (Hs & Ht & Hf & Hcut & _).
    pose proof (FL.dinitz_spec g' Hg' (source n) (sink n) f (phases g')) as Hspec. rewrite E in Hspec.
    destruct Hspec as [Est | [Hs' | [Ht' | Hn]]].
    - destruct Hcut as [H1 H2]. rewrite Est in H1. congruence.
    - exact (Hs' (Hincl _ Hs)).
    - exact (Ht' (Hincl _ Ht)).
    - exact (Hn (warm_grow (graph n) g' _ _ f Hg Hg' Hincl Hcap Hf)).
  Qed.

  (** The changes that only add are such: a vertex, an edge, and a weight
      that is no less than the one the edge had. *)
  Lemma leb_refl x : W.leb x x = true.
  Proof. destruct (W.leb_total x x) as [H | H]; exact H. Qed.

  Lemma zero_le_cap w : W.leb W.zero (if W.leb W.zero w then w else W.zero) = true.
  Proof. destruct (W.leb W.zero w) eqn:E; [exact E | apply leb_refl]. Qed.

  Theorem warm_add_vertex v n f cut : ok n -> result n = Maximum f cut ->
    FL.dinitz (G.add_vertex v (graph n)) (source n) (sink n) f (phases (G.add_vertex v (graph n))) <> Rejected.
  Proof.
    intros Hn Er. pose proof (proj1 Hn) as Hg.
    apply (warm_update n _ f cut Hn Er); [exact (@wf_gc_vertex _ _ _ _ _ G.cons_laws _ v Hg) | |].
    - intros x Hx. apply (@vertex_gc_vertex _ _ _ _ _ G.cons_laws _ v x Hg). left. exact Hx.
    - intros x y. unfold FL.cap, FL.AL.cap, DV.weight_of.
      rewrite (wt_add_vertex _ v x y Hg). apply leb_refl.
  Qed.

  Theorem warm_add_edge u v n f cut : ok n -> result n = Maximum f cut ->
    FL.dinitz (G.add_edge u v (graph n)) (source n) (sink n) f (phases (G.add_edge u v (graph n))) <> Rejected.
  Proof.
    intros Hn Er. pose proof (proj1 Hn) as Hg.
    apply (warm_update n _ f cut Hn Er); [exact (@wf_gc_edge _ _ _ _ _ G.cons_laws _ u v Hg) | |].
    - intros x Hx. apply (@vertex_gc_edge _ _ _ _ _ G.cons_laws _ u v x Hg). exact Hx.
    - intros x y. unfold FL.cap, FL.AL.cap, DV.weight_of.
      rewrite (wt_add_edge _ u v x y Hg). apply leb_refl.
  Qed.

  Theorem warm_add_weight w u v n f cut : ok n -> result n = Maximum f cut ->
    (forall w0, G.weight_of (graph n) u v = Some w0 -> W.leb w0 w = true) ->
    FL.dinitz (G.add_weight w u v (graph n)) (source n) (sink n) f (phases (G.add_weight w u v (graph n)))
      <> Rejected.
  Proof.
    intros Hn Er Hw. pose proof (proj1 Hn) as Hg.
    apply (warm_update n _ f cut Hn Er); [exact (@wf_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v Hg) | |].
    - intros x Hx. apply (@vertex_gc_weight _ _ _ _ _ _ _ _ G.weighted_cons_laws _ w u v x Hg). exact Hx.
    - intros x y. unfold FL.cap, FL.AL.cap, DV.weight_of.
      assert (Hother : ~ (x = u /\ y = v /\ In u (G.vertices_of (graph n)) /\ In v (G.vertices_of (graph n))) ->
                       W.leb (match G.weight_of (G.add_weight w u v (graph n)) x y with
                              | Some w1 => if W.leb W.zero w1 then w1 else W.zero | None => W.zero end)
                             (match G.weight_of (graph n) x y with
                              | Some w1 => if W.leb W.zero w1 then w1 else W.zero | None => W.zero end) = true /\
                       W.leb (match G.weight_of (graph n) x y with
                              | Some w1 => if W.leb W.zero w1 then w1 else W.zero | None => W.zero end)
                             (match G.weight_of (G.add_weight w u v (graph n)) x y with
                              | Some w1 => if W.leb W.zero w1 then w1 else W.zero | None => W.zero end) = true).
      { intro H. rewrite (wt_add_weight_other _ w u v x y Hg H).
        split; apply leb_refl. }
      destruct (G.eq_dec x u) as [Ex | Hxu]; [| apply Hother; intros (E & _); contradiction].
      destruct (G.eq_dec y v) as [Ey | Hyv]; [| apply Hother; intros (_ & E & _); contradiction].
      subst x y.
      destruct (in_dec G.eq_dec u (G.vertices_of (graph n))) as [Hu | Hu];
        [| apply Hother; intros (_ & _ & H & _); contradiction].
      destruct (in_dec G.eq_dec v (G.vertices_of (graph n))) as [Hv | Hv];
        [| apply Hother; intros (_ & _ & _ & H); contradiction].
      rewrite (wt_add_weight _ w u v Hg Hu Hv).
      destruct (G.weight_of (graph n) u v) as [w0 |] eqn:E0; [| apply zero_le_cap].
      specialize (Hw w0 eq_refl). destruct (W.leb W.zero w0) eqn:E1; [| apply zero_le_cap].
      rewrite (W.leb_trans _ _ _ E1 Hw). exact Hw.
  Qed.
End OnlineFlowLaws.
