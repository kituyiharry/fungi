(** * Maximum flows, over a view of a graph

    Edmonds-Karp and Ford-Fulkerson (Augmenting.v), over the weighted view of
    a graph (model/View.v): the weights of the edges are their capacities, a
    weight below [zero], or none, being a capacity of [zero]. On an
    undirected graph, each edge is a pair of arcs, one each way, each with
    the edge's weight as its capacity.

    A flow is a map from [u] to a map from [v] to the flow of [u -> v]
    ([flow_of]); what is not there is [zero]. [edmonds_karp g s t f fuel]
    and [ford_fulkerson g s t f fuel] start from the flow [f] (such as
    [no_flow]), and augment it at most [fuel] times. They give
    [Maximum f cut], a maximum flow and a minimum cut, as the vertices on
    the side of [s]; [Stopped f] if [fuel] ran out first; or [Rejected] if
    [s] is [t], one of them is not a vertex, or [f] is not a flow.
    Edmonds-Karp takes a shortest augmenting path each time, which a
    breadth-first search one layer at a time finds (Layers.v), so it never
    needs more than [V * (2E + 1)] of them, [E] the number of edges
    ([edmonds_karp_total], EdmondsKarp.v): with that much [fuel], it never
    gives [Stopped]. Ford-Fulkerson takes the first path a depth-first
    search finds, and may need as many as the value of the flow: [fuel]
    keeps it total; with integer capacities, the capacity out of [s], plus
    one, is enough ([ford_fulkerson_total]). Both searches stop once they
    reach [t].
    [dinitz g s t f fuel] does the same by Dinitz's algorithm (Dinitz.v),
    in at most [fuel] phases: each a breadth-first search, then as many
    paths of the levels it found as there are, each found in [O(V)] on
    average. It never needs more than [V] phases ([dinitz_total]).

    - [Flow] is the code, extracted to OCaml.
    - [FlowLaws] proves it, for every graph [g] of the view, with [cap] the
      capacities: [edmonds_karp_spec] and [ford_fulkerson_spec] say what
      [max_flow_spec] says (Augmenting.v): a [Maximum] is a flow
      ([N.feasible], Network.v) worth as much as any other, and its [cut]
      one that no cut is smaller than, its capacity the flow's value;
      [dinitz_spec] the same of [dinitz]; [value_spec]: [value] is the
      flow's value; [edmonds_karp_total] and [dinitz_total]: the bounds on
      the rounds of Edmonds-Karp and the phases of Dinitz;
      [ford_fulkerson_total]: with integer capacities, Ford-Fulkerson ends
      too, within the capacity out of [s] rounds. *)

From Stdlib Require Import List Bool.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.model Require Import Sigs View.
From Fungi.algo.path Require Import Walks Johnson.
From Fungi.algo.traverse Require Import Frontier Traversal.
From Fungi.algo.flow Require Export Augmenting.
From Fungi.algo.flow Require Import Layers EdmondsKarp Dinitz.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** Maximum flows in the graphs of [G], with weights [W] (which can be
    subtracted), and sets [S] and maps [M] of the vertices. For example, as
    ListImpl.v does:
<<
    Module ZFlow := Flow.FlowLaws ZWeight NatSet NatMap NatView.
>>
    [FlowLaws] takes the same arguments, with their laws, and has the
    proofs too; [Flow] has the code only. *)
Module Flow (W : PathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : WeightedViewSig with Definition elt := S.elt).
  Module A := Augmenting W S M.
  Module Bfs := Layers.Layers S.
  Module Dfs := Reach S Frontier.Lifo.

  (** A flow: for each [u], the flow of each [u -> v]. *)
  Definition flow : Type := A.flow.

  (** No flow anywhere. *)
  Definition no_flow : flow := M.empty.

  (** [flow_of f u v]: the flow of [u -> v]; [zero] if [f] has none. *)
  Definition flow_of (f : flow) (u v : S.elt) : W.t := A.fget f u v.

  (** [set_flow f u v x]: [f], with [x] for the flow of [u -> v]. *)
  Definition set_flow (f : flow) (u v : S.elt) (x : W.t) : flow := A.fset f u v x.

  (** [edmonds_karp g s t f fuel]: a maximum flow from [s] to [t], from
      [f], by at most [fuel] shortest augmenting paths. Each takes
      [O(V + E)], with maps and sets whose operations take [O(log V)]
      more. *)
  Definition edmonds_karp (g : G.graph W.t) (s t : S.elt) (f : flow) (fuel : nat) : outcome flow S.elt :=
    A.max_flow Bfs.visits (G.vertices_of g) (G.succs_of g) (G.weight_of g) s t f fuel.

  (** [ford_fulkerson g s t f fuel]: the same, the paths found depth
      first. *)
  Definition ford_fulkerson (g : G.graph W.t) (s t : S.elt) (f : flow) (fuel : nat) : outcome flow S.elt :=
    A.max_flow Dfs.visits (G.vertices_of g) (G.succs_of g) (G.weight_of g) s t f fuel.

  (** [dinitz g s t f fuel]: a maximum flow from [s] to [t], from [f], by
      Dinitz's algorithm, in at most [fuel] phases. Each takes [O(V E)],
      with maps and sets whose operations take [O(log V)] more; [V] are
      always enough. *)
  Definition dinitz (g : G.graph W.t) (s t : S.elt) (f : flow) (fuel : nat) : outcome flow S.elt :=
    A.dinitz Bfs.visits (G.vertices_of g) (G.succs_of g) (G.weight_of g) s t f fuel.

  (** [value g f s]: what leaves [s] in [f], less what comes back to it. *)
  Definition value (g : G.graph W.t) (f : flow) (s : S.elt) : W.t :=
    A.value (G.succs_of g) (A.transpose (G.vertices_of g) (G.succs_of g)) f s.

  (** [is_flow g s t f]: whether [f] is a flow from [s] to [t]: within the
      capacities, and kept at every vertex but [s] and [t]. *)
  Definition is_flow (g : G.graph W.t) (s t : S.elt) (f : flow) : bool :=
    A.feasibleb (G.vertices_of g) (G.succs_of g) (A.transpose (G.vertices_of g) (G.succs_of g))
      (G.weight_of g) s t f.
End Flow.

(** ** What is proved *)

Module FlowLaws (W : LawfulPathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : LawfulWeightedViewSig with Definition elt := S.elt).
  Include Flow W S M G.
  Module DZ := DinitzLaws W S M.
  Module EK := DZ.EK.
  Module AL := EK.AL.
  Module N := AL.N.
  Module VB := LayersLaws S.
  Module VD := VisitsLaws S Frontier.LifoLaws.

  Local Notation "x <=w y" := (W.leb x y = true) (at level 70, no associativity).

  Lemma bfs_ok : visits_ok Bfs.visits.
  Proof. exact VB.visits_ok_layers. Qed.

  Lemma bfs_levels : levels_ok Bfs.visits.
  Proof. exact VB.levels_ok_layers. Qed.

  Lemma bfs_closer : closer_ok Bfs.visits.
  Proof. exact VB.closer_ok_layers. Qed.

  Lemma dfs_ok : visits_ok Dfs.visits.
  Proof. exact VD.visits_ok_reach. Qed.

  Section Laws.
    Variable g : G.graph W.t.
    Hypothesis Hg : G.inv g.

    #[local] Notation vs := (G.vertices_of g).
    #[local] Notation succs := (G.succs_of g).
    #[local] Notation wt := (G.weight_of g).

    (** The capacities. *)
    Definition cap : S.elt -> S.elt -> W.t := AL.cap wt.

    Lemma Hvs : NoDup vs.
    Proof. exact (@vertices_nodup _ _ _ _ (@G.laws W.t) g Hg). Qed.

    Lemma Hsnd u : In u vs -> NoDup (succs u).
    Proof. intro Hu. exact (@succs_nodup _ _ _ _ (@G.laws W.t) g u Hg Hu). Qed.

    Lemma Hcl u v : In u vs -> In v (succs u) -> In v vs.
    Proof. intros Hu Hv. exact (@succs_closed _ _ _ _ (@G.laws W.t) g u v Hg Hu Hv). Qed.

    Lemma Hwt u v w : wt u v = Some w -> In u vs /\ In v (succs u).
    Proof. intro E. exact (G.weight_edge g u v w Hg E). Qed.

    Local Notation feasible s t f := (N.feasible vs cap s t (flow_of f)).
    Local Notation fvalue s f := (N.value vs s (flow_of f)).

    (** What [run] gives, for [edmonds_karp] and [ford_fulkerson] alike. *)
    Definition run_ok (s t : S.elt) (f : flow) (r : outcome flow S.elt) : Prop :=
      match r with
      | Rejected => s = t \/ ~ In s vs \/ ~ In t vs \/ ~ feasible s t f
      | Stopped f' => feasible s t f' /\ fvalue s f <=w fvalue s f'
      | Maximum f' cut =>
          feasible s t f' /\ fvalue s f <=w fvalue s f' /\
          N.is_cut s t (AL.in_cut cut) /\ fvalue s f' = N.cut_cap vs cap (AL.in_cut cut) /\
          (forall h, N.feasible vs cap s t h -> N.value vs s h <=w fvalue s f') /\
          (forall S', N.is_cut s t S' -> N.cut_cap vs cap (AL.in_cut cut) <=w N.cut_cap vs cap S')
      end.

    Theorem edmonds_karp_spec s t f fuel : run_ok s t f (edmonds_karp g s t f fuel).
    Proof. exact (AL.max_flow_spec vs succs wt Hvs Hsnd Hcl Hwt Bfs.visits s t f fuel bfs_ok). Qed.

    Theorem ford_fulkerson_spec s t f fuel : run_ok s t f (ford_fulkerson g s t f fuel).
    Proof. exact (AL.max_flow_spec vs succs wt Hvs Hsnd Hcl Hwt Dfs.visits s t f fuel dfs_ok). Qed.

    (** With [V * (2E + 1)] rounds, for [V] vertices and [E] edges,
        Edmonds-Karp finds a maximum flow (or rejects its arguments): it
        never gives [Stopped]. *)
    Theorem edmonds_karp_total s t f fuel :
      length vs * (2 * length (flat_map succs vs) + 1) <= fuel ->
      match edmonds_karp g s t f fuel with Stopped _ => False | _ => True end.
    Proof. exact (EK.max_flow_total vs succs wt Hvs Hsnd Hcl Hwt Bfs.visits s t f fuel bfs_ok bfs_levels). Qed.

    (** Ford-Fulkerson ends when the capacities are integers, or multiples
        of some [one] (every weight above [zero] is at least [one]): it
        never gives [Stopped] when [fuel] times [one], added to the value
        of [f], is more than the capacity out of [s] (the cut of [s]
        alone), which no flow is worth more than. With integers, [fuel]
        one more than that capacity, less the value of [f], is enough
        ([ZFlow_ford_fulkerson_total], impl/ListImpl.v). With [Float]
        capacities there is no such [one], and it may not end. *)
    Theorem ford_fulkerson_total s t f fuel one :
      (forall x, W.leb x W.zero = false -> one <=w x) ->
      W.leb (W.add (fvalue s f) (AL.times fuel one)) (N.cut_cap vs cap (AL.in_cut [s])) = false ->
      match ford_fulkerson g s t f fuel with Stopped _ => False | _ => True end.
    Proof.
      intros Hone Hlt.
      apply (AL.max_flow_total_cut vs succs wt Hvs Hsnd Hcl Hwt Dfs.visits s t f fuel one dfs_ok); [| exact Hlt].
      intros x Hx. apply Hone. unfold AL.pos in Hx. destruct (W.leb x W.zero); [discriminate | reflexivity].
    Qed.

    Theorem dinitz_spec s t f fuel : run_ok s t f (dinitz g s t f fuel).
    Proof. exact (DZ.dinitz_spec vs succs wt Hvs Hsnd Hcl Hwt Bfs.visits s t f fuel bfs_ok bfs_levels bfs_closer). Qed.

    (** With [V] phases, for [V] vertices, Dinitz's algorithm finds a
        maximum flow (or rejects its arguments): it never gives
        [Stopped]. *)
    Theorem dinitz_total s t f fuel : length vs <= fuel ->
      match dinitz g s t f fuel with Stopped _ => False | _ => True end.
    Proof. exact (DZ.dinitz_total vs succs wt Hvs Hsnd Hcl Hwt Bfs.visits s t f fuel bfs_ok bfs_levels bfs_closer). Qed.

    (** [is_flow] decides whether [f] is a flow. *)
    Theorem is_flow_spec s t f : is_flow g s t f = true <-> feasible s t f.
    Proof. exact (AL.feasibleb_spec vs succs wt Hvs Hsnd Hcl Hwt s t f). Qed.

    (** [value] is the value of a flow. *)
    Theorem value_spec s t f : feasible s t f -> In s vs -> value g f s = fvalue s f.
    Proof.
      intros Hf Hs. apply (AL.value_spec vs succs wt Hvs Hsnd Hcl Hwt f s); [| exact Hs].
      eapply AL.within_feasible. exact Hf.
    Qed.

    (** [no_flow] is a flow, worth [zero]. *)
    Theorem no_flow_feasible s t : feasible s t no_flow.
    Proof.
      assert (E : forall u v, flow_of no_flow u v = W.zero).
      { intros u v. unfold flow_of, no_flow, A.fget. rewrite M.find_empty. reflexivity. }
      constructor.
      - intros u v. rewrite E. apply N.GF.leb_refl.
      - intros u v. rewrite E. apply (AL.cap_nonneg wt).
      - intros v _ _ _. unfold N.outflow, N.inflow. rewrite !N.sum_zero; [reflexivity | |]; intros x _; apply E.
    Qed.
  End Laws.
End FlowLaws.
