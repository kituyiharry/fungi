(** * A maximum matching, kept up to date as the graph changes

    An undirected graph, a side of it (the vertices to match, which may
    include some that are not vertices yet), and a maximum flow of its unit
    network (algo/flow/HallFlow.v), from which a maximum matching is read
    ([matching]). When the graph or the side changes, Dinitz's algorithm
    starts again from the flow it had ([update]), as for a flow
    (OnlineFlow.v): a new vertex, edge or vertex of the side leaves it a
    flow, and a matching grows by one pair at most for each, so the
    algorithm only has to look for the one augmenting path that the change
    may have opened. A change that takes something away (a vertex, an edge,
    a vertex of the side) may leave a flow too much for the new network: the
    algorithm rejects it, and starts from nothing instead.

    - [OnlineMatching] is the code, extracted to OCaml. It is a functor over
      a set of the vertices, an undirected graph ([UndirectedSig],
      model/UGraph.v) and the offline algorithm itself, as [MatchingFlowOf]:
      its flows, the flow [no_flow], [max_flow_from], Dinitz's algorithm on
      the unit network, and [matched], the matching of a flow. OCaml gives
      it [Maxflow.FlowMatching], the module that [Matching.Bipartite]
      (algorithms/matching/matching.ml) uses for [maximum].
    - [OnlineMatchingLaws] proves it, with [FlowMatching.FlowMatchingLaws]
      as the offline algorithm, for every graph: [matching n] is a matching
      of its graph, with its pairs from the vertices of the side that are
      vertices ([lefts]), and no such matching has more pairs ([solve_spec],
      [matching_spec]). So:
      - [online_offline]: it has as many pairs as the offline maximum
        matching ([FlowMatching.max_matching]) of the same graph and side;
      - [online_hall]: it saturates the side exactly when Hall's condition
        holds (algo/matching/Bipartite.v). *)

From Stdlib Require Import List Bool ZArith Lia.
Import ListNotations.
From Fungi.spec Require Import Graph.
From Fungi.model Require Import Sigs View UGraph.
From Fungi.algo.matching Require Import Bipartite.
From Fungi.algo.flow Require Import Augmenting Layers Dinitz FlowMatching.
From Fungi.algo.flow Require HallFlow.
Import HallFlow (node, Src, Snk, Lft, Rgt).

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The offline algorithm *)

(** What the online code takes of the offline one: the flows of the unit
    network, the empty one, Dinitz's algorithm on it from a flow, and the
    matching of a flow. [FlowMatching.FlowMatching W S M] is one. *)
Module Type MatchingFlowOf (S : SetSig).
  Parameter flow : Type.
  Parameter no_flow : flow.
  Parameter max_flow_from : list S.elt -> (S.elt -> list S.elt) -> list S.elt -> flow -> outcome flow (node S.elt).
  Parameter matched : (S.elt -> list S.elt) -> list S.elt -> flow -> list (S.elt * S.elt).
End MatchingFlowOf.

(** ** The code *)

Module OnlineMatching (S : SetSig) (U : UndirectedSig with Definition elt := S.elt) (FM : MatchingFlowOf S).

  (** A graph, the side to match, as a set, and the flow of its unit
      network that the matching is read from. *)
  Record t (W : Type) : Type := Bip { graph : U.graph W; side : S.t; current : FM.flow }.
  Arguments Bip {W}.
  Arguments graph {W}.
  Arguments side {W}.
  Arguments current {W}.

  (** The vertices of the side that are vertices of [g], each once. *)
  Definition lefts {W : Type} (g : U.graph W) (sd : S.t) : list S.elt :=
    filter (fun l => U.has_vertex g l) (S.elements sd).

  (** A maximum flow of the unit network of [g] and [sd], from [f]; from
      nothing if [f] is not a flow of it. *)
  Definition solve {W : Type} (g : U.graph W) (sd : S.t) (f : FM.flow) : FM.flow :=
    let vs := U.vertices_of g in
    let ls := lefts g sd in
    match FM.max_flow_from vs (U.neighbours_of g) ls f with
    | Maximum f' _ => f'
    | _ => match FM.max_flow_from vs (U.neighbours_of g) ls FM.no_flow with
           | Maximum f' _ => f'
           | _ => FM.no_flow
           end
    end.

  Definition set_of (l : list S.elt) : S.t := fold_left (fun s x => S.add x s) l S.empty.

  (** [create g ls]: the graph [g], to match the vertices of [ls]. *)
  Definition create {W : Type} (g : U.graph W) (ls : list S.elt) : t W :=
    let sd := set_of ls in Bip g sd (solve g sd FM.no_flow).

  (** [update g sd n]: [n], with the graph [g] and the side [sd] instead,
      and a maximum matching found from the one [n] had. *)
  Definition update {W : Type} (g : U.graph W) (sd : S.t) (n : t W) : t W :=
    Bip g sd (solve g sd (current n)).

  (** [add_vertex v n]: [n] with the vertex [v]. *)
  Definition add_vertex {W : Type} (v : S.elt) (n : t W) : t W := update (U.add_vertex v (graph n)) (side n) n.

  (** [add_edge u v n]: [n] with the edge [u - v]. *)
  Definition add_edge {W : Type} (u v : S.elt) (n : t W) : t W := update (U.add_edge u v (graph n)) (side n) n.

  (** [add_left l n]: [n], with [l] on the side to match. *)
  Definition add_left {W : Type} (l : S.elt) (n : t W) : t W := update (graph n) (S.add l (side n)) n.

  (** [remove_vertex v n]: [n] without [v] and its edges. *)
  Definition remove_vertex {W : Type} (v : S.elt) (n : t W) : t W :=
    update (U.remove_vertex v (graph n)) (side n) n.

  (** [remove_edge u v n]: [n] without the edge [u - v]. *)
  Definition remove_edge {W : Type} (u v : S.elt) (n : t W) : t W :=
    update (U.remove_edge u v (graph n)) (side n) n.

  (** [remove_left l n]: [n], with [l] no longer on the side to match. *)
  Definition remove_left {W : Type} (l : S.elt) (n : t W) : t W := update (graph n) (S.remove l (side n)) n.

  (** The matching: the pairs [(l, r)], [l] on the side, [r] a neighbour of
      it, no vertex twice on the left nor twice on the right, and as many as
      can be. *)
  Definition matching {W : Type} (n : t W) : list (S.elt * S.elt) :=
    FM.matched (U.neighbours_of (graph n)) (lefts (graph n) (side n)) (current n).
End OnlineMatching.

(** ** What is proved *)

Module OnlineMatchingLaws (S : SetSig) (M : MapSig with Definition key := S.elt)
    (U : UndirectedSig with Definition elt := S.elt).
  Module FML := FlowMatchingLaws S M.
  Include OnlineMatching S U FML.
  Module UV := UndirectedView U.

  (* the spec's view of a graph of [U], as [UV] has it *)
  #[local] Instance uops {W : Type} : GraphOps U.elt (U.graph W) :=
    @Build_GraphOps U.elt (U.graph W) (@U.vertices_of W) (@U.neighbours_of W).
  #[local] Instance uwf {W : Type} : GraphWf (U.graph W) := fun _ => True.
  #[local] Instance ulaws {W : Type} : @GraphLaws U.elt (U.graph W) uops uwf := @UV.laws W.
  #[local] Instance elt_dec : DecEq S.elt := FML.HF.elt_dec.

  Section Laws.
    Context {W : Type}.
    Variable g : U.graph W.

    (** What is asked of a matching: of [g], with its pairs from [ls], and
        with as many as any such. *)
    Definition maximum (ls : list S.elt) (ms : list (S.elt * S.elt)) : Prop :=
      Bipartite.matching g ms /\ (forall l r, In (l, r) ms -> In l ls) /\
      forall ms', Bipartite.matching g ms' -> (forall l r, In (l, r) ms' -> In l ls) -> length ms' <= length ms.

    Variable ls : list S.elt.
    Hypotheses (Hls : NoDup ls) (Hlsv : incl ls (vertices g)).

    #[local] Notation vs := (vertices g).
    #[local] Notation nodes := (FML.unit_nodes vs).
    #[local] Notation usuccs := (FML.unit_succs (succs g) ls).
    #[local] Notation wt := (FML.unit_weight (FML.set_of vs) (FML.set_of ls) (FML.adjacency vs (succs g))).

    (** Dinitz's algorithm on the unit network, from any flow, gives a
        maximum flow, whose matching is a maximum one; or rejects the flow. *)
    Lemma from_spec f :
      match FML.max_flow_from vs (succs g) ls f with
      | Maximum F _ => maximum ls (FML.matched (succs g) ls F)
      | Stopped _ => False
      | Rejected => ~ FML.AL.N.feasible nodes (FML.AL.cap wt) Src Snk (FML.AL.fget f)
      end.
    Proof.
      assert (Hwf : wf g) by exact I.
      pose proof (FML.Hnet g ls Hwf Hls Hlsv) as Hnet.
      pose proof (FML.DZ.dinitz_spec nodes usuccs wt Hnet FML.Bfs.visits Src Snk f (length nodes)
                    FML.VB.visits_ok_layers FML.VB.levels_ok_layers FML.VB.closer_ok_layers) as Hspec.
      pose proof (FML.DZ.dinitz_total nodes usuccs wt Hnet FML.Bfs.visits Src Snk f (length nodes)
                    FML.VB.visits_ok_layers FML.VB.levels_ok_layers FML.VB.closer_ok_layers (le_n _)) as Htot.
      change (match FML.AL.dinitz FML.Bfs.visits nodes usuccs wt Src Snk f (length nodes) with
              | Stopped _ => False | _ => True end) in Htot.
      unfold FML.max_flow_from. cbv zeta.
      change (FML.A.dinitz FML.Bfs.visits) with (FML.AL.dinitz FML.Bfs.visits).
      destruct (FML.AL.dinitz _ _ _ _ _ _ _ _) as [F cut | F |].
      - destruct Hspec as (HF & _ & _ & _ & Hmax & _).
        assert (Hfeas : HallFlow.N.feasible (HallFlow.nodes g) (HallFlow.ucap g ls) Src Snk (FML.AL.fget F))
          by (apply (FML.feasible_iff g ls), HF).
        assert (Hm : forall F', HallFlow.N.feasible (HallFlow.nodes g) (HallFlow.ucap g ls) Src Snk F' ->
                       (HallFlow.N.value (HallFlow.nodes g) Src F' <= HallFlow.N.value (HallFlow.nodes g) Src (FML.AL.fget F))%Z).
        { intros F' HF'. apply Z.leb_le. apply Hmax. apply (FML.feasible_iff g ls), HF'. }
        assert (E : FML.matched (succs g) ls F = HallFlow.fms g ls (FML.AL.fget F)).
        { unfold FML.matched, HallFlow.fms. apply flat_map_ext. intro l. f_equal. apply filter_ext. intro r.
          unfold FML.A.eqw. change ZUnit.leb with Z.leb. change ZUnit.one with 1%Z.
          change (FML.A.fget F (Lft l) (Rgt r)) with (FML.AL.fget F (Lft l) (Rgt r)).
          generalize (FML.AL.fget F (Lft l) (Rgt r)). intro x.
          destruct (Z.leb_spec x 1), (Z.leb_spec 1 x), (Z.eqb_spec x 1); first [reflexivity | lia]. }
        rewrite E. destruct (HallFlow.max_flow_matching g ls Hwf Hls Hlsv _ Hfeas Hm) as (H1 & H2 & H3).
        split; [exact H1 |]. split; [exact H2 |]. intros ms' Hm' Hl.
        specialize (H3 ms' Hm'). unfold HallFlow.ms' in H3. rewrite FML.filter_all in H3; [exact H3 |].
        intros [l r] Hin. apply HallFlow.mem_spec. exact (Hl l r Hin).
      - contradiction.
      - destruct Hspec as [E | [E | [E | E]]].
        + discriminate.
        + exfalso. apply E. left. reflexivity.
        + exfalso. apply E. right. left. reflexivity.
        + exact E.
    Qed.
  End Laws.

  (** **** Every state *)

  Lemma lefts_nodup {W : Type} (g : U.graph W) sd : NoDup (lefts g sd).
  Proof. apply NoDup_filter, S.elements_nodup. Qed.

  Lemma lefts_vertices {W : Type} (g : U.graph W) sd : incl (lefts g sd) (vertices g).
  Proof.
    intros l Hl. unfold lefts in Hl. apply filter_In in Hl as [_ Hl].
    cbn. apply U.vertices_of_spec, Hl.
  Qed.

  Lemma lefts_spec {W : Type} (g : U.graph W) sd l : In l (lefts g sd) <-> S.mem l sd = true /\ vertex g l.
  Proof.
    unfold lefts, vertex. cbn. rewrite filter_In, S.elements_spec, U.vertices_of_spec. reflexivity.
  Qed.

  (** What [solve] gives is a maximum flow, whatever it starts from: its
      matching is a maximum one. *)
  Theorem solve_spec {W : Type} (g : U.graph W) sd f :
    maximum g (lefts g sd) (FML.matched (succs g) (lefts g sd) (solve g sd f)).
  Proof.
    pose proof (lefts_nodup g sd) as Hls. pose proof (lefts_vertices g sd) as Hlsv.
    unfold solve. cbv zeta. change (U.vertices_of g) with (vertices g). change (U.neighbours_of g) with (succs g).
    pose proof (from_spec g _ Hls Hlsv f) as H1. pose proof (from_spec g _ Hls Hlsv FML.no_flow) as H0.
    destruct (FML.max_flow_from _ _ _ f) as [F cut | F |]; [exact H1 | contradiction |].
    destruct (FML.max_flow_from _ _ _ FML.no_flow) as [F' cut' | F' |]; [exact H0 | contradiction |].
    exfalso. apply H0. exact (FML.no_flow_feasible g _).
  Qed.

  (** The invariant: the flow is what [solve] gave, from some flow. Every
      state that the operations give keeps it, as each ends with [solve]. *)
  Definition ok {W : Type} (n : t W) : Prop := exists f, current n = solve (graph n) (side n) f.

  (** So its matching is a maximum one. *)
  Theorem matching_spec {W : Type} (n : t W) : ok n -> maximum (graph n) (lefts (graph n) (side n)) (matching n).
  Proof. intros (f & E). unfold matching. rewrite E. apply solve_spec. Qed.

  Lemma ok_create {W : Type} (g : U.graph W) ls : ok (create g ls).
  Proof. exists FML.no_flow. reflexivity. Qed.

  Lemma ok_update {W : Type} (g : U.graph W) sd n : ok (update g sd n).
  Proof. exists (current n). reflexivity. Qed.

  (** **** Online and offline *)

  (** The online matching has as many pairs as the offline maximum
      matching of the same graph and side. *)
  Theorem online_offline {W : Type} (n : t W) : ok n ->
    length (matching n) =
    length (FML.max_matching (vertices (graph n)) (succs (graph n)) (lefts (graph n) (side n))).
  Proof.
    intro Hn. pose proof (lefts_nodup (graph n) (side n)) as Hls. pose proof (lefts_vertices (graph n) (side n)) as Hlsv.
    destruct (matching_spec n Hn) as (Hm & Hl & Hmax).
    destruct (FML.max_matching_spec (graph n) _ I Hls Hlsv) as (Hm' & Hl' & Hmax').
    apply Nat.le_antisymm; [apply Hmax'; assumption | apply Hmax; assumption].
  Qed.

  (** It saturates the side exactly when Hall's condition holds. *)
  Theorem online_hall {W : Type} (n : t W) : ok n ->
    hall_condition (graph n) (lefts (graph n) (side n)) <-> length (matching n) = length (lefts (graph n) (side n)).
  Proof.
    intro Hn. pose proof (lefts_nodup (graph n) (side n)) as Hls. pose proof (lefts_vertices (graph n) (side n)) as Hlsv.
    rewrite (online_offline n Hn). exact (FML.max_matching_hall (graph n) _ I Hls Hlsv).
  Qed.
End OnlineMatchingLaws.
