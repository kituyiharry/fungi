(** * QuickChick properties: fungi's Adjgraph (OCaml) against the Fungi spec (Rocq)

    The OCaml implementation enters Rocq as [Parameter]s.
    ../quickchick/Runner.v binds them to real OCaml functions (see
    ../quickchick/fungi_shim.ml) with [Extract Constant], so the extracted
    test exercises the actual library, not a Rocq model of it.

    Workflow for a new property:
    1. Expose the OCaml function in ../quickchick/fungi_shim.ml using
       first-order types (int, lists, pairs).
    2. Declare it here as a [Parameter] and write the property against the
       spec.
    3. Bind it with [Extract Constant] in ../quickchick/Runner.v and add a
       test entry to its [tests] list. *)

From Stdlib Require Import List Arith Bool Lia.
Import ListNotations.
From QuickChick Require Import QuickChick.
From Fungi.spec Require Import Graph GraphCons GraphWeight.

(** ** A small concrete graph model

    Vertices [0 .. size-1]. Arcs leaving the vertex range are ignored. *)

Record Model := { size : nat; arcs : list (nat * nat) }.

Definition msuccs (m : Model) (u : nat) : list nat :=
  if u <? size m then
    nodup Nat.eq_dec
      (map snd (filter (fun e => (fst e =? u) && (snd e <? size m)) (arcs m)))
  else [].

#[export] Instance model_ops : GraphOps nat Model := {
  vertices m := seq 0 (size m);
  succs      := msuccs
}.

(** [msuccs] normalises (dedups, drops out-of-range targets), so every
    [Model] is a well-formed graph. *)
#[export] Instance model_wf : GraphWf Model := fun _ => True.

#[export] Instance model_laws : GraphLaws nat Model.
Proof.
  constructor.
  - intros m _. apply seq_NoDup.
  - intros m u _ _. simpl. unfold msuccs.
    destruct (u <? size m); [apply NoDup_nodup | constructor].
  - intros m u v _ _ Hv. simpl in Hv. unfold msuccs in Hv.
    destruct (u <? size m) eqn:Hu; [| contradiction].
    apply nodup_In, in_map_iff in Hv. destruct Hv as [[a b] [<- Hin]].
    apply filter_In in Hin. destruct Hin as [_ Hf].
    apply andb_prop in Hf. destruct Hf as [_ Hlt]. apply Nat.ltb_lt in Hlt.
    unfold vertex. simpl. apply in_seq. simpl in *. split; [apply Nat.le_0_l | exact Hlt].
Qed.

#[export] Instance show_model : Show Model := {
  show m := ("{size=" ++ show (size m) ++ "; arcs=" ++ show (arcs m) ++ "}")%string
}.

(** Graphs of 1..8 vertices with up to 20 arcs. Endpoints range over
    [0 .. n+1], so some arcs name a missing vertex: [edge_gc_edge] says
    adding them changes nothing. *)
Definition gen_model : G Model :=
  bindGen (choose (1, 8)) (fun n =>
  bindGen (choose (0, 20)) (fun k =>
  bindGen (vectorOf k (bindGen (choose (0, n + 1)) (fun u =>
                       bindGen (choose (0, n + 1)) (fun v =>
                       returnGen (u, v))))) (fun es =>
  returnGen {| size := n; arcs := es |}))).

(** ** The implementation under test *)

(** [fungi_edges n arcs]: build an [Adjgraph] graph with vertices [0 .. n-1], add
    [arcs] with [add_edge], and list its [edges]. *)
Parameter fungi_edges : nat -> list (nat * nat) -> list (nat * nat).

(** ** Properties *)

Definition pair_eqb (x y : nat * nat) : bool :=
  (fst x =? fst y) && (snd x =? snd y).

(** Same elements, ignoring order. Both sides are duplicate-free, so this
    also checks multiplicity. *)
Definition same_set (xs ys : list (nat * nat)) : bool :=
  (List.length xs =? List.length ys)
  && forallb (fun x => existsb (pair_eqb x) ys) xs
  && forallb (fun y => existsb (pair_eqb y) xs) ys.

(** Adjgraph's [edges] lists exactly the spec's [edges]. *)
Definition prop_edges_agree (m : Model) : bool :=
  same_set (edges m) (fungi_edges (size m) (arcs m)).

Definition check_edges_agree : Checker :=
  forAllShrink gen_model (fun _ => []) prop_edges_agree.

(** ** A weighted model

    Each arc carries a weight. The last arc between two vertices sets the
    weight of their edge, as Adjgraph's [add_weight] replaces earlier ones. *)

Record WModel := { wsize : nat; warcs : list (nat * nat * nat) }.

Definition unweight (m : WModel) : Model :=
  {| size := wsize m; arcs := map (fun '(u, v, _) => (u, v)) (warcs m) |}.

#[export] Instance wmodel_ops : GraphOps nat WModel := {
  vertices m := vertices (unweight m);
  succs m    := succs (unweight m)
}.

#[export] Instance wmodel_wf : GraphWf WModel := fun _ => True.

#[export] Instance wmodel_laws : GraphLaws nat WModel.
Proof.
  constructor; intro m.
  - exact (vertices_nodup (unweight m)).
  - exact (succs_nodup (unweight m)).
  - exact (succs_closed (unweight m)).
Qed.

Definition wweight (m : WModel) (u v : nat) : option nat :=
  if (u <? wsize m) && (v <? wsize m) then
    option_map (fun '(_, _, w) => w)
      (find (fun '(x, y, _) => (x =? u) && (y =? v)) (rev (warcs m)))
  else None.

#[export] Instance wmodel_weighted : Weighted nat nat WModel := wweight.

#[export] Instance wmodel_wlaws : WeightedLaws nat nat WModel.
Proof.
  constructor. intros m u v w _ Hw.
  unfold weight, wmodel_weighted, wweight in Hw.
  destruct (u <? wsize m) eqn:Hu, (v <? wsize m) eqn:Hv; cbn in Hw; try discriminate.
  destruct (find _ _) as [[[x y] w']|] eqn:Hf; cbn in Hw; [| discriminate].
  apply find_some in Hf. destruct Hf as [Hin Hxy].
  apply andb_prop in Hxy. destruct Hxy as [Hx Hy].
  apply Nat.eqb_eq in Hx, Hy. subst x y.
  apply in_rev in Hin. apply Nat.ltb_lt in Hu.
  unfold edge, vertex. split.
  - change (In u (seq 0 (wsize m))). apply in_seq. lia.
  - change (In v (msuccs (unweight m) u)). unfold msuccs. cbn [size unweight].
    apply Nat.ltb_lt in Hu. rewrite Hu.
    apply nodup_In, in_map_iff. exists (u, v). split; [reflexivity |].
    apply filter_In. split.
    + apply in_map_iff. exists (u, v, w'). split; [reflexivity | exact Hin].
    + cbn. rewrite Nat.eqb_refl. exact Hv.
Qed.

#[export] Instance show_wmodel : Show WModel := {
  show m := ("{size=" ++ show (wsize m) ++ "; arcs=" ++ show (warcs m) ++ "}")%string
}.

(** Like [gen_model], with weights 0..9. *)
Definition gen_wmodel : G WModel :=
  bindGen (choose (1, 8)) (fun n =>
  bindGen (choose (0, 20)) (fun k =>
  bindGen (vectorOf k (bindGen (choose (0, n + 1)) (fun u =>
                       bindGen (choose (0, n + 1)) (fun v =>
                       bindGen (choose (0, 9)) (fun w =>
                       returnGen (u, v, w)))))) (fun es =>
  returnGen {| wsize := n; warcs := es |}))).

(** [fungi_wedges n arcs]: build an [Adjgraph] graph with vertices [0 .. n-1], add
    [arcs] with [add_weight], and list its [wedges]. *)
Parameter fungi_wedges : nat -> list (nat * nat * nat) -> list (nat * nat * nat).

Definition triple_eqb (x y : nat * nat * nat) : bool :=
  let '(a, b, c) := x in let '(a', b', c') := y in
  (a =? a') && (b =? b') && (c =? c').

(** [same_set] for weighted edges. *)
Definition same_wset (xs ys : list (nat * nat * nat)) : bool :=
  (List.length xs =? List.length ys)
  && forallb (fun x => existsb (triple_eqb x) ys) xs
  && forallb (fun y => existsb (triple_eqb y) xs) ys.

(** Adjgraph's [wedges] lists exactly the spec's [wedges]: the same edges,
    each with the weight of its last arc. *)
Definition prop_wedges_agree (m : WModel) : bool :=
  same_wset (wedges m) (fungi_wedges (wsize m) (warcs m)).

Definition check_wedges_agree : Checker :=
  forAllShrink gen_wmodel (fun _ => []) prop_wedges_agree.

(** ** Removing vertices *)

(** [fungi_remove n arcs rs]: build an [Adjgraph] graph as [fungi_edges]
    does, remove the vertices [rs] in turn with [remove_vertex], and return
    whether the result passes [invb] (the model's invariant, decided), its
    vertices and its edges. *)
Parameter fungi_remove :
  nat -> list (nat * nat) -> list nat -> bool * list nat * list (nat * nat).

Definition removed (rs : list nat) (x : nat) : bool := existsb (Nat.eqb x) rs.

(** [same_set] for vertices. *)
Definition same_vset (xs ys : list nat) : bool :=
  (List.length xs =? List.length ys)
  && forallb (fun x => existsb (Nat.eqb x) ys) xs
  && forallb (fun y => existsb (Nat.eqb y) xs) ys.

(** Removal keeps the graph well-formed, and leaves exactly the other
    vertices and the edges between them ([vertex_gr_vertex],
    [edge_gr_vertex]). Some of [rs] are not vertices, or repeat. *)
Definition prop_remove_agree (p : Model * list nat) : bool :=
  let '(m, rs) := p in
  let '(ok, vs, es) := fungi_remove (size m) (arcs m) rs in
  ok
  && same_vset (filter (fun x => negb (removed rs x)) (vertices m)) vs
  && same_set (filter (fun '(u, v) => negb (removed rs u || removed rs v)) (edges m)) es.

Definition gen_removal : G (Model * list nat) :=
  bindGen gen_model (fun m =>
  bindGen (choose (0, 4)) (fun k =>
  bindGen (vectorOf k (choose (0, size m))) (fun rs =>
  returnGen (m, rs)))).

Definition check_remove_agree : Checker :=
  forAllShrink gen_removal (fun _ => []) prop_remove_agree.
