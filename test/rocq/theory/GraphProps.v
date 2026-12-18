(** * QuickChick properties: fungi's Adjgraph (OCaml) against the Fungi spec (Rocq)

    The OCaml implementation enters Rocq as [Parameter]s.
    ../quickchick/Runner.v binds them to real OCaml functions (see
    ../quickchick/fungi_shim.ml) with [Extract Constant], so the extracted
    test exercises the actual library, not a Rocq model of it.

    The reference is [ArcGraph] (src/theory/model/ArcGraph.v), the arc-list
    model with every law of the spec proved. Each property builds a graph
    with the same operations on both sides and compares what they read.

    Workflow for a new property:
    1. Expose the OCaml function in ../quickchick/fungi_shim.ml using
       first-order types (int, lists, pairs).
    2. Declare it here as a [Parameter] and write the property against the
       reference.
    3. Bind it with [Extract Constant] in ../quickchick/Runner.v and add a
       test entry to its [tests] list. *)

From Stdlib Require Import List Arith Bool.
Import ListNotations.
From QuickChick Require Import QuickChick.
From Fungi.spec Require Import Graph GraphCons GraphWeight GraphUndirected.
From Fungi.model Require Import ArcGraph.
From Fungi.algo.acyclic Require Import Cycle.
From Fungi.algo.traverse Require Import Traversal.
From Fungi.impl Require ListImpl.

#[export] Instance nat_deceq : DecEq nat := Nat.eq_dec.

(** ** The reference *)

(** Vertices and weights are [nat]s. *)
Definition Ref : Type := ArcGraph.arcgraph nat nat.

(** Vertices [0 .. n-1], added in order. *)
Definition ref_vertices (n : nat) : Ref :=
  fold_left (fun g v => gc_vertex v g) (seq 0 n) (gc_empty : Ref).

(** [ref_vertices n], then each arc with [gc_edge] *)
Definition ref_build (n : nat) (es : list (nat * nat)) : Ref :=
  fold_left (fun g '(u, v) => gc_edge u v g) es (ref_vertices n).

(** [ref_vertices n], then each weighted arc with [gc_weight] *)
Definition ref_wbuild (n : nat) (es : list (nat * nat * nat)) : Ref :=
  fold_left (fun g '(u, v, w) => gc_weight w u v g) es (ref_vertices n).

(** Remove each of [rs] in turn. *)
Definition ref_remove (rs : list nat) (g : Ref) : Ref :=
  fold_left (fun g v => gr_vertex v g) rs g.

(** ** Comparing results, ignoring order *)

Definition pair_eqb (x y : nat * nat) : bool :=
  (fst x =? fst y) && (snd x =? snd y).

Definition triple_eqb (x y : nat * nat * nat) : bool :=
  let '(a, b, c) := x in let '(a', b', c') := y in
  (a =? a') && (b =? b') && (c =? c').

(** Same elements, ignoring order. Both sides are duplicate-free, so these
    also check multiplicity. *)
Definition same_vset (xs ys : list nat) : bool :=
  (List.length xs =? List.length ys)
  && forallb (fun x => existsb (Nat.eqb x) ys) xs
  && forallb (fun y => existsb (Nat.eqb y) xs) ys.

Definition same_set (xs ys : list (nat * nat)) : bool :=
  (List.length xs =? List.length ys)
  && forallb (fun x => existsb (pair_eqb x) ys) xs
  && forallb (fun y => existsb (pair_eqb y) xs) ys.

Definition same_wset (xs ys : list (nat * nat * nat)) : bool :=
  (List.length xs =? List.length ys)
  && forallb (fun x => existsb (triple_eqb x) ys) xs
  && forallb (fun y => existsb (triple_eqb y) xs) ys.

(** ** Generators

    Graphs of 1..8 vertices with up to 20 arcs. Endpoints range over
    [0 .. n+1], so some arcs name a missing vertex: [edge_gc_edge] says
    adding them changes nothing. *)

Definition gen_arcs : G (nat * list (nat * nat)) :=
  bindGen (choose (1, 8)) (fun n =>
  bindGen (choose (0, 20)) (fun k =>
  bindGen (vectorOf k (bindGen (choose (0, n + 1)) (fun u =>
                       bindGen (choose (0, n + 1)) (fun v =>
                       returnGen (u, v))))) (fun es =>
  returnGen (n, es)))).

(** Like [gen_arcs], with weights 0..9. Arcs may repeat a pair, so later
    weights replace earlier ones. *)
Definition gen_warcs : G (nat * list (nat * nat * nat)) :=
  bindGen (choose (1, 8)) (fun n =>
  bindGen (choose (0, 20)) (fun k =>
  bindGen (vectorOf k (bindGen (choose (0, n + 1)) (fun u =>
                       bindGen (choose (0, n + 1)) (fun v =>
                       bindGen (choose (0, 9)) (fun w =>
                       returnGen (u, v, w)))))) (fun es =>
  returnGen (n, es)))).

(** Like [gen_arcs], with up to 4 vertices to remove; some are missing, or
    repeat. *)
Definition gen_removal : G (nat * list (nat * nat) * list nat) :=
  bindGen gen_arcs (fun '(n, es) =>
  bindGen (choose (0, 4)) (fun k =>
  bindGen (vectorOf k (choose (0, n))) (fun rs =>
  returnGen (n, es, rs)))).

(** ** Edges *)

(** [fungi_edges n arcs]: build an [Adjgraph] graph with vertices [0 .. n-1], add
    [arcs] with [add_edge], and list its [edges]. *)
Parameter fungi_edges : nat -> list (nat * nat) -> list (nat * nat).

Definition prop_edges_agree (p : nat * list (nat * nat)) : bool :=
  let '(n, es) := p in
  same_set (edges (ref_build n es)) (fungi_edges n es).

Definition check_edges_agree : Checker :=
  forAllShrink gen_arcs (fun _ => []) prop_edges_agree.

(** ** Weighted edges *)

(** [fungi_wedges n arcs]: build an [Adjgraph] graph with vertices [0 .. n-1], add
    [arcs] with [add_weight], and list its [wedges]. *)
Parameter fungi_wedges : nat -> list (nat * nat * nat) -> list (nat * nat * nat).

Definition prop_wedges_agree (p : nat * list (nat * nat * nat)) : bool :=
  let '(n, es) := p in
  same_wset (wedges (ref_wbuild n es)) (fungi_wedges n es).

Definition check_wedges_agree : Checker :=
  forAllShrink gen_warcs (fun _ => []) prop_wedges_agree.

(** ** Removing vertices *)

(** [fungi_remove n arcs rs]: build an [Adjgraph] graph as [fungi_edges]
    does, remove the vertices [rs] in turn with [remove_vertex], and return
    whether the result passes [invb] (the model's invariant, decided), its
    vertices and its edges. *)
Parameter fungi_remove :
  nat -> list (nat * nat) -> list nat -> bool * list nat * list (nat * nat).

Definition prop_remove_agree (p : nat * list (nat * nat) * list nat) : bool :=
  let '(n, es, rs) := p in
  let g := ref_remove rs (ref_build n es) in
  let '(ok, vs, es') := fungi_remove n es rs in
  ok && same_vset (vertices g) vs && same_set (edges g) es'.

Definition check_remove_agree : Checker :=
  forAllShrink gen_removal (fun _ => []) prop_remove_agree.

(** ** Removing edges *)

(** Remove each of [rs] in turn. *)
Definition ref_remove_edges (rs : list (nat * nat)) (g : Ref) : Ref :=
  fold_left (fun g '(u, v) => gr_edge u v g) rs g.

(** Like [gen_warcs], with up to 8 arcs to remove: half of them picked from
    the graph's own, so that they are there to remove, and half at random. *)
Definition gen_edge_removal : G (nat * list (nat * nat * nat) * list (nat * nat)) :=
  bindGen gen_warcs (fun '(n, es) =>
  bindGen (choose (0, 4)) (fun k =>
  bindGen (vectorOf k (bindGen (choose (0, List.length es)) (fun i =>
                       returnGen (fst (nth i es (0, 0, 0)))))) (fun own =>
  bindGen (vectorOf k (bindGen (choose (0, n)) (fun u =>
                       bindGen (choose (0, n)) (fun v =>
                       returnGen (u, v))))) (fun others =>
  returnGen (n, es, own ++ others))))).

(** [fungi_remove_edges n arcs rs]: build an [Adjgraph] graph as
    [fungi_wedges] does, remove the edges [rs] in turn with [remove_edge], and
    return whether the result passes [invb], its vertices, its edges and its
    weighted edges. *)
Parameter fungi_remove_edges :
  nat -> list (nat * nat * nat) -> list (nat * nat) ->
  bool * list nat * list (nat * nat) * list (nat * nat * nat).

Definition prop_remove_edges_agree
    (p : nat * list (nat * nat * nat) * list (nat * nat)) : bool :=
  let '(n, es, rs) := p in
  let g := ref_remove_edges rs (ref_wbuild n es) in
  let '(ok, vs, es', ws) := fungi_remove_edges n es rs in
  ok && same_vset (vertices g) vs && same_set (edges g) es' && same_wset (wedges g) ws.

Definition check_remove_edges_agree : Checker :=
  forAllShrink gen_edge_removal (fun _ => []) prop_remove_edges_agree.

(** ** Finding a cycle *)

(** [ref_vertices n], then each undirected edge, as two arcs *)
Definition ref_ubuild (n : nat) (es : list (nat * nat)) : Ref :=
  fold_left (fun g '(u, v) => gc_uedge u v g) es (ref_vertices n).

(** Like [gen_arcs], with at most [n + 1] arcs, so that many of the graphs have
    no cycle. *)
Definition gen_few_arcs : G (nat * list (nat * nat)) :=
  bindGen (choose (1, 8)) (fun n =>
  bindGen (choose (0, n + 1)) (fun k =>
  bindGen (vectorOf k (bindGen (choose (0, n)) (fun u =>
                       bindGen (choose (0, n)) (fun v =>
                       returnGen (u, v))))) (fun es =>
  returnGen (n, es)))).

(** [fungi_find_cycle directed n arcs]: build a graph as [fungi_edges] does,
    directed or not, and look for a cycle with [Acyclic]. *)
Parameter fungi_find_cycle : bool -> nat -> list (nat * nat) -> option (list nat).

(** What is found is a cycle of the reference graph, by the definition
    ([cycleb_spec]). If nothing is found, the reference has none
    ([is_acyclic_spec]). *)
Definition prop_cycle_right (directed : bool) (p : nat * list (nat * nat)) : bool :=
  let '(n, es) := p in
  let k := if directed then OneWay else TwoWay in
  let g := if directed then ref_build n es else ref_ubuild n es in
  match fungi_find_cycle directed n es with
  | Some c => cycleb k g c
  | None   => ListImpl.NatSearch.is_acyclic k g
  end.

Definition check_cycle_right (directed : bool) : Checker :=
  forAllShrink gen_few_arcs (fun _ => []) (prop_cycle_right directed).

(** ** Traversing *)

(** [fungi_traverse bfs n arcs starts]: build a graph as [fungi_edges] does, and
    traverse it from [starts] with [Traverse.Bfs] if [bfs], else
    [Traverse.Dfs]: the vertices visited, in order. *)
Parameter fungi_traverse : bool -> nat -> list (nat * nat) -> list nat -> list nat.

Fixpoint nodupb_nat (l : list nat) : bool :=
  match l with
  | []     => true
  | x :: l => negb (existsb (Nat.eqb x) l) && nodupb_nat l
  end.

(** The library visits each vertex once, and the same vertices as the proved
    traversal of the reference graph, with the same frontier: by
    [visits_reachable] and [visits_complete], those that can be reached from
    [0]. The orders can differ, as the two graphs may list successors in other
    orders. *)
Definition prop_traverse_right (bfs : bool) (p : nat * list (nat * nat)) : bool :=
  let '(n, es) := p in
  let g := ref_build n es in
  let out := fungi_traverse bfs n es [0] in
  let expected := map snd ((if bfs then ListImpl.NatBfsSearch.visits else ListImpl.NatDfsSearch.visits)
                             (vertices g) (succs g) [0]) in
  nodupb_nat out && (List.length out =? List.length expected) &&
  forallb (fun v => existsb (Nat.eqb v) expected) out.

Definition check_traverse_right (bfs : bool) : Checker :=
  forAllShrink gen_few_arcs (fun _ => []) (prop_traverse_right bfs).
