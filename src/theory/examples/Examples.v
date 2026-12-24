(** * Worked examples

    Small concrete graphs, built with the spec's constructions, and facts
    about them, in both models at [nat] vertices:

    - [Adj]: [NatGraph], the adjacency-set model ([AdjGraph]) over lists;
    - [Arc]: [NatArcGraph], the arc-list model ([ArcGraph]).

    Two kinds of proof appear. Facts about one concrete graph are proved by
    computation: [vm_compute] runs the model, as extraction would. Facts
    about every lawful representation are proved from the laws alone, and
    then hold of both models, and of any future one, at once.

    Counterexamples.v shows what goes wrong without the hypotheses the laws
    carry (mostly [wf]). *)

From Stdlib Require Import List ZArith.
From Stdlib Require String.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphCons GraphWeight GraphEquiv GraphUndirected.
From Fungi.model Require ArcGraph Matrix.
From Fungi.impl  Require Import ListImpl.
From Fungi.algo.acyclic Require Import Cycle.
From Fungi.algo.traverse Require Import Traversal.
From Fungi.algo.toposort Require Import TopoSort.
From Fungi.algo.clique Require Import Clique.
From Fungi.algo.euler Require Import Euler.
From Fungi.algo.scc Require Import Strong.
From Fungi.algo.matching Require Import Bipartite GaleShapley.
From Fungi.model Require Import FibHeap.
From Fungi.model Require Import UnionFind.
From Fungi.algo.span Require Import Forest.
From Fungi.algo.flow Require Import Augmenting.
From Stdlib Require Import Sorted Permutation.
(* for their instances *)
Import ArcGraph NatGraph NatArcGraph.

Notation Arc := (NatArcGraph.graph nat).
Notation Adj := (NatGraph.graph nat).

(** ** Deciding membership in a concrete list

    After [vm_compute], [In x l] is a chain [y1 = x \/ y2 = x \/ ... \/ False]
    of closed equations. *)

(** [x] is in [l]: pick the equation that holds. *)
Ltac solve_in := vm_compute; repeat first [left; reflexivity | right].

(** [x] is not in [l]: every equation is false. *)
Ltac solve_not_in :=
  vm_compute; let H := fresh in
  intro H; repeat (destruct H as [H | H]; [discriminate H |]); exact H.

(** ** A diamond

<<
          1
         / \
        2   3
         \ /
          4
>>
*)

Definition diamond : list (gc_op nat) :=
  [GcVertex 1; GcVertex 2; GcVertex 3; GcVertex 4;
   GcEdge 1 2; GcEdge 1 3; GcEdge 2 4; GcEdge 3 4].

Definition arc_diamond : Arc := gc_run diamond.
Definition adj_diamond : Adj := gc_run diamond.

Lemma wf_arc_diamond : wf arc_diamond.
Proof. apply wf_gc_run. Qed.

(** For the adjacency model, [wf] is decidable: [invb] checks it. *)
Lemma wf_adj_diamond : wf adj_diamond.
Proof. apply NatGraph.invb_spec. vm_compute. reflexivity. Qed.

(** *** Reading the views, by computation *)

Example arc_diamond_vertices : vertices arc_diamond = [4; 3; 2; 1].
Proof. vm_compute. reflexivity. Qed.

Example adj_diamond_edges : edges adj_diamond = [(3, 4); (2, 4); (1, 3); (1, 2)].
Proof. vm_compute. reflexivity. Qed.

Example adj_diamond_succs : succs adj_diamond 1 = [3; 2].
Proof. vm_compute. reflexivity. Qed.

Example arc_diamond_preds : preds arc_diamond 4 = [3; 2].
Proof. vm_compute. reflexivity. Qed.

Example diamond_edge : edge adj_diamond 2 4.
Proof. apply in_edges. solve_in. Qed.

(** Edges have a direction. *)
Example diamond_no_back_edge : ~ edge adj_diamond 4 2.
Proof. rewrite <- in_edges. solve_not_in. Qed.

(** *** The two models agree *)

(** By [equiv_adj_arc]: the same script, the same graph. *)
Example diamond_equiv : gequiv arc_diamond adj_diamond.
Proof. apply equiv_adj_arc. Qed.

(** *** Partial constructions *)

(** An edge to a missing vertex is ignored ([edge_gc_edge]). *)
Example edge_to_missing : gequiv (gc_edge 1 9 adj_diamond) adj_diamond.
Proof.
  pose proof wf_adj_diamond as Hwf. split.
  - intro x. apply vertex_gc_edge, Hwf.
  - intros x y. rewrite (edge_gc_edge _ 1 9 x y Hwf). split; [| now left].
    intros [H | (_ & _ & _ & H9)]; [exact H | exfalso; revert H9; solve_not_in].
Qed.

(** *** Removal *)

(** Removing [2] takes its edges with it. *)
Example remove_2 : edges (gr_vertex 2 adj_diamond) = [(1, 3); (3, 4)].
Proof. vm_compute. reflexivity. Qed.

Example remove_2_wf : wf (gr_vertex 2 adj_diamond).
Proof. apply wf_gr_vertex, wf_adj_diamond. Qed.

(** Adding [2] back gives an isolated vertex: its old edges are gone. *)
Example re_add_2 : vertex (gc_vertex 2 (gr_vertex 2 adj_diamond)) 2 /\
                   ~ edge (gc_vertex 2 (gr_vertex 2 adj_diamond)) 1 2.
Proof. split; [solve_in | rewrite <- in_edges; solve_not_in]. Qed.

(** Removing the edge [1 -> 2] leaves [2] and its other edge. *)
Example remove_edge_1_2 :
  edges (gr_edge 1 2 adj_diamond) = [(2, 4); (1, 3); (3, 4)] /\
  vertex (gr_edge 1 2 adj_diamond) 2.
Proof. split; [vm_compute; reflexivity | solve_in]. Qed.

(** An edge has a direction: [2 -> 1] is not there to remove
    ([gequiv_gr_edge_missing]). *)
Example remove_edge_2_1 : gequiv (gr_edge 2 1 adj_diamond) adj_diamond.
Proof.
  apply gequiv_gr_edge_missing; [exact wf_adj_diamond |].
  rewrite <- in_edges. solve_not_in.
Qed.

(** Both models agree on it ([gequiv_gr_edge]). *)
Example remove_edge_equiv : gequiv (gr_edge 1 2 arc_diamond) (gr_edge 1 2 adj_diamond).
Proof. apply gequiv_gr_edge; [exact wf_arc_diamond | exact wf_adj_diamond | exact diamond_equiv]. Qed.

(** ** Weights *)

Definition road : Adj :=
  gc_weight 7 1 2 (gc_weight 5 1 2 (gc_run [GcVertex 1; GcVertex 2])).

(** Weighting an edge adds it; the newest weight counts. *)
Example road_edge   : edge road 1 2.                 Proof. apply in_edges. solve_in. Qed.
Example road_weight : weight road 1 2 = Some 7.      Proof. vm_compute. reflexivity. Qed.
Example road_back   : weight road 2 1 = None.        Proof. vm_compute. reflexivity. Qed.
Example road_wedges : wedges road = [(1, 2, 7)].     Proof. vm_compute. reflexivity. Qed.

(** An edge's weight goes with it: added again, the edge has none. *)
Example road_re_add :
  edge (gc_edge 1 2 (gr_edge 1 2 road)) 1 2 /\ weight (gc_edge 1 2 (gr_edge 1 2 road)) 1 2 = None.
Proof. split; [apply in_edges; solve_in | vm_compute; reflexivity]. Qed.

(** ** Theorems for every lawful representation

    Proved from [GraphConsLaws] alone, so they hold in both models (see the
    instances after each). *)

Section Lawful.
  Context {V G : Type} `{GraphConsLaws V G}.

  (** One edge between two new vertices is the only edge. *)
  Theorem single_edge (u v x y : V) :
    edge (gc_edge u v (gc_vertex v (gc_vertex u gc_empty)) : G) x y <-> x = u /\ y = v.
  Proof.
    pose proof (wf_gc_empty (G := G)) as W0.
    pose proof (wf_gc_vertex _ u W0) as W1.
    pose proof (wf_gc_vertex _ v W1) as W2.
    rewrite (edge_gc_edge _ u v x y W2), (edge_gc_vertex _ v x y W1),
            (edge_gc_vertex _ u x y W0).
    split.
    - intros [[Hx _] | (-> & -> & _)]; [exfalso; exact (vertex_gc_empty _ Hx) | now split].
    - intros [-> ->]. right. repeat split.
      + apply (vertex_gc_vertex _ v u W1). left.
        apply (vertex_gc_vertex _ u u W0). now right.
      + apply (vertex_gc_vertex _ v v W1). now right.
  Qed.

  (** The order vertices are added in does not matter, up to [gequiv]. *)
  Theorem vertex_order (u v : V) :
    gequiv (gc_run [GcVertex u; GcVertex v] : G) (gc_run [GcVertex v; GcVertex u] : G).
  Proof.
    pose proof (wf_gc_empty (G := G)) as W0. cbn. split.
    - intro x.
      rewrite (vertex_gc_vertex _ v x (wf_gc_vertex _ u W0)), (vertex_gc_vertex _ u x W0),
              (vertex_gc_vertex _ u x (wf_gc_vertex _ v W0)), (vertex_gc_vertex _ v x W0).
      tauto.
    - intros x y.
      rewrite (edge_gc_vertex _ v x y (wf_gc_vertex _ u W0)), (edge_gc_vertex _ u x y W0),
              (edge_gc_vertex _ u x y (wf_gc_vertex _ v W0)), (edge_gc_vertex _ v x y W0).
      reflexivity.
  Qed.
End Lawful.

Example single_edge_arc x y : edge (gc_edge 1 2 (gc_vertex 2 (gc_vertex 1 gc_empty)) : Arc) x y
                              <-> x = 1 /\ y = 2.
Proof. apply single_edge. Qed.

Example vertex_order_adj :
  gequiv (gc_run [GcVertex 1; GcVertex 2] : Adj) (gc_run [GcVertex 2; GcVertex 1] : Adj).
Proof. apply vertex_order. Qed.

(** ** Undirected graphs *)

(** A triangle: in an undirected script, each [GcEdge] adds both arcs. *)
Definition triangle : list (gc_op nat) :=
  [GcVertex 1; GcVertex 2; GcVertex 3; GcEdge 1 2; GcEdge 2 3; GcEdge 3 1].

Definition adj_triangle : Adj := ugc_run triangle.

Example adj_triangle_edges :
  edges adj_triangle = [(3, 1); (3, 2); (1, 3); (1, 2); (2, 3); (2, 1)].
Proof. vm_compute. reflexivity. Qed.

Example adj_triangle_undirected : undirected adj_triangle.
Proof. apply undirected_ugc_run. Qed.

(** Predecessors and successors coincide ([preds_succs]). *)
Example adj_triangle_preds : preds adj_triangle 2 = succs adj_triangle 2.
Proof. vm_compute. reflexivity. Qed.

(** The same undirected script, the same graph, in both models. *)
Example triangle_equiv : gequiv (ugc_run triangle : Arc) adj_triangle.
Proof. apply gequiv_ugc_run. Qed.

(** The undirected type agrees with the arc lists ([equiv_uadj_arc]),
    though the two list the triangle's arcs in different orders. *)
Example triangle_uagree : gequiv (urun triangle : NatUGraph) (ugc_run triangle : Arc).
Proof. apply equiv_uadj_arc. Qed.

Example triangle_orders :
  edges (urun triangle : NatUGraph) = [(3, 1); (3, 2); (1, 3); (1, 2); (2, 3); (2, 1)] /\
  edges (ugc_run triangle : Arc)    = [(3, 1); (3, 2); (2, 3); (2, 1); (1, 3); (1, 2)].
Proof. split; vm_compute; reflexivity. Qed.

(** *** [ugraph]: a representation of undirected graphs only *)

(** Two roads, each with one length both ways. *)
Definition roads : NatUGraph :=
  uweight 4 1 2 (uweight 9 2 3 (uvertex 3 (uvertex 2 (uvertex 1 uempty)))).

Example roads_wedges : wedges roads = [(1, 2, 4); (2, 1, 4); (2, 3, 9); (3, 2, 9)].
Proof. vm_compute. reflexivity. Qed.

(** Symmetry holds by construction: it comes with the type. *)
Example roads_sym u v : edge roads u v -> edge roads v u /\ weight roads u v = weight roads v u.
Proof. intro He. split; [exact (edge_sym roads u v I He) | exact (weight_sym roads u v I)]. Qed.

(** Removal takes both arcs of every road through the vertex. *)
Example roads_remove_2 : edges (gr_vertex 2 roads) = [] /\ vertices (gr_vertex 2 roads) = [3; 1].
Proof. split; vm_compute; reflexivity. Qed.

(** Removing a road takes both of its arcs, and leaves the other road alone. *)
Example roads_remove_road :
  wedges (uremove_edge 2 1 roads) = [(2, 3, 9); (3, 2, 9)] /\
  vertex (uremove_edge 2 1 roads) 1.
Proof. split; [vm_compute; reflexivity | solve_in]. Qed.

(** ** Converting between the models

    [NatAdjArc] (transform/AdjArc.v) converts a graph from one model to the
    other. *)

Import NatAdjArc.

(** The diamond with a weight on one edge. *)
Definition adj_wdiamond : Adj := gc_weight 7 1 2 adj_diamond.

(** The same edges and weight, in another order. *)
Example wdiamond_convert :
  edges adj_wdiamond               = [(2, 4); (1, 3); (1, 2); (3, 4)] /\
  edges (adj_to_arc adj_wdiamond)  = [(3, 4); (1, 2); (1, 3); (2, 4)] /\
  wedges (adj_to_arc adj_wdiamond) = [(1, 2, 7)].
Proof. repeat split; vm_compute; reflexivity. Qed.

(** Removing [2] and then converting, or converting and then removing [2],
    gives the same graph ([adj_to_arc_remove_vertex]). *)
Example wdiamond_square :
  wequiv (adj_to_arc (gr_vertex 2 adj_wdiamond)) (gr_vertex 2 (adj_to_arc adj_wdiamond)).
Proof. apply adj_to_arc_remove_vertex. apply wf_gc_weight, wf_gc_run. Qed.

(** It need not be the same value. This arc list holds [1] twice; the round
    trip gives an equivalent graph ([arc_to_adj_to_arc]) that holds it once. *)
Definition twice : Arc := gc_vertex 1 (gc_vertex 1 gc_empty).

Example twice_round_trip : wequiv (adj_to_arc (arc_to_adj twice)) twice.
Proof. apply arc_to_adj_to_arc. apply wf_gc_vertex, wf_gc_vertex, wf_gc_empty. Qed.

Example twice_round_trip_value : adj_to_arc (arc_to_adj twice) <> twice.
Proof. vm_compute. discriminate. Qed.

(** ** The matrix of a graph

    [NatMatrices] (transform/GraphMatrix.v) converts both models to and from a
    matrix. *)

Section Matrix.
  Import Matrix NatMatrices.

  (** The vertices give the order of the rows and columns. *)
  Example wdiamond_matrix :
    let m := adj_to_matrix adj_wdiamond in
    NatMatrix.vertices_of m = [2; 1; 4; 3] /\
    map (fun i => map (NatMatrix.get m i) [0; 1; 2; 3]) [0; 1; 2; 3] =
      [ (*        2              1       4          3       *)
        (* 2 *) [NoEdge;        NoEdge; Edge None; NoEdge];
        (* 1 *) [Edge (Some 7); NoEdge; NoEdge;    Edge None];
        (* 4 *) [NoEdge;        NoEdge; NoEdge;    NoEdge];
        (* 3 *) [NoEdge;        NoEdge; Edge None; NoEdge]].
  Proof. split; vm_compute; reflexivity. Qed.

  (** Back to a graph, as arc lists this time. *)
  Example wdiamond_matrix_arcs :
    wequiv (matrix_to_arc (adj_to_matrix adj_wdiamond)) (NatAdjArc.adj_to_arc adj_wdiamond).
  Proof. apply adj_to_matrix_then_matrix_to_arc. apply wf_gc_weight, wf_gc_run. Qed.

  (** The undirected path [1 - 2 - 3]. Its type is abstract, so its matrix
      can't be computed here; the theorems say what is needed. *)
  Definition path_123 : NatUndirected.graph nat :=
    let vs := fold_right NatUndirected.add_vertex NatUndirected.empty [1; 2; 3] in
    NatUndirected.add_edge 2 3 (NatUndirected.add_weight 7 1 2 vs).

  (** Its matrix is symmetric, so it converts back... *)
  Example path_123_matrix :
    let m := NatUndirectedMatrix.to_matrix path_123 in
    NatUndirectedMatrix.MatView.symmetric m /\
    exists g, NatUndirectedMatrix.of_matrix Nat.eqb m = Some g.
  Proof.
    split; [apply NatUndirectedMatrix.to_matrix_sym |].
    destruct (NatUndirectedMatrix.of_to_matrix Nat.eqb path_123 PeanoNat.Nat.eqb_eq)
      as [g [Hg _]].
    exists g. exact Hg.
  Qed.

  (** ...and the matrix of the directed diamond is not, so it doesn't. *)
  Example wdiamond_not_undirected :
    NatUndirectedMatrix.of_matrix Nat.eqb (adj_to_matrix adj_wdiamond) = None.
  Proof. vm_compute. reflexivity. Qed.
End Matrix.

(** ** The Laplacian of a graph

    [NatLaplacian] (algo/laplacian/GraphLaplacian.v) takes the Laplacian of
    the matrix of a graph. Its numbers are integers ([ZNum]), and so are the
    weights. *)

(** The diamond, with weight 7 on [1 -> 2]. *)
Definition zdiamond : NatGraph.graph BinInt.Z := gc_weight 7%Z 1 2 (gc_run diamond).

Section Laplacian.
  Import NatLaplacian.

  (** Each vertex has the sum of the edges that leave it on the diagonal, and
      minus each edge elsewhere: each row sums to zero. *)
  Example zdiamond_laplacian :
    let m := GM.to_matrix zdiamond in
    NatMatrix.vertices_of m = [2; 1; 4; 3] /\
    L.laplacian m =
      [ (*        2   1   4   3 *)
        (* 2 *) [ 1;  0; -1;  0];
        (* 1 *) [-7;  8;  0; -1];
        (* 4 *) [ 0;  0;  0;  0];
        (* 3 *) [ 0;  0; -1;  1]]%Z.
  Proof. split; vm_compute; reflexivity. Qed.

  (** The same, from the graph itself. *)
  Example zdiamond_laplacian_of :
    L.laplacian_of zdiamond 1 1 = 8%Z /\ L.laplacian_of zdiamond 1 2 = (-7)%Z.
  Proof. split; vm_compute; reflexivity. Qed.

  (** An edge from [1] to itself adds to its degree and is subtracted again:
      the rows are the same, with the vertices in another order. *)
  Example zdiamond_loop :
    let m := GM.to_matrix (gc_weight 5%Z 1 1 zdiamond) in
    NatMatrix.vertices_of m = [1; 2; 4; 3] /\
    L.laplacian m =
      [ (*        1   2   4   3 *)
        (* 1 *) [ 8; -7;  0; -1];
        (* 2 *) [ 0;  1; -1;  0];
        (* 4 *) [ 0;  0;  0;  0];
        (* 3 *) [ 0;  0; -1;  1]]%Z.
  Proof. split; vm_compute; reflexivity. Qed.
End Laplacian.

(** ** Writing a graph out

    [NatSerde] (algo/serde/GraphSerde.v) writes a graph as the statements of a
    DOT file, with the vertices and weights in hexadecimal ([NatLabel]): first
    each vertex, then each edge, its weight as its [label]. *)

Definition ndiamond : NatGraph.graph nat := gc_weight 12 1 2 (gc_run diamond).

Section Serde.
  Import GraphSerde String.StringSyntax.
  Local Open Scope string_scope.

  Definition ndiamond_doc : doc :=
    NatSerde.to_doc "diamond" [] (fun _ => []) (fun _ _ _ => []) ndiamond.

  (**
<<
      digraph "diamond" {
        "0x2"; "0x1"; "0x4"; "0x3";
        "0x2" -> "0x4";
        "0x1" -> "0x3";
        "0x1" -> "0x2" [label="0xc"];
        "0x3" -> "0x4";
      }
>>
*)
  Example ndiamond_written :
    doc_stmts ndiamond_doc =
      [Node "0x2" []; Node "0x1" []; Node "0x4" []; Node "0x3" [];
       Link "0x2" "0x4" [];
       Link "0x1" "0x3" []; Link "0x1" "0x2" [("label", "0xc")];
       Link "0x3" "0x4" []].
  Proof. vm_compute. reflexivity. Qed.

  (** Reading it back gives the same graph: the same vertices, edges and
      weights, though the list sets of [NatGraph] put the vertices in another
      order. *)
  Example ndiamond_read :
    match NatSerde.of_doc ndiamond_doc with
    | Ok g  => NatGraph.vertices_of g = [4; 3; 2; 1] /\
               NatGraph.succs_of g 1 = [2; 3] /\ NatGraph.weight_of g 1 2 = Some 12
    | Err _ => False
    end.
  Proof. vm_compute. auto. Qed.

  (** A label that [NatLabel] did not write is not read. *)
  Example bad_vertex :
    NatSerde.of_doc {| doc_kind := View.OneWay; doc_name := ""; doc_attrs := [];
                       doc_stmts := [Node "0x1" []; Link "0x1" "two" []] |} =
    Err (BadVertex "two").
  Proof. vm_compute. reflexivity. Qed.

  (** An undirected document gives a directed graph each edge both ways. *)
  Example both_ways :
    match NatSerde.of_doc {| doc_kind := View.TwoWay; doc_name := ""; doc_attrs := [];
                             doc_stmts := [Link "0x1" "0x2" [("label", "0x5")]] |} with
    | Ok g  => NatGraph.weight_of g 1 2 = Some 5 /\ NatGraph.weight_of g 2 1 = Some 5
    | Err _ => False
    end.
  Proof. vm_compute. auto. Qed.
End Serde.

(** ** Paths in a semiring

    The same sum over paths computes different things in different semirings
    (Sigs.v, ListImpl.v). From [1] to [4] in the diamond there are two paths,
    [1 -> 2 -> 4], with weights 7 and 1, and [1 -> 3 -> 4], with weights 1 and
    1. [path_sum] puts the weights of each path together with [mul], and the
    paths with [add]. *)

Section Semirings.
  (** The length of a shortest path: [min (7 + 1) (1 + 1)]. *)
  Example paths_shortest :
    MinPaths.path_sum [[Some 7; Some 1]; [Some 1; Some 1]] = Some 2.
  Proof. reflexivity. Qed.

  (** Whether there is a path, ignoring the weights. *)
  Example paths_reachable : BoolPaths.path_sum [[true; true]; [true; true]] = true.
  Proof. reflexivity. Qed.

  (** How many paths there are. *)
  Example paths_count : CountPaths.path_sum [[1; 1]; [1; 1]] = 2.
  Proof. reflexivity. Qed.

  (** With an edge [0 -> 1] of length 3 in front, every path is 3 longer, and
      so is the shortest: [path_sum_extend], computed on both sides. *)
  Example paths_extend :
    MinPlus.mul (Some 3) (MinPaths.path_sum [[Some 7; Some 1]; [Some 1; Some 1]]) =
    MinPaths.path_sum [[Some 3; Some 7; Some 1]; [Some 3; Some 1; Some 1]].
  Proof. apply MinPaths.path_sum_extend. Qed.
End Semirings.

(** ** Cycles

    [NatSearch] (algo/acyclic/FindCycle.v) finds a cycle in any of the graphs
    here. [OneWay] is for a directed graph and [TwoWay] for an undirected
    one. *)

Section Cycles.
  Import NatMatrixView NatMatrices NatSearch.

  (** The arrows of the diamond all point down, so there is no way back up. *)
  Example diamond_acyclic : acyclic OneWay adj_diamond.
  Proof. apply (is_acyclic_spec OneWay adj_diamond wf_adj_diamond); [discriminate | vm_compute; reflexivity]. Qed.

  (** With an edge back to the top there is one, and the search finds it. *)
  Example diamond_back : find_cycle OneWay (gc_edge 4 1 adj_diamond) = Some [1; 3; 4].
  Proof. vm_compute. reflexivity. Qed.

  (** The same shape with undirected edges has a cycle: down one side and up the
      other. *)
  Example udiamond_cycle : find_cycle TwoWay (ugc_run diamond : Adj) = Some [3; 4; 2; 1].
  Proof. vm_compute. reflexivity. Qed.

  (** One undirected edge is not a cycle, though it is stored as two arcs. *)
  Definition one_edge : Adj := ugc_run [GcVertex 1; GcVertex 2; GcEdge 1 2].

  Lemma wf_one_edge : wf one_edge.
  Proof. apply wf_ugc_run. Qed.

  Example one_edge_acyclic : acyclic TwoWay one_edge.
  Proof.
    apply (is_acyclic_spec TwoWay one_edge wf_one_edge); [| vm_compute; reflexivity].
    intros _. apply undirected_ugc_run.
  Qed.

  (** An edge from a vertex to itself is a cycle in a graph of either kind. *)
  Example loop_cycle k : cycle k (gc_edge 1 1 one_edge) [1].
  Proof.
    split; [| split].
    - split; [apply in_edges; solve_in | exact I].
    - constructor; [auto | constructor].
    - discriminate.
  Qed.

  (** It does not matter how the graph is stored: as arc lists... *)
  Example diamond_arcs : is_acyclic OneWay arc_diamond = is_acyclic OneWay adj_diamond.
  Proof.
    apply is_acyclic_gequiv;
      [exact wf_arc_diamond | exact wf_adj_diamond | discriminate | exact diamond_equiv].
  Qed.

  (** ...or as a matrix. *)
  Example diamond_matrix_acyclic : acyclic OneWay (adj_to_matrix adj_diamond).
  Proof.
    apply (acyclic_gequiv OneWay adj_diamond); [| exact diamond_acyclic].
    apply NatAdjMatrix.to_matrix_equiv, wf_adj_diamond.
  Qed.
End Cycles.

(** ** Topological sorts

    [NatTopoSearch] (algo/toposort/TopoSort.v) sorts any of the graphs here
    topologically, and [NatTopo] the adjacency-set graph: an order of the
    vertices with every edge going forward, or a cycle. *)

Section TopoSorts.
  (** The arrows of the diamond all point down, so the top comes first and the
      bottom last. *)
  Example diamond_order : NatTopoSearch.order adj_diamond = Some [1; 2; 3; 4].
  Proof. vm_compute. reflexivity. Qed.

  (** It is a topological order, as every order that is found is. *)
  Example diamond_topo : topo_order adj_diamond [1; 2; 3; 4].
  Proof. apply (NatTopoSearch.order_sound adj_diamond wf_adj_diamond), diamond_order. Qed.

  (** With an edge back to the top, there is a cycle, the one [find_cycle]
      finds. *)
  Example diamond_back_sort : NatTopo.toposort (gc_edge 4 1 adj_diamond) = Cyclic [1; 3; 4].
  Proof. vm_compute. reflexivity. Qed.

  (** One undirected edge is two arcs, one each way: no order. *)
  Example one_edge_no_order : ~ acyclic OneWay (ugc_run [GcVertex 1; GcVertex 2; GcEdge 1 2] : Adj).
  Proof. apply NatTopoSearch.order_none; [apply wf_ugc_run | vm_compute; reflexivity]. Qed.

  (** Every DAG has a topological order, in any representation. *)
  Example dag_has_order {G : Type} `{GraphLaws nat G} (g : G) :
    wf g -> acyclic OneWay g -> exists l, topo_order g l.
  Proof. intros Hwf Ha. apply (NatTopoSearch.dag_iff_order g Hwf), Ha. Qed.
End TopoSorts.

(** ** Maximal cliques

    [NatCliqueSearch] (algo/clique/Clique.v) lists the maximal cliques of any
    of the graphs here, with no pivot and with Tomita's pivot. Two vertices
    are adjacent when each has an edge to the other. *)

Section MaximalCliques.
  (** The undirected diamond, with the edge [2 - 3] across it: two triangles,
      on each side of that edge.
<<
        1
       / \
      2 - 3
       \ /
        4
>>
  *)
  Definition chorded : Adj := ugc_run (diamond ++ [GcEdge 2 3]).

  Example chorded_cliques : NatCliqueSearch.cliques chorded = [[3; 4; 2]; [3; 1; 2]].
  Proof. vm_compute. reflexivity. Qed.

  (** The pivot finds the same cliques, with less search. At the start it
      picks [2], which has the most neighbours, and adds only [2] itself, the
      one vertex that is not its neighbour, where [cliques] adds each of the
      four in turn. So the vertices come in another order. *)
  Example chorded_pivot : NatCliqueSearch.cliques_pivot chorded = [[4; 3; 2]; [1; 3; 2]].
  Proof. vm_compute. reflexivity. Qed.

  (** So the top triangle, listed as [3; 1; 2], is a maximal clique. *)
  Example top_maximal : maximal chorded [3; 1; 2].
  Proof.
    apply (NatCliqueSearch.cliques_sound chorded (wf_ugc_run _)).
    rewrite chorded_cliques. right. left. reflexivity.
  Qed.

  (** In the directed diamond, no edge goes both ways: each vertex is a
      maximal clique on its own. *)
  Example diamond_cliques : NatCliqueSearch.cliques adj_diamond = [[1]; [2]; [3]; [4]].
  Proof. vm_compute. reflexivity. Qed.
End MaximalCliques.

(** ** Strongly connected components

    [NatTarjan] and [NatKosaraju] (algo/scc) find the strongly connected
    components of any of the graphs here, in a topological order, and
    [NatComponents] numbers those of the adjacency-set graph. *)

Section StrongComponents.
  (** The diamond with an edge back from the bottom to the left: [1] goes
      down to [2] and [4], which go round, and [3] is on a path down only.
<<
        1
       / \
      2   3
      ^\ /
        4
>>
  *)
  Definition back : Adj := gc_edge 4 2 adj_diamond.

  Example back_tarjan : NatTarjan.tarjan (vertices back) (succs back) = [[1]; [3]; [2; 4]].
  Proof. vm_compute. reflexivity. Qed.

  (** Kosaraju's algorithm finds the same components, the vertices of one
      in another order. *)
  Example back_kosaraju : NatKosaraju.kosaraju (vertices back) (succs back) = [[1]; [3]; [4; 2]].
  Proof. vm_compute. reflexivity. Qed.

  (** Each vertex has the number of its component, and the components have
      the edges between them, which go forward: one for each edge of the
      graph, here [1 -> 3], [1 -> 2] and [3 -> 4], so maybe more than once. *)
  Example back_numbers :
    let cs := NatComponents.tarjan back in
    let ix := NatComponents.index cs in
    map (fun v => NatMap.find_opt v ix) [1; 2; 3; 4] = [Some 0; Some 2; Some 1; Some 2] /\
    NatComponents.condense back ix = [(1, 2); (0, 1); (0, 2)].
  Proof. vm_compute. split; reflexivity. Qed.

  Lemma wf_back : wf back.
  Proof. apply wf_gc_edge, wf_adj_diamond. Qed.

  (** So [2] and [4] reach each other, and [1] and [3] do not. *)
  Example two_four : strong back 2 4.
  Proof.
    assert (Hv : vertex back 2) by (vm_compute; auto).
    apply (proj1 (components_spec back _ 2 4 (NatTarjan.tarjan_spec back wf_back) Hv)).
    rewrite back_tarjan. exists [2; 4]. cbn. auto.
  Qed.

  Example not_one_three : ~ strong back 1 3.
  Proof.
    assert (Hv : vertex back 1) by (vm_compute; auto).
    rewrite <- (components_spec back _ 1 3 (NatTarjan.tarjan_spec back wf_back) Hv).
    rewrite back_tarjan. intros (c & Hc & H1 & H3). cbn in Hc. intuition (subst; cbn in *; intuition congruence).
  Qed.

  (** In any graph, the two algorithms find the same components. *)
  Example same_components {G : Type} `{GraphLaws nat G} (g : G) : wf g ->
    forall c, In c (NatTarjan.tarjan (vertices g) (succs g)) ->
    exists c', In c' (NatKosaraju.kosaraju (vertices g) (succs g)) /\ Permutation c c'.
  Proof.
    intro Hwf. exact (components_unique g _ _ Hwf (NatTarjan.tarjan_spec g Hwf)
                                       (NatKosaraju.kosaraju_spec g Hwf)).
  Qed.
End StrongComponents.

Section Matchings.
  (** Three workers [1], [2], [3] and three jobs [4], [5], [6]: [1] can do
      [4] and [5], and [2] and [3] only [4].
<<
      1   2   3
      |\  |  /
      5  4---
>>
  *)
  Definition jobs : Adj :=
    gc_run [GcVertex 1; GcVertex 2; GcVertex 3; GcVertex 4; GcVertex 5; GcVertex 6;
            GcEdge 1 4; GcEdge 1 5; GcEdge 2 4; GcEdge 3 4].

  Lemma wf_jobs : wf jobs.
  Proof. apply wf_gc_run. Qed.

  (** [2] and [3] can only do [4] between them: Hall's condition fails, and
      [saturate] says where. *)
  Example jobs_deficient : NatHall.saturate jobs [1; 2; 3] = inr ([3; 2], [4]).
  Proof. vm_compute. reflexivity. Qed.

  Example jobs_no_matching : ~ exists ms, matching jobs ms /\ saturates ms [1; 2; 3].
  Proof.
    intros (ms & Hm & Hs).
    exact (deficient_no_matching jobs [1; 2; 3] [3; 2] [4]
             (NatHall.saturate_deficient jobs [1; 2; 3] [3; 2] [4] wf_jobs jobs_deficient) ms Hm Hs).
  Qed.

  (** With [3] able to do [6] too, each worker gets a job: [1] gives [4] up
      for [5], so that [2] can have it. *)
  Definition jobs6 : Adj := gc_edge 3 6 jobs.

  Example jobs6_matching : NatHall.saturate jobs6 [1; 2; 3] = inl [(3, 6); (2, 4); (1, 5)].
  Proof. vm_compute. reflexivity. Qed.

  Example jobs6_hall : hall_condition jobs6 [1; 2; 3].
  Proof.
    apply (NatHall.hall_spec jobs6 [1; 2; 3] (wf_gc_edge _ _ _ wf_jobs)). vm_compute. reflexivity.
  Qed.

  (** Two proposers [1], [2] and two acceptors [3], [4]. Each edge weighs
      how much its tail likes its head. Both proposers like [3] best, and
      [3] likes [2] best: [2] gets [3], and [1] makes do with [4]. *)
  Definition dance : Adj :=
    gc_weight 2 1 3 (gc_weight 1 1 4 (gc_weight 2 2 3 (gc_weight 1 2 4
      (gc_weight 1 3 1 (gc_weight 2 3 2 (gc_weight 1 4 1 (gc_weight 2 4 2
        (gc_run [GcVertex 1; GcVertex 2; GcVertex 3; GcVertex 4])))))))).

  Example dance_stable : NatStable.stable dance [1; 2] [3; 4] = [(1, 4); (2, 3)].
  Proof. vm_compute. reflexivity. Qed.

  Lemma wf_dance : wf dance.
  Proof. unfold dance. repeat apply wf_gc_weight. apply wf_gc_run. Qed.

  (** It is stable: so [1] and [3] do not block it, though [1] likes [3]
      better than [4]. *)
  Example dance_no_block : ~ NatStable.wblocking dance [1; 2] [3; 4] [(1, 4); (2, 3)] 1 3.
  Proof.
    rewrite <- dance_stable. apply NatStable.wstable_none, NatStable.stable_spec, wf_dance.
  Qed.
End Matchings.

(** ** Eulerian trails

    [NatTrailSearch] (algo/euler/Euler.v) finds a trail that goes along every
    edge once, or a circuit, which ends where it starts: [TwoWay] for an
    undirected graph, [OneWay] for a directed one. *)

Section EulerianTrails.
  (** The undirected diamond: each vertex has two neighbours, so it has a
      circuit. *)
  Definition udiamond : Adj := ugc_run diamond.

  Example diamond_circuit :
    NatTrailSearch.run_circuit TwoWay (vertices udiamond) (succs udiamond) = Some [3; 4; 2; 1; 3].
  Proof. vm_compute. reflexivity. Qed.

  (** With the edge [2 - 3] across it, [2] and [3] have three: a trail must
      start at one and end at the other. *)
  Example chorded_trail :
    NatTrailSearch.run TwoWay (vertices chorded) (succs chorded) = Some [2; 3; 4; 2; 1; 3].
  Proof. vm_compute. reflexivity. Qed.

  Example chorded_no_circuit :
    NatTrailSearch.run_circuit TwoWay (vertices chorded) (succs chorded) = None.
  Proof. vm_compute. reflexivity. Qed.

  (** So it is a trail, and there is no circuit. *)
  Example chorded_is_trail : trail TwoWay chorded [2; 3; 4; 2; 1; 3].
  Proof.
    apply (NatTrailSearch.trail_sound TwoWay chorded (wf_ugc_run _) (fun _ => undirected_ugc_run _)).
    exact chorded_trail.
  Qed.

  Example chorded_none : ~ exists w, circuit TwoWay chorded w.
  Proof.
    apply (NatTrailSearch.circuit_complete TwoWay chorded (wf_ugc_run _) (fun _ => undirected_ugc_run _)).
    exact chorded_no_circuit.
  Qed.

  (** In the directed diamond, two edges leave [1] and none arrive: no trail. *)
  Example diamond_no_trail : NatTrailSearch.run OneWay (vertices adj_diamond) (succs adj_diamond) = None.
  Proof. vm_compute. reflexivity. Qed.
End EulerianTrails.

(** ** Traversals

    [NatBfs] and [NatDfs] (algo/traverse/Traversal.v) are the same traversal,
    with a queue and with a stack. In the diamond, [1] has edges to [3] and [2],
    in that order, and both have an edge to [4]. *)

Section Traversals.
  (** Breadth-first: [1], then both vertices one edge away, then [4], reached
      from [3], the first of them. *)
  Example bfs_diamond :
    NatBfs.visits adj_diamond [1] = [(None, 1); (Some 1, 3); (Some 1, 2); (Some 3, 4)].
  Proof. vm_compute. reflexivity. Qed.

  (** Depth-first: as far as it goes from the last edge pushed, [1 -> 2 -> 4],
      then back for [3]. *)
  Example dfs_diamond :
    NatDfs.visits adj_diamond [1] = [(None, 1); (Some 1, 2); (Some 2, 4); (Some 1, 3)].
  Proof. vm_compute. reflexivity. Qed.

  (** A fold can stop: the first vertex at least [3] in breadth-first order. *)
  Example bfs_first :
    NatBfs.fold_until (fun _ v a => if Nat.leb 3 v then Stop (Some v) else Continue a)
      adj_diamond [1] None = Some 3.
  Proof. vm_compute. reflexivity. Qed.

  (** What can be reached from [1] is what the traversal visits: every vertex.
      [NatBfsSearch] has the proofs for the adjacency-set graph as it is. *)
  Example diamond_reachable v : reachable adj_diamond [1] v <-> In v [1; 2; 3; 4].
  Proof.
    assert (Hst : incl [1] (vertices adj_diamond)) by (intros x [<- | []]; solve_in).
    assert (E : map snd (NatBfsSearch.visits (vertices adj_diamond) (succs adj_diamond) [1])
                = [1; 3; 2; 4]) by (vm_compute; reflexivity).
    split.
    - intro Hr. pose proof (NatBfsSearch.visits_complete adj_diamond [1] wf_adj_diamond Hst v Hr) as H.
      rewrite E in H. simpl in H |- *. tauto.
    - intro Hv. apply (NatBfsSearch.visits_reachable adj_diamond [1] wf_adj_diamond Hst).
      rewrite E. simpl in Hv |- *. tauto.
  Qed.
End Traversals.

(** ** A Fibonacci heap

    [NatHeap] (support/FibHeap.v) is a Fibonacci heap of [nat]. Facts about
    one heap are computed; the last theorem holds of every list. *)

Section Heaps.
  (** The elements come out least first, duplicates included. *)
  Example heap_sort : NatHeap.to_sorted (NatHeap.of_list [5; 3; 8; 1; 9; 2; 7]) = [1; 2; 3; 5; 7; 8; 9].
  Proof. vm_compute. reflexivity. Qed.

  Example heap_duplicates : NatHeap.to_sorted (NatHeap.of_list [2; 2; 1; 3; 1]) = [1; 1; 2; 2; 3].
  Proof. vm_compute. reflexivity. Qed.

  Example heap_min : NatHeap.find_min (NatHeap.of_list [5; 3; 8]) = Some 3.
  Proof. vm_compute. reflexivity. Qed.

  (** After [delete_min], the roots are consolidated into trees, so
      decreasing [9] cuts it from its parent and makes it a root. *)
  Definition heap9 : NatHeap.t :=
    match NatHeap.delete_min (NatHeap.of_list [1; 2; 3; 4; 5; 6; 7; 8; 9]) with
    | Some (_, h) => h
    | None => NatHeap.empty
    end.

  Example heap_decrease :
    option_map NatHeap.to_sorted (NatHeap.decrease 9 0 heap9) = Some [0; 2; 3; 4; 5; 6; 7; 8].
  Proof. vm_compute. reflexivity. Qed.

  (** [decrease] finds nothing to change, or refuses to raise a priority. *)
  Example heap_decrease_missing : NatHeap.decrease 1 0 heap9 = None.
  Proof. vm_compute. reflexivity. Qed.

  Example heap_increase : NatHeap.decrease 3 6 heap9 = None.
  Proof. vm_compute. reflexivity. Qed.

  (** [invb] decides the invariant: heap order, and the least root first. *)
  Example heap_invb : NatHeap.invb heap9 = true.
  Proof. vm_compute. reflexivity. Qed.

  (** Distances: vertex [2] is found at [9], then nearer, at [4]. *)
  Example heap_distances :
    option_map DistHeap.to_sorted
      (DistHeap.decrease (2, 9) (2, 4) (DistHeap.of_list [(1, 0); (2, 9); (3, 5)]))
    = Some [(1, 0); (2, 4); (3, 5)].
  Proof. vm_compute. reflexivity. Qed.

  (** Heap sort, for every list: from the laws. *)
  Theorem heap_sort_correct l :
    Sorted (pq_le Nat.leb) (NatHeap.to_sorted (NatHeap.of_list l))
    /\ Permutation (NatHeap.to_sorted (NatHeap.of_list l)) l.
  Proof.
    destruct (NatHeap.to_sorted_spec _ (NatHeap.inv_of_list l)) as [Hs Hp].
    split; [exact Hs | rewrite Hp; apply NatHeap.elements_of_list].
  Qed.
End Heaps.

(** ** Union-find

    [NatUnionFind] (support/UnionFind.v) keeps [nat] in disjoint classes. *)
Section UnionFinds.
  (** Six elements, then [1] with [2], [2] with [3] and [0] with [1]: the
      classes are [0; 1; 2; 3], [4] and [5]. *)
  Definition uf6 : NatUnionFind.t :=
    NatUnionFind.union 0 1 (NatUnionFind.union 2 3 (NatUnionFind.union 1 2
      (fold_right NatUnionFind.add NatUnionFind.empty [0; 1; 2; 3; 4; 5]))).

  Example uf_same : NatUnionFind.same 0 3 uf6 = true.
  Proof. vm_compute. reflexivity. Qed.

  Example uf_apart : NatUnionFind.same 0 4 uf6 = false.
  Proof. vm_compute. reflexivity. Qed.

  Example uf_count : NatUnionFind.count uf6 = 3.
  Proof. vm_compute. reflexivity. Qed.

  (** One representative for the whole class. *)
  Example uf_find : NatUnionFind.find 0 uf6 = NatUnionFind.find 3 uf6.
  Proof. vm_compute. reflexivity. Qed.

  (** A missing element is in no class, and [union] with it changes nothing. *)
  Example uf_missing : NatUnionFind.find 9 uf6 = None.
  Proof. vm_compute. reflexivity. Qed.

  Example uf_union_missing : NatUnionFind.union 0 9 uf6 = uf6.
  Proof. vm_compute. reflexivity. Qed.

  (** [union] of two elements already in the same class stops early, and
      gives back the same union-find. *)
  Example uf_union_again : NatUnionFind.union 3 0 uf6 = uf6.
  Proof. vm_compute. reflexivity. Qed.

  (** [compress] changes no representative. *)
  Example uf_compress : NatUnionFind.find 3 (NatUnionFind.compress 3 uf6) = NatUnionFind.find 3 uf6.
  Proof. vm_compute. reflexivity. Qed.

  (** [invb] decides the invariant, and [depth] counts the links to the
      representative. *)
  Example uf_invb : NatUnionFind.invb uf6 = true.
  Proof. vm_compute. reflexivity. Qed.

  Example uf_depth : NatUnionFind.depth 0 uf6 <= 2.
  Proof. vm_compute. repeat constructor. Qed.

  (** After [union x y], [x] and [y] are in the same class, for every
      union-find that holds them: from the laws. *)
  Theorem union_joins u x y : NatUnionFind.inv u ->
    NatUnionFind.mem x u = true -> NatUnionFind.mem y u = true ->
    NatUnionFind.same x y (NatUnionFind.union x y u) = true.
  Proof.
    intros Hu Hx Hy. apply (NatUnionFind.same_union x y u x y Hu). unfold part_union.
    right. left. split; rewrite <- (NatUnionFind.mem_same _ u Hu); assumption.
  Qed.

  (** Joining the same two classes again changes nothing: from the laws. *)
  Theorem union_twice u x y : NatUnionFind.inv u ->
    NatUnionFind.mem x u = true -> NatUnionFind.mem y u = true ->
    NatUnionFind.union x y (NatUnionFind.union x y u) = NatUnionFind.union x y u.
  Proof.
    intros Hu Hx Hy. apply NatUnionFind.union_same; [apply NatUnionFind.inv_union; exact Hu |].
    exact (union_joins u x y Hu Hx Hy).
  Qed.
End UnionFinds.

(** ** Spanning trees

    Kruskal's algorithm (algo/span/Kruskal.v) on a square,
    [1 - 2 - 3 - 4 - 1], with its diagonal [1 - 3], each edge both ways with
    the same weight:
<<
        1 --2-- 2
        | \     |
        4   1   3
        |     \ |
        4 --5-- 3
>>
    The lightest edges are [1 - 3] and [1 - 2]. The next one, [2 - 3], would
    close a cycle with them, so [4 - 1] comes after: the tree costs
    [1 + 2 + 4 = 7]. Kruskal's algorithm takes a directed graph as
    undirected, so [NatKruskal] runs on the adjacency-set graph, which can be
    computed here. The undirected graphs ([NatUndirected]) are abstract in
    Rocq: what Prim's algorithm does on them is said by its theorems. *)

Section Spanning.
  Definition square : Adj :=
    gc_uweight 2 1 2 (gc_uweight 3 2 3 (gc_uweight 5 3 4 (gc_uweight 4 4 1 (gc_uweight 1 1 3
      (gc_run [GcVertex 1; GcVertex 2; GcVertex 3; GcVertex 4]))))).

  Lemma wf_square : wf square.
  Proof. unfold square, gc_uweight. repeat apply wf_gc_weight. apply wf_gc_run. Qed.

  (** The edges it keeps, lightest first, each in one of its two directions. *)
  Example kruskal_square : NatKruskal.kruskal square = [(1, 3, 1); (1, 2, 2); (1, 4, 4)].
  Proof. vm_compute. reflexivity. Qed.

  Example square_cost : NatKruskal.cost (NatKruskal.kruskal square) = 7.
  Proof. vm_compute. reflexivity. Qed.

  (** No spanning tree of the square costs less than [7]: from the laws,
      without listing the trees. *)
  Theorem square_min F : spanning (NatKruskal.wedges_of square) F -> 7 <= NatKruskal.cost F.
  Proof.
    intro HF. apply PeanoNat.Nat.leb_le. rewrite <- square_cost.
    exact (NatKruskal.kruskal_min square wf_square F HF).
  Qed.

  (** On every connected undirected graph, both algorithms find trees of the
      same cost, as both are minimum: from the laws. *)
  Theorem kruskal_prim_cost g s : In s (NatUndirectedView.vertices_of g) ->
    (forall x, In x (NatUndirectedView.vertices_of g) -> conn (NatPrim.wedges_of g) s x) ->
    NatUndirectedKruskal.cost (NatUndirectedKruskal.kruskal g) = NatPrim.cost (NatPrim.prim g s).
  Proof.
    intros Hs Hc.
    destruct (NatPrim.MF.msf_cost _ _ _ (NatUndirectedKruskal.kruskal_msf g I)
                (NatPrim.prim_msf_connected g I s Hs eq_refl Hc)) as [H1 H2].
    apply NatWeight.leb_antisym; assumption.
  Qed.

  (** Prim's tree joins its start to every vertex that it is joined to in the
      graph, in every undirected graph: from the laws. *)
  Theorem prim_reaches g s x : In s (NatUndirectedView.vertices_of g) ->
    conn (NatPrim.wedges_of g) s x -> conn (NatPrim.prim g s) s x.
  Proof. intros Hs Hx. apply (NatPrim.prim_conn g I s Hs eq_refl), Hx. Qed.
End Spanning.

(** ** Shortest paths

    [ZPaths] (algo/path/Single.v) on directed graphs with integer weights,
    some below zero:
<<
        1 --4--> 2 --(-2)--> 4
        |        ^           ^
        1        2           |
        |        |           |
        +------> 3 ----5-----+
>>
    and [5] on its own. The shortest walk from [1] to [4] is
    [1 -> 3 -> 2 -> 4], of cost [1 + 2 - 2 = 1]. *)

Section ShortestPaths.
  Open Scope Z_scope.

  Definition zbase : NatGraph.graph Z :=
    gc_run [GcVertex 1%nat; GcVertex 2%nat; GcVertex 3%nat; GcVertex 4%nat; GcVertex 5%nat].

  Definition zg : NatGraph.graph Z :=
    gc_weight (-2) 2%nat 4%nat (gc_weight 5 3%nat 4%nat (gc_weight 2 3%nat 2%nat
      (gc_weight 1 1%nat 3%nat (gc_weight 4 1%nat 2%nat zbase)))).

  Lemma wf_zg : wf zg.
  Proof. unfold zg. repeat apply wf_gc_weight. apply wf_gc_run. Qed.

  (** Dijkstra's algorithm refuses it, giving the edge below [zero]. *)
  Example zg_dijkstra : match ZPaths.dijkstra zg 1%nat with inr e => Some e | inl _ => None end
                        = Some (2%nat, 4%nat).
  Proof. vm_compute. reflexivity. Qed.

  (** Bellman-Ford gives a shortest walk to each vertex reached, with its
      cost, and none to [5]. *)
  Example zg_bellman_ford :
    match ZPaths.bellman_ford zg 1%nat with
    | inl r => map (ZPaths.path r) [1; 2; 3; 4; 5]%nat
    | inr _ => []
    end = [Some ([1%nat], 0); Some ([1; 3; 2]%nat, 3); Some ([1; 3]%nat, 1);
           Some ([1; 3; 2; 4]%nat, 1); None].
  Proof. vm_compute. reflexivity. Qed.

  (** So no walk from [1] to [4] costs less than [1]: from the laws, without
      listing the walks. *)
  Theorem zg_shortest q c : ZPaths.DL.WK.walk (NatView.weight_of zg) 1%nat 4%nat q c -> 1 <= c.
  Proof.
    intro Hw. pose proof zg_bellman_ford as P.
    destruct (ZPaths.bellman_ford zg 1%nat) as [r | cy] eqn:E; [| discriminate].
    cbn [map] in P. injection P as _ _ _ P4 _.
    destruct (ZPaths.bellman_ford_path zg wf_zg 1%nat r 4%nat _ _ E P4) as [_ Hmin].
    apply Z.leb_le, (Hmin q c Hw).
  Qed.

  (** And no walk at all reaches [5]. *)
  Theorem zg_unreached : ~ exists q c, ZPaths.DL.WK.walk (NatView.weight_of zg) 1%nat 5%nat q c.
  Proof.
    intro Hw. pose proof zg_bellman_ford as P.
    destruct (ZPaths.bellman_ford zg 1%nat) as [r | cy] eqn:E; [| discriminate].
    cbn [map] in P. injection P as _ _ _ _ P5.
    destruct (proj2 (ZPaths.bellman_ford_reach zg wf_zg 1%nat r 5%nat E) Hw) as (q & c & Hp). congruence.
  Qed.

  (** With an edge [4 -> 3] of weight [-1], the closed walk [2 -> 4 -> 3 -> 2]
      costs [-2 - 1 + 2 = -1]: no walk is shortest, and Bellman-Ford gives the
      closed walk. *)
  Definition zcycle : NatGraph.graph Z := gc_weight (-1) 4%nat 3%nat zg.

  Example zcycle_bellman_ford :
    match ZPaths.bellman_ford zcycle 1%nat with inr c => c | inl _ => [] end = [2; 4; 3; 2]%nat.
  Proof. vm_compute. reflexivity. Qed.

  Theorem zcycle_neg : ZPaths.DL.WK.neg_cycle (NatView.weight_of zcycle) 1%nat.
  Proof.
    apply (ZPaths.bellman_ford_neg_iff zcycle (wf_gc_weight _ _ _ _ wf_zg)).
    destruct (ZPaths.bellman_ford zcycle 1%nat) as [r | c] eqn:E; [| eauto].
    pose proof zcycle_bellman_ford as P. rewrite E in P. discriminate.
  Qed.

  (** With the edge [2 -> 4] at [2] instead, no weight is below [zero]: both
      algorithms give the same walks. *)
  Definition zpos : NatGraph.graph Z := gc_weight 2 2%nat 4%nat zg.

  Example zpos_both :
    (match ZPaths.dijkstra zpos 1%nat with inl r => map (ZPaths.path r) [1; 2; 3; 4; 5]%nat | inr _ => [] end,
     match ZPaths.bellman_ford zpos 1%nat with inl r => map (ZPaths.path r) [1; 2; 3; 4; 5]%nat | inr _ => [] end)
    = let p := [Some ([1%nat], 0); Some ([1; 3; 2]%nat, 3); Some ([1; 3]%nat, 1);
                Some ([1; 3; 2; 4]%nat, 5); None] in (p, p).
  Proof. vm_compute. reflexivity. Qed.

  (** **** Between every two vertices *)

  (** Floyd-Warshall and Johnson's algorithm, on [zg]: every distance, from
      each of the vertices [1] to [5] to each. Both give the same, and from
      [1] the same as Bellman-Ford. *)
  Definition zall (tb : ZAllPaths.table) : list (list (option Z)) :=
    map (fun s => map (ZAllPaths.distance tb s) [1; 2; 3; 4; 5]%nat) [1; 2; 3; 4; 5]%nat.

  Example zg_all :
    (match ZAllPaths.floyd_warshall zg with inl tb => zall tb | inr _ => [] end,
     match ZAllPaths.johnson zg with inl tb => zall tb | inr _ => [] end)
    = let d := [[Some 0; Some 3; Some 1; Some 1; None];
                [None; Some 0; None; Some (-2); None];
                [None; Some 2; Some 0; Some 0; None];
                [None; None; None; Some 0; None];
                [None; None; None; None; Some 0]] in (d, d).
  Proof. vm_compute. reflexivity. Qed.

  Example zg_all_path :
    match ZAllPaths.johnson zg with inl tb => ZAllPaths.path tb 3%nat 4%nat | inr _ => None end
    = Some ([3; 2; 4]%nat, 0).
  Proof. vm_compute. reflexivity. Qed.

  (** Each [path] is a shortest walk, from any vertex. *)
  Theorem zg_all_shortest tb s t q c : ZAllPaths.johnson zg = inl tb -> ZAllPaths.path tb s t = Some (q, c) ->
    ZAllPaths.FL.WK.shortest (NatView.weight_of zg) s t q c.
  Proof. apply (ZAllPaths.johnson_path zg wf_zg). Qed.

  (** With the closed walk of negative cost in [zcycle], both fail, and give
      it, each from its own first vertex. *)
  Example zcycle_all :
    (match ZAllPaths.floyd_warshall zcycle with inr c => c | inl _ => [] end,
     match ZAllPaths.johnson zcycle with inr c => c | inl _ => [] end) = ([4; 3; 2; 4]%nat, [3; 2; 4; 3]%nat).
  Proof. vm_compute. reflexivity. Qed.
End ShortestPaths.

(** ** Maximum flows

    [ZFlow] (algo/flow/Flow.v) on a directed graph, the weights as
    capacities:
<<
        1 --3--> 2 --2--> 4
        |        |        ^
        2        1        |
        |        v        |
        +------> 3 --3----+
>>
    Edmonds-Karp sends [2] along [1 -> 2 -> 4], [2] along [1 -> 3 -> 4],
    and [1] along [1 -> 2 -> 3 -> 4]: [5] in all, which fills both edges
    out of [1], so [[1]] is a minimum cut. *)

Section MaxFlow.
  Open Scope Z_scope.

  Definition fg : NatGraph.graph Z :=
    gc_weight 3 3%nat 4%nat (gc_weight 2 2%nat 4%nat (gc_weight 1 2%nat 3%nat
      (gc_weight 2 1%nat 3%nat (gc_weight 3 1%nat 2%nat
        (gc_run [GcVertex 1%nat; GcVertex 2%nat; GcVertex 3%nat; GcVertex 4%nat]))))).

  Lemma wf_fg : wf fg.
  Proof. unfold fg. repeat apply wf_gc_weight. apply wf_gc_run. Qed.

  Definition fg_result (r : outcome ZFlow.flow nat) : option (Z * list nat) :=
    match r with Maximum f cut => Some (ZFlow.value fg f 1%nat, cut) | _ => None end.

  Example fg_edmonds_karp : fg_result (ZFlow.edmonds_karp fg 1%nat 4%nat ZFlow.no_flow 10) = Some (5, [1%nat]).
  Proof. vm_compute. reflexivity. Qed.

  Example fg_ford_fulkerson : fg_result (ZFlow.ford_fulkerson fg 1%nat 4%nat ZFlow.no_flow 10) = Some (5, [1%nat]).
  Proof. vm_compute. reflexivity. Qed.

  (** Three rounds: with two, it stops, and the flow so far is worth [4]. *)
  Example fg_stopped :
    match ZFlow.edmonds_karp fg 1%nat 4%nat ZFlow.no_flow 2 with
    | Stopped f => Some (ZFlow.value fg f 1%nat) | _ => None end = Some 4.
  Proof. vm_compute. reflexivity. Qed.

  (** So no flow is worth more than [5]: from the laws, without listing the
      flows. *)
  Theorem fg_max h : ZFlow.N.feasible (NatView.vertices_of fg) (ZFlow.cap fg) 1%nat 4%nat h ->
    ZFlow.N.value (NatView.vertices_of fg) 1%nat h <= 5.
  Proof.
    intro Hh. pose proof (ZFlow.edmonds_karp_spec fg wf_fg 1%nat 4%nat ZFlow.no_flow 10) as H.
    pose proof fg_edmonds_karp as E. unfold fg_result in E.
    destruct (ZFlow.edmonds_karp fg 1%nat 4%nat ZFlow.no_flow 10) as [f cut | f |]; try discriminate.
    injection E as Ev _. destruct H as (Hf & _ & _ & _ & Hmax & _).
    rewrite (ZFlow.value_spec fg wf_fg 1%nat 4%nat f Hf) in Ev by solve_in.
    apply Z.leb_le. rewrite <- Ev. exact (Hmax h Hh).
  Qed.
End MaxFlow.

