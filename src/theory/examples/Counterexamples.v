(** * Counterexamples

    The laws speak of well-formed graphs ([wf]). The constructions never
    produce any other kind (every graph [gc_run] builds is well formed), but
    a model's representation can hold one: below, such graphs are written
    directly, and each breaks a law, so the law's [wf] hypothesis cannot be
    dropped. What breaks shows what the invariant is for:

    - [Arc], an arc to a non-vertex: an edge whose head is no vertex, and an
      edge that appears out of nowhere when its tail is added;
    - [Arc], a weight on a non-arc: a weight with no edge;
    - [Adj], an edge recorded only at its tail: [preds] misses it, and
      removing its head leaves it dangling, as removal finds the edges into
      a vertex through its predecessors.

    Then: one directed edge breaks symmetry, so the directed models are
    not [Undirected].

    Two sections show what [gequiv] does not say: that the lists a view
    returns are equal, or that the weights agree.

    The last two convert what is not well formed, an arc list and a matrix:
    the result need not be the same graph. *)

From Stdlib Require Import List Setoid.
Import ListNotations.
From Fungi.spec     Require Import Graph GraphCons GraphWeight GraphEquiv GraphUndirected.
From Fungi.model    Require ArcGraph Matrix.
From Fungi.impl     Require Import ListImpl.
From Fungi.algo.acyclic Require Import Cycle.
From Fungi.examples Require Import Examples.
Import ArcGraph NatGraph NatArcGraph.

(** ** An arc to a non-vertex *)

(** [1 -> 2], but [2] is no vertex. *)
Definition dangling : Arc := mkg [1] [(1, 2)] [].

Example dangling_not_wf : ~ wf dangling.
Proof.
  intros [Ha _]. destruct (Ha 1 2 (or_introl eq_refl)) as [_ H2]. revert H2. solve_not_in.
Qed.

Example dangling_edge : edge dangling 1 2 /\ ~ vertex dangling 2.
Proof. split; [apply in_edges; solve_in | solve_not_in]. Qed.

(** So [edge_vertex_r] (from [succs_closed]) needs [wf]. *)
Example edge_vertex_r_needs_wf : ~ (forall (g : Arc) u v, edge g u v -> vertex g v).
Proof. intro H. destruct dangling_edge as [He Hv]. exact (Hv (H _ _ _ He)). Qed.

(** [1 -> 2], and neither is a vertex: the arc is invisible, since an edge
    needs its tail to be a vertex. *)
Definition orphan : Arc := mkg [] [(1, 2)] [].

(** Adding the tail brings the hidden edge to light. *)
Example orphan_appears : ~ edge orphan 1 2 /\ edge (gc_vertex 1 orphan) 1 2.
Proof. split; [rewrite <- in_edges; solve_not_in | apply in_edges; solve_in]. Qed.

(** So [edge_gc_vertex] needs [wf]. *)
Example edge_gc_vertex_needs_wf :
  ~ (forall (g : Arc) v x y, edge (gc_vertex v g) x y <-> edge g x y).
Proof. intro H. destruct orphan_appears as [Hn Hy]. exact (Hn (proj1 (H _ _ _ _) Hy)). Qed.

(** ** A weight on a non-arc *)

Definition ghost : Arc := mkg [1; 2] [] [(1, 2, 5)].

Example ghost_weight : weight ghost 1 2 = Some 5 /\ ~ edge ghost 1 2.
Proof. split; [vm_compute; reflexivity | rewrite <- in_edges; solve_not_in]. Qed.

(** So [weight_edge] needs [wf]. *)
Example weight_edge_needs_wf :
  ~ (forall (g : Arc) u v w, weight g u v = Some w -> edge g u v).
Proof. intro H. destruct ghost_weight as [Hw Hn]. exact (Hn (H _ _ _ _ Hw)). Qed.

(** ** An edge recorded only at its tail *)

(** Both are vertices; [2] is in [1]'s successors, but [1] is not in [2]'s
    predecessors. *)
Definition one_sided : Adj :=
  [(1, mkadj [] [2] []); (2, mkadj [] [] [])].

(** [invb] decides [wf] for this model. *)
Example one_sided_not_wf : ~ wf one_sided.
Proof. intro H. apply NatGraph.invb_spec in H. vm_compute in H. discriminate. Qed.

Example one_sided_preds : edge one_sided 1 2 /\ vertex one_sided 2 /\ preds one_sided 2 = [].
Proof. split; [| split]; [apply in_edges; solve_in | solve_in | vm_compute; reflexivity]. Qed.

(** So [preds_spec] needs [wf]. *)
Example preds_spec_needs_wf :
  ~ (forall (g : Adj) u v, vertex g v -> (In u (preds g v) <-> edge g u v)).
Proof.
  intro H. destruct one_sided_preds as (He & Hv & _).
  pose proof (proj2 (H one_sided 1 2 Hv) He) as Hin. revert Hin. solve_not_in.
Qed.

(** Removing [2] looks for the edges into it among its predecessors, finds
    none, and leaves [1 -> 2] behind, pointing at a vertex that is gone. *)
Example one_sided_remove :
  edge (gr_vertex 2 one_sided) 1 2 /\ ~ vertex (gr_vertex 2 one_sided) 2.
Proof. split; [apply in_edges; solve_in | solve_not_in]. Qed.

(** So [edge_gr_vertex] and [wf_gr_vertex] need [wf]. *)
Example edge_gr_vertex_needs_wf :
  ~ (forall (g : Adj) v x y, edge (gr_vertex v g) x y -> y <> v).
Proof. intro H. exact (H _ _ _ _ (proj1 one_sided_remove) eq_refl). Qed.

(** ** Directed edges are not undirected *)

Definition pair_12 : Adj := gc_run [GcVertex 1; GcVertex 2; GcEdge 1 2].

Example pair_12_edge : edge pair_12 1 2 /\ ~ edge pair_12 2 1.
Proof. split; [apply in_edges; solve_in | rewrite <- in_edges; solve_not_in]. Qed.

(** [gc_edge] does not keep a graph undirected: [gc_uedge] does. *)
Example gc_edge_breaks_undirected : ~ undirected pair_12.
Proof. intro Hs. destruct pair_12_edge as [He Hn]. exact (Hn (Hs _ _ He)). Qed.

(** Nor does [gr_edge]: it removes one arc of the pair. [gr_uedge] removes
    both. *)
Example gr_edge_breaks_undirected :
  undirected adj_triangle /\ ~ undirected (gr_edge 1 2 adj_triangle).
Proof.
  split; [exact adj_triangle_undirected |]. intro Hs.
  assert (He : edge (gr_edge 1 2 adj_triangle) 2 1) by (apply in_edges; solve_in).
  apply Hs, in_edges in He. revert He. solve_not_in.
Qed.

(** So the directed models are not [Undirected]: a well-formed graph of
    theirs can have a one-way edge. *)
Example adj_not_undirected : ~ Undirected nat Adj.
Proof.
  intro H. destruct pair_12_edge as [He Hn].
  exact (Hn (edge_sym pair_12 1 2 (wf_gc_run _) He)).
Qed.

(** ** Equivalent is not equal *)

(** The models remove [2] from the diamond to equivalent graphs... *)
Example remove_equiv : gequiv (gr_vertex 2 arc_diamond) (gr_vertex 2 adj_diamond).
Proof. apply gequiv_gr_vertex; [exact wf_arc_diamond | exact wf_adj_diamond | exact diamond_equiv]. Qed.

(** ...that list their edges in different orders. *)
Example remove_edges_differ :
  edges (gr_vertex 2 arc_diamond) = [(3, 4); (1, 3)] /\
  edges (gr_vertex 2 adj_diamond) = [(1, 3); (3, 4)].
Proof. split; vm_compute; reflexivity. Qed.

(** Within one model, too: adding vertices in another order gives an
    equivalent graph ([vertex_order]) but a different value. *)
Example vertex_order_values :
  (gc_run [GcVertex 1; GcVertex 2] : Arc) <> gc_run [GcVertex 2; GcVertex 1].
Proof. vm_compute. discriminate. Qed.

(** ** Equivalent is not equally weighted *)

Definition pair  : Adj := gc_run [GcVertex 1; GcVertex 2].
Definition road5 : Adj := gc_weight 5 1 2 pair.
Definition road7 : Adj := gc_weight 7 1 2 pair.

(** The same vertices and edges... *)
Example roads_gequiv : gequiv road5 road7.
Proof.
  assert (W : wf pair) by apply wf_gc_run. unfold road5, road7. split.
  - intro x. rewrite !(vertex_gc_weight pair) by exact W. reflexivity.
  - intros x y. rewrite !(edge_gc_weight pair) by exact W. reflexivity.
Qed.

(** ...but not the same weights: [wequiv] is stronger than [gequiv]. *)
Example roads_not_wequiv : ~ wequiv road5 road7.
Proof.
  intros [_ Hw]. assert (He : edge road5 1 2) by (apply in_edges; solve_in).
  specialize (Hw 1 2 He). vm_compute in Hw. discriminate.
Qed.

(** ** Converting a graph that is not well formed

    [dangling] has an arc to [2], which is no vertex. Adjacency sets cannot
    hold it, so [arc_to_adj] drops it: without [wf], a converted graph need
    not be the same graph. *)
Example dangling_convert : edges (NatAdjArc.arc_to_adj dangling) = [].
Proof. vm_compute. reflexivity. Qed.

Example dangling_not_wequiv : ~ wequiv dangling (NatAdjArc.arc_to_adj dangling).
Proof.
  intros [[_ He] _].
  assert (Hin : In (1, 2) (edges (NatAdjArc.arc_to_adj dangling))).
  { apply in_edges, He. exact (proj1 dangling_edge). }
  revert Hin. solve_not_in.
Qed.

(** ** Converting a matrix with a vertex twice

    A matrix is well formed when it has no vertex twice. [to_matrix] never
    gives one that does, but [make] takes any list of vertices. *)

Section Matrix.
  Import Matrix NatMatrixView NatMatrices.

  (** Vertex [1] has the indexes 0 and 2, and the two rows disagree: only the
      last has the edge to [2].

<<
                1        2          1
      1      NoEdge   NoEdge     NoEdge
      2      NoEdge   NoEdge     NoEdge
      1      NoEdge   Edge 5     NoEdge
>>
*)
  Definition doubled : NatMatrix.t nat nat :=
    NatMatrix.mapi
      (fun i j _ => match i, j with 2, 1 => Edge (Some 5) | _, _ => NoEdge end)
      (NatMatrix.make [1; 2; 1] (fun _ _ => @NoEdge nat)).

  Example doubled_not_wf : ~ wf doubled.
  Proof.
    intro H. change (NoDup [1; 2; 1]) in H. inversion H as [| x l Hn _]. apply Hn. solve_in.
  Qed.

  (** Looking up [1 -> 2] finds the first row of [1], so there is no edge;
      converting goes through every row, so the graph has one. *)
  Example doubled_edge : ~ edge doubled 1 2 /\ edge (matrix_to_adj doubled) 1 2.
  Proof. split; [rewrite <- in_edges; solve_not_in | apply in_edges; solve_in]. Qed.

  (** So [of_matrix_equiv] needs [wf]. *)
  Example of_matrix_equiv_needs_wf :
    ~ (forall m : NatMatrix.t nat nat, wequiv m (matrix_to_adj m)).
  Proof.
    intro H. destruct doubled_edge as [Hn Hy]. destruct (H doubled) as [[_ He] _].
    exact (Hn (proj2 (He 1 2) Hy)).
  Qed.
End Matrix.

(** ** Cycles: the kind of graph matters

    The arcs do not say whether a graph is directed or undirected, so
    [find_cycle] has to be told, and told correctly. *)
Section Cycles.
  Import NatSearch.

  (** The undirected edge [1 - 2] is a tree. Searched as a directed graph, it
      has a cycle, [1 -> 2 -> 1] ([undirected_one_way]). *)
  Example one_edge_one_way :
    find_cycle TwoWay one_edge = None /\ find_cycle OneWay one_edge = Some [1; 2].
  Proof. split; vm_compute; reflexivity. Qed.

  (** A directed graph searched as an undirected one can hide a cycle. Here it is
      [1 -> 3 -> 2 -> 1]:
<<
            1 <--> 2
              \    ^
               v  /
                3
>>
      The search goes from [1] to [2], passes over [2 -> 1] as the edge that it
      came along, and is done with [2] before it gets to [3]. *)
  Definition hidden : Arc :=
    gc_run [GcVertex 3; GcVertex 2; GcVertex 1;
            GcEdge 1 3; GcEdge 3 2; GcEdge 2 1; GcEdge 1 2].

  Example hidden_not_found : find_cycle TwoWay hidden = None.
  Proof. vm_compute. reflexivity. Qed.

  Example hidden_cycle : cycle TwoWay hidden [1; 3; 2].
  Proof.
    split; [| split].
    - repeat split; solve_in.
    - repeat constructor; solve_not_in.
    - discriminate.
  Qed.

  (** So [find_cycle_complete] needs [undirected]. *)
  Example find_cycle_complete_needs_undirected :
    ~ (forall g : Arc, wf g -> find_cycle TwoWay g = None -> acyclic TwoWay g).
  Proof.
    intro H. exact (H hidden (wf_gc_run _) hidden_not_found [1; 3; 2] hidden_cycle).
  Qed.
End Cycles.
