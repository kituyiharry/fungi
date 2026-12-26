(** * What each algorithm is proved to do, in one place

    Each algorithm has a few theorems that say what it does; the rest of the
    theory proves them. This file states those few again, over the graphs of
    impl/ListImpl.v (natural numbers for the vertices, lists for the sets and
    the maps, integers for the weights of the paths and the flows), so that
    they can be read without the functors and sections around them, and in
    one place.

    Each is proved by the theorem it restates, named in its proof: if that
    theorem changes, this file stops building, so what it says stays true.
    The theorems themselves hold for every graph with a lawful view, not only
    these.

    Throughout, [NatView.inv g] says that [g] is a graph built by the
    operations of the model, and [W] is the type of the weights, for the
    algorithms that ignore them. *)

From Stdlib Require Import List ZArith.
From Fungi.impl Require Import ListImpl.

(* the spec's classes for the directed and the undirected view, with their
   weights (View.v) *)
Import NatCycles.I NatUndirectedCliques.I ZPaths.I NatPrim.VE.I.

(** ** Cycles (algo/acyclic) *)

(** [find_cycle] finds a cycle, or there is none. *)
Example find_cycle_finds_one {W : Type} (g : NatView.graph W) c :
  NatView.inv g -> NatCycles.find_cycle g = Some c -> Cycle.cycle NatView.kind g c.
Proof. exact (NatCycles.find_cycle_sound g c). Qed.

Example find_cycle_none_means_acyclic {W : Type} (g : NatView.graph W) :
  NatView.inv g -> NatCycles.find_cycle g = None -> Cycle.acyclic NatView.kind g.
Proof. exact (NatCycles.find_cycle_complete g). Qed.

(** ** Topological sorting (algo/toposort) *)

(** [toposort] gives an order exactly when the graph has no cycle, and the
    order puts each edge's tail before its head. *)
Example toposort_sorts_exactly_dags {W : Type} (g : NatView.graph W) :
  NatView.inv g -> (exists l, NatTopo.toposort g = TopoSort.Sorted l) <-> Cycle.acyclic View.OneWay g.
Proof. exact (NatTopo.toposort_spec g). Qed.

Example toposort_order {W : Type} (g : NatView.graph W) l :
  NatView.inv g -> NatTopo.toposort g = TopoSort.Sorted l -> TopoSort.topo_order g l.
Proof. exact (NatTopo.toposort_sorted g l). Qed.

(** ** Maximal cliques (algo/clique) *)

(** Bron-Kerbosch lists maximal cliques, and every maximal clique, up to
    the order of its vertices. *)
Example cliques_are_maximal {W : Type} (g : NatUndirectedView.graph W) c :
  NatUndirectedView.inv g -> In c (NatUndirectedCliques.cliques g) -> Clique.maximal g c.
Proof. exact (NatUndirectedCliques.cliques_sound g c). Qed.

Example cliques_are_all_there {W : Type} (g : NatUndirectedView.graph W) k :
  NatUndirectedView.inv g -> Clique.maximal g k ->
  exists c, In c (NatUndirectedCliques.cliques g) /\ Clique.same c k.
Proof. exact (NatUndirectedCliques.cliques_complete g k). Qed.

(** ** Eulerian trails (algo/euler) *)

Section Trails.
(* the equality of the vertices that the trails are stated with (Euler.v) *)
#[local] Existing Instance NatTrails.eq_dec.

(** Hierholzer's algorithm finds a trail through every edge once, or there
    is none. *)
Example trail_of_finds_one {W : Type} (g : NatView.graph W) w :
  NatView.inv g -> NatTrails.trail_of g = Some w -> Euler.trail NatView.kind g w.
Proof. exact (NatTrails.trail_of_sound g w). Qed.

Example trail_of_none_means_none {W : Type} (g : NatView.graph W) :
  NatView.inv g -> NatTrails.trail_of g = None -> ~ Euler.eulerian NatView.kind g.
Proof. exact (NatTrails.trail_of_complete g). Qed.
End Trails.

(** ** Strongly connected components (algo/scc) *)

(** Tarjan's algorithm and Kosaraju's both give the strongly connected
    components: the classes of vertices that reach each other. *)
Example tarjan_gives_the_components {W : Type} (g : NatView.graph W) :
  NatView.inv g -> Strong.components g (NatComponents.tarjan g).
Proof. exact (NatComponents.tarjan_spec g). Qed.

Example kosaraju_gives_the_components {W : Type} (g : NatView.graph W) :
  NatView.inv g -> Strong.components g (NatComponents.kosaraju g).
Proof. exact (NatComponents.kosaraju_spec g). Qed.

(** Which is to say: two vertices are in the same component exactly when
    each is reachable from the other. *)
Example components_reach_each_other {W : Type} (g : NatView.graph W) x y :
  NatView.inv g -> In x (NatView.vertices_of g) ->
  Strong.same_comp (NatComponents.tarjan g) x y <->
  GraphPath.reachable g (x :: nil) y /\ GraphPath.reachable g (y :: nil) x.
Proof.
  intros Hg Hx. rewrite <- Strong.strong_reachable.
  exact (Strong.components_spec g _ x y (NatComponents.tarjan_spec g Hg) Hx).
Qed.

(** ** Traversals (algo/traverse) *)

(** A breadth-first traversal visits exactly what can be reached from where
    it starts. *)
Example bfs_visits_what_is_reachable {W : Type} (g : NatView.graph W) starts v :
  NatView.inv g -> incl starts (NatView.vertices_of g) ->
  In v (NatBfs.order g starts) <-> GraphPath.reachable g starts v.
Proof. intros Hg Hs. exact (NatBfs.order_spec g starts Hg Hs v). Qed.

(** ** Minimum spanning trees (algo/span) *)

(** Kruskal's algorithm gives a minimum spanning forest of the graph's
    edges; Prim's, from [s], a minimum spanning tree of the part of an
    undirected graph that [s] is in. *)
Example kruskal_is_minimum (g : NatView.graph nat) :
  NatView.inv g -> NatKruskal.MF.msf (NatKruskal.wedges_of g) (NatKruskal.kruskal g).
Proof. exact (NatKruskal.kruskal_msf g). Qed.

Example prim_is_minimum (g : NatUndirectedView.graph nat) s :
  NatUndirectedView.inv g -> In s (NatUndirectedView.vertices_of g) ->
  NatPrim.MF.msf (@Forest.component _ _ NatPrim.vdec (NatPrim.wedges_of g) s) (NatPrim.prim g s).
Proof. intros Hg Hs. exact (NatPrim.prim_msf g Hg s Hs eq_refl). Qed.

(** The part that [s] is in: when every edge has a weight, the edges that
    leave a vertex reachable from [s]. *)
Example prim_component_is_reachable (g : NatUndirectedView.graph nat) s e :
  NatUndirectedView.inv g -> GraphWeight.all_weighted g ->
  In e (@Forest.component _ _ NatPrim.vdec (NatPrim.wedges_of g) s) <->
  In e (NatPrim.wedges_of g) /\ GraphPath.reachable g (s :: nil) (Forest.src e).
Proof. intros Hg. exact (NatPrim.component_reachable g Hg s eq_refl e). Qed.

(** ** Matchings (algo/matching, algo/flow/FlowMatching.v) *)

(** Hall's theorem: the vertices [ls] can all be matched exactly when every
    set of them has at least as many neighbours. The search proves it, by
    finding the matching or the set that has too few. *)
Example hall {W : Type} (g : NatView.graph W) ls :
  NatView.inv g ->
  Bipartite.hall_condition g ls <-> exists ms, Bipartite.matching g ms /\ Bipartite.saturates ms ls.
Proof. exact (NatHall.hall_theorem g ls). Qed.

(** The Gale-Shapley algorithm gives a stable matching. *)
Example gale_shapley_is_stable (g : NatView.graph nat) ps accs :
  NatView.inv g -> NatStable.wstable g ps accs (NatStable.stable g ps accs).
Proof. exact (NatStable.stable_spec g ps accs). Qed.

(** ** Shortest paths (algo/path) *)

(** Dijkstra's algorithm, when it runs (no weight is below zero), gives
    shortest walks, and one to every vertex that has a walk from [s]: when
    every edge has a weight, to every vertex reachable from [s]. *)
Example dijkstra_paths_are_shortest (g : NatView.graph Z) s r t q c :
  NatView.inv g -> ZPaths.dijkstra g s = inl r -> ZPaths.path r t = Some (q, c) ->
  ZPaths.DL.WK.shortest (NatView.weight_of g) s t q c.
Proof. intros Hg. exact (ZPaths.dijkstra_path g Hg s r t q c). Qed.

Example dijkstra_reaches_what_it_can (g : NatView.graph Z) s r t :
  NatView.inv g -> ZPaths.dijkstra g s = inl r ->
  (exists q c, ZPaths.path r t = Some (q, c)) <->
  (exists q c, ZPaths.DL.WK.walk (NatView.weight_of g) s t q c).
Proof. intros Hg. exact (ZPaths.dijkstra_reach g Hg s r t). Qed.

Example dijkstra_reaches_what_is_reachable (g : NatView.graph Z) s r t :
  NatView.inv g -> GraphWeight.all_weighted g -> ZPaths.dijkstra g s = inl r ->
  (exists q c, ZPaths.path r t = Some (q, c)) <-> GraphPath.reachable g (s :: nil) t.
Proof. intros Hg. exact (ZPaths.dijkstra_reachable g Hg s r t). Qed.

(** Bellman-Ford fails exactly when a closed walk of negative cost can be
    reached from [s]. *)
Example bellman_ford_fails_on_negative_cycles (g : NatView.graph Z) s :
  NatView.inv g ->
  ZPaths.DL.WK.neg_cycle (NatView.weight_of g) s <-> exists c, ZPaths.bellman_ford g s = inr c.
Proof. intros Hg. exact (ZPaths.bellman_ford_neg_iff g Hg s). Qed.

(** Johnson's algorithm gives shortest walks between every two vertices,
    the same distances as Floyd-Warshall. *)
Example johnson_paths_are_shortest (g : NatView.graph Z) tb s t q c :
  NatView.inv g -> ZAllPaths.johnson g = inl tb -> ZAllPaths.path tb s t = Some (q, c) ->
  ZAllPaths.FL.WK.shortest (NatView.weight_of g) s t q c.
Proof. intros Hg. exact (ZAllPaths.johnson_path g Hg tb s t q c). Qed.

Example johnson_agrees_with_floyd_warshall (g : NatView.graph Z) tb1 tb2 s t :
  NatView.inv g -> ZAllPaths.floyd_warshall g = inl tb1 -> ZAllPaths.johnson g = inl tb2 ->
  ZAllPaths.distance tb1 s t = ZAllPaths.distance tb2 s t.
Proof. intros Hg. exact (ZAllPaths.agree g Hg tb1 tb2 s t). Qed.

(** ** Path problems over a semiring (algo/path/Algebraic.v) *)

(** One algorithm, over booleans, finds what can be reached: with every edge
    [true], its closure from [s] is [true] at [t] exactly when [t] is
    reachable from [s]. *)
Example closure_is_reachability {W : Type} (g : NatView.graph W) s t :
  NatView.inv g ->
  NatReach.get (NatReach.closure (fun _ => true) g s) t = true <-> GraphPath.reachable g (s :: nil) t.
Proof. exact (NatReach.closure_reachable g s t). Qed.

(** Over [min] and [+], the closure is [Some d] at [t] exactly when some walk
    from [s] to [t] weighs [d], and none weighs less. *)
Example closure_is_shortest (g : NatView.graph nat) s t d :
  NatView.inv g ->
  NatShortest.get (NatShortest.closure (fun w => w) g s) t = Some d <->
  (exists j p, NatShortest.walk_of (fun w => w) g s t j p /\ NatShortest.wval (fun w => w) g p = Some d) /\
  (forall j p d', NatShortest.walk_of (fun w => w) g s t j p -> NatShortest.wval (fun w => w) g p = Some d' -> d <= d').
Proof. exact (NatShortest.closure_shortest g s t d). Qed.

(** ** Maximum flows (algo/flow) *)

(** When Dinitz's algorithm gives [Maximum f' cut], [f'] is a flow from [s]
    to [t], no flow is worth more, and [cut] is a cut whose capacity is the
    value of [f']: the max-flow min-cut theorem. Edmonds-Karp and
    Ford-Fulkerson give the same ([ZFlow.edmonds_karp_spec],
    [ZFlow.ford_fulkerson_spec]). *)
Example dinitz_finds_a_maximum_flow (g : NatView.graph Z) s t f fuel f' cut :
  NatView.inv g -> ZFlow.dinitz g s t f fuel = Augmenting.Maximum f' cut ->
  ZFlow.N.feasible (NatView.vertices_of g) (ZFlow.cap g) s t (ZFlow.flow_of f') /\
  (forall h, ZFlow.N.feasible (NatView.vertices_of g) (ZFlow.cap g) s t h ->
     (ZFlow.N.value (NatView.vertices_of g) s h <=? ZFlow.N.value (NatView.vertices_of g) s (ZFlow.flow_of f'))%Z = true) /\
  ZFlow.N.value (NatView.vertices_of g) s (ZFlow.flow_of f')
    = ZFlow.N.cut_cap (NatView.vertices_of g) (ZFlow.cap g) (ZFlow.AL.in_cut cut).
Proof.
  intros Hg E. pose proof (ZFlow.dinitz_spec g Hg s t f fuel) as H. rewrite E in H.
  destruct H as (Hf & _ & _ & Hcap & Hmax & _). exact (conj Hf (conj Hmax Hcap)).
Qed.

(** With as many phases as vertices, Dinitz's algorithm always finishes:
    it never runs out of phases. *)
Example dinitz_finishes (g : NatView.graph Z) s t f fuel :
  NatView.inv g -> length (NatView.vertices_of g) <= fuel -> Augmenting.finished (ZFlow.dinitz g s t f fuel).
Proof. intros Hg. exact (ZFlow.dinitz_total g Hg s t f fuel). Qed.

(** With integer capacities, Ford-Fulkerson finishes too, within one round
    more than the capacity out of [s], less the value of the flow it starts
    from. *)
Example ford_fulkerson_finishes (g : NatView.graph Z) s t f fuel :
  NatView.inv g ->
  (ZFlow.N.cut_cap (NatView.vertices_of g) (ZFlow.cap g) (ZFlow.AL.in_cut (s :: nil))
     - ZFlow.N.value (NatView.vertices_of g) s (ZFlow.flow_of f) < Z.of_nat fuel)%Z ->
  Augmenting.finished (ZFlow.ford_fulkerson g s t f fuel).
Proof. exact (ZFlow_ford_fulkerson_total g s t f fuel). Qed.
