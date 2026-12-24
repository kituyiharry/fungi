(** * Walks and reachability

    How to get from one vertex to another along edges, for any representation
    of a graph: it uses only [edge]. Algorithms say what they find in these
    terms: a traversal visits what is [reachable] (Traversal.v), and a cycle
    is a [walk] back to where it started (Cycle.v).

    - [walk g u l]: from [u], along an edge to each vertex of [l] in turn.
    - [reachable g starts v]: [v] is one of [starts], or can be reached from
      one of them along edges.
    - [walkb g u l]: [walk] as a [bool] ([walkb_spec]).

    These agree with each other, and with Rocq's closures of the edge relation
    ([Relation_Operators]):
    - [reaches_walk]: [clos_trans (edge g) u v], in one step or more, is a walk
      from [u] that ends at [v];
    - [reachable_rt]: [reachable g starts v] is [clos_refl_trans (edge g) s v],
      in zero steps or more, from some start [s];
    - [reachable_walk]: [reachable g starts v] is: [v] is a start, or a walk
      from a start ends at [v].

    What can be reached depends on the edges and nothing else: [walk_mono],
    [reachable_mono], and [walk_gequiv] and [reachable_gequiv] for the same
    graph in two representations.

    From one start, [reachable_one] says that [reachable g [x] y] is
    [clos_refl_trans (edge g) x y], what Strong.v calls [reaches]; it is
    transitive ([reachable_trans]), and symmetric when the edges go both ways
    ([reachable_sym]).

    [SGraph vs r] is the graph with the vertices [vs] and, from each, the
    successors [r]: a graph given by a successor function, as the flow
    algorithms have their residual graphs. Their own words for walks and
    reaching are these ones over it: [rreach_reachable] (Augmenting.v) and
    [rwalk_walk] (Layers.v). The other algorithms with notions of their own
    say how they meet these: [reaches_reachable] (Strong.v),
    [walk_to_reachable] (Walks.v), [conn_reachable] (Edges.v). *)

From Stdlib Require Import List Relation_Operators.
Import ListNotations.
From Fungi.spec Require Import Graph GraphEquiv.

(** ** Definitions *)

Section Defs.
  Context {V G : Type} `{GraphOps V G}.

  (** [walk g u l]: there is an edge from [u] to the first vertex of [l], and
      from each vertex of [l] to the next. *)
  Fixpoint walk (g : G) (u : V) (l : list V) : Prop :=
    match l with
    | []     => True
    | v :: l => edge g u v /\ walk g v l
    end.

  (** [reachable g starts v]: [v] is one of [starts], or there is an edge to it
      from a vertex that is reachable. *)
  Inductive reachable (g : G) (starts : list V) : V -> Prop :=
  | reach_start v   : In v starts -> reachable g starts v
  | reach_edge  u v : reachable g starts u -> edge g u v -> reachable g starts v.
End Defs.

(** ** Walks *)

Section Walk.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (g : G) (u v : V) (l : list V).

  (** A walk through [v] is a walk to [v], then one from it. *)
  Lemma walk_split g u l1 v l2 :
    walk g u (l1 ++ v :: l2) <-> walk g u (l1 ++ [v]) /\ walk g v l2.
  Proof.
    revert u. induction l1 as [| x l1 IH]; intro u; cbn; [tauto |].
    rewrite IH. tauto.
  Qed.
End Walk.

(** ** Checking a walk *)

Section Check.
  Context {V G : Type} {dec : DecEq V} `{GraphOps V G}.

  Fixpoint walkb (g : G) (u : V) (l : list V) : bool :=
    match l with
    | []     => true
    | v :: l => (if in_dec dec_eq u (vertices g) then true else false)
                && (if in_dec dec_eq v (succs g u) then true else false) && walkb g v l
    end.

  Lemma walkb_spec g u l : walkb g u l = true <-> walk g u l.
  Proof.
    revert u. induction l as [| v l IH]; intro u; cbn; [tauto |].
    rewrite !Bool.andb_true_iff, IH. unfold edge, vertex.
    destruct (in_dec dec_eq u (vertices g)), (in_dec dec_eq v (succs g u)); intuition discriminate.
  Qed.
End Check.

(** ** Walks, reachability and the closures of [edge] *)

Section Closure.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (g : G) (u v s : V) (l starts : list V).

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

  (** A walk from a vertex that can be reached ends at one that can. *)
  Lemma walk_reachable g starts u l v :
    reachable g starts u -> walk g u (l ++ [v]) -> reachable g starts v.
  Proof.
    revert u. induction l as [| x l IH]; intros u Hu [He Hw].
    - exact (reach_edge _ _ _ _ Hu He).
    - exact (IH x (reach_edge _ _ _ _ Hu He) Hw).
  Qed.

  (** [clos_refl_trans] is "in zero steps or more". *)
  Theorem reachable_rt g starts v :
    reachable g starts v <-> exists s, In s starts /\ clos_refl_trans V (edge g) s v.
  Proof.
    split.
    - induction 1 as [v Hv | u v _ (s & Hs & Hr) He].
      + exists v. split; [exact Hv | apply rt_refl].
      + exists s. split; [exact Hs |]. apply rt_trans with u; [exact Hr | apply rt_step, He].
    - intros (s & Hs & Hr).
      assert (K : forall x y, clos_refl_trans V (edge g) x y ->
                  reachable g starts x -> reachable g starts y).
      { induction 1 as [x y He | x | x y z _ IH1 _ IH2]; auto.
        intro Hx. exact (reach_edge _ _ _ _ Hx He). }
      exact (K s v Hr (reach_start _ _ _ Hs)).
  Qed.

  Theorem reachable_walk g starts v :
    reachable g starts v <-> In v starts \/ exists s l, In s starts /\ walk g s (l ++ [v]).
  Proof.
    split.
    - induction 1 as [v Hv | u v _ [Hu | (s & l & Hs & Hw)] He].
      + left. exact Hv.
      + right. exists u, []. cbn. auto.
      + right. exists s, (l ++ [u]). split; [exact Hs |].
        rewrite <- app_assoc. cbn. apply walk_split. cbn. auto.
    - intros [Hv | (s & l & Hs & Hw)]; [now apply reach_start |].
      exact (walk_reachable g starts s l v (reach_start _ _ _ Hs) Hw).
  Qed.
End Closure.

(** ** The edges decide, and nothing else does *)

Section Mono.
  Context {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}.

  Lemma walk_mono (g1 : G1) (g2 : G2) u l :
    (forall x y, edge g1 x y -> edge g2 x y) -> walk g1 u l -> walk g2 u l.
  Proof.
    intro He. revert u. induction l as [| v l IH]; intros u; cbn; [auto |].
    intros [H1 H2]. split; [apply He, H1 | apply IH, H2].
  Qed.

  (** More edges, or more start vertices, reach no fewer vertices. *)
  Lemma reachable_mono (g1 : G1) (g2 : G2) starts1 starts2 v :
    (forall x y, edge g1 x y -> edge g2 x y) -> incl starts1 starts2 ->
    reachable g1 starts1 v -> reachable g2 starts2 v.
  Proof.
    intros He Hs. induction 1 as [v Hv | u v _ IH Huv].
    - apply reach_start, Hs, Hv.
    - exact (reach_edge _ _ _ _ IH (He _ _ Huv)).
  Qed.
End Mono.

(** The same graph in two representations has the same walks... *)
Theorem walk_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
    (g1 : G1) (g2 : G2) u l : gequiv g1 g2 -> walk g1 u l <-> walk g2 u l.
Proof. intros [_ He]. split; apply walk_mono; intros x y; apply He. Qed.

(** ...and the same vertices can be reached in both. *)
Theorem reachable_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
    (g1 : G1) (g2 : G2) starts v : gequiv g1 g2 -> reachable g1 starts v <-> reachable g2 starts v.
Proof.
  intros [_ He]. split; apply reachable_mono; try (intros x y; apply He); apply incl_refl.
Qed.

(** ** From one vertex *)

Section One.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (g : G) (x y z : V).

  (** From one start, [reachable] is [clos_refl_trans] of [edge]. *)
  Lemma reachable_one g x y : reachable g [x] y <-> clos_refl_trans V (edge g) x y.
  Proof.
    rewrite reachable_rt. split.
    - intros (s & [E | []] & Hr). subst s. exact Hr.
    - intro Hr. exists x. split; [left; reflexivity | exact Hr].
  Qed.

  Lemma reachable_trans g x y z : reachable g [x] y -> reachable g [y] z -> reachable g [x] z.
  Proof. rewrite !reachable_one. apply rt_trans. Qed.

  (** When every edge goes both ways, so does reaching. *)
  Lemma reachable_sym g x y : (forall u v, edge g u v -> edge g v u) ->
    reachable g [x] y -> reachable g [y] x.
  Proof.
    intro Hs. rewrite !reachable_one. induction 1 as [u v He | u | u v w _ IH1 _ IH2].
    - apply rt_step, Hs, He.
    - apply rt_refl.
    - exact (rt_trans _ _ _ _ _ IH2 IH1).
  Qed.
End One.

(** ** A graph given by its successors *)

(** [SGraph vs r]: the vertices [vs], and an edge from each [u] of them to
    each vertex of [r u]. *)
Record sgraph (V : Type) : Type := SGraph { svs : list V; ssu : V -> list V }.
Arguments SGraph {V} svs ssu.
Arguments svs {V} s.
Arguments ssu {V} s _.

#[export] Instance sgraph_ops {V : Type} : GraphOps V (sgraph V) := { vertices := svs; succs := ssu }.

(** It is a graph when its vertices are there once each, and so are the
    successors of each, which are among the vertices. *)
#[export] Instance sgraph_wf {V : Type} : GraphWf (sgraph V) :=
  fun g => NoDup (svs g) /\ forall u, In u (svs g) -> NoDup (ssu g u) /\ forall v, In v (ssu g u) -> In v (svs g).

#[export] Instance sgraph_laws {V : Type} : GraphLaws V (sgraph V).
Proof.
  constructor.
  - intros g [H _]. exact H.
  - intros g u [_ H] Hu. exact (proj1 (H u Hu)).
  - intros g u v [_ H] Hu Hv. exact (proj2 (H u Hu) v Hv).
Qed.

Lemma edge_sgraph {V : Type} (vs : list V) (r : V -> list V) u v :
  edge (SGraph vs r) u v <-> In u vs /\ In v (r u).
Proof. reflexivity. Qed.
