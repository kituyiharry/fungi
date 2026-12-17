(** * The adjacency-set graph

    A map from each vertex to its predecessor set, its successor set and the
    weights of its outgoing edges:

<<
      u  |->  { inc : { v | v -> u }
                out : { v | u -> v }
                edg : v |-> weight of u -> v }
>>

    Storing [inc] makes [preds] as cheap as [succs]; the invariant [inv]
    keeps the two consistent. [Make] is a functor over the set and the map,
    specified by [SetSig] and [MapSig]; the vertices are the set's elements
    and the map's keys. Its proofs hold for every implementation of them:
    - OCaml: extracted as [Fungi.Adjgraph] (see src/extract). The
      interfaces extract to subsets of OCaml's [Set.S] and [Map.S], so
      [Adjgraph.Make (Set.Make (String)) (Map.Make (String))] works as it
      is. Those are trusted to meet the specs, which they do when the
      vertex [compare] is a total order whose equality is [=].
    - Rocq: [ListImpl] implements the specs with lists, so they are
      consistent (their axioms have a model). *)

From   Stdlib Require Import List Bool Setoid.
Import ListNotations.
From   Fungi.spec Require Import Graph GraphCons GraphWeight.

(** ** Interfaces

    Named after OCaml's [Set.S] and [Map.S], so that OCaml's sets and maps
    are implementations of them. *)

(** Finite sets of [elt]. *)
Module Type SetSig.
  (** The elements: the graph's vertices. *)
  Parameter elt : Type.
  (** A set. *)
  Parameter t   : Type.

  (** The set with no elements. *)
  Parameter empty      : t.
  (** [add x s]: [s] with [x]. *)
  Parameter add        : elt -> t -> t.
  (** [remove x s]: [s] without [x]. *)
  Parameter remove     : elt -> t -> t.
  (** [mem x s]: whether [x] is in [s]. *)
  Parameter mem        : elt -> t -> bool.
  (** The elements, each once. Their order is the order in which the graph
      lists successors and predecessors. *)
  Parameter elements   : t -> list elt.

  Axiom mem_empty      : forall x, mem x empty = false.
  Axiom mem_add        : forall x y s, mem x (add y s) = true <-> x = y \/ mem x s = true.
  Axiom mem_remove     : forall x y s, mem x (remove y s) = true <-> x <> y /\ mem x s = true.
  Axiom elements_spec  : forall x s, In x (elements s) <-> mem x s = true.
  Axiom elements_nodup : forall s, NoDup (elements s).
End SetSig.

(** Finite maps from [key], polymorphic in the value type. *)
Module Type MapSig.
  (** The keys: the graph's vertices. *)
  Parameter key : Type.
  (** A map from [key] to the type it is given. *)
  Parameter t   : Type -> Type.

  (** The map with no bindings. *)
  Parameter empty       : forall {A : Type}, t A.
  (** [add k v m]: [m] with [k] bound to [v], replacing any binding of [k]. *)
  Parameter add         : forall {A : Type}, key -> A -> t A -> t A.
  (** [remove k m]: [m] without the binding of [k]. *)
  Parameter remove      : forall {A : Type}, key -> t A -> t A.
  (** [find_opt k m]: what [k] is bound to in [m]; [None] if nothing. *)
  Parameter find_opt    : forall {A : Type}, key -> t A -> option A.
  (** The bindings, one for each key. Their order is the order in which the
      graph lists vertices. *)
  Parameter bindings    : forall {A : Type}, t A -> list (key * A).

  Axiom find_empty      : forall A k, find_opt k (@empty A) = None.
  Axiom find_add_eq     : forall A k (v : A) m, find_opt k (add k v m) = Some v.
  Axiom find_add_neq    : forall A k k' (v : A) m, k <> k' -> find_opt k (add k' v m) = find_opt k m.
  Axiom find_remove_eq  : forall A k (m : t A), find_opt k (remove k m) = None.
  Axiom find_remove_neq : forall A k k' (m : t A), k <> k' -> find_opt k (remove k' m) = find_opt k m.
  Axiom bindings_spec   : forall A k (v : A) m, In (k, v) (bindings m) <-> find_opt k m = Some v.
  Axiom bindings_nodup  : forall A (m : t A), NoDup (map fst (bindings m)).
End MapSig.

(** ** The representation *)

(** The graph over a set [S] of vertices and a map [M] from them. Build one
    from [empty] with [add_vertex], [add_edge], [add_weight],
    [remove_vertex] and [remove_edge]; these keep the invariant [inv], so
    every graph built this way satisfies the spec's laws, as proved in the Rocq model.

    [S] and [M] must agree on which vertices are equal. In Rocq they always
    do: [SetSig] and [MapSig] both specify their operations by [=]. OCaml
    checks only their types, so it accepts a set and a map built from
    different [compare] functions, such as a case-sensitive set with a
    case-insensitive map. One of them then breaks its specification, and the
    proofs no longer apply: [M] decides which vertices exist, [S] decides
    which neighbours are the same, and removing a vertex can leave edges to
    it or drop edges to another. [invb] does not reliably detect this. In
    OCaml, [Ordgraph.Make_ord] rules it out by building both from one
    [compare].

    Usage, from OCaml:
[[
      (* the usual way: one order, and only the safe operations *)
      module Net = Ordgraph.Make_ord (String)

      (* with a set and a map of your own, which must use the same order *)
      module Own = Adjgraph.Make (Set.Make (String)) (Map.Make (String))

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let w = Net.weight_of g "a" "b"  (* Some 3 *)
]]
*)
Module Make (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** *** Derived from the interfaces *)

  (** The keys of a map. *)
  Definition keys {A : Type} (m : M.t A) : list S.elt := map fst (M.bindings m).

  Lemma keys_spec A k (m : M.t A) : In k (keys m) <-> M.find_opt k m <> None.
  Proof.
    unfold keys. rewrite in_map_iff. split.
    - intros [[k' v] [E Hin]]. cbn in E. subst k'.
      apply M.bindings_spec in Hin. congruence.
    - intro H. destruct (M.find_opt k m) as [v|] eqn:Hf; [| contradiction].
      exists (k, v). split; [reflexivity |]. apply M.bindings_spec, Hf.
  Qed.

  Lemma keys_nodup A (m : M.t A) : NoDup (keys m).
  Proof. apply M.bindings_nodup. Qed.

  (* [x] is in [{y}] iff [x = y]: vertex equality, from the set *)
  Lemma mem_single x y : S.mem x (S.add y S.empty) = true <-> x = y.
  Proof.
    rewrite S.mem_add, S.mem_empty.
    split; [intros [H | H]; [exact H | discriminate] | intro H; left; exact H].
  Qed.

  (** Equality of vertices, decided by set membership: [x] is in [{y}] iff
      [x = y]. [SetSig] has no equality on elements, as OCaml's [Set.S] has
      none, and deriving it adds nothing to trust. It is therefore the set's
      equality: if [M] were to disagree with [S] (see [Make]), this would
      follow [S]. The graph's operations do not call it, only [deceq] does. *)
  Definition eq_dec (x y : S.elt) : {x = y} + {x <> y} :=
    match S.mem x (S.add y S.empty) as b return S.mem x (S.add y S.empty) = b -> _ with
    | true  => fun H => left (proj1 (mem_single x y) H)
    | false => fun H => right (fun E => diff_false_true
                                 (eq_trans (eq_sym H) (proj2 (mem_single x y) E)))
    end eq_refl.

  (** What the graph stores for a vertex: its predecessors [inc], its
      successors [out], and the weights [edg] of its outgoing edges, by
      target. *)
  Record adj (W : Type) := mkadj {
    inc : S.t;     (** The predecessors. *)
    out : S.t;     (** The successors. *)
    edg : M.t W    (** The weights of the outgoing edges, by target. *)
  }.
  Arguments mkadj {W}.
  Arguments inc {W}. Arguments out {W}. Arguments edg {W}.

  (** A graph with edge weights of type [W]. An edge need not have a weight. *)
  Definition graph (W : Type) : Type := M.t (adj W).

  Section Repr.
    Context {W : Type}.
    Implicit Types (g : graph W) (u v x y : S.elt) (w : W) (ow : option W).

    (** A vertex with no edges. *)
    Definition noadj : adj W := mkadj S.empty S.empty M.empty.

    (** [has_vertex g v]: whether [v] is a vertex. *)
    Definition has_vertex g v : bool :=
      match M.find_opt v g with Some _ => true | None => false end.

    (** [outs g u]: the successors of [u], as a set; empty if [u] is not a
        vertex. *)
    Definition outs g u : S.t := match M.find_opt u g with Some a => out a | None => S.empty end.
    (** [ins g v]: the predecessors of [v], as a set; empty if [v] is not a
        vertex. *)
    Definition ins  g v : S.t := match M.find_opt v g with Some a => inc a | None => S.empty end.

    (** [wgt g u v]: the weight of the edge [u -> v]; [None] if it has no
        weight or there is no such edge. *)
    Definition wgt g u v : option W :=
      match M.find_opt u g with Some a => M.find_opt v (edg a) | None => None end.

    (** [has_edge g u v]: whether [u -> v] is an edge. *)
    Definition has_edge g u v : bool := S.mem v (outs g u).

    (** *** Construction *)

    (** The graph with no vertices. *)
    Definition empty : graph W := M.empty.

    (** [add_vertex v g]: [g] with the vertex [v]. If [v] is already there, [g]
        is unchanged: [v] keeps its edges. *)
    Definition add_vertex v g : graph W :=
      if has_vertex g v then g else M.add v noadj g.

    (** [add_out ow u v g] puts [v] in [u]'s successors, with the weight [ow]
        if there is one. This is half of [link], and breaks the invariant on
        its own. *)
    Definition add_out ow u v g : graph W :=
      match M.find_opt u g with
      | Some a =>
          M.add u (mkadj (inc a) (S.add v (out a))
                         (match ow with Some w => M.add v w (edg a) | None => edg a end)) g
      | None => g
      end.

    (** [add_in u v g] puts [u] in [v]'s predecessors. This is half of [link],
        and breaks the invariant on its own. *)
    Definition add_in u v g : graph W :=
      match M.find_opt v g with
      | Some b => M.add v (mkadj (S.add u (inc b)) (out b) (edg b)) g
      | None   => g
      end.

    (** [link ow u v g] adds the edge [u -> v], with the weight [ow] if there
        is one. Both must be vertices: [add_edge] and [add_weight] check it. *)
    Definition link ow u v g : graph W := add_in u v (add_out ow u v g).

    (** [add_edge u v g]: [g] with the edge [u -> v]. If [u] or [v] is not a
        vertex, [g] is unchanged. A new edge has no weight; an existing one
        keeps its own. *)
    Definition add_edge u v g : graph W :=
      if has_vertex g u && has_vertex g v then link None u v g else g.

    (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w],
        replacing any weight it had. If [u] or [v] is not a vertex, [g] is
        unchanged. *)
    Definition add_weight w u v g : graph W :=
      if has_vertex g u && has_vertex g v then link (Some w) u v g else g.

    (** *** Removal *)

    (** [del_out v g u] takes [v] out of [u]'s successors, with the weight of
        [u -> v]. This is a step of [unlink] and [remove_edge], and breaks the
        invariant on its own. *)
    Definition del_out v g u : graph W :=
      match M.find_opt u g with
      | Some a => M.add u (mkadj (inc a) (S.remove v (out a)) (M.remove v (edg a))) g
      | None   => g
      end.

    (** [del_in v g x] takes [v] out of [x]'s predecessors. This is a step of
        [unlink] and [remove_edge], and breaks the invariant on its own. *)
    Definition del_in v g x : graph W :=
      match M.find_opt x g with
      | Some b => M.add x (mkadj (S.remove v (inc b)) (out b) (edg b)) g
      | None   => g
      end.

    (** [unlink v g] takes [v] out of the sets of its neighbours, the only ones
        that mention it. [v]'s own sets stay, so this breaks the invariant
        until [remove_vertex] drops them. *)
    Definition unlink v g : graph W :=
      fold_left (del_in v) (S.elements (outs g v))
        (fold_left (del_out v) (S.elements (ins g v)) g).

    (** [remove_vertex v g]: [g] without [v] and every edge into or out of it.
        If [v] is not a vertex, [g] is unchanged. Only [v]'s neighbours are
        updated. *)
    Definition remove_vertex v g : graph W :=
      if has_vertex g v then M.remove v (unlink v g) else g.

    (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. The
        vertices stay, and so does [v -> u]. If there is no such edge, nothing
        is removed. Only [u] and [v] are updated. *)
    Definition remove_edge u v g : graph W := del_in u (del_out v g u) v.

    (** *** The invariant *)

    (** [v] is a successor of [u] iff [u] is a predecessor of [v], and only
        edges have weights. That successors and predecessors are vertices
        follows: a missing vertex's sets are empty. *)
    Definition inv g : Prop :=
      (forall u v, S.mem v (outs g u) = true <-> S.mem u (ins g v) = true) /\
      (forall u v w, wgt g u v = Some w -> S.mem v (outs g u) = true).

    (** [wkeys g u]: the targets of [u]'s weighted edges; [[]] if [u] is not a
        vertex. *)
    Definition wkeys g u : list S.elt :=
      match M.find_opt u g with Some a => keys (edg a) | None => [] end.

    (** Whether the graph satisfies the invariant: successors and predecessors
        agree, and only edges have weights. It is [true] of every graph built
        from [empty] with [add_vertex], [add_edge], [add_weight],
        [remove_vertex] and [remove_edge]. *)
    Definition invb g : bool :=
      forallb (fun u =>
        forallb (fun v => S.mem u (ins g v)) (S.elements (outs g u))
        && forallb (fun v => S.mem u (outs g v)) (S.elements (ins g u))
        && forallb (fun v => S.mem v (outs g u)) (wkeys g u))
      (keys g).
  End Repr.

  (** ** Instances of the spec *)

  (** The spec's [GraphOps]: vertices and successors. *)
  #[export] Instance ops {W : Type} : GraphOps S.elt (graph W) := {
    vertices g := keys g;
    succs g u  := S.elements (outs g u)
  }.
  #[export] Instance gwf   {W : Type} : GraphWf (graph W)          := inv.
  (** The spec's [PredOps]: predecessors. *)
  #[export] Instance pops  {W : Type} : PredOps S.elt (graph W)    := fun g v => S.elements (ins g v).
  (** The spec's [Weighted]: [wgt]. *)
  #[export] Instance wops  {W : Type} : Weighted S.elt W (graph W) := wgt.
  (** The spec's [GraphCons]: [empty], [add_vertex] and [add_edge]. *)
  #[export] Instance gcons {W : Type} : GraphCons S.elt (graph W)  := {
    gc_empty  := empty;
    gc_vertex := add_vertex;
    gc_edge   := add_edge
  }.
  (** The spec's [WeightedCons]: [add_weight]. *)
  #[export] Instance wcons {W : Type} : WeightedCons S.elt W (graph W) := add_weight.
  (** The spec's [GraphRemove]: [remove_vertex]. *)
  #[export] Instance grem  {W : Type} : GraphRemove  S.elt (graph W)   := remove_vertex.
  (** The spec's [GraphRemoveEdge]: [remove_edge]. *)
  #[export] Instance grem_edge {W : Type} : GraphRemoveEdge S.elt (graph W) := remove_edge.
  (** The spec's [DecEq]: [eq_dec]. *)
  #[export] Instance deceq : DecEq S.elt := eq_dec.

  (** ** Proofs *)

  Section Proofs.
    Context {W : Type}.
    Implicit Types (g : graph W) (u v x y : S.elt) (w : W) (ow : option W).

    (** *** Reading *)

    Lemma vertex_iff g v : vertex g v <-> has_vertex g v = true.
    Proof.
      unfold vertex. change (In v (keys g) <-> has_vertex g v = true).
      rewrite keys_spec. unfold has_vertex.
      destruct (M.find_opt v g); split; intro H; congruence.
    Qed.

    Lemma has_vertex_none g v : has_vertex g v = false -> M.find_opt v g = None.
    Proof. unfold has_vertex. destruct (M.find_opt v g); congruence. Qed.

    Lemma mem_outs_vertex g u v : S.mem v (outs g u) = true -> has_vertex g u = true.
    Proof.
      unfold outs, has_vertex. destruct (M.find_opt u g); intro H; [reflexivity |].
      rewrite S.mem_empty in H. discriminate.
    Qed.

    Lemma mem_ins_vertex g v u : S.mem u (ins g v) = true -> has_vertex g v = true.
    Proof.
      unfold ins, has_vertex. destruct (M.find_opt v g); intro H; [reflexivity |].
      rewrite S.mem_empty in H. discriminate.
    Qed.

    Lemma edge_iff g u v : edge g u v <-> S.mem v (outs g u) = true.
    Proof.
      unfold edge. change (In v (succs g u)) with (In v (S.elements (outs g u))).
      rewrite S.elements_spec, vertex_iff. split; [intros [_ H]; exact H |].
      intro H. split; [exact (mem_outs_vertex g u v H) | exact H].
    Qed.

    Lemma in_preds g u v : In u (preds g v) <-> S.mem u (ins g v) = true.
    Proof.
      change (In u (S.elements (ins g v)) <-> S.mem u (ins g v) = true).
      apply S.elements_spec.
    Qed.

    Lemma has_vertex_spec g v : has_vertex g v = true <-> vertex g v.
    Proof. rewrite vertex_iff. reflexivity. Qed.

    Lemma has_edge_spec g u v : has_edge g u v = true <-> edge g u v.
    Proof. rewrite edge_iff. reflexivity. Qed.

    Lemma invb_spec g : invb g = true <-> inv g.
    Proof.
      unfold invb. rewrite forallb_forall. split.
      - intro H. split.
        + intros u v. split; intro Hm.
          * pose proof (mem_outs_vertex g u v Hm) as Hu. apply vertex_iff in Hu.
            specialize (H u Hu). rewrite !andb_true_iff in H.
            destruct H as [[H _] _]. rewrite forallb_forall in H.
            apply H, S.elements_spec, Hm.
          * pose proof (mem_ins_vertex g v u Hm) as Hv. apply vertex_iff in Hv.
            specialize (H v Hv). rewrite !andb_true_iff in H.
            destruct H as [[_ H] _]. rewrite forallb_forall in H.
            apply H, S.elements_spec, Hm.
        + intros u v w Hw. unfold wgt in Hw.
          destruct (M.find_opt u g) as [a|] eqn:Hu; [| discriminate].
          assert (Hk : In u (keys g)) by (apply keys_spec; congruence).
          specialize (H u Hk). rewrite !andb_true_iff in H.
          destruct H as [_ H]. rewrite forallb_forall in H.
          apply H. unfold wkeys. rewrite Hu. apply keys_spec. congruence.
      - intros [Hio Hw] u _. rewrite !andb_true_iff.
        split; [split |]; rewrite forallb_forall; intros x Hx.
        + apply S.elements_spec in Hx. apply Hio, Hx.
        + apply S.elements_spec in Hx. apply Hio, Hx.
        + unfold wkeys in Hx. destruct (M.find_opt u g) as [a|] eqn:Hu; [| contradiction].
          apply keys_spec in Hx.
          destruct (M.find_opt x (edg a)) as [w'|] eqn:Hx'; [| congruence].
          apply (Hw u x w'). unfold wgt. rewrite Hu. exact Hx'.
    Qed.

    (** *** [empty] *)

    Lemma has_vertex_empty v : has_vertex (empty : graph W) v = false.
    Proof. unfold has_vertex, empty. rewrite M.find_empty. reflexivity. Qed.

    Lemma inv_empty : inv (empty : graph W).
    Proof.
      unfold inv, outs, ins, wgt, empty. split.
      - intros u v. rewrite !M.find_empty, !S.mem_empty. reflexivity.
      - intros u v w. rewrite M.find_empty. discriminate.
    Qed.

    (** *** [add_vertex] *)

    Lemma has_vertex_add_vertex g v x :
      has_vertex (add_vertex v g) x = true <-> has_vertex g x = true \/ x = v.
    Proof.
      unfold add_vertex. destruct (has_vertex g v) eqn:Hv.
      - split; [intro H; left; exact H | intros [H | ->]; [exact H | exact Hv]].
      - unfold has_vertex. destruct (eq_dec x v) as [-> | Hne].
        + rewrite M.find_add_eq. split; [intros _; right; reflexivity | intros _; reflexivity].
        + rewrite M.find_add_neq by exact Hne.
          split; [intro H; left; exact H | intros [H | E]; [exact H | contradiction]].
    Qed.

    Lemma outs_add_vertex g v x : outs (add_vertex v g) x = outs g x.
    Proof.
      unfold add_vertex. destruct (has_vertex g v) eqn:Hv; [reflexivity |].
      apply has_vertex_none in Hv. unfold outs. destruct (eq_dec x v) as [-> | Hne].
      - rewrite M.find_add_eq, Hv. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma ins_add_vertex g v x : ins (add_vertex v g) x = ins g x.
    Proof.
      unfold add_vertex. destruct (has_vertex g v) eqn:Hv; [reflexivity |].
      apply has_vertex_none in Hv. unfold ins. destruct (eq_dec x v) as [-> | Hne].
      - rewrite M.find_add_eq, Hv. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma wgt_add_vertex g v x y : wgt (add_vertex v g) x y = wgt g x y.
    Proof.
      unfold add_vertex. destruct (has_vertex g v) eqn:Hv; [reflexivity |].
      apply has_vertex_none in Hv. unfold wgt. destruct (eq_dec x v) as [-> | Hne].
      - rewrite M.find_add_eq, Hv. cbn. apply M.find_empty.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma inv_add_vertex g v : inv g -> inv (add_vertex v g).
    Proof.
      intros [Hio Hw]. split.
      - intros x y. rewrite outs_add_vertex, ins_add_vertex. apply Hio.
      - intros x y w H. rewrite wgt_add_vertex in H. rewrite outs_add_vertex.
        exact (Hw _ _ _ H).
    Qed.

    (** *** [add_out], [add_in] *)

    Lemma has_vertex_add_out ow u v g x : has_vertex (add_out ow u v g) x = has_vertex g x.
    Proof.
      unfold add_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold has_vertex. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma ins_add_out ow u v g x : ins (add_out ow u v g) x = ins g x.
    Proof.
      unfold add_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold ins. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma mem_outs_add_out ow u v g x y :
      S.mem y (outs (add_out ow u v g) x) = true <->
      S.mem y (outs g x) = true \/ (x = u /\ y = v /\ has_vertex g u = true).
    Proof.
      unfold add_out, has_vertex. destruct (M.find_opt u g) as [a|] eqn:Hu.
      - unfold outs. destruct (eq_dec x u) as [-> | Hne].
        + rewrite M.find_add_eq, Hu. cbn. rewrite S.mem_add.
          split.
          * intros [-> | H]; [right; repeat split | left; exact H].
          * intros [H | (_ & -> & _)]; [right; exact H | left; reflexivity].
        + rewrite M.find_add_neq by exact Hne.
          split; [intro H; left; exact H | intros [H | (E & _)]; [exact H | contradiction]].
      - split; [intro H; left; exact H | intros [H | (_ & _ & H)]; [exact H | discriminate]].
    Qed.

    Lemma wgt_add_out_same w u v g :
      has_vertex g u = true -> wgt (add_out (Some w) u v g) u v = Some w.
    Proof.
      unfold has_vertex. destruct (M.find_opt u g) as [a|] eqn:Hu; [intros _ | discriminate].
      unfold add_out, wgt. rewrite Hu, M.find_add_eq. cbn. apply M.find_add_eq.
    Qed.

    Lemma wgt_add_out_other ow u v g x y :
      ~ (x = u /\ y = v) -> wgt (add_out ow u v g) x y = wgt g x y.
    Proof.
      intro Hn. unfold add_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold wgt. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. cbn. destruct ow as [w|]; [| reflexivity].
        apply M.find_add_neq. intros ->. apply Hn. split; reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma wgt_add_out_none u v g x y : wgt (add_out None u v g) x y = wgt g x y.
    Proof.
      unfold add_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold wgt. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma has_vertex_add_in u v g x : has_vertex (add_in u v g) x = has_vertex g x.
    Proof.
      unfold add_in. destruct (M.find_opt v g) as [b|] eqn:Hv; [| reflexivity].
      unfold has_vertex. destruct (eq_dec x v) as [-> | Hne].
      - rewrite M.find_add_eq, Hv. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma outs_add_in u v g x : outs (add_in u v g) x = outs g x.
    Proof.
      unfold add_in. destruct (M.find_opt v g) as [b|] eqn:Hv; [| reflexivity].
      unfold outs. destruct (eq_dec x v) as [-> | Hne].
      - rewrite M.find_add_eq, Hv. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma wgt_add_in u v g x y : wgt (add_in u v g) x y = wgt g x y.
    Proof.
      unfold add_in. destruct (M.find_opt v g) as [b|] eqn:Hv; [| reflexivity].
      unfold wgt. destruct (eq_dec x v) as [-> | Hne].
      - rewrite M.find_add_eq, Hv. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma mem_ins_add_in u v g x y :
      S.mem y (ins (add_in u v g) x) = true <->
      S.mem y (ins g x) = true \/ (x = v /\ y = u /\ has_vertex g v = true).
    Proof.
      unfold add_in, has_vertex. destruct (M.find_opt v g) as [b|] eqn:Hv.
      - unfold ins. destruct (eq_dec x v) as [-> | Hne].
        + rewrite M.find_add_eq, Hv. cbn. rewrite S.mem_add.
          split.
          * intros [-> | H]; [right; repeat split | left; exact H].
          * intros [H | (_ & -> & _)]; [right; exact H | left; reflexivity].
        + rewrite M.find_add_neq by exact Hne.
          split; [intro H; left; exact H | intros [H | (E & _)]; [exact H | contradiction]].
      - split; [intro H; left; exact H | intros [H | (_ & _ & H)]; [exact H | discriminate]].
    Qed.

    (** *** [link]: both endpoints present *)

    Lemma has_vertex_link ow u v g x : has_vertex (link ow u v g) x = has_vertex g x.
    Proof. unfold link. rewrite has_vertex_add_in, has_vertex_add_out. reflexivity. Qed.

    Lemma mem_outs_link ow u v g x y : has_vertex g u = true ->
      S.mem y (outs (link ow u v g) x) = true <-> S.mem y (outs g x) = true \/ (x = u /\ y = v).
    Proof.
      intro Hu. unfold link. rewrite outs_add_in, mem_outs_add_out, Hu. intuition.
    Qed.

    Lemma mem_ins_link ow u v g x y : has_vertex g v = true ->
      S.mem y (ins (link ow u v g) x) = true <-> S.mem y (ins g x) = true \/ (x = v /\ y = u).
    Proof.
      intro Hv. unfold link.
      rewrite mem_ins_add_in, has_vertex_add_out, ins_add_out, Hv. intuition.
    Qed.

    Lemma wgt_link_none u v g x y : wgt (link None u v g) x y = wgt g x y.
    Proof. unfold link. rewrite wgt_add_in. apply wgt_add_out_none. Qed.

    Lemma wgt_link_same w u v g :
      has_vertex g u = true -> wgt (link (Some w) u v g) u v = Some w.
    Proof. intro Hu. unfold link. rewrite wgt_add_in. exact (wgt_add_out_same w u v g Hu). Qed.

    Lemma wgt_link_other ow u v g x y :
      ~ (x = u /\ y = v) -> wgt (link ow u v g) x y = wgt g x y.
    Proof. intro Hn. unfold link. rewrite wgt_add_in. exact (wgt_add_out_other ow u v g x y Hn). Qed.

    Lemma inv_link ow u v g :
      inv g -> has_vertex g u = true -> has_vertex g v = true -> inv (link ow u v g).
    Proof.
      intros [Hio Hw] Hu Hv. split.
      - intros x y.
        rewrite (mem_outs_link ow u v g x y Hu), (mem_ins_link ow u v g y x Hv), (Hio x y).
        intuition.
      - intros x y w' H. rewrite (mem_outs_link ow u v g x y Hu).
        destruct (eq_dec x u) as [-> | Hx]; [destruct (eq_dec y v) as [-> | Hy] |].
        + right. split; reflexivity.
        + left. rewrite wgt_link_other in H by (intros [_ E]; contradiction).
          exact (Hw _ _ _ H).
        + left. rewrite wgt_link_other in H by (intros [E _]; contradiction).
          exact (Hw _ _ _ H).
    Qed.

    (** *** [add_edge], [add_weight] *)

    Lemma add_edge_cases u v g :
      (has_vertex g u = true /\ has_vertex g v = true /\ add_edge u v g = link None u v g)
      \/ ((has_vertex g u = false \/ has_vertex g v = false) /\ add_edge u v g = g).
    Proof. unfold add_edge. destruct (has_vertex g u), (has_vertex g v); auto. Qed.

    Lemma add_weight_cases w u v g :
      (has_vertex g u = true /\ has_vertex g v = true /\ add_weight w u v g = link (Some w) u v g)
      \/ ((has_vertex g u = false \/ has_vertex g v = false) /\ add_weight w u v g = g).
    Proof. unfold add_weight. destruct (has_vertex g u), (has_vertex g v); auto. Qed.

    Lemma inv_add_edge u v g : inv g -> inv (add_edge u v g).
    Proof.
      intro H. destruct (add_edge_cases u v g) as [(Hu & Hv & ->) | (_ & ->)];
        [apply inv_link |]; assumption.
    Qed.

    Lemma inv_add_weight w u v g : inv g -> inv (add_weight w u v g).
    Proof.
      intro H. destruct (add_weight_cases w u v g) as [(Hu & Hv & ->) | (_ & ->)];
        [apply inv_link |]; assumption.
    Qed.

    Lemma vertex_add_edge u v g x : vertex (add_edge u v g) x <-> vertex g x.
    Proof.
      rewrite !vertex_iff. destruct (add_edge_cases u v g) as [(_ & _ & ->) | (_ & ->)];
        [rewrite has_vertex_link |]; reflexivity.
    Qed.

    Lemma vertex_add_weight w u v g x : vertex (add_weight w u v g) x <-> vertex g x.
    Proof.
      rewrite !vertex_iff. destruct (add_weight_cases w u v g) as [(_ & _ & ->) | (_ & ->)];
        [rewrite has_vertex_link |]; reflexivity.
    Qed.

    Lemma edge_add_edge u v g x y :
      edge (add_edge u v g) x y <-> edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v).
    Proof.
      rewrite !edge_iff, !vertex_iff.
      destruct (add_edge_cases u v g) as [(Hu & Hv & ->) | (Hn & ->)].
      - rewrite (mem_outs_link None u v g x y Hu), Hu, Hv. intuition.
      - intuition congruence.
    Qed.

    Lemma edge_add_weight w u v g x y :
      edge (add_weight w u v g) x y <-> edge g x y \/ (x = u /\ y = v /\ vertex g u /\ vertex g v).
    Proof.
      rewrite !edge_iff, !vertex_iff.
      destruct (add_weight_cases w u v g) as [(Hu & Hv & ->) | (Hn & ->)].
      - rewrite (mem_outs_link (Some w) u v g x y Hu), Hu, Hv. intuition.
      - intuition congruence.
    Qed.

    Lemma wgt_add_edge u v g x y : wgt (add_edge u v g) x y = wgt g x y.
    Proof.
      destruct (add_edge_cases u v g) as [(_ & _ & ->) | (_ & ->)];
        [apply wgt_link_none | reflexivity].
    Qed.

    Lemma wgt_add_weight_same w u v g :
      vertex g u -> vertex g v -> wgt (add_weight w u v g) u v = Some w.
    Proof.
      rewrite !vertex_iff. intros Hu Hv. unfold add_weight. rewrite Hu, Hv.
      exact (wgt_link_same w u v g Hu).
    Qed.

    Lemma wgt_add_weight_other w u v g x y :
      ~ (x = u /\ y = v /\ vertex g u /\ vertex g v) ->
      wgt (add_weight w u v g) x y = wgt g x y.
    Proof.
      rewrite !vertex_iff. intro Hn.
      destruct (add_weight_cases w u v g) as [(Hu & Hv & ->) | (_ & ->)]; [| reflexivity].
      apply wgt_link_other. intros [Ex Ey]. apply Hn. auto.
    Qed.

    (** *** [del_out], [del_in] *)

    Lemma has_vertex_del_out v g u x : has_vertex (del_out v g u) x = has_vertex g x.
    Proof.
      unfold del_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold has_vertex. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma ins_del_out v g u x : ins (del_out v g u) x = ins g x.
    Proof.
      unfold del_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold ins. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma mem_outs_del_out v g u x y :
      S.mem y (outs (del_out v g u) x) = true <->
      S.mem y (outs g x) = true /\ ~ (x = u /\ y = v).
    Proof.
      unfold del_out. destruct (M.find_opt u g) as [a|] eqn:Hu.
      - unfold outs. destruct (eq_dec x u) as [-> | Hne].
        + rewrite M.find_add_eq, Hu. cbn. rewrite S.mem_remove.
          split.
          * intros [Hy H]. split; [exact H | intros [_ E]; contradiction].
          * intros [H Hn]. split; [intro E; apply Hn; split; [reflexivity | exact E] | exact H].
        + rewrite M.find_add_neq by exact Hne.
          split; [intro H; split; [exact H | intros [E _]; contradiction] | intros [H _]; exact H].
      - split; [| intros [H _]; exact H].
        intro H. split; [exact H |]. intros [-> _].
        unfold outs in H. rewrite Hu, S.mem_empty in H. discriminate.
    Qed.

    Lemma wgt_del_out_same v g u : wgt (del_out v g u) u v = None.
    Proof.
      unfold del_out. destruct (M.find_opt u g) as [a|] eqn:Hu.
      - unfold wgt. rewrite M.find_add_eq. cbn. apply M.find_remove_eq.
      - unfold wgt. rewrite Hu. reflexivity.
    Qed.

    Lemma wgt_del_out_other v g u x y :
      ~ (x = u /\ y = v) -> wgt (del_out v g u) x y = wgt g x y.
    Proof.
      intro Hn. unfold del_out. destruct (M.find_opt u g) as [a|] eqn:Hu; [| reflexivity].
      unfold wgt. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. cbn. apply M.find_remove_neq.
        intros ->. apply Hn. split; reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma has_vertex_del_in v g u x : has_vertex (del_in v g u) x = has_vertex g x.
    Proof.
      unfold del_in. destruct (M.find_opt u g) as [b|] eqn:Hu; [| reflexivity].
      unfold has_vertex. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma outs_del_in v g u x : outs (del_in v g u) x = outs g x.
    Proof.
      unfold del_in. destruct (M.find_opt u g) as [b|] eqn:Hu; [| reflexivity].
      unfold outs. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma wgt_del_in v g u x y : wgt (del_in v g u) x y = wgt g x y.
    Proof.
      unfold del_in. destruct (M.find_opt u g) as [b|] eqn:Hu; [| reflexivity].
      unfold wgt. destruct (eq_dec x u) as [-> | Hne].
      - rewrite M.find_add_eq, Hu. reflexivity.
      - rewrite M.find_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma mem_ins_del_in v g u x y :
      S.mem y (ins (del_in v g u) x) = true <->
      S.mem y (ins g x) = true /\ ~ (x = u /\ y = v).
    Proof.
      unfold del_in. destruct (M.find_opt u g) as [b|] eqn:Hu.
      - unfold ins. destruct (eq_dec x u) as [-> | Hne].
        + rewrite M.find_add_eq, Hu. cbn. rewrite S.mem_remove.
          split.
          * intros [Hy H]. split; [exact H | intros [_ E]; contradiction].
          * intros [H Hn]. split; [intro E; apply Hn; split; [reflexivity | exact E] | exact H].
        + rewrite M.find_add_neq by exact Hne.
          split; [intro H; split; [exact H | intros [E _]; contradiction] | intros [H _]; exact H].
      - split; [| intros [H _]; exact H].
        intro H. split; [exact H |]. intros [-> _].
        unfold ins in H. rewrite Hu, S.mem_empty in H. discriminate.
    Qed.

    (** *** Folding [del_out], [del_in] over neighbours *)

    Lemma has_vertex_fold_out v (us : list S.elt) g x :
      has_vertex (fold_left (del_out v) us g) x = has_vertex g x.
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left]; [reflexivity |].
      rewrite IH. apply has_vertex_del_out.
    Qed.

    Lemma ins_fold_out v (us : list S.elt) g x :
      ins (fold_left (del_out v) us g) x = ins g x.
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left]; [reflexivity |].
      rewrite IH. apply ins_del_out.
    Qed.

    Lemma mem_outs_fold_out v (us : list S.elt) g x y :
      S.mem y (outs (fold_left (del_out v) us g) x) = true <->
      S.mem y (outs g x) = true /\ ~ (In x us /\ y = v).
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left In].
      - split; [intro H; split; [exact H | intros [[] _]] | intros [H _]; exact H].
      - rewrite IH, mem_outs_del_out. split.
        + intros [[H Hn1] Hn2]. split; [exact H |]. intros [[E | Hin] Ey].
          * apply Hn1. split; [symmetry; exact E | exact Ey].
          * apply Hn2. split; [exact Hin | exact Ey].
        + intros [H Hn]. split; [split; [exact H |] |].
          * intros [E Ey]. apply Hn. split; [left; symmetry; exact E | exact Ey].
          * intros [Hin Ey]. apply Hn. split; [right; exact Hin | exact Ey].
    Qed.

    Lemma wgt_fold_out_other v (us : list S.elt) g x y :
      ~ (In x us /\ y = v) -> wgt (fold_left (del_out v) us g) x y = wgt g x y.
    Proof.
      revert g. induction us as [| u us IH]; intros g Hn; cbn [fold_left]; [reflexivity |].
      rewrite IH by (intros [Hin Ey]; apply Hn; split; [right; exact Hin | exact Ey]).
      apply wgt_del_out_other. intros [-> Ey]. apply Hn. split; [left; reflexivity | exact Ey].
    Qed.

    Lemma wgt_fold_out_in v (us : list S.elt) g x :
      In x us -> wgt (fold_left (del_out v) us g) x v = None.
    Proof.
      revert g. induction us as [| u us IH]; intros g Hin; cbn [fold_left]; [destruct Hin |].
      destruct (in_dec eq_dec x us) as [Hus | Hus]; [apply IH, Hus |].
      destruct Hin as [-> | Hin]; [| contradiction].
      rewrite wgt_fold_out_other by (intros [H _]; contradiction).
      apply wgt_del_out_same.
    Qed.

    Lemma has_vertex_fold_in v (us : list S.elt) g x :
      has_vertex (fold_left (del_in v) us g) x = has_vertex g x.
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left]; [reflexivity |].
      rewrite IH. apply has_vertex_del_in.
    Qed.

    Lemma outs_fold_in v (us : list S.elt) g x :
      outs (fold_left (del_in v) us g) x = outs g x.
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left]; [reflexivity |].
      rewrite IH. apply outs_del_in.
    Qed.

    Lemma wgt_fold_in v (us : list S.elt) g x y :
      wgt (fold_left (del_in v) us g) x y = wgt g x y.
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left]; [reflexivity |].
      rewrite IH. apply wgt_del_in.
    Qed.

    Lemma mem_ins_fold_in v (us : list S.elt) g x y :
      S.mem y (ins (fold_left (del_in v) us g) x) = true <->
      S.mem y (ins g x) = true /\ ~ (In x us /\ y = v).
    Proof.
      revert g. induction us as [| u us IH]; intro g; cbn [fold_left In].
      - split; [intro H; split; [exact H | intros [[] _]] | intros [H _]; exact H].
      - rewrite IH, mem_ins_del_in. split.
        + intros [[H Hn1] Hn2]. split; [exact H |]. intros [[E | Hin] Ey].
          * apply Hn1. split; [symmetry; exact E | exact Ey].
          * apply Hn2. split; [exact Hin | exact Ey].
        + intros [H Hn]. split; [split; [exact H |] |].
          * intros [E Ey]. apply Hn. split; [left; symmetry; exact E | exact Ey].
          * intros [Hin Ey]. apply Hn. split; [right; exact Hin | exact Ey].
    Qed.

    (** *** [unlink] *)

    Lemma has_vertex_unlink v g x : has_vertex (unlink v g) x = has_vertex g x.
    Proof. unfold unlink. rewrite has_vertex_fold_in. apply has_vertex_fold_out. Qed.

    Lemma mem_outs_unlink v g x y :
      S.mem y (outs (unlink v g) x) = true <->
      S.mem y (outs g x) = true /\ ~ (S.mem x (ins g v) = true /\ y = v).
    Proof. unfold unlink. rewrite outs_fold_in, mem_outs_fold_out, S.elements_spec. reflexivity. Qed.

    Lemma mem_ins_unlink v g x y :
      S.mem y (ins (unlink v g) x) = true <->
      S.mem y (ins g x) = true /\ ~ (S.mem x (outs g v) = true /\ y = v).
    Proof. unfold unlink. rewrite mem_ins_fold_in, ins_fold_out, S.elements_spec. reflexivity. Qed.

    Lemma wgt_unlink_other v g x y :
      ~ (S.mem x (ins g v) = true /\ y = v) -> wgt (unlink v g) x y = wgt g x y.
    Proof.
      intro Hn. unfold unlink. rewrite wgt_fold_in.
      apply wgt_fold_out_other. rewrite S.elements_spec. exact Hn.
    Qed.

    Lemma wgt_unlink_in v g x : S.mem x (ins g v) = true -> wgt (unlink v g) x v = None.
    Proof.
      intro H. unfold unlink. rewrite wgt_fold_in.
      apply wgt_fold_out_in, S.elements_spec, H.
    Qed.

    (** *** [M.remove] *)

    Lemma has_vertex_mremove v g x :
      has_vertex (M.remove v g) x = if eq_dec x v then false else has_vertex g x.
    Proof.
      unfold has_vertex. destruct (eq_dec x v) as [-> | Hne];
        [rewrite M.find_remove_eq | rewrite M.find_remove_neq by exact Hne]; reflexivity.
    Qed.

    Lemma outs_mremove v g x :
      outs (M.remove v g) x = if eq_dec x v then S.empty else outs g x.
    Proof.
      unfold outs. destruct (eq_dec x v) as [-> | Hne];
        [rewrite M.find_remove_eq | rewrite M.find_remove_neq by exact Hne]; reflexivity.
    Qed.

    Lemma ins_mremove v g x :
      ins (M.remove v g) x = if eq_dec x v then S.empty else ins g x.
    Proof.
      unfold ins. destruct (eq_dec x v) as [-> | Hne];
        [rewrite M.find_remove_eq | rewrite M.find_remove_neq by exact Hne]; reflexivity.
    Qed.

    Lemma wgt_mremove v g x y :
      wgt (M.remove v g) x y = if eq_dec x v then None else wgt g x y.
    Proof.
      unfold wgt. destruct (eq_dec x v) as [-> | Hne];
        [rewrite M.find_remove_eq | rewrite M.find_remove_neq by exact Hne]; reflexivity.
    Qed.

    (** *** [remove_vertex] *)

    Lemma has_vertex_remove_vertex v g x :
      has_vertex (remove_vertex v g) x = true <-> has_vertex g x = true /\ x <> v.
    Proof.
      unfold remove_vertex. destruct (has_vertex g v) eqn:Hv.
      - rewrite has_vertex_mremove. destruct (eq_dec x v) as [-> | Hne].
        + split; [discriminate | intros [_ E]; exfalso; exact (E eq_refl)].
        + rewrite has_vertex_unlink. tauto.
      - split; [intro H; split; [exact H | intros ->; congruence] | intros [H _]; exact H].
    Qed.

    Lemma mem_outs_remove_vertex v g x y :
      S.mem y (outs (remove_vertex v g) x) = true <->
      x <> v /\ S.mem y (outs g x) = true /\ ~ (S.mem x (ins g v) = true /\ y = v).
    Proof.
      unfold remove_vertex. destruct (has_vertex g v) eqn:Hv.
      - rewrite outs_mremove. destruct (eq_dec x v) as [-> | Hne].
        + rewrite S.mem_empty. split; [discriminate | intros [E _]; exfalso; exact (E eq_refl)].
        + rewrite mem_outs_unlink. tauto.
      - split; [| intros (_ & H & _); exact H].
        intro H. pose proof (mem_outs_vertex g x y H) as Hx.
        split; [intros ->; congruence |]. split; [exact H |].
        intros [Hi _]. pose proof (mem_ins_vertex g v x Hi). congruence.
    Qed.

    Lemma mem_ins_remove_vertex v g x y :
      S.mem y (ins (remove_vertex v g) x) = true <->
      x <> v /\ S.mem y (ins g x) = true /\ ~ (S.mem x (outs g v) = true /\ y = v).
    Proof.
      unfold remove_vertex. destruct (has_vertex g v) eqn:Hv.
      - rewrite ins_mremove. destruct (eq_dec x v) as [-> | Hne].
        + rewrite S.mem_empty. split; [discriminate | intros [E _]; exfalso; exact (E eq_refl)].
        + rewrite mem_ins_unlink. tauto.
      - split; [| intros (_ & H & _); exact H].
        intro H. pose proof (mem_ins_vertex g x y H) as Hx.
        split; [intros ->; congruence |]. split; [exact H |].
        intros [Hi _]. pose proof (mem_outs_vertex g v x Hi). congruence.
    Qed.

    Lemma wgt_remove_vertex_l v g y : wgt (remove_vertex v g) v y = None.
    Proof.
      unfold remove_vertex. destruct (has_vertex g v) eqn:Hv.
      - rewrite wgt_mremove. destruct (eq_dec v v) as [_ | E]; [reflexivity | contradiction].
      - unfold wgt. rewrite (has_vertex_none g v Hv). reflexivity.
    Qed.

    Lemma wgt_remove_vertex_r v g x : inv g -> wgt (remove_vertex v g) x v = None.
    Proof.
      intros [Hio Hw]. unfold remove_vertex. destruct (has_vertex g v) eqn:Hv.
      - rewrite wgt_mremove. destruct (eq_dec x v) as [_ | Hx]; [reflexivity |].
        destruct (S.mem x (ins g v)) eqn:Hi; [apply wgt_unlink_in, Hi |].
        rewrite wgt_unlink_other by (intros [E _]; congruence).
        destruct (wgt g x v) as [w'|] eqn:E; [| reflexivity].
        apply Hw, Hio in E. congruence.
      - destruct (wgt g x v) as [w'|] eqn:E; [| reflexivity].
        apply Hw, Hio in E. pose proof (mem_ins_vertex g v x E). congruence.
    Qed.

    Lemma wgt_remove_vertex_other v g x y :
      x <> v -> y <> v -> wgt (remove_vertex v g) x y = wgt g x y.
    Proof.
      intros Hx Hy. unfold remove_vertex. destruct (has_vertex g v); [| reflexivity].
      rewrite wgt_mremove. destruct (eq_dec x v) as [E | _]; [contradiction |].
      apply wgt_unlink_other. intros [_ E]. contradiction.
    Qed.

    Lemma inv_remove_vertex v g : inv g -> inv (remove_vertex v g).
    Proof.
      intros Hinv. pose proof Hinv as [Hio Hw]. split.
      - intros x y. pose proof (Hio v y) as Hvy. pose proof (Hio x v) as Hxv.
        rewrite mem_outs_remove_vertex, mem_ins_remove_vertex, (Hio x y).
        destruct (eq_dec x v) as [-> | Hx], (eq_dec y v) as [-> | Hy]; intuition.
      - intros x y w' H.
        destruct (eq_dec x v) as [-> | Hx]; [rewrite wgt_remove_vertex_l in H; discriminate |].
        destruct (eq_dec y v) as [-> | Hy];
          [rewrite (wgt_remove_vertex_r v g x Hinv) in H; discriminate |].
        rewrite wgt_remove_vertex_other in H by assumption.
        apply mem_outs_remove_vertex. split; [exact Hx |].
        split; [exact (Hw _ _ _ H) | intros [_ E]; contradiction].
    Qed.

    Lemma edge_remove_vertex v g x y :
      inv g -> edge (remove_vertex v g) x y <-> edge g x y /\ x <> v /\ y <> v.
    Proof.
      intros [Hio _]. rewrite !edge_iff, mem_outs_remove_vertex.
      destruct (eq_dec y v) as [-> | Hy].
      - rewrite (Hio x v). intuition.
      - intuition.
    Qed.

    (** *** [remove_edge] *)

    Lemma has_vertex_remove_edge u v g x : has_vertex (remove_edge u v g) x = has_vertex g x.
    Proof. unfold remove_edge. rewrite has_vertex_del_in. apply has_vertex_del_out. Qed.

    Lemma mem_outs_remove_edge u v g x y :
      S.mem y (outs (remove_edge u v g) x) = true <->
      S.mem y (outs g x) = true /\ ~ (x = u /\ y = v).
    Proof. unfold remove_edge. rewrite outs_del_in. apply mem_outs_del_out. Qed.

    Lemma mem_ins_remove_edge u v g x y :
      S.mem y (ins (remove_edge u v g) x) = true <->
      S.mem y (ins g x) = true /\ ~ (x = v /\ y = u).
    Proof. unfold remove_edge. rewrite mem_ins_del_in, ins_del_out. reflexivity. Qed.

    Lemma wgt_remove_edge_same u v g : wgt (remove_edge u v g) u v = None.
    Proof. unfold remove_edge. rewrite wgt_del_in. apply wgt_del_out_same. Qed.

    Lemma wgt_remove_edge_other u v g x y :
      ~ (x = u /\ y = v) -> wgt (remove_edge u v g) x y = wgt g x y.
    Proof. unfold remove_edge. rewrite wgt_del_in. apply wgt_del_out_other. Qed.

    Lemma inv_remove_edge u v g : inv g -> inv (remove_edge u v g).
    Proof.
      intros [Hio Hw]. split.
      - intros x y. rewrite mem_outs_remove_edge, mem_ins_remove_edge, (Hio x y). tauto.
      - intros x y w' H. apply mem_outs_remove_edge.
        destruct (eq_dec x u) as [-> | Hx]; [destruct (eq_dec y v) as [-> | Hy] |].
        + rewrite wgt_remove_edge_same in H. discriminate.
        + rewrite wgt_remove_edge_other in H by tauto. split; [exact (Hw _ _ _ H) | tauto].
        + rewrite wgt_remove_edge_other in H by tauto. split; [exact (Hw _ _ _ H) | tauto].
    Qed.
  End Proofs.

  (** ** The laws *)

  #[export] Instance laws {W : Type} : GraphLaws S.elt (graph W).
  Proof.
    constructor.
    - intros g _. apply keys_nodup.
    - intros g u _ _. apply S.elements_nodup.
    - intros g u v [Hio _] _ Hin.
      change (In v (S.elements (outs g u))) in Hin.
      rewrite S.elements_spec, Hio in Hin.
      apply vertex_iff. exact (mem_ins_vertex g v u Hin).
  Qed.

  #[export] Instance pred_laws {W : Type} : PredLaws S.elt (graph W).
  Proof.
    constructor.
    - intros g v _ _. apply S.elements_nodup.
    - intros g u v [Hio _] _. rewrite in_preds, edge_iff, Hio. reflexivity.
  Qed.

  #[export] Instance weighted_laws {W : Type} : WeightedLaws S.elt W (graph W).
  Proof.
    constructor. intros g u v w [_ Hw] H. apply edge_iff. exact (Hw u v w H).
  Qed.

  #[export] Instance cons_laws {W : Type} : GraphConsLaws S.elt (graph W).
  Proof.
    constructor.
    - exact inv_empty.
    - intros g v. exact (inv_add_vertex g v).
    - intros g u v. exact (inv_add_edge u v g).
    - intros v. change (~ vertex (empty : graph W) v).
      rewrite vertex_iff, has_vertex_empty. discriminate.
    - intros g v x _. rewrite !vertex_iff. exact (has_vertex_add_vertex g v x).
    - intros g v x y _. change (edge (add_vertex v g) x y <-> edge g x y).
      rewrite !edge_iff, outs_add_vertex. reflexivity.
    - intros g u v x _. exact (vertex_add_edge u v g x).
    - intros g u v x y _. exact (edge_add_edge u v g x y).
  Qed.

  #[export] Instance weighted_cons_laws {W : Type} : WeightedConsLaws S.elt W (graph W).
  Proof.
    constructor.
    - intros g w u v. exact (inv_add_weight w u v g).
    - intros g w u v x _. exact (vertex_add_weight w u v g x).
    - intros g w u v x y _. exact (edge_add_weight w u v g x y).
    - intros g w u v _. exact (wgt_add_weight_same w u v g).
    - intros g w u v x y _. exact (wgt_add_weight_other w u v g x y).
    - intros g v x y _. exact (wgt_add_vertex g v x y).
    - intros g u v x y _. exact (wgt_add_edge u v g x y).
  Qed.

  #[export] Instance remove_laws {W : Type} : GraphRemoveLaws S.elt (graph W).
  Proof.
    constructor.
    - intros g v. exact (inv_remove_vertex v g).
    - intros g v x _. change (vertex (remove_vertex v g) x <-> vertex g x /\ x <> v).
      rewrite !vertex_iff. apply has_vertex_remove_vertex.
    - intros g v x y Hwf. exact (edge_remove_vertex v g x y Hwf).
  Qed.

  #[export] Instance weighted_remove_laws {W : Type} : WeightedRemoveLaws S.elt W (graph W).
  Proof.
    constructor. intros g v x y _ Hx Hy. exact (wgt_remove_vertex_other v g x y Hx Hy).
  Qed.

  #[export] Instance remove_edge_laws {W : Type} : GraphRemoveEdgeLaws S.elt (graph W).
  Proof.
    constructor.
    - intros g u v. exact (inv_remove_edge u v g).
    - intros g u v x _. change (vertex (remove_edge u v g) x <-> vertex g x).
      rewrite !vertex_iff, has_vertex_remove_edge. reflexivity.
    - intros g u v x y _. change (edge (remove_edge u v g) x y <-> edge g x y /\ ~ (x = u /\ y = v)).
      rewrite !edge_iff. apply mem_outs_remove_edge.
  Qed.

  #[export] Instance weighted_remove_edge_laws {W : Type} :
    WeightedRemoveEdgeLaws S.elt W (graph W).
  Proof. constructor. intros g u v x y _ Hn. exact (wgt_remove_edge_other u v g x y Hn). Qed.

  (** ** For extraction: the spec's operations at this representation

      With these, [Make S M] is a [DirectedSig] (Directed.v), so it has an
      undirected counterpart. *)

  (** The vertices. *)
  Definition elt : Type := S.elt.
  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight or there is no such edge. The same as [wgt]. *)
  Definition weight_of {W} (g : graph W) (u v : S.elt) : option W := weight g u v.

  (** The vertices, each once, in the order of [M.bindings]. *)
  Definition vertices_of {W} (g : graph W) : list S.elt := vertices g.
  (** [succs_of g u]: the successors of [u], each once, in the order of
      [S.elements]; [[]] if [u] is not a vertex. *)
  Definition succs_of  {W} (g : graph W) (u : S.elt) : list S.elt := succs g u.
  (** [preds_of g v]: the predecessors of [v], each once, in the order of
      [S.elements]; [[]] if [v] is not a vertex. As cheap as [succs_of]. *)
  Definition preds_of  {W} (g : graph W) (v : S.elt) : list S.elt := preds g v.
  (** The edges [(u, v)], each once: for each [u] in [vertices_of], its
      successors in turn. *)
  Definition edges_of  {W} (g : graph W) : list (S.elt * S.elt) := edges g.
  (** The weighted edges [((u, v), w)], in the order of [edges_of]. Edges
      without a weight are left out. *)
  Definition wedges_of {W} (g : graph W) : list (S.elt * S.elt * W) := wedges g.
End Make.
