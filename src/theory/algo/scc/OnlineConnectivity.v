(** * Connectivity, kept up to date as the graph grows

    An undirected graph and a union-find of its vertices, kept together: the
    classes of the union-find are the connected parts of the graph. Adding a
    vertex adds it to the union-find, in a class of its own; adding an edge
    joins the classes of its ends. So each of these takes about the time of
    a union, and [connected] that of a [same], where the offline way would
    traverse the graph, or find its components, again.

    Removing a vertex or an edge can split a class, which a union-find cannot
    do: [remove_vertex] and [remove_edge] build the union-find again from the
    graph, as [of_graph] does, in time [O(V + E)] or so.

    - [Connectivity] is the code, extracted to OCaml. It is a functor over an
      undirected graph ([UndirectedSig], model/UGraph.v), an equality on its
      vertices, and a union-find of them ([UnionFindOf], spec/UnionFind.v):
      any that keeps the laws, such as support/UnionFind.v.
    - [ConnectivityLaws] proves it. [ok c] says that the classes of [c] are
      the parts of its graph: [a] and [b] are in the same class exactly when
      [a] is a vertex and [b] can be reached from it. [empty] and [of_graph]
      give an [ok] one, and every operation keeps it ([ok_add_vertex],
      [ok_add_edge], ...). So:
      - [connected_spec]: [connected c x y] exactly when [x] is a vertex and
        [y] is [reachable] from it, in the words of the spec
        (spec/GraphPath.v);
      - [connected_tarjan]: exactly when the strongly connected components
        that Tarjan's algorithm gives, offline, have [x] and [y] in the same
        one (algo/scc/Scc.v): the online answer is the offline one.

    How it is proved: the classes of the union-find are specified as a
    relation, [part_union] joining two of them (model/UnionFind.v). Joining
    the vertices that a walk joins does the same when an edge is added
    ([joins_union]): a walk that uses the new edge goes to one of its ends
    in the old graph, and on from the other. *)

From Stdlib Require Import List Bool Relation_Operators Operators_Properties.
Import ListNotations.
From Fungi.spec Require Import Graph GraphPath.
From Fungi.spec Require UnionFind.
From Fungi.model Require Import Sigs View UGraph UnionFind.
From Fungi.algo.scc Require Strong Scc.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** Connectivity in the graphs of [U], with the union-find [UF] of their
    vertices, whose equality is [E]. *)
Module Connectivity (U : UndirectedSig) (E : EqSig with Definition t := U.elt)
    (UF : spec.UnionFind.UnionFindOf E).

  (** A graph, and the union-find of its connected parts. *)
  Record t (W : Type) : Type := Conn { graph : U.graph W; classes : UF.t }.
  Arguments Conn {W}.
  Arguments graph {W}.
  Arguments classes {W}.

  (** No vertices. *)
  Definition empty {W : Type} : t W := Conn U.empty UF.empty.

  (** [add_vertex v c]: [c] with the vertex [v], in a part of its own if it
      is new. *)
  Definition add_vertex {W : Type} (v : U.elt) (c : t W) : t W :=
    Conn (U.add_vertex v (graph c)) (UF.add v (classes c)).

  (** [add_edge u v c]: [c] with the edge [u - v], which joins the parts of
      [u] and [v]; [c] if either is not a vertex. *)
  Definition add_edge {W : Type} (u v : U.elt) (c : t W) : t W :=
    Conn (U.add_edge u v (graph c)) (UF.union u v (classes c)).

  (** [add_weight w u v c]: the same, with the weight [w] on the edge. *)
  Definition add_weight {W : Type} (w : W) (u v : U.elt) (c : t W) : t W :=
    Conn (U.add_weight w u v (graph c)) (UF.union u v (classes c)).

  (** The union-find of the parts of [g]: each vertex, then each edge. *)
  Definition classes_of {W : Type} (g : U.graph W) : UF.t :=
    fold_left (fun uf e => UF.union (fst e) (snd e) uf) (U.edges_of g)
      (fold_left (fun uf v => UF.add v uf) (U.vertices_of g) UF.empty).

  (** [of_graph g]: [g], with its parts, in time [O(V + E)] unions. *)
  Definition of_graph {W : Type} (g : U.graph W) : t W := Conn g (classes_of g).

  (** [remove_vertex v c]: [c] without [v] and its edges. The parts are
      found again, as [of_graph] does. *)
  Definition remove_vertex {W : Type} (v : U.elt) (c : t W) : t W :=
    of_graph (U.remove_vertex v (graph c)).

  (** [remove_edge u v c]: [c] without the edge [u - v]. The parts are found
      again, as [of_graph] does. *)
  Definition remove_edge {W : Type} (u v : U.elt) (c : t W) : t W :=
    of_graph (U.remove_edge u v (graph c)).

  (** [connected c x y]: whether [x] is a vertex and a walk joins it to
      [y]. *)
  Definition connected {W : Type} (c : t W) (x y : U.elt) : bool := UF.same x y (classes c).

  (** [representative c x]: a vertex of the part of [x], the same for the
      whole part; [None] if [x] is not a vertex. *)
  Definition representative {W : Type} (c : t W) (x : U.elt) : option U.elt := UF.find x (classes c).

  (** The number of parts. *)
  Definition count {W : Type} (c : t W) : nat := UF.count (classes c).
End Connectivity.

(** ** Joining along walks *)

(** What the proofs need of the parts, for any relation [A], the edges, on
    the vertices [vx]: [joins vx A a b] when [a] is a vertex and a walk
    along [A] leads from it to [b]. *)
Section Joins.
  Context {V : Type}.

  Definition joins (vx : V -> Prop) (A : V -> V -> Prop) (a b : V) : Prop :=
    vx a /\ clos_refl_trans V A a b.

  Lemma rt_impl (A B : V -> V -> Prop) a b : (forall x y, A x y -> B x y) ->
    clos_refl_trans V A a b -> clos_refl_trans V B a b.
  Proof.
    intros HAB Hr. induction Hr as [x y Hxy | x | x y z _ IH1 _ IH2].
    - apply rt_step, HAB, Hxy.
    - apply rt_refl.
    - exact (rt_trans _ _ _ _ _ IH1 IH2).
  Qed.

  (** The same vertices and edges join the same. *)
  Lemma joins_iff vx vy (A B : V -> V -> Prop) a b : (forall x, vx x <-> vy x) ->
    (forall x y, A x y <-> B x y) -> joins vx A a b <-> joins vy B a b.
  Proof.
    intros Hv HA. unfold joins. rewrite Hv.
    split; intros [Ha Hr]; (split; [exact Ha |]); revert Hr; apply rt_impl; intros x y; apply HA.
  Qed.

  (** A walk from where no edge starts goes nowhere. *)
  Lemma rt_stuck (A : V -> V -> Prop) a b : (forall y, ~ A a y) -> clos_refl_trans V A a b -> a = b.
  Proof.
    intros Hn Hr. apply clos_rt_rt1n in Hr. destruct Hr as [| y z Hy _]; [reflexivity |].
    exfalso. exact (Hn y Hy).
  Qed.

  Section Ends.
    Variable vx : V -> Prop.
    Variable A : V -> V -> Prop.
    Hypothesis Hend : forall x y, A x y -> vx y.

    (** A walk from a vertex ends at one. *)
    Lemma joins_end a b : joins vx A a b -> vx b.
    Proof.
      intros [Ha Hr]. apply clos_rt_rtn1 in Hr. destruct Hr as [| y z Hyz _]; [exact Ha | exact (Hend _ _ Hyz)].
    Qed.

    Lemma joins_refl a : vx a -> joins vx A a a.
    Proof. intro Ha. split; [exact Ha | apply rt_refl]. Qed.

    Lemma joins_step a b c : joins vx A a b -> A b c -> joins vx A a c.
    Proof. intros [Ha Hr] Hbc. split; [exact Ha | exact (rt_trans _ _ _ _ _ Hr (rt_step _ _ _ _ Hbc))]. Qed.

    Lemma joins_trans a b c : joins vx A a b -> joins vx A b c -> joins vx A a c.
    Proof. intros [Ha H1] [_ H2]. split; [exact Ha | exact (rt_trans _ _ _ _ _ H1 H2)]. Qed.
  End Ends.

  (** *** Adding a vertex *)

  (** With the vertex [v] added, and no edge, [v] joins itself, and nothing
      else changes: [part_add] (model/UnionFind.v). *)
  Lemma joins_add vx vx' (A : V -> V -> Prop) v a b : vx v \/ ~ vx v ->
    (forall x, vx' x <-> vx x \/ x = v) -> (forall x y, A x y -> vx x) ->
    joins vx' A a b <-> part_add v (joins vx A) a b.
  Proof.
    intros Hdec Hv Hstart. unfold part_add. split.
    - intros [Ha Hr]. apply Hv in Ha. destruct Ha as [Ha | Ea]; [left; split; assumption |]. subst a.
      destruct Hdec as [Hin | Hout]; [left; split; assumption |]. right. split; [reflexivity |].
      symmetry. apply (rt_stuck A); [| exact Hr]. intros y Hy. exact (Hout (Hstart _ _ Hy)).
    - intros [[Ha Hr] | [Ea Eb]]; subst.
      + split; [apply Hv; left; exact Ha | exact Hr].
      + split; [apply Hv; right; reflexivity | apply rt_refl].
  Qed.

  (** *** Adding an edge *)

  Section Union.
    Variable vx : V -> Prop.
    Variables (A A' : V -> V -> Prop) (u v : V).
    (** [A'] is [A] with the edge [u - v], both ways, if both are vertices. *)
    Hypothesis HA' : forall x y, A' x y <-> A x y \/ ((x = u /\ y = v \/ x = v /\ y = u) /\ vx u /\ vx v).
    Hypothesis Hend : forall x y, A x y -> vx y.

    Lemma end' x y : A' x y -> vx y.
    Proof.
      intro H. apply HA' in H. destruct H as [H | [[[_ ->] | [_ ->]] [Hu Hv]]];
        [exact (Hend _ _ H) | exact Hv | exact Hu].
    Qed.

    (** Joining along [A'] is joining along [A], with the parts of [u] and
        [v] joined: what [union u v] does to a union-find. *)
    Theorem joins_union a b : joins vx A' a b <-> part_union u v (joins vx A) a b.
    Proof.
      unfold part_union. split.
      - intros [Ha Hr]. apply clos_rt_rtn1 in Hr. induction Hr as [| y z Hyz _ IH].
        + left. apply joins_refl, Ha.
        + apply HA' in Hyz. destruct Hyz as [Hyz | [[[-> ->] | [-> ->]] [Hu Hv]]].
          * destruct IH as [H | [[H1 H2] | [H1 H2]]].
            -- left. exact (joins_step _ _ _ _ _ H Hyz).
            -- right. left. split; [exact H1 | exact (joins_step _ _ _ _ _ H2 Hyz)].
            -- right. right. split; [exact H1 | exact (joins_step _ _ _ _ _ H2 Hyz)].
          * destruct IH as [H | [[H1 _] | [H1 _]]].
            -- right. left. split; [exact H | apply joins_refl, Hv].
            -- right. left. split; [exact H1 | apply joins_refl, Hv].
            -- left. exact H1.
          * destruct IH as [H | [[H1 _] | [H1 _]]].
            -- right. right. split; [exact H | apply joins_refl, Hu].
            -- left. exact H1.
            -- right. right. split; [exact H1 | apply joins_refl, Hu].
      - assert (Himpl : forall x y, A x y -> A' x y) by (intros x y H; apply HA'; left; exact H).
        intros [[Ha Hr] | [[[Ha H1] [Hv H2]] | [[Ha H1] [Hu H2]]]].
        + split; [exact Ha | exact (rt_impl _ _ _ _ Himpl Hr)].
        + assert (Hu : vx u) by exact (joins_end _ _ Hend a u (conj Ha H1)).
          split; [exact Ha |]. apply (rt_trans _ _ _ u); [exact (rt_impl _ _ _ _ Himpl H1) |].
          apply (rt_trans _ _ _ v); [apply rt_step, HA'; right; auto | exact (rt_impl _ _ _ _ Himpl H2)].
        + assert (Hv : vx v) by exact (joins_end _ _ Hend a v (conj Ha H1)).
          split; [exact Ha |]. apply (rt_trans _ _ _ v); [exact (rt_impl _ _ _ _ Himpl H1) |].
          apply (rt_trans _ _ _ u); [apply rt_step, HA'; right; auto | exact (rt_impl _ _ _ _ Himpl H2)].
    Qed.
  End Union.
End Joins.

(** ** What is proved *)

(** [S] and [M], a set and a map of the vertices, are only for Tarjan's
    algorithm, to compare with ([connected_tarjan]). *)
Module ConnectivityLaws (U : UndirectedSig) (E : EqSig with Definition t := U.elt)
    (UF : spec.UnionFind.LawfulUnionFindOf E)
    (S : SetSig with Definition elt := U.elt) (M : MapSig with Definition key := U.elt).
  Include Connectivity U E UF.
  Module UV := UndirectedView U.
  Module SL := Scc.ComponentsLaws S M UV.

  (* the spec's view of a graph of [U], as [UV] has it *)
  #[local] Instance uops {W : Type} : GraphOps U.elt (U.graph W) :=
    @Build_GraphOps U.elt (U.graph W) (@U.vertices_of W) (@U.neighbours_of W).
  #[local] Instance uwf {W : Type} : GraphWf (U.graph W) := fun _ => True.
  #[local] Instance ulaws {W : Type} : @GraphLaws U.elt (U.graph W) uops uwf := @UV.laws W.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : U.graph W) (c : t W).

    (** The vertices and the edges, as relations. *)
    Definition hv g (x : U.elt) : Prop := U.has_vertex g x = true.
    Definition he g (x y : U.elt) : Prop := U.has_edge g x y = true.

    (** [joined g a b]: [a] is a vertex, and a walk leads from it to [b]. *)
    Definition joined g : U.elt -> U.elt -> Prop := joins (hv g) (he g).

    (** The invariant: the classes of the union-find are the parts. *)
    Definition ok c : Prop :=
      UF.inv (classes c) /\ forall a b, UF.same a b (classes c) = true <-> joined (graph c) a b.

    Lemma he_start g x y : he g x y -> hv g x.
    Proof. intro H. exact (proj1 (U.has_edge_vertex g x y H)). Qed.

    Lemma he_end g x y : he g x y -> hv g y.
    Proof. intro H. exact (proj2 (U.has_edge_vertex g x y H)). Qed.

    Lemma hv_dec g v : hv g v \/ ~ hv g v.
    Proof. unfold hv. destruct (U.has_vertex g v); [left; reflexivity | right; discriminate]. Qed.

    Lemma in_dec_vertex g x : vertex g x \/ ~ vertex g x.
    Proof. unfold vertex. cbn. rewrite U.vertices_of_spec. apply hv_dec. Qed.

    Lemma edge_he g x y : edge g x y <-> he g x y.
    Proof.
      unfold edge, vertex, he. cbn. rewrite U.neighbours_of_spec, U.vertices_of_spec.
      split; [tauto |]. intro He. split; [exact (proj1 (U.has_edge_vertex g x y He)) | exact He].
    Qed.

    Lemma ok_empty : ok empty.
    Proof.
      split; [apply UF.inv_empty |]. intros a b. cbn [classes graph empty].
      rewrite UF.same_empty. unfold part_empty. split; [intros [] |].
      intros [Ha _]. unfold hv in Ha. rewrite U.has_vertex_empty in Ha. discriminate.
    Qed.

    Lemma ok_add_vertex v c : ok c -> ok (add_vertex v c).
    Proof.
      intros [Hi Hs]. split; [apply UF.inv_add, Hi |]. intros a b. cbn [classes graph add_vertex].
      rewrite (UF.same_add v _ a b Hi). unfold joined.
      rewrite (joins_iff (hv (U.add_vertex v (graph c))) (hv (U.add_vertex v (graph c)))
                 (he (U.add_vertex v (graph c))) (he (graph c)));
        [| intro x; reflexivity | intros x y; unfold he; rewrite U.has_edge_add_vertex; reflexivity].
      rewrite (joins_add (hv (graph c))); [| apply hv_dec | intro x; apply U.has_vertex_add_vertex | apply he_start].
      unfold part_add. rewrite Hs. reflexivity.
    Qed.

    (** An edge [u - v] added, if both are vertices: the classes are joined
        as [union] joins them. *)
    Lemma ok_join c g' uf' u v : ok c -> UF.inv uf' ->
      (forall a b, UF.same a b uf' = true <-> part_union u v (fun a b => UF.same a b (classes c) = true) a b) ->
      (forall x, hv g' x <-> hv (graph c) x) ->
      (forall x y, he g' x y <-> he (graph c) x y \/
                                ((x = u /\ y = v \/ x = v /\ y = u) /\ hv (graph c) u /\ hv (graph c) v)) ->
      ok (Conn g' uf').
    Proof.
      intros [_ Hs] Hi Hu Hv He. split; [exact Hi |]. intros a b. cbn [classes graph].
      rewrite Hu. unfold joined.
      rewrite (joins_iff (hv g') (hv (graph c)) (he g') (he g')); [| exact Hv | intros x y; reflexivity].
      rewrite (joins_union (hv (graph c)) (he (graph c)) (he g') u v He (he_end (graph c))).
      unfold part_union. rewrite !Hs. reflexivity.
    Qed.

    Lemma ok_add_edge u v c : ok c -> ok (add_edge u v c).
    Proof.
      intros Hc. pose proof (proj1 Hc) as Hi. apply (ok_join c _ _ u v Hc).
      - apply UF.inv_union, Hi.
      - intros a b. apply UF.same_union, Hi.
      - intro x. unfold hv. rewrite U.has_vertex_add_edge. reflexivity.
      - intros x y. unfold he, hv. apply U.has_edge_add_edge.
    Qed.

    Lemma ok_add_weight w u v c : ok c -> ok (add_weight w u v c).
    Proof.
      intros Hc. pose proof (proj1 Hc) as Hi. apply (ok_join c _ _ u v Hc).
      - apply UF.inv_union, Hi.
      - intros a b. apply UF.same_union, Hi.
      - intro x. unfold hv. rewrite U.has_vertex_add_weight. reflexivity.
      - intros x y. unfold he, hv. apply U.has_edge_add_weight.
    Qed.

    (** **** From a whole graph *)

    Lemma singletons_ok vs : forall uf, UF.inv uf ->
      UF.inv (fold_left (fun uf v => UF.add v uf) vs uf) /\
      forall a b, UF.same a b (fold_left (fun uf v => UF.add v uf) vs uf) = true <->
                  UF.same a b uf = true \/ (In a vs /\ a = b).
    Proof.
      induction vs as [| v vs IH]; intros uf Hu; cbn [fold_left].
      - split; [exact Hu |]. intros a b. cbn [In]. tauto.
      - destruct (IH (UF.add v uf) (UF.inv_add v uf Hu)) as [Hi Hs]. split; [exact Hi |].
        intros a b. rewrite Hs, (UF.same_add v uf a b Hu). unfold part_add. cbn [In].
        split; [intros [[H | [-> ->]] | [Ha ->]]; auto |].
        intros [H | [[<- | Ha] ->]]; auto.
    Qed.

    (** The edges of a list, both ways. *)
    Definition along (l : list (U.elt * U.elt)) (x y : U.elt) : Prop := In (x, y) l \/ In (y, x) l.

    Lemma along_edges g x y : along (U.edges_of g) x y <-> he g x y.
    Proof. unfold along, he. rewrite U.edges_of_spec. reflexivity. Qed.

    Lemma edges_ok g : forall l2 l1 uf, l1 ++ l2 = U.edges_of g -> UF.inv uf ->
      (forall a b, UF.same a b uf = true <-> joins (hv g) (along l1) a b) ->
      UF.inv (fold_left (fun uf e => UF.union (fst e) (snd e) uf) l2 uf) /\
      forall a b, UF.same a b (fold_left (fun uf e => UF.union (fst e) (snd e) uf) l2 uf) = true <->
                  joins (hv g) (along (U.edges_of g)) a b.
    Proof.
      induction l2 as [| [x y] l2 IH]; intros l1 uf El Hi Hs; cbn [fold_left].
      - rewrite app_nil_r in El. subst l1. split; [exact Hi | exact Hs].
      - assert (Hxy : he g x y) by (apply along_edges; left; rewrite <- El; apply in_or_app; right; left; reflexivity).
        assert (Hsub : forall p, In p l1 -> In p (U.edges_of g)) by (intros p Hp; rewrite <- El; apply in_or_app; left; exact Hp).
        apply (IH (l1 ++ [(x, y)])); [rewrite <- app_assoc; exact El | apply UF.inv_union, Hi |].
        intros a b. cbn [fst snd]. rewrite (UF.same_union x y uf a b Hi).
        rewrite (joins_union (hv g) (along l1) (along (l1 ++ [(x, y)])) x y).
        + unfold part_union. rewrite !Hs. reflexivity.
        + intros p q. unfold along. rewrite !in_app_iff. cbn [In].
          split.
          * intros [[H | [E | []]] | [H | [E | []]]].
            -- left. left. exact H.
            -- injection E as Ex Ey. subst p q. right. split; [left; auto |]. split; [apply (he_start g x y Hxy) | apply (he_end g x y Hxy)].
            -- left. right. exact H.
            -- injection E as Ex Ey. subst p q. right. split; [right; auto |]. split; [apply (he_start g x y Hxy) | apply (he_end g x y Hxy)].
          * intros [[H | H] | [[[-> ->] | [-> ->]] _]]; auto.
        + intros p q [H | H].
          * apply (he_end g p q). apply along_edges. left. apply Hsub, H.
          * apply (he_start g q p). apply along_edges. left. apply Hsub, H.
    Qed.

    Lemma ok_of_graph g : ok (of_graph g).
    Proof.
      destruct (singletons_ok (U.vertices_of g) UF.empty UF.inv_empty) as [Hi0 Hs0].
      destruct (edges_ok g (U.edges_of g) [] _ eq_refl Hi0) as [Hi Hs].
      - intros a b. rewrite Hs0, UF.same_empty. unfold part_empty, joins, hv.
        rewrite <- U.vertices_of_spec. split.
        + intros [[] | [Ha ->]]. split; [exact Ha | apply rt_refl].
        + intros [Ha Hr]. right. split; [exact Ha |]. apply (rt_stuck (along [])); [| exact Hr].
          intros y [[] | []].
      - split; [exact Hi |]. intros a b. cbn [classes graph of_graph]. unfold classes_of.
        rewrite Hs. unfold joined. apply joins_iff; [intro x; reflexivity | apply along_edges].
    Qed.

    Lemma ok_remove_vertex v c : ok (remove_vertex v c).
    Proof. apply ok_of_graph. Qed.

    Lemma ok_remove_edge u v c : ok (remove_edge u v c).
    Proof. apply ok_of_graph. Qed.

    (** **** What [connected] gives *)

    (** [connected c x y] exactly when [x] is a vertex and [y] is [reachable]
        from it (spec/GraphPath.v). *)
    Theorem connected_spec c x y : ok c ->
      connected c x y = true <-> vertex (graph c) x /\ reachable (graph c) [x] y.
    Proof.
      intros [_ Hs]. unfold connected. rewrite Hs, reachable_one. unfold joined, joins, hv, vertex.
      cbn [vertices uops]. rewrite U.vertices_of_spec.
      split; intros [Hx Hr]; (split; [exact Hx |]); revert Hr; apply rt_impl; intros u v; apply edge_he.
    Qed.

    (** Every edge goes both ways, so does reaching. *)
    Lemma reachable_back g x y : reachable g [x] y -> reachable g [y] x.
    Proof.
      apply reachable_sym. intros u v. rewrite !edge_he. unfold he. rewrite U.has_edge_sym. auto.
    Qed.

    (** [connected] is what Tarjan's algorithm gives, offline: [x] and [y]
        are in the same strongly connected component of the graph, which,
        as every edge goes both ways, is its connected part. *)
    Theorem connected_tarjan c x y : ok c ->
      connected c x y = true <-> Strong.same_comp (SL.tarjan (graph c)) x y.
    Proof.
      intros Hc. rewrite (connected_spec c x y Hc).
      assert (Hcs : Strong.components (graph c) (SL.tarjan (graph c))) by exact (SL.tarjan_spec (graph c) I).
      destruct (in_dec_vertex (graph c) x) as [Hx | Hx].
      - rewrite (Strong.components_spec (graph c) _ x y Hcs Hx), Strong.strong_reachable.
        split; [intros [_ H]; split; [exact H | exact (reachable_back _ _ _ H)] | intros [H _]; split; [exact Hx | exact H]].
      - split; [intros [H _]; contradiction |]. intros (cp & Hcp & Hxc & _). exfalso. apply Hx.
        apply (Strong.comp_vertex _ _ Hcs). apply in_concat. exists cp. split; assumption.
    Qed.
  End Laws.
End ConnectivityLaws.
