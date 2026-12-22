(** * Finding a cycle

    A depth-first search that finds a cycle of a graph, or shows that it has
    none. It visits each vertex and each edge once, and is the same search for
    directed and undirected graphs.

    - [Search] is the search. It reads a graph only through the list of its
      vertices and the successors of each one, so any representation will do.
    - [Cycles] runs it on any graph that has the view of View.v, directed or
      undirected: [find_cycle] gives a cycle, if there is one, and [is_acyclic]
      says whether there is none.

    What is proved, for every well-formed graph of any lawful representation
    ([SearchLaws]), with [cycle] and [acyclic] from Cycle.v:
    - [find_cycle_sound]: what is found is a cycle;
    - [find_cycle_complete]: if nothing is found, there is no cycle;
    - [is_acyclic_spec]: so [is_acyclic] is right, both ways;
    - [is_acyclic_gequiv]: two representations of the same graph get the same
      answer.

    - [run_found] and [run_clear]: what [run] gives, a cycle, or, if there is
      none, a list of the vertices; in a directed graph, every edge goes
      forward in it ([forward]), so it is a topological order. TopoSort.v
      sorts with it.

    [CyclesLaws] states these for the extracted functions.

    How it works: the search goes as deep as it can from each vertex. A vertex
    is in one of three states: not seen yet; on the path from the start to where
    the search is now; or done, with everything after it seen. An edge to a
    vertex on the path closes a cycle: the path from there to here, and back. An
    edge to a vertex that is done leads nowhere new. The search lists each
    vertex when it is done, in front of the ones done before.

    In an undirected graph, the edge we came along also leads back to the path.
    It is not a cycle, so the search passes over it. That is the only
    difference between the two kinds. *)

From Stdlib Require Import List Bool Arith Lia Permutation.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphEquiv GraphUndirected.
From Fungi.model Require Import Sigs View.
From Fungi.algo.acyclic Require Export Cycle.

(** ** The search *)

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** What a search gives: a cycle, or the set of vertices that are done with
    the list of them, each listed when everything after it is: the last one
    done first. *)
Inductive outcome (V T : Type) : Type :=
| Found (c : list V)
| Clear (done : T) (order : list V).
Arguments Found {V T}.
Arguments Clear {V T}.

(** The search, with sets [S] of vertices. *)
Module Search (S : SetSig).

  (** [upto s path acc]: the vertices of [path] up to the first one in [s],
      reversed, in front of [acc]. *)
  Fixpoint upto (s : S.t) (path acc : list S.elt) : list S.elt :=
    match path with
    | []        => acc
    | x :: path => if S.mem x s then x :: acc else upto s path (x :: acc)
    end.

  (** [scan next path on up ws done acc]: follow the edges from the first
      vertex of [path] to each of [ws]. [next] searches from a vertex not seen
      yet. The set [on] has the vertices of [path]. The set [up] has the vertex
      to pass over, if there is one. [done] has the vertices that are done,
      and [acc] lists them. *)
  Fixpoint scan (next : S.elt -> S.t -> list S.elt -> outcome S.elt S.t) (path : list S.elt)
      (on up : S.t) (ws : list S.elt) (done : S.t) (acc : list S.elt) : outcome S.elt S.t :=
    match ws with
    | []      => Clear done acc
    | w :: ws =>
      if S.mem w up || S.mem w done then scan next path on up ws done acc
      else if S.mem w on then Found (upto (S.add w S.empty) path [])
      else match next w done acc with
           | Found c        => Found c
           | Clear done acc => scan next path on up ws done acc
           end
    end.

  (** [visit k succs fuel path on up v done acc]: search from [v], which was
      reached along [path], nearest vertex first, then list [v] in front of
      what is done. [fuel] is a list at least as long as the path can still
      get: its elements are not used, only its length, to show that the search
      ends. *)
  Fixpoint visit (k : kind) (succs : S.elt -> list S.elt) (fuel path : list S.elt)
      (on up : S.t) (v : S.elt) (done : S.t) (acc : list S.elt) : outcome S.elt S.t :=
    match fuel with
    | []        => Clear done acc
    | _ :: fuel =>
      let path := v :: path in
      let on   := S.add v on in
      let back := match k with OneWay => S.empty | TwoWay => S.add v S.empty end in
      match scan (visit k succs fuel path on back) path on up (succs v) done acc with
      | Found c        => Found c
      | Clear done acc => Clear (S.add v done) (v :: acc)
      end
    end.

  (** [run k vs succs]: search the graph with the vertices [vs] and the
      successors [succs]. If it has no cycle, every vertex is listed, and in a
      directed graph every edge goes forward in the list: it is a topological
      order (TopoSort.v). *)
  Definition run (k : kind) (vs : list S.elt) (succs : S.elt -> list S.elt) : outcome S.elt S.t :=
    scan (visit k succs vs [] S.empty S.empty) [] S.empty S.empty vs S.empty [].

  (** [search k vs succs]: a cycle of the graph with the vertices [vs] and the
      successors [succs], if it has one. *)
  Definition search (k : kind) (vs : list S.elt) (succs : S.elt -> list S.elt)
    : option (list S.elt) :=
    match run k vs succs with
    | Found c   => Some c
    | Clear _ _ => None
    end.
End Search.

(** ** It is right *)

(** The search, run on a graph of any lawful representation, and its proof. *)
Module SearchLaws (S : SetSig).
  Include Search S.
  Module SF := SetFacts S.

  Section Correct.
    Context {G : Type} {dec : DecEq S.elt}
            {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Implicit Types (k : kind) (u v w x : S.elt) (path l : list S.elt) (done on up : S.t).

    (** A cycle of [g], if it has one. *)
    Definition find_cycle k (g : G) : option (list S.elt) := search k (vertices g) (succs g).

    (** Whether [g] has no cycle. *)
    Definition is_acyclic k (g : G) : bool :=
      match find_cycle k g with Some _ => false | None => true end.

    Variables (k : kind) (g : G).
    Hypothesis Hwf : wf g.

    (** *** What holds during the search *)

    (** [path] leads to [v], nearest vertex first. *)
    Fixpoint leads path v : Prop :=
      match path with
      | []        => True
      | p :: path => edge g p v /\ leads path p
      end.

    (** [on] is [path] as a set. *)
    Definition on_spec on path : Prop := forall x, S.mem x on = true <-> In x path.

    (** [up] has the vertex before [v] on the path, if the graph is undirected. *)
    Definition up_spec up path : Prop :=
      forall x, S.mem x up = true <-> k = TwoWay /\ hd_error path = Some x.

    (** Ready to search from [v]. *)
    Record ready fuel path on up v : Prop := {
      r_vertex : vertex g v;
      r_nodup  : NoDup (v :: path);
      r_path   : incl path (vertices g);
      r_leads  : leads path v;
      r_on     : on_spec on path;
      r_up     : up_spec up path;
      r_fuel   : length (vertices g) <= length (fuel : list S.elt) + length path
    }.

    (** No vertex that is done is on a cycle. This is all that the proof needs
        to know about them. *)
    Definition clear done : Prop :=
      forall x, S.mem x done = true -> forall c, cycle k g c -> ~ In x c.

    (** [done] is [acc] as a set. [acc] lists each vertex once, and in a
        directed graph every edge from a vertex of [acc] goes to one after
        it. *)
    Record listed done acc : Prop := {
      l_done    : forall x, S.mem x done = true <-> In x acc;
      l_nodup   : NoDup acc;
      l_vertex  : incl acc (vertices g);
      l_forward : k = OneWay -> forward g acc
    }.

    (** What a search gives is right: a cycle, or more vertices that are done,
        none of them on [path], with [P] true of them. *)
    Definition right path done (P : S.t -> Prop) (o : outcome S.elt S.t) : Prop :=
      match o with
      | Found c          => cycle k g c
      | Clear done' acc' =>
          ((k = TwoWay -> undirected g) -> clear done -> clear done') /\
          listed done' acc' /\
          (forall x, S.mem x done = true -> S.mem x done' = true) /\
          (forall x, In x path -> S.mem x done' = false) /\
          P done'
      end.

    (** *** Closing a cycle *)

    Lemma upto_spec w path acc : In w path ->
      exists l1 l2, path = l1 ++ w :: l2 /\
                    upto (S.add w S.empty) path acc = w :: rev l1 ++ acc.
    Proof.
      revert acc. induction path as [| x path IH]; intros acc Hin; [contradiction |]. cbn.
      destruct (S.mem x (S.add w S.empty)) eqn:E.
      - apply SF.mem_single in E as ->. exists [], path. auto.
      - destruct Hin as [-> | Hin].
        { exfalso. rewrite (proj2 (SF.mem_single w w) eq_refl) in E. discriminate. }
        destruct (IH (x :: acc) Hin) as (l1 & l2 & -> & ->).
        exists (x :: l1), l2. split; [reflexivity |]. cbn. rewrite <- app_assoc. reflexivity.
    Qed.

    Lemma leads_walk l1 w l2 v : leads (l1 ++ w :: l2) v -> walk g w (rev l1 ++ [v]).
    Proof.
      revert v. induction l1 as [| p l1 IH]; intros v; cbn; intros [He Hl].
      - auto.
      - rewrite <- app_assoc. cbn. apply walk_split. split; [exact (IH p Hl) | cbn; auto].
    Qed.

    (** An edge from [v] to [w], which is on the path but not the vertex we came
        from, closes a cycle. *)
    Lemma close fuel path on up v w :
      ready fuel path on up v -> edge g v w -> S.mem w up = false -> In w (v :: path) ->
      cycle k g (upto (S.add w S.empty) (v :: path) []).
    Proof.
      intros Hr He Hup Hin. destruct (upto_spec w (v :: path) [] Hin) as (l1 & l2 & E & ->).
      rewrite app_nil_r. pose proof (r_nodup _ _ _ _ _ Hr) as Hn. rewrite E in Hn.
      assert (Hn' : NoDup (w :: rev l1)).
      { apply NoDup_remove in Hn as [Hn Hw]. constructor.
        - rewrite <- in_rev. intro Hin'. apply Hw, in_app_iff. now left.
        - exact (NoDup_rev (NoDup_app_remove_r _ _ Hn)). }
      destruct l1 as [| v' l1]; cbn in E; injection E as E1 E2.
      - subst w. cbn. split; [auto | split; [exact Hn' | discriminate]].
      - subst v'. pose proof (r_leads _ _ _ _ _ Hr) as Hl. rewrite E2 in Hl.
        split; [| split; [exact Hn' |]].
        + cbn. rewrite <- app_assoc. cbn. apply walk_split.
          split; [exact (leads_walk _ _ _ _ Hl) | cbn; auto].
        + (* two vertices: [w] is the one we came from *)
          intros Ek Hlen. cbn in Hlen. rewrite length_app, length_rev in Hlen. cbn in Hlen.
          destruct l1; [| cbn in Hlen; lia].
          enough (S.mem w up = true) by congruence.
          apply (r_up _ _ _ _ _ Hr). rewrite E2. auto.
    Qed.

    (** *** The search, step by step *)

    Lemma scan_right next path on up ws : forall done acc,
      listed done acc -> (forall x, In x path -> S.mem x done = false) ->
      (forall w, In w ws -> S.mem w up = false -> S.mem w on = true ->
         cycle k g (upto (S.add w S.empty) path [])) ->
      (forall w done acc, In w ws -> S.mem w on = false -> S.mem w done = false ->
         listed done acc -> (forall x, In x path -> S.mem x done = false) ->
         right path done (fun done' => S.mem w done' = true) (next w done acc)) ->
      right path done (fun done' => forall w, In w ws -> S.mem w up = true \/ S.mem w done' = true)
        (scan next path on up ws done acc).
    Proof.
      induction ws as [| w ws IH]; intros done acc Hl Hp Hon Hnext; cbn.
      { split; [auto | split; [exact Hl | split; [auto | split; [exact Hp | contradiction]]]]. }
      assert (IH' : forall done acc, listed done acc ->
                (forall x, In x path -> S.mem x done = false) ->
                right path done
                  (fun done' => forall w, In w ws -> S.mem w up = true \/ S.mem w done' = true)
                  (scan next path on up ws done acc)).
      { intros d a Hl' Hp'. apply IH; [exact Hl' | exact Hp' | |].
        - intros w' Hw'. apply Hon. now right.
        - intros w' d' a' Hw'. apply Hnext. now right. }
      clear IH. destruct (S.mem w up || S.mem w done) eqn:E.
      - specialize (IH' done acc Hl Hp).
        destruct (scan next path on up ws done acc) as [c | done' acc']; [exact IH' |].
        destruct IH' as (H1 & H2 & H3 & H4 & H5).
        split; [exact H1 | split; [exact H2 | split; [exact H3 | split; [exact H4 |]]]].
        intros x [<- | Hx]; [| exact (H5 x Hx)].
        apply orb_true_iff in E as [E | E]; [left; exact E | right; exact (H3 _ E)].
      - apply orb_false_iff in E as [Eu Ed]. destruct (S.mem w on) eqn:Eo.
        + apply Hon; [now left | exact Eu | exact Eo].
        + pose proof (Hnext w done acc (or_introl eq_refl) Eo Ed Hl Hp) as Hw.
          destruct (next w done acc) as [c | done1 acc1]; [exact Hw |].
          destruct Hw as (A1 & A2 & A3 & A4 & A5). specialize (IH' done1 acc1 A2 A4).
          destruct (scan next path on up ws done1 acc1) as [c | done' acc']; [exact IH' |].
          destruct IH' as (H1 & H2 & H3 & H4 & H5).
          split; [auto | split; [exact H2 | split; [auto | split; [exact H4 |]]]].
          intros x [<- | Hx]; [right; auto | auto].
    Qed.

    Lemma visit_right fuel : forall path on up v done acc,
      ready fuel path on up v -> listed done acc -> S.mem v done = false ->
      (forall x, In x path -> S.mem x done = false) ->
      right path done (fun done' => S.mem v done' = true)
        (visit k (succs g) fuel path on up v done acc).
    Proof.
      induction fuel as [| f fuel IH]; intros path on up v done acc Hr Hl Hv Hp.
      - (* the path would have more vertices than the graph *)
        exfalso.
        assert (Hi : incl (v :: path) (vertices g)).
        { intros x [<- | Hx]; [exact (r_vertex _ _ _ _ _ Hr) | exact (r_path _ _ _ _ _ Hr x Hx)]. }
        pose proof (NoDup_incl_length (r_nodup _ _ _ _ _ Hr) Hi) as Hlen.
        pose proof (r_fuel _ _ _ _ _ Hr) as Hf. cbn in *. lia.
      - cbn [visit].
        set (back := match k with OneWay => S.empty | TwoWay => S.add v S.empty end).
        assert (Hon : on_spec (S.add v on) (v :: path)).
        { intro x. rewrite S.mem_add, (r_on _ _ _ _ _ Hr x). cbn. intuition congruence. }
        assert (Hback : up_spec back (v :: path)).
        { intro x. unfold back. cbn. destruct k.
          - rewrite S.mem_empty. split; [discriminate | intros [E _]; discriminate].
          - rewrite SF.mem_single. split; [intros ->; auto | intros [_ E]; congruence]. }
        assert (He : forall w, In w (succs g v) -> edge g v w).
        { intros w Hw. exact (conj (r_vertex _ _ _ _ _ Hr) Hw). }
        assert (Hp' : forall x, In x (v :: path) -> S.mem x done = false).
        { intros x [<- | Hx]; [exact Hv | exact (Hp x Hx)]. }
        pose proof (scan_right (visit k (succs g) fuel (v :: path) (S.add v on) back)
                      (v :: path) (S.add v on) up (succs g v) done acc Hl Hp') as Hscan.
        match type of Hscan with ?A -> ?B -> _ => assert (HA : A); [| assert (HB : B)] end.
        + intros w Hw Hup Hin. apply Hon in Hin. exact (close _ _ _ _ _ _ Hr (He w Hw) Hup Hin).
        + intros w d a Hw Hno Hd Hl' Hp''. apply IH; [constructor | exact Hl' | exact Hd | exact Hp''].
          * exact (edge_vertex_r g v w Hwf (He w Hw)).
          * constructor; [| exact (r_nodup _ _ _ _ _ Hr)].
            intro Hin. apply Hon in Hin. congruence.
          * intros x [<- | Hx]; [exact (r_vertex _ _ _ _ _ Hr) | exact (r_path _ _ _ _ _ Hr x Hx)].
          * exact (conj (He w Hw) (r_leads _ _ _ _ _ Hr)).
          * exact Hon.
          * exact Hback.
          * pose proof (r_fuel _ _ _ _ _ Hr) as Hf. cbn in *. lia.
        + specialize (Hscan HA HB). clear HA HB.
          destruct (scan _ _ _ _ _ _ _) as [c | done1 acc1]; [exact Hscan |].
          destruct Hscan as (H1 & L & H2 & H3 & H4).
          assert (Hv1 : S.mem v done1 = false) by (apply H3; now left).
          split; [| split; [constructor | split; [| split]]].
          * (* a cycle through [v] goes on to a vertex that is done *)
            intros Hs Hd x Hx c Hc Hin. specialize (H1 Hs Hd).
            apply S.mem_add in Hx as [-> | Hx]; [| exact (H1 x Hx c Hc Hin)].
            destruct (cycle_next k g c v (hd_error path) Hs Hc Hin) as (w & Hvw & Hw & Hne).
            { intro E. pose proof (r_nodup _ _ _ _ _ Hr) as Hn. apply NoDup_cons_iff in Hn as [Hn _].
              apply Hn. destruct path; [discriminate E | injection E as ->; now left]. }
            destruct (H4 w (proj2 Hvw)) as [Hup | Hw'].
            -- apply (r_up _ _ _ _ _ Hr) in Hup as [Ek Eh]. exact (Hne Ek Eh).
            -- exact (H1 w Hw' c Hc Hw).
          * intro x. rewrite S.mem_add, (l_done _ _ L x). cbn. intuition congruence.
          * constructor; [| exact (l_nodup _ _ L)].
            intro Hin. apply (l_done _ _ L) in Hin. congruence.
          * intros x [<- | Hx]; [exact (r_vertex _ _ _ _ _ Hr) | exact (l_vertex _ _ L x Hx)].
          * (* everything after [v] is listed before it *)
            intros Ek [| y l1] x l2 E z Hz; cbn in E; injection E as -> E.
            -- subst l2. apply (l_done _ _ L).
               destruct (H4 z (proj2 Hz)) as [Hup | Hz']; [| exact Hz'].
               apply (r_up _ _ _ _ _ Hr) in Hup as [Ek' _]. congruence.
            -- exact (l_forward _ _ L Ek l1 x l2 E z Hz).
          * intros x Hx. apply S.mem_add. right. exact (H2 x Hx).
          * intros x Hx. rewrite <- not_true_iff_false. intro Hx'.
            apply S.mem_add in Hx' as [E | Hx'].
            -- subst x. pose proof (r_nodup _ _ _ _ _ Hr) as Hn. apply NoDup_cons_iff in Hn as [Hn _].
               exact (Hn Hx).
            -- rewrite (H3 x (or_intror Hx)) in Hx'. discriminate.
          * apply S.mem_add. left. reflexivity.
    Qed.

    Lemma run_right :
      match run k (vertices g) (succs g) with
      | Found c   => cycle k g c
      | Clear _ l => ((k = TwoWay -> undirected g) -> acyclic k g) /\
                     NoDup l /\ (forall x, vertex g x <-> In x l) /\ (k = OneWay -> forward g l)
      end.
    Proof.
      unfold run.
      assert (Hl0 : listed S.empty []).
      { constructor; [intro x; rewrite S.mem_empty; split; [discriminate | contradiction]
                     | constructor | intros x [] | intros _ [| ? ?] ? ? E; discriminate E]. }
      pose proof (scan_right (visit k (succs g) (vertices g) [] S.empty S.empty)
                    [] S.empty S.empty (vertices g) S.empty [] Hl0
                    (fun x Hx => match Hx with end)) as Hscan.
      match type of Hscan with ?A -> ?B -> _ => assert (HA : A); [| assert (HB : B)] end.
      - intros w _ _ Hw. rewrite S.mem_empty in Hw. discriminate.
      - intros v d a Hv _ Hd Hl Hp. apply visit_right; [constructor; cbn | exact Hl | exact Hd | exact Hp].
        + exact Hv.
        + constructor; [auto | constructor].
        + intros x [].
        + exact I.
        + intro x. rewrite S.mem_empty. split; [discriminate | contradiction].
        + intro x. rewrite S.mem_empty. split; [discriminate | intros [_ E]; discriminate].
        + lia.
      - specialize (Hscan HA HB). destruct (scan _ _ _ _ _ _ _) as [c | done l]; [exact Hscan |].
        destruct Hscan as (H1 & L & _ & _ & H5).
        split; [| split; [exact (l_nodup _ _ L) | split; [| exact (l_forward _ _ L)]]].
        + intros Hs [| x l'] Hc; [exact Hc |].
          assert (Hd : clear done).
          { apply (H1 Hs). intros y Hy. rewrite S.mem_empty in Hy. discriminate. }
          pose proof (cycle_vertex _ _ _ x Hc (or_introl eq_refl)) as Hx.
          destruct (H5 x Hx) as [E | E]; [rewrite S.mem_empty in E; discriminate |].
          exact (Hd x E _ Hc (or_introl eq_refl)).
        + intro x. split.
          * intro Hx. apply (l_done _ _ L).
            destruct (H5 x Hx) as [E | E]; [rewrite S.mem_empty in E; discriminate | exact E].
          * intro Hx. exact (l_vertex _ _ L x Hx).
    Qed.

    (** *** The theorems *)

    (** What is found is a cycle. *)
    Theorem find_cycle_sound c : find_cycle k g = Some c -> cycle k g c.
    Proof.
      unfold find_cycle, search. pose proof run_right as Hr.
      destruct (run _ _ _); [intro E; injection E as <-; exact Hr | discriminate].
    Qed.

    (** If nothing is found, there is no cycle. To search a graph as an
        undirected one, it must be one: every edge must go both ways. *)
    Theorem find_cycle_complete :
      (k = TwoWay -> undirected g) -> find_cycle k g = None -> acyclic k g.
    Proof.
      intro Hs. unfold find_cycle, search. pose proof run_right as Hr.
      destruct (run _ _ _); [discriminate | intros _; exact (proj1 Hr Hs)].
    Qed.

    (** [is_acyclic] says yes exactly when the graph is acyclic. *)
    Theorem is_acyclic_spec :
      (k = TwoWay -> undirected g) -> is_acyclic k g = true <-> acyclic k g.
    Proof.
      intro Hs. unfold is_acyclic. destruct (find_cycle k g) as [c |] eqn:E.
      - split; [discriminate |]. intro Ha. exfalso. exact (Ha c (find_cycle_sound c E)).
      - split; [intros _; exact (find_cycle_complete Hs E) | reflexivity].
    Qed.

    (** So whether a graph is acyclic can be decided. *)
    Definition acyclic_dec (Hs : k = TwoWay -> undirected g) : {acyclic k g} + {~ acyclic k g}.
    Proof.
      destruct (is_acyclic k g) eqn:E.
      - left. apply (is_acyclic_spec Hs), E.
      - right. intro Ha. apply (is_acyclic_spec Hs) in Ha. congruence.
    Defined.

    (** When the search finds a cycle, it is one. *)
    Theorem run_found c : run k (vertices g) (succs g) = Found c -> cycle k g c.
    Proof. intro E. pose proof run_right as Hr. rewrite E in Hr. exact Hr. Qed.

    (** When it finds none, it lists every vertex once. In a directed graph,
        every edge goes forward in the list. *)
    Theorem run_clear d l : run k (vertices g) (succs g) = Clear d l ->
      NoDup l /\ (forall x, vertex g x <-> In x l) /\ (k = OneWay -> forward g l).
    Proof. intro E. pose proof run_right as Hr. rewrite E in Hr. exact (proj2 Hr). Qed.
  End Correct.

  (** The same graph gets the same answer in any two representations. The cycle
      that is found may differ, as it depends on the order of the vertices. *)
  Theorem is_acyclic_gequiv {G1 G2 : Type} {dec : DecEq S.elt}
      `{GraphLaws S.elt G1} `{GraphLaws S.elt G2} k (g1 : G1) (g2 : G2) :
    wf g1 -> wf g2 -> (k = TwoWay -> undirected g1) -> gequiv g1 g2 ->
    is_acyclic k g1 = is_acyclic k g2.
  Proof.
    intros W1 W2 Hs He. apply eq_iff_eq_true.
    assert (Hs2 : k = TwoWay -> undirected g2).
    { intros Ek u v Hu. apply He, (Hs Ek), He, Hu. }
    rewrite (is_acyclic_spec k g1 W1 Hs), (is_acyclic_spec k g2 W2 Hs2).
    apply acyclic_gequiv, He.
  Qed.
End SearchLaws.

(** ** Over a view of the graph *)

(** Finding a cycle in the graph [G], with sets [S] of its vertices. From OCaml,
    use [Acyclic.Make], which makes the sets from the order in the view. *)
Module Cycles (S : SetSig) (G : ViewSig with Definition elt := S.elt).
  Module Run := Search S.

  (** [find_cycle g]: the vertices of a cycle of [g] in order, each once; [None]
      if [g] has no cycle. Each vertex has an edge to the next, and the last to
      the first. In an undirected graph, going along an edge and back is not a
      cycle, so there are at least three vertices, or one with an edge to
      itself. *)
  Definition find_cycle {W : Type} (g : G.graph W) : option (list S.elt) :=
    Run.search G.kind (G.vertices_of g) (G.succs_of g).

  (** [is_acyclic g]: whether [g] has no cycle. *)
  Definition is_acyclic {W : Type} (g : G.graph W) : bool :=
    match find_cycle g with Some _ => false | None => true end.
End Cycles.

(** The extracted functions are right, for every graph that keeps the laws of the
    view. [DirectedView] and [UndirectedView] give one for each model. *)
Module CyclesLaws (S : SetSig) (G : LawfulViewSig with Definition elt := S.elt).
  Include Cycles S G.
  Module Any := SearchLaws S.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.
  Module SF := SetFacts S.

  (** The sets tell vertices apart, so the view need not. *)
  #[local] Instance eq_dec : DecEq S.elt := SF.eq_dec.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (c : list S.elt).

    (** What is found is a cycle. *)
    Theorem find_cycle_sound g c : G.inv g -> find_cycle g = Some c -> cycle G.kind g c.
    Proof. exact (fun Hwf => Any.find_cycle_sound G.kind g Hwf c). Qed.

    (** If nothing is found, there is no cycle. *)
    Theorem find_cycle_complete g : G.inv g -> find_cycle g = None -> acyclic G.kind g.
    Proof.
      intro Hwf. exact (Any.find_cycle_complete G.kind g Hwf (fun Ek => G.two_way g Ek Hwf)).
    Qed.

    (** [is_acyclic] says yes exactly when the graph is acyclic. *)
    Theorem is_acyclic_spec g : G.inv g -> is_acyclic g = true <-> acyclic G.kind g.
    Proof.
      intro Hwf. exact (Any.is_acyclic_spec G.kind g Hwf (fun Ek => G.two_way g Ek Hwf)).
    Qed.
  End Laws.
End CyclesLaws.
