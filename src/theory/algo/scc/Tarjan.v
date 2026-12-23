(** * Tarjan's algorithm

    The strongly connected components of a directed graph, in one
    depth-first search. Each vertex gets a number when the search first
    reaches it, and goes on a stack. When the search is done with a vertex
    [v], [low] is the least number of a vertex on the stack that an edge
    reaches from [v] or from a vertex the search reached from [v]. If no
    such vertex comes before [v] ([low] is the number of [v]), [v] is the
    first vertex of its component that the search reached, and the vertices
    above it on the stack, with it, are the component: they come off the
    stack, together.

    A component comes out only once every component it has an edge to has:
    each is put in front of those out before, so the list is in a
    topological order ([components] of Strong.v).

    Why it is right, with [P] the path of the search, from the start to
    where it is now:
    - every vertex on the stack reaches a vertex of [P] numbered no later
      than it ([t_down]); and a vertex of [P] reaches every vertex on the
      stack numbered after it ([t_up]): it was reached from it;
    - the components out are closed: an edge from one goes to one
      ([t_sink]);
    - [low] is at most the number of every vertex on the stack, numbered
      before [v], that an edge reaches from a vertex numbered from [v] on
      ([low_all]).
    So when [low] is the number of [v], what is above [v] on the stack
    reaches [v] and is reached from it; and a walk from [v] back to [v]
    cannot leave what is above it on the stack: not to a vertex numbered
    before [v], which [low] would have seen, nor to a component out, which
    is closed.

    [TarjanLaws] proves [tarjan_spec]: for every well-formed graph of any
    lawful representation, [tarjan] gives its [components].

    Time: [O((n + m) log n)] for [n] vertices and [m] edges, with sets and
    maps that take [O(log n)]. *)

From Stdlib Require Import List Bool Arith Lia Permutation Relation_Operators.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphEquiv.
From Fungi.model Require Import Sigs.
From Fungi.algo.scc Require Export Strong.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

(** With sets [S] of vertices, and maps [M] from them. *)
Module Tarjan (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** The state of the search: the number of each vertex reached, the stack
      with the number of each vertex on it, the last on top, the vertices in
      a component, the components, the last out first, and the next
      number. *)
  Definition env : Type := (M.t nat * list (S.elt * nat) * S.t * list (list S.elt) * nat)%type.

  (* a tuple, not a record: two copies of this module have the same [env] *)
  Definition mkEnv (ix : M.t nat) (st : list (S.elt * nat)) (pl : S.t) (cs : list (list S.elt))
      (n : nat) : env := (ix, st, pl, cs, n).
  Definition index  (e : env) : M.t nat               := fst (fst (fst (fst e))).
  Definition stack  (e : env) : list (S.elt * nat)    := snd (fst (fst (fst e))).
  Definition placed (e : env) : S.t                   := snd (fst (fst e)).
  Definition comps  (e : env) : list (list S.elt)     := snd (fst e).
  Definition count  (e : env) : nat                   := snd e.

  (** [pop k st c pl]: the vertices on top of [st] numbered [k] or more, in
      front of [c], the rest of [st], and [pl] with those vertices. *)
  Fixpoint pop (k : nat) (st : list (S.elt * nat)) (c : list S.elt) (pl : S.t)
    : list S.elt * list (S.elt * nat) * S.t :=
    match st with
    | []            => (c, [], pl)
    | (x, i) :: st' => if Init.Nat.leb k i then pop k st' (x :: c) (S.add x pl) else (c, st, pl)
    end.

  (** [scan next ws m e]: follow the edges to each of [ws]. [next] searches
      from a vertex not reached yet. [m] is the least number found so far. *)
  Fixpoint scan (next : S.elt -> env -> nat * env) (ws : list S.elt) (m : nat) (e : env)
    : nat * env :=
    match ws with
    | []      => (m, e)
    | w :: ws =>
      match M.find_opt w (index e) with
      | None   => let (m', e') := next w e in scan next ws (Init.Nat.min m m') e'
      | Some i => if S.mem w (placed e) then scan next ws m e
                  else scan next ws (Init.Nat.min m i) e
      end
    end.

  (** [visit succs fuel v e]: number [v], put it on the stack, search from
      it, and give [low]. If [low] is the number of [v], the vertices on the
      stack from [v] up are a component. [fuel] is a list as long as the
      search can still go deep: only its length is used, to show that the
      search ends. *)
  Fixpoint visit (succs : S.elt -> list S.elt) (fuel : list S.elt) (v : S.elt) (e : env)
    : nat * env :=
    match fuel with
    | []        => (count e, e)
    | _ :: fuel =>
      let k  := count e in
      let e1 := mkEnv (M.add v k (index e)) ((v, k) :: stack e) (placed e) (comps e) (S k) in
      let (m, e2) := scan (visit succs fuel) (succs v) k e1 in
      if Init.Nat.ltb m k then (m, e2)
      else let '(c, st, pl) := pop k (stack e2) [] (placed e2) in
           (k, mkEnv (index e2) st pl (c :: comps e2) (count e2))
    end.

  (** Nothing reached yet. *)
  Definition start : env := mkEnv M.empty [] S.empty [] 0.

  (** [tarjan vs succs]: the strongly connected components of the graph with
      the vertices [vs] and the successors [succs], in a topological order. *)
  Definition tarjan (vs : list S.elt) (succs : S.elt -> list S.elt) : list (list S.elt) :=
    comps (snd (scan (visit succs vs) vs 0 start)).
End Tarjan.

(** ** It is right *)

Module TarjanLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include Tarjan S M.
  Module SF := SetFacts S.

  (** [st] is numbered from the top down, each number below the one
      above. *)
  Fixpoint desc (st : list (S.elt * nat)) : Prop :=
    match st with
    | []           => True
    | (_, i) :: st => (forall y j, In (y, j) st -> j < i) /\ desc st
    end.

  Lemma pop_spec k : forall st c pl, desc st ->
    exists s, st = s ++ snd (fst (pop k st c pl)) /\
      (forall x i, In (x, i) s -> k <= i) /\
      (forall x i, In (x, i) (snd (fst (pop k st c pl))) -> i < k) /\
      fst (fst (pop k st c pl)) = rev (map fst s) ++ c /\
      (forall x, S.mem x (snd (pop k st c pl)) = true <-> S.mem x pl = true \/ In x (map fst s)).
  Proof.
    induction st as [| [x i] st IH]; intros c pl Hd; cbn [pop].
    { exists []. cbn. split; [reflexivity |]. split; [intros ? ? [] |].
      split; [intros ? ? [] |]. split; [reflexivity | tauto]. }
    destruct Hd as [Hlt Hd]. destruct (Nat.leb k i) eqn:Ek.
    - apply Nat.leb_le in Ek.
      destruct (IH (x :: c) (S.add x pl) Hd) as (s & E & H1 & H2 & H3 & H4).
      exists ((x, i) :: s). split; [cbn; f_equal; exact E |].
      split; [intros y j [[= <- <-] | Hy]; [exact Ek | exact (H1 y j Hy)] |].
      split; [exact H2 |]. split.
      + rewrite H3. cbn. rewrite <- app_assoc. reflexivity.
      + intro y. rewrite H4, SF.mem_add_iff. cbn. tauto.
    - apply Nat.leb_gt in Ek. exists []. cbn. split; [reflexivity |].
      split; [intros ? ? [] |]. split.
      + intros y j [[= <- <-] | Hy]; [exact Ek | specialize (Hlt y j Hy); lia].
      + split; [reflexivity | tauto].
  Qed.

  (** A list cut where a test stops holding is cut in one way only. *)
  Lemma split_unique {A : Type} (p : A -> Prop) (a b a' b' : list A) :
    (forall x, In x a -> p x) -> (forall x, In x b -> ~ p x) ->
    (forall x, In x a' -> p x) -> (forall x, In x b' -> ~ p x) ->
    a ++ b = a' ++ b' -> a = a' /\ b = b'.
  Proof.
    revert a'. induction a as [| x a IH]; intros [| y a'] Ha Hb Ha' Hb' E; cbn in E.
    - auto.
    - exfalso. subst b. exact (Hb y (or_introl eq_refl) (Ha' y (or_introl eq_refl))).
    - exfalso. subst b'. exact (Hb' x (or_introl eq_refl) (Ha x (or_introl eq_refl))).
    - injection E as -> E. destruct (IH a' (fun z Hz => Ha z (or_intror Hz)) Hb
                                      (fun z Hz => Ha' z (or_intror Hz)) Hb' E) as [-> ->]. auto.
  Qed.

  Section Correct.
    Context {G : Type} {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Variable (g : G).
    Hypothesis Hwf : wf g.
    Implicit Types (u v w x y z p : S.elt) (P : list S.elt) (e : env).

    (** [path] leads to [v], nearest vertex first. *)
    Fixpoint leads (path : list S.elt) v : Prop :=
      match path with
      | []        => True
      | q :: path => edge g q v /\ leads path q
      end.

    Lemma leads_reach path v : leads path v -> forall p, In p path -> reaches g p v.
    Proof.
      revert v. induction path as [| q path IH]; intros v Hl p Hp; [destruct Hp |].
      destruct Hl as [He Hl]. destruct Hp as [-> | Hp]; [exact (reaches_edge g p v He) |].
      exact (reaches_trans g p q v (IH q Hl p Hp) (reaches_edge g q v He)).
    Qed.

    (** The vertices on the stack. *)
    Definition St e : list S.elt := map fst (stack e).

    (** [x] has a number. *)
    Definition seen e x : Prop := exists i, M.find_opt x (index e) = Some i.

    (** What holds during the search, with [P] the path. *)
    Record tstate P e : Prop := {
      t_seen   : forall x, seen e x <-> In x (St e) \/ In x (concat (comps e));
      t_placed : forall x, S.mem x (placed e) = true <-> In x (concat (comps e));
      t_index  : forall x i, In (x, i) (stack e) -> M.find_opt x (index e) = Some i;
      t_inj    : forall x y i, M.find_opt x (index e) = Some i -> M.find_opt y (index e) = Some i -> x = y;
      t_desc   : desc (stack e);
      t_count  : forall x i, M.find_opt x (index e) = Some i -> i < count e;
      t_nodup  : NoDup (St e ++ concat (comps e));
      t_vertex : forall x, seen e x -> vertex g x;
      t_path   : incl P (St e);
      t_closed : forall x y, (In x (St e) /\ ~ In x P) \/ In x (concat (comps e)) ->
                 edge g x y -> seen e y;
      t_down   : forall z i, In (z, i) (stack e) ->
                 exists p j, In p P /\ M.find_opt p (index e) = Some j /\ j <= i /\ reaches g z p;
      t_up     : forall z i p j, In (z, i) (stack e) -> In p P -> M.find_opt p (index e) = Some j ->
                 j <= i -> reaches g p z;
      t_sink   : forall x y, In x (concat (comps e)) -> edge g x y -> In y (concat (comps e));
      t_ne     : forall c, In c (comps e) -> c <> [];
      t_strong : forall c x y, In c (comps e) -> In x c -> In y c -> strong g x y;
      t_whole  : forall x z, In x (concat (comps e)) -> strong g x z -> In z (concat (comps e));
      t_fwd    : comps_forward g (comps e)
    }.

    (** How the state grows in a search: numbers stay, new ones come after
        the old, the stack grows on top with new vertices, and new
        components come in front. *)
    Record grows e e' : Prop := {
      gr_index : forall x i, M.find_opt x (index e) = Some i -> M.find_opt x (index e') = Some i;
      gr_new   : forall x i, M.find_opt x (index e') = Some i -> M.find_opt x (index e) = None ->
                 count e <= i;
      gr_stack : exists s, stack e' = s ++ stack e /\
                 forall y j, In (y, j) s -> M.find_opt y (index e) = None /\ count e <= j;
      gr_comps : exists cs, comps e' = cs ++ comps e;
      gr_count : count e <= count e'
    }.

    Lemma grows_refl e : grows e e.
    Proof.
      constructor; auto.
      - intros x i H1 H2. congruence.
      - exists []. split; [reflexivity | intros ? ? []].
      - exists []. reflexivity.
    Qed.

    Lemma grows_trans e1 e2 e3 : grows e1 e2 -> grows e2 e3 -> grows e1 e3.
    Proof.
      intros [I1 N1 [s1 [S1 F1]] [c1 C1] K1] [I2 N2 [s2 [S2 F2]] [c2 C2] K2]. constructor.
      - auto.
      - intros x i H3 H1. destruct (M.find_opt x (index e2)) as [i' |] eqn:E2.
        + rewrite (I2 x i' E2) in H3. injection H3 as <-. exact (N1 x i' E2 H1).
        + specialize (N2 x i H3 E2). lia.
      - exists (s2 ++ s1). rewrite S2, S1, app_assoc. split; [reflexivity |].
        intros y j Hy. apply in_app_iff in Hy as [Hy | Hy]; [| exact (F1 y j Hy)].
        destruct (F2 y j Hy) as [Hn Hc]. split; [| lia].
        destruct (M.find_opt y (index e1)) as [i |] eqn:E; [| reflexivity].
        rewrite (I1 y i E) in Hn. discriminate.
      - exists (c2 ++ c1). rewrite C2, C1, app_assoc. reflexivity.
      - lia.
    Qed.

    (** [m] is at most the number of every vertex on the stack, numbered
        before [k], that an edge reaches from a vertex numbered from [k] on. *)
    Definition low_all k m e : Prop :=
      forall x i y j, M.find_opt x (index e) = Some i -> k <= i -> edge g x y ->
      In (y, j) (stack e) -> j < k -> m <= j.

    (** The same, but from the vertices numbered after [k]; and [m <= k]. *)
    Definition low_ok k m e : Prop :=
      m <= k /\ forall x i y j, M.find_opt x (index e) = Some i -> k < i -> edge g x y ->
      In (y, j) (stack e) -> j < k -> m <= j.

    (** [m] is [k], or the number of a vertex on the stack that [R] holds of. *)
    Definition low_reach (R : S.elt -> Prop) k m e : Prop :=
      m = k \/ (m < k /\ exists y, In (y, m) (stack e) /\ R y).

    (** *** Small facts about a state *)

    Lemma in_St e x : In x (St e) <-> exists i, In (x, i) (stack e).
    Proof.
      unfold St. rewrite in_map_iff. split.
      - intros ([y i] & <- & H). now exists i.
      - intros [i H]. now exists (x, i).
    Qed.

    Lemma comps_reach P e x y : tstate P e -> In x (concat (comps e)) -> reaches g x y ->
      In y (concat (comps e)).
    Proof.
      intros Ht Hx Hr. revert y Hr.
      apply (reaches_ind_r g (fun y => In y (concat (comps e))) x); [exact Hx |].
      intros y z _ Hyz Hy. exact (t_sink _ _ Ht y z Hy Hyz).
    Qed.

    Lemma stack_not_placed P e x i : tstate P e -> In (x, i) (stack e) -> ~ In x (concat (comps e)).
    Proof.
      intros Ht Hx Hc. apply (nodup_app_apart (St e) _ x (t_nodup _ _ Ht)); [| exact Hc].
      apply in_St. now exists i.
    Qed.

    (** A vertex reached, not in a component, is on the stack with its
        number. *)
    Lemma seen_stack P e x i : tstate P e -> M.find_opt x (index e) = Some i ->
      S.mem x (placed e) = false -> In (x, i) (stack e).
    Proof.
      intros Ht Hi Hp. assert (Hs : seen e x) by (now exists i).
      apply (t_seen _ _ Ht) in Hs as [Hs | Hs].
      - apply in_St in Hs as [i' Hi']. rewrite (t_index _ _ Ht x i' Hi') in Hi.
        injection Hi as ->. exact Hi'.
      - apply (t_placed _ _ Ht) in Hs. congruence.
    Qed.

    (** *** Following the edges from one vertex *)

    (** What searching from a vertex not reached does, with the path [Q]. *)
    Definition visits Q (next : S.elt -> env -> nat * env) : Prop :=
      forall w e, vertex g w -> leads Q w -> ~ seen e w -> NoDup Q -> tstate Q e ->
      tstate Q (snd (next w e)) /\ grows e (snd (next w e)) /\
      M.find_opt w (index (snd (next w e))) = Some (count e) /\
      fst (next w e) <= count e /\
      low_all (count e) (fst (next w e)) (snd (next w e)) /\
      low_reach (reaches g w) (count e) (fst (next w e)) (snd (next w e)).

    Lemma scan_spec Q (R : S.elt -> Prop) k next : visits Q next -> NoDup Q ->
      forall ws m e,
      (forall w, In w ws -> vertex g w /\ leads Q w /\ (0 < k -> forall y, reaches g w y -> R y)) ->
      tstate Q e -> k <= count e -> low_ok k m e -> low_reach R k m e ->
      tstate Q (snd (scan next ws m e)) /\ grows e (snd (scan next ws m e)) /\
      low_ok k (fst (scan next ws m e)) (snd (scan next ws m e)) /\
      low_reach R k (fst (scan next ws m e)) (snd (scan next ws m e)) /\
      fst (scan next ws m e) <= m /\
      (forall w, In w ws -> seen (snd (scan next ws m e)) w) /\
      (forall w j, In w ws -> In (w, j) (stack (snd (scan next ws m e))) -> j < k ->
                   fst (scan next ws m e) <= j).
    Proof.
      intros Hn HQ ws. induction ws as [| w ws IH]; intros m e Hws Ht Hk Hlo Hlr.
      { cbn. split; [exact Ht |]. split; [apply grows_refl |]. split; [exact Hlo |].
        split; [exact Hlr |]. split; [lia |]. split; intros w; [intros [] | intros j []]. }
      assert (Hws' : forall w, In w ws -> vertex g w /\ leads Q w /\ (0 < k -> forall y, reaches g w y -> R y))
        by (intros x Hx; exact (Hws x (or_intror Hx))).
      destruct (Hws w (or_introl eq_refl)) as (Hwv & Hwl & HwR).
      (* one step: the edge to [w] *)
      assert (Step : exists m1 e1, scan next (w :: ws) m e = scan next ws m1 e1 /\
                tstate Q e1 /\ grows e e1 /\ k <= count e1 /\ low_ok k m1 e1 /\ low_reach R k m1 e1 /\
                m1 <= m /\ seen e1 w /\ (forall j, In (w, j) (stack e1) -> j < k -> m1 <= j)).
      { cbn [scan]. destruct (M.find_opt w (index e)) as [i |] eqn:Ei.
        - destruct (S.mem w (placed e)) eqn:Ep.
          + exists m, e. split; [reflexivity |]. split; [exact Ht |]. split; [apply grows_refl |].
            split; [exact Hk |]. split; [exact Hlo |]. split; [exact Hlr |]. split; [lia |].
            split; [now exists i |].
            intros j Hj. exfalso. apply (t_placed _ _ Ht) in Ep. exact (stack_not_placed Q e w j Ht Hj Ep).
          + exists (Init.Nat.min m i), e. split; [reflexivity |]. split; [exact Ht |].
            split; [apply grows_refl |]. split; [exact Hk |].
            pose proof (seen_stack Q e w i Ht Ei Ep) as Hwi.
            split; [destruct Hlo as [Hmk Hlo]; split; [lia |];
                    intros x i' y j H1 H2 H3 H4 H5; specialize (Hlo x i' y j H1 H2 H3 H4 H5); lia |].
            split.
            * destruct (Nat.le_gt_cases m i) as [Hmi | Hmi].
              -- rewrite Nat.min_l by exact Hmi. exact Hlr.
              -- rewrite Nat.min_r by lia. right. destruct Hlo as [Hmk _]. split; [lia |].
                 exists w. split; [exact Hwi | apply (HwR ltac:(lia) w), reaches_refl].
            * split; [lia |]. split; [now exists i |].
              intros j Hj _. rewrite (t_index _ _ Ht w j Hj) in Ei. injection Ei as ->. lia.
        - assert (Hnot : ~ seen e w) by (intros [i Hi]; congruence).
          destruct (Hn w e Hwv Hwl Hnot HQ Ht) as (K1 & K2 & K3 & K4 & K5 & K6).
          destruct (next w e) as [m' e'] eqn:En. cbn in K1, K2, K3, K4, K5, K6.
          exists (Init.Nat.min m m'), e'. split; [reflexivity |]. split; [exact K1 |].
          split; [exact K2 |]. split; [pose proof (gr_count _ _ K2); lia |].
          destruct (gr_stack _ _ K2) as (s & Es & Fs).
          assert (Hold : forall y j, In (y, j) (stack e') -> j < k -> In (y, j) (stack e)).
          { intros y j Hy Hj. rewrite Es in Hy. apply in_app_iff in Hy as [Hy | Hy]; [| exact Hy].
            destruct (Fs y j Hy) as [_ Hc]. lia. }
          split.
          { destruct Hlo as [Hmk Hlo]. split; [lia |].
            intros x i y j Hx Hki Hxy Hy Hj. pose proof (Hold y j Hy Hj) as Hy0.
            destruct (M.find_opt x (index e)) as [i0 |] eqn:Ex.
            - rewrite (gr_index _ _ K2 x i0 Ex) in Hx. injection Hx as Hii. subst i0.
              specialize (Hlo x i y j Ex Hki Hxy Hy0 Hj). lia.
            - pose proof (gr_new _ _ K2 x i Hx Ex) as Hci.
              specialize (K5 x i y j Hx Hci Hxy Hy ltac:(lia)). lia. }
          split.
          { destruct (Nat.le_gt_cases m m') as [Hmm | Hmm].
            - rewrite Nat.min_l by exact Hmm. destruct Hlr as [-> | (Hlt & y & Hy & HRy)]; [now left |].
              right. split; [exact Hlt |]. exists y. split; [rewrite Es; apply in_app_iff; now right | exact HRy].
            - rewrite Nat.min_r by lia. destruct Hlo as [Hmk _]. right.
              destruct K6 as [Eq | (Hlt & y & Hy & Hwy)]; [lia |].
              split; [lia |]. exists y. split; [exact Hy | exact (HwR ltac:(lia) y Hwy)]. }
          split; [lia |]. split; [now exists (count e) |].
          intros j Hj Hjk. rewrite (t_index _ _ K1 w j Hj) in K3. injection K3 as ->. lia. }
      destruct Step as (m1 & e1 & Eq & H1 & H2 & H3 & H4 & H5 & H6 & H7 & H8).
      rewrite Eq.
      destruct (IH m1 e1 Hws' H1 H3 H4 H5) as (J1 & J2 & J3 & J4 & J5 & J6 & J7).
      split; [exact J1 |]. split; [exact (grows_trans _ _ _ H2 J2) |].
      split; [exact J3 |]. split; [exact J4 |]. split; [lia |]. split.
      - intros x [Ex | Hx]; [subst x | exact (J6 x Hx)].
        destruct H7 as [iw Hiw]. exists iw. exact (gr_index _ _ J2 w iw Hiw).
      - intros x j [Ex | Hx] Hj Hjk; [subst x | exact (J7 x j Hx Hj Hjk)].
        destruct (gr_stack _ _ J2) as (s & Es & Fs). rewrite Es in Hj.
        apply in_app_iff in Hj as [Hj | Hj].
        + destruct (Fs w j Hj) as [Hnone _]. destruct H7 as [iw Hiw]. congruence.
        + specialize (H8 j Hj Hjk). lia.
    Qed.

    (** *** Searching from a vertex *)

    Lemma visit_spec fuel : forall P, length (vertices g) <= length fuel + length P ->
      visits P (visit (succs g) fuel).
    Proof.
      induction fuel as [| f fuel IH]; intros P Hlen v e Hv Hl Hns HP Ht.
      { exfalso.
        assert (HvP : ~ In v P).
        { intro Hin. apply Hns, (t_seen _ _ Ht). left. exact (t_path _ _ Ht v Hin). }
        assert (Hinc : incl (v :: P) (vertices g)).
        { intros x [<- | Hx]; [exact Hv |]. apply (t_vertex _ _ Ht), (t_seen _ _ Ht). left. exact (t_path _ _ Ht x Hx). }
        pose proof (NoDup_incl_length (NoDup_cons v HvP HP) Hinc). cbn in *. lia. }
      cbn [visit].
      set (k := count e).
      set (e1 := mkEnv (M.add v k (index e)) ((v, k) :: stack e) (placed e) (comps e) (S k)).
      assert (Hvn : M.find_opt v (index e) = None).
      { destruct (M.find_opt v (index e)) as [i |] eqn:E; [| reflexivity]. exfalso. apply Hns. now exists i. }
      assert (HvP : ~ In v P).
      { intro Hin. apply Hns, (t_seen _ _ Ht). left. exact (t_path _ _ Ht v Hin). }
      assert (Hold : forall x i, In (x, i) (stack e) -> i < k).
      { intros x i Hx. exact (t_count _ _ Ht x i (t_index _ _ Ht x i Hx)). }
      assert (F1 : forall x i, M.find_opt x (index e1) = Some i <->
                   (x = v /\ i = k) \/ (x <> v /\ M.find_opt x (index e) = Some i)).
      { intros x i. cbn [index e1 mkEnv fst snd]. destruct (SF.eq_dec x v) as [-> | Hne].
        - rewrite M.find_add_eq. split; [intros [= ->]; now left |].
          intros [[_ ->] | [Hne _]]; [reflexivity | congruence].
        - rewrite (M.find_add_neq _ x v); [| exact Hne]. split; [intro H; right; auto |].
          intros [[E _] | [_ H]]; [congruence | exact H]. }
      assert (Fseen : forall x, seen e x -> seen e1 x).
      { intros x [i Hi]. exists i. apply F1. right. split; [| exact Hi]. intros ->. congruence. }
      assert (Hv1 : M.find_opt v (index e1) = Some k) by (apply F1; now left).
      assert (Ht1 : tstate (v :: P) e1).
      { constructor; cbn [St stack placed comps count e1 map fst mkEnv snd].
        - intro x. split.
          + intros [i Hi]. apply F1 in Hi as [[-> _] | [_ Hi]]; [now left; left |].
            assert (Hs : seen e x) by (now exists i). apply (t_seen _ _ Ht) in Hs. cbn. tauto.
          + intros [[<- | Hx] | Hx]; [now exists k | apply Fseen, (t_seen _ _ Ht); tauto | apply Fseen, (t_seen _ _ Ht); tauto].
        - exact (t_placed _ _ Ht).
        - intros x i [[= <- <-] | Hx]; [exact Hv1 |]. apply F1. right.
          split; [intros ->; rewrite (t_index _ _ Ht v i Hx) in Hvn; discriminate | exact (t_index _ _ Ht x i Hx)].
        - intros x y i Hx Hy. apply F1 in Hx, Hy.
          destruct Hx as [[-> ->] | [Hxv Hx]], Hy as [[-> Hi] | [Hyv Hy]]; try reflexivity.
          + pose proof (t_count _ _ Ht y _ Hy). lia.
          + subst i. pose proof (t_count _ _ Ht x _ Hx). lia.
          + exact (t_inj _ _ Ht x y i Hx Hy).
        - split; [exact Hold | exact (t_desc _ _ Ht)].
        - intros x i Hx. apply F1 in Hx as [[_ ->] | [_ Hx]]; [lia |]. pose proof (t_count _ _ Ht x i Hx). lia.
        - constructor; [| exact (t_nodup _ _ Ht)].
          intro Hin. apply Hns, (t_seen _ _ Ht). apply in_app_iff in Hin. exact Hin.
        - intros x [i Hi]. apply F1 in Hi as [[-> _] | [_ Hi]]; [exact Hv |].
          apply (t_vertex _ _ Ht). now exists i.
        - apply incl_cons; [now left |]. apply incl_tl, (t_path _ _ Ht).
        - intros x y Hx Hxy. apply Fseen. apply (t_closed _ _ Ht x y); [| exact Hxy].
          destruct Hx as [[[<- | Hx] Hn] | Hx]; [exfalso; apply Hn; now left | | now right].
          left. split; [exact Hx | intro Hp; apply Hn; now right].
        - intros z i [[= <- <-] | Hz].
          + exists v, k. split; [now left |]. split; [exact Hv1 |]. split; [lia | apply reaches_refl].
          + destruct (t_down _ _ Ht z i Hz) as (q & j & Hq & Hqj & Hji & Hzq).
            exists q, j. split; [now right |]. split; [| auto].
            apply F1. right. split; [intros ->; exact (HvP Hq) | exact Hqj].
        - intros z i q j Hz Hq Hqj Hji. apply F1 in Hqj.
          destruct Hq as [<- | Hq].
          + destruct Hz as [[= <- <-] | Hz]; [apply reaches_refl |].
            destruct Hqj as [[_ ->] | [Hne _]]; [| congruence]. specialize (Hold z i Hz). lia.
          + destruct Hqj as [[-> _] | [Hne Hqj]]; [exfalso; exact (HvP Hq) |].
            destruct Hz as [[= <- <-] | Hz]; [exact (leads_reach P v Hl q Hq) |].
            exact (t_up _ _ Ht z i q j Hz Hq Hqj Hji).
        - exact (t_sink _ _ Ht).
        - exact (t_ne _ _ Ht).
        - exact (t_strong _ _ Ht).
        - exact (t_whole _ _ Ht).
        - exact (t_fwd _ _ Ht). }
      assert (Hg1 : grows e e1).
      { constructor; cbn [index stack comps count e1 mkEnv fst snd].
        - intros x i Hi. apply F1. right. split; [intros ->; congruence | exact Hi].
        - intros x i Hi Hn. apply F1 in Hi as [[_ ->] | [_ Hi]]; [unfold k; lia | congruence].
        - exists [(v, k)]. split; [reflexivity |]. intros y j [[= <- <-] | []]. split; [exact Hvn | unfold k; lia].
        - exists []. reflexivity.
        - lia. }
      assert (Hnext : visits (v :: P) (visit (succs g) fuel)) by (apply IH; cbn in *; lia).
      assert (HvP' : NoDup (v :: P)) by (constructor; assumption).
      destruct (scan_spec (v :: P) (reaches g v) k _ Hnext HvP' (succs g v) k e1) as (H1 & H2 & H3 & H4 & H5 & H6 & H7).
      { intros w Hw. split; [exact (succs_closed g v w Hwf Hv Hw) |].
        split; [split; [split; [exact Hv | exact Hw] | exact Hl] |].
        intros _ y Hy. exact (reaches_trans g v w y (reaches_edge g v w (conj Hv Hw)) Hy). }
      { exact Ht1. }
      { cbn. lia. }
      { split; [lia |]. intros x i y j Hx Hki. apply F1 in Hx as [[_ ->] | [_ Hx]]; [lia |].
        pose proof (t_count _ _ Ht x i Hx). unfold k in Hki. lia. }
      { now left. }
      destruct (scan _ (succs g v) k e1) as [m e2] eqn:Es. cbn [fst snd] in H1, H2, H3, H4, H5, H6, H7.
      pose proof (grows_trans _ _ _ Hg1 H2) as Hge2.
      assert (Hv2 : M.find_opt v (index e2) = Some k) by exact (gr_index _ _ H2 v k Hv1).
      assert (Hall : low_all k m e2).
      { intros x i y j Hx Hki Hxy Hy Hj. destruct (Nat.eq_dec i k) as [-> | Hne].
        - rewrite (t_inj _ _ H1 x v k Hx Hv2) in Hxy. exact (H7 y j (proj2 Hxy) Hy Hj).
        - exact (proj2 H3 x i y j Hx ltac:(lia) Hxy Hy Hj). }
      assert (HPk : forall q j, In q P -> M.find_opt q (index e2) = Some j -> j < k).
      { intros q j Hq Hqj. assert (Hs : seen e q) by (apply (t_seen _ _ Ht); left; exact (t_path _ _ Ht q Hq)).
        destruct Hs as [j' Hj']. rewrite (gr_index _ _ Hge2 q j' Hj') in Hqj. injection Hqj as ->.
        exact (t_count _ _ Ht q j Hj'). }
      (* every vertex numbered from [k] on, but [v], is done with *)
      assert (Hdone : forall x i y, In (x, i) (stack e2) -> k <= i -> edge g x y -> seen e2 y).
      { intros x i y Hx Hki Hxy. destruct (SF.eq_dec x v) as [-> | Hne]; [exact (H6 y (proj2 Hxy)) |].
        apply (t_closed _ _ H1 x y); [| exact Hxy]. left. split; [apply in_St; now exists i |].
        intros [E | Hq]; [congruence |]. pose proof (t_index _ _ H1 x i Hx) as Hxi.
        specialize (HPk x i Hq Hxi). lia. }
      destruct (Nat.ltb m k) eqn:Em.
      - (* [v] stays on the stack *)
        apply Nat.ltb_lt in Em. cbn [fst snd].
        split; [| split; [exact Hge2 |]; split; [exact Hv2 |]; split; [unfold k in *; lia |];
                  split; [exact Hall | exact H4]].
        destruct H1. constructor; auto.
        + intros x Hx. apply t_path0. now right.
        + intros x y Hx Hxy. destruct (SF.eq_dec x v) as [-> | Hne]; [exact (H6 y (proj2 Hxy)) |].
          apply (t_closed0 x y); [| exact Hxy].
          destruct Hx as [[Hx Hn] | Hx]; [| now right]. left. split; [exact Hx |].
          intros [E | Hq]; [congruence | exact (Hn Hq)].
        + intros z i Hz. destruct (t_down0 z i Hz) as (q & j & [<- | Hq] & Hqj & Hji & Hzq).
          * destruct H4 as [E | (_ & y & Hy & Hvy)]; [lia |].
            destruct (t_down0 y m Hy) as (q' & j' & [<- | Hq'] & Hqj' & Hji' & Hyq').
            -- rewrite Hv2 in Hqj'. injection Hqj' as <-. lia.
            -- exists q', j'. split; [exact Hq' |]. split; [exact Hqj' |].
               rewrite Hv2 in Hqj. injection Hqj as <-. split; [lia |].
               exact (reaches_trans g z v q' Hzq (reaches_trans g v y q' Hvy Hyq')).
          * exists q, j. auto.
        + intros z i q j Hz Hq. apply (t_up0 z i q j Hz). now right.
      - (* [v] is the first of its component: pop it *)
        apply Nat.ltb_ge in Em. assert (Emk : m = k) by lia. subst m.
        pose proof (pop_spec k (stack e2) [] (placed e2) (t_desc _ _ H1)) as Hpop.
        destruct (pop k (stack e2) [] (placed e2)) as [[c st] pl] eqn:Ep.
        cbn [fst snd] in Hpop. destruct Hpop as (s & Est & Hsk & Hstk & Ec & Hpl).
        rewrite app_nil_r in Ec. subst c.
        destruct (gr_stack _ _ H2) as (s' & Es2 & Fs'). cbn [stack e1 mkEnv fst snd] in Es2.
        assert (Esplit : s = s' ++ [(v, k)] /\ st = stack e).
        { apply (split_unique (fun a => k <= snd a)).
          - intros [x i] Hx. exact (Hsk x i Hx).
          - intros [x i] Hx. cbn. specialize (Hstk x i Hx). lia.
          - intros [x i] Hx. apply in_app_iff in Hx as [Hx | [[= <- <-] | []]]; cbn; [| lia].
            destruct (Fs' x i Hx) as [_ Hc]. cbn [count e1 mkEnv fst snd] in Hc. lia.
          - intros [x i] Hx. cbn. specialize (Hold x i Hx). lia.
          - rewrite <- Est, Es2, <- app_assoc. reflexivity. }
        destruct Esplit as [Es' ->].
        set (C := rev (map fst s)).
        assert (HC : forall x, In x C <-> exists i, In (x, i) s).
        { intro x. unfold C. rewrite <- in_rev, in_map_iff. split.
          - intros ([y i] & <- & H). now exists i.
          - intros [i H]. now exists (x, i). }
        assert (HvC : In v C) by (apply HC; exists k; rewrite Es'; apply in_app_iff; right; now left).
        assert (Hs2 : forall x i, In (x, i) s -> In (x, i) (stack e2)) by (intros x i H; rewrite Est; apply in_app_iff; now left).
        assert (ClaimA : forall x, In x C -> strong g x v).
        { intros x Hx. apply HC in Hx as [i Hx]. pose proof (Hs2 x i Hx) as Hx2. pose proof (Hsk x i Hx) as Hki.
          split.
          - destruct (t_down _ _ H1 x i Hx2) as (q & j & [<- | Hq] & Hqj & Hji & Hxq); [exact Hxq |].
            exact (reaches_trans g x q v Hxq (leads_reach P v Hl q Hq)).
          - exact (t_up _ _ H1 x i v k Hx2 (or_introl eq_refl) Hv2 Hki). }
        assert (ClaimB : forall z, strong g v z -> In z C).
        { assert (K : forall z, reaches g v z -> reaches g z v -> exists i, In (z, i) (stack e2) /\ k <= i).
          { intros z Hvz. revert z Hvz.
            apply (reaches_ind_r g (fun z => reaches g z v -> exists i, In (z, i) (stack e2) /\ k <= i) v).
            - intros _. exists k. split; [rewrite Es2; apply in_app_iff; right; now left | lia].
            - intros y z Hvy Hyz IHy Hzv.
              destruct (IHy (reaches_trans g y z v (reaches_edge g y z Hyz) Hzv)) as (i & Hy & Hki).
              pose proof (Hdone y i z Hy Hki Hyz) as Hz.
              apply (t_seen _ _ H1) in Hz as [Hz | Hz].
              + apply in_St in Hz as [j Hz]. exists j. split; [exact Hz |].
                destruct (Nat.le_gt_cases k j) as [Hkj | Hkj]; [exact Hkj |].
                exfalso. pose proof (t_index _ _ H1 y i Hy) as Hyi.
                specialize (Hall y i z j Hyi Hki Hyz Hz Hkj). lia.
              + exfalso. apply (stack_not_placed _ _ v k H1); [rewrite Es2; apply in_app_iff; right; now left |].
                exact (comps_reach _ _ z v H1 Hz Hzv). }
          intros z [Hvz Hzv]. destruct (K z Hvz Hzv) as (i & Hz & Hki).
          apply HC. exists i. rewrite Est in Hz. apply in_app_iff in Hz as [Hz | Hz]; [exact Hz |].
          specialize (Hstk z i Hz). lia. }
        assert (HCdone : forall x y, In x C -> edge g x y -> seen e2 y).
        { intros x y Hx Hxy. apply HC in Hx as [i Hx]. exact (Hdone x i y (Hs2 x i Hx) (Hsk x i Hx) Hxy). }
        assert (HCsink : forall x y, In x C -> edge g x y -> In y C \/ In y (concat (comps e2))).
        { intros x y Hx Hxy. pose proof (HCdone x y Hx Hxy) as Hy.
          apply (t_seen _ _ H1) in Hy as [Hy | Hy]; [| now right].
          apply in_St in Hy as [j Hy]. rewrite Est in Hy. apply in_app_iff in Hy as [Hy | Hy].
          - left. apply HC. now exists j.
          - exfalso. apply HC in Hx as [i Hx]. pose proof (t_index _ _ H1 x i (Hs2 x i Hx)) as Hxi.
            specialize (Hall x i y j Hxi (Hsk x i Hx) Hxy ltac:(rewrite Est; apply in_app_iff; now right)
                          (Hstk y j Hy)).
            specialize (Hstk y j Hy). lia. }
        cbn [fst snd].
        assert (HSt2 : St e2 = map fst s ++ St e) by (unfold St; rewrite Est, map_app; reflexivity).
        split; [| split; [| split; [exact Hv2 |]; split; [lia |]; split; [| now left]]].
        + constructor; cbn [St index stack placed comps count mkEnv fst snd].
          * intro x. rewrite (t_seen _ _ H1 x), HSt2. cbn. rewrite !in_app_iff.
            unfold C. rewrite <- in_rev. fold (St e). tauto.
          * intro x. rewrite Hpl, (t_placed _ _ H1). cbn. rewrite in_app_iff. unfold C. rewrite <- in_rev. tauto.
          * intros x i Hx. apply (t_index _ _ H1). rewrite Est. apply in_app_iff. now right.
          * exact (t_inj _ _ H1).
          * exact (t_desc _ _ Ht).
          * exact (t_count _ _ H1).
          * fold (St e). cbn. pose proof (t_nodup _ _ H1) as Hn. rewrite HSt2, <- app_assoc in Hn.
            apply (Permutation_NoDup (Permutation_app_swap_app _ _ _)) in Hn.
            refine (Permutation_NoDup _ Hn). apply Permutation_app_head, Permutation_app_tail.
            unfold C. apply Permutation_rev.
          * exact (t_vertex _ _ H1).
          * fold (St e). exact (t_path _ _ Ht).
          * fold (St e). intros x y Hx Hxy. cbn in Hx. rewrite in_app_iff in Hx.
            destruct Hx as [[Hx Hn] | [Hx | Hx]].
            -- apply (t_closed _ _ H1 x y); [| exact Hxy]. left. split; [rewrite HSt2; apply in_app_iff; now right |].
               intros [<- | Hq]; [exact (Hns (proj2 (t_seen _ _ Ht v) (or_introl Hx))) | exact (Hn Hq)].
            -- exact (HCdone x y Hx Hxy).
            -- apply (t_closed _ _ H1 x y); [now right | exact Hxy].
          * intros z i Hz. destruct (t_down _ _ H1 z i (ltac:(rewrite Est; apply in_app_iff; now right)))
              as (q & j & [<- | Hq] & Hqj & Hji & Hzq).
            -- rewrite Hv2 in Hqj. injection Hqj as <-. specialize (Hstk z i Hz). lia.
            -- exists q, j. auto.
          * intros z i q j Hz Hq. apply (t_up _ _ H1 z i q j); [rewrite Est; apply in_app_iff; now right | now right].
          * intros x y Hx Hxy. cbn in Hx |- *. rewrite in_app_iff in Hx |- *.
            destruct Hx as [Hx | Hx]; [exact (HCsink x y Hx Hxy) | right; exact (t_sink _ _ H1 x y Hx Hxy)].
          * intros c' [<- | Hc']; [intro E0; rewrite E0 in HvC; destruct HvC | exact (t_ne _ _ H1 c' Hc')].
          * intros c' x y [<- | Hc'] Hx Hy; [| exact (t_strong _ _ H1 c' x y Hc' Hx Hy)].
            exact (strong_trans g x v y (ClaimA x Hx) (strong_sym g y v (ClaimA y Hy))).
          * intros x z Hx Hxz. cbn in Hx |- *. rewrite in_app_iff in Hx |- *.
            destruct Hx as [Hx | Hx]; [| right; exact (t_whole _ _ H1 x z Hx Hxz)].
            left. apply ClaimB, (strong_trans g v x z (strong_sym g x v (ClaimA x Hx)) Hxz).
          * intros [| c1 o1] c' c2 Eo x y Hx Hxy; cbn in Eo; injection Eo as Eo1 Eo2.
            -- subst c' c2. exact (HCsink x y Hx Hxy).
            -- subst c1. exact (t_fwd _ _ H1 o1 c' c2 Eo2 x y Hx Hxy).
        + constructor; cbn [index stack comps count mkEnv fst snd].
          * exact (gr_index _ _ Hge2).
          * exact (gr_new _ _ Hge2).
          * exists []. split; [reflexivity | intros ? ? []].
          * destruct (gr_comps _ _ Hge2) as [cs Ecs]. exists (C :: cs). rewrite Ecs. reflexivity.
          * exact (gr_count _ _ Hge2).
        + intros x i y j Hx Hki Hxy Hy Hj.
          exact (Hall x i y j Hx Hki Hxy ltac:(rewrite Est; apply in_app_iff; now right) Hj).
    Qed.

    (** [tarjan] gives the strongly connected components, in a topological
        order. *)
    Theorem tarjan_spec : components g (tarjan (vertices g) (succs g)).
    Proof.
      unfold tarjan.
      assert (Hnext : visits [] (visit (succs g) (vertices g))) by (apply visit_spec; cbn; lia).
      destruct (scan_spec [] (fun _ => True) 0 _ Hnext (NoDup_nil _) (vertices g) 0 start)
        as (H1 & _ & _ & _ & _ & H6 & _).
      { intros w Hw. split; [exact Hw | split; [exact I | intros; exact I]]. }
      { constructor; cbn [St index stack placed comps count start map concat mkEnv fst snd].
        - intro x. unfold seen. cbn. rewrite M.find_empty. split; [intros [i Hi]; discriminate | tauto].
        - intro x. rewrite S.mem_empty. split; [discriminate | intros []].
        - intros x i [].
        - intros x y i Hx. rewrite M.find_empty in Hx. discriminate.
        - exact I.
        - intros x i Hx. rewrite M.find_empty in Hx. discriminate.
        - constructor.
        - intros x [i Hi]. cbn in Hi. rewrite M.find_empty in Hi. discriminate.
        - intros x [].
        - intros x y [[[] _] | []].
        - intros z i [].
        - intros z i q j [].
        - intros x y [].
        - intros c [].
        - intros c x y [].
        - intros x z [].
        - intros [| ? ?] ? ? E; discriminate. }
      { cbn. lia. }
      { split; [lia |]. intros; lia. }
      { now left. }
      set (e := snd (scan _ (vertices g) 0 start)) in *.
      assert (Hst : stack e = []).
      { destruct (stack e) as [| [z i] st] eqn:E; [reflexivity |].
        exfalso. destruct (t_down _ _ H1 z i ltac:(rewrite E; now left)) as (q & j & [] & _). }
      assert (HSt : St e = []) by (unfold St; rewrite Hst; reflexivity).
      constructor.
      - exact (t_ne _ _ H1).
      - pose proof (t_nodup _ _ H1) as Hn. rewrite HSt in Hn. exact Hn.
      - intro x. split.
        + intro Hx. apply H6, (t_seen _ _ H1) in Hx. rewrite HSt in Hx. destruct Hx as [[] | Hx]. exact Hx.
        + intro Hx. apply (t_vertex _ _ H1), (t_seen _ _ H1). now right.
      - exact (t_strong _ _ H1).
      - exact (t_fwd _ _ H1).
    Qed.
  End Correct.
End TarjanLaws.
