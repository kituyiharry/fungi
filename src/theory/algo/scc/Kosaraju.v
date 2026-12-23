(** * Kosaraju's algorithm

    The strongly connected components of a directed graph, in two passes
    over its edges.

    + A depth-first search lists each vertex when it is done, in front of
      those done before: the last one done first ([finish_order]).
    + Then, through that list, each vertex not yet in a component starts a
      new one: the vertices not yet in a component that reach it, found by
      a search along the edges the other way ([transpose], [grab]).

    The components come out in a topological order: an edge goes from one
    component to the same one or to one after it ([components] of
    Strong.v).

    Why it is right. In the list of the first pass, call [r] the first
    vertex of its component. Whatever [r] reaches is at or after [r]
    ([first_rep]): when [r] was done, all it reaches was done before it,
    and so after it in the list, or was reached through a vertex on the path
    of the search, which leads to [r] and so is in its component, and is
    done after [r], so is before it: but [r] is the first. Now in the second
    pass, when [u] starts a component, every vertex before [u] is in one, so
    [u] is the first of its own; a vertex [v] that reaches [u] and is in no
    component yet has someone of its component at or before [u] in the list,
    who is in no component either: [u] itself. So [v] is in the component of
    [u]. And the vertices that are in a component are those that reach one,
    so the search the other way, which does not go through them, still finds
    every vertex not in one that reaches [u].

    [KosarajuLaws] proves [kosaraju_spec]: for every well-formed graph of any
    lawful representation, [kosaraju] gives its [components].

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
Module Kosaraju (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** *** The first pass *)

  (** [scan next ws seen acc]: search from each vertex of [ws] that is not
      in [seen], with [next]. [acc] lists the vertices done. *)
  Fixpoint scan (next : S.elt -> S.t -> list S.elt -> S.t * list S.elt)
      (ws : list S.elt) (seen : S.t) (acc : list S.elt) : S.t * list S.elt :=
    match ws with
    | []      => (seen, acc)
    | w :: ws =>
      if S.mem w seen then scan next ws seen acc
      else let (seen, acc) := next w seen acc in scan next ws seen acc
    end.

  (** [visit succs fuel v seen acc]: search from [v], then list [v] in front
      of what is done. [fuel] is a list as long as the search can still go
      deep: only its length is used, to show that the search ends. *)
  Fixpoint visit (succs : S.elt -> list S.elt) (fuel : list S.elt) (v : S.elt)
      (seen : S.t) (acc : list S.elt) : S.t * list S.elt :=
    match fuel with
    | []        => (seen, acc)
    | _ :: fuel =>
      let (seen, acc) := scan (visit succs fuel) (succs v) (S.add v seen) acc in
      (seen, v :: acc)
    end.

  (** [finish_order vs succs]: the vertices [vs], each listed when the search
      is done with it, the last one first. *)
  Definition finish_order (vs : list S.elt) (succs : S.elt -> list S.elt) : list S.elt :=
    snd (scan (visit succs vs) vs S.empty []).

  (** *** The edges the other way *)

  (** The vertices [t] has an edge from to [v]. *)
  Definition preds_in (t : M.t (list S.elt)) (v : S.elt) : list S.elt :=
    match M.find_opt v t with Some l => l | None => [] end.

  (** [t], with the edge [u -> v] the other way. *)
  Definition add_arc (u : S.elt) (t : M.t (list S.elt)) (v : S.elt) : M.t (list S.elt) :=
    M.add v (u :: preds_in t v) t.

  (** [transpose vs succs]: for each vertex, those with an edge to it. *)
  Definition transpose (vs : list S.elt) (succs : S.elt -> list S.elt) : M.t (list S.elt) :=
    fold_left (fun t u => fold_left (add_arc u) (succs u) t) vs M.empty.

  (** *** The second pass *)

  (** [skip seen todo]: the first vertex of [todo] not in [seen], and what
      comes after it. *)
  Fixpoint skip (seen : S.t) (todo : list S.elt) : option (S.elt * list S.elt) :=
    match todo with
    | []        => None
    | x :: todo => if S.mem x seen then skip seen todo else Some (x, todo)
    end.

  (** [grab preds fuel todo seen acc]: the vertices not in [seen] that reach
      one of [todo] without going through [seen], in front of [acc], and
      [seen] with them. [fuel] is as long as the number of vertices that can
      still be found. *)
  Fixpoint grab (preds : S.elt -> list S.elt) (fuel todo : list S.elt) (seen : S.t)
      (acc : list S.elt) : S.t * list S.elt :=
    match fuel with
    | []        => (seen, acc)
    | _ :: fuel =>
      match skip seen todo with
      | None           => (seen, acc)
      | Some (x, todo) => grab preds fuel (preds x ++ todo) (S.add x seen) (x :: acc)
      end
    end.

  (** [assign preds vs order seen out]: through [order], each vertex not in
      [seen] starts a component, in front of [out]. *)
  Fixpoint assign (preds : S.elt -> list S.elt) (vs order : list S.elt) (seen : S.t)
      (out : list (list S.elt)) : list (list S.elt) :=
    match order with
    | []         => out
    | u :: order =>
      if S.mem u seen then assign preds vs order seen out
      else let (seen, c) := grab preds vs [u] seen [] in assign preds vs order seen (c :: out)
    end.

  (** [kosaraju vs succs]: the strongly connected components of the graph
      with the vertices [vs] and the successors [succs], in a topological
      order. *)
  Definition kosaraju (vs : list S.elt) (succs : S.elt -> list S.elt) : list (list S.elt) :=
    rev (assign (preds_in (transpose vs succs)) vs (finish_order vs succs) S.empty []).
End Kosaraju.

(** ** It is right *)

Module KosarajuLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include Kosaraju S M.
  Module SF := SetFacts S.

  Section Correct.
    Context {G : Type} {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Variable (g : G).
    Hypothesis Hwf : wf g.
    Implicit Types (u v w x y z : S.elt) (P acc : list S.elt) (seen : S.t).

    (** *** The first pass *)

    (** [path] leads to [v], nearest vertex first. *)
    Fixpoint leads (path : list S.elt) v : Prop :=
      match path with
      | []        => True
      | p :: path => edge g p v /\ leads path p
      end.

    Lemma leads_reach path v : leads path v -> forall p, In p path -> reaches g p v.
    Proof.
      revert v. induction path as [| q path IH]; intros v Hl p Hp; [destruct Hp |].
      destruct Hl as [He Hl]. destruct Hp as [-> | Hp]; [exact (reaches_edge g p v He) |].
      exact (reaches_trans g p q v (IH q Hl p Hp) (reaches_edge g q v He)).
    Qed.

    (** An edge from a vertex done goes to one done, or on the path [P]. *)
    Definition closed P acc : Prop :=
      forall x y, In x acc -> edge g x y -> In y acc \/ In y P.

    (** What a vertex [r] done reaches is at or after it, or [r] has someone
        of its component on the path or before it. *)
    Definition ordered P acc : Prop :=
      forall a1 r a2, acc = a1 ++ r :: a2 -> forall y, reaches g r y ->
      In y (r :: a2) \/ exists p, strong g r p /\ (In p P \/ In p a1).

    (** The state of the first pass: [P] the path, [acc] the vertices done,
        and [seen] both. *)
    Record state P seen acc : Prop := {
      st_seen   : forall x, S.mem x seen = true <-> In x P \/ In x acc;
      st_nodup  : NoDup (P ++ acc);
      st_vertex : incl acc (vertices g);
      st_closed : closed P acc;
      st_order  : ordered P acc
    }.

    (** From a vertex done, a walk stays among those done, or goes through
        the path. *)
    Lemma escape P acc : closed P acc -> forall x y, In x acc -> reaches g x y ->
      In y acc \/ exists p, In p P /\ reaches g x p /\ reaches g p y.
    Proof.
      intros Hc x y Hx Hr. revert y Hr.
      apply (reaches_ind_r g (fun y => In y acc \/ exists p, In p P /\ reaches g x p /\ reaches g p y) x).
      - now left.
      - intros y z Hxy Hyz [Hy | (p & Hp & Hxp & Hpy)].
        + destruct (Hc y z Hy Hyz) as [Hz | Hz]; [now left |].
          right. exists z. split; [exact Hz |].
          split; [exact (reaches_trans g x y z Hxy (reaches_edge g y z Hyz)) | apply reaches_refl].
        + right. exists p. split; [exact Hp |]. split; [exact Hxp |].
          exact (reaches_trans g p y z Hpy (reaches_edge g y z Hyz)).
    Qed.

    Lemma seen_mono P s1 a1 s2 a2 : state P s1 a1 -> state P s2 a2 ->
      (exists b, a2 = b ++ a1) -> forall x, S.mem x s1 = true -> S.mem x s2 = true.
    Proof.
      intros H1 H2 [b ->] x Hx. apply (st_seen _ _ _ H2). apply (st_seen _ _ _ H1) in Hx.
      rewrite in_app_iff. tauto.
    Qed.

    (** What searching from a vertex not seen does, with the path [Q]. *)
    Definition visits Q (next : S.elt -> S.t -> list S.elt -> S.t * list S.elt) : Prop :=
      forall w seen acc, vertex g w -> leads Q w -> S.mem w seen = false -> state Q seen acc ->
      state Q (fst (next w seen acc)) (snd (next w seen acc)) /\
      (exists b, snd (next w seen acc) = b ++ acc) /\ In w (snd (next w seen acc)).

    Lemma scan_spec Q next : visits Q next -> forall ws seen acc,
      (forall w, In w ws -> vertex g w /\ leads Q w) -> state Q seen acc ->
      state Q (fst (scan next ws seen acc)) (snd (scan next ws seen acc)) /\
      (exists b, snd (scan next ws seen acc) = b ++ acc) /\
      (forall w, In w ws -> S.mem w (fst (scan next ws seen acc)) = true).
    Proof.
      intros Hn ws. induction ws as [| w ws IH]; intros seen acc Hws Hst; cbn.
      { split; [exact Hst |]. split; [exists []; reflexivity | intros w []]. }
      destruct (S.mem w seen) eqn:Ew.
      - destruct (IH seen acc (fun x Hx => Hws x (or_intror Hx)) Hst) as (H1 & H2 & H3).
        split; [exact H1 |]. split; [exact H2 |].
        intros x [<- | Hx]; [| exact (H3 x Hx)]. exact (seen_mono _ _ _ _ _ Hst H1 H2 w Ew).
      - destruct (Hws w (or_introl eq_refl)) as [Hv Hl].
        destruct (Hn w seen acc Hv Hl Ew Hst) as (K1 & K2 & K3).
        destruct (next w seen acc) as [seen1 acc1] eqn:En. cbn in K1, K2, K3.
        destruct (IH seen1 acc1 (fun x Hx => Hws x (or_intror Hx)) K1) as (H1 & H2 & H3).
        split; [exact H1 |]. split.
        + destruct K2 as [b1 ->], H2 as [b2 ->]. exists (b2 ++ b1). apply app_assoc.
        + intros x [<- | Hx]; [| exact (H3 x Hx)].
          apply (seen_mono _ _ _ _ _ K1 H1 H2). apply (st_seen _ _ _ K1). now right.
    Qed.

    Lemma visit_spec fuel : forall P v seen acc,
      vertex g v -> ~ In v P -> incl P (vertices g) -> leads P v ->
      length (vertices g) <= length fuel + length P ->
      S.mem v seen = false -> state P seen acc ->
      state P (fst (visit (succs g) fuel v seen acc)) (snd (visit (succs g) fuel v seen acc)) /\
      (exists b, snd (visit (succs g) fuel v seen acc) = b ++ acc) /\
      In v (snd (visit (succs g) fuel v seen acc)).
    Proof.
      induction fuel as [| f fuel IH]; intros P v seen acc Hv HvP HP Hl Hlen Hs Hst.
      { exfalso. assert (Hn : NoDup (v :: P)).
        { constructor; [exact HvP |]. exact (NoDup_app_remove_r _ _ (st_nodup _ _ _ Hst)). }
        pose proof (NoDup_incl_length Hn (incl_cons Hv HP)). cbn in *. lia. }
      cbn [visit].
      assert (Hst1 : state (v :: P) (S.add v seen) acc).
      { constructor.
        - intro x. rewrite SF.mem_add_iff, (st_seen _ _ _ Hst). cbn. intuition.
        - cbn. constructor; [| exact (st_nodup _ _ _ Hst)].
          intro Hin. assert (S.mem v seen = true) by (apply (st_seen _ _ _ Hst); apply in_app_iff in Hin; tauto).
          congruence.
        - exact (st_vertex _ _ _ Hst).
        - intros x y Hx Hxy. destruct (st_closed _ _ _ Hst x y Hx Hxy); [now left | right; now right].
        - intros a1 r a2 E y Hr. destruct (st_order _ _ _ Hst a1 r a2 E y Hr) as [Hy | (p & Hp & Hin)];
            [now left | right; exists p; split; [exact Hp | cbn; tauto]]. }
      assert (Hnext : visits (v :: P) (visit (succs g) fuel)).
      { intros w seen' acc' Hw Hlw Hs' Hst'.
        apply (IH (v :: P) w seen' acc' Hw); auto.
        - intro Hin. assert (S.mem w seen' = true) by (apply (st_seen _ _ _ Hst'); now left). congruence.
        - exact (incl_cons Hv HP).
        - cbn in *. lia. }
      destruct (scan_spec (v :: P) _ Hnext (succs g v) (S.add v seen) acc) as (H1 & H2 & H3).
      { intros w Hw. split; [exact (succs_closed g v w Hwf Hv Hw) |]. split; [split; [exact Hv | exact Hw] | exact Hl]. }
      { exact Hst1. }
      destruct (scan _ (succs g v) (S.add v seen) acc) as [seen2 acc2] eqn:Es. cbn in H1, H2, H3 |- *.
      assert (Hc : closed P (v :: acc2)).
      { intros x y [<- | Hx] Hxy.
        - assert (Hy : S.mem y seen2 = true) by (apply H3, Hxy).
          apply (st_seen _ _ _ H1) in Hy. cbn in Hy. cbn. tauto.
        - destruct (st_closed _ _ _ H1 x y Hx Hxy) as [Hy | [-> | Hy]]; cbn; tauto. }
      split; [| split; [destruct H2 as [b ->]; exists (v :: b); reflexivity | now left]].
      constructor.
      - intro x. rewrite (st_seen _ _ _ H1). cbn. tauto.
      - apply (Permutation_NoDup (Permutation_middle P acc2 v)), (st_nodup _ _ _ H1).
      - intros x [<- | Hx]; [exact Hv | exact (st_vertex _ _ _ H1 x Hx)].
      - exact Hc.
      - intros [| a a1] r a2 E y Hr; cbn in E; injection E as E1 E2.
        + subst r a2. destruct (escape P (v :: acc2) Hc v y (or_introl eq_refl) Hr) as [Hy | (p & Hp & Hvp & Hpy)].
          * now left.
          * right. exists p. split; [split; [exact Hvp | exact (leads_reach P v Hl p Hp)] | now left].
        + subst a. destruct (st_order _ _ _ H1 a1 r a2 E2 y Hr) as [Hy | (p & Hp & [[-> | HpP] | Ha])].
          * now left.
          * right. exists p. split; [exact Hp | right; now left].
          * right. exists p. split; [exact Hp | now left].
          * right. exists p. split; [exact Hp | right; now right].
    Qed.

    (** The first pass lists every vertex once... *)
    Theorem finish_order_spec :
      NoDup (finish_order (vertices g) (succs g)) /\
      (forall x, vertex g x <-> In x (finish_order (vertices g) (succs g))) /\
      ordered [] (finish_order (vertices g) (succs g)).
    Proof.
      assert (Hnext : visits [] (visit (succs g) (vertices g))).
      { intros w seen acc Hw _ Hs Hst.
        refine (visit_spec (vertices g) [] w seen acc Hw _ _ I _ Hs Hst).
        - intros [].
        - intros x [].
        - cbn. lia. }
      destruct (scan_spec [] _ Hnext (vertices g) S.empty []) as (H1 & _ & H3).
      { intros w Hw. split; [exact Hw | exact I]. }
      { constructor.
        - intro x. rewrite S.mem_empty. cbn. split; [discriminate | tauto].
        - constructor.
        - intros x [].
        - intros x y [].
        - intros [| ? ?] ? ? E; discriminate. }
      unfold finish_order. destruct (scan _ _ _ _) as [seen l] eqn:E. cbn in H1, H3 |- *.
      split; [exact (st_nodup _ _ _ H1) |]. split; [| exact (st_order _ _ _ H1)].
      intro x. split.
      - intro Hx. apply H3, (st_seen _ _ _ H1) in Hx. cbn in Hx. tauto.
      - intro Hx. exact (st_vertex _ _ _ H1 x Hx).
    Qed.

    (** ... and whatever a vertex reaches is at or after someone of its
        component. *)
    Lemma first_rep l : NoDup l -> ordered [] l ->
      forall x y, In x l -> reaches g x y ->
      exists a1 w a2, l = a1 ++ w :: a2 /\ strong g x w /\ In y (w :: a2).
    Proof.
      intros Hn Ho.
      assert (K : forall n a1 r a2, length a1 <= n -> l = a1 ++ r :: a2 -> forall y, reaches g r y ->
                  exists b1 w b2, l = b1 ++ w :: b2 /\ strong g r w /\ In y (w :: b2)).
      { induction n as [| n IH]; intros a1 r a2 Hlen E y Hr;
          destruct (Ho a1 r a2 E y Hr) as [Hy | (p & Hp & [[] | Hpa])].
        - exists a1, r, a2. split; [exact E |]. split; [apply strong_refl | exact Hy].
        - destruct a1; [destruct Hpa | cbn in Hlen; lia].
        - exists a1, r, a2. split; [exact E |]. split; [apply strong_refl | exact Hy].
        - destruct (in_split _ _ Hpa) as (b1 & b2 & ->).
          assert (E' : l = b1 ++ p :: (b2 ++ r :: a2)) by (rewrite E, <- app_assoc; reflexivity).
          assert (Hl : length b1 <= n) by (rewrite length_app in Hlen; cbn in Hlen; lia).
          destruct (IH b1 p (b2 ++ r :: a2) Hl E' y
                      (reaches_trans g p r y (proj2 Hp) Hr)) as (c1 & w & c2 & Ec & Hw & Hy).
          exists c1, w, c2. split; [exact Ec |]. split; [exact (strong_trans g r p w Hp Hw) | exact Hy]. }
      intros x y Hx Hr. destruct (in_split _ _ Hx) as (a1 & a2 & E).
      exact (K (length a1) a1 x a2 (le_n _) E y Hr).
    Qed.

    (** *** The edges the other way *)

    Lemma preds_in_add u t v y x :
      In x (preds_in (add_arc u t v) y) <-> (v = y /\ x = u) \/ In x (preds_in t y).
    Proof.
      unfold add_arc, preds_in. destruct (SF.eq_dec v y) as [-> | Hne].
      - rewrite M.find_add_eq. cbn. intuition.
      - rewrite (M.find_add_neq _ y v); [| congruence]. intuition congruence.
    Qed.

    Lemma preds_fold u ws t y x :
      In x (preds_in (fold_left (add_arc u) ws t) y) <-> (In y ws /\ x = u) \/ In x (preds_in t y).
    Proof.
      revert t. induction ws as [| v ws IH]; intro t; cbn; [intuition |].
      rewrite IH, preds_in_add. intuition.
    Qed.

    Lemma preds_transpose_gen vs t y x :
      In x (preds_in (fold_left (fun t u => fold_left (add_arc u) (succs g u) t) vs t) y) <->
      (In x vs /\ In y (succs g x)) \/ In x (preds_in t y).
    Proof.
      revert t. induction vs as [| u vs IH]; intro t; cbn; [intuition |].
      rewrite IH, preds_fold. intuition congruence.
    Qed.

    (** [transpose] has the edges the other way. *)
    Lemma transpose_spec y x :
      In x (preds_in (transpose (vertices g) (succs g)) y) <-> edge g x y.
    Proof.
      unfold transpose. rewrite preds_transpose_gen.
      assert (E : preds_in M.empty y = []) by (unfold preds_in; rewrite M.find_empty; reflexivity).
      rewrite E. unfold edge, vertex. cbn. tauto.
    Qed.

    (** *** The second pass *)

    Lemma skip_none seen todo : skip seen todo = None -> forall x, In x todo -> S.mem x seen = true.
    Proof.
      induction todo as [| a todo IH]; cbn; [intros _ x [] |].
      destruct (S.mem a seen) eqn:Ea; [| discriminate].
      intros Hs x [<- | Hx]; [exact Ea | exact (IH Hs x Hx)].
    Qed.

    Lemma skip_some seen todo x rest : skip seen todo = Some (x, rest) ->
      S.mem x seen = false /\ In x todo /\ incl rest todo /\
      forall z, In z todo -> S.mem z seen = true \/ z = x \/ In z rest.
    Proof.
      induction todo as [| a todo IH]; cbn; [discriminate |].
      destruct (S.mem a seen) eqn:Ea.
      - intro Hs. destruct (IH Hs) as (H1 & H2 & H3 & H4).
        split; [exact H1 |]. split; [now right |]. split; [intros z Hz; right; exact (H3 z Hz) |].
        intros z [<- | Hz]; [now left | exact (H4 z Hz)].
      - intros [= -> ->]. split; [exact Ea |]. split; [now left |].
        split; [intros z Hz; now right |]. intros z [<- | Hz]; [right; now left | right; now right].
    Qed.

    Section Grab.
    Variable (u : S.elt) (seen0 : S.t).
    Hypothesis Hu : vertex g u.
    Hypothesis Hu0 : S.mem u seen0 = false.

    (** The state of a search the other way from [u], with [seen0] the
        vertices in a component when it started. *)
    Record gstate todo seen acc : Prop := {
      gs_seen   : forall x, S.mem x seen = true <-> S.mem x seen0 = true \/ In x acc;
      gs_nodup  : NoDup acc;
      gs_new    : forall x, In x acc -> S.mem x seen0 = false;
      gs_reach  : forall x, In x acc -> reaches g x u /\ vertex g x;
      gs_todo   : forall x, In x todo -> reaches g x u /\ vertex g x;
      gs_closed : forall x y, In x acc -> edge g y x -> S.mem y seen = true \/ In y todo;
      gs_start  : In u todo \/ In u acc
    }.

    Variable (t : M.t (list S.elt)).
    Hypothesis Ht : forall y x, In x (preds_in t y) <-> edge g x y.

    Lemma grab_spec fuel : forall todo seen acc, gstate todo seen acc ->
      length (vertices g) <= length acc + length fuel ->
      gstate [] (fst (grab (preds_in t) fuel todo seen acc)) (snd (grab (preds_in t) fuel todo seen acc)) /\
      (forall x y, In x (snd (grab (preds_in t) fuel todo seen acc)) -> edge g y x ->
                   S.mem y (fst (grab (preds_in t) fuel todo seen acc)) = true).
    Proof.
      (* at the end, everything in [todo] is seen *)
      assert (Fin : forall todo seen acc, gstate todo seen acc ->
                    (forall x, In x todo -> S.mem x seen = true) ->
                    gstate [] seen acc /\ (forall x y, In x acc -> edge g y x -> S.mem y seen = true)).
      { intros todo seen acc Hg Hall. split.
        - constructor; try apply Hg; [intros x [] | intros x y Hx Hxy; left | ].
          + destruct (gs_closed _ _ _ Hg x y Hx Hxy) as [Hy | Hy]; [exact Hy | exact (Hall y Hy)].
          + destruct (gs_start _ _ _ Hg) as [Hin | Hin]; [| now right].
            apply Hall, (gs_seen _ _ _ Hg) in Hin as [Hin | Hin]; [congruence | now right].
        - intros x y Hx Hxy. destruct (gs_closed _ _ _ Hg x y Hx Hxy) as [Hy | Hy]; [exact Hy | exact (Hall y Hy)]. }
      induction fuel as [| f fuel IH]; intros todo seen acc Hg Hlen; cbn [grab].
      - apply (Fin todo seen acc Hg). intros x Hx.
        assert (Hall : incl (vertices g) acc).
        { apply (NoDup_length_incl (gs_nodup _ _ _ Hg)); [cbn in Hlen; lia |].
          intros z Hz. exact (proj2 (gs_reach _ _ _ Hg z Hz)). }
        apply (gs_seen _ _ _ Hg). right. apply Hall, (proj2 (gs_todo _ _ _ Hg x Hx)).
      - destruct (skip seen todo) as [[x rest] |] eqn:Es; [| exact (Fin todo seen acc Hg (skip_none seen todo Es))].
        destruct (skip_some seen todo x rest Es) as (Hx & Hxt & Hrest & Hcover).
        apply IH; [| cbn in *; lia].
        destruct (gs_todo _ _ _ Hg x Hxt) as [Hxu Hxv].
        constructor.
        + intro z. rewrite SF.mem_add_iff, (gs_seen _ _ _ Hg). cbn. intuition.
        + constructor; [| exact (gs_nodup _ _ _ Hg)].
          intro Hin. assert (S.mem x seen = true) by (apply (gs_seen _ _ _ Hg); now right). congruence.
        + intros z [<- | Hz]; [| exact (gs_new _ _ _ Hg z Hz)].
          destruct (S.mem x seen0) eqn:E0; [| reflexivity].
          assert (S.mem x seen = true) by (apply (gs_seen _ _ _ Hg); now left). congruence.
        + intros z [<- | Hz]; [exact (conj Hxu Hxv) | exact (gs_reach _ _ _ Hg z Hz)].
        + intros z Hz. apply in_app_iff in Hz as [Hz | Hz].
          * apply Ht in Hz. split; [exact (reaches_trans g z x u (reaches_edge g z x Hz) Hxu) |].
            exact (edge_vertex_l g z x Hz).
          * exact (gs_todo _ _ _ Hg z (Hrest z Hz)).
        + intros z y [<- | Hz] Hyz.
          * right. apply in_app_iff. left. apply Ht, Hyz.
          * destruct (gs_closed _ _ _ Hg z y Hz Hyz) as [Hy | Hy].
            -- left. apply SF.mem_add_iff. now right.
            -- destruct (Hcover y Hy) as [Hy' | [-> | Hy']].
               ++ left. apply SF.mem_add_iff. now right.
               ++ left. apply SF.mem_add_iff. now left.
               ++ right. apply in_app_iff. now right.
        + destruct (gs_start _ _ _ Hg) as [Hin | Hin]; [| right; now right].
          destruct (Hcover u Hin) as [Hs | [-> | Hr]].
          * apply (gs_seen _ _ _ Hg) in Hs as [Hs | Hs]; [congruence | right; now right].
          * right. now left.
          * left. apply in_app_iff. now right.
    Qed.
    End Grab.

    (** The state of the second pass: [out] the components so far, the last
        first, [seen] their vertices, and [pre] the part of the first list
        passed. *)
    Record astate pre seen out : Prop := {
      as_seen   : forall x, S.mem x seen = true <-> In x (concat out);
      as_nodup  : NoDup (concat out);
      as_ne     : forall c, In c out -> c <> [];
      as_strong : forall c x y, In c out -> In x c -> In y c -> strong g x y;
      as_whole  : forall x z, In x (concat out) -> strong g x z -> In z (concat out);
      as_vertex : incl (concat out) (vertices g);
      as_pre    : incl pre (concat out);
      as_pred   : forall x y, edge g x y -> In y (concat out) -> In x (concat out);
      as_fwd    : forall o1 c o2, out = o1 ++ c :: o2 -> forall x y, In x c -> edge g x y ->
                  In y c \/ In y (concat o1) \/ ~ In y (concat out)
    }.

    Lemma assign_spec : forall order pre seen out,
      finish_order (vertices g) (succs g) = pre ++ order -> astate pre seen out ->
      exists seen', astate (finish_order (vertices g) (succs g)) seen'
        (assign (preds_in (transpose (vertices g) (succs g))) (vertices g) order seen out).
    Proof.
      destruct finish_order_spec as (HLn & HLv & HLo).
      set (L := finish_order (vertices g) (succs g)) in *.
      set (T := transpose (vertices g) (succs g)).
      induction order as [| u order IH]; intros pre seen out E Ha; cbn [assign].
      { exists seen. rewrite app_nil_r in E. rewrite E. exact Ha. }
      assert (HuL : In u L) by (rewrite E; apply in_app_iff; right; now left).
      assert (Hu : vertex g u) by (apply HLv, HuL).
      assert (E' : L = (pre ++ [u]) ++ order) by (rewrite E, <- app_assoc; reflexivity).
      destruct (S.mem u seen) eqn:Eu.
      { apply (IH (pre ++ [u]) seen out E'). destruct Ha. constructor; auto.
        intros x Hx. apply in_app_iff in Hx as [Hx | [<- | []]]; [auto |]. apply as_seen0, Eu. }
      destruct (grab_spec u seen Hu Eu T (transpose_spec) (vertices g) [u] seen []) as [Hg Hcl].
      { constructor.
        - intro x. cbn. tauto.
        - constructor.
        - intros x [].
        - intros x [].
        - intros x [<- | []]. split; [apply reaches_refl | exact Hu].
        - intros x y [].
        - left. now left. }
      { cbn. lia. }
      destruct (grab _ _ [u] seen []) as [seen1 c] eqn:Eg. cbn in Hg, Hcl.
      (* what [c] is *)
      assert (Hsc : forall x, S.mem x seen1 = true <-> In x (concat out) \/ In x c).
      { intro x. rewrite (gs_seen _ _ _ _ _ Hg), (as_seen _ _ _ Ha). tauto. }
      assert (Huc : In u c).
      { destruct (gs_start _ _ _ _ _ Hg) as [[] | H]. exact H. }
      assert (Hall : forall z, reaches g z u -> In z (concat out) \/ In z c).
      { apply (reaches_ind_l g (fun z => In z (concat out) \/ In z c) u); [now right |].
        intros x z Hxz _ [Hz | Hz].
        - left. exact (as_pred _ _ _ Ha x z Hxz Hz).
        - apply Hsc, (Hcl z x Hz Hxz). }
      assert (Hout : forall x, In x c -> ~ In x (concat out)).
      { intros x Hx Hin. apply (as_seen _ _ _ Ha) in Hin.
        rewrite (gs_new _ _ _ _ _ Hg x Hx) in Hin. discriminate. }
      assert (Hcs : forall x, In x c -> strong g x u).
      { intros x Hx. destruct (gs_reach _ _ _ _ _ Hg x Hx) as [Hxu Hxv].
        destruct (first_rep L HLn HLo x u (proj1 (HLv x) Hxv) Hxu) as (b1 & w & b2 & Eb & Hxw & Huw).
        assert (Hw : ~ In w (concat out)).
        { intro Hw. exact (Hout x Hx (as_whole _ _ _ Ha w x Hw (strong_sym g x w Hxw))). }
        assert (Hwu : In w (u :: order)).
        { assert (HwL : In w L) by (rewrite Eb; apply in_app_iff; right; now left).
          rewrite E in HwL. apply in_app_iff in HwL as [Hp | Hp]; [| exact Hp].
          exfalso. exact (Hw (as_pre _ _ _ Ha w Hp)). }
        rewrite (nodup_both_after L pre order b1 b2 u w HLn E Eb Hwu Huw). exact Hxw. }
      apply (IH (pre ++ [u]) seen1 (c :: out) E'). constructor.
      - intro x. rewrite Hsc. cbn. rewrite in_app_iff. tauto.
      - cbn. exact (NoDup_app (gs_nodup _ _ _ _ _ Hg) (as_nodup _ _ _ Ha) Hout).
      - intros c' [<- | Hc']; [intros E0; rewrite E0 in Huc; destruct Huc | exact (as_ne _ _ _ Ha c' Hc')].
      - intros c' x y [<- | Hc'] Hx Hy; [| exact (as_strong _ _ _ Ha c' x y Hc' Hx Hy)].
        exact (strong_trans g x u y (Hcs x Hx) (strong_sym g y u (Hcs y Hy))).
      - intros x z Hx Hxz. cbn in Hx |- *. rewrite in_app_iff in Hx |- *.
        destruct Hx as [Hx | Hx]; [| right; exact (as_whole _ _ _ Ha x z Hx Hxz) ].
        destruct (Hall z (reaches_trans g z x u (proj2 Hxz) (proj1 (Hcs x Hx)))); tauto.
      - intros x Hx. cbn in Hx. apply in_app_iff in Hx as [Hx | Hx];
          [exact (proj2 (gs_reach _ _ _ _ _ Hg x Hx)) | exact (as_vertex _ _ _ Ha x Hx)].
      - intros x Hx. cbn. apply in_app_iff. apply in_app_iff in Hx as [Hx | [<- | []]];
          [right; exact (as_pre _ _ _ Ha x Hx) | left; exact Huc].
      - intros x y Hxy Hy. cbn in Hy |- *. rewrite in_app_iff in Hy |- *.
        destruct Hy as [Hy | Hy]; [| right; exact (as_pred _ _ _ Ha x y Hxy Hy)].
        destruct (Hall x (reaches_trans g x y u (reaches_edge g x y Hxy) (proj1 (Hcs y Hy)))); tauto.
      - intros [| c1 o1] c' o2 Eo x y Hx Hxy; cbn in Eo; injection Eo as Eo1 Eo2.
        + subst c' o2. destruct (in_dec SF.eq_dec y c) as [Hy | Hy]; [now left |].
          right. right. cbn. rewrite in_app_iff. intros [Hy' | Hy']; [exact (Hy Hy') |].
          exact (Hout x Hx (as_pred _ _ _ Ha x y Hxy Hy')).
        + subst c1. destruct (as_fwd _ _ _ Ha o1 c' o2 Eo2 x y Hx Hxy) as [Hy | [Hy | Hy]];
            [now left | right; left; cbn; apply in_app_iff; now right |].
          destruct (in_dec SF.eq_dec y c) as [Hyc | Hyc].
          * right. left. cbn. apply in_app_iff. now left.
          * right. right. cbn. rewrite in_app_iff. tauto.
    Qed.

    Lemma concat_rev_perm {A : Type} (l : list (list A)) : Permutation (concat (rev l)) (concat l).
    Proof.
      induction l as [| c l IH]; cbn; [constructor |].
      rewrite concat_app. cbn. rewrite app_nil_r.
      apply (Permutation_trans (Permutation_app_comm _ _)), Permutation_app_head, IH.
    Qed.

    (** [kosaraju] gives the strongly connected components, in a
        topological order. *)
    Theorem kosaraju_spec : components g (kosaraju (vertices g) (succs g)).
    Proof.
      destruct finish_order_spec as (HLn & HLv & HLo).
      destruct (assign_spec (finish_order (vertices g) (succs g)) [] S.empty [] eq_refl) as [seen' Ha].
      { constructor; cbn.
        - intro x. rewrite S.mem_empty. split; [discriminate | tauto].
        - constructor.
        - intros c [].
        - intros c x y [].
        - intros x z [].
        - intros x [].
        - intros x [].
        - intros x y _ [].
        - intros [| ? ?] ? ? E; discriminate. }
      unfold kosaraju.
      set (out := assign _ _ _ _ _) in *.
      assert (Hp : forall x, In x (concat (rev out)) <-> In x (concat out)).
      { intro x. split; apply Permutation_in; [| symmetry]; apply concat_rev_perm. }
      constructor.
      - intros c Hc. apply in_rev in Hc. exact (as_ne _ _ _ Ha c Hc).
      - apply (Permutation_NoDup (Permutation_sym (concat_rev_perm out))), (as_nodup _ _ _ Ha).
      - intro x. rewrite Hp. split.
        + intro Hx. apply (as_pre _ _ _ Ha), HLv, Hx.
        + intro Hx. exact (as_vertex _ _ _ Ha x Hx).
      - intros c x y Hc. apply in_rev in Hc. exact (as_strong _ _ _ Ha c x y Hc).
      - intros c1 c c2 E x y Hx Hxy.
        assert (Eo : out = rev c2 ++ c :: rev c1).
        { rewrite <- (rev_involutive out), E, rev_app_distr. cbn. rewrite <- app_assoc. reflexivity. }
        destruct (as_fwd _ _ _ Ha (rev c2) c (rev c1) Eo x y Hx Hxy) as [Hy | [Hy | Hy]]; [now left | |].
        + right. apply in_concat in Hy as (c' & Hc' & Hy). apply in_concat. exists c'.
          split; [apply in_rev, Hc' | exact Hy].
        + exfalso. apply Hy, (as_pre _ _ _ Ha), HLv, (edge_vertex_r g x y Hwf Hxy).
    Qed.
  End Correct.
End KosarajuLaws.
