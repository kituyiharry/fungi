(** * Maximal cliques: the Bron–Kerbosch algorithm

    A clique is a set of vertices that are all adjacent to each other. It is
    maximal when no other vertex is adjacent to all of it: no larger clique
    has it. Two vertices are adjacent when each has an edge to the other: in
    an undirected graph, when there is an edge between them. An edge from a
    vertex to itself does not count, as in [Graph.Cluster], which this
    replaces.

    - [adj], [clique] and [maximal] say what these are, for any
      representation of a graph. [maximal_iff] gives another way to say it:
      every vertex adjacent to all of the clique is in it.
    - [BronKerbosch] is the algorithm. It grows a clique [r], with [p] the
      vertices that could still be added to it and [x] those that could be,
      but whose cliques have all been listed. Each vertex [v] of [p] in turn
      is added to [r], [p] and [x] are cut down to the neighbours of [v], and
      the search goes on from there; then [v] moves from [p] to [x]. When [p]
      and [x] are both empty, [r] is maximal, and listed.
      To add [v], the search goes through its neighbours or through [p] and
      [x], whichever is shorter ([step]), so each step takes time for the
      smaller of the two.
    - [run] does just that. [run_pivot] first picks a pivot [u] in [p] or [x],
      the one with the most neighbours in [p] (Tomita's rule), and adds only
      the vertices of [p] that are not neighbours of [u]: each clique with
      one of those neighbours also has one of the others, or [u]. On graphs
      with many cliques, this skips most of the search, for the cost of
      picking [u] at each step.
    - [Cliques] runs them on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation
    ([BronKerboschLaws]): [run] and [run_pivot] list each maximal clique of
    the graph once. What is listed is a maximal clique ([cliques_sound]),
    every maximal clique is listed ([cliques_complete]), and no two lists
    have the same vertices ([cliques_distinct]); the same for
    [cliques_pivot]. One proof does both: it holds for any pivot that is in
    [p] or [x] ([pivot_sound], [pivot_complete], [pivot_distinct]), and for
    no pivot. [maximal_gequiv]: the maximal cliques do not depend on how the
    graph is stored.

    [CliquesLaws] states these for the extracted functions.

    How it is proved: [r] is a clique, and [p] and [x] together hold the
    vertices adjacent to all of [r]. Then what the search lists from there is
    every maximal clique with [r] and other vertices of [p], once each. A
    clique is listed in the branch of the first of its vertices that is
    added; the later branches do not list it, as that vertex is in [x] by
    then, so not in their cliques. With a pivot [u], a maximal clique has a
    vertex that is not a neighbour of [u]: if all of them were, [u] would be
    adjacent to all of it, and so in it, and then a neighbour of itself.

    The search goes at most as deep as the number of vertices, as each step
    adds one to [r]: [fuel] is their list, and is never used up. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphEquiv.
From Fungi.model Require Import Sigs View.

(** ** Cliques *)

Section Cliques.
  Context {V G : Type} `{GraphOps V G}.
  Implicit Types (g : G) (u v w x y : V) (c k : list V).

  (** [adj g u v]: [u] and [v] are adjacent: two vertices, each with an edge
      to the other. *)
  Definition adj g u v : Prop := u <> v /\ edge g u v /\ edge g v u.

  (** [clique g c]: [c] lists vertices of [g], each once, all adjacent to
      each other. *)
  Definition clique g c : Prop :=
    NoDup c /\ (forall x, In x c -> vertex g x) /\
    (forall x y, In x c -> In y c -> x <> y -> adj g x y).

  (** [maximal g c]: [c] is a clique, and no larger clique has it. *)
  Definition maximal g c : Prop :=
    clique g c /\ forall k, clique g k -> incl c k -> incl k c.

  (** [same c k]: [c] and [k] have the same vertices. *)
  Definition same c k : Prop := forall x, In x c <-> In x k.

  Lemma adj_sym g u v : adj g u v -> adj g v u.
  Proof. intros (Hne & H1 & H2). split; [congruence | split; assumption]. Qed.

  Lemma adj_irrefl g u : ~ adj g u u.
  Proof. intros [Hne _]. exact (Hne eq_refl). Qed.

  (** A clique is maximal exactly when every vertex adjacent to all of it is
      in it. *)
  Lemma maximal_iff {dec : DecEq V} g c :
    maximal g c <-> clique g c /\ forall w, vertex g w -> (forall y, In y c -> adj g y w) -> In w c.
  Proof.
    split.
    - intros [Hc Hm]. split; [exact Hc |]. intros w Hw Hall.
      destruct Hc as (Hn & Hv & Ha).
      apply (Hm (w :: c)); [| intros z Hz; now right | now left].
      split; [| split].
      + constructor; [| exact Hn]. intro Hin. exact (adj_irrefl g w (Hall w Hin)).
      + intros z [<- | Hz]; [exact Hw | exact (Hv z Hz)].
      + intros a b [<- | Ha'] [<- | Hb'] Hab.
        * exfalso. exact (Hab eq_refl).
        * exact (adj_sym g b w (Hall b Hb')).
        * exact (Hall a Ha').
        * exact (Ha a b Ha' Hb' Hab).
    - intros [Hc Hext]. split; [exact Hc |]. intros k Hk Hinc z Hz.
      destruct (in_dec dec_eq z c) as [Hin | Hout]; [exact Hin |].
      destruct Hk as (_ & Hkv & Hka).
      apply Hext; [exact (Hkv z Hz) |]. intros y Hy.
      apply Hka; [exact (Hinc y Hy) | exact Hz | intro E; subst; contradiction].
  Qed.
End Cliques.

(** It does not matter how the graph is stored. *)
Theorem maximal_gequiv {V G1 G2 : Type} `{GraphOps V G1} `{GraphOps V G2}
  (g1 : G1) (g2 : G2) (c : list V) :
  gequiv g1 g2 -> maximal g1 c <-> maximal g2 c.
Proof.
  intros [Hv He].
  assert (Ha : forall u v, adj g1 u v <-> adj g2 u v).
  { intros u v. unfold adj. rewrite (He u v), (He v u). reflexivity. }
  assert (Hc : forall k, clique g1 k <-> clique g2 k).
  { intro k. unfold clique. split; intros (Hn & Hk & Hka); (split; [exact Hn | split]).
    - intros x Hx. apply Hv, Hk, Hx.
    - intros x y Hx Hy Hxy. apply Ha, Hka; assumption.
    - intros x Hx. apply Hv, Hk, Hx.
    - intros x y Hx Hy Hxy. apply Ha, Hka; assumption. }
  unfold maximal. split; intros [H1 H2]; (split; [apply Hc, H1 |]); intros k Hk.
  - apply H2, Hc, Hk.
  - apply H2, Hc, Hk.
Qed.

(** Two lists in order: [R] holds of each with each after it. *)
Lemma ForallOrdPairs_app {A} (R : A -> A -> Prop) l1 l2 :
  ForallOrdPairs R l1 -> ForallOrdPairs R l2 ->
  (forall a b, In a l1 -> In b l2 -> R a b) -> ForallOrdPairs R (l1 ++ l2).
Proof.
  induction 1 as [| a l1 Ha Hl1 IH]; intros H2 Hx; cbn; [exact H2 |].
  constructor.
  - apply Forall_app. split; [exact Ha |].
    apply Forall_forall. intros b Hb. apply Hx; [now left | exact Hb].
  - apply IH; [exact H2 |]. intros a' b Ha' Hb. apply Hx; [now right | exact Hb].
Qed.

(** ** The algorithm *)

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** The Bron–Kerbosch algorithm, with sets [S] of vertices and maps [M] from
    them. A clique is listed with the vertex added last first. *)
Module BronKerbosch (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** The set of the vertices of [l]. *)
  Definition of_list (l : list S.elt) : S.t := fold_left (fun s x => S.add x s) l S.empty.

  (** [look d m v]: what [m] has for [v]; [d] if nothing. *)
  Definition look {A : Type} (d : A) (m : M.t A) (v : S.elt) : A :=
    match M.find_opt v m with Some a => a | None => d end.

  (** The successors of each vertex, as a set. *)
  Definition succ_sets (vs : list S.elt) (succs : S.elt -> list S.elt) : M.t S.t :=
    fold_left (fun m v => M.add v (of_list (succs v)) m) vs M.empty.

  (** The neighbours of [v]: its successors that have an edge back, other
      than itself, with [out] the successors of each vertex as a set. As a
      set, as a list, and their number. *)
  Definition neighbours_of (out : M.t S.t) (succs : S.elt -> list S.elt) (v : S.elt)
    : S.t * (list S.elt * nat) :=
    let s := S.remove v (of_list (filter (fun u => S.mem v (look S.empty out u)) (succs v))) in
    let l := S.elements s in
    (s, (l, length l)).

  (** The neighbours of each vertex. *)
  Definition neighbours (vs : list S.elt) (succs : S.elt -> list S.elt)
    : M.t (S.t * (list S.elt * nat)) :=
    let out := succ_sets vs succs in
    fold_left (fun m v => M.add v (neighbours_of out succs v) m) vs M.empty.

  (** The number of vertices of [l] that [f] says yes to. *)
  Definition count (f : S.elt -> bool) (l : list S.elt) : nat :=
    fold_left (fun n w => if f w then Datatypes.S n else n) l 0.

  (** [step n l d size p ps x xs gone done]: the next [p] and [x], after
      adding a vertex: those of [p] and [x] that are its neighbours. [n] has
      its neighbours, [l] lists them, and there are [d]; [ps] and [xs] are [p]
      and [x] as sets, [size] their number of vertices, and [done] the
      vertices added before, which have moved from [p] to [x], with [gone]
      their set. It goes through [l] or through [p] and [x], whichever is
      shorter. *)
  Definition step (n : S.t) (l : list S.elt) (d size : nat) (p : list S.elt) (ps : S.t)
      (x : list S.elt) (xs : S.t) (gone : S.t) (done : list S.elt)
    : list S.elt * list S.elt :=
    if Init.Nat.ltb size d then
      (filter (fun w => S.mem w n && negb (S.mem w gone)) p,
       filter (fun w => S.mem w n) done ++ filter (fun w => S.mem w n) x)
    else
      (filter (fun w => S.mem w ps && negb (S.mem w gone)) l,
       filter (fun w => S.mem w xs || S.mem w gone) l).

  (** [branch next cands gone done acc]: add each of [cands] in turn, with
      [next]. [done] lists the ones added before, and [gone] is their set:
      they have moved from [p] to [x]. *)
  Fixpoint branch
      (next : S.elt -> S.t -> list S.elt -> list (list S.elt) -> list (list S.elt))
      (cands : list S.elt) (gone : S.t) (done : list S.elt) (acc : list (list S.elt))
      : list (list S.elt) :=
    match cands with
    | []         => acc
    | v :: cands => branch next cands (S.add v gone) (v :: done) (next v gone done acc)
    end.

  (** The vertices of [p] to add: all of them, or, with a pivot [u], those
      that are not neighbours of [u]. [ps] is [p] as a set, and [x] the
      vertices whose cliques are listed. *)
  Definition candidates (nset : S.elt -> S.t)
      (pivot : list S.elt -> S.t -> list S.elt -> option S.elt)
      (p : list S.elt) (ps : S.t) (x : list S.elt) : list S.elt :=
    match pivot p ps x with
    | None   => p
    | Some u => let n := nset u in filter (fun v => negb (S.mem v n)) p
    end.

  (** [expand nset nlist pivot fuel r p x acc]: the maximal cliques with [r]
      and other vertices of [p], in front of [acc]. [nset v] is the set of the
      neighbours of [v], and [nlist v] the list of them with their number.
      [fuel] is a list at least as long as [r] can still get: its elements
      are not used, only its length, to show that the search ends. *)
  Fixpoint expand (nset : S.elt -> S.t) (nlist : S.elt -> list S.elt * nat)
      (pivot : list S.elt -> S.t -> list S.elt -> option S.elt)
      (fuel r p x : list S.elt) (acc : list (list S.elt)) {struct fuel} : list (list S.elt) :=
    match p, fuel with
    | [], _ => match x with [] => r :: acc | _ :: _ => acc end
    | _ :: _, [] => acc
    | _ :: _, _ :: fuel =>
      let ps   := of_list p in
      let xs   := of_list x in
      let size := length p + length x in
      branch (fun v gone done acc =>
                let l  := nlist v in
                let px := step (nset v) (fst l) (snd l) size p ps x xs gone done in
                expand nset nlist pivot fuel (v :: r) (fst px) (snd px) acc)
             (candidates nset pivot p ps x) S.empty [] acc
    end.

  (** No pivot: add every vertex of [p]. *)
  Definition no_pivot (nset : S.elt -> S.t) (nlist : S.elt -> list S.elt * nat)
      (p : list S.elt) (ps : S.t) (x : list S.elt) : option S.elt := None.

  (** Tomita's pivot: the vertex of [p] or [x] with the most neighbours in
      [p], the first of them if there are several. Each is counted through
      its neighbours or through [p], whichever is shorter. *)
  Definition tomita (nset : S.elt -> S.t) (nlist : S.elt -> list S.elt * nat)
      (p : list S.elt) (ps : S.t) (x : list S.elt) : option S.elt :=
    let lp := length p in
    let score w :=
      let l := nlist w in
      if Init.Nat.ltb lp (snd l) then count (fun y => S.mem y (nset w)) p
      else count (fun y => S.mem y ps) (fst l) in
    match p ++ x with
    | []      => None
    | u :: us =>
      Some (fst (fold_left (fun best w =>
                              let n := score w in
                              if Init.Nat.ltb (snd best) n then (w, n) else best)
                           us (u, score u)))
    end.

  (** [run_with pivot vs succs]: the maximal cliques of the graph with the
      vertices [vs] and the successors [succs], with the pivots that [pivot]
      picks. *)
  Definition run_with
      (pivot : (S.elt -> S.t) -> (S.elt -> list S.elt * nat) ->
               list S.elt -> S.t -> list S.elt -> option S.elt)
      (vs : list S.elt) (succs : S.elt -> list S.elt) : list (list S.elt) :=
    let m     := neighbours vs succs in
    let nset  := fun v => fst (look (S.empty, ([], 0)) m v) in
    let nlist := fun v => snd (look (S.empty, ([], 0)) m v) in
    expand nset nlist (pivot nset nlist) vs [] vs [] [].

  (** [run vs succs]: the maximal cliques, with no pivot. *)
  Definition run (vs : list S.elt) (succs : S.elt -> list S.elt) : list (list S.elt) :=
    run_with no_pivot vs succs.

  (** [run_pivot vs succs]: the maximal cliques, with Tomita's pivot. *)
  Definition run_pivot (vs : list S.elt) (succs : S.elt -> list S.elt) : list (list S.elt) :=
    run_with tomita vs succs.
End BronKerbosch.

(** ** It is right *)

(** The algorithm, run on a graph of any lawful representation, and its
    proof. *)
Module BronKerboschLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include BronKerbosch S M.
  Module SF := SetFacts S.

  Section Correct.
    Context {G : Type} {dec : DecEq S.elt}
            {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Implicit Types (u v w y : S.elt) (r p xs k c done : list S.elt) (gone : S.t).

    (** The maximal cliques of [g], with no pivot. *)
    Definition cliques (g : G) : list (list S.elt) := run (vertices g) (succs g).

    (** The maximal cliques of [g], with Tomita's pivot. *)
    Definition cliques_pivot (g : G) : list (list S.elt) := run_pivot (vertices g) (succs g).

    Variable (g : G).
    Hypothesis Hwf : wf g.

    (** *** What holds during the search *)

    (** [common r w]: [w] is a vertex adjacent to all of [r]. *)
    Definition common r w : Prop := vertex g w /\ forall y, In y r -> adj g y w.

    Lemma common_not_in r w : common r w -> ~ In w r.
    Proof. intros [_ Ha] Hin. exact (adj_irrefl g w (Ha w Hin)). Qed.

    (** [between r p k]: [k] has [r], and other vertices of [p]. *)
    Definition between r p k : Prop := incl r k /\ forall w, In w k -> In w r \/ In w p.

    (** [out] lists each maximal clique with [r] and other vertices of [p],
        once. *)
    Definition found r p (out : list (list S.elt)) : Prop :=
      (forall c, In c out -> maximal g c /\ between r p c) /\
      (forall k, maximal g k -> between r p k -> exists c, In c out /\ same c k) /\
      ForallOrdPairs (fun c c' => ~ same c c') out.

    Lemma of_list_spec l y : S.mem y (of_list l) = true <-> In y l.
    Proof.
      unfold of_list.
      enough (H : forall s, S.mem y (fold_left (fun s x => S.add x s) l s) = true <->
                            In y l \/ S.mem y s = true).
      { rewrite H, S.mem_empty. intuition discriminate. }
      induction l as [| x l IH]; intro s; cbn [fold_left In].
      - intuition discriminate.
      - rewrite IH, S.mem_add. intuition congruence.
    Qed.

    (** Ready to search from [r]: [r] is a clique, and [p] and [xs] together
        hold the vertices adjacent to all of it. *)
    Record ok r p xs : Prop := {
      o_clique : clique g r;
      o_nodup  : NoDup p;
      o_common : forall w, In w p \/ In w xs <-> common r w
    }.

    (** *** The search, step by step *)

    Section Expand.
      Variable nset : S.elt -> S.t.
      Hypothesis Hnbr : forall v w, vertex g v -> S.mem w (nset v) = true <-> adj g v w.
      Variable nlist : S.elt -> list S.elt * nat.
      Hypothesis Hlist : forall v w, vertex g v -> In w (fst (nlist v)) <-> S.mem w (nset v) = true.
      Hypothesis Hlnodup : forall v, vertex g v -> NoDup (fst (nlist v)).
      Variable pivot : list S.elt -> S.t -> list S.elt -> option S.elt.
      Hypothesis Hpivot : forall p ps xs u, pivot p ps xs = Some u -> In u p \/ In u xs.

      (** A clique has [v :: r] and other vertices of [p'], the neighbours of
          [v] in [p] that are not [done], exactly when it has [r] and other
          vertices of [p], [v], and none that is [done]. *)
      Lemma between_child r p p' done v k :
        (forall w, In w p -> common r w) -> In v p -> ~ In v done -> incl done p ->
        (forall w, In w p' <-> In w p /\ adj g v w /\ ~ In w done) -> clique g k ->
        between (v :: r) p' k <-> between r p k /\ In v k /\ (forall w, In w done -> ~ In w k).
      Proof.
        intros Hp Hv Hvd Hdp Hp' Hk. split.
        - intros [Hr Hw]. split; [split | split].
          + intros y Hy. apply Hr. now right.
          + intros w Hwk. destruct (Hw w Hwk) as [[<- | Hwr] | Hwp].
            * right. exact Hv.
            * left. exact Hwr.
            * right. apply Hp', Hwp.
          + apply Hr. now left.
          + intros w Hwd Hwk. destruct (Hw w Hwk) as [[<- | Hwr] | Hwp].
            * exact (Hvd Hwd).
            * exact (common_not_in r w (Hp w (Hdp w Hwd)) Hwr).
            * apply Hp' in Hwp as (_ & _ & Hn). exact (Hn Hwd).
        - intros ((Hr & Hw) & Hvk & Hav). split.
          + intros y [<- | Hy]; [exact Hvk | exact (Hr y Hy)].
          + intros w Hwk. destruct (Hw w Hwk) as [Hwr | Hwp]; [left; now right |].
            destruct (dec_eq w v) as [-> | Hne]; [left; now left |].
            right. apply Hp'. split; [exact Hwp | split].
            * destruct Hk as (_ & _ & Hadj). apply Hadj; [exact Hvk | exact Hwk | congruence].
            * intro Hwd. exact (Hav w Hwd Hwk).
      Qed.

      Lemma branch_right next r p xs cands : forall done gone acc,
        ok r p xs ->
        NoDup cands -> incl cands p -> (forall v, In v cands -> ~ In v done) -> incl done p ->
        (forall w, S.mem w gone = true <-> In w done) ->
        (forall v done gone acc, In v cands -> ~ In v done -> incl done p ->
           (forall w, S.mem w gone = true <-> In w done) ->
           exists out p', next v gone done acc = out ++ acc /\
             (forall w, In w p' <-> In w p /\ adj g v w /\ ~ In w done) /\
             found (v :: r) p' out) ->
        exists out, branch next cands gone done acc = out ++ acc /\
          (forall c, In c out -> maximal g c /\ between r p c /\
                     (forall w, In w done -> ~ In w c) /\ exists v, In v cands /\ In v c) /\
          (forall k, maximal g k -> between r p k -> (forall w, In w done -> ~ In w k) ->
                     (exists v, In v cands /\ In v k) -> exists c, In c out /\ same c k) /\
          ForallOrdPairs (fun c c' => ~ same c c') out.
      Proof.
        induction cands as [| v cs IH]; intros done gone acc Hok Hn Hcp Hcd Hdp Hg Hnext;
          cbn [branch].
        { exists []. split; [reflexivity | split; [intros c [] | split; [| constructor]]].
          intros k _ _ _ (v & [] & _). }
        assert (Hcom : forall w, In w p -> common r w).
        { intros w Hw. apply (o_common _ _ _ Hok). now left. }
        assert (Hv : In v p) by (apply Hcp; now left).
        assert (Hvd : ~ In v done) by (apply Hcd; now left).
        (* the branch on [v] *)
        destruct (Hnext v done gone acc (or_introl eq_refl) Hvd Hdp Hg)
          as (out1 & p' & E1 & Hp' & S1 & C1 & D1).
        rewrite E1.
        (* the rest, with [v] done *)
        apply NoDup_cons_iff in Hn as [Hvcs Hncs].
        destruct (IH (v :: done) (S.add v gone) (out1 ++ acc) Hok Hncs) as (out2 & E2 & S2 & C2 & D2).
        { intros w Hw. apply Hcp. now right. }
        { intros w Hw [<- | Hwd]; [exact (Hvcs Hw) | exact (Hcd w (or_intror Hw) Hwd)]. }
        { intros w [<- | Hw]; [exact Hv | exact (Hdp w Hw)]. }
        { intro w. rewrite S.mem_add, Hg. cbn.
          split; intros [E | E]; [left; congruence | right; exact E | left; congruence | right; exact E]. }
        { intros v' d' g' a' Hv'. apply Hnext. now right. }
        exists (out2 ++ out1). split; [rewrite E2, app_assoc; reflexivity |].
        split; [| split].
        - intros c Hc. apply in_app_iff in Hc as [Hc | Hc].
          + destruct (S2 c Hc) as (Hm & Hb & Hav & (w & Hw & Hwc)).
            split; [exact Hm | split; [exact Hb | split]].
            * intros w' Hw'. apply Hav. now right.
            * exists w. split; [now right | exact Hwc].
          + destruct (S1 c Hc) as [Hm Hb].
            apply (between_child r p p' done v c Hcom Hv Hvd Hdp Hp' (proj1 Hm)) in Hb
              as (Hb & Hvc & Hav).
            split; [exact Hm | split; [exact Hb | split; [exact Hav |]]].
            exists v. split; [now left | exact Hvc].
        - intros k Hm Hb Hav (w & Hw & Hwk).
          destruct (in_dec dec_eq v k) as [Hvk | Hvk].
          + destruct (C1 k Hm) as (c & Hc & Hs).
            { apply (between_child r p p' done v k Hcom Hv Hvd Hdp Hp' (proj1 Hm)).
              split; [exact Hb | split; [exact Hvk | exact Hav]]. }
            exists c. split; [apply in_app_iff; now right | exact Hs].
          + destruct Hw as [<- | Hw]; [contradiction |].
            destruct (C2 k Hm Hb) as (c & Hc & Hs).
            { intros w' [<- | Hw']; [exact Hvk | exact (Hav w' Hw')]. }
            { exists w. split; assumption. }
            exists c. split; [apply in_app_iff; now left | exact Hs].
        - apply ForallOrdPairs_app; [exact D2 | exact D1 |].
          intros a b Ha Hb Hs.
          destruct (S2 a Ha) as (_ & _ & Hav & _). destruct (S1 b Hb) as [Hm Hbt].
          apply (between_child r p p' done v b Hcom Hv Hvd Hdp Hp' (proj1 Hm)) in Hbt
            as (_ & Hvb & _).
          apply (Hav v (or_introl eq_refl)). apply Hs. exact Hvb.
      Qed.

      (** Every maximal clique with [r] and other vertices of [p] has a
          candidate, when [p] is not empty. *)
      Lemma cover r p xs k : ok r p xs -> p <> [] ->
        maximal g k -> between r p k ->
        exists v, In v (candidates nset pivot p (of_list p) xs) /\ In v k.
      Proof.
        intros Hok Hp Hm Hb. unfold candidates.
        destruct (pivot p (of_list p) xs) as [u |] eqn:Ep.
        - (* a vertex of [k] that is not a neighbour of [u] *)
          assert (Hu : common r u) by (apply (o_common _ _ _ Hok); exact (Hpivot p (of_list p) xs u Ep)).
          set (f := fun v => if in_dec dec_eq v r then false else negb (S.mem v (nset u))).
          destruct (existsb f k) eqn:E.
          + apply existsb_exists in E as (v & Hvk & Ev). unfold f in Ev.
            destruct (in_dec dec_eq v r) as [_ | Hvr]; [discriminate |].
            exists v. split; [| exact Hvk].
            apply filter_In. split; [| exact Ev].
            destruct (proj2 Hb v Hvk) as [Hvr' | Hvp]; [contradiction | exact Hvp].
          + (* otherwise, [u] is adjacent to all of [k], so in it *)
            exfalso.
            assert (Hall : forall y, In y k -> adj g y u).
            { intros y Hy. destruct (in_dec dec_eq y r) as [Hyr | Hyr].
              - exact (proj2 Hu y Hyr).
              - apply adj_sym, (Hnbr u y (proj1 Hu)).
                destruct (S.mem y (nset u)) eqn:Ey; [reflexivity |].
                assert (Ht : existsb f k = true).
                { apply existsb_exists. exists y. split; [exact Hy |]. unfold f.
                  destruct (in_dec dec_eq y r); [contradiction | rewrite Ey; reflexivity]. }
                congruence. }
            pose proof (proj2 (proj1 (maximal_iff g k) Hm) u (proj1 Hu) Hall) as Huk.
            exact (adj_irrefl g u (Hall u Huk)).
        - (* a vertex of [k] that is not in [r] *)
          assert (H0 : exists v0, In v0 p)
            by (destruct p as [| v0 p0]; [congruence | exists v0; now left]).
          destruct H0 as [v0 Hv0].
          set (f := fun v => if in_dec dec_eq v r then false else true).
          destruct (existsb f k) eqn:E.
          + apply existsb_exists in E as (v & Hvk & Ev). unfold f in Ev.
            destruct (in_dec dec_eq v r) as [_ | Hvr]; [discriminate |].
            exists v. split; [| exact Hvk].
            destruct (proj2 Hb v Hvk) as [Hvr' | Hvp]; [contradiction | exact Hvp].
          + (* otherwise [k] is [r], and [v0] is adjacent to all of it *)
            exfalso.
            assert (Hc0 : common r v0) by (apply (o_common _ _ _ Hok); now left).
            assert (Hkr : forall y, In y k -> In y r).
            { intros y Hy. destruct (in_dec dec_eq y r) as [Hyr | Hyr]; [exact Hyr |].
              assert (Ht : existsb f k = true).
              { apply existsb_exists. exists y. split; [exact Hy |]. unfold f.
                destruct (in_dec dec_eq y r); [contradiction | reflexivity]. }
              congruence. }
            assert (Hv0k : In v0 k).
            { apply (proj2 (proj1 (maximal_iff g k) Hm) v0 (proj1 Hc0)).
              intros y Hy. exact (proj2 Hc0 y (Hkr y Hy)). }
            exact (common_not_in r v0 Hc0 (Hkr v0 Hv0k)).
      Qed.

      (** With [p] empty, [r] is maximal exactly when [xs] is empty too. *)
      Lemma expand_nil fuel r xs acc : ok r [] xs ->
        exists out, expand nset nlist pivot fuel r [] xs acc = out ++ acc /\ found r [] out.
      Proof.
        intros Hok.
        assert (E : expand nset nlist pivot fuel r [] xs acc =
                    match xs with [] => r :: acc | _ :: _ => acc end)
          by (destruct fuel; reflexivity).
        rewrite E. destruct xs as [| x0 xs0].
        - exists [r]. split; [reflexivity |]. split; [| split].
          + intros c [<- | []]. split; [| split; [intros y Hy; exact Hy | intros w Hw; now left]].
            apply maximal_iff. split; [exact (o_clique _ _ _ Hok) |].
            intros w Hw Hall. exfalso.
            assert (Hc : common r w) by (split; assumption).
            apply (o_common _ _ _ Hok) in Hc as [[] | []].
          + intros k Hm [Hr Hk]. exists r. split; [now left |].
            intro y. split; [apply Hr |]. intro Hy. destruct (Hk y Hy) as [H | []]; exact H.
          + constructor; constructor.
        - exists []. split; [reflexivity |]. split; [intros c [] | split; [| constructor]].
          intros k Hm [Hr Hk]. exfalso.
          assert (Hx : common r x0) by (apply (o_common _ _ _ Hok); right; now left).
          assert (Hkr : forall y, In y k -> In y r).
          { intros y Hy. destruct (Hk y Hy) as [H | []]; exact H. }
          assert (Hxk : In x0 k).
          { apply (proj2 (proj1 (maximal_iff g k) Hm) x0 (proj1 Hx)).
            intros y Hy. exact (proj2 Hx y (Hkr y Hy)). }
          exact (common_not_in r x0 Hx (Hkr x0 Hxk)).
      Qed.

      (** The next [p] and [x] are the neighbours of [v] in [p] and [x]. *)
      Lemma step_spec n l d size p ps xs xset gone done v :
        (forall w, S.mem w n = true <-> adj g v w) -> (forall w, In w l <-> S.mem w n = true) ->
        NoDup l -> NoDup p ->
        (forall w, S.mem w ps = true <-> In w p) -> (forall w, S.mem w xset = true <-> In w xs) ->
        (forall w, S.mem w gone = true <-> In w done) ->
        let px := step n l d size p ps xs xset gone done in
        (forall w, In w (fst px) <-> In w p /\ adj g v w /\ ~ In w done) /\
        (forall w, In w (snd px) <-> adj g v w /\ (In w xs \/ In w done)) /\
        NoDup (fst px).
      Proof.
        intros Hn Hl Hln Hpn Hps Hxs Hg px. unfold px, step.
        destruct (Init.Nat.ltb size d); cbn [fst snd]; (split; [| split]).
        - intro w. rewrite filter_In, andb_true_iff, Hn, negb_true_iff, <- not_true_iff_false, Hg.
          tauto.
        - intro w. rewrite in_app_iff, !filter_In, Hn. tauto.
        - apply NoDup_filter, Hpn.
        - intro w. rewrite filter_In, Hl, Hn, andb_true_iff, Hps, negb_true_iff,
            <- not_true_iff_false, Hg.
          tauto.
        - intro w. rewrite filter_In, Hl, Hn, orb_true_iff, Hxs, Hg. tauto.
        - apply NoDup_filter, Hln.
      Qed.

      (** The next [p] and [x], after adding [v]. *)
      Definition child p xs v gone done : list S.elt * list S.elt :=
        step (nset v) (fst (nlist v)) (snd (nlist v)) (length p + length xs)
             p (of_list p) xs (of_list xs) gone done.

      Lemma expand_cons f fuel r p xs acc : p <> [] ->
        expand nset nlist pivot (f :: fuel) r p xs acc =
        branch (fun v gone done acc =>
                  expand nset nlist pivot fuel (v :: r) (fst (child p xs v gone done))
                    (snd (child p xs v gone done)) acc)
               (candidates nset pivot p (of_list p) xs) S.empty [] acc.
      Proof. intro Hp. destruct p; [exfalso; exact (Hp eq_refl) | reflexivity]. Qed.

      Lemma expand_right fuel : forall r p xs acc,
        ok r p xs -> length (vertices g) <= length fuel + length r ->
        exists out, expand nset nlist pivot fuel r p xs acc = out ++ acc /\ found r p out.
      Proof.
        induction fuel as [| f fuel IH]; intros r p xs acc Hok Hf;
          (destruct p as [| v0 p0]; [apply expand_nil, Hok |]).
        - (* the clique would have more vertices than the graph *)
          exfalso.
          assert (H0 : common r v0) by (apply (o_common _ _ _ Hok); left; now left).
          destruct (o_clique _ _ _ Hok) as (Hn & Hvx & _).
          assert (Hn' : NoDup (v0 :: r)) by (constructor; [exact (common_not_in r v0 H0) | exact Hn]).
          assert (Hi : incl (v0 :: r) (vertices g)).
          { intros y [<- | Hy]; [exact (proj1 H0) | exact (Hvx y Hy)]. }
          pose proof (NoDup_incl_length Hn' Hi). cbn in *. lia.
        - rewrite expand_cons by discriminate.
          set (p := v0 :: p0) in *.
          assert (Hnp : p <> []) by discriminate.
          assert (Hcom : forall w, In w p -> common r w).
          { intros w Hw. apply (o_common _ _ _ Hok). now left. }
          assert (Hcp : incl (candidates nset pivot p (of_list p) xs) p).
          { unfold candidates. destruct (pivot p (of_list p) xs); [| intros w Hw; exact Hw].
            intros w Hw. apply filter_In in Hw. exact (proj1 Hw). }
          destruct (branch_right
                      (fun v gone done acc =>
                         expand nset nlist pivot fuel (v :: r) (fst (child p xs v gone done))
                           (snd (child p xs v gone done)) acc)
                      r p xs (candidates nset pivot p (of_list p) xs) [] S.empty acc Hok)
            as (out & E & Hs & Hc & Hd).
          + unfold candidates. destruct (pivot p (of_list p) xs); [apply NoDup_filter |];
              exact (o_nodup _ _ _ Hok).
          + exact Hcp.
          + intros v _ [].
          + intros w [].
          + intro w. rewrite S.mem_empty. split; [discriminate | intros []].
          + (* each branch: the search from [v :: r] *)
            intros v done gone acc' Hv Hvd Hdp Hg.
            assert (Hvp : In v p) by exact (Hcp v Hv).
            assert (Hcv : common r v) by exact (Hcom v Hvp).
            destruct (step_spec (nset v) (fst (nlist v)) (snd (nlist v)) (length p + length xs)
                        p (of_list p) xs (of_list xs) gone done v
                        (fun w => Hnbr v w (proj1 Hcv)) (fun w => Hlist v w (proj1 Hcv)) (Hlnodup v (proj1 Hcv))
                        (o_nodup _ _ _ Hok) (fun w => of_list_spec p w) (fun w => of_list_spec xs w) Hg)
              as (Hpm & Hxm & Hpn).
            fold (child p xs v gone done) in Hpm, Hxm, Hpn.
            destruct (IH (v :: r) (fst (child p xs v gone done)) (snd (child p xs v gone done)) acc')
              as (out' & E' & Hf').
            * constructor.
              -- destruct (o_clique _ _ _ Hok) as (Hn & Hvx & Ha).
                 split; [constructor; [exact (common_not_in r v Hcv) | exact Hn] | split].
                 ++ intros y [<- | Hy]; [exact (proj1 Hcv) | exact (Hvx y Hy)].
                 ++ intros a b [<- | Ha'] [<- | Hb'] Hab.
                    ** exfalso. exact (Hab eq_refl).
                    ** exact (adj_sym g b v (proj2 Hcv b Hb')).
                    ** exact (proj2 Hcv a Ha').
                    ** exact (Ha a b Ha' Hb' Hab).
              -- exact Hpn.
              -- intro w. rewrite Hpm, Hxm. split.
                 ++ intros [(Hw & Ha & _) | (Ha & Hw)].
                    ** split; [exact (proj1 (Hcom w Hw)) |].
                       intros y [<- | Hy]; [exact Ha | exact (proj2 (Hcom w Hw) y Hy)].
                    ** assert (Hc' : common r w).
                       { apply (o_common _ _ _ Hok).
                         destruct Hw as [Hw | Hw]; [right; exact Hw | left; exact (Hdp w Hw)]. }
                       split; [exact (proj1 Hc') |].
                       intros y [<- | Hy]; [exact Ha | exact (proj2 Hc' y Hy)].
                 ++ intros [Hwv Hall].
                    assert (Ha : adj g v w) by (apply Hall; now left).
                    assert (Hc' : common r w).
                    { split; [exact Hwv | intros y Hy; apply Hall; now right]. }
                    apply (o_common _ _ _ Hok) in Hc' as [Hw | Hw].
                    ** destruct (in_dec dec_eq w done) as [Hd' | Hd'].
                       --- right. split; [exact Ha | right; exact Hd'].
                       --- left. split; [exact Hw | split; [exact Ha | exact Hd']].
                    ** right. split; [exact Ha | left; exact Hw].
            * cbn in *. lia.
            * exists out', (fst (child p xs v gone done)). split; [exact E' | split; [exact Hpm | exact Hf']].
          + exists out. split; [exact E |]. split; [| split; [| exact Hd]].
            * intros c Hc'. destruct (Hs c Hc') as (Hm & Hb & _). split; assumption.
            * intros k Hm Hb. apply Hc; [exact Hm | exact Hb | intros w [] |].
              exact (cover r p xs k Hok Hnp Hm Hb).
      Qed.
    End Expand.

    (** *** The sets of neighbours *)

    Lemma look_fold_out {A} (d : A) (f : S.elt -> A) l : forall m y, ~ In y l ->
      look d (fold_left (fun m v => M.add v (f v) m) l m) y = look d m y.
    Proof.
      induction l as [| v l IH]; intros m y Hy; cbn [fold_left]; [reflexivity |].
      rewrite IH by (intro H; apply Hy; now right).
      unfold look. rewrite M.find_add_neq; [reflexivity |]. intro E. apply Hy. left. congruence.
    Qed.

    Lemma look_fold_in {A} (d : A) (f : S.elt -> A) l : forall m y, In y l ->
      look d (fold_left (fun m v => M.add v (f v) m) l m) y = f y.
    Proof.
      induction l as [| v l IH]; intros m y Hy; [destruct Hy |]. cbn [fold_left].
      destruct (in_dec dec_eq y l) as [Hin | Hout]; [exact (IH _ y Hin) |].
      rewrite look_fold_out by exact Hout.
      destruct Hy as [<- | Hy]; [| contradiction].
      unfold look. rewrite M.find_add_eq. reflexivity.
    Qed.

    (** The neighbours of a vertex, as [run_with] looks them up. *)
    Definition nset_of v : S.t :=
      fst (look (S.empty, ([], 0)) (neighbours (vertices g) (succs g)) v).
    Definition nlist_of v : list S.elt * nat :=
      snd (look (S.empty, ([], 0)) (neighbours (vertices g) (succs g)) v).

    Lemma nset_of_entry v : vertex g v ->
      look (S.empty, ([], 0)) (neighbours (vertices g) (succs g)) v =
      neighbours_of (succ_sets (vertices g) (succs g)) (succs g) v.
    Proof. intro Hv. unfold neighbours. cbv zeta. apply look_fold_in, Hv. Qed.

    (** The sets are the neighbours... *)
    Lemma nset_spec v w : vertex g v -> S.mem w (nset_of v) = true <-> adj g v w.
    Proof.
      intro Hv. unfold nset_of. rewrite (nset_of_entry v Hv). unfold neighbours_of. cbn [fst].
      rewrite S.mem_remove, of_list_spec, filter_In. split.
      - intros (Hne & Hw & Hm).
        assert (Hwv : vertex g w) by exact (edge_vertex_r g v w Hwf (conj Hv Hw)).
        unfold succ_sets in Hm. rewrite (look_fold_in S.empty (fun v => of_list (succs g v))) in Hm
          by exact Hwv.
        apply of_list_spec in Hm.
        split; [congruence | split; [exact (conj Hv Hw) | exact (conj Hwv Hm)]].
      - intros (Hne & [_ Hw] & [Hwv Hm]). split; [congruence | split; [exact Hw |]].
        unfold succ_sets. rewrite (look_fold_in S.empty (fun v => of_list (succs g v))) by exact Hwv.
        apply of_list_spec, Hm.
    Qed.

    (** ... and the lists list them, each once. *)
    Lemma nlist_spec v w : vertex g v -> In w (fst (nlist_of v)) <-> S.mem w (nset_of v) = true.
    Proof.
      intro Hv. unfold nlist_of, nset_of. rewrite (nset_of_entry v Hv). unfold neighbours_of.
      cbn [fst snd]. apply S.elements_spec.
    Qed.

    Lemma nlist_nodup v : vertex g v -> NoDup (fst (nlist_of v)).
    Proof.
      intro Hv. unfold nlist_of. rewrite (nset_of_entry v Hv). unfold neighbours_of.
      cbn [fst snd]. apply S.elements_nodup.
    Qed.

    (** *** Any pivot in [p] or [x] *)

    Section Pivot.
      Variable pivot : (S.elt -> S.t) -> (S.elt -> list S.elt * nat) ->
                       list S.elt -> S.t -> list S.elt -> option S.elt.
      Hypothesis Hpivot : forall nset nlist p ps xs u,
        pivot nset nlist p ps xs = Some u -> In u p \/ In u xs.

      Lemma run_with_right : found [] (vertices g) (run_with pivot (vertices g) (succs g)).
      Proof.
        unfold run_with. cbv zeta. fold nset_of nlist_of.
        destruct (expand_right nset_of nset_spec nlist_of nlist_spec nlist_nodup
                    (pivot nset_of nlist_of) (Hpivot nset_of nlist_of)
                    (vertices g) [] (vertices g) [] [])
          as (out & E & Hf).
        - constructor.
          + split; [constructor | split; [intros x [] | intros x y []]].
          + apply vertices_nodup, Hwf.
          + intro w. split.
            * intros [Hw | []]. split; [exact Hw | intros y []].
            * intros [Hw _]. now left.
        - cbn. lia.
        - rewrite app_nil_r in E. rewrite E. exact Hf.
      Qed.

      (** What is listed is a maximal clique. *)
      Theorem pivot_sound c : In c (run_with pivot (vertices g) (succs g)) -> maximal g c.
      Proof. intro Hc. exact (proj1 (proj1 run_with_right c Hc)). Qed.

      (** Every maximal clique is listed. *)
      Theorem pivot_complete k : maximal g k ->
        exists c, In c (run_with pivot (vertices g) (succs g)) /\ same c k.
      Proof.
        intro Hm. apply (proj1 (proj2 run_with_right) k Hm).
        split; [intros y [] |]. intros w Hw. right.
        exact (proj1 (proj2 (proj1 Hm)) w Hw).
      Qed.

      (** No two lists have the same vertices. *)
      Theorem pivot_distinct :
        ForallOrdPairs (fun c c' => ~ same c c') (run_with pivot (vertices g) (succs g)).
      Proof. exact (proj2 (proj2 run_with_right)). Qed.
    End Pivot.

    Lemma no_pivot_in nset nlist p ps xs u :
      no_pivot nset nlist p ps xs = Some u -> In u p \/ In u xs.
    Proof. discriminate. Qed.

    (** Keeping the best so far keeps one of the list. *)
    Lemma fold_pick (f : S.elt * nat -> S.elt -> S.elt * nat) l L : forall best,
      (forall best w, fst (f best w) = fst best \/ fst (f best w) = w) ->
      In (fst best) L -> incl l L -> In (fst (fold_left f l best)) L.
    Proof.
      induction l as [| w l IH]; intros best Hf Hb Hl; cbn [fold_left]; [exact Hb |].
      apply IH; [exact Hf | | intros y Hy; apply Hl; now right].
      destruct (Hf best w) as [-> | ->]; [exact Hb | apply Hl; now left].
    Qed.

    (** Tomita's pivot is in [p] or [x]. *)
    Lemma tomita_in nset nlist p ps xs u :
      tomita nset nlist p ps xs = Some u -> In u p \/ In u xs.
    Proof.
      unfold tomita. cbv zeta. rewrite <- in_app_iff.
      destruct (p ++ xs) as [| u0 us]; [discriminate |].
      intro Eu. injection Eu as <-.
      apply fold_pick; [| now left | intros y Hy; now right].
      intros best w.
      match goal with
      | |- context [if Init.Nat.ltb (snd best) ?n then _ else _] => destruct (Init.Nat.ltb (snd best) n)
      end;
        [right | left]; reflexivity.
    Qed.

    (** *** The theorems *)

    (** What [cliques] lists is a maximal clique... *)
    Theorem cliques_sound c : In c (cliques g) -> maximal g c.
    Proof. exact (pivot_sound no_pivot no_pivot_in c). Qed.

    (** ... every maximal clique is listed... *)
    Theorem cliques_complete k : maximal g k -> exists c, In c (cliques g) /\ same c k.
    Proof. exact (pivot_complete no_pivot no_pivot_in k). Qed.

    (** ... and none twice. *)
    Theorem cliques_distinct : ForallOrdPairs (fun c c' => ~ same c c') (cliques g).
    Proof. exact (pivot_distinct no_pivot no_pivot_in). Qed.

    (** The same with Tomita's pivot. *)
    Theorem cliques_pivot_sound c : In c (cliques_pivot g) -> maximal g c.
    Proof. exact (pivot_sound tomita tomita_in c). Qed.

    Theorem cliques_pivot_complete k : maximal g k -> exists c, In c (cliques_pivot g) /\ same c k.
    Proof. exact (pivot_complete tomita tomita_in k). Qed.

    Theorem cliques_pivot_distinct : ForallOrdPairs (fun c c' => ~ same c c') (cliques_pivot g).
    Proof. exact (pivot_distinct tomita tomita_in). Qed.

    (** So the pivot changes nothing in what is found: each clique listed by
        one is listed by the other, with the same vertices. *)
    Theorem cliques_pivot_same c :
      In c (cliques g) -> exists c', In c' (cliques_pivot g) /\ same c' c.
    Proof. intro Hc. exact (cliques_pivot_complete c (cliques_sound c Hc)). Qed.

    Theorem cliques_same_pivot c :
      In c (cliques_pivot g) -> exists c', In c' (cliques g) /\ same c' c.
    Proof. intro Hc. exact (cliques_complete c (cliques_pivot_sound c Hc)). Qed.
  End Correct.
End BronKerboschLaws.

(** ** Over a view of the graph *)

(** The maximal cliques of the graph [G], with sets [S] of its vertices and
    maps [M] from them. From OCaml, use [Clique.Make], which makes the sets
    and the maps from the order in the view. *)
Module Cliques (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : ViewSig with Definition elt := S.elt).
  Module Run := BronKerbosch S M.

  (** [cliques g]: the maximal cliques of [g], each once, with no pivot. Two
      vertices are adjacent when each has an edge to the other, as in an
      undirected graph; an edge from a vertex to itself does not count. *)
  Definition cliques {W : Type} (g : G.graph W) : list (list S.elt) :=
    Run.run (G.vertices_of g) (G.succs_of g).

  (** [cliques_pivot g]: the same, with Tomita's pivot. *)
  Definition cliques_pivot {W : Type} (g : G.graph W) : list (list S.elt) :=
    Run.run_pivot (G.vertices_of g) (G.succs_of g).
End Cliques.

(** The extracted functions are right, for every graph that keeps the laws of
    the view. [DirectedView] and [UndirectedView] give one for each model. *)
Module CliquesLaws (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : LawfulViewSig with Definition elt := S.elt).
  Include Cliques S M G.
  Module Any := BronKerboschLaws S M.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.
  Module SF := SetFacts S.

  (** The sets tell vertices apart, so the view need not. *)
  #[local] Instance eq_dec : DecEq S.elt := SF.eq_dec.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (c k : list S.elt).

    (** What [cliques] lists is a maximal clique... *)
    Theorem cliques_sound g c : G.inv g -> In c (cliques g) -> maximal g c.
    Proof. exact (fun Hwf => Any.cliques_sound g Hwf c). Qed.

    (** ... every maximal clique is listed... *)
    Theorem cliques_complete g k : G.inv g -> maximal g k -> exists c, In c (cliques g) /\ same c k.
    Proof. exact (fun Hwf => Any.cliques_complete g Hwf k). Qed.

    (** ... and none twice. *)
    Theorem cliques_distinct g : G.inv g -> ForallOrdPairs (fun c c' => ~ same c c') (cliques g).
    Proof. exact (fun Hwf => Any.cliques_distinct g Hwf). Qed.

    (** The same with Tomita's pivot. *)
    Theorem cliques_pivot_sound g c : G.inv g -> In c (cliques_pivot g) -> maximal g c.
    Proof. exact (fun Hwf => Any.cliques_pivot_sound g Hwf c). Qed.

    Theorem cliques_pivot_complete g k : G.inv g -> maximal g k ->
      exists c, In c (cliques_pivot g) /\ same c k.
    Proof. exact (fun Hwf => Any.cliques_pivot_complete g Hwf k). Qed.

    Theorem cliques_pivot_distinct g : G.inv g ->
      ForallOrdPairs (fun c c' => ~ same c c') (cliques_pivot g).
    Proof. exact (fun Hwf => Any.cliques_pivot_distinct g Hwf). Qed.
  End Laws.
End CliquesLaws.
