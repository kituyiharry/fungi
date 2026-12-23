(** * Relaxation: what the single-source shortest-path algorithms share

    Dijkstra's algorithm (Dijkstra.v) and Bellman-Ford (BellmanFord.v) keep
    the same state, a [tree]: for each vertex they have reached, its
    distance from the start [s] so far, as a weight and a number of edges
    ([dist], ordered by [lexleb], Walks.v), and the vertex it was reached
    from, its predecessor. Both change it only by [relax]: an edge
    [u -> v] of weight [w] that leads to [v] more cheaply than its distance
    so far makes [v]'s distance that of [u] plus [w], and [u] its
    predecessor. [path] reads a walk back from the predecessors.

    - [Relax] is the code, extracted with the algorithms.
    - [QOrder] orders the pairs [(distance, vertex)] by distance, as the
      elements of the heap of Dijkstra's algorithm, and [QOrderSig] is what
      it takes as such.
    - [RelaxLaws] proves what both algorithms need, about the [Relax] that
      they include ([RelaxDefs]):
      - [relax_good]: [relax] keeps [good], the invariant: each distance is
        the cost of a walk from [s] with as many edges, and is at least that
        of the predecessor plus the edge from it;
      - [ok_path], [ok_path_none], [ok_no_neg]: once no edge leads anywhere
        more cheaply ([feasible]), [path] gives a shortest walk to every
        vertex that a walk from [s] reaches, and nothing to the others, and
        no closed walk of negative cost can be reached from [s]. So each
        algorithm only has to show that it ends in a [good] and [feasible]
        state.

    Comparing the numbers of edges when the weights are equal is what makes
    [path] work: along predecessors, the number of edges goes down by one at
    each step, so they lead back to [s] in that many steps, even where edges
    weigh [zero]. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Export Walks.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The heap's elements *)

(** What Dijkstra's algorithm takes as the elements of its heap: a distance
    and a vertex, ordered by the distance, as [QOrder] does. *)
Module Type QOrderSig (W : WeightSig) (V : EqSig) := FibHeap.LawfulElemSig
  with Definition t := ((W.t * nat) * V.t)%type
  with Definition leb := fun x y : (W.t * nat) * V.t => lexleb W.leb (fst x) (fst y).

(** Pairs of a distance and a vertex, nearest first. Two pairs are equal
    when their distances and vertices are. *)
Module QOrder (W : LawfulPathWeightSig) (V : EqSig) <: QOrderSig W V.
  Module WK := Walks W.
  Definition t : Type := ((W.t * nat) * V.t)%type.
  Definition leb (x y : t) : bool := lexleb W.leb (fst x) (fst y).
  Definition equal (x y : t) : bool :=
    lexleb W.leb (fst x) (fst y) && lexleb W.leb (fst y) (fst x) && V.equal (snd x) (snd y).

  Lemma leb_total x y : leb x y = true \/ leb y x = true.
  Proof. apply WK.lle_total. Qed.

  Lemma leb_trans x y z : leb x y = true -> leb y z = true -> leb x z = true.
  Proof. apply WK.lle_trans. Qed.

  Lemma equal_spec x y : equal x y = true <-> x = y.
  Proof.
    destruct x as [a u], y as [b v]. unfold equal. cbn. rewrite !andb_true_iff, V.equal_spec. split.
    - intros [[H1 H2] ->]. rewrite (WK.lle_antisym _ _ H1 H2). reflexivity.
    - intro E. injection E as -> ->. rewrite WK.lle_refl. auto.
  Qed.
End QOrder.

(** ** The code *)

Module Relax (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  (** A distance: a weight, and a number of edges. *)
  Definition dist : Type := (W.t * nat)%type.

  (** For each vertex reached, its distance, and its predecessor. *)
  Definition tree : Type := M.t (dist * V.t).

  (* [a], one edge of weight [w] further *)
  #[local] Notation dadd a w := (dplus W.add a w).

  (** Only [s] reached, at distance [zero], with no edges. *)
  Definition init (s : V.t) : tree := M.add s ((W.zero, 0), s) M.empty.

  (** [relax u du v w d]: the edge [u -> v], of weight [w], from [u] at
      distance [du]. If it leads to [v] more cheaply than [d] has, the new
      state, where [u] is [v]'s predecessor; [None] if it does not. *)
  Definition relax (u : V.t) (du : dist) (v : V.t) (w : W.t) (d : tree) : option tree :=
    let y := dadd du w in
    match M.find_opt v d with
    | Some (x, _) => if lexleb W.leb x y then None else Some (M.add v (y, u) d)
    | None        => Some (M.add v (y, u) d)
    end.

  (** [back s d fuel v acc]: the walk from [s] to [v] along the predecessors,
      in front of [acc], in at most [fuel] steps. *)
  Fixpoint back (s : V.t) (d : tree) (fuel : nat) (v : V.t) (acc : list V.t) : option (list V.t) :=
    if V.equal v s then Some (v :: acc)
    else match fuel with
         | O => None
         | Datatypes.S f => match M.find_opt v d with
                            | Some (_, p) => back s d f p (v :: acc)
                            | None        => None
                            end
         end.

  (** [path s d t]: the walk from [s] to [t] along the predecessors, and its
      cost; [None] if [t] is not reached. It has as many steps as [t]'s
      distance has edges. *)
  Definition path (s : V.t) (d : tree) (t : V.t) : option (list V.t * W.t) :=
    match M.find_opt t d with
    | Some (x, _) => match back s d (snd x) t [] with
                     | Some p => Some (p, fst x)
                     | None   => None
                     end
    | None => None
    end.

  (** [t]'s distance from [s], if it is reached. *)
  Definition distance (d : tree) (t : V.t) : option W.t :=
    match M.find_opt t d with
    | Some (x, _) => Some (fst x)
    | None        => None
    end.

  (** [k] steps back along the predecessors from [x]. *)
  Fixpoint back_n (d : tree) (k : nat) (x : V.t) : V.t :=
    match k with
    | O => x
    | Datatypes.S k => match M.find_opt x d with
                       | Some (_, p) => back_n d k p
                       | None        => x
                       end
    end.

  (** [collect d y fuel cur acc]: back along the predecessors from [cur],
      putting each in front of [acc], until [y] comes back. *)
  Fixpoint collect (d : tree) (y : V.t) (fuel : nat) (cur : V.t) (acc : list V.t) : option (list V.t) :=
    match fuel with
    | O => None
    | Datatypes.S f => match M.find_opt cur d with
                       | Some (_, p) => if V.equal p y then Some (y :: acc)
                                        else collect d y f p (p :: acc)
                       | None => None
                       end
    end.

  (** The weight of the edge [u -> v], from [adj]. *)
  Definition weight (adj : V.t -> list (V.t * W.t)) (u v : V.t) : option W.t :=
    match find (fun vw => V.equal (fst vw) v) (adj u) with
    | Some vw => Some (snd vw)
    | None    => None
    end.

  (** The cost of the walk from [x] along [l], added to [acc]. *)
  Fixpoint wcost (adj : V.t -> list (V.t * W.t)) (x : V.t) (acc : W.t) (l : list V.t) : option W.t :=
    match l with
    | [] => Some acc
    | y :: l => match weight adj x y with
                | Some w => wcost adj y (W.add acc w) l
                | None   => None
                end
    end.

  (** Whether [c] is a closed walk of negative cost, from a vertex that [d]
      has reached. *)
  Definition negative (adj : V.t -> list (V.t * W.t)) (d : tree) (c : list V.t) : bool :=
    match c with
    | [] => false
    | x :: l =>
      V.equal (last l x) x &&
      match M.find_opt x d with Some _ => true | None => false end &&
      match wcost adj x W.zero l with
      | Some a => negb (W.leb W.zero a)
      | None   => false
      end
    end.

  (** A closed walk along the predecessors: [n] steps back from [x], then
      on until that vertex comes back. *)
  Definition cycle_of (n : nat) (d : tree) (x : V.t) : option (list V.t) :=
    let y := back_n d n x in collect d y n y [y].

  (** [cycle_of n d x], if it is a closed walk of negative cost from a
      vertex that [d] has reached; [[]] if not. *)
  Definition checked_cycle (n : nat) (adj : V.t -> list (V.t * W.t)) (d : tree) (x : V.t) : list V.t :=
    match cycle_of n d x with
    | Some c => if negative adj d c then c else []
    | None   => []
    end.
End Relax.

(** ** What is proved *)

(** [Relax], as an interface: the algorithms include [Relax], and then
    [RelaxLaws], whose proofs are then about their own copy of it. *)
Module Type RelaxDefs (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  Include Relax W V M.
End RelaxDefs.

Module RelaxLaws (W : LawfulPathWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t)
    (Import R : RelaxDefs W V M).
  Module WK := Walks W.
  Import WK.

  #[local] Notation lle := (lexleb W.leb).
  #[local] Notation dadd a w := (dplus W.add a w).

  Definition eq_dec : forall x y : V.t, {x = y} + {x <> y} := dec_of_eqb V.equal V.equal_spec.

  Lemma find_add_iff {A} (k k' : V.t) (x : A) m :
    M.find_opt k (M.add k' x m) = if eq_dec k k' then Some x else M.find_opt k m.
  Proof. destruct (eq_dec k k') as [-> | Hne]; [apply M.find_add_eq | apply M.find_add_neq, Hne]. Qed.

  (** Adding [f k] for each [k] of [l]. *)
  Lemma find_fold_add {A} (f : V.t -> A) l (t : M.t A) i :
    M.find_opt i (fold_left (fun acc k => M.add k (f k) acc) l t) =
    if in_dec eq_dec i l then Some (f i) else M.find_opt i t.
  Proof.
    revert t. induction l as [| k l IH]; intro t; cbn [fold_left].
    - destruct (in_dec eq_dec i []) as [[] |]. reflexivity.
    - rewrite IH. destruct (in_dec eq_dec i l) as [Hin | Hin], (in_dec eq_dec i (k :: l)) as [Hin' | Hin'].
      + reflexivity.
      + exfalso. apply Hin'. right. exact Hin.
      + rewrite find_add_iff. destruct (eq_dec i k) as [-> | Hne]; [reflexivity |].
        exfalso. destruct Hin' as [E | E]; [exact (Hne (eq_sym E)) | exact (Hin E)].
      + rewrite find_add_iff. destruct (eq_dec i k) as [-> | Hne]; [| reflexivity].
        exfalso. apply Hin'. left. reflexivity.
  Qed.

  (** [d'] has every vertex that [d] has, as near or nearer. *)
  Definition dle (d' d : tree) : Prop :=
    forall v e, M.find_opt v d = Some e -> exists e', M.find_opt v d' = Some e' /\ lle (fst e') (fst e) = true.

  Lemma dle_refl d : dle d d.
  Proof. intros v e He. exists e. split; [exact He | apply lle_refl]. Qed.

  Lemma dle_trans d1 d2 d3 : dle d1 d2 -> dle d2 d3 -> dle d1 d3.
  Proof.
    intros H12 H23 v e He. destruct (H23 v e He) as (e2 & He2 & Hle2).
    destruct (H12 v e2 He2) as (e1 & He1 & Hle1). exists e1. split; [exact He1 |].
    exact (lle_trans _ _ _ Hle1 Hle2).
  Qed.

  Section Laws.
    Variable wt : V.t -> V.t -> option W.t.
    Variable s : V.t.

    (** The invariant: [s] is reached, at [zero] with no edges, or at less;
        each distance is the cost of a walk from [s] with as many edges; and
        each distance, but [s]'s at [zero], is at least that of its
        predecessor, plus the edge from it. *)
    Definition good (d : tree) : Prop :=
      (exists e, M.find_opt s d = Some e /\ lle (fst e) (W.zero, 0) = true /\
                 (fst e = (W.zero, 0) -> e = ((W.zero, 0), s))) /\
      (forall v x p, M.find_opt v d = Some (x, p) ->
         exists q, walk wt s v q (fst x) /\ length q = Datatypes.S (snd x)) /\
      (forall v x p, M.find_opt v d = Some (x, p) ->
         (v = s /\ x = (W.zero, 0) /\ p = s) \/
         exists w y q, wt p v = Some w /\ M.find_opt p d = Some (y, q) /\ lle (dadd y w) x = true).

    Lemma good_init : good (init s).
    Proof.
      unfold init. split; [| split].
      - exists ((W.zero, 0), s). rewrite M.find_add_eq. split; [reflexivity |]. split; [apply lle_refl | auto].
      - intros v x p H. rewrite find_add_iff, M.find_empty in H.
        destruct (eq_dec v s) as [-> |]; [| discriminate]. injection H as <- <-.
        exists [s]. split; [apply walk_one | reflexivity].
      - intros v x p H. rewrite find_add_iff, M.find_empty in H.
        destruct (eq_dec v s) as [-> |]; [| discriminate]. injection H as <- <-. left. auto.
    Qed.

    (** If [relax] does nothing, [v] is as near as the edge leads. *)
    Lemma relax_none u du v w d : relax u du v w d = None ->
      exists e, M.find_opt v d = Some e /\ lle (fst e) (dadd du w) = true.
    Proof.
      unfold relax. cbv zeta. intro H. destruct (M.find_opt v d) as [[x p] |]; [| congruence].
      match type of H with context [if ?b then _ else _] => destruct b eqn:E end; [| discriminate H].
      exists (x, p). auto.
    Qed.

    (** If it does something, [v] is now there. *)
    Lemma relax_some u du v w d d' : relax u du v w d = Some d' ->
      M.find_opt v d' = Some (dadd du w, u) /\
      (forall z, z <> v -> M.find_opt z d' = M.find_opt z d) /\
      forall e, M.find_opt v d = Some e -> lle (fst e) (dadd du w) = false.
    Proof.
      unfold relax. cbv zeta. destruct (M.find_opt v d) as [[x p] |] eqn:Ev.
      - match goal with |- context [if ?b then _ else _] => destruct b eqn:E end;
          [intro H; discriminate H |]. intro H. injection H as <-.
        split; [apply M.find_add_eq |]. split; [intros z Hz; apply M.find_add_neq, Hz |].
        intros e He. injection He as <-. exact E.
      - intro H. injection H as <-. split; [apply M.find_add_eq |].
        split; [intros z Hz; apply M.find_add_neq, Hz | intros e He; discriminate He].
    Qed.

    Lemma relax_dle u du v w d d' : relax u du v w d = Some d' -> dle d' d.
    Proof.
      intros H z e He. destruct (relax_some _ _ _ _ _ _ H) as (Hv & Hz & Hlt).
      destruct (eq_dec z v) as [-> | Hne].
      - exists (dadd du w, u). split; [exact Hv |]. apply lle_false, Hlt, He.
      - exists e. rewrite (Hz z Hne). split; [exact He | apply lle_refl].
    Qed.

    (** [relax] keeps the invariant, from the distance [du] that [d] has for
        [u], along an edge. *)
    Lemma relax_good u du pu v w d d' : good d -> M.find_opt u d = Some (du, pu) ->
      wt u v = Some w -> relax u du v w d = Some d' -> good d'.
    Proof.
      intros (Hroot & Hwalk & Hpred) Hu Hw Hr.
      destruct (relax_some _ _ _ _ _ _ Hr) as (Hv & Hz & Hlt).
      (* [v]'s new distance is less than what it had *)
      assert (Hless : forall e, M.find_opt v d = Some e -> lle (dadd du w) (fst e) = true /\ dadd du w <> fst e).
      { intros e He. pose proof (Hlt e He) as H. split; [exact (lle_false _ _ H) |].
        intro E. rewrite <- E, lle_refl in H. discriminate. }
      split; [| split].
      - destruct Hroot as (e & He & Hle & Heq). destruct (eq_dec s v) as [<- | Hne].
        + exists (dadd du w, u). split; [exact Hv |]. destruct (Hless e He) as [H1 H2].
          split; [exact (lle_trans _ _ _ H1 Hle) |]. intro E. exfalso.
          cbn [fst] in E. rewrite E in H1, H2. apply H2. symmetry. exact (lle_antisym _ _ Hle H1).
        + exists e. rewrite (Hz s Hne). auto.
      - intros z x p H. destruct (eq_dec z v) as [-> | Hne].
        + rewrite Hv in H. injection H as <- <-.
          destruct (Hwalk u du pu Hu) as (q & Hq & Hlen).
          exists (q ++ [v]). split; [exact (walk_snoc wt s u v q (fst du) w Hq Hw) |].
          rewrite length_app, Hlen. cbn. lia.
        + rewrite (Hz z Hne) in H. exact (Hwalk z x p H).
      - intros z x p H. destruct (eq_dec z v) as [-> | Hne].
        + rewrite Hv in H. injection H as <- <-. right.
          destruct (eq_dec u v) as [-> | Hneu].
          * exists w, (dadd du w), v. split; [exact Hw |]. split; [exact Hv |].
            apply lle_dadd. destruct (Hless (du, pu) Hu) as [H1 _]. exact H1.
          * exists w, du, pu. split; [exact Hw |]. rewrite (Hz u Hneu). split; [exact Hu | apply lle_refl].
        + rewrite (Hz z Hne) in H. destruct (Hpred z x p H) as [Hs | (w' & y & q & Hw' & Hp & Hle)];
            [left; exact Hs | right].
          destruct (eq_dec p v) as [-> | Hnep].
          * exists w', (dadd du w), u. split; [exact Hw' |]. split; [exact Hv |].
            apply (lle_trans _ (dadd y w')); [| exact Hle].
            apply lle_dadd. exact (proj1 (Hless (y, q) Hp)).
          * exists w', y, q. rewrite (Hz p Hnep). auto.
    Qed.

    (** **** The end *)

    (** No edge leads anywhere more cheaply: every edge from a vertex
        reached leads to a vertex reached, at most as far as the edge. *)
    Definition feasible (d : tree) : Prop :=
      forall u v w e, wt u v = Some w -> M.find_opt u d = Some e ->
        exists e', M.find_opt v d = Some e' /\ lle (fst e') (dadd (fst e) w) = true.

    Section Ok.
      Variable d : tree.
      Hypothesis Hgood : good d.
      Hypothesis Hfeas : feasible d.

      (* the weights alone *)
      Definition dw (v : V.t) : option W.t := distance d v.

      Lemma dw_feasible : forall u v w x, wt u v = Some w -> dw u = Some x ->
        exists y, dw v = Some y /\ W.leb y (W.add x w) = true.
      Proof.
        intros u v w x Hw Hx. unfold dw, distance in Hx |- *.
        destruct (M.find_opt u d) as [[xu pu] |] eqn:Hu; [| discriminate]. injection Hx as <-.
        destruct (Hfeas u v w (xu, pu) Hw Hu) as ([y p] & Hv & Hle). rewrite Hv.
        exists (fst y). split; [reflexivity |]. exact (lle_fst _ _ Hle).
      Qed.

      (** [s] is still at [zero], with no edges: else a walk from [s] back
          to [s] would cost less than [zero], and going round it would lead
          to [s] more cheaply still. *)
      Lemma ok_root : M.find_opt s d = Some ((W.zero, 0), s).
      Proof.
        destruct Hgood as ((e & He & Hle & Heq) & Hwalk & _).
        destruct (W.leb W.zero (fst (fst e))) eqn:E.
        - rewrite Heq in He; [exact He |].
          destruct e as [[a h] p]. cbn in *. unfold lexleb in Hle. cbn in Hle.
          destruct (W.leb a W.zero) eqn:E1; [| discriminate]. rewrite E in Hle.
          rewrite (W.leb_antisym _ _ E1 E). f_equal. apply Nat.leb_le in Hle. lia.
        - exfalso. destruct e as [[a h] p]. cbn in E.
          destruct (Hwalk s (a, h) p He) as (q & (Hh & Hl & Hc) & _). cbn in Hc.
          destruct q as [| x l]; [discriminate |]. injection Hh as ->.
          cbn in Hc. rewrite last_cons_d in Hl.
          assert (Hc' : cost_from wt s a l = Some (W.add a a)) by (rewrite cost_from_acc, Hc; reflexivity).
          assert (Hd : dw s = Some a) by (unfold dw, distance; rewrite He; reflexivity).
          destruct (potential_from wt dw dw_feasible s l a (W.add a a) a Hd (leb_refl a) Hc') as (z & Hz & Hzc).
          rewrite Hl, Hd in Hz. injection Hz as <-.
          rewrite (add_neg_lt a a E) in Hzc. discriminate.
      Qed.

      (** Along the predecessors, each step is an edge, and its weight is
          the difference of the distances: the walk back costs the
          distance. *)
      Lemma back_ok h : forall v x p acc, M.find_opt v d = Some (x, p) -> snd x = h ->
        exists q, back s d h v acc = Some (q ++ acc) /\ walk wt s v q (fst x).
      Proof.
        induction h as [| h IH]; intros v x p acc Hv Hh.
        - destruct (eq_dec v s) as [-> | Hne].
          + cbn. rewrite (proj2 (V.equal_spec s s) eq_refl). exists [s]. split; [reflexivity |].
            rewrite ok_root in Hv. injection Hv as <- _. apply walk_one.
          + exfalso. destruct Hgood as (_ & _ & Hpred).
            destruct (Hpred v x p Hv) as [(E & _) | (w & y & q & Hw & Hp & Hle)]; [exact (Hne E) |].
            destruct (Hfeas p v w (y, q) Hw Hp) as (e' & He' & Hle'). rewrite Hv in He'. injection He' as <-.
            cbn in Hle'. pose proof (lle_antisym _ _ Hle Hle') as E. rewrite <- E in Hh. discriminate.
        - destruct (eq_dec v s) as [-> | Hne].
          + cbn. rewrite (proj2 (V.equal_spec s s) eq_refl). exists [s]. split; [reflexivity |].
            rewrite ok_root in Hv. injection Hv as <- _. apply walk_one.
          + destruct Hgood as (_ & _ & Hpred).
            destruct (Hpred v x p Hv) as [(E & _) | (w & y & q & Hw & Hp & Hle)]; [exfalso; exact (Hne E) |].
            destruct (Hfeas p v w (y, q) Hw Hp) as (e' & He' & Hle'). rewrite Hv in He'. injection He' as <-.
            cbn in Hle'. pose proof (lle_antisym _ _ Hle Hle') as E. rewrite <- E in Hh |- *.
            cbn in Hh. injection Hh as Hh.
            destruct (IH p y q (v :: acc) Hp Hh) as (r & Hr & Hw').
            exists (r ++ [v]). split.
            * cbn. destruct (V.equal v s) eqn:Es; [apply V.equal_spec in Es; contradiction |].
              rewrite Hv, <- app_assoc. exact Hr.
            * exact (walk_snoc wt s p v r (fst y) w Hw' Hw).
      Qed.

      (** What [path] gives is a shortest walk. *)
      Theorem ok_path t q c : path s d t = Some (q, c) -> shortest wt s t q c.
      Proof.
        unfold path. destruct (M.find_opt t d) as [[x p] |] eqn:Ht; [| discriminate].
        destruct (back_ok (snd x) t x p [] Ht eq_refl) as (r & Hr & Hw).
        rewrite Hr, app_nil_r. intro E. injection E as <- <-.
        split; [exact Hw |]. intros q' c' Hw'.
        assert (Hs : dw s = Some W.zero) by (unfold dw, distance; rewrite ok_root; reflexivity).
        destruct (potential wt dw dw_feasible s t q' c' W.zero Hs (leb_refl _) Hw') as (z & Hz & Hle).
        unfold dw, distance in Hz. rewrite Ht in Hz. injection Hz as <-. exact Hle.
      Qed.

      (** A vertex is reached exactly when a walk from [s] leads to it. *)
      Theorem ok_reached t : (exists e, M.find_opt t d = Some e) <-> exists q c, walk wt s t q c.
      Proof.
        split.
        - intros ([x p] & Ht). destruct Hgood as (_ & Hwalk & _).
          destruct (Hwalk t x p Ht) as (q & Hq & _). eauto.
        - intros (q & c & Hw).
          assert (Hs : dw s = Some W.zero) by (unfold dw, distance; rewrite ok_root; reflexivity).
          destruct (potential wt dw dw_feasible s t q c W.zero Hs (leb_refl _) Hw) as (z & Hz & _).
          unfold dw, distance in Hz. destruct (M.find_opt t d); [eauto | discriminate].
      Qed.

      (** [path] gives a walk to every vertex reached. *)
      Theorem ok_path_some t : (exists q c, walk wt s t q c) -> exists q c, path s d t = Some (q, c).
      Proof.
        intro H. apply ok_reached in H as ([x p] & Ht).
        destruct (back_ok (snd x) t x p [] Ht eq_refl) as (r & Hr & _).
        unfold path. rewrite Ht, Hr. eauto.
      Qed.

      (** So [path] gives nothing only where no walk leads. *)
      Theorem ok_path_none t : path s d t = None -> ~ exists q c, walk wt s t q c.
      Proof. intros H Hw. destruct (ok_path_some t Hw) as (q & c & E). congruence. Qed.

      (** And no closed walk of negative cost can be reached from [s]. *)
      Theorem ok_no_neg : ~ neg_cycle wt s.
      Proof.
        intros (x & q & c & cy & c' & Hq & Hcy & Hneg).
        assert (Hs : dw s = Some W.zero) by (unfold dw, distance; rewrite ok_root; reflexivity).
        destruct (potential wt dw dw_feasible s x q c W.zero Hs (leb_refl _) Hq) as (a & Ha & _).
        destruct Hcy as (Hh & Hl & Hc). destruct cy as [| y l]; [discriminate |]. injection Hh as ->.
        cbn in Hc. rewrite last_cons_d in Hl.
        assert (Hc' : cost_from wt x a l = Some (W.add a c')) by (rewrite cost_from_acc, Hc; reflexivity).
        destruct (potential_from wt dw dw_feasible x l a (W.add a c') a Ha (leb_refl a) Hc') as (z & Hz & Hzc).
        rewrite Hl, Ha in Hz. injection Hz as <-. rewrite (add_neg_lt a c' Hneg) in Hzc. discriminate.
      Qed.

      (** [distance] is the cost of what [path] gives. *)
      Lemma ok_distance t : distance d t = option_map snd (path s d t).
      Proof.
        unfold distance, path. destruct (M.find_opt t d) as [[x p] |] eqn:Ht; [| reflexivity].
        destruct (back_ok (snd x) t x p [] Ht eq_refl) as (r & Hr & _). rewrite Hr. reflexivity.
      Qed.
    End Ok.
  End Laws.
  (** **** Closed walks along the predecessors *)

  Section Cycles.
    Variable adj : V.t -> list (V.t * W.t).
    Variable wt : V.t -> V.t -> option W.t.
    Variable s : V.t.
    (** [adj u] lists the edges from [u]. *)
    Hypothesis Hadj : forall u v w, In (v, w) (adj u) <-> wt u v = Some w.

    Lemma weight_spec u v : weight adj u v = wt u v.
    Proof.
      unfold weight. destruct (find (fun vw => V.equal (fst vw) v) (adj u)) as [[v' w] |] eqn:E.
      - apply find_some in E as [Hin Heq]. cbn in Heq. apply V.equal_spec in Heq. subst v'.
        symmetry. apply Hadj, Hin.
      - destruct (wt u v) as [w |] eqn:Hw; [| reflexivity]. exfalso.
        apply Hadj in Hw. apply (find_none _ _ E) in Hw. cbn in Hw.
        rewrite (proj2 (V.equal_spec v v) eq_refl) in Hw. discriminate.
    Qed.

    Lemma wcost_spec x acc l : wcost adj x acc l = cost_from wt x acc l.
    Proof.
      revert x acc. induction l as [| y l IH]; intros x acc; [reflexivity |].
      cbn. rewrite weight_spec. destruct (wt x y); [apply IH | reflexivity].
    Qed.

    (** What [checked_cycle] gives, if it is not empty, is a closed walk of
        negative cost, from a vertex that a walk from [s] reaches. *)
    Lemma checked_sound n d x : good wt s d ->
      checked_cycle n adj d x <> [] ->
      exists y q a cc, walk wt s y q a /\ walk wt y y (checked_cycle n adj d x) cc /\ W.leb W.zero cc = false.
    Proof.
      intros (_ & Hwalk & _). unfold checked_cycle.
      destruct (cycle_of n d x) as [c |]; [| intro Hc; contradiction].
      destruct (negative adj d c) eqn:Hn; [| intro Hc; contradiction]. intros _.
      destruct c as [| y l]; [discriminate |]. cbn in Hn.
      apply andb_true_iff in Hn as [Hn Ha]. apply andb_true_iff in Hn as [Hl Hy].
      apply V.equal_spec in Hl.
      destruct (M.find_opt y d) as [[dy py] |] eqn:Hd; [| discriminate].
      rewrite wcost_spec in Ha. destruct (cost_from wt y W.zero l) as [a |] eqn:Hc; [| discriminate].
      destruct (Hwalk y dy py Hd) as (q & Hq & _).
      exists y, q, (fst dy), a. split; [exact Hq |]. split; [| apply negb_true_iff, Ha].
      split; [reflexivity |]. split; [rewrite last_cons_d; exact Hl | exact Hc].
    Qed.
  End Cycles.
End RelaxLaws.
