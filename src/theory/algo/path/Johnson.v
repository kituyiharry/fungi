(** * Johnson's algorithm: shortest paths between every two vertices, with
    negative weights

    Dijkstra's algorithm from every vertex is fast, but needs weights of at
    least [zero]. Johnson's algorithm first finds a potential [h], a weight
    for each vertex, with [h v <= h u + w] for every edge [u -> v] of weight
    [w]: the distances from a new vertex with an edge of weight [zero] to
    every other, by Bellman-Ford (BellmanFord.v), over the vertices
    [option V.t], [None] being the new one. Then the edge weighs
    [w + h u - h v], which is at least [zero], and along a walk from [s] to
    [t] these add up to its cost plus [h s - h t]: the same for every walk
    from [s] to [t], so the shortest walks are the same. Dijkstra's algorithm
    from each [s] (Dijkstra.v) finds them, and adding [h t - h s] to each
    distance gives the distances with the weights as they were.

    If Bellman-Ford finds a closed walk of negative cost, it gives it, back
    in [V.t], after checking it.

    - [LawfulPathGroupSig] is what it needs of the weights: those of the
      other shortest-path algorithms (Walks.v), with [sub], undoing [add].
    - [OptEq] and [OptMap] are the vertices [option V.t], and maps from
      them, for Bellman-Ford.
    - [Johnson] is the code, over the vertices [vs] and, for each vertex,
      its edges [adj u], as the pairs [(v, w)] of an edge [u -> v] of weight
      [w]. It gives a table of trees, as Floyd-Warshall does (Floyd.v).
    - [JohnsonLaws] proves it, for any edges [wt] that [adj] lists:
      - [jo_ok]: if it gives a table, every [row i] is [good] and [feasible]
        from [i], so its [path]s are the shortest walks from [i] (Relax.v);
      - [jo_cycle], [jo_neg_iff]: it gives a list exactly when some closed
        walk costs less than [zero], and the list, if it is not empty, is
        one. That it is never empty is not proved here. *)

From Stdlib Require Import List Bool Arith Lia.
Import ListNotations.
From Fungi.spec  Require FibHeap.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Export Dijkstra BellmanFord.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The weights *)

(** [sub x y]: [x - y]. *)
Module Type SubOp (Import W : WeightSig).
  Parameter sub : t -> t -> t.
End SubOp.

Module Type PathGroupSig := WeightSig <+ SubOp.

(** [sub] undoes [add]. With the other laws, the weights are a commutative
    group. OCaml's [Int] keeps this one even when a sum overflows. *)
Module Type SubLaws (Import W : PathGroupSig).
  Axiom sub_add : forall x y, add (sub x y) y = x.
End SubLaws.

(** The weights of Johnson's algorithm: [LawfulPathWeightSig] (Walks.v),
    with [sub]. *)
Module Type LawfulPathGroupSig :=
  PathGroupSig <+ MonoidLaws <+ CommLaws <+ WeightLaws <+ CancelLaws <+ SubLaws.

(** What the proofs need of [sub]. *)
Module GroupFacts (W : LawfulPathGroupSig).
  Lemma leb_refl x : W.leb x x = true.
  Proof. destruct (W.leb_total x x); assumption. Qed.

  Lemma add_cancel a b z : W.add a z = W.add b z -> a = b.
  Proof. intro E. apply W.leb_antisym; apply (W.add_leb_cancel _ _ z); rewrite E; apply leb_refl. Qed.

  Lemma sub_self a : W.sub a a = W.zero.
  Proof. apply (add_cancel _ _ a). rewrite W.sub_add, W.add_0_l. reflexivity. Qed.

  Lemma sub_tele a b c : W.add (W.sub a b) (W.sub b c) = W.sub a c.
  Proof. apply (add_cancel _ _ c). rewrite <- W.add_assoc, !W.sub_add. reflexivity. Qed.

  Lemma tele_acc acc a b c w :
    W.add (W.add acc (W.sub a b)) (W.add w (W.sub b c)) = W.add (W.add acc w) (W.sub a c).
  Proof.
    rewrite <- !W.add_assoc. f_equal.
    rewrite W.add_assoc, (W.add_comm (W.sub a b) w), <- W.add_assoc, sub_tele. reflexivity.
  Qed.

  Lemma tele_back c a b : W.add (W.add c (W.sub a b)) (W.sub b a) = c.
  Proof. rewrite <- W.add_assoc, sub_tele, sub_self, W.add_0_r. reflexivity. Qed.

  Lemma shift_step y a b c w :
    W.add (W.add y (W.sub a c)) w = W.add (W.add y (W.add w (W.sub a b))) (W.sub b c).
  Proof. rewrite <- !W.add_assoc. f_equal. rewrite sub_tele. apply W.add_comm. Qed.

  Lemma nonneg_rw hu hv w : W.leb hv (W.add hu w) = true -> W.leb W.zero (W.add w (W.sub hu hv)) = true.
  Proof.
    intro H. apply (W.add_leb_cancel _ _ hv). rewrite W.add_0_l, <- W.add_assoc, W.sub_add, W.add_comm.
    exact H.
  Qed.
End GroupFacts.

(** ** One more vertex *)

(** The vertices, and [None]. *)
Module OptEq (V : EqSig) <: EqSig with Definition t := option V.t.
  Definition t : Type := option V.t.
  Definition equal (a b : t) : bool :=
    match a, b with
    | None, None     => true
    | Some x, Some y => V.equal x y
    | _, _           => false
    end.

  Lemma equal_spec a b : equal a b = true <-> a = b.
  Proof.
    destruct a as [x |], b as [y |]; cbn.
    - rewrite V.equal_spec. split; [intros ->; reflexivity | intro E; injection E as ->; reflexivity].
    - split; intro E; discriminate E.
    - split; intro E; discriminate E.
    - split; intros _; reflexivity.
  Qed.
End OptEq.

(** Maps from the vertices and [None]: what [None] is bound to, and a map
    for the others. *)
Module OptMap (V : EqSig) (M : MapSig with Definition key := V.t) <: MapSig with Definition key := option V.t.
  Definition key : Type := option V.t.
  Definition t (A : Type) : Type := (option A * M.t A)%type.

  Definition empty {A : Type} : t A := (None, M.empty).

  Definition add {A : Type} (k : key) (v : A) (m : t A) : t A :=
    match k with
    | None   => (Some v, snd m)
    | Some k => (fst m, M.add k v (snd m))
    end.

  Definition remove {A : Type} (k : key) (m : t A) : t A :=
    match k with
    | None   => (None, snd m)
    | Some k => (fst m, M.remove k (snd m))
    end.

  Definition find_opt {A : Type} (k : key) (m : t A) : option A :=
    match k with
    | None   => fst m
    | Some k => M.find_opt k (snd m)
    end.

  Definition bindings {A : Type} (m : t A) : list (key * A) :=
    match fst m with Some v => [(None, v)] | None => [] end ++
    map (fun kv => (Some (fst kv), snd kv)) (M.bindings (snd m)).

  Lemma find_empty A k : find_opt k (@empty A) = None.
  Proof. destruct k; [apply M.find_empty | reflexivity]. Qed.

  Lemma find_add_eq A k (v : A) m : find_opt k (add k v m) = Some v.
  Proof. destruct k; [apply M.find_add_eq | reflexivity]. Qed.

  Lemma find_add_neq A k k' (v : A) m : k <> k' -> find_opt k (add k' v m) = find_opt k m.
  Proof.
    intro H. destruct k as [k |], k' as [k' |]; cbn; try reflexivity.
    - apply M.find_add_neq. intros ->. apply H. reflexivity.
    - exfalso. apply H. reflexivity.
  Qed.

  Lemma find_remove_eq A k (m : t A) : find_opt k (remove k m) = None.
  Proof. destruct k; [apply M.find_remove_eq | reflexivity]. Qed.

  Lemma find_remove_neq A k k' (m : t A) : k <> k' -> find_opt k (remove k' m) = find_opt k m.
  Proof.
    intro H. destruct k as [k |], k' as [k' |]; cbn; try reflexivity.
    - apply M.find_remove_neq. intros ->. apply H. reflexivity.
    - exfalso. apply H. reflexivity.
  Qed.

  Lemma bindings_spec A k (v : A) m : In (k, v) (bindings m) <-> find_opt k m = Some v.
  Proof.
    destruct m as [o m]. unfold bindings, find_opt. cbn [fst snd]. rewrite in_app_iff, in_map_iff.
    destruct k as [k |].
    - rewrite <- M.bindings_spec. split.
      + intros [H | ([k' v'] & E & H)].
        * destruct o; [destruct H as [E | []]; discriminate | destruct H].
        * cbn in E. injection E as -> ->. exact H.
      + intro H. right. exists (k, v). split; [reflexivity | exact H].
    - split.
      + intros [H | ([k' v'] & E & _)].
        * destruct o as [x |]; [destruct H as [E | []]; injection E as ->; reflexivity | destruct H].
        * discriminate.
      + intros ->. left. left. reflexivity.
  Qed.

  Lemma nodup_some (l : list V.t) : NoDup l -> NoDup (map Some l).
  Proof.
    induction 1 as [| x l Hx Hl IH]; cbn [map]; constructor; [| exact IH].
    rewrite in_map_iff. intros (y & E & Hy). injection E as ->. contradiction.
  Qed.

  Lemma bindings_nodup A (m : t A) : NoDup (map fst (bindings m)).
  Proof.
    destruct m as [o m]. unfold bindings. cbn [fst snd]. rewrite map_app, map_map.
    pose proof (nodup_some _ (M.bindings_nodup A m)) as H. rewrite map_map in H.
    destruct o as [x |]; cbn [map app]; [| exact H].
    constructor; [| exact H]. rewrite in_map_iff. intros (y & F & _). discriminate.
  Qed.
End OptMap.

(** ** The code *)

Module Johnson (W : PathGroupSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.PQueueOf Q).
  Module OV := OptEq V.
  Module OM := OptMap V M.
  Module B  := BellmanFord W OV OM.
  Module D  := Dijkstra W V S M Q H.

  (** The edges, with [None], which has an edge of weight [zero] to every
      vertex. *)
  Definition oadj (vs : list V.t) (adj : V.t -> list (V.t * W.t)) (u : option V.t) : list (option V.t * W.t) :=
    match u with
    | None   => map (fun v => (Some v, W.zero)) vs
    | Some u => map (fun vw => (Some (fst vw), snd vw)) (adj u)
    end.

  (** The vertices, without [None]. *)
  Fixpoint somes (l : list (option V.t)) : list V.t :=
    match l with
    | []          => []
    | Some v :: l => v :: somes l
    | None :: l   => somes l
    end.

  (** Whether [c] is a closed walk of negative cost. *)
  Definition closed_neg (adj : V.t -> list (V.t * W.t)) (c : list V.t) : bool :=
    match c with
    | [] => false
    | x :: l =>
      V.equal (last l x) x &&
      match D.wcost adj x W.zero l with
      | Some a => negb (W.leb W.zero a)
      | None   => false
      end
    end.

  (** The potential: the distances from [None]; or, if Bellman-Ford finds a
      closed walk of negative cost, that walk, if the check passes, else
      [[]]. *)
  Definition bf_potential (vs : list V.t) (adj : V.t -> list (V.t * W.t)) : (V.t -> W.t) + list V.t :=
    match B.bellman_ford (None :: map Some vs) (oadj vs adj) None with
    | inl d => inl (fun v => match OM.find_opt (Some v) d with
                             | Some (x, _) => fst x
                             | None        => W.zero
                             end)
    | inr c => inr (if closed_neg adj (somes c) then somes c else [])
    end.

  (** The edges from [u], each [u -> v] of weight [w] now of weight
      [w + h u - h v]. *)
  Definition reweight (h : V.t -> W.t) (adj : V.t -> list (V.t * W.t)) (u : V.t) : list (V.t * W.t) :=
    map (fun vw => (fst vw, W.add (snd vw) (W.sub (h u) (h (fst vw))))) (adj u).

  (** [k] more. *)
  Definition shift (k : W.t) (x : D.dist) : D.dist := (W.add (fst x) k, snd x).

  (** The distances of [d], from [s], with the weights as they were: each
      [t], [h t - h s] more. *)
  Definition back_weight (h : V.t -> W.t) (s : V.t) (d : D.tree) : D.tree :=
    fold_left (fun acc te => M.add (fst te) (shift (W.sub (h (fst te)) (h s)) (fst (snd te)), snd (snd te)) acc)
      (M.bindings d) M.empty.

  (** The tree from [s], by Dijkstra's algorithm with the new weights. It
      always finds one, as they are at least [zero]. *)
  Definition tree_of (vs : list V.t) (adj : V.t -> list (V.t * W.t)) (h : V.t -> W.t) (s : V.t) : D.tree :=
    match D.dijkstra vs (reweight h adj) s with
    | inl d => back_weight h s d
    | inr _ => D.init s
    end.

  (** For each vertex, the shortest-path tree from it. *)
  Definition table : Type := M.t D.tree.

  (** The tree from [i]; if [i] is not in the table, only [i], at [zero]. *)
  Definition row (tb : table) (i : V.t) : D.tree :=
    match M.find_opt i tb with
    | Some r => r
    | None   => D.init i
    end.

  (** [johnson vs adj]: the shortest paths from every vertex; or a closed
      walk of negative cost, if there is one. In time [O(n m log m)], [n]
      being the number of vertices and [m] of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]. *)
  Definition johnson (vs : list V.t) (adj : V.t -> list (V.t * W.t)) : table + list V.t :=
    match bf_potential vs adj with
    | inl h => inl (fold_left (fun tb s => M.add s (tree_of vs adj h s) tb) vs M.empty)
    | inr c => inr c
    end.
End Johnson.

(** ** What is proved *)

Module JohnsonLaws (W : LawfulPathGroupSig) (V : EqSig) (S : SetSig with Definition elt := V.t)
    (M : MapSig with Definition key := V.t) (Q : QOrderSig W V) (H : spec.FibHeap.LawfulPQueueOf Q).
  Include Johnson W V S M Q H.
  Module DL := DijkstraLaws W V S M Q H.
  Module BL := BellmanFordLaws W OV OM.
  Module GF := GroupFacts W.
  Import DL.WK GF.

  #[local] Notation lle := (lexleb W.leb).
  #[local] Notation dadd a w := (dplus W.add a w).

  Lemma lle_shift k a b : lle a b = true -> lle (shift k a) (shift k b) = true.
  Proof.
    destruct a as [x i], b as [y j]. unfold lexleb, shift. cbn.
    destruct (W.leb x y) eqn:E1; [| discriminate].
    rewrite (W.add_leb_mono _ _ k E1).
    destruct (W.leb y x) eqn:E2.
    - rewrite (W.add_leb_mono _ _ k E2). auto.
    - rewrite (add_lt _ _ k E2). reflexivity.
  Qed.

  Lemma shift_dadd hp ht hs y w :
    dadd (shift (W.sub hp hs) y) w = shift (W.sub ht hs) (dadd y (W.add w (W.sub hp ht))).
  Proof. unfold shift, dplus. cbn [fst snd]. f_equal. apply shift_step. Qed.

  Lemma fold_add_out {A B} (F : V.t * A -> B) : forall l (m : M.t B) k, ~ In k (map fst l) ->
    M.find_opt k (fold_left (fun acc kv => M.add (fst kv) (F kv) acc) l m) = M.find_opt k m.
  Proof.
    induction l as [| kv l IH]; intros m k Hk; [reflexivity |]. cbn [fold_left].
    rewrite IH; [| intro H; apply Hk; right; exact H].
    apply M.find_add_neq. intro E. apply Hk. left. symmetry. exact E.
  Qed.

  Lemma fold_add_in {A B} (F : V.t * A -> B) : forall l (m : M.t B) k a, NoDup (map fst l) -> In (k, a) l ->
    M.find_opt k (fold_left (fun acc kv => M.add (fst kv) (F kv) acc) l m) = Some (F (k, a)).
  Proof.
    induction l as [| kv l IH]; intros m k a Hnd Hin; [destruct Hin |]. cbn [fold_left].
    cbn [map] in Hnd. apply NoDup_cons_iff in Hnd as [Hn Hnd].
    destruct Hin as [-> | Hin].
    - rewrite fold_add_out; [apply M.find_add_eq | exact Hn].
    - exact (IH _ k a Hnd Hin).
  Qed.

  Section Laws.
    Variable vs : list V.t.
    Variable adj : V.t -> list (V.t * W.t).
    Variable wt : V.t -> V.t -> option W.t.
    (** [adj u] lists the edges from [u]. *)
    Hypothesis Hadj : forall u v w, In (v, w) (adj u) <-> wt u v = Some w.
    (** The ends of every edge are vertices. *)
    Hypothesis Hwv : forall u v w, wt u v = Some w -> In u vs /\ In v vs.

    Lemma wcost_ok x acc l : D.wcost adj x acc l = cost_from wt x acc l.
    Proof. exact (DL.wcost_spec adj wt Hadj x acc l). Qed.

    (** What [closed_neg] passes is a closed walk of negative cost. *)
    Lemma closed_sound c : closed_neg adj c = true -> exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false.
    Proof.
      destruct c as [| x l]; [discriminate |]. cbn [closed_neg]. intro H.
      apply andb_true_iff in H as [Hl Ha]. apply V.equal_spec in Hl.
      rewrite wcost_ok in Ha. destruct (cost_from wt x W.zero l) as [a |] eqn:Hc; [| discriminate].
      exists x, a. split; [| apply negb_true_iff, Ha].
      split; [reflexivity |]. split; [rewrite last_cons_d; exact Hl | exact Hc].
    Qed.

    (** **** The edges, with [None] *)

    Definition owt (u v : option V.t) : option W.t :=
      match u, v with
      | None, Some v   => if in_dec DL.eq_dec v vs then Some W.zero else None
      | Some u, Some v => wt u v
      | _, None        => None
      end.

    #[local] Notation ovs := (None :: map Some vs).

    Lemma oadj_spec u v w : In (v, w) (oadj vs adj u) <-> owt u v = Some w.
    Proof.
      destruct u as [u |], v as [v |]; cbn [oadj owt]; rewrite in_map_iff.
      - split.
        + intros ([v' w'] & E & Hin). cbn in E. injection E as -> ->. apply Hadj, Hin.
        + intro Hw. exists (v, w). split; [reflexivity | apply Hadj, Hw].
      - split; [intros ([v' w'] & E & _); discriminate | intro E; discriminate E].
      - split.
        + intros (v' & E & Hin). injection E as Ev Ew. subst v' w.
          destruct (in_dec DL.eq_dec v vs); [reflexivity | contradiction].
        + destruct (in_dec DL.eq_dec v vs) as [Hin | Hin]; [| intro E; discriminate E].
          intro E. injection E as <-. exists v. split; [reflexivity | exact Hin].
      - split; [intros (v' & E & _); discriminate | intro E; discriminate E].
    Qed.

    Lemma owt_vs u v w : owt u v = Some w -> In u ovs /\ In v ovs.
    Proof.
      destruct u as [u |], v as [v |]; cbn [owt]; intro Hw; try discriminate.
      - destruct (Hwv u v w Hw) as [Hu Hv]. split; right; apply in_map; assumption.
      - destruct (in_dec DL.eq_dec v vs) as [Hin | Hin]; [| discriminate].
        split; [left; reflexivity | right; apply in_map, Hin].
    Qed.

    Lemma cost_lift x acc l : cost_from owt (Some x) acc (map Some l) = cost_from wt x acc l.
    Proof.
      revert x acc. induction l as [| y l IH]; intros x acc; [reflexivity |].
      cbn [map cost_from owt]. destruct (wt x y); [apply IH | reflexivity].
    Qed.

    Lemma last_some (l : list V.t) x : last (map Some l) (Some x) = Some (last l x).
    Proof.
      revert x. induction l as [| y l IH]; intro x; [reflexivity |].
      cbn [map]. rewrite !last_cons_d. apply IH.
    Qed.

    Lemma walk_lift x y l c : walk wt x y l c -> walk owt (Some x) (Some y) (map Some l) c.
    Proof.
      intros (Hh & Hl & Hc). destruct l as [| z l]; [discriminate |]. injection Hh as Ez. subst z.
      split; [reflexivity |]. split.
      - cbn [map]. rewrite last_cons_d, last_some, <- Hl, last_cons_d. reflexivity.
      - cbn [map cost]. rewrite cost_lift. exact Hc.
    Qed.

    Lemma cost_down : forall l x acc c, cost_from owt (Some x) acc l = Some c ->
      exists l0, l = map Some l0 /\ cost_from wt x acc l0 = Some c.
    Proof.
      induction l as [| y l IH]; intros x acc c H; [exists []; split; [reflexivity | exact H] |].
      destruct y as [y |]; [| cbn in H; discriminate H].
      cbn [cost_from owt] in H. destruct (wt x y) as [w |] eqn:Hw; [| discriminate].
      destruct (IH y _ c H) as (l0 & -> & H0). exists (y :: l0). split; [reflexivity |].
      cbn. rewrite Hw. exact H0.
    Qed.

    Lemma walk_down x t p c : walk owt (Some x) t p c ->
      exists t0 p0, t = Some t0 /\ p = map Some p0 /\ walk wt x t0 p0 c.
    Proof.
      intros (Hh & Hl & Hc). destruct p as [| z l]; [discriminate |]. injection Hh as Ez. subst z.
      cbn [cost] in Hc. destruct (cost_down l x W.zero c Hc) as (l0 & -> & H0).
      exists (last l0 x), (x :: l0). split.
      - rewrite <- Hl, last_cons_d, last_some. reflexivity.
      - split; [reflexivity |]. split; [reflexivity |]. split; [apply last_cons_d | exact H0].
    Qed.

    (** A closed walk of negative cost, with the edges from [None]: it is one
        without them. *)
    Lemma neg_lift : neg_walk wt -> neg_cycle owt None.
    Proof.
      intros (x & cy & c & Hw & Hn).
      assert (Hx : In x vs).
      { destruct (Nat.le_gt_cases 2 (length cy)) as [H2 | H2].
        - apply (walk_in wt vs Hwv x x cy c x Hw H2).
          destruct (walk_cons wt x x cy c Hw) as (l & ->). left. reflexivity.
        - exfalso. destruct (walk_cons wt x x cy c Hw) as (l & ->). destruct l; [| cbn in H2; lia].
          destruct (walk_one_inv wt x x c Hw) as [_ ->]. rewrite leb_refl in Hn. discriminate. }
      exists (Some x), [None; Some x], (W.add W.zero W.zero), (map Some cy), c.
      split; [| split; [exact (walk_lift x x cy c Hw) | exact Hn]].
      split; [reflexivity |]. split; [reflexivity |].
      cbn [cost cost_from owt]. destruct (in_dec DL.eq_dec x vs); [reflexivity | contradiction].
    Qed.

    Lemma neg_down : neg_cycle owt None -> neg_walk wt.
    Proof.
      intros (x & q & c & cy & c' & _ & Hw & Hn).
      destruct x as [x |].
      - destruct (walk_down x (Some x) cy c' Hw) as (t0 & p0 & E & _ & Hw0). injection E as <-.
        exists x, p0, c'. split; [exact Hw0 | exact Hn].
      - exfalso. destruct (Nat.le_gt_cases 2 (length cy)) as [H2 | H2].
        + destruct (walk_snoc_inv owt None None cy c' Hw H2) as (p & u & c1 & w & _ & _ & Hu & _).
          destruct u; cbn in Hu; discriminate Hu.
        + destruct (walk_cons owt None None cy c' Hw) as (l & ->). destruct l; [| cbn in H2; lia].
          destruct (walk_one_inv owt None None c' Hw) as [_ ->]. rewrite leb_refl in Hn. discriminate.
    Qed.

    (** **** The potential *)

    (** No edge [u -> v] of weight [w] has [h v] more than [h u + w]. *)
    Lemma potential_feasible h : bf_potential vs adj = inl h ->
      forall u v w, wt u v = Some w -> W.leb (h v) (W.add (h u) w) = true.
    Proof.
      unfold bf_potential. destruct (B.bellman_ford ovs (oadj vs adj) None) as [d | c] eqn:E; [| discriminate].
      intro F. injection F as <-. intros u v w Hw.
      destruct (BL.bf_ok ovs (oadj vs adj) owt None oadj_spec owt_vs d E) as [Hg Hf].
      destruct Hg as ((e & He & _) & _).
      assert (Hreach : forall z, In z vs -> exists ez, OM.find_opt (Some z) d = Some ez).
      { intros z Hz. assert (Hz' : owt None (Some z) = Some W.zero).
        { cbn [owt]. destruct (in_dec DL.eq_dec z vs); [reflexivity | contradiction]. }
        destruct (Hf None (Some z) W.zero e Hz' He) as (ez & Hez & _). eauto. }
      destruct (Hwv u v w Hw) as [Hu _].
      destruct (Hreach u Hu) as ([du pu] & Hdu).
      destruct (Hf (Some u) (Some v) w (du, pu) Hw Hdu) as ([dv pv] & Hdv & Hle).
      change (OM.find_opt (Some v) d = Some (@pair B.dist OV.t dv pv)) in Hdv.
      cbn [OM.find_opt] in Hdu, Hdv. cbv beta. rewrite Hdu, Hdv. exact (lle_fst _ _ Hle).
    Qed.

    (** A list: some closed walk costs less than [zero]; and the list, if it
        is not empty, is one. *)
    Lemma potential_neg c : bf_potential vs adj = inr c ->
      neg_walk wt /\ (c <> [] -> exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof.
      unfold bf_potential. destruct (B.bellman_ford ovs (oadj vs adj) None) as [d | c0] eqn:E; [discriminate |].
      intro F. injection F as <-. split.
      - apply neg_down. exact (proj1 (BL.bf_cycle ovs (oadj vs adj) owt None oadj_spec owt_vs c0 E)).
      - destruct (closed_neg adj (somes c0)) eqn:Hc; [intros _ | intro H; contradiction].
        exact (closed_sound _ Hc).
    Qed.

    (** **** The new weights *)

    Section Reweight.
      Variable h : V.t -> W.t.
      Hypothesis Hh : forall u v w, wt u v = Some w -> W.leb (h v) (W.add (h u) w) = true.

      Definition rwt (u v : V.t) : option W.t := option_map (fun w => W.add w (W.sub (h u) (h v))) (wt u v).

      Lemma reweight_spec u v w : In (v, w) (reweight h adj u) <-> rwt u v = Some w.
      Proof.
        unfold reweight, rwt. rewrite in_map_iff. split.
        - intros ([v' w'] & E & Hin). cbn in E. injection E as Ev Ew. subst v' w.
          apply Hadj in Hin. rewrite Hin. reflexivity.
        - destruct (wt u v) as [w' |] eqn:Hw; [| intro E; discriminate E]. intro E. injection E as <-.
          exists (v, w'). split; [reflexivity | apply Hadj, Hw].
      Qed.

      Lemma rwt_vs u v w : rwt u v = Some w -> In u vs /\ In v vs.
      Proof. unfold rwt. destruct (wt u v) as [w' |] eqn:Hw; [intros _; exact (Hwv u v w' Hw) | discriminate]. Qed.

      Lemma rwt_nonneg u v w : rwt u v = Some w -> W.leb W.zero w = true.
      Proof.
        unfold rwt. destruct (wt u v) as [w' |] eqn:Hw; [| discriminate]. intro E. injection E as <-.
        apply nonneg_rw, Hh, Hw.
      Qed.

      Lemma cost_rw s0 : forall l x acc,
        cost_from rwt x (W.add acc (W.sub (h s0) (h x))) l =
        option_map (fun c => W.add c (W.sub (h s0) (h (last l x)))) (cost_from wt x acc l).
      Proof.
        induction l as [| y l IH]; intros x acc; [reflexivity |].
        cbn [cost_from].
        replace (rwt x y) with (option_map (fun w => W.add w (W.sub (h x) (h y))) (wt x y)) by reflexivity.
        destruct (wt x y) as [w |]; [| reflexivity]. cbn [option_map].
        rewrite tele_acc, IH, last_cons_d. reflexivity.
      Qed.

      (** With the new weights, a walk from [s] to [t] costs [h s - h t]
          more. *)
      Lemma walk_unrw s t p c : walk rwt s t p c -> walk wt s t p (W.add c (W.sub (h t) (h s))).
      Proof.
        intros (Hh0 & Hl & Hc). destruct p as [| x l]; [discriminate |]. injection Hh0 as Ex. subst x.
        cbn [cost] in Hc. pose proof (cost_rw s l s W.zero) as E.
        rewrite sub_self, W.add_0_l in E. rewrite E in Hc.
        destruct (cost_from wt s W.zero l) as [c0 |] eqn:Hc0; [| discriminate].
        cbn [option_map] in Hc. injection Hc as <-.
        rewrite last_cons_d in Hl. rewrite Hl, tele_back.
        split; [reflexivity |]. split; [rewrite last_cons_d; exact Hl | exact Hc0].
      Qed.

      Lemma find_back_d s d t :
        M.find_opt t (back_weight h s d) =
        option_map (fun e => (shift (W.sub (h t) (h s)) (fst e), snd e)) (M.find_opt t d).
      Proof.
        unfold back_weight.
        set (F := fun te : V.t * (D.dist * V.t) =>
                    (shift (W.sub (h (fst te)) (h s)) (fst (snd te)), snd (snd te))).
        change (fun (acc : M.t (D.dist * V.t)) (te : V.t * (D.dist * V.t)) =>
                  M.add (fst te) (shift (W.sub (h (fst te)) (h s)) (fst (snd te)), snd (snd te)) acc)
          with (fun (acc : M.t (D.dist * V.t)) (te : V.t * (D.dist * V.t)) => M.add (fst te) (F te) acc).
        destruct (M.find_opt t d) as [e |] eqn:Ht.
        - rewrite (fold_add_in F _ _ t e); [reflexivity | apply M.bindings_nodup | apply M.bindings_spec, Ht].
        - rewrite (fold_add_out F); [apply M.find_empty |]. intro Hin. apply in_map_iff in Hin as ([t' e] & E & Hin). cbn in E. subst t'.
          apply M.bindings_spec in Hin. congruence.
      Qed.

      (* the same, with the types of the proofs *)
      Lemma find_back s d t :
        @M.find_opt (DL.dist * V.t) t (back_weight h s d) =
        option_map (fun e : DL.dist * V.t => (shift (W.sub (h t) (h s)) (fst e), snd e))
          (@M.find_opt (DL.dist * V.t) t d).
      Proof. exact (find_back_d s d t). Qed.

      (** A shortest-path tree with the new weights gives one with the
          weights as they were. *)
      Lemma back_ok s d : DL.good rwt s d -> DL.feasible rwt d ->
        DL.good wt s (back_weight h s d) /\ DL.feasible wt (back_weight h s d).
      Proof.
        intros Hg Hf. pose proof (DL.ok_root rwt s d Hg Hf) as Hr.
        destruct Hg as (_ & Hwalk & Hpred).
        split; [split; [| split] |].
        - exists ((W.zero, 0), s). rewrite find_back, Hr. cbn [option_map fst snd]. unfold shift. cbn [fst snd].
          rewrite sub_self, W.add_0_l. split; [reflexivity |]. split; [apply lle_refl | intros _; reflexivity].
        - intros t x p Ht. rewrite find_back in Ht. destruct (M.find_opt t d) as [[x' p'] |] eqn:Ht'; [| discriminate].
          cbn [option_map fst snd] in Ht. injection Ht as <- <-. destruct (Hwalk t x' p' Ht') as (q & Hq & Hlen).
          exists q. split; [exact (walk_unrw s t q (fst x') Hq) | exact Hlen].
        - intros t x p Ht. rewrite find_back in Ht. destruct (M.find_opt t d) as [[x' p'] |] eqn:Ht'; [| discriminate].
          cbn [option_map fst snd] in Ht. injection Ht as <- <-.
          destruct (Hpred t x' p' Ht') as [(Et & Ex & Ep) | (w' & y' & q' & Hw' & Hp & Hle)].
          + left. subst. split; [reflexivity |]. split; [| reflexivity].
            unfold shift. cbn [fst snd]. rewrite sub_self, W.add_0_l. reflexivity.
          + right. unfold rwt in Hw'. destruct (wt p' t) as [w |] eqn:Hw; [| discriminate].
            cbn [option_map] in Hw'. injection Hw' as <-.
            exists w, (shift (W.sub (h p') (h s)) y'), q'. split; [reflexivity |].
            split; [rewrite find_back, Hp; reflexivity |].
            rewrite (shift_dadd (h p') (h t)). apply lle_shift, Hle.
        - intros u v w e Hw Hu. rewrite find_back in Hu.
          destruct (M.find_opt u d) as [[du pu] |] eqn:Hu'; [| discriminate].
          cbn [option_map fst snd] in Hu. injection Hu as <-.
          assert (Hw' : rwt u v = Some (W.add w (W.sub (h u) (h v)))) by (unfold rwt; rewrite Hw; reflexivity).
          destruct (Hf u v _ (du, pu) Hw' Hu') as ([dv pv] & Hv & Hle).
          exists (shift (W.sub (h v) (h s)) dv, pv). rewrite find_back, Hv. split; [reflexivity |].
          cbn [fst]. rewrite (shift_dadd (h u) (h v)). apply lle_shift, Hle.
      Qed.

      Lemma tree_of_ok s : DL.good wt s (tree_of vs adj h s) /\ DL.feasible wt (tree_of vs adj h s).
      Proof.
        unfold tree_of. destruct (D.dijkstra vs (reweight h adj) s) as [d | [u v]] eqn:E.
        - destruct (DL.dijkstra_ok vs (reweight h adj) rwt s reweight_spec rwt_vs d E) as [Hg Hf].
          exact (back_ok s d Hg Hf).
        - exfalso. destruct (DL.dijkstra_neg vs (reweight h adj) rwt s reweight_spec u v E) as (w & Hw & Hn).
          rewrite (rwt_nonneg u v w Hw) in Hn. discriminate.
      Qed.
    End Reweight.

    (** **** The end *)

    (** A table: every row [i] is [good] and [feasible] from [i], so its
        [path]s are the shortest walks from [i] (Relax.v). *)
    Theorem jo_ok tb : johnson vs adj = inl tb -> forall i, DL.good wt i (row tb i) /\ DL.feasible wt (row tb i).
    Proof.
      unfold johnson. destruct (bf_potential vs adj) as [h | c] eqn:E; [| discriminate].
      intros F i. injection F as <-.
      pose proof (potential_feasible h E) as Hh.
      unfold row. rewrite (DL.find_fold_add (tree_of vs adj h)).
      destruct (in_dec DL.eq_dec i vs) as [Hi | Hi]; [exact (tree_of_ok h Hh i) |].
      rewrite M.find_empty. split; [apply DL.good_init |].
      intros u v w e Hw Hu. exfalso. unfold D.init in Hu. rewrite DL.find_add_iff, M.find_empty in Hu.
      destruct (DL.eq_dec u i) as [-> | _]; [| discriminate]. exact (Hi (proj1 (Hwv _ _ _ Hw))).
    Qed.

    (** A list: some closed walk costs less than [zero]; and the list, if it
        is not empty, is one. *)
    Theorem jo_cycle c : johnson vs adj = inr c ->
      neg_walk wt /\ (c <> [] -> exists x cc, walk wt x x c cc /\ W.leb W.zero cc = false).
    Proof.
      unfold johnson. destruct (bf_potential vs adj) as [h | c'] eqn:E; [discriminate |].
      intro F. injection F as <-. exact (potential_neg c' E).
    Qed.

    (** It gives a list exactly when some closed walk costs less than
        [zero]. *)
    Theorem jo_neg_iff : neg_walk wt <-> exists c, johnson vs adj = inr c.
    Proof.
      split.
      - intros (x & cy & c & Hw & Hn). destruct (johnson vs adj) as [tb | c'] eqn:E; [exfalso | eauto].
        destruct (jo_ok tb E x) as [Hg Hf]. apply (DL.ok_no_neg wt x (row tb x) Hg Hf).
        exists x, [x], W.zero, cy, c. split; [apply walk_one |]. split; assumption.
      - intros (c & E). exact (proj1 (jo_cycle c E)).
    Qed.
  End Laws.
End JohnsonLaws.
