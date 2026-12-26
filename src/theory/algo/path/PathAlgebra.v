(** * Path problems over a semiring

    Many path problems are one problem over different semirings (model/Sigs.v,
    [SemiringSig]): the weight of a walk is the [mul] of the weights of its
    edges, in order, and the answer is the [add] of the weights of all the
    walks from [s] to [t]. With [or] and [and] it says whether [t] can be
    reached; with [min] and [+], the length of a shortest walk; with [+] and
    [*], how many walks there are; with [max] and [min], the width of a widest
    one.

    The algorithm keeps a vector: for each vertex, the [add] of the weights
    of the walks from [s] to it found so far. A [step] takes every walk one
    edge further at once: each vertex [u] adds its value, [mul] the weight of
    each edge [u -> v], into [v]. That a step can do this without listing the
    walks is distributivity ([path_sum_extend], model/Algebra.v).

    - [walks vs adj k s]: the walks of exactly [k] edges from [s];
    - [upto vs adj k s]: the walks of at most [k] edges;
    - [closure vs adj s]: all the walks, as [upto] with one edge fewer than
      there are vertices. With cycles there are infinitely many walks, so this
      is right only where going round a cycle adds nothing: where
      [add one x = one] ([AbsorbLaws], model/Sigs.v), as in reachability, or
      in shortest paths with no weight below zero. Counting walks has no such
      law, and has no closure: [walks] and [upto] count them.
    - [closures vs adj]: the [closure] from each vertex.

    Each takes the vertices [vs] and, for each vertex [u], its edges [adj u],
    as pairs [(v, w)] of an edge [u -> v] of weight [w]. [Algebraic] in
    Algebraic.v runs them over the view of a graph.

    [PathAlgebraLaws] proves them, for any lawful semiring, against an
    explicit sum: for every list [ws] that has each walk from [s] to [t] of
    the right number of edges once, in any order, the vector has at [t] the
    [add] of the weights of [ws]:
    - [walks_spec]: of exactly [k] edges;
    - [upto_spec], [upto_sum]: of at most [k] edges, which is the sum of
      [walks] for each number of edges up to [k];
    - [closure_absorbs]: where [add one x = one], every walk from [s] to [t],
      however long, adds nothing to [closure] at [t]: in reachability, every
      walk makes it [true]; in shortest paths, it is at most the length of
      every walk. And [closure_spec]: it is the sum of the walks with fewer
      edges than there are vertices, so it is a sum of walks, not more.

    How it is proved: [enum k s] lists every walk of [k] edges from [s], once
    each. After [k] steps, the vector at [t] is the sum of the weights of
    those that end at [t] ([walks_enum]): a step adds, into each [v], each
    walk to [u] [mul] the edge [u -> v], and that is each walk of one more
    edge that ends at [v], once. For the closure: a walk with as many edges as
    there are vertices repeats a vertex, so it is a shorter walk [a ++ e]
    with a cycle [c] in it, of weight [a * c * e]; and
    [a * e + a * c * e = a * (one + c) * e = a * e], so the shorter walk
    absorbs it. *)

From Stdlib Require Import List Bool Arith Lia Permutation.
Import ListNotations.
From Fungi.model Require Import Sigs Algebra.
From Fungi.algo.path Require Import Walks.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

Module PathAlgebra (R : SemiringSig) (V : EqSig) (M : MapSig with Definition key := V.t).

  (** A value for each vertex; [zero] for those that have none. *)
  Definition vec : Type := M.t R.t.

  (** The value of [v] in [x]. *)
  Definition get (x : vec) (v : V.t) : R.t :=
    match M.find_opt v x with
    | Some a => a
    | None   => R.zero
    end.

  (** [one] at [s], and [zero] elsewhere: the walk [[s]], with no edges. *)
  Definition single (s : V.t) : vec := M.add s R.one M.empty.

  (** [y], with [a] added to the value of [v]. *)
  Definition bump (y : vec) (v : V.t) (a : R.t) : vec := M.add v (R.add (get y v) a) y.

  (** The value of [u] in [x], [mul] the weight of each edge [u -> v], added
      into [v] in [y]. *)
  Definition push (adj : V.t -> list (V.t * R.t)) (x : vec) (y : vec) (u : V.t) : vec :=
    let xu := get x u in
    fold_left (fun y vw => bump y (fst vw) (R.mul xu (snd vw))) (adj u) y.

  (** Every walk of [x] one edge further. *)
  Definition step (vs : list V.t) (adj : V.t -> list (V.t * R.t)) (x : vec) : vec :=
    fold_left (push adj x) vs M.empty.

  (** The walks of exactly [k] edges from [s]. *)
  Fixpoint walks (vs : list V.t) (adj : V.t -> list (V.t * R.t)) (k : nat) (s : V.t) : vec :=
    match k with
    | O   => single s
    | S k => step vs adj (walks vs adj k s)
    end.

  (** [acc] and [x] added, at each vertex of [vs]. *)
  Definition vadd (vs : list V.t) (acc x : vec) : vec :=
    fold_left (fun acc v => bump acc v (get x v)) vs acc.

  (* [k] more steps from [x], each added into [acc] *)
  Fixpoint upto_from (vs : list V.t) (adj : V.t -> list (V.t * R.t)) (k : nat) (x acc : vec) : vec :=
    match k with
    | O   => acc
    | S k => let x' := step vs adj x in upto_from vs adj k x' (vadd vs acc x')
    end.

  (** The walks of at most [k] edges from [s]. *)
  Definition upto (vs : list V.t) (adj : V.t -> list (V.t * R.t)) (k : nat) (s : V.t) : vec :=
    upto_from vs adj k (single s) (single s).

  (** All the walks from [s], where [add one x = one]: those with fewer edges
      than there are vertices. *)
  Definition closure (vs : list V.t) (adj : V.t -> list (V.t * R.t)) (s : V.t) : vec :=
    upto vs adj (pred (length vs)) s.

  (** The [closure] from each vertex. *)
  Definition closures (vs : list V.t) (adj : V.t -> list (V.t * R.t)) : M.t vec :=
    fold_left (fun m s => M.add s (closure vs adj s) m) vs M.empty.
End PathAlgebra.

(** ** The proofs *)

Module PathAlgebraLaws (R : LawfulSemiringSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  Include PathAlgebra R V M.
  Include SemiringFacts R.

  Definition eq_dec : forall x y : V.t, {x = y} + {x <> y} := dec_of_eqb V.equal V.equal_spec.

  Lemma equal_refl x : V.equal x x = true.
  Proof. apply V.equal_spec. reflexivity. Qed.

  Lemma equal_sym x y : V.equal x y = V.equal y x.
  Proof.
    destruct (V.equal x y) eqn:E, (V.equal y x) eqn:F; try reflexivity.
    - apply V.equal_spec in E. subst. rewrite equal_refl in F. discriminate.
    - apply V.equal_spec in F. subst. rewrite equal_refl in E. discriminate.
  Qed.

  Lemma equal_false x y : x <> y -> V.equal x y = false.
  Proof. intro H. destruct (V.equal x y) eqn:E; [apply V.equal_spec in E; contradiction | reflexivity]. Qed.

  (** *** Sums of lists *)

  Lemma sl_nil : sum_list [] = R.zero.
  Proof. reflexivity. Qed.

  Lemma sl_cons x l : sum_list (x :: l) = R.add x (sum_list l).
  Proof. reflexivity. Qed.

  (** [a] if [b], [zero] if not. *)
  Definition mask (b : bool) (a : R.t) : R.t := if b then a else R.zero.

  Lemma sum_ext_in {A : Type} (f g : A -> R.t) l :
    (forall a, In a l -> f a = g a) -> sum_list (map f l) = sum_list (map g l).
  Proof. intro H. f_equal. apply map_ext_in, H. Qed.

  Lemma sum_zeros {A : Type} (l : list A) : sum_list (map (fun _ => R.zero) l) = R.zero.
  Proof. induction l as [| a l IH]; [reflexivity |]. cbn [map]. rewrite sl_cons, IH. apply R.add_0_l. Qed.

  Lemma sum_add_map {A : Type} (f g : A -> R.t) l :
    sum_list (map (fun a => R.add (f a) (g a)) l) = R.add (sum_list (map f l)) (sum_list (map g l)).
  Proof.
    induction l as [| a l IH]; cbn [map]; [rewrite !sl_nil; symmetry; apply R.add_0_l |].
    rewrite !sl_cons, IH. apply add_swap.
  Qed.

  Lemma sum_swap {A B : Type} (f : A -> B -> R.t) (la : list A) (lb : list B) :
    sum_list (map (fun a => sum_list (map (f a) lb)) la)
    = sum_list (map (fun b => sum_list (map (fun a => f a b) la)) lb).
  Proof.
    induction la as [| a la IH]; cbn [map].
    - rewrite sl_nil. symmetry. apply sum_zeros.
    - rewrite sl_cons, IH, <- sum_add_map. reflexivity.
  Qed.

  Lemma sum_flat_map {A B : Type} (f : B -> R.t) (g : A -> list B) l :
    sum_list (map f (flat_map g l)) = sum_list (map (fun a => sum_list (map f (g a))) l).
  Proof.
    induction l as [| a l IH]; [reflexivity |].
    cbn [flat_map map]. rewrite map_app, sum_list_app, sl_cons, IH. reflexivity.
  Qed.

  Lemma mask_sum {A : Type} b (f : A -> R.t) l :
    mask b (sum_list (map f l)) = sum_list (map (fun a => mask b (f a)) l).
  Proof. destruct b; cbn; [reflexivity | symmetry; apply sum_zeros]. Qed.

  Lemma mask_mul b x w : R.mul (mask b x) w = mask b (R.mul x w).
  Proof. destruct b; cbn; [reflexivity | apply R.mul_0_l]. Qed.

  Lemma mask_mask a b x : mask a (mask b x) = mask b (mask a x).
  Proof. destruct a, b; reflexivity. Qed.

  Lemma sum_mask_filter {A : Type} (p : A -> bool) (f : A -> R.t) l :
    sum_list (map (fun a => mask (p a) (f a)) l) = sum_list (map f (filter p l)).
  Proof.
    induction l as [| a l IH]; [reflexivity |]. cbn [map filter].
    destruct (p a); cbn [mask map]; rewrite ?sl_cons, IH; [reflexivity | apply R.add_0_l].
  Qed.

  (** Over vertices each listed once, only [t] counts. *)
  Lemma sum_mask_at (vs : list V.t) (f : V.t -> R.t) t : NoDup vs ->
    sum_list (map (fun v => mask (V.equal v t) (f v)) vs) = if in_dec eq_dec t vs then f t else R.zero.
  Proof.
    induction vs as [| v vs IH]; intro Hd; [reflexivity |].
    inversion Hd as [| ? ? Hv Hd']; subst. cbn [map]. rewrite sl_cons, (IH Hd').
    destruct (eq_dec v t) as [<- | Hne].
    - rewrite equal_refl. cbn [mask].
      destruct (in_dec eq_dec v vs) as [Hin | _]; [contradiction |].
      destruct (in_dec eq_dec v (v :: vs)) as [_ | Hn]; [apply R.add_0_r | exfalso; apply Hn; left; reflexivity].
    - rewrite (equal_false _ _ Hne). cbn [mask]. rewrite R.add_0_l.
      destruct (in_dec eq_dec t vs) as [Hin | Hn], (in_dec eq_dec t (v :: vs)) as [Hin' | Hn'];
        try reflexivity.
      + exfalso. apply Hn'. right. exact Hin.
      + exfalso. destruct Hin' as [E | Hin']; [exact (Hne E) | exact (Hn Hin')].
  Qed.

  (** *** The vectors *)

  Lemma get_empty t : get M.empty t = R.zero.
  Proof. unfold get. rewrite M.find_empty. reflexivity. Qed.

  Lemma get_bump y v a t : get (bump y v a) t = R.add (get y t) (mask (V.equal v t) a).
  Proof.
    unfold bump, get. destruct (eq_dec v t) as [<- | Hne].
    - rewrite M.find_add_eq, equal_refl. reflexivity.
    - rewrite M.find_add_neq, (equal_false _ _ Hne) by congruence. cbn [mask].
      symmetry. apply R.add_0_r.
  Qed.

  Lemma get_single s t : get (single s) t = mask (V.equal s t) R.one.
  Proof.
    unfold single. change (M.add s R.one M.empty) with (M.add s R.one (@M.empty R.t)).
    unfold get. destruct (eq_dec s t) as [<- | Hne].
    - rewrite M.find_add_eq, equal_refl. reflexivity.
    - rewrite M.find_add_neq, M.find_empty, (equal_false _ _ Hne) by congruence. reflexivity.
  Qed.

  (** What [u] adds into [t] in a step. *)
  Definition contrib (adj : V.t -> list (V.t * R.t)) (x : vec) (u t : V.t) : R.t :=
    sum_list (map (fun vw => mask (V.equal (fst vw) t) (R.mul (get x u) (snd vw))) (adj u)).

  Lemma get_push adj x y u t : get (push adj x y u) t = R.add (get y t) (contrib adj x u t).
  Proof.
    unfold push, contrib. generalize (adj u) as l. intro l. revert y.
    induction l as [| vw l IH]; intro y; cbn [fold_left map].
    - rewrite sl_nil. symmetry. apply R.add_0_r.
    - rewrite IH, get_bump, sl_cons. symmetry. apply R.add_assoc.
  Qed.

  Lemma get_step vs adj x t : get (step vs adj x) t = sum_list (map (fun u => contrib adj x u t) vs).
  Proof.
    unfold step.
    assert (H : forall y, get (fold_left (push adj x) vs y) t
                          = R.add (get y t) (sum_list (map (fun u => contrib adj x u t) vs))).
    { induction vs as [| u vs IH]; intro y; cbn [fold_left map].
      - rewrite sl_nil. symmetry. apply R.add_0_r.
      - rewrite IH, get_push, sl_cons. symmetry. apply R.add_assoc. }
    rewrite H, get_empty. apply R.add_0_l.
  Qed.

  Lemma get_vadd vs acc x t : NoDup vs -> (~ In t vs -> get x t = R.zero) ->
    get (vadd vs acc x) t = R.add (get acc t) (get x t).
  Proof.
    intros Hd Hout. unfold vadd.
    assert (H : forall y, get (fold_left (fun acc v => bump acc v (get x v)) vs y) t
                          = R.add (get y t) (sum_list (map (fun v => mask (V.equal v t) (get x v)) vs))).
    { clear Hd Hout. induction vs as [| v vs IH]; intro y; cbn [fold_left map].
      - rewrite sl_nil. symmetry. apply R.add_0_r.
      - rewrite IH, get_bump, sl_cons. symmetry. apply R.add_assoc. }
    rewrite H, (sum_mask_at vs (get x) t Hd).
    destruct (in_dec eq_dec t vs) as [_ | Hn]; [reflexivity |]. rewrite (Hout Hn). reflexivity.
  Qed.

  (** *** Lists *)

  Lemma nodup_app {A : Type} (l1 l2 : list A) :
    NoDup l1 -> NoDup l2 -> (forall a, In a l1 -> ~ In a l2) -> NoDup (l1 ++ l2).
  Proof.
    induction l1 as [| a l1 IH]; intros H1 H2 Hdis; [exact H2 |].
    inversion H1 as [| ? ? Ha H1']; subst. cbn. constructor.
    - rewrite in_app_iff. intros [H | H]; [exact (Ha H) | exact (Hdis a (or_introl eq_refl) H)].
    - apply IH; [exact H1' | exact H2 |]. intros b Hb. apply Hdis. right. exact Hb.
  Qed.

  Lemma nodup_map_inj {A B : Type} (f : A -> B) l : NoDup l ->
    (forall x y, In x l -> In y l -> f x = f y -> x = y) -> NoDup (map f l).
  Proof.
    induction l as [| a l IH]; intros Hd Hinj; cbn; [constructor |].
    inversion Hd as [| ? ? Ha Hd']; subst. constructor.
    - intro Hin. apply in_map_iff in Hin as (b & Hb & Hin).
      assert (a = b) as <- by (apply Hinj; [left; reflexivity | right; exact Hin | symmetry; exact Hb]).
      exact (Ha Hin).
    - apply IH; [exact Hd' |]. intros x y Hx Hy. apply Hinj; right; assumption.
  Qed.

  Lemma nodup_flat_map {A B : Type} (f : A -> list B) l :
    NoDup l -> (forall a, In a l -> NoDup (f a)) ->
    (forall a b x, In a l -> In b l -> In x (f a) -> In x (f b) -> a = b) -> NoDup (flat_map f l).
  Proof.
    induction l as [| a l IH]; intros Hl Hf Hdis; cbn; [constructor |].
    inversion Hl as [| ? ? Ha Hl']; subst. apply nodup_app.
    - apply Hf. left. reflexivity.
    - apply IH; [exact Hl' | intros b Hb; apply Hf; right; exact Hb |].
      intros b c x Hb Hc. apply Hdis; right; assumption.
    - intros x Hx Hin. apply in_flat_map in Hin as (b & Hb & Hx').
      assert (a = b) as <- by (apply (Hdis a b x); [left; reflexivity | right; exact Hb | exact Hx | exact Hx']).
      exact (Ha Hb).
  Qed.

  Lemma last_cons {A : Type} (y d : A) l : last (y :: l) d = last l y.
  Proof.
    revert y d. induction l as [| z l IH]; intros y d; [reflexivity |].
    change (last (y :: z :: l) d) with (last (z :: l) d). rewrite !IH. reflexivity.
  Qed.

  Lemma last_app_cons {A : Type} (a : list A) y r d : last (a ++ y :: r) d = last (y :: r) d.
  Proof.
    revert d. induction a as [| x a IH]; intro d; [reflexivity |].
    cbn [app]. rewrite last_cons, IH, !last_cons. reflexivity.
  Qed.

  Lemma not_nodup_split {A : Type} (dec : forall x y : A, {x = y} + {x <> y}) (l : list A) :
    ~ NoDup l -> exists a x b e, l = a ++ x :: b ++ x :: e.
  Proof.
    induction l as [| y l IH]; intro Hn; [exfalso; apply Hn; constructor |].
    destruct (in_dec dec y l) as [Hin | Hin].
    - apply in_split in Hin as (b & e & ->). exists [], y, b, e. reflexivity.
    - destruct IH as (a & x & b & e & ->).
      + intro Hd. apply Hn. constructor; assumption.
      + exists (y :: a), x, b, e. reflexivity.
  Qed.

  (** *** Walks *)

  Section Walks.
    Variable vs : list V.t.
    Variable adj : V.t -> list (V.t * R.t).
    Variable wt : V.t -> V.t -> option R.t.

    (** The vertices, each once; for each vertex [u], [adj u] lists the
        edges from [u], each once, with their weights [wt]; and only
        vertices have edges. What [adj] gives for anything else is never
        read. *)
    Hypothesis Hvs : NoDup vs.
    Hypothesis Hadj : forall u v w, In u vs -> (In (v, w) (adj u) <-> wt u v = Some w).
    Hypothesis Hnd : forall u, In u vs -> NoDup (map fst (adj u)).
    Hypothesis Hwv : weights_within vs wt.

    (* the edges of the vertices, and none for anything else *)
    Let ad (u : V.t) : list (V.t * R.t) := if in_dec eq_dec u vs then adj u else [].

    Lemma ad_in u : In u vs -> ad u = adj u.
    Proof. intro Hu. unfold ad. destruct (in_dec eq_dec u vs) as [_ | Hn]; [reflexivity | contradiction]. Qed.

    Lemma ad_spec u v w : In (v, w) (ad u) <-> wt u v = Some w.
    Proof.
      unfold ad. destruct (in_dec eq_dec u vs) as [Hu | Hu]; [exact (Hadj u v w Hu) |].
      split; [intros [] |]. intro Hw. exact (Hu (proj1 (Hwv u v w Hw))).
    Qed.

    Lemma ad_nd u : NoDup (map fst (ad u)).
    Proof. unfold ad. destruct (in_dec eq_dec u vs) as [Hu | _]; [exact (Hnd u Hu) | constructor]. Qed.

    (** The weight of the walk from [x] through [l]: the [mul] of the weights
        of its edges, in order; [None] if one of them is not an edge. *)
    Fixpoint wfrom (x : V.t) (l : list V.t) : option R.t :=
      match l with
      | []     => Some R.one
      | y :: l => match wt x y, wfrom y l with
                  | Some w, Some r => Some (R.mul w r)
                  | _, _           => None
                  end
      end.

    (** The weight of a walk, as a list of its vertices. *)
    Definition wl (p : list V.t) : option R.t :=
      match p with
      | []     => None
      | x :: l => wfrom x l
      end.

    (** [p] is a walk from [s] to [t] of [k] edges. *)
    Definition walk_of (s t : V.t) (k : nat) (p : list V.t) : Prop :=
      exists l w, p = s :: l /\ length l = k /\ last p s = t /\ wl p = Some w.

    (** The weight of [p], and [zero] if it is not a walk. *)
    Definition wval (p : list V.t) : R.t :=
      match wl p with
      | Some w => w
      | None   => R.zero
      end.

    Lemma wfrom_snoc x l v : wfrom x (l ++ [v]) =
      match wfrom x l, wt (last (x :: l) x) v with
      | Some r, Some w => Some (R.mul r w)
      | _, _           => None
      end.
    Proof.
      revert x. induction l as [| y l IH]; intro x.
      - cbn [app wfrom last]. destruct (wt x v) as [w |]; [| reflexivity].
        rewrite R.mul_1_r, R.mul_1_l. reflexivity.
      - cbn [app wfrom]. rewrite IH, !last_cons.
        destruct (wt x y) as [a |], (wfrom y l) as [r |], (wt (last l y) v) as [w |];
          try reflexivity.
        rewrite R.mul_assoc. reflexivity.
    Qed.

    Lemma wl_join a y r : wl (a ++ y :: r) =
      match wl (a ++ [y]), wl (y :: r) with
      | Some u, Some v => Some (R.mul u v)
      | _, _           => None
      end.
    Proof.
      destruct a as [| x a]; cbn [app wl].
      - cbn [wfrom]. destruct (wfrom y r) as [v |]; [rewrite R.mul_1_l |]; reflexivity.
      - revert x. induction a as [| z a IH]; intro x; cbn [app wfrom].
        + destruct (wt x y) as [w |], (wfrom y r) as [v |]; try reflexivity.
          rewrite R.mul_1_r. reflexivity.
        + rewrite IH. destruct (wt x z) as [w |], (wfrom z (a ++ [y])) as [u |], (wfrom y r) as [v |];
            try reflexivity.
          rewrite R.mul_assoc. reflexivity.
    Qed.

    (** Every vertex of a walk with an edge is a vertex. *)
    Lemma wfrom_within x l w : wfrom x l = Some w -> l <> [] -> incl (x :: l) vs.
    Proof.
      revert x w. induction l as [| y l IH]; intros x w Hw Hl; [contradiction |].
      cbn [wfrom] in Hw. destruct (wt x y) as [a |] eqn:Ha, (wfrom y l) as [r |] eqn:Hr; try discriminate.
      destruct (Hwv _ _ _ Ha) as [Hx Hy].
      intros z [<- | Hz]; [exact Hx |].
      destruct l as [| y' l]; [destruct Hz as [<- | []]; exact Hy |].
      exact (IH y r Hr ltac:(discriminate) z Hz).
    Qed.

    (** Only a vertex has edges. *)
    Lemma ad_out u : ~ In u vs -> ad u = [].
    Proof. intro Hu. unfold ad. destruct (in_dec eq_dec u vs); [contradiction | reflexivity]. Qed.

    (** *** Every walk of [k] edges from [s], once each *)

    Fixpoint enum (k : nat) (s : V.t) : list (list V.t) :=
      match k with
      | O   => [[s]]
      | S k => flat_map (fun p => map (fun vw => p ++ [fst vw]) (ad (last p s))) (enum k s)
      end.

    Lemma enum_spec k s p :
      In p (enum k s) <-> exists l w, p = s :: l /\ length l = k /\ wl p = Some w.
    Proof.
      revert p. induction k as [| k IH]; intro p; cbn [enum].
      - split.
        + intros [<- | []]. exists [], R.one. repeat split.
        + intros (l & w & -> & Hl & _). destruct l; [left; reflexivity | discriminate].
      - rewrite in_flat_map. split.
        + intros (q & Hq & Hp). apply IH in Hq as (l & w & -> & Hl & Hw).
          apply in_map_iff in Hp as ([v w'] & <- & Hvw). apply ad_spec in Hvw.
          exists (l ++ [v]), (R.mul w w'). cbn [fst]. repeat split.
          * rewrite length_app, Hl. cbn. lia.
          * cbn [wl app] in Hw |- *. rewrite wfrom_snoc, Hw, Hvw. reflexivity.
        + intros (l & w & -> & Hl & Hw).
          destruct (exists_last (l := l) ltac:(intros ->; discriminate)) as (l' & v & ->).
          cbn [wl] in Hw. rewrite wfrom_snoc in Hw.
          destruct (wfrom s l') as [r |] eqn:Hr, (wt (last (s :: l') s) v) as [w' |] eqn:Hw';
            try discriminate.
          exists (s :: l'). split.
          * apply IH. exists l', r. repeat split; [| exact Hr].
            rewrite length_app in Hl. cbn in Hl. lia.
          * apply in_map_iff. exists (v, w'). split; [reflexivity |]. apply ad_spec. exact Hw'.
    Qed.

    Lemma enum_nodup k s : NoDup (enum k s).
    Proof.
      induction k as [| k IH]; cbn [enum]; [repeat constructor; intros [] |].
      apply nodup_flat_map; [exact IH | |].
      - intros q _. rewrite <- (map_map fst (fun v => q ++ [v])).
        apply nodup_map_inj; [apply ad_nd |]. intros x y _ _ E. apply app_inj_tail in E. apply E.
      - intros q q' x _ _ Hx Hx'.
        apply in_map_iff in Hx as (vw & <- & _). apply in_map_iff in Hx' as (vw' & E & _).
        apply app_inj_tail in E. symmetry. apply E.
    Qed.

    (** *** After [k] steps *)

    Lemma walks_enum k s t : get (walks vs adj k s) t =
      sum_list (map (fun p => mask (V.equal (last p s) t) (wval p)) (enum k s)).
    Proof.
      revert t. induction k as [| k IH]; intro t; cbn [walks enum map].
      - rewrite get_single, sl_cons, sl_nil, R.add_0_r. reflexivity.
      - set (P := enum k s). set (x := walks vs adj k s).
        (* what each walk [p] adds: its weight times each edge from its end *)
        set (h := fun p => sum_list (map (fun vw => mask (V.equal (fst vw) t) (R.mul (wval p) (snd vw)))
                                         (ad (last p s)))).
        transitivity (sum_list (map h P)).
        + rewrite get_step.
          transitivity (sum_list (map (fun u => sum_list (map (fun p => mask (V.equal (last p s) u) (h p)) P)) vs)).
          * apply sum_ext_in. intros u Hu. unfold contrib. rewrite IH, <- (ad_in u Hu).
            transitivity (sum_list (map (fun vw => sum_list (map (fun p =>
              mask (V.equal (fst vw) t) (R.mul (mask (V.equal (last p s) u) (wval p)) (snd vw))) P)) (ad u))).
            { apply sum_ext_in. intros vw _. rewrite mul_sum_list_r, map_map, mask_sum. reflexivity. }
            rewrite sum_swap. apply sum_ext_in. intros p _. unfold h.
            rewrite mask_sum. destruct (V.equal (last p s) u) eqn:E.
            -- apply V.equal_spec in E. rewrite E. apply sum_ext_in. intros vw _. reflexivity.
            -- cbn [mask]. rewrite (sum_zeros (ad (last p s))).
               transitivity (sum_list (map (fun _ : V.t * R.t => R.zero) (ad u))); [| apply sum_zeros].
               apply sum_ext_in. intros vw _. rewrite R.mul_0_l. destruct (V.equal (fst vw) t); reflexivity.
          * rewrite <- sum_swap. apply sum_ext_in. intros p _.
            transitivity (sum_list (map (fun u => mask (V.equal u (last p s)) (h p)) vs)).
            { apply sum_ext_in. intros u _. rewrite equal_sym. reflexivity. }
            rewrite (sum_mask_at vs (fun _ => h p) (last p s) Hvs).
            destruct (in_dec eq_dec (last p s) vs) as [_ | Hn]; [reflexivity |].
            unfold h. rewrite (ad_out _ Hn). reflexivity.
        + rewrite sum_flat_map. apply sum_ext_in. intros p Hp. unfold h. rewrite map_map.
          apply sum_ext_in. intros [v w] Hvw. cbn [fst snd].
          rewrite last_app_cons. cbn [last].
          f_equal. apply enum_spec in Hp as (l & r & -> & _ & Hr).
          apply ad_spec in Hvw. unfold wval. cbn [app wl] in Hr |- *.
          rewrite wfrom_snoc, Hr, Hvw. reflexivity.
    Qed.

    (** The walks of [k] edges from [s] to [t], once each. *)
    Definition walks_to (k : nat) (s t : V.t) : list (list V.t) :=
      filter (fun p => V.equal (last p s) t) (enum k s).

    Lemma walks_to_spec k s t p : In p (walks_to k s t) <-> walk_of s t k p.
    Proof.
      unfold walks_to, walk_of. rewrite filter_In, enum_spec. split.
      - intros ((l & w & -> & Hl & Hw) & E). apply V.equal_spec in E. exists l, w. repeat split; assumption.
      - intros (l & w & -> & Hl & Ht & Hw). split; [exists l, w; repeat split; assumption |].
        apply V.equal_spec. exact Ht.
    Qed.

    Lemma walks_to_sum k s t : get (walks vs adj k s) t = sum_list (map wval (walks_to k s t)).
    Proof. rewrite walks_enum. apply (sum_mask_filter (fun p => V.equal (last p s) t) wval). Qed.

    (** The sum of the weights of a list of walks, the same in any order. *)
    Lemma sum_same_walks (l1 l2 : list (list V.t)) :
      NoDup l1 -> NoDup l2 -> (forall p, In p l1 <-> In p l2) ->
      sum_list (map wval l1) = sum_list (map wval l2).
    Proof. intros H1 H2 H. apply sum_list_perm, Permutation_map, NoDup_Permutation; assumption. Qed.

    (** After [k] steps, the vector has at [t] the sum of the weights of the
        walks from [s] to [t] of [k] edges, listed once each, in any
        order. *)
    Theorem walks_spec k s t ws : NoDup ws -> (forall p, In p ws <-> walk_of s t k p) ->
      get (walks vs adj k s) t = sum_list (map wval ws).
    Proof.
      intros Hd Hws. rewrite walks_to_sum. apply sum_same_walks.
      - apply NoDup_filter, enum_nodup.
      - exact Hd.
      - intro p. rewrite walks_to_spec, Hws. reflexivity.
    Qed.

    (** *** At most [k] edges *)

    Lemma step_out x t : ~ In t vs -> get (step vs adj x) t = R.zero.
    Proof.
      intro Ht. rewrite get_step.
      transitivity (sum_list (map (fun _ : V.t => R.zero) vs)); [| apply sum_zeros].
      apply sum_ext_in. intros u Hu. unfold contrib.
      transitivity (sum_list (map (fun _ : V.t * R.t => R.zero) (adj u))); [| apply sum_zeros].
      apply sum_ext_in. intros [v w] Hvw. apply (Hadj u _ _ Hu), Hwv in Hvw as [_ Hv]. cbn [fst].
      rewrite equal_false; [reflexivity |]. intros ->. exact (Ht Hv).
    Qed.

    Lemma sum_shift n (f : nat -> R.t) : sum (S n) f = R.add (f 0) (sum n (fun i => f (S i))).
    Proof.
      induction n as [| n IH].
      - rewrite sum_S, sum_0, sum_0, R.add_0_l, R.add_0_r. reflexivity.
      - rewrite sum_S, IH, sum_S. symmetry. apply R.add_assoc.
    Qed.

    Lemma upto_from_walks k j s acc t :
      get (upto_from vs adj k (walks vs adj j s) acc) t
      = R.add (get acc t) (sum k (fun i => get (walks vs adj (S (j + i)) s) t)).
    Proof.
      revert j acc. induction k as [| k IH]; intros j acc; cbn [upto_from].
      - rewrite sum_0. symmetry. apply R.add_0_r.
      - change (step vs adj (walks vs adj j s)) with (walks vs adj (S j) s).
        rewrite IH, get_vadd by (exact Hvs || (intro Hn; apply step_out, Hn)).
        rewrite sum_shift, Nat.add_0_r, R.add_assoc. f_equal.
        apply sum_ext. intros i _. rewrite Nat.add_succ_r. reflexivity.
    Qed.

    (** The walks of at most [k] edges are those of [0], [1], ... [k]. *)
    Theorem upto_sum k s t : get (upto vs adj k s) t = sum (S k) (fun j => get (walks vs adj j s) t).
    Proof.
      unfold upto. change (single s) with (walks vs adj 0 s) at 1.
      rewrite upto_from_walks, sum_shift. reflexivity.
    Qed.

    (** The walks of at most [k] edges from [s] to [t], once each. *)
    Definition upto_walks (k : nat) (s t : V.t) : list (list V.t) :=
      flat_map (fun j => walks_to j s t) (seq 0 (S k)).

    Lemma upto_walks_spec k s t p : In p (upto_walks k s t) <-> exists j, j <= k /\ walk_of s t j p.
    Proof.
      unfold upto_walks. rewrite in_flat_map. split.
      - intros (j & Hj & Hp). apply in_seq in Hj. apply walks_to_spec in Hp. exists j. split; [lia | exact Hp].
      - intros (j & Hj & Hp). exists j. split; [apply in_seq; lia | apply walks_to_spec, Hp].
    Qed.

    Lemma upto_walks_nodup k s t : NoDup (upto_walks k s t).
    Proof.
      apply nodup_flat_map; [apply seq_NoDup | intros j _; apply NoDup_filter, enum_nodup |].
      intros a b p _ _ Ha Hb. apply walks_to_spec in Ha as (l & w & -> & Ha & _).
      apply walks_to_spec in Hb as (l' & w' & E & Hb & _). injection E as <-. lia.
    Qed.

    Lemma sum_seq n (f : nat -> R.t) : sum n f = sum_list (map f (seq 0 n)).
    Proof.
      induction n as [| n IH]; [reflexivity |].
      rewrite sum_S, IH, seq_S, map_app, sum_list_app. cbn [map]. rewrite sl_cons, sl_nil, R.add_0_r.
      reflexivity.
    Qed.

    Lemma upto_walks_sum k s t : get (upto vs adj k s) t = sum_list (map wval (upto_walks k s t)).
    Proof.
      rewrite upto_sum, sum_seq. unfold upto_walks. rewrite sum_flat_map.
      apply sum_ext_in. intros j _. apply walks_to_sum.
    Qed.

    (** [upto vs adj k s] has at [t] the sum of the weights of the walks from
        [s] to [t] of at most [k] edges, listed once each, in any order. *)
    Theorem upto_spec k s t ws : NoDup ws -> (forall p, In p ws <-> exists j, j <= k /\ walk_of s t j p) ->
      get (upto vs adj k s) t = sum_list (map wval ws).
    Proof.
      intros Hd Hws. rewrite upto_walks_sum. apply sum_same_walks; [apply upto_walks_nodup | exact Hd |].
      intro p. rewrite upto_walks_spec, Hws. reflexivity.
    Qed.

    (** *** The closure *)

    (** [closure vs adj s] has at [t] the sum of the weights of the walks
        from [s] to [t] with at most one edge fewer than there are vertices
        (and the walk [[s]], with none, if there are no vertices). *)
    Theorem closure_spec s t ws : NoDup ws ->
      (forall p, In p ws <-> exists j, j <= pred (length vs) /\ walk_of s t j p) ->
      get (closure vs adj s) t = sum_list (map wval ws).
    Proof. apply upto_spec. Qed.

    Section Absorb.
      (** Going round a cycle adds nothing: [one] absorbs. *)
      Hypothesis Habs : forall x, R.add R.one x = R.one.

      Lemma add_idem x : R.add x x = x.
      Proof. rewrite <- (R.mul_1_r x), <- R.mul_add_distr_l, Habs. reflexivity. Qed.

      Lemma absorb_in {A : Type} (f : A -> R.t) l a : In a l -> R.add (sum_list (map f l)) (f a) = sum_list (map f l).
      Proof.
        induction l as [| b l IH]; [intros [] |]. intros [<- | Ha]; cbn [map]; rewrite sl_cons.
        - rewrite <- R.add_assoc, (R.add_comm (sum_list (map f l)) (f b)), R.add_assoc, add_idem. reflexivity.
        - rewrite <- R.add_assoc, (IH Ha). reflexivity.
      Qed.

      (** A shorter walk absorbs one with a cycle in it. *)
      Lemma absorb_cycle a y b e u :
        wl (a ++ y :: b ++ y :: e) = Some u ->
        exists u', wl (a ++ y :: e) = Some u' /\ R.add u' u = u'.
      Proof.
        intro Hu. rewrite (wl_join a y (b ++ y :: e)) in Hu.
        change (y :: b ++ y :: e) with ((y :: b) ++ y :: e) in Hu. rewrite (wl_join (y :: b) y e) in Hu.
        destruct (wl (a ++ [y])) as [A |] eqn:HA, (wl ((y :: b) ++ [y])) as [B |],
          (wl (y :: e)) as [E |] eqn:HE; try discriminate.
        injection Hu as <-. exists (R.mul A E). rewrite (wl_join a y e), HA, HE. split; [reflexivity |].
        rewrite <- R.mul_add_distr_l. f_equal.
        rewrite <- (R.mul_1_l E) at 1. rewrite <- R.mul_add_distr_r, Habs. apply R.mul_1_l.
      Qed.

      (** Every walk from [s] to [t], of any number of edges, adds nothing to
          the [closure] at [t]: with [min] and [+], the closure is at most
          the weight of every walk; with [or] and [and], it is [true] if
          there is one. *)
      Theorem closure_absorbs s t j p : walk_of s t j p ->
        R.add (get (closure vs adj s) t) (wval p) = get (closure vs adj s) t.
      Proof.
        unfold closure. rewrite upto_walks_sum.
        set (C := sum_list (map wval (upto_walks (pred (length vs)) s t))).
        enough (Hall : forall n q i, length q <= n -> walk_of s t i q -> R.add C (wval q) = C)
          by (intro Hp; exact (Hall (length p) p j (le_n _) Hp)).
        induction n as [| n IH]; intros q i Hlen Hq.
        { destruct Hq as (l & w & -> & _). cbn in Hlen. lia. }
        destruct (le_lt_dec i (pred (length vs))) as [Hi | Hi].
        { apply absorb_in, upto_walks_spec. exists i. split; assumption. }
        destruct Hq as (l & w & Eq & Hl & Ht & Hw).
        assert (Hl0 : l <> []) by (intros ->; cbn in Hl; lia).
        assert (Hin : incl q vs) by (subst q; exact (wfrom_within s l w Hw Hl0)).
        assert (Hnd' : ~ NoDup q).
        { intro Hd. apply NoDup_incl_length in Hin; [| exact Hd]. subst q. cbn in Hin. lia. }
        destruct (not_nodup_split eq_dec q Hnd') as (a & y & b & e & Ea).
        assert (Hlast : last (a ++ y :: e) s = t).
        { rewrite <- Ht, Ea, !last_app_cons.
          change (y :: b ++ y :: e) with ((y :: b) ++ y :: e). rewrite last_app_cons. reflexivity. }
        assert (Hshort : length (a ++ y :: e) <= n).
        { rewrite Ea in Hlen. rewrite length_app. rewrite length_app in Hlen. cbn [length] in Hlen |- *.
          rewrite length_app in Hlen. cbn [length] in Hlen. lia. }
        assert (Hwq : wval q = w) by (unfold wval; rewrite Hw; reflexivity). rewrite Hwq.
        assert (Hw' := Hw). rewrite Ea in Hw'.
        destruct (absorb_cycle a y b e w Hw') as (u' & Hu' & Habs').
        assert (Hq' : exists i', walk_of s t i' (a ++ y :: e)).
        { destruct a as [| x a]; cbn [app] in Ea, Hlast, Hu' |- *; rewrite Eq in Ea; injection Ea as Ex _.
          - subst y. exists (length e), e, u'. repeat split; assumption.
          - subst x. exists (length (a ++ y :: e)), (a ++ y :: e), u'. repeat split; assumption. }
        destruct Hq' as (i' & Hq').
        pose proof (IH _ _ Hshort Hq') as HC. unfold wval in HC. rewrite Hu' in HC.
        rewrite <- HC at 1. rewrite <- R.add_assoc, Habs'. exact HC.
      Qed.
    End Absorb.
  End Walks.
End PathAlgebraLaws.
