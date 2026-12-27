(** * Forests that change, and the heaviest edge on a path

    What the online minimum spanning forest (OnlineSpanning.v) needs of its
    forest, to take a new edge [u - v] without running Kruskal's algorithm
    again: the heaviest edge on the path from [u] to [v] in the forest, if
    there is one. If the new edge is lighter, it takes that edge's place;
    if there is no path, it joins two trees; else the forest stays.

    - [wpath x p y]: the edges [p], in order, lead from [x] to [y], each one
      way or the other. With no edge twice, each edge [e] of [p] is one
      that the forest cannot lose without parting [x] and [y]
      ([path_bridge]): in a forest, there is no other way round it.
    - [DynForestOf] is the interface: [link] an edge, [cut] one, and
      [path_max u v], the heaviest edge on the path from [u] to [v].
      [LawfulDynForestOf] adds what each is proved to do, through [rep f T]:
      [f] holds the edges [T], a forest ([Forest.forest]). [path_max u v]
      gives [None] when [u] and [v] are apart (and not equal), and else the
      heaviest edge of a path from [u] to [v] in [T] with no edge twice.
    - [AdjForest] is one: for each vertex, the edges at it, in a map
      ([MapSig]); and the number of edges. [path_max u v] looks for [v] from
      [u], depth first, never going back to a vertex it has been through
      on the way ([search]), so it only goes through the tree of [u]:
      [O(k log n)] for a tree of [k] vertices, out of [n]. [link] and [cut]
      take [O(d + log n)], for [d] edges at the ends.
    - [AdjForestLaws] proves it. The search finds a path, if it finds one
      ([search_sound]), and finds one, if [u] and [v] are joined
      ([search_complete]): in a forest, the edge at [x] that leads towards
      [y] cannot lead back to [x] ([exchange], Forest.v), so the edges of the
      forest away from the vertices passed through are enough, and there
      are fewer of them at each step. That bounds the depth by the number
      of edges.

    A link-cut tree (LinkCut.v) does [path_max], [link] and [cut] in
    [O(log n)] amortized: [LinkCutLaws] (LinkCutLaws.v) is another
    [LawfulDynForestOf], which OnlineSpanning.v takes unchanged. *)

From Stdlib Require Import List Bool Arith Permutation Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.span Require Import Forest.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** Paths *)

Section Paths.
  Context {V W : Type}.
  #[local] Notation edge := (V * V * W)%type.

  (** [wpath x p y]: the edges [p], in order, lead from [x] to [y]. *)
  Fixpoint wpath (x : V) (p : list edge) (y : V) : Prop :=
    match p with
    | [] => x = y
    | e :: p' => (src e = x /\ wpath (dst e) p' y) \/ (dst e = x /\ wpath (src e) p' y)
    end.

  Lemma in_without {A : Type} (l1 l2 : list A) d x : In x (l1 ++ d :: l2) -> x <> d -> In x (l1 ++ l2).
  Proof.
    intros H Hx. apply in_app_or in H. apply in_or_app.
    destruct H as [H | [<- | H]]; [left; exact H | contradiction | right; exact H].
  Qed.

  Lemma wpath_conn x p y : wpath x p y -> conn p x y.
  Proof.
    revert x. induction p as [| e p IH]; intros x H; cbn [wpath] in H; [subst; apply conn_refl |].
    assert (Hi : incl p (e :: p)) by (intros z Hz; right; exact Hz).
    assert (He : conn (e :: p) (src e) (dst e)) by (apply conn_edge; left; reflexivity).
    destruct H as [[<- H] | [<- H]].
    - apply (conn_trans _ _ (dst e)); [exact He | exact (conn_incl _ _ Hi _ _ (IH _ H))].
    - apply (conn_trans _ _ (src e)); [apply conn_sym, He | exact (conn_incl _ _ Hi _ _ (IH _ H))].
  Qed.

  (** The edges before [e] lead to one end of it, and those after from the
      other. *)
  Lemma wpath_split x p1 e p2 y : wpath x (p1 ++ e :: p2) y ->
    exists a b, ((src e = a /\ dst e = b) \/ (src e = b /\ dst e = a)) /\ conn p1 x a /\ conn p2 b y.
  Proof.
    revert x. induction p1 as [| f p1 IH]; intros x H; cbn [app wpath] in H.
    - destruct H as [[Hs H] | [Hd H]].
      + exists x, (dst e). split; [left; split; [exact Hs | reflexivity] |].
        split; [apply conn_refl | exact (wpath_conn _ _ _ H)].
      + exists x, (src e). split; [right; split; [reflexivity | exact Hd] |].
        split; [apply conn_refl | exact (wpath_conn _ _ _ H)].
    - assert (Hi : incl p1 (f :: p1)) by (intros z Hz; right; exact Hz).
      assert (Hf : conn (f :: p1) (src f) (dst f)) by (apply conn_edge; left; reflexivity).
      destruct H as [[<- H] | [<- H]]; destruct (IH _ H) as (a & b & Hab & H1 & H2);
        exists a, b; (split; [exact Hab | split; [| exact H2]]).
      + apply (conn_trans _ _ (dst f)); [exact Hf | exact (conn_incl _ _ Hi _ _ H1)].
      + apply (conn_trans _ _ (src f)); [apply conn_sym, Hf | exact (conn_incl _ _ Hi _ _ H1)].
  Qed.

  (** If the other edges of a path [p] from [u] to [v], with no edge twice,
      are in [R], and [R] joins [u] and [v], then [R] joins the ends of the
      edge [e] of [p]: the path around it. *)
  Lemma path_around R p u v e : NoDup p -> wpath u p v -> In e p ->
    (forall y, In y p -> y <> e -> In y R) -> conn R u v -> conn R (src e) (dst e).
  Proof.
    intros Hn Hw He HR Huv.
    destruct (in_split e p He) as (p1 & p2 & Ep). subst p.
    apply NoDup_remove_2 in Hn.
    assert (Hi : forall z, In z (p1 ++ p2) -> In z R).
    { intros z Hz. apply HR; [| intros ->; contradiction].
      apply in_app_or in Hz. apply in_or_app. destruct Hz; [left | right; right]; assumption. }
    destruct (wpath_split _ _ _ _ _ Hw) as (a & b & Hab & H1 & H2).
    assert (H1' : conn R u a) by (apply (conn_incl p1); [intros z Hz; apply Hi, in_or_app; left; exact Hz | exact H1]).
    assert (H2' : conn R b v) by (apply (conn_incl p2); [intros z Hz; apply Hi, in_or_app; right; exact Hz | exact H2]).
    assert (Hab' : conn R a b).
    { apply (conn_trans _ _ u); [apply conn_sym, H1' |]. apply (conn_trans _ _ v); [exact Huv | apply conn_sym, H2']. }
    destruct Hab as [[E1 E2] | [E1 E2]]; rewrite E1, E2; [exact Hab' | apply conn_sym, Hab'].
  Qed.

  (** In a forest [T], each edge [e] of a path from [u] to [v] with no edge
      twice is on the way: without it, [T] parts [u] and [v]. *)
  Lemma path_bridge T p u v T1 e T2 : forest T -> T = T1 ++ e :: T2 -> incl p T -> NoDup p ->
    wpath u p v -> In e p -> ~ conn (T1 ++ T2) u v.
  Proof.
    intros [_ Hb] ET Hp Hn Hw He Hc. apply (Hb T1 e T2 ET).
    apply (path_around _ p u v e Hn Hw He); [| exact Hc].
    intros y Hy Hye. apply (in_without T1 T2 e); [rewrite <- ET; apply Hp, Hy | exact Hye].
  Qed.
End Paths.

(** ** The interface *)

(** A forest that changes, over the weights [W] and the vertices [V]. *)
Module Type DynForestOf (W : WeightSig) (V : EqSig).
  (** The forests. *)
  Parameter t : Type.
  (** The forest with no edges. *)
  Parameter empty : t.
  (** [link e f]: [f] with the edge [e], whose ends it does not join. *)
  Parameter link : V.t * V.t * W.t -> t -> t.
  (** [cut e f]: [f] without its edge [e]. *)
  Parameter cut : V.t * V.t * W.t -> t -> t.
  (** [path_max u v f]: the heaviest edge on the path from [u] to [v] in
      [f]; [None] if there is none. And [f] again, which a forest that
      moves its nodes around as it looks may have changed. *)
  Parameter path_max : V.t -> V.t -> t -> option (V.t * V.t * W.t) * t.
  (** The edges of [f]. *)
  Parameter edges : t -> list (V.t * V.t * W.t).
  (** [touches v f]: whether an edge of [f] has the end [v]. *)
  Parameter touches : V.t -> t -> bool.
  (** [joins u v f]: whether an edge of [f] is between [u] and [v]. *)
  Parameter joins : V.t -> V.t -> t -> bool.
End DynForestOf.

(** What each operation is proved to do. [rep f T]: [f] holds the edges
    [T]. *)
Module Type DynForestLaws (W : WeightSig) (V : EqSig) (Import F : DynForestOf W V).
  Parameter rep : t -> list (V.t * V.t * W.t) -> Prop.

  Axiom rep_empty : rep empty [].
  Axiom rep_link : forall f T e, rep f T -> forest T -> ~ conn T (src e) (dst e) -> rep (link e f) (e :: T).
  Axiom rep_cut : forall f T1 e T2, rep f (T1 ++ e :: T2) -> forest (T1 ++ e :: T2) -> rep (cut e f) (T1 ++ T2).
  (** The forest that [path_max] gives back holds the same edges. *)
  Axiom rep_path_max : forall f T u v, rep f T -> forest T -> rep (snd (path_max u v f)) T.
  (** [None]: [u] and [v] are apart. *)
  Axiom path_max_none : forall f T u v, rep f T -> forest T -> u <> v -> fst (path_max u v f) = None -> ~ conn T u v.
  (** [Some e]: [e] is the heaviest edge of a path from [u] to [v] in [T],
      with no edge twice. *)
  Axiom path_max_some : forall f T u v e, rep f T -> forest T -> fst (path_max u v f) = Some e ->
    exists p, incl p T /\ NoDup p /\ wpath u p v /\ In e p /\ forall x, In x p -> W.leb (wt x) (wt e) = true.
  Axiom edges_perm : forall f T, rep f T -> forest T -> Permutation (edges f) T.
  Axiom touches_spec : forall f T v, rep f T -> forest T ->
    touches v f = true <-> exists e, In e T /\ (src e = v \/ dst e = v).
  Axiom joins_spec : forall f T u v, rep f T -> forest T ->
    joins u v f = true <-> exists e, In e T /\ ((src e = u /\ dst e = v) \/ (src e = v /\ dst e = u)).
End DynForestLaws.

Module Type LawfulDynForestOf (W : WeightSig) (V : EqSig) := DynForestOf W V <+ DynForestLaws W V.

(** ** The edges at each vertex *)

Module AdjForest (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t).
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  Definition edge : Type := (V.t * V.t * W.t)%type.

  (** For each vertex [x], the edges at it, each with its other end; the
      number of edges; and the edges. *)
  Record forest_adj : Type := Adj { adj : M.t (list (V.t * edge)); size : nat; elist : list edge }.
  Definition t : Type := forest_adj.

  Definition empty : t := Adj M.empty 0 [].

  (* the edges at [x] *)
  Definition adj_of (m : M.t (list (V.t * edge))) (x : V.t) : list (V.t * edge) :=
    match M.find_opt x m with Some l => l | None => [] end.

  (** [link e f]: [e] at both of its ends. *)
  Definition link (e : edge) (f : t) : t :=
    let a := fst (fst e) in
    let b := snd (fst e) in
    let m1 := M.add a ((b, e) :: adj_of (adj f) a) (adj f) in
    Adj (M.add b ((a, e) :: adj_of m1 b) m1) (S (size f)) (e :: elist f).

  (* whether two edges are the same: their ends, in order, and weights *)
  Definition same (e e' : edge) : bool :=
    V.equal (fst (fst e)) (fst (fst e')) && V.equal (snd (fst e)) (snd (fst e'))
    && W.leb (snd e) (snd e') && W.leb (snd e') (snd e).

  Definition drop (e : edge) (l : list (V.t * edge)) : list (V.t * edge) :=
    filter (fun ze => negb (same (snd ze) e)) l.

  (** [cut e f]: [e] taken out at both of its ends. *)
  Definition cut (e : edge) (f : t) : t :=
    let a := fst (fst e) in
    let b := snd (fst e) in
    let m1 := M.add a (drop e (adj_of (adj f) a)) (adj f) in
    Adj (M.add b (drop e (adj_of m1 b)) m1) (pred (size f)) (filter (fun x => negb (same x e)) (elist f)).

  (* whether the search has been through [x] *)
  Definition seen_in (s : M.t unit) (x : V.t) : bool :=
    match M.find_opt x s with Some _ => true | None => false end.

  (* the first [h a] that is something, for [a] in [l] *)
  Fixpoint first {A B : Type} (h : A -> option B) (l : list A) : option B :=
    match l with
    | [] => None
    | a :: l' => match h a with Some b => Some b | None => first h l' end
    end.

  (** [search f fuel s x y]: a path from [x] to [y], through none of the
      vertices [s]: depth first, from each edge at [x] to a vertex not in
      [s], with [x] added to [s]. *)
  Fixpoint search (f : t) (fuel : nat) (s : M.t unit) (x y : V.t) {struct fuel} : option (list edge) :=
    if V.equal x y then Some [] else
    match fuel with
    | O => None
    | S k =>
        let s' := M.add x tt s in
        first (fun ze : V.t * edge =>
                 if seen_in s' (fst ze) then None
                 else match search f k s' (fst ze) y with
                      | Some p => Some (snd ze :: p)
                      | None => None
                      end)
              (adj_of (adj f) x)
    end.

  (** The heaviest edge of a list. *)
  Fixpoint heaviest (p : list edge) : option edge :=
    match p with
    | [] => None
    | e :: p' =>
        match heaviest p' with
        | None => Some e
        | Some m => if W.leb (snd e) (snd m) then Some m else Some e
        end
    end.

  (** [path_max u v f]: the heaviest edge on the path that [search] finds,
      with one more step than there are edges. *)
  Definition path_max (u v : V.t) (f : t) : option edge * t :=
    (match search f (S (size f)) M.empty u v with
     | Some p => heaviest p
     | None => None
     end, f).

  Definition edges (f : t) : list edge := elist f.

  Definition touches (v : V.t) (f : t) : bool :=
    match adj_of (adj f) v with [] => false | _ :: _ => true end.

  Definition joins (u v : V.t) (f : t) : bool :=
    existsb (fun ze : V.t * edge => V.equal (fst ze) v) (adj_of (adj f) u).
End AdjForest.

(** ** What is proved *)

Module AdjForestLaws (W : LawfulWeightSig) (V : EqSig) (M : MapSig with Definition key := V.t)
    <: LawfulDynForestOf W V.
  Include AdjForest W V M.

  #[local] Instance vdec : DecEq V.t := dec_of_eqb V.equal V.equal_spec.

  Definition nbrs (f : t) (x : V.t) : list (V.t * edge) := adj_of (adj f) x.

  (* [e] is between [x] and [y], one way or the other *)
  Definition ends (x y : V.t) (e : edge) : Prop :=
    (src e = x /\ dst e = y) \/ (dst e = x /\ src e = y).

  (** [rep f T]: the edges at each vertex are those of [T], and the number
      is theirs; and the edges are [T]. *)
  Definition rep (f : t) (T : list edge) : Prop :=
    (forall x y e, In (y, e) (nbrs f x) <-> In e T /\ ends x y e) /\ size f = length T /\ elist f = T.

  (** **** The maps *)

  Lemma adj_of_add_eq m x l : adj_of (M.add x l m) x = l.
  Proof. unfold adj_of. rewrite M.find_add_eq. reflexivity. Qed.

  Lemma adj_of_add_neq m x z l : z <> x -> adj_of (M.add x l m) z = adj_of m z.
  Proof. intro H. unfold adj_of. rewrite M.find_add_neq by exact H. reflexivity. Qed.

  Lemma seen_empty x : seen_in M.empty x = false.
  Proof. unfold seen_in. rewrite M.find_empty. reflexivity. Qed.

  Lemma seen_add_eq s x : seen_in (M.add x tt s) x = true.
  Proof. unfold seen_in. rewrite M.find_add_eq. reflexivity. Qed.

  Lemma seen_add_neq s x z : z <> x -> seen_in (M.add x tt s) z = seen_in s z.
  Proof. intro H. unfold seen_in. rewrite M.find_add_neq by exact H. reflexivity. Qed.

  Lemma seen_add_mono s x z : seen_in s z = true -> seen_in (M.add x tt s) z = true.
  Proof.
    intro H. destruct (dec_eq z x) as [-> | N]; [apply seen_add_eq |]. rewrite seen_add_neq by exact N. exact H.
  Qed.

  Lemma neq_of_equal_false x y : V.equal x y = false -> x <> y.
  Proof. intros H E. apply V.equal_spec in E. congruence. Qed.

  (** **** Linking and cutting *)

  Lemma leb_refl x : W.leb x x = true.
  Proof. destruct (W.leb_total x x); assumption. Qed.

  Lemma same_spec e e' : same e e' = true <-> e = e'.
  Proof.
    destruct e as [[a b] w], e' as [[a' b'] w']. unfold same. cbn [fst snd].
    rewrite !andb_true_iff, !V.equal_spec. split.
    - intros (((-> & ->) & H1) & H2). rewrite (W.leb_antisym _ _ H1 H2). reflexivity.
    - intro E. injection E as -> -> ->. split; [split; [split |] |]; auto using leb_refl.
  Qed.

  Lemma in_drop e l y e' : In (y, e') (drop e l) <-> In (y, e') l /\ e' <> e.
  Proof.
    unfold drop. rewrite filter_In. cbn [snd]. rewrite negb_true_iff.
    split; intros [H1 H2]; split; try exact H1.
    - intro E. apply same_spec in E. congruence.
    - destruct (same e' e) eqn:E; [| reflexivity]. apply same_spec in E. contradiction.
  Qed.

  Lemma in_nbrs_link f e x y e' : src e <> dst e ->
    In (y, e') (nbrs (link e f) x) <->
    (x = dst e /\ y = src e /\ e' = e) \/ (x = src e /\ y = dst e /\ e' = e) \/ In (y, e') (nbrs f x).
  Proof.
    destruct e as [[a b] w]. unfold src, dst. cbn [fst snd]. intro Hab.
    unfold nbrs, link. cbn [adj fst snd].
    destruct (dec_eq x b) as [-> | Hxb].
    - rewrite adj_of_add_eq, adj_of_add_neq by (intro E; apply Hab; symmetry; exact E). cbn [In].
      split.
      + intros [E | H]; [injection E as <- <-; left; auto | right; right; exact H].
      + intros [(_ & -> & ->) | [(E & _) | H]]; [left; reflexivity | congruence | right; exact H].
    - rewrite adj_of_add_neq by exact Hxb.
      destruct (dec_eq x a) as [-> | Hxa].
      + rewrite adj_of_add_eq. cbn [In]. split.
        * intros [E | H]; [injection E as <- <-; right; left; auto | right; right; exact H].
        * intros [(E & _) | [(_ & -> & ->) | H]]; [congruence | left; reflexivity | right; exact H].
      + rewrite adj_of_add_neq by exact Hxa. split; [intro H; right; right; exact H |].
        intros [(E & _) | [(E & _) | H]]; [congruence | congruence | exact H].
  Qed.

  Lemma in_nbrs_cut f e x y e' : src e <> dst e ->
    In (y, e') (nbrs (cut e f) x) <->
    In (y, e') (nbrs f x) /\ ((x = src e \/ x = dst e) -> e' <> e).
  Proof.
    destruct e as [[a b] w]. unfold src, dst. cbn [fst snd]. intro Hab.
    unfold nbrs, cut. cbn [adj fst snd].
    destruct (dec_eq x b) as [-> | Hxb].
    - rewrite adj_of_add_eq, adj_of_add_neq by (intro E; apply Hab; symmetry; exact E).
      rewrite in_drop. split; [intros [H1 H2]; split; [exact H1 | intros _; exact H2] |].
      intros [H1 H2]. split; [exact H1 | apply H2; right; reflexivity].
    - rewrite adj_of_add_neq by exact Hxb.
      destruct (dec_eq x a) as [-> | Hxa].
      + rewrite adj_of_add_eq, in_drop. split; [intros [H1 H2]; split; [exact H1 | intros _; exact H2] |].
        intros [H1 H2]. split; [exact H1 | apply H2; left; reflexivity].
      + rewrite adj_of_add_neq by exact Hxa. split; [intro H; split; [exact H |] | intros [H _]; exact H].
        intros [E | E]; contradiction.
  Qed.

  Lemma forest_no_loop (T : list edge) e : forest T -> In e T -> src e <> dst e.
  Proof.
    intros [_ Hb] He E. destruct (in_split e T He) as (T1 & T2 & ET).
    apply (Hb T1 e T2 ET). rewrite E. apply conn_refl.
  Qed.

  Lemma filter_keep {A : Type} (p : A -> bool) l : (forall x, In x l -> p x = true) -> filter p l = l.
  Proof.
    induction l as [| a l IH]; intro H; [reflexivity |]. cbn. rewrite (H a (or_introl eq_refl)).
    f_equal. apply IH. intros x Hx. apply H. right. exact Hx.
  Qed.

  (* without [e], once *)
  Lemma filter_drop T1 e T2 : ~ In e (T1 ++ T2) ->
    filter (fun x => negb (same x e)) (T1 ++ e :: T2) = T1 ++ T2.
  Proof.
    intro Hn. rewrite filter_app. cbn [filter].
    assert (Hs : same e e = true) by (apply same_spec; reflexivity). rewrite Hs. cbn [negb].
    rewrite !filter_keep; [reflexivity | |];
      intros x Hx; apply negb_true_iff; destruct (same x e) eqn:E; try reflexivity;
      apply same_spec in E; subst x; exfalso; apply Hn, in_or_app; auto.
  Qed.

  Theorem rep_empty : rep empty [].
  Proof.
    split; [| split; reflexivity]. intros x y e. unfold nbrs, empty, adj_of. cbn [adj].
    rewrite M.find_empty. cbn. tauto.
  Qed.

  Theorem rep_link f T e : rep f T -> forest T -> ~ conn T (src e) (dst e) -> rep (link e f) (e :: T).
  Proof.
    intros (Hr & Hs & Hl) _ Hc.
    assert (Hab : src e <> dst e) by (intro E; apply Hc; rewrite E; apply conn_refl).
    split; [| cbn; rewrite Hs, Hl; split; reflexivity].
    intros x y e'. rewrite (in_nbrs_link f e x y e' Hab), Hr. cbn [In]. unfold ends. split.
    - intros [(-> & -> & ->) | [(-> & -> & ->) | (H & Hend)]]; [split; [left; reflexivity | right; auto] | | ].
      + split; [left; reflexivity | left; auto].
      + split; [right; exact H | exact Hend].
    - intros [[<- | H] Hend].
      + destruct Hend as [[E1 E2] | [E1 E2]]; [right; left; auto | left; auto].
      + right; right. split; [exact H | exact Hend].
  Qed.

  Theorem rep_cut f T1 e T2 : rep f (T1 ++ e :: T2) -> forest (T1 ++ e :: T2) -> rep (cut e f) (T1 ++ T2).
  Proof.
    intros (Hr & Hs & Hl) HT.
    assert (Hab : src e <> dst e) by (apply (forest_no_loop _ _ HT), in_elt).
    assert (Hn : ~ In e (T1 ++ T2)) by exact (NoDup_remove_2 _ _ _ (proj1 HT)).
    split; [| split; [cbn [size cut]; rewrite Hs, !length_app; cbn [length]; lia |
                      cbn [elist cut]; rewrite Hl; exact (filter_drop _ _ _ Hn)]].
    - intros x y e'. rewrite (in_nbrs_cut f e x y e' Hab), Hr. split.
      + intros [[He' Hend] Hne].
        assert (Hee : e' <> e).
        { destruct (dec_eq x (src e)) as [E | E]; [apply Hne; left; exact E |].
          destruct (dec_eq x (dst e)) as [E' | E']; [apply Hne; right; exact E' |].
          intros ->. destruct Hend as [[E1 _] | [E1 _]]; congruence. }
        split; [exact (in_without _ _ _ _ He' Hee) | exact Hend].
      + intros [He' Hend]. split; [split; [| exact Hend] |].
        * apply in_or_app. apply in_app_or in He'. destruct He'; [left | right; right]; assumption.
        * intros _ ->. contradiction.
  Qed.

  (** **** The search *)

  (* the edges of [T] with no end in [s] *)
  Definition away (T : list edge) (s : M.t unit) : list edge :=
    filter (fun e => negb (seen_in s (src e)) && negb (seen_in s (dst e))) T.

  Lemma in_away T s e : In e (away T s) <-> In e T /\ seen_in s (src e) = false /\ seen_in s (dst e) = false.
  Proof. unfold away. rewrite filter_In, andb_true_iff, !negb_true_iff. reflexivity. Qed.

  Lemma away_incl T s : incl (away T s) T.
  Proof. intros e He. apply in_away in He. apply He. Qed.

  Lemma away_empty T : away T M.empty = T.
  Proof.
    induction T as [| e T IH]; [reflexivity |]. cbn [away filter].
    rewrite !seen_empty. cbn. f_equal. exact IH.
  Qed.

  Lemma filter_le {A : Type} (p q : A -> bool) l : (forall a, q a = true -> p a = true) ->
    length (filter q l) <= length (filter p l).
  Proof.
    intro H. induction l as [| a l IH]; cbn; [lia |].
    destruct (q a) eqn:Eq; [rewrite (H a Eq); cbn; lia |]. destruct (p a); cbn; lia.
  Qed.

  Lemma filter_lt {A : Type} (p q : A -> bool) l d : (forall a, q a = true -> p a = true) ->
    In d l -> p d = true -> q d = false -> length (filter q l) < length (filter p l).
  Proof.
    intros H Hd Hp Hq. induction l as [| a l IH]; [destruct Hd |]. cbn.
    destruct Hd as [<- | Hd].
    - rewrite Hp, Hq. cbn. pose proof (filter_le p q l H). lia.
    - specialize (IH Hd). destruct (q a) eqn:Eq; [rewrite (H a Eq); cbn; lia |]. destruct (p a); cbn; lia.
  Qed.

  Lemma first_some {A B : Type} (h : A -> option B) l b : first h l = Some b -> exists a, In a l /\ h a = Some b.
  Proof.
    induction l as [| a l IH]; cbn; [discriminate |].
    destruct (h a) as [b' |] eqn:E.
    - intro Eb. injection Eb as <-. exists a. auto.
    - intro H. destruct (IH H) as (a' & Ha & Eh). exists a'. auto.
  Qed.

  Lemma first_found {A B : Type} (h : A -> option B) l a b : In a l -> h a = Some b -> exists b', first h l = Some b'.
  Proof.
    induction l as [| a' l IH]; cbn; [intros [] |]. intros Ha Eh.
    destruct (h a') as [b' |] eqn:E; [exists b'; reflexivity |].
    destruct Ha as [-> | Ha]; [congruence | exact (IH Ha Eh)].
  Qed.

  (* a vertex that no edge of [R] has at an end is joined to itself only *)
  Lemma conn_isolated (R : list edge) x y : (forall e, In e R -> src e <> x /\ dst e <> x) -> conn R x y -> x = y.
  Proof.
    intros Hx Hc. set (c := fun z => V.equal z x).
    assert (Hcut : forall e, In e R -> c (src e) = c (dst e)).
    { intros e He. destruct (Hx e He) as [H1 H2]. unfold c.
      destruct (V.equal (src e) x) eqn:E1; [apply V.equal_spec in E1; contradiction |].
      destruct (V.equal (dst e) x) eqn:E2; [apply V.equal_spec in E2; contradiction |]. reflexivity. }
    pose proof (conn_cut c R Hcut _ _ Hc) as E. unfold c in E.
    assert (Hxx : V.equal x x = true) by (apply V.equal_spec; reflexivity).
    rewrite Hxx in E. symmetry in E. apply V.equal_spec in E. symmetry. exact E.
  Qed.

  (* the edges at [x] *)
  Definition at_x (x : V.t) (e : edge) : bool := V.equal (src e) x || V.equal (dst e) x.

  Lemma at_x_true x e : at_x x e = true <-> src e = x \/ dst e = x.
  Proof. unfold at_x. rewrite orb_true_iff, !V.equal_spec. reflexivity. Qed.

  Lemma at_x_false x e : at_x x e = false -> src e <> x /\ dst e <> x.
  Proof.
    unfold at_x. intro H. apply orb_false_iff in H. destruct H as [H1 H2].
    split; apply neq_of_equal_false; assumption.
  Qed.

  Section Search.
    Variables (f : t) (T : list edge).
    Hypothesis Hr : rep f T.

    (** What the search finds is a path from [x] to [y], with no edge
        twice, of edges of [T] away from the vertices [s]. *)
    Lemma search_sound fuel s x y p : search f fuel s x y = Some p -> seen_in s x = false ->
      wpath x p y /\ incl p (away T s) /\ NoDup p.
    Proof.
      revert s x p. induction fuel as [| k IH]; intros s x p E Hx; cbn [search] in E;
        (destruct (V.equal x y) eqn:Exy;
         [injection E as <-; apply V.equal_spec in Exy; subst y;
          split; [reflexivity | split; [intros z [] | constructor]] |]); [discriminate |].
      apply first_some in E. destruct E as ([z d] & Hin & Ez). cbn [fst snd] in Ez.
      destruct (seen_in (M.add x tt s) z) eqn:Hz; [discriminate |].
      destruct (search f k (M.add x tt s) z y) as [p1 |] eqn:Ep; [| discriminate].
      injection Ez as <-.
      destruct (IH _ _ _ Ep Hz) as (Hw & Hi & Hn).
      apply (proj1 Hr) in Hin. destruct Hin as [HdT Hends].
      assert (Hzx : z <> x) by (intros ->; rewrite seen_add_eq in Hz; discriminate).
      assert (Hzs : seen_in s z = false) by (rewrite <- (seen_add_neq s x z Hzx); exact Hz).
      split; [| split].
      - cbn [wpath]. destruct Hends as [[E1 E2] | [E1 E2]];
          [left; split; [exact E1 | rewrite E2; exact Hw] | right; split; [exact E1 | rewrite E2; exact Hw]].
      - intros e [<- | He].
        + apply in_away. split; [exact HdT |].
          destruct Hends as [[E1 E2] | [E1 E2]]; rewrite E1, E2; auto.
        + apply in_away. apply Hi, in_away in He. destruct He as (He & H1 & H2).
          split; [exact He |].
          split; [destruct (seen_in s (src e)) eqn:E1 | destruct (seen_in s (dst e)) eqn:E1]; try reflexivity;
            apply (seen_add_mono s x) in E1; congruence.
      - constructor; [| exact Hn]. intro Hd. apply Hi, in_away in Hd. destruct Hd as (_ & H1 & H2).
        destruct Hends as [[E1 _] | [E1 _]]; [rewrite E1 in H1 | rewrite E1 in H2];
          rewrite seen_add_eq in *; discriminate.
    Qed.

    Hypothesis Hf : forest T.

    (** If [T] joins [x] and [y] away from [s], with more steps than edges
        away from [s], the search finds a path. *)
    Lemma search_complete fuel s x y : seen_in s x = false -> conn (away T s) x y ->
      length (away T s) < fuel -> exists p, search f fuel s x y = Some p.
    Proof.
      revert s x. induction fuel as [| k IH]; intros s x Hx Hc Hl; [lia |].
      cbn [search]. destruct (V.equal x y) eqn:Exy; [eexists; reflexivity |].
      apply neq_of_equal_false in Exy.
      set (s' := M.add x tt s).
      set (D := filter (at_x x) (away T s)).
      (* the edges away from [s] are those at [x], and those away from [s'] *)
      assert (Hs' : forall e, In e (away T s) -> at_x x e = false -> In e (away T s')).
      { intros e He Ht. apply at_x_false in Ht. apply in_away in He. destruct He as (He & H1 & H2).
        apply in_away. unfold s'. rewrite !seen_add_neq by tauto. auto. }
      assert (Hs's : incl (away T s') (away T s)).
      { intros e He. apply in_away in He. destruct He as (He & H1 & H2). apply in_away.
        split; [exact He |].
        split; [destruct (seen_in s (src e)) eqn:E1 | destruct (seen_in s (dst e)) eqn:E1]; try reflexivity;
          apply (seen_add_mono s x) in E1; unfold s' in *; congruence. }
      assert (HDL : incl (away T s) (D ++ away T s')).
      { intros e He. apply in_or_app. destruct (at_x x e) eqn:Et.
        - left. apply filter_In. auto.
        - right. exact (Hs' e He Et). }
      assert (Hn : ~ conn (away T s') x y).
      { intro H. apply Exy. apply (conn_isolated (away T s')); [| exact H].
        intros e He. apply in_away in He. destruct He as (_ & H1 & H2).
        split; intro E; [rewrite E in H1 | rewrite E in H2]; unfold s' in *; rewrite seen_add_eq in *; discriminate. }
      destruct (exchange D (away T s') x y (conn_incl _ _ HDL _ _ Hc) Hn) as (d & Mx & HdD & HiM & HdM & Hway).
      assert (HdTS : In d (away T s)) by (apply filter_In in HdD; apply HdD).
      assert (Hdx : src d = x \/ dst d = x) by (apply filter_In in HdD; apply at_x_true, HdD).
      assert (HdT : In d T) by exact (away_incl T s d HdTS).
      assert (HMs : incl Mx (away T s)).
      { intros e He. destruct (in_app_or _ _ _ (HiM e He)) as [H | H];
          [apply filter_In in H; apply H | exact (Hs's e H)]. }
      destruct (in_split d T HdT) as (T1 & T2 & ET).
      assert (Hbr : ~ conn (T1 ++ T2) (src d) (dst d)) by exact (proj2 Hf T1 d T2 ET).
      assert (HMT : incl Mx (T1 ++ T2)).
      { intros e He. apply (in_without T1 T2 d); [rewrite <- ET; exact (away_incl T s e (HMs e He)) |].
        intros ->. contradiction. }
      assert (Hloop : src d <> dst d) by (intro E; apply Hbr; rewrite E; apply conn_refl).
      (* the other end [z] of [d], which [Mx] joins to [y] *)
      assert (Hy : exists z, ends x z d /\ conn Mx z y).
      { destruct Hway as [[H1 H2] | [H1 H2]]; destruct Hdx as [Hd | Hd].
        - exists (dst d). split; [left; split; [exact Hd | reflexivity] | exact H2].
        - exfalso. apply Hbr. rewrite Hd. apply conn_sym, (conn_incl _ _ HMT), H1.
        - exfalso. apply Hbr. rewrite Hd. apply (conn_incl _ _ HMT), H1.
        - exists (src d). split; [right; split; [exact Hd | reflexivity] | exact H2]. }
      destruct Hy as (z & Hends & Hz).
      assert (Hzx : z <> x) by (intros ->; destruct Hends as [[E1 E2] | [E1 E2]]; apply Hloop; congruence).
      assert (Hzs : seen_in s' z = false).
      { unfold s'. rewrite seen_add_neq by exact Hzx. apply in_away in HdTS. destruct HdTS as (_ & H1 & H2).
        destruct Hends as [[_ E2] | [_ E2]]; rewrite <- E2; assumption. }
      (* [Mx] joins [z] and [y] without the edges at [x]: else [d] would not
         be a bridge *)
      assert (Hz' : conn (away T s') z y).
      { set (Dx := filter (at_x x) Mx).
        set (Lx := filter (fun e => negb (at_x x e)) Mx).
        assert (HLx : incl Lx (away T s')).
        { intros e He. unfold Lx in He. apply filter_In in He. destruct He as [He Ht].
          apply negb_true_iff in Ht. exact (Hs' e (HMs e He) Ht). }
        destruct (conn_dec Lx z y) as [H | H]; [exact (conn_incl _ _ HLx _ _ H) |]. exfalso.
        assert (HMxDL : incl Mx (Dx ++ Lx)).
        { intros e He. apply in_or_app. destruct (at_x x e) eqn:Et; [left | right];
            apply filter_In; rewrite ?Et; auto. }
        destruct (exchange Dx Lx z y (conn_incl _ _ HMxDL _ _ Hz) H) as (d2 & M2 & Hd2 & HiM2 & _ & Hway2).
        assert (HM2 : incl M2 Mx).
        { intros e He. destruct (in_app_or _ _ _ (HiM2 e He)) as [H' | H']; unfold Dx, Lx in H';
            apply filter_In in H'; apply H'. }
        assert (Hd2x : src d2 = x \/ dst d2 = x) by (apply filter_In in Hd2; apply at_x_true, Hd2).
        assert (Hxz : conn Mx x z).
        { destruct Hway2 as [[H1 H2] | [H1 H2]]; destruct Hd2x as [E | E]; (try rewrite E in H1); (try rewrite E in H2);
            apply (conn_incl _ _ HM2) in H1, H2.
          - apply conn_sym, H1.
          - apply (conn_trans _ _ y); [exact H2 | apply conn_sym, Hz].
          - apply (conn_trans _ _ y); [exact H2 | apply conn_sym, Hz].
          - apply conn_sym, H1. }
        apply Hbr. apply (conn_incl _ _ HMT) in Hxz.
        destruct Hends as [[E1 E2] | [E1 E2]]; rewrite E1, E2; [exact Hxz | apply conn_sym, Hxz]. }
      (* fewer edges away from [s'] *)
      assert (Hlt : length (away T s') < length (away T s)).
      { unfold away. apply (filter_lt _ _ T d).
        - intros e He. apply andb_true_iff in He. destruct He as [H1 H2]. apply negb_true_iff in H1, H2.
          apply andb_true_iff. split; apply negb_true_iff;
            [destruct (seen_in s (src e)) eqn:E1 | destruct (seen_in s (dst e)) eqn:E1]; try reflexivity;
            apply (seen_add_mono s x) in E1; unfold s' in *; congruence.
        - exact HdT.
        - apply in_away in HdTS. destruct HdTS as (_ & H1 & H2). rewrite H1, H2. reflexivity.
        - destruct Hdx as [E | E]; rewrite E; unfold s'; rewrite seen_add_eq; [reflexivity |].
          apply andb_false_r. }
      destruct (IH s' z Hzs Hz' ltac:(lia)) as (p1 & Ep1).
      assert (Hin : In (z, d) (nbrs f x)) by (apply (proj1 Hr); split; [exact HdT | exact Hends]).
      apply (first_found _ _ (z, d) (d :: p1) Hin). cbn [fst snd]. fold s'. rewrite Hzs, Ep1. reflexivity.
    Qed.
  End Search.

  Lemma heaviest_none p : heaviest p = None -> p = [].
  Proof. destruct p as [| e p]; cbn; [reflexivity |]. destruct (heaviest p) as [m |]; [destruct (W.leb _ _) |]; discriminate. Qed.

  Lemma heaviest_spec p m : heaviest p = Some m -> In m p /\ forall e, In e p -> W.leb (wt e) (wt m) = true.
  Proof.
    revert m. induction p as [| e p IH]; intros m; cbn [heaviest]; [discriminate |].
    destruct (heaviest p) as [m' |] eqn:E.
    - destruct (IH m' eq_refl) as [Hm' Hle].
      destruct (W.leb (snd e) (snd m')) eqn:Hem; intro Em; injection Em as <-.
      + split; [right; exact Hm' |]. intros e0 [<- | H]; [exact Hem | exact (Hle e0 H)].
      + split; [left; reflexivity |]. intros e0 [<- | H]; [apply leb_refl |].
        apply (W.leb_trans _ (wt m')); [exact (Hle e0 H) |].
        destruct (W.leb_total (snd e) (snd m')) as [H' | H']; [unfold wt in *; congruence | exact H'].
    - apply heaviest_none in E. subst p. intro Em. injection Em as <-.
      split; [left; reflexivity |]. intros e0 [<- | []]. apply leb_refl.
  Qed.

  Theorem rep_path_max f T u v : rep f T -> forest T -> rep (snd (path_max u v f)) T.
  Proof. intros Hr _. exact Hr. Qed.

  Theorem path_max_none f T u v : rep f T -> forest T -> u <> v -> fst (path_max u v f) = None -> ~ conn T u v.
  Proof.
    intros Hr Hf Huv. unfold path_max. cbn [fst].
    destruct (search f (S (size f)) M.empty u v) as [p |] eqn:E.
    - intro Hm. apply heaviest_none in Hm. subst p.
      destruct (search_sound f T Hr _ _ _ _ _ E (seen_empty u)) as (Hw & _). cbn in Hw. contradiction.
    - intros _ Hc. rewrite <- (away_empty T) in Hc.
      destruct (search_complete f T Hr Hf (S (size f)) M.empty u v (seen_empty u) Hc) as (p & Ep);
        [rewrite away_empty, (proj1 (proj2 Hr)); lia |].
      congruence.
  Qed.

  Theorem path_max_some f T u v e : rep f T -> forest T -> fst (path_max u v f) = Some e ->
    exists p, incl p T /\ NoDup p /\ wpath u p v /\ In e p /\ forall x, In x p -> W.leb (wt x) (wt e) = true.
  Proof.
    intros Hr _. unfold path_max. cbn [fst].
    destruct (search f (S (size f)) M.empty u v) as [p |] eqn:E; [| discriminate].
    intro Hm. destruct (search_sound f T Hr _ _ _ _ _ E (seen_empty u)) as (Hw & Hi & Hn).
    rewrite away_empty in Hi. destruct (heaviest_spec p e Hm) as [He Hle].
    exists p. auto.
  Qed.

  Theorem edges_perm f T : rep f T -> forest T -> Permutation (edges f) T.
  Proof. intros (_ & _ & Hl) _. unfold edges. rewrite Hl. apply Permutation_refl. Qed.

  Theorem touches_spec f T v : rep f T -> forest T ->
    touches v f = true <-> exists e, In e T /\ (src e = v \/ dst e = v).
  Proof.
    intros [Hr _] _. unfold touches. fold (nbrs f v). split.
    - destruct (nbrs f v) as [| [y e] l] eqn:E; [discriminate |]. intros _.
      assert (H : In (y, e) (nbrs f v)) by (rewrite E; left; reflexivity).
      apply Hr in H. destruct H as [He [[E1 _] | [E1 _]]]; exists e; auto.
    - intros (e & He & Hv). destruct (nbrs f v) as [| ze l] eqn:E; [| reflexivity]. exfalso.
      assert (H : In (if dec_eq (src e) v then dst e else src e, e) (nbrs f v)).
      { apply Hr. split; [exact He |]. unfold ends. destruct (dec_eq (src e) v) as [Es | Es]; [left; auto |].
        right. destruct Hv as [Hv | Hv]; [contradiction | auto]. }
      rewrite E in H. destruct H.
  Qed.

  Theorem joins_spec f T u v : rep f T -> forest T ->
    joins u v f = true <-> exists e, In e T /\ ((src e = u /\ dst e = v) \/ (src e = v /\ dst e = u)).
  Proof.
    intros [Hr _] _. unfold joins. fold (nbrs f u). rewrite existsb_exists. split.
    - intros ([y e] & Hin & Hy). cbn [fst] in Hy. apply V.equal_spec in Hy. subst y.
      apply Hr in Hin. destruct Hin as [He [[E1 E2] | [E1 E2]]]; exists e; auto.
    - intros (e & He & Hends). destruct Hends as [[E1 E2] | [E1 E2]].
      + exists (v, e). split; [apply Hr; split; [exact He | left; auto] |]. apply V.equal_spec. reflexivity.
      + exists (v, e). split; [apply Hr; split; [exact He | right; auto] |]. apply V.equal_spec. reflexivity.
  Qed.
End AdjForestLaws.
