(** * Eulerian trails: Hierholzer's algorithm

    An Eulerian trail goes along every edge of a graph once. In a directed
    graph, each edge is taken the way it points; in an undirected one, either
    way. A trail may come back to vertices it has been to; it is a circuit
    when it ends where it starts.

    - [steps], [arcs_of], [trail], [circuit] and [eulerian] say what these
      are, for any representation of a graph.
    - [Hierholzer] is the algorithm. [start] reads the degrees: a trail must
      start where more edges leave than arrive, or, in an undirected graph, at
      a vertex of odd degree; and if every vertex is balanced, anywhere there
      is an edge. If more vertices are unbalanced than that, there is no trail.
      [visit] then walks from the start along edges not taken yet, until it is
      stuck, and, coming back, makes a circuit at each vertex that still has
      edges, which it splices in there. Each vertex is written when all its
      edges are taken, so the trail comes out in order, front first. If edges
      are left at the end, they can't be reached from the start: there is no
      trail.
    - [run] does all that, and [run_circuit] keeps only a circuit.
    - [Trails] runs them on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation,
    directed or undirected ([HierholzerLaws]): what [run] finds is a trail
    ([trail_sound], from [run_found]), and if it finds none, there is none
    ([trail_complete], from [run_complete]); the same for circuits
    ([circuit_sound], [circuit_complete]). [TrailsLaws] says the same of
    [trail_of] and [circuit_of].

    How it is proved: before each step, the edges not taken yet are
    balanced, except where the walk is and where the trail must end
    ([balanced]): there, one more edge leaves than arrives, or arrives than
    leaves (in an undirected graph, the degree is odd). So a walk can only get
    stuck at that end ([visit_right]); then, back at a vertex, its edges are
    balanced everywhere, and the walk from it gets stuck at it again: that is
    the circuit spliced in. If edges are left at the end, they touch no vertex
    of the trail, as the trail's vertices have none left and the rest is
    balanced. But a trail of the whole graph would have to cross from one to
    the other: so there is none.

    Each step takes an edge, so the walk is at most as deep as the number of
    edges: [visit] gets one more than that as fuel, and never runs out. *)

From Stdlib Require Import List Bool Arith Lia Permutation.
Import ListNotations.
From Fungi.spec  Require Import Graph GraphUndirected.
From Fungi.model Require Import Sigs View.

(* no induction principle: it would be extracted *)
#[local] Unset Elimination Schemes.

(** ** Trails *)

Section Trails.
  Context {V G : Type} {dec : DecEq V} `{GraphOps V G}.
  Implicit Types (g : G) (u v : V) (w : list V).

  (** The steps of a walk: each vertex with the next. *)
  Fixpoint steps w : list (V * V) :=
    match w with
    | u :: ((v :: _) as w') => (u, v) :: steps w'
    | _ => []
    end.

  (** The arcs that the step [u -> v] goes along: [u -> v]. In an undirected
      graph, also [v -> u], which is the same edge, unless it is a loop. *)
  Definition step_arcs (k : kind) (e : V * V) : list (V * V) :=
    match k, e with
    | OneWay, _ => [e]
    | TwoWay, (u, v) => if dec u v then [e] else [(u, v); (v, u)]
    end.

  (** The arcs that [w] goes along, each as many times as it does. *)
  Definition arcs_of (k : kind) w : list (V * V) := flat_map (step_arcs k) (steps w).

  (** [trail k g w]: [w] goes along every edge of [g] once, and along nothing
      else. In an undirected graph ([TwoWay]), a step goes either way along
      its edge. A graph with no edge has the trail [[]]. *)
  Definition trail (k : kind) g w : Prop := Permutation (arcs_of k w) (edges g).

  (** [w] ends where it starts. *)
  Definition closed w : Prop :=
    match w with [] => True | u :: _ => last w u = u end.

  (** [circuit k g w]: a trail that ends where it starts. *)
  Definition circuit (k : kind) g w : Prop := trail k g w /\ closed w.

  (** [g] has a trail. *)
  Definition eulerian (k : kind) g : Prop := exists w, trail k g w.
End Trails.

(** ** Degrees *)

Section Degrees.
  Context {V : Type} {dec : DecEq V}.
  Implicit Types (E : list (V * V)) (x y a b s f t : V) (w l : list V).

  (** 1 if [x] is [y], 0 if not. *)
  Definition ind x y : nat := if dec x y then 1 else 0.

  (** The number of arcs of [E] that [p] says yes to. *)
  Definition cnt (p : V * V -> bool) E : nat := length (filter p E).

  (** The arcs of [E] that leave [y], that arrive at [y], and that leave [y]
      for another vertex. *)
  Definition outs E y : nat := cnt (fun e => if dec (fst e) y then true else false) E.
  Definition ins E y : nat := cnt (fun e => if dec (snd e) y then true else false) E.
  Definition nl E y : nat :=
    cnt (fun e => if dec (fst e) y then (if dec (snd e) y then false else true) else false) E.

  (** [balanced k E x f]: the arcs [E] are balanced, but at [x], where a walk
      is, and [f], where it must end. In a directed graph, one more arc leaves
      [x] than arrives, and one more arrives at [f] than leaves; in an
      undirected one, both have an odd degree. If [x] is [f], all are
      balanced. *)
  Definition balanced (k : kind) E x f : Prop :=
    match k with
    | OneWay => forall y, outs E y + ind f y = ins E y + ind x y
    | TwoWay => forall y, Nat.Even (nl E y + ind x y + ind f y)
    end.

  Lemma cnt_perm p E E' : Permutation E E' -> cnt p E = cnt p E'.
  Proof.
    unfold cnt. induction 1 as [| e E E' _ IH | e e' E | E E' E'' _ IH1 _ IH2]; cbn.
    - reflexivity.
    - destruct (p e); cbn; congruence.
    - destruct (p e), (p e'); reflexivity.
    - congruence.
  Qed.

  Lemma cnt_app p E E' : cnt p (E ++ E') = cnt p E + cnt p E'.
  Proof. unfold cnt. rewrite filter_app, length_app. reflexivity. Qed.

  Lemma cnt_zero p E : (forall e, In e E -> p e = false) -> cnt p E = 0.
  Proof.
    unfold cnt. induction E as [| e E IH]; intro Hf; [reflexivity|]. cbn.
    rewrite (Hf e (or_introl eq_refl)). apply IH. intros e' He. apply Hf. now right.
  Qed.

  Lemma cnt_pos p E e : In e E -> p e = true -> 0 < cnt p E.
  Proof.
    unfold cnt. intros He Hp. destruct (filter p E) as [| e' l] eqn:Ef; [| cbn; lia].
    assert (Hin : In e (filter p E)) by (apply filter_In; auto). rewrite Ef in Hin. destruct Hin.
  Qed.

  Lemma outs_app E E' y : outs (E ++ E') y = outs E y + outs E' y.
  Proof. apply cnt_app. Qed.
  Lemma ins_app E E' y : ins (E ++ E') y = ins E y + ins E' y.
  Proof. apply cnt_app. Qed.
  Lemma nl_app E E' y : nl (E ++ E') y = nl E y + nl E' y.
  Proof. apply cnt_app. Qed.

  Lemma balanced_perm k E E' x f : Permutation E E' -> balanced k E x f -> balanced k E' x f.
  Proof.
    intros Hp Hb. destruct k; intro y; specialize (Hb y).
    - unfold outs, ins in *. rewrite <- !(cnt_perm _ _ _ Hp). exact Hb.
    - unfold nl in *. rewrite <- (cnt_perm _ _ _ Hp). exact Hb.
  Qed.

  (** Balanced everywhere: it does not matter where. *)
  Lemma balanced_any k E x y : balanced k E x x -> balanced k E y y.
  Proof.
    destruct k; intros Hb z; specialize (Hb z).
    - lia.
    - destruct Hb as [m Hm]. exists (m - ind x z + ind y z). unfold ind in *.
      destruct (dec x z), (dec y z); lia.
  Qed.

  (** In an undirected graph, it does not matter which end is which. *)
  Lemma balanced_flip E x f : balanced TwoWay E x f -> balanced TwoWay E f x.
  Proof. intros Hb y. destruct (Hb y) as [m Hm]. exists m. lia. Qed.

  Lemma kind_cases (k : kind) : k = OneWay \/ k = TwoWay.
  Proof. destruct k; auto. Qed.

  Lemma step_arcs_self k e : In e (step_arcs k e).
  Proof. destruct k, e as [u v]; cbn; [now left|]. destruct (dec u v); now left. Qed.

  Lemma step_arcs_back k u v : k = TwoWay -> In (v, u) (step_arcs k (u, v)).
  Proof.
    intros ->. cbn. destruct (dec u v) as [<- | _]; [now left|]. right. now left.
  Qed.

  Lemma step_arcs_cases k u v a b : In (a, b) (step_arcs k (u, v)) ->
    (a = u /\ b = v) \/ (k = TwoWay /\ a = v /\ b = u).
  Proof.
    destruct k; cbn.
    - intros [E | []]. injection E as <- <-. auto.
    - destruct (dec u v) as [<- | _].
      + intros [E | []]. injection E as <- <-. auto.
      + intros [E | [E | []]]; injection E as <- <-; auto.
  Qed.

  Lemma step_arcs_nodup k u v : NoDup (step_arcs k (u, v)).
  Proof.
    destruct k; cbn; [repeat constructor; intros []|].
    destruct (dec u v) as [_ | Hne]; [repeat constructor; intros []|].
    constructor; [intros [E | []]; injection E as E1 _; congruence|].
    repeat constructor. intros [].
  Qed.

  Lemma step_arcs_length k e : 1 <= length (step_arcs k e).
  Proof. destruct k, e as [u v]; cbn; [lia|]. destruct (dec u v); cbn; lia. Qed.

  Lemma nodup_pairs (a : V) (L : list V) : NoDup L -> NoDup (map (fun b => (a, b)) L).
  Proof.
    induction 1 as [| b L Hb _ IH]; cbn; constructor; [| exact IH].
    intro H. apply in_map_iff in H as (b' & E & H). injection E as ->. contradiction.
  Qed.

  (** *** Counting the arcs of a graph *)

  (** The arcs [a -> b], for [a] in [l] and [b] in [F a]. *)
  Definition pairs (F : V -> list V) (l : list V) : list (V * V) :=
    flat_map (fun a => map (fun b => (a, b)) (F a)) l.

  Lemma pairs_in F l a b : In (a, b) (pairs F l) <-> In a l /\ In b (F a).
  Proof.
    unfold pairs. rewrite in_flat_map. split.
    - intros (a' & Ha & H). apply in_map_iff in H as (b' & E & Hb). injection E as -> ->. auto.
    - intros [Ha Hb]. exists a. split; [exact Ha|]. apply in_map_iff. eauto.
  Qed.

  Lemma outs_cons e E y : outs (e :: E) y = ind (fst e) y + outs E y.
  Proof. unfold outs, cnt, ind. cbn. destruct (dec (fst e) y); reflexivity. Qed.

  Lemma ins_cons e E y : ins (e :: E) y = ind (snd e) y + ins E y.
  Proof. unfold ins, cnt, ind. cbn. destruct (dec (snd e) y); reflexivity. Qed.

  Lemma nl_cons e E y :
    nl (e :: E) y = (if dec (fst e) y then (if dec (snd e) y then 0 else 1) else 0) + nl E y.
  Proof. unfold nl, cnt. cbn. destruct (dec (fst e) y), (dec (snd e) y); reflexivity. Qed.

  Lemma outs_pairs F l y : NoDup l ->
    outs (pairs F l) y = if in_dec dec y l then length (F y) else 0.
  Proof.
    induction l as [| a l IH]; intro Hn; [reflexivity|].
    apply NoDup_cons_iff in Hn as [Ha Hn]. unfold pairs in *. cbn [flat_map].
    rewrite outs_app, IH by exact Hn.
    assert (Hm : forall L, outs (map (fun b => (a, b)) L) y = ind a y * length L).
    { induction L as [| b L IHL]; [unfold outs, cnt; cbn; lia|].
      cbn [map]. rewrite outs_cons, IHL. cbn [fst length]. unfold ind. destruct (dec a y); lia. }
    rewrite Hm. unfold ind. destruct (dec a y) as [<- | Hay].
    - destruct (in_dec dec a (a :: l)) as [_ | H]; [| exfalso; apply H; now left].
      destruct (in_dec dec a l) as [H | _]; [contradiction | lia].
    - destruct (in_dec dec y (a :: l)) as [[E | H] | H]; [contradiction | |];
        destruct (in_dec dec y l) as [H' | H']; try contradiction; try lia.
      exfalso. apply H. now right.
  Qed.

  Lemma nl_pairs F l y : NoDup l ->
    nl (pairs F l) y =
    if in_dec dec y l then length (filter (fun b => if dec b y then false else true) (F y)) else 0.
  Proof.
    induction l as [| a l IH]; intro Hn; [reflexivity|].
    apply NoDup_cons_iff in Hn as [Ha Hn]. unfold pairs in *. cbn [flat_map].
    rewrite nl_app, IH by exact Hn.
    assert (Hm : forall L, nl (map (fun b => (a, b)) L) y =
                           ind a y * length (filter (fun b => if dec b y then false else true) L)).
    { induction L as [| b L IHL]; [unfold nl, cnt; cbn; lia|].
      cbn [map filter]. rewrite nl_cons, IHL. cbn [fst snd]. unfold ind.
      destruct (dec a y), (dec b y); cbn [length]; lia. }
    rewrite Hm. unfold ind. destruct (dec a y) as [<- | Hay].
    - destruct (in_dec dec a (a :: l)) as [_ | H]; [| exfalso; apply H; now left].
      destruct (in_dec dec a l) as [H | _]; [contradiction | lia].
    - destruct (in_dec dec y (a :: l)) as [[E | H] | H]; [contradiction | |];
        destruct (in_dec dec y l) as [H' | H']; try contradiction; try lia.
      exfalso. apply H. now right.
  Qed.

  Lemma ins_map a L y :
    ins (map (fun b => (a, b)) L) y = length (filter (fun b => if dec b y then true else false) L).
  Proof.
    induction L as [| b L IH]; [reflexivity|]. cbn [map filter]. rewrite ins_cons, IH.
    cbn [snd]. unfold ind. destruct (dec b y); reflexivity.
  Qed.

  Lemma filter_nil_all {A} (p : A -> bool) (l : list A) : filter p l = [] -> forall z : A, In z l -> p z = false.
  Proof.
    intros E z Hz. destruct (p z) eqn:Ep; [|reflexivity].
    assert (H : In z (filter p l)) by (apply filter_In; auto). rewrite E in H. destruct H.
  Qed.

  Lemma filter_all_nil {A} (p : A -> bool) (l : list A) : (forall z : A, In z l -> p z = false) -> filter p l = [].
  Proof.
    induction l as [| z l IH]; intro Hf; [reflexivity|]. cbn.
    rewrite (Hf z (or_introl eq_refl)). apply IH. intros z' Hz. apply Hf. now right.
  Qed.

  (** Two vertices pass a test: the filter keeps them, in one order or the other. *)
  Lemma two_of (p : V -> bool) l a b : NoDup l -> a <> b ->
    (forall y, (In y l /\ p y = true) <-> (y = a \/ y = b)) ->
    filter p l = [a; b] \/ filter p l = [b; a].
  Proof.
    intros Hn Hab Hy. apply Permutation_length_2_inv, NoDup_Permutation.
    - constructor; [intros [E | []]; congruence | constructor; [intros [] | constructor]].
    - apply NoDup_filter, Hn.
    - intro y. rewrite filter_In, Hy. cbn. intuition congruence.
  Qed.

  (** *** Walks *)

  Lemma arcs_of_cons2 k u v l : arcs_of k (u :: v :: l) = step_arcs k (u, v) ++ arcs_of k (v :: l).
  Proof. reflexivity. Qed.

  Lemma last_default v l d d' : last (v :: l) d = last (v :: l) d'.
  Proof.
    revert v. induction l as [| x l IH]; intro v; [reflexivity|].
    change (last (x :: l) d = last (x :: l) d'). apply IH.
  Qed.

  Lemma last_cons2 v x l d : last (v :: x :: l) d = last (x :: l) x.
  Proof. change (last (x :: l) d = last (x :: l) x). apply last_default. Qed.

  Lemma outs_step k e y : k = OneWay -> outs (step_arcs k e) y = ind (fst e) y.
  Proof. intros ->. unfold outs, cnt, ind. cbn. destruct (dec (fst e) y); reflexivity. Qed.

  Lemma ins_step k e y : k = OneWay -> ins (step_arcs k e) y = ind (snd e) y.
  Proof. intros ->. unfold ins, cnt, ind. cbn. destruct (dec (snd e) y); reflexivity. Qed.

  Lemma nl_step u v y :
    nl (step_arcs TwoWay (u, v)) y = if dec u v then 0 else ind u y + ind v y.
  Proof.
    unfold step_arcs. destruct (dec u v) as [<- | Hne].
    - unfold nl, cnt. cbn. destruct (dec u y); reflexivity.
    - unfold nl, cnt, ind. cbn.
      destruct (dec u y) as [<- | Huy], (dec v u) as [-> | Hvu]; try congruence;
        cbn; try (destruct (dec v y)); cbn; try reflexivity; congruence.
  Qed.

  (** A walk from [x] to [t] is balanced, but at [x] and [t]. *)
  Lemma walk_balanced k l : forall x, balanced k (arcs_of k (x :: l)) x (last (x :: l) x).
  Proof.
    induction l as [| v l IH]; intro x.
    - destruct k; intro y; [reflexivity|]. exists (ind x y). unfold nl, cnt. cbn. lia.
    - rewrite arcs_of_cons2, last_cons2. specialize (IH v).
      set (t := last (v :: l) v) in *. destruct k; intro y; specialize (IH y).
      + rewrite outs_app, ins_app, outs_step, ins_step by reflexivity. cbn [fst snd]. lia.
      + rewrite nl_app, nl_step. destruct (dec x v) as [<- | Hne]; [exact IH|].
        destruct IH as [m Hm]. exists (m + ind x y). lia.
  Qed.

  (** What is left once a walk from [x] to [t] is taken out. *)
  Lemma balanced_walk k E E' x l f :
    Permutation E (arcs_of k (x :: l) ++ E') -> balanced k E x f ->
    balanced k E' (last (x :: l) x) f.
  Proof.
    intros Hp Hb. apply (balanced_perm _ _ _ _ _ Hp) in Hb.
    pose proof (walk_balanced k l x) as Hw. set (t := last (x :: l) x) in *.
    destruct k; intro y; specialize (Hb y); specialize (Hw y).
    - rewrite outs_app, ins_app in Hb. lia.
    - rewrite nl_app in Hb. destruct Hb as [m1 H1], Hw as [m2 H2].
      assert (ind t y <= 1) by (unfold ind; destruct (dec t y); lia).
      exists (m1 - m2 + ind t y). lia.
  Qed.

  Lemma steps_in w a b : In (a, b) (steps w) -> In a w /\ In b w.
  Proof.
    induction w as [| x w IH]; [intros []|]. destruct w as [| v w]; [intros []|].
    intros [E | H].
    - injection E as <- <-. split; [now left | right; now left].
    - destruct (IH H). split; right; assumption.
  Qed.

  Lemma arcs_of_in k w e : In e (arcs_of k w) -> In (fst e) w /\ In (snd e) w.
  Proof.
    unfold arcs_of. rewrite in_flat_map. intros ([a b] & Hs & He).
    destruct (steps_in w a b Hs) as [Ha Hb].
    destruct k; cbn in He; [destruct He as [<- | []]; auto|].
    destruct (dec a b); [destruct He as [<- | []]; auto|].
    destruct He as [<- | [<- | []]]; auto.
  Qed.

  Lemma step_in_arcs k w a b : In (a, b) (steps w) -> In (a, b) (arcs_of k w).
  Proof.
    intro Hs. unfold arcs_of. apply in_flat_map. exists (a, b). split; [exact Hs|].
    destruct k; cbn; [now left|]. destruct (dec a b); now left.
  Qed.

  (** If each step stays on one side, the whole walk does. *)
  Lemma one_side (A : V -> Prop) w x :
    (forall a b, In (a, b) (steps (x :: w)) -> (A a <-> A b)) ->
    forall y, In y (x :: w) -> (A y <-> A x).
  Proof.
    revert x. induction w as [| v w IH]; intros x Hs y Hy.
    - destruct Hy as [<- | []]. tauto.
    - destruct Hy as [<- | Hy]; [tauto|].
      assert (Hxv : A x <-> A v) by (apply Hs; now left).
      assert (Hv : A y <-> A v) by (apply IH; [intros a b Hab; apply Hs; now right | exact Hy]).
      tauto.
  Qed.

  (** If a walk from [s] to [f] leaves arcs [E'], none of them leaving its
      vertices, and those it took were balanced but at [s] and [f], then a
      trail of all of them can't exist unless [E'] is empty: it would have
      to cross from the walk's vertices to the others. *)
  Lemma stranded k w P E E' s f :
    Permutation (arcs_of k w) E -> Permutation E (arcs_of k (s :: P) ++ E') ->
    last (s :: P) s = f -> balanced k E s f ->
    (k = TwoWay -> forall a b, In (a, b) E' -> In (b, a) E') ->
    (forall y b, In y (s :: P) -> ~ In (y, b) E') ->
    (exists b, In (s, b) E) -> E' = [].
  Proof.
    intros Hw Hp Hl Hb Hsym Hst [b0 Hs0].
    assert (Hin : forall a b, In (a, b) E' -> ~ In b (s :: P)).
    { intros a b Hab HbP. destruct k.
      - pose proof (balanced_walk _ _ _ _ _ _ Hp Hb) as Hb'. rewrite Hl in Hb'.
        specialize (Hb' b).
        assert (Ho : outs E' b = 0).
        { apply cnt_zero. intros [c d] Hcd. cbn. destruct (dec c b) as [-> | _]; [|reflexivity].
          exfalso. exact (Hst b d HbP Hcd). }
        assert (Hi : 0 < ins E' b) by (apply (cnt_pos _ _ _ Hab); cbn; destruct (dec b b); congruence).
        lia.
      - exact (Hst b a HbP (Hsym eq_refl a b Hab)). }
    assert (Hside : forall a b, In (a, b) (steps w) -> (In a (s :: P) <-> In b (s :: P))).
    { intros a b Hab.
      assert (He : In (a, b) (arcs_of k (s :: P) ++ E')).
      { apply (Permutation_in _ Hp), (Permutation_in _ Hw), step_in_arcs, Hab. }
      apply in_app_iff in He as [He | He].
      - apply arcs_of_in in He. cbn [fst snd] in He. tauto.
      - split; intro H; exfalso; [exact (Hst a b H He) | exact (Hin a b He H)]. }
    destruct E' as [| [a b] E'']; [reflexivity | exfalso].
    assert (HaE : In (a, b) (arcs_of k w)).
    { apply (Permutation_in _ (Permutation_sym Hw)), (Permutation_in _ (Permutation_sym Hp)).
      apply in_app_iff. right. now left. }
    assert (HsE : In (s, b0) (arcs_of k w)) by exact (Permutation_in _ (Permutation_sym Hw) Hs0).
    apply arcs_of_in in HaE as [Ha _]. apply arcs_of_in in HsE as [Hsw _]. cbn [fst] in Ha, Hsw.
    destruct w as [| x w]; [destruct Ha|].
    assert (Hx : forall y, In y (x :: w) -> (In y (s :: P) <-> In x (s :: P))) by exact (one_side _ w x Hside).
    apply (Hst a b); [| now left].
    apply (Hx a Ha), (Hx s Hsw). now left.
  Qed.
End Degrees.

(** ** The algorithm *)

Module Hierholzer (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** [look d m v]: what [m] has for [v]; [d] if nothing. *)
  Definition look {A : Type} (d : A) (m : M.t A) (v : S.elt) : A :=
    match M.find_opt v m with Some a => a | None => d end.

  (** The edges not taken yet: of each vertex, what is left of its list of
      successors, and, in an undirected graph, the neighbours that have come
      to it already, so the edge to them is taken. *)
  Definition state : Type := (M.t (list S.elt) * M.t S.t)%type.
  Definition State (r : M.t (list S.elt)) (u : M.t S.t) : state := (r, u).
  Definition rest (st : state) : M.t (list S.elt) := fst st.
  Definition used (st : state) : M.t S.t := snd st.

  (* a pair, not a record: each copy of this module would declare a record
     type of its own, and the proofs, over one copy, would not apply to the
     functions extracted from another *)

  (** [l] from its first vertex that is not in [us]. *)
  Fixpoint skip (us : S.t) (l : list S.elt) : list S.elt :=
    match l with
    | [] => []
    | v :: l' => if S.mem v us then skip us l' else l
    end.

  (** [pick k st u]: an edge from [u] not taken yet, to [v], with the state
      once it is taken: [Some v]; [None] if there is none. *)
  Definition pick (k : kind) (st : state) (u : S.elt) : option S.elt * state :=
    match skip (look S.empty (used st) u) (look [] (rest st) u) with
    | [] => (None, State (M.add u [] (rest st)) (used st))
    | v :: l =>
      (Some v, State (M.add u l (rest st))
                     (match k with
                      | OneWay => used st
                      | TwoWay => M.add v (S.add u (look S.empty (used st) v)) (used st)
                      end))
    end.

  (** [visit k fuel u st acc]: from [u], take every edge it can reach that is
      not taken yet, and put the trail they make in front of [acc]. Each edge
      from [u] is followed as far as it goes, and coming back, the next is
      taken; [u] is written when none is left. *)
  Fixpoint visit (k : kind) (fuel : nat) (u : S.elt) (st : state) (acc : list S.elt)
    : state * list S.elt :=
    match fuel with
    | O => (st, acc)
    | Datatypes.S n =>
      match pick k st u with
      | (None, st') => (st', u :: acc)
      | (Some v, st') =>
        match visit k n v st' acc with
        | (st2, acc2) => visit k n u st2 acc2
        end
      end
    end.

  (** The successors of [a] whose edge is not taken yet. *)
  Definition live (st : state) (a : S.elt) : list S.elt :=
    filter (fun b => negb (S.mem b (look S.empty (used st) a))) (look [] (rest st) a).

  (** No edge taken yet. *)
  Definition init (vs : list S.elt) (succs : S.elt -> list S.elt) : state :=
    State (fold_left (fun m a => M.add a (succs a) m) vs M.empty) M.empty.

  (** How many edges arrive at each vertex. *)
  Definition indegrees (vs : list S.elt) (succs : S.elt -> list S.elt) : M.t nat :=
    fold_left (fun m a => fold_left (fun m b => M.add b (Datatypes.S (look 0 m b)) m) (succs a) m)
              vs M.empty.

  (** The neighbours of [v] other than itself: its degree, but for loops,
      which add 2 and so do not change whether it is even. *)
  Definition loopless (succs : S.elt -> list S.elt) (v : S.elt) : nat :=
    length (filter (fun w => negb (S.mem w (S.add v S.empty))) (succs v)).

  (** The number of edges. *)
  Definition size (vs : list S.elt) (succs : S.elt -> list S.elt) : nat :=
    fold_left (fun n a => n + length (succs a)) vs 0.

  (** [start k vs succs]: where a trail must start, by the degrees:
      [Some (Some s)]; [Some None] if there is no edge; [None] if the degrees
      allow no trail. *)
  Definition start (k : kind) (vs : list S.elt) (succs : S.elt -> list S.elt)
    : option (option S.elt) :=
    let any := find (fun v => match succs v with [] => false | _ :: _ => true end) vs in
    match k with
    | OneWay =>
      let ins := indegrees vs succs in
      let out v := length (succs v) in
      let inn v := look 0 ins v in
      match filter (fun v => negb (Init.Nat.eqb (out v) (inn v))) vs with
      | [] => Some any
      | [a; b] =>
        if Init.Nat.eqb (out a) (Datatypes.S (inn a)) && Init.Nat.eqb (inn b) (Datatypes.S (out b))
        then Some (Some a)
        else if Init.Nat.eqb (out b) (Datatypes.S (inn b)) && Init.Nat.eqb (inn a) (Datatypes.S (out a))
        then Some (Some b)
        else None
      | _ => None
      end
    | TwoWay =>
      match filter (fun v => negb (Init.Nat.even (loopless succs v))) vs with
      | [] => Some any
      | [a; _] => Some (Some a)
      | _ => None
      end
    end.

  (** [run k vs succs]: an Eulerian trail of the graph with the vertices [vs]
      and the successors [succs], directed or undirected as [k] says; [None]
      if there is none. *)
  Definition run (k : kind) (vs : list S.elt) (succs : S.elt -> list S.elt) : option (list S.elt) :=
    match start k vs succs with
    | None => None
    | Some None => Some []
    | Some (Some s) =>
      match visit k (Datatypes.S (size vs succs)) s (init vs succs) [] with
      | (st, w) =>
        if forallb (fun a => match live st a with [] => true | _ :: _ => false end) vs
        then Some w else None
      end
    end.

  (** [w] ends where it starts. *)
  Definition closedb (w : list S.elt) : bool :=
    match w with [] => true | u :: _ => S.mem (last w u) (S.add u S.empty) end.

  (** [run_circuit k vs succs]: an Eulerian circuit; [None] if there is none. *)
  Definition run_circuit (k : kind) (vs : list S.elt) (succs : S.elt -> list S.elt)
    : option (list S.elt) :=
    match run k vs succs with
    | Some w => if closedb w then Some w else None
    | None => None
    end.
End Hierholzer.

(** ** Proofs *)

Module HierholzerLaws (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include Hierholzer S M.
  Module SF := SetFacts S.

  Lemma look_add_eq {A} (d : A) m a x : look d (M.add a x m) a = x.
  Proof. unfold look. rewrite M.find_add_eq. reflexivity. Qed.

  Lemma look_add_neq {A} (d : A) m a b x : a <> b -> look d (M.add a x m) b = look d m b.
  Proof. intro Hne. unfold look. rewrite M.find_add_neq by congruence. reflexivity. Qed.

  (** What [skip] drops is in [us], and what it keeps starts with a vertex
      that is not. *)
  Lemma skip_spec us l : exists pre, l = pre ++ skip us l /\
    (forall x, In x pre -> S.mem x us = true) /\
    (forall v l', skip us l = v :: l' -> S.mem v us = false).
  Proof.
    induction l as [| x l (pre & El & Hpre & Hh)]; cbn.
    - exists []. split; [reflexivity | split; [intros ? [] | discriminate]].
    - destruct (S.mem x us) eqn:Ex.
      + exists (x :: pre). split; [cbn; congruence|].
        split; [intros y [<- | Hy]; auto | exact Hh].
      + exists []. split; [reflexivity|].
        split; [intros ? [] | intros v l' E; injection E as <- <-; exact Ex].
  Qed.

  Lemma flat_map_ext_in {A B} (f g : A -> list B) l :
    (forall a, In a l -> f a = g a) -> flat_map f l = flat_map g l.
  Proof.
    induction l as [| a l IH]; intro Hfg; [reflexivity|]. cbn.
    rewrite (Hfg a (or_introl eq_refl)), IH; [reflexivity|]. intros b Hb. apply Hfg. now right.
  Qed.

  Lemma look_fold_out {A} (d : A) (f : S.elt -> A) l : forall m y, ~ In y l ->
    look d (fold_left (fun m v => M.add v (f v) m) l m) y = look d m y.
  Proof.
    induction l as [| v l IH]; intros m y Hy; cbn [fold_left]; [reflexivity|].
    rewrite IH by (intro H; apply Hy; now right).
    apply look_add_neq. intro E. apply Hy. now left.
  Qed.

  Section Correct.
    Context {dec : DecEq S.elt}.
    Variable k : kind.
    Variable vs : list S.elt.
    Variable succs : S.elt -> list S.elt.
    Hypothesis Hvs : NoDup vs.
    Hypothesis Hsn : forall a, In a vs -> NoDup (succs a).
    Hypothesis Hsv : forall a b, In a vs -> In b (succs a) -> In b vs.
    Hypothesis Hsym : k = TwoWay -> forall a b, In a vs -> In b (succs a) -> In a (succs b).

    Lemma look_fold_in {A} (d : A) (f : S.elt -> A) l : forall m y, In y l ->
      look d (fold_left (fun m v => M.add v (f v) m) l m) y = f y.
    Proof.
      induction l as [| v l IH]; intros m y Hy; [destruct Hy|]. cbn [fold_left].
      destruct (in_dec dec y l) as [Hin | Hout]; [exact (IH _ y Hin)|].
      rewrite look_fold_out by exact Hout.
      destruct Hy as [<- | Hy]; [| contradiction]. apply look_add_eq.
    Qed.

    (** The edges not taken yet, as arcs. In an undirected graph, an edge is
        two arcs, one each way, but for a loop. *)
    Definition arcs (st : state) : list (S.elt * S.elt) :=
      flat_map (fun a => map (fun b => (a, b)) (live st a)) vs.

    Lemma arcs_iff st a b : In (a, b) (arcs st) <->
      In a vs /\ In b (look [] (rest st) a) /\ S.mem b (look S.empty (used st) a) = false.
    Proof.
      unfold arcs, live. rewrite in_flat_map. split.
      - intros (a' & Ha & Hin). apply in_map_iff in Hin as (b' & E & Hb).
        injection E as <- <-. apply filter_In in Hb as [Hb Hm]. apply negb_true_iff in Hm. auto.
      - intros (Ha & Hb & Hm). exists a. split; [exact Ha|]. apply in_map_iff.
        exists b. split; [reflexivity|]. apply filter_In. split; [exact Hb | now rewrite Hm].
    Qed.

    (** What holds of every state: each list holds vertices, each once, and in
        an undirected graph, an edge left is left both ways. *)
    Definition good (st : state) : Prop :=
      (forall a, In a vs -> NoDup (look [] (rest st) a) /\ incl (look [] (rest st) a) vs) /\
      (k = TwoWay -> forall a b, In (a, b) (arcs st) -> In (b, a) (arcs st)).

    Lemma arcs_nodup st : good st -> NoDup (arcs st).
    Proof.
      intros [Hl _]. unfold arcs.
      assert (Hgen : forall l, NoDup l -> incl l vs ->
                NoDup (flat_map (fun a => map (fun b => (a, b)) (live st a)) l)).
      { induction l as [| a l IH]; intros Hn Hi; cbn; [constructor|].
        apply NoDup_cons_iff in Hn as [Ha Hn].
        apply NoDup_app.
        - apply nodup_pairs, NoDup_filter, (Hl a (Hi a (or_introl eq_refl))).
        - apply IH; [exact Hn | intros x Hx; apply Hi; now right].
        - intros [a' b] H1 H2. apply in_map_iff in H1 as (b' & E & _). injection E as <- _.
          apply in_flat_map in H2 as (a'' & Ha'' & H2). apply in_map_iff in H2 as (b'' & E & _).
          injection E as -> _. contradiction. }
      apply Hgen; [exact Hvs | intros x Hx; exact Hx].
    Qed.

    (** [pick] finding nothing: there is no edge left from [u]. *)
    Lemma pick_none st u st' : good st -> pick k st u = (None, st') ->
      good st' /\ arcs st' = arcs st /\ (forall b, ~ In (u, b) (arcs st)).
    Proof.
      intros [Hl Hs]. unfold pick.
      destruct (skip_spec (look S.empty (used st) u) (look [] (rest st) u)) as (pre & El & Hpre & _).
      destruct (skip _ _) as [| v l] eqn:Es; [| discriminate].
      intro E. injection E as <-. rewrite app_nil_r in El.
      assert (Hlu : live st u = []).
      { unfold live. rewrite El. clear El. induction pre as [| x pre IH]; [reflexivity|].
        cbn. rewrite (Hpre x (or_introl eq_refl)). cbn. apply IH. intros y Hy. apply Hpre. now right. }
      assert (Hlv : forall a, live (State (M.add u [] (rest st)) (used st)) a = live st a).
      { intro a. destruct (dec u a) as [<- | Hne].
        - rewrite Hlu. unfold live. cbn [rest used State fst snd]. rewrite look_add_eq. reflexivity.
        - unfold live. cbn [rest used State fst snd]. rewrite look_add_neq by exact Hne. reflexivity. }
      assert (Ha : arcs (State (M.add u [] (rest st)) (used st)) = arcs st).
      { unfold arcs. apply flat_map_ext. intro a. now rewrite Hlv. }
      split; [split | split].
      - intros a Hav. cbn [rest State fst]. destruct (dec u a) as [<- | Hne].
        + rewrite look_add_eq. split; [constructor | intros x []].
        + rewrite look_add_neq by exact Hne. exact (Hl a Hav).
      - rewrite Ha. exact Hs.
      - exact Ha.
      - intros b Hb. unfold arcs in Hb. apply in_flat_map in Hb as (a & _ & Hb).
        apply in_map_iff in Hb as (b' & E & Hb). injection E as -> _. rewrite Hlu in Hb. destruct Hb.
    Qed.

    (** [pick] finding [v]: the edge [u -> v] is taken; in an undirected
        graph, so is [v -> u]. *)
    Lemma pick_some st u v st' : good st -> In u vs -> pick k st u = (Some v, st') ->
      good st' /\ In v vs /\ Permutation (arcs st) (step_arcs k (u, v) ++ arcs st').
    Proof.
      intros [Hl Hs] Hu. unfold pick.
      destruct (skip_spec (look S.empty (used st) u) (look [] (rest st) u)) as (pre & El & Hpre & Hh).
      destruct (skip _ _) as [| v' l2] eqn:Es; [discriminate|].
      intro E. injection E as -> <-. specialize (Hh v l2 eq_refl).
      destruct (Hl u Hu) as [Hnd Hinc]. rewrite El in Hnd.
      assert (Hv : In v vs) by (apply Hinc; rewrite El; apply in_app_iff; right; now left).
      assert (Hvl2 : ~ In v l2) by (intro H; apply (NoDup_remove_2 _ _ _ Hnd), in_app_iff; now right).
      assert (Hl2 : NoDup l2) by exact (NoDup_app_remove_l _ _ (NoDup_remove_1 _ _ _ Hnd)).
      assert (Hsub : incl l2 (look [] (rest st) u)).
      { rewrite El. intros x Hx. apply in_app_iff. right. now right. }
      set (us' := match k with
                  | OneWay => used st
                  | TwoWay => M.add v (S.add u (look S.empty (used st) v)) (used st)
                  end).
      set (st' := State (M.add u l2 (rest st)) us').
      assert (Hrest : forall a, look [] (rest st') a = if dec u a then l2 else look [] (rest st) a).
      { intro a. cbn [rest State fst st']. destruct (dec u a) as [<- | Hne].
        - apply look_add_eq.
        - apply look_add_neq, Hne. }
      assert (Hused : forall a b, S.mem b (look S.empty (used st') a) = true <->
                        S.mem b (look S.empty (used st) a) = true \/ (k = TwoWay /\ a = v /\ b = u)).
      { intros a b. cbn [used State snd st']. unfold us'. destruct k.
        - split; [auto | intros [H | (E & _)]; [exact H | discriminate]].
        - destruct (dec v a) as [<- | Hne].
          + rewrite look_add_eq, S.mem_add. split.
            * intros [-> | H]; auto.
            * intros [H | (_ & _ & ->)]; auto.
          + rewrite look_add_neq by exact Hne. split; [auto|].
            intros [H | (_ & E & _)]; [exact H | congruence]. }
      (* an arc left now was left before *)
      assert (Hback : forall a b, In (a, b) (arcs st') -> In (a, b) (arcs st)).
      { intros a b Hab. apply arcs_iff in Hab as (Ha & Hb & Hm). apply arcs_iff.
        split; [exact Ha|]. split.
        - rewrite Hrest in Hb. destruct (dec u a) as [<- | _]; [exact (Hsub b Hb) | exact Hb].
        - destruct (S.mem b (look S.empty (used st) a)) eqn:Em; [|reflexivity].
          exfalso. assert (S.mem b (look S.empty (used st') a) = true) by (apply Hused; now left).
          congruence. }
      (* the arcs taken are not left *)
      assert (Hdisj : forall e, In e (step_arcs k (u, v)) -> ~ In e (arcs st')).
      { intros [a b] He Hin. apply arcs_iff in Hin as (_ & Hb & Hm).
        destruct (step_arcs_cases k u v a b He) as [(-> & ->) | (Hk & -> & ->)].
        - rewrite Hrest in Hb. destruct (dec u u) as [_ | []]; [exact (Hvl2 Hb) | reflexivity].
        - assert (Hm' : S.mem u (look S.empty (used st') v) = true) by (apply Hused; auto).
          congruence. }
      assert (Hgood : good st').
      { split.
        - intros a Ha. rewrite Hrest. destruct (dec u a) as [<- | _].
          + split; [exact Hl2 | intros x Hx; exact (Hinc x (Hsub x Hx))].
          + exact (Hl a Ha).
        - intros Hk a b Hab.
          assert (Hba : In (b, a) (arcs st)) by exact (Hs Hk a b (Hback a b Hab)).
          apply arcs_iff in Hba as (Hb & Ha & Hm). apply arcs_iff.
          split; [exact Hb|]. split.
          + rewrite Hrest. destruct (dec u b) as [<- | _]; [|exact Ha].
            rewrite El in Ha. apply in_app_iff in Ha as [Ha | [<- | Ha]]; [| | exact Ha].
            * rewrite (Hpre a Ha) in Hm. discriminate.
            * exfalso. apply (Hdisj (v, u)); [apply step_arcs_back, Hk | exact Hab].
          + destruct (S.mem a (look S.empty (used st') b)) eqn:Em; [|reflexivity].
            apply Hused in Em as [Em | (_ & -> & ->)]; [congruence|].
            exfalso. apply (Hdisj (u, v)); [apply step_arcs_self | exact Hab]. }
      split; [exact Hgood|]. split; [exact Hv|].
      apply NoDup_Permutation.
      - apply arcs_nodup. split; assumption.
      - apply NoDup_app; [apply step_arcs_nodup | apply arcs_nodup, Hgood|].
        intros e He Hin. exact (Hdisj e He Hin).
      - intros [a b]. rewrite in_app_iff. split.
        + intro Hab. apply arcs_iff in Hab as (Ha & Hb & Hm).
          destruct (dec u a) as [<- | Hua].
          * rewrite El in Hb. apply in_app_iff in Hb as [Hb | [<- | Hb]].
            -- rewrite (Hpre b Hb) in Hm. discriminate.
            -- left. apply step_arcs_self.
            -- right. apply arcs_iff. split; [exact Ha|]. split.
               ++ rewrite Hrest. destruct (dec u u) as [_ | []]; [exact Hb | reflexivity].
               ++ destruct (S.mem b (look S.empty (used st') u)) eqn:Em; [|reflexivity].
                  apply Hused in Em as [Em | (_ & -> & ->)]; [congruence|]. contradiction.
          * assert (Hkeep : ~ (k = TwoWay /\ a = v /\ b = u) -> In (a, b) (arcs st')).
            { intro Hn. apply arcs_iff. split; [exact Ha|]. split.
              - rewrite Hrest. destruct (dec u a); [contradiction | exact Hb].
              - destruct (S.mem b (look S.empty (used st') a)) eqn:Em; [|reflexivity].
                apply Hused in Em as [Em | Em]; [congruence | contradiction]. }
            destruct (dec a v) as [-> | Hav]; [destruct (dec b u) as [-> | Hbu]|].
            -- destruct (kind_cases k) as [Ek | Ek].
               ++ right. apply Hkeep. intros (E & _). congruence.
               ++ left. apply step_arcs_back, Ek.
            -- right. apply Hkeep. intros (_ & _ & E). contradiction.
            -- right. apply Hkeep. intros (_ & E & _). contradiction.
        + intros [He | He]; [| exact (Hback a b He)].
          destruct (step_arcs_cases k u v a b He) as [(-> & ->) | (Hk & -> & ->)].
          * apply arcs_iff. split; [exact Hu|]. split; [|exact Hh].
            rewrite El. apply in_app_iff. right. now left.
          * apply (Hs Hk u v). apply arcs_iff. split; [exact Hu|]. split; [|exact Hh].
            rewrite El. apply in_app_iff. right. now left.
    Qed.


    (** *** The walk *)

    Lemma last_app_ne (l l' : list S.elt) d : l' <> [] -> last (l ++ l') d = last l' d.
    Proof.
      intro Hl'. induction l as [| x l IH]; [reflexivity|].
      rewrite <- app_comm_cons. destruct (l ++ l') as [| y r] eqn:E.
      - apply app_eq_nil in E as [_ ->]. contradiction.
      - change (last (y :: r) d = last l' d). rewrite <- IH. reflexivity.
    Qed.

    (** The steps of a walk [Q] joined to one from [v]. *)
    Lemma arcs_of_join (Q : list S.elt) v r d : Q <> [] ->
      arcs_of k (Q ++ v :: r) = arcs_of k Q ++ step_arcs k (last Q d, v) ++ arcs_of k (v :: r).
    Proof.
      intro HQ. induction Q as [| x Q IH]; [contradiction|].
      destruct Q as [| y Q].
      - reflexivity.
      - change ((x :: y :: Q) ++ v :: r) with (x :: y :: (Q ++ v :: r)).
        rewrite arcs_of_cons2. change (y :: Q ++ v :: r) with ((y :: Q) ++ v :: r).
        rewrite IH by discriminate. rewrite arcs_of_cons2, last_cons2, (last_default y Q d y).
        rewrite <- !app_assoc. reflexivity.
    Qed.

    (** From [u], with the edges left balanced but at [u] and [f]: [visit]
        writes a walk from [u] to [f] in front of [acc], along edges left, and
        takes them; none is left from its vertices. *)
    Lemma visit_right fuel : forall u st acc f,
      good st -> In u vs -> length (arcs st) < fuel -> balanced k (arcs st) u f ->
      exists P st', visit k fuel u st acc = (st', P ++ acc) /\ good st' /\
        hd_error P = Some u /\ last P u = f /\ incl P vs /\
        Permutation (arcs st) (arcs_of k P ++ arcs st') /\
        (forall y b, In y P -> ~ In (y, b) (arcs st')).
    Proof.
      induction fuel as [| n IH]; intros u st acc f Hg Hu Hlen Hb; [lia|].
      cbn [visit]. destruct (pick k st u) as [[v|] st1] eqn:Ep.
      - destruct (pick_some st u v st1 Hg Hu Ep) as (Hg1 & Hv & Hp1).
        assert (Hlen1 : length (arcs st1) < n).
        { apply Permutation_length in Hp1. rewrite length_app in Hp1.
          pose proof (step_arcs_length k (u, v)). lia. }
        assert (Hb1 : balanced k (arcs st1) v f).
        { apply (balanced_walk k (arcs st) (arcs st1) u [v] f); [|exact Hb].
          change (arcs_of k [u; v]) with (step_arcs k (u, v) ++ []). rewrite app_nil_r. exact Hp1. }
        destruct (IH v st1 acc f Hg1 Hv Hlen1 Hb1)
          as (P1 & st2 & E1 & Hg2 & Hh1 & Hl1 & Hi1 & Hp2 & Hs2).
        rewrite E1.
        destruct P1 as [| v' P1]; [discriminate|]. injection Hh1 as ->.
        assert (Hlen2 : length (arcs st2) < n).
        { apply Permutation_length in Hp2. rewrite length_app in Hp2. lia. }
        assert (Hb2 : balanced k (arcs st2) u u).
        { apply (balanced_any k _ f). pose proof (balanced_walk k _ _ v P1 f Hp2 Hb1) as H.
          rewrite Hl1 in H. exact H. }
        destruct (IH u st2 ((v :: P1) ++ acc) u Hg2 Hu Hlen2 Hb2)
          as (Q & st3 & E2 & Hg3 & Hh2 & Hl2 & Hi2 & Hp3 & Hs3).
        cbn beta iota. rewrite E2.
        assert (HQ : Q <> []) by (intros ->; discriminate).
        exists (Q ++ v :: P1), st3. split; [now rewrite app_assoc|].
        split; [exact Hg3|]. split.
        { destruct Q; [contradiction | exact Hh2]. }
        split.
        { rewrite last_app_ne by discriminate. rewrite (last_default v P1 u v). exact Hl1. }
        split.
        { intros y Hy. apply in_app_iff in Hy as [Hy | Hy]; [exact (Hi2 y Hy) | exact (Hi1 y Hy)]. }
        split.
        { rewrite (arcs_of_join Q v P1 u HQ), Hl2.
          eapply perm_trans; [exact Hp1|].
          eapply perm_trans; [apply Permutation_app_head, Hp2|].
          eapply perm_trans; [apply Permutation_app_head, Permutation_app_head, Hp3|].
          rewrite !app_assoc. apply Permutation_app_tail.
          rewrite <- (app_assoc (arcs_of k Q)). apply Permutation_app_comm. }
        intros y b Hy Hin. apply in_app_iff in Hy as [Hy | Hy]; [exact (Hs3 y b Hy Hin)|].
        apply (Hs2 y b Hy). apply (Permutation_in _ (Permutation_sym Hp3)), in_app_iff. now right.
      - destruct (pick_none st u st1 Hg Ep) as (Hg1 & Ha & Hno).
        exists [u], st1. split; [reflexivity|]. split; [exact Hg1|]. split; [reflexivity|].
        split.
        { cbn. destruct k.
          - specialize (Hb u).
            assert (Ho : outs (arcs st) u = 0).
            { apply cnt_zero. intros [c d] Hcd. cbn. destruct (dec c u) as [-> | _]; [|reflexivity].
              exfalso. exact (Hno d Hcd). }
            unfold ind in Hb. destruct (dec u u) as [_ | []]; [|reflexivity].
            destruct (dec f u) as [-> | _]; [reflexivity | lia].
          - destruct (Hb u) as [m Hm].
            assert (Ho : nl (arcs st) u = 0).
            { apply cnt_zero. intros [c d] Hcd. cbn. destruct (dec c u) as [-> | _]; [|reflexivity].
              exfalso. exact (Hno d Hcd). }
            unfold ind in Hm. destruct (dec u u) as [_ | []]; [|reflexivity].
            destruct (dec f u) as [-> | _]; [reflexivity | lia]. }
        split; [intros y [<- | []]; exact Hu|].
        split; [rewrite Ha; reflexivity|].
        intros y b [<- | []] Hin. rewrite Ha in Hin. exact (Hno b Hin).
    Qed.

    (** *** The start *)

    (** The edges of the graph, as arcs. *)
    Definition E0 : list (S.elt * S.elt) := pairs succs vs.

    Lemma init_arcs : arcs (init vs succs) = E0.
    Proof.
      unfold arcs, E0, pairs. apply flat_map_ext_in. intros a Ha. f_equal.
      unfold live, init. cbn [rest used State fst snd]. rewrite (look_fold_in [] succs vs M.empty a Ha).
      unfold look. rewrite M.find_empty.
      induction (succs a) as [| b l IH]; [reflexivity|]. cbn. rewrite S.mem_empty. cbn. f_equal. exact IH.
    Qed.

    Lemma init_good : good (init vs succs).
    Proof.
      split.
      - intros a Ha. unfold init. cbn [rest State fst]. rewrite (look_fold_in [] succs vs M.empty a Ha).
        split; [exact (Hsn a Ha) | intros b Hb; exact (Hsv a b Ha Hb)].
      - intros Hk a b Hab. rewrite init_arcs in *. unfold E0, pairs in *.
        apply in_flat_map in Hab as (a' & Ha & Hab). apply in_map_iff in Hab as (b' & E & Hb).
        injection E as -> ->. apply in_flat_map. exists b. split; [exact (Hsv a b Ha Hb)|].
        apply in_map_iff. exists a. split; [reflexivity | exact (Hsym Hk a b Ha Hb)].
    Qed.

    Lemma size_arcs : size vs succs = length E0.
    Proof.
      unfold size, E0, pairs.
      enough (H : forall l n, fold_left (fun n a => n + length (succs a)) l n =
                              n + length (flat_map (fun a => map (fun b => (a, b)) (succs a)) l))
        by exact (H vs 0).
      induction l as [| a l IH]; intro n; cbn; [lia|].
      rewrite IH, length_app, length_map. lia.
    Qed.

    Lemma E0_in a b : In (a, b) E0 <-> In a vs /\ In b (succs a).
    Proof. apply pairs_in. Qed.

    Lemma outs_E0_in y : In y vs -> outs E0 y = length (succs y).
    Proof.
      intro Hy. unfold E0. rewrite outs_pairs by exact Hvs.
      destruct (in_dec dec y vs); [reflexivity | contradiction].
    Qed.


    (** *** The degrees, as [start] reads them *)

    Lemma outs_E0 y : outs E0 y = if in_dec dec y vs then length (succs y) else 0.
    Proof. apply outs_pairs, Hvs. Qed.

    Lemma nl_E0 y : nl E0 y = if in_dec dec y vs then loopless succs y else 0.
    Proof.
      unfold E0. rewrite nl_pairs by exact Hvs. destruct (in_dec dec y vs); [|reflexivity].
      unfold loopless. f_equal. apply filter_ext. intro b.
      destruct (dec b y) as [-> | Hne].
      - rewrite (proj2 (SF.mem_single y y) eq_refl). reflexivity.
      - destruct (S.mem b (S.add y S.empty)) eqn:E; [|reflexivity].
        apply SF.mem_single in E. contradiction.
    Qed.

    Lemma ins_E0 y : ins E0 y = look 0 (indegrees vs succs) y.
    Proof.
      unfold E0, pairs, indegrees.
      enough (H : forall l m, look 0 (fold_left (fun m a =>
                    fold_left (fun m b => M.add b (Datatypes.S (look 0 m b)) m) (succs a) m) l m) y =
                    look 0 m y + ins (flat_map (fun a => map (fun b => (a, b)) (succs a)) l) y).
      { rewrite H. unfold look. rewrite M.find_empty. reflexivity. }
      induction l as [| a l IH]; intro m; [cbn; lia|]. cbn [fold_left flat_map].
      rewrite IH, ins_app, ins_map.
      enough (H : forall L m, look 0 (fold_left (fun m b => M.add b (Datatypes.S (look 0 m b)) m) L m) y =
                              look 0 m y + length (filter (fun b => if dec b y then true else false) L))
        by (rewrite H; lia).
      clear. induction L as [| b L IH]; intro m; [cbn; lia|]. cbn [fold_left filter]. rewrite IH.
      destruct (dec b y) as [-> | Hne].
      - rewrite look_add_eq. cbn. lia.
      - rewrite look_add_neq by exact Hne. reflexivity.
    Qed.

    Lemma ins_E0_out y : ~ In y vs -> ins E0 y = 0.
    Proof.
      intro Hy. apply cnt_zero. intros [a b] Hab. apply E0_in in Hab as [Ha Hb]. cbn.
      destruct (dec b y) as [-> | _]; [exact (False_ind _ (Hy (Hsv a y Ha Hb))) | reflexivity].
    Qed.

    Lemma ind_le x y : ind x y <= 1.
    Proof. unfold ind. destruct (dec x y); lia. Qed.

    Lemma even_true n : Init.Nat.even n = true <-> Nat.Even n.
    Proof. exact (Nat.even_spec n). Qed.

    Lemma even_false n : Init.Nat.even n = false -> exists m, n = 2 * m + 1.
    Proof.
      intro E. destruct (Nat.Even_or_Odd n) as [Hev | [m Hm]]; [|exists m; exact Hm].
      apply even_true in Hev. congruence.
    Qed.

    Lemma eqb_true n m : Init.Nat.eqb n m = true <-> n = m.
    Proof. exact (Nat.eqb_eq n m). Qed.

    Lemma eqb_false n m : n <> m -> Init.Nat.eqb n m = false.
    Proof. exact (proj2 (Nat.eqb_neq n m)). Qed.

    (** A vertex with an edge, if there is one. *)
    Lemma any_none : find (fun v => match succs v with [] => false | _ :: _ => true end) vs = None ->
      E0 = [].
    Proof.
      intro E. destruct E0 as [| [a b] r] eqn:HE; [reflexivity | exfalso].
      assert (Hab : In (a, b) E0) by (rewrite HE; now left). apply E0_in in Hab as [Ha Hb].
      pose proof (find_none _ _ E a Ha) as H. cbn in H. destruct (succs a); [destruct Hb | discriminate].
    Qed.

    Lemma any_some s : find (fun v => match succs v with [] => false | _ :: _ => true end) vs = Some s ->
      In s vs /\ succs s <> [].
    Proof.
      intro E. apply find_some in E as [Hs Hne]. split; [exact Hs|]. intro E. rewrite E in Hne. discriminate.
    Qed.

    (** The start that [start] gives, if any, is right: the edges are
        balanced but at it and some end. *)
    Lemma start_sound s : start k vs succs = Some (Some s) ->
      In s vs /\ succs s <> [] /\ exists f, balanced k E0 s f.
    Proof.
      unfold start. cbv zeta. destruct (kind_cases k) as [Ek | Ek]; rewrite Ek.
      - set (p := fun v => negb (Init.Nat.eqb (length (succs v)) (look 0 (indegrees vs succs) v))).
        assert (Hout : forall y, In y vs -> p y = false -> outs E0 y = ins E0 y).
        { intros y Hy Hp. unfold p in Hp. apply negb_false_iff, eqb_true in Hp.
          rewrite outs_E0, ins_E0. destruct (in_dec dec y vs); [exact Hp | contradiction]. }
        assert (Hnot : forall y, ~ In y vs -> outs E0 y = ins E0 y).
        { intros y Hy. rewrite outs_E0, ins_E0_out by exact Hy. destruct (in_dec dec y vs); [contradiction | reflexivity]. }
        destruct (filter p vs) as [| a [| b [| c r]]] eqn:EB; intro H; try discriminate.
        + injection H as H. destruct (any_some s H) as [Hs Hne]. split; [exact Hs|]. split; [exact Hne|].
          exists s. intro y. enough (outs E0 y = ins E0 y) by lia.
          destruct (in_dec dec y vs) as [Hy | Hy]; [exact (Hout y Hy (filter_nil_all _ _ EB y Hy)) | exact (Hnot y Hy)].
        + assert (Hin : forall y, In y [a; b] <-> In y vs /\ p y = true) by (intro y; rewrite <- EB; apply filter_In).
          assert (Ha : In a vs /\ p a = true) by (apply Hin; now left).
          assert (Hb : In b vs /\ p b = true) by (apply Hin; right; now left).
          assert (Hab : a <> b).
          { intro E. pose proof (NoDup_filter p Hvs) as Hn. rewrite EB, E in Hn.
            apply NoDup_cons_iff in Hn as [Hn _]. apply Hn. now left. }
          assert (Hother : forall y, y <> a -> y <> b -> outs E0 y = ins E0 y).
          { intros y Hya Hyb. destruct (in_dec dec y vs) as [Hy | Hy]; [|exact (Hnot y Hy)].
            apply (Hout y Hy). destruct (p y) eqn:Ep; [|reflexivity].
            assert (H' : In y [a; b]) by (apply Hin; auto). destruct H' as [E | [E | []]]; congruence. }
          assert (Hpos : forall y, In y vs -> outs E0 y = Datatypes.S (ins E0 y) -> succs y <> []).
          { intros y Hy E Hs. rewrite outs_E0, Hs in E. destruct (in_dec dec y vs); cbn in E; lia. }
          rewrite <- (outs_E0_in a (proj1 Ha)), <- (outs_E0_in b (proj1 Hb)), <- !ins_E0 in H.
          destruct (Init.Nat.eqb (outs E0 a) (Datatypes.S (ins E0 a)) && Init.Nat.eqb (ins E0 b) (Datatypes.S (outs E0 b))) eqn:C1.
          * injection H as <-. apply andb_true_iff in C1 as [C1 C2]. apply eqb_true in C1, C2.
            split; [exact (proj1 Ha)|]. split; [exact (Hpos a (proj1 Ha) C1)|]. exists b. intro y.
            unfold ind. destruct (dec b y) as [Eby | Hby], (dec a y) as [Eay | Hay]; [congruence | subst y; lia | subst y; lia |].
            pose proof (Hother y (not_eq_sym Hay) (not_eq_sym Hby)). lia.
          * destruct (Init.Nat.eqb (outs E0 b) (Datatypes.S (ins E0 b)) && Init.Nat.eqb (ins E0 a) (Datatypes.S (outs E0 a))) eqn:C2; [|discriminate].
            injection H as <-. apply andb_true_iff in C2 as [C2 C3]. apply eqb_true in C2, C3.
            split; [exact (proj1 Hb)|]. split; [exact (Hpos b (proj1 Hb) C2)|]. exists a. intro y.
            unfold ind. destruct (dec a y) as [Eay | Hay], (dec b y) as [Eby | Hby]; [congruence | subst y; lia | subst y; lia |].
            pose proof (Hother y (not_eq_sym Hay) (not_eq_sym Hby)). lia.
      - set (p := fun v => negb (Init.Nat.even (loopless succs v))).
        assert (Hev : forall y, In y vs -> p y = false -> Nat.Even (nl E0 y)).
        { intros y Hy Hp. unfold p in Hp. apply negb_false_iff, even_true in Hp.
          rewrite nl_E0. destruct (in_dec dec y vs); [exact Hp | contradiction]. }
        assert (Hnot : forall y, ~ In y vs -> nl E0 y = 0).
        { intros y Hy. rewrite nl_E0. destruct (in_dec dec y vs); [contradiction | reflexivity]. }
        destruct (filter p vs) as [| a [| b [| c r]]] eqn:EO; intro H; try discriminate.
        + injection H as H. destruct (any_some s H) as [Hs Hne]. split; [exact Hs|]. split; [exact Hne|].
          exists s. intro y.
          assert (He : Nat.Even (nl E0 y)).
          { destruct (in_dec dec y vs) as [Hy | Hy]; [exact (Hev y Hy (filter_nil_all _ _ EO y Hy))|].
            rewrite (Hnot y Hy). exists 0. reflexivity. }
          destruct He as [m Hm]. exists (m + ind s y). lia.
        + injection H as ->.
          assert (Hin : forall y, In y [s; b] <-> In y vs /\ p y = true) by (intro y; rewrite <- EO; apply filter_In).
          assert (Ha : In s vs /\ p s = true) by (apply Hin; now left).
          assert (Hb : In b vs /\ p b = true) by (apply Hin; right; now left).
          assert (Hab : s <> b).
          { intro E. pose proof (NoDup_filter p Hvs) as Hn. rewrite EO, E in Hn.
            apply NoDup_cons_iff in Hn as [Hn _]. apply Hn. now left. }
          assert (Hodd : forall y, In y vs -> p y = true -> exists m, nl E0 y = 2 * m + 1).
          { intros y Hy Hp. unfold p in Hp. apply negb_true_iff, even_false in Hp.
            rewrite nl_E0. destruct (in_dec dec y vs); [exact Hp | contradiction]. }
          split; [exact (proj1 Ha)|]. split.
          { intro E. destruct (Hodd s (proj1 Ha) (proj2 Ha)) as [m Hm].
            rewrite nl_E0 in Hm. destruct (in_dec dec s vs); [|lia].
            unfold loopless in Hm. rewrite E in Hm. cbn in Hm. lia. }
          exists b. intro y. unfold ind.
          destruct (dec s y) as [Esy | Hsy], (dec b y) as [Eby | Hby]; [congruence | | |].
          * subst y. destruct (Hodd s (proj1 Ha) (proj2 Ha)) as [m Hm]. exists (m + 1). lia.
          * subst y. destruct (Hodd b (proj1 Hb) (proj2 Hb)) as [m Hm]. exists (m + 1). lia.
          * assert (He : Nat.Even (nl E0 y)).
            { destruct (in_dec dec y vs) as [Hy | Hy]; [|rewrite (Hnot y Hy); exists 0; reflexivity].
              apply (Hev y Hy). destruct (p y) eqn:Ep; [|reflexivity].
              assert (H' : In y [s; b]) by (apply Hin; auto). destruct H' as [E | [E | []]]; congruence. }
            destruct He as [m Hm]. exists m. lia.
    Qed.

    (** [start] finds no edge only when there is none... *)
    Lemma start_none : start k vs succs = Some None -> E0 = [].
    Proof.
      unfold start. cbv zeta. destruct (kind_cases k) as [Ek | Ek]; rewrite Ek.
      - destruct (filter _ vs) as [| a [| b [| c r]]]; intro H; try discriminate.
        + injection H as H. exact (any_none H).
        + destruct (_ && _); [discriminate|]. destruct (_ && _); discriminate.
      - destruct (filter _ vs) as [| a [| b [| c r]]]; intro H; try discriminate.
        injection H as H. exact (any_none H).
    Qed.

    (** ... and then, it says so. *)
    Lemma start_empty : E0 = [] -> start k vs succs = Some None.
    Proof.
      intro HE.
      assert (Hs : forall a, In a vs -> succs a = []).
      { intros a Ha. destruct (succs a) as [| b r] eqn:Es; [reflexivity | exfalso].
        assert (Hab : In (a, b) E0) by (apply E0_in; rewrite Es; split; [exact Ha | now left]).
        rewrite HE in Hab. destruct Hab. }
      assert (Hany : find (fun v => match succs v with [] => false | _ :: _ => true end) vs = None).
      { destruct (find _ vs) as [s|] eqn:E; [|reflexivity]. destruct (any_some s E) as [Hv Hne].
        exfalso. exact (Hne (Hs s Hv)). }
      unfold start. cbv zeta. rewrite Hany. destruct (kind_cases k) as [Ek | Ek]; rewrite Ek.
      - rewrite filter_all_nil; [reflexivity|]. intros y Hy. apply negb_false_iff, eqb_true.
        rewrite <- ins_E0, HE, (Hs y Hy). reflexivity.
      - rewrite filter_all_nil; [reflexivity|]. intros y Hy. apply negb_false_iff.
        unfold loopless. rewrite (Hs y Hy). reflexivity.
    Qed.

    (** If there is a trail, [start] finds where one starts, and, if the
        trail is a circuit, where it ends too. *)
    Lemma start_complete w : Permutation (arcs_of k w) E0 -> E0 <> [] ->
      exists s, start k vs succs = Some (Some s) /\
        exists f, balanced k E0 s f /\ (closed w -> f = s).
    Proof.
      intros Hw HE. destruct w as [| x0 l].
      { exfalso. apply HE. exact (Permutation_nil Hw). }
      set (t := last (x0 :: l) x0).
      assert (Hb : balanced k E0 x0 t) by exact (balanced_perm _ _ _ _ _ Hw (walk_balanced k l x0)).
      assert (Hcl : closed (x0 :: l) -> t = x0) by (intro H; exact H).
      destruct (find (fun v => match succs v with [] => false | _ :: _ => true end) vs) as [s0|] eqn:Hany;
        [| exfalso; exact (HE (any_none Hany))].
      unfold start. cbv zeta. rewrite Hany. destruct (kind_cases k) as [Ek | Ek]; rewrite Ek in *.
      - set (p := fun v => negb (Init.Nat.eqb (length (succs v)) (look 0 (indegrees vs succs) v))).
        assert (Hpe : forall y, In y vs -> (p y = true <-> outs E0 y <> ins E0 y)).
        { intros y Hy. unfold p. rewrite negb_true_iff, outs_E0, ins_E0.
          destruct (in_dec dec y vs) as [_ | []]; [|exact Hy].
          split; intro H; [intro E; apply eqb_true in E; congruence | apply eqb_false, H]. }
        destruct (dec x0 t) as [Ext | Hxt].
        + rewrite filter_all_nil.
          * exists s0. split; [reflexivity|]. exists s0. split; [|reflexivity].
            intro y. specialize (Hb y). rewrite <- Ext in Hb. lia.
          * intros y Hy. destruct (p y) eqn:Ep; [|reflexivity]. exfalso.
            apply (proj1 (Hpe y Hy) Ep). specialize (Hb y). rewrite <- Ext in Hb. lia.
        + assert (Hx0 : outs E0 x0 = Datatypes.S (ins E0 x0)).
          { specialize (Hb x0). unfold ind in Hb.
            destruct (dec t x0) as [E | _]; [congruence|]. destruct (dec x0 x0) as [_ | []]; [lia | reflexivity]. }
          assert (Ht : ins E0 t = Datatypes.S (outs E0 t)).
          { specialize (Hb t). unfold ind in Hb.
            destruct (dec x0 t) as [E | _]; [congruence|]. destruct (dec t t) as [_ | []]; [lia | reflexivity]. }
          assert (Hx0v : In x0 vs).
          { destruct (in_dec dec x0 vs) as [H | H]; [exact H|]. rewrite outs_E0 in Hx0.
            destruct (in_dec dec x0 vs); [contradiction | discriminate]. }
          assert (Htv : In t vs).
          { destruct (in_dec dec t vs) as [H | H]; [exact H|]. rewrite (ins_E0_out t H) in Ht. discriminate. }
          assert (Hyes : forall y, (In y vs /\ p y = true) <-> (y = x0 \/ y = t)).
          { intro y. split.
            - intros [Hy Hp]. apply (Hpe y Hy) in Hp. specialize (Hb y). unfold ind in Hb.
              destruct (dec x0 y) as [E | Hxy]; [left; congruence|].
              destruct (dec t y) as [E | Hty]; [right; congruence|]. lia.
            - intros [-> | ->]; (split; [assumption | apply Hpe; [assumption | lia]]). }
          assert (C1 : Init.Nat.eqb (outs E0 x0) (Datatypes.S (ins E0 x0)) = true) by (apply eqb_true; exact Hx0).
          assert (C2 : Init.Nat.eqb (ins E0 t) (Datatypes.S (outs E0 t)) = true) by (apply eqb_true; exact Ht).
          assert (C3 : Init.Nat.eqb (outs E0 t) (Datatypes.S (ins E0 t)) = false) by (apply eqb_false; lia).
          destruct (two_of p vs x0 t Hvs Hxt Hyes) as [EB | EB]; rewrite EB.
          * rewrite <- (outs_E0_in x0 Hx0v), <- (outs_E0_in t Htv), <- !ins_E0, C1, C2. cbn.
            exists x0. split; [reflexivity|]. exists t. split; [exact Hb | intro Hc; exfalso; exact (Hxt (eq_sym (Hcl Hc)))].
          * rewrite <- (outs_E0_in x0 Hx0v), <- (outs_E0_in t Htv), <- !ins_E0, C3, C1, C2. cbn.
            exists x0. split; [reflexivity|]. exists t. split; [exact Hb | intro Hc; exfalso; exact (Hxt (eq_sym (Hcl Hc)))].
      - set (p := fun v => negb (Init.Nat.even (loopless succs v))).
        assert (Hpe : forall y, In y vs -> (p y = true <-> ~ Nat.Even (nl E0 y))).
        { intros y Hy. unfold p. rewrite negb_true_iff, nl_E0.
          destruct (in_dec dec y vs) as [_ | []]; [|exact Hy].
          split; intro H.
          - intro He. apply even_true in He. congruence.
          - destruct (Init.Nat.even (loopless succs y)) eqn:E; [|reflexivity]. apply even_true in E. contradiction. }
        assert (Hodd : forall n, ~ Nat.Even n -> exists m, n = 2 * m + 1).
        { intros n Hn. destruct (Nat.Even_or_Odd n) as [H | [m Hm]]; [contradiction | exists m; exact Hm]. }
        destruct (dec x0 t) as [Ext | Hxt].
        + rewrite filter_all_nil.
          * exists s0. split; [reflexivity|]. exists s0. split; [|reflexivity].
            intro y. destruct (Hb y) as [m Hm]. rewrite <- Ext in Hm.
            pose proof (ind_le x0 y). exists (m - ind x0 y + ind s0 y). lia.
          * intros y Hy. destruct (p y) eqn:Ep; [|reflexivity]. exfalso.
            apply (proj1 (Hpe y Hy) Ep). destruct (Hb y) as [m Hm]. rewrite <- Ext in Hm.
            pose proof (ind_le x0 y). exists (m - ind x0 y). lia.
        + assert (Hx0 : ~ Nat.Even (nl E0 x0)).
          { intros [m Hm]. destruct (Hb x0) as [m' Hm']. unfold ind in Hm'.
            destruct (dec x0 x0) as [_ | []]; [|reflexivity]. destruct (dec t x0) as [E | _]; [congruence|]. lia. }
          assert (Ht : ~ Nat.Even (nl E0 t)).
          { intros [m Hm]. destruct (Hb t) as [m' Hm']. unfold ind in Hm'.
            destruct (dec t t) as [_ | []]; [|reflexivity]. destruct (dec x0 t) as [E | _]; [congruence|]. lia. }
          assert (Hvin : forall y, ~ Nat.Even (nl E0 y) -> In y vs).
          { intros y Hy. destruct (in_dec dec y vs) as [H | H]; [exact H|]. exfalso. apply Hy.
            rewrite nl_E0. destruct (in_dec dec y vs); [contradiction|]. exists 0. reflexivity. }
          assert (Hyes : forall y, (In y vs /\ p y = true) <-> (y = x0 \/ y = t)).
          { intro y. split.
            - intros [Hy Hp]. apply (Hpe y Hy) in Hp. destruct (Hb y) as [m Hm]. unfold ind in Hm.
              destruct (dec x0 y) as [E | Hxy]; [left; congruence|].
              destruct (dec t y) as [E | Hty]; [right; congruence|].
              exfalso. apply Hp. exists m. lia.
            - intros [-> | ->]; (split; [apply Hvin; assumption | apply Hpe; [apply Hvin|]; assumption]). }
          destruct (two_of p vs x0 t Hvs Hxt Hyes) as [EB | EB]; rewrite EB.
          * exists x0. split; [reflexivity|]. exists t.
            split; [exact Hb | intro Hc; exfalso; exact (Hxt (eq_sym (Hcl Hc)))].
          * exists t. split; [reflexivity|]. exists x0.
            split; [exact (balanced_flip _ _ _ Hb) | intro Hc; exfalso; exact (Hxt (eq_sym (Hcl Hc)))].
    Qed.

    (** *** The theorems *)

    Lemma arcs_empty st :
      forallb (fun a => match live st a with [] => true | _ :: _ => false end) vs = true -> arcs st = [].
    Proof.
      intro Hf. destruct (arcs st) as [| [a b] r] eqn:Ea; [reflexivity | exfalso].
      assert (H : In (a, b) (arcs st)) by (rewrite Ea; now left).
      unfold arcs in H. apply in_flat_map in H as (a' & Ha & H). apply in_map_iff in H as (b' & E & Hb).
      injection E as -> ->. rewrite forallb_forall in Hf. specialize (Hf a Ha).
      destruct (live st a); [destruct Hb | discriminate].
    Qed.

    Lemma arcs_empty_check st : arcs st = [] ->
      forallb (fun a => match live st a with [] => true | _ :: _ => false end) vs = true.
    Proof.
      intro H0. apply forallb_forall. intros a Ha. destruct (live st a) as [| b l] eqn:El; [reflexivity|].
      exfalso. assert (H : In (a, b) (arcs st)).
      { unfold arcs. apply in_flat_map. exists a. split; [exact Ha|]. rewrite El. now left. }
      rewrite H0 in H. destruct H.
    Qed.

    (** What [run] finds is a trail. *)
    Theorem run_found w : run k vs succs = Some w -> Permutation (arcs_of k w) E0.
    Proof.
      unfold run. destruct (start k vs succs) as [[s|]|] eqn:Es; [| | discriminate].
      - destruct (start_sound s Es) as (Hs & _ & f & Hb). rewrite <- init_arcs in Hb.
        assert (Hlen : length (arcs (init vs succs)) < Datatypes.S (size vs succs))
          by (rewrite init_arcs, size_arcs; lia).
        destruct (visit_right _ s (init vs succs) [] f init_good Hs Hlen Hb)
          as (P & st & E & Hg & _ & _ & _ & Hp & _).
        rewrite E, app_nil_r. destruct (forallb _ vs) eqn:Ef; [|discriminate].
        intro Ew. injection Ew as <-. rewrite (arcs_empty st Ef), app_nil_r, init_arcs in Hp.
        apply Permutation_sym, Hp.
      - intro Ew. injection Ew as <-. rewrite (start_none Es). apply perm_nil.
    Qed.

    (** If there is a trail, [run] finds one; if there is a circuit, a
        circuit. *)
    Theorem run_complete w : Permutation (arcs_of k w) E0 ->
      exists w', run k vs succs = Some w' /\ (closed w -> closed w').
    Proof.
      intro Hw. destruct E0 as [| e r] eqn:HE.
      - unfold run. rewrite (start_empty HE). exists []. split; [reflexivity | intros _; exact I].
      - rewrite <- HE in Hw. assert (HE' : E0 <> []) by (rewrite HE; discriminate).
        destruct (start_complete w Hw HE') as (s & Es & f & Hb & Hcl).
        destruct (start_sound s Es) as (Hs & Hne & _).
        rewrite <- init_arcs in Hb.
        assert (Hlen : length (arcs (init vs succs)) < Datatypes.S (size vs succs))
          by (rewrite init_arcs, size_arcs; lia).
        unfold run. rewrite Es.
        destruct (visit_right _ s (init vs succs) [] f init_good Hs Hlen Hb)
          as (P & st & E & Hg & Hh & Hl & _ & Hp & Hst).
        rewrite E, app_nil_r. destruct P as [| s' P]; [discriminate|]. injection Hh as ->.
        rewrite init_arcs in Hp, Hb.
        assert (H0 : arcs st = []).
        { apply (stranded k w P E0 (arcs st) s f Hw Hp Hl Hb (proj2 Hg) Hst).
          destruct (succs s) as [| b l] eqn:Esb; [contradiction|]. exists b.
          apply E0_in. rewrite Esb. split; [exact Hs | now left]. }
        rewrite (arcs_empty_check st H0). exists (s :: P). split; [reflexivity|].
        intro Hc. rewrite (Hcl Hc) in Hl. exact Hl.
    Qed.

    End Correct.
  Lemma closedb_closed (w : list S.elt) : closedb w = true <-> closed w.
  Proof.
    destruct w as [| x r]; cbn [closedb closed]; [tauto|]. apply SF.mem_single.
  Qed.

  (** *** For every graph *)

  Section Graphs.
    Context {G : Type} {dec : DecEq S.elt}
            {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Variable (k : kind) (g : G).
    Hypothesis Hwf : wf g.
    (** An undirected graph must be one: every edge must go both ways. *)
    Hypothesis Hk : k = TwoWay -> undirected g.

    Let Hvs : NoDup (vertices g) := vertices_nodup g Hwf.
    Let Hsn a (Ha : In a (vertices g)) : NoDup (succs g a) := succs_nodup g a Hwf Ha.
    Let Hsv a b (Ha : In a (vertices g)) (Hb : In b (succs g a)) : In b (vertices g) :=
      edge_vertex_r g a b Hwf (conj Ha Hb).
    Let Hsym (Ht : k = TwoWay) a b (Ha : In a (vertices g)) (Hb : In b (succs g a)) : In a (succs g b) :=
      proj2 (Hk Ht a b (conj Ha Hb)).

    Lemma E0_edges : E0 (vertices g) (succs g) = edges g.
    Proof. reflexivity. Qed.

    (** What [run] finds is a trail... *)
    Theorem trail_sound w : run k (vertices g) (succs g) = Some w -> trail k g w.
    Proof.
      intro H. unfold trail. rewrite <- E0_edges.
      exact (run_found k (vertices g) (succs g) Hvs Hsn Hsv Hsym w H).
    Qed.

    (** ... and if it finds none, there is none. *)
    Theorem trail_complete : run k (vertices g) (succs g) = None -> ~ eulerian k g.
    Proof.
      intros H [w Hw]. unfold trail in Hw. rewrite <- E0_edges in Hw.
      destruct (run_complete k (vertices g) (succs g) Hvs Hsn Hsv Hsym w Hw) as (w' & E & _).
      congruence.
    Qed.

    (** What [run_circuit] finds is a circuit... *)
    Theorem circuit_sound w : run_circuit k (vertices g) (succs g) = Some w -> circuit k g w.
    Proof.
      unfold run_circuit. destruct (run k (vertices g) (succs g)) as [w'|] eqn:E; [|discriminate].
      destruct (closedb w') eqn:Ec; [|discriminate]. intro H. injection H as <-.
      split; [exact (trail_sound w' E) | apply closedb_closed, Ec].
    Qed.

    (** ... and if it finds none, there is none. *)
    Theorem circuit_complete : run_circuit k (vertices g) (succs g) = None -> ~ exists w, circuit k g w.
    Proof.
      intros H [w [Hw Hc]]. unfold trail in Hw. rewrite <- E0_edges in Hw.
      destruct (run_complete k (vertices g) (succs g) Hvs Hsn Hsv Hsym w Hw) as (w' & E & Hc').
      unfold run_circuit in H. rewrite E, (proj2 (closedb_closed w') (Hc' Hc)) in H. discriminate.
    Qed.
  End Graphs.
End HierholzerLaws.

(** ** On a view *)

(** The functions to extract, over any graph with the view of View.v. *)
Module Trails (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : ViewSig with Definition elt := S.elt).
  Module Run := Hierholzer S M.

  (** [trail_of g]: the vertices of an Eulerian trail of [g], in order, the
      first again at the end if it is a circuit; [None] if there is none. It
      goes along every edge once: in a directed graph the way it points, in
      an undirected one either way. A graph with no edge gives [[]]. *)
  Definition trail_of {W : Type} (g : G.graph W) : option (list S.elt) :=
    Run.run G.kind (G.vertices_of g) (G.succs_of g).

  (** [circuit_of g]: an Eulerian circuit of [g]: a trail that ends where it
      starts; [None] if there is none. *)
  Definition circuit_of {W : Type} (g : G.graph W) : option (list S.elt) :=
    Run.run_circuit G.kind (G.vertices_of g) (G.succs_of g).
End Trails.

(** The extracted functions are right, for every graph that keeps the laws of
    the view. [DirectedView] and [UndirectedView] give one for each model. *)
Module TrailsLaws (S : SetSig) (M : MapSig with Definition key := S.elt)
    (G : LawfulViewSig with Definition elt := S.elt).
  Include Trails S M G.
  Module Any := HierholzerLaws S M.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.
  Module SF := SetFacts S.

  (** The sets tell vertices apart, so the view need not. *)
  #[local] Instance eq_dec : DecEq S.elt := SF.eq_dec.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (w : list S.elt).

    (** What [trail_of] finds is a trail... *)
    Theorem trail_of_sound g w : G.inv g -> trail_of g = Some w -> trail G.kind g w.
    Proof. intros Hwf H. exact (Any.trail_sound G.kind g Hwf (fun Hk => G.two_way g Hk Hwf) w H). Qed.

    (** ... and if it finds none, there is none. *)
    Theorem trail_of_complete g : G.inv g -> trail_of g = None -> ~ eulerian G.kind g.
    Proof. intros Hwf H. exact (Any.trail_complete G.kind g Hwf (fun Hk => G.two_way g Hk Hwf) H). Qed.

    (** The same for circuits. *)
    Theorem circuit_of_sound g w : G.inv g -> circuit_of g = Some w -> circuit G.kind g w.
    Proof. intros Hwf H. exact (Any.circuit_sound G.kind g Hwf (fun Hk => G.two_way g Hk Hwf) w H). Qed.

    Theorem circuit_of_complete g : G.inv g -> circuit_of g = None -> ~ exists w, circuit G.kind g w.
    Proof. intros Hwf H. exact (Any.circuit_complete G.kind g Hwf (fun Hk => G.two_way g Hk Hwf) H). Qed.
  End Laws.
End TrailsLaws.

