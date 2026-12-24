(** * Maximum flows by augmenting paths

    A flow can be made larger as long as some path from the source to the
    sink has residual capacity left on each of its edges (Network.v): send
    the least of these along it. When no such path is left, the vertices
    that can still be reached from the source make a cut that the flow
    fills, so the flow is a maximum one, and the cut a minimum one
    ([cut_certificate]).

    The paths are found by a traversal (Traversal.v) of the residual graph:
    its vertices are the network's, and [u -> v] is an edge of it when it
    has residual capacity left. A breadth-first one finds a shortest path
    each time: that is Edmonds-Karp (Layers.v, and EdmondsKarp.v for the
    number of rounds). One with a stack finds a path depth-first: that is
    Ford-Fulkerson.

    - [Augmenting] is the code, over the vertices [vs], their successors
      [succs] and the weights [wt] of the edges, which are the capacities: a
      weight below [zero], or none, is a capacity of [zero]. The traversal
      is given as its [visits] function, so the same code, and the same
      proof, serve for every order.
    - A flow ([flow]) is a map from [u] to a map from [v] to the flow of
      [u -> v]; what is not there is [zero]. The flow of [u -> v] and of
      [v -> u] are kept apart, so an edge each way is no trouble. Pushing
      along [u -> v] first sends back what goes from [v] to [u], then adds
      the rest to [u -> v] ([push]).
    - [max_flow] starts from a given flow, after checking it
      ([feasibleb]), and augments at most [fuel] times. It gives
      [Maximum f cut] when no augmenting path is left, the cut being the
      vertices still reached; [Stopped f] when [fuel] runs out first; and
      [Rejected] when the source is the sink, one of them is not a vertex,
      or the given flow is not one.
    - [dinitz] is Dinitz's algorithm, with the same checks and results: in
      {e phases}, each a breadth-first search, which gives each vertex its
      {e level}, how many edges it is from the source, then as many
      augmenting paths as it can find depth first in the {e level graph},
      the edges with residual capacity left from a level to the next, until
      none is left there: a {e blocking flow}. [fuel] counts the phases.

    [AugmentingLaws] proves [max_flow], and Dinitz.v [dinitz]. *)

From Stdlib Require Import List Bool Lia Permutation.
Import ListNotations.
From Fungi.spec Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.path Require Import Walks Johnson.
From Fungi.algo.traverse Require Import Traversal.
From Fungi.algo.flow Require Export Network.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** What augmenting found: a path from the source to the sink, as its
    vertices; or the vertices it reached, which make a cut. *)
Inductive found (V : Type) : Type :=
| Path (p : list V)
| Cut (seen : list V).
Arguments Path {V}.
Arguments Cut {V}.

(** What [max_flow] gives. *)
Inductive outcome (F V : Type) : Type :=
| Maximum (f : F) (cut : list V)
| Stopped (f : F)
| Rejected.
Arguments Maximum {F V}.
Arguments Stopped {F V}.
Arguments Rejected {F V}.

(** Whether [max_flow] or [dinitz] finished: it found a maximum flow, or
    rejected its arguments, rather than run out of [fuel]. *)
Definition finished {F V : Type} (r : outcome F V) : Prop :=
  match r with Stopped _ => False | _ => True end.

(** ** A network *)

(** What the proofs need of the vertices [vs], their successors [succs] and
    the weights [wt] of the edges: each vertex once; the successors of a
    vertex each once, and each a vertex; and a weight only on an edge. The
    view of a graph gives all four ([FlowLaws.Hnet], Flow.v). *)
Record net_ok {V W : Type} (vs : list V) (succs : V -> list V) (wt : V -> V -> option W) : Prop := {
  net_nodup : NoDup vs;
  net_succs_nodup : forall u, In u vs -> NoDup (succs u);
  net_closed : forall u v, In u vs -> In v (succs u) -> In v vs;
  net_weights : forall u v w, wt u v = Some w -> In u vs /\ In v (succs u) }.
Arguments net_nodup {V W vs succs wt}.
Arguments net_succs_nodup {V W vs succs wt}.
Arguments net_closed {V W vs succs wt}.
Arguments net_weights {V W vs succs wt}.

(** ** What a traversal must give *)

(** A graph by its successors: each once, among the vertices [vs]. *)
Definition rgraph_ok {V : Type} (vs : list V) (r : V -> list V) : Prop :=
  forall u, In u vs -> NoDup (r u) /\ forall v, In v (r u) -> In v vs.

#[local] Set Elimination Schemes.
(** What can be reached from [s] along [r]. *)
Inductive rreach {V : Type} (r : V -> list V) (s : V) : V -> Prop :=
| rr_start : rreach r s s
| rr_step u v : rreach r s u -> In v (r u) -> rreach r s v.
#[local] Unset Elimination Schemes.

(** What the proofs need of a traversal ([VisitsLaws] proves it of
    [Reach.visits], for every frontier): from [s], it visits each vertex at
    most once, each with a parent visited before it that has an edge to it,
    or none if it is [s]; it visits only what can be reached from [s]; and,
    unless it visited [t], where it may stop, all of it. *)
Definition visits_ok {V : Type} (visits : list V -> (V -> list V) -> V -> V -> list (option V * V)) : Prop :=
  forall vs r s t, NoDup vs -> rgraph_ok vs r -> In s vs ->
    NoDup (map snd (visits vs r s t)) /\
    (forall l1 p v l2, visits vs r s t = l1 ++ (p, v) :: l2 ->
       match p with None => v = s | Some u => In u (map snd l1) /\ In v (r u) end) /\
    (forall v, In v (map snd (visits vs r s t)) -> rreach r s v) /\
    (~ In t (map snd (visits vs r s t)) -> forall v, rreach r s v -> In v (map snd (visits vs r s t))).

(** ** Traversals that stop at the sink *)

(** [Reach.visits vs r s t]: what [Search.visits vs r [s]] visits
    (Traversal.v), up to [t]: it stops once it has visited [t]. *)
Module Reach (S : SetSig) (F : FrontierSig).
  Module T := Traversal.Search S F.

  Definition visits (vs : list S.elt) (r : S.elt -> list S.elt) (s t : S.elt) : list T.item :=
    rev (T.fold_until vs r (fun p v l =>
           if S.mem v (S.add t S.empty) then Stop ((p, v) :: l) else Continue ((p, v) :: l)) [s] []).
End Reach.

Module Augmenting (W : PathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt).

  (** What a traversal visits, in order, each with its parent, from the
      start vertices, along the successors given (Traversal.v). *)
  Definition item : Type := (option S.elt * S.elt)%type.

  (** [same x y]: [x = y], decided by the set. *)
  Definition same (x y : S.elt) : bool := S.mem x (S.add y S.empty).

  (** ** The weights *)

  (** [zero < x] *)
  Definition pos (x : W.t) : bool := negb (W.leb x W.zero).
  Definition eqw (x y : W.t) : bool := W.leb x y && W.leb y x.
  Definition wmin (x y : W.t) : W.t := if W.leb x y then x else y.

  (** [sumw l h]: the sum of [h x] over [l]. *)
  Definition sumw (l : list S.elt) (h : S.elt -> W.t) : W.t :=
    fold_right (fun x acc => W.add (h x) acc) W.zero l.

  (** [cap wt u v]: the capacity of [u -> v], its weight; [zero] if it has
      none, or one below [zero]. *)
  Definition cap (wt : S.elt -> S.elt -> option W.t) (u v : S.elt) : W.t :=
    match wt u v with
    | Some w => if W.leb W.zero w then w else W.zero
    | None   => W.zero
    end.

  (** ** Flows *)

  Definition flow : Type := M.t (M.t W.t).

  (** [fget f u v]: the flow of [u -> v]. *)
  Definition fget (f : flow) (u v : S.elt) : W.t :=
    match M.find_opt u f with
    | Some m => match M.find_opt v m with Some x => x | None => W.zero end
    | None   => W.zero
    end.

  (** [fset f u v x]: [f], with [x] for the flow of [u -> v]. *)
  Definition fset (f : flow) (u v : S.elt) (x : W.t) : flow :=
    let m := match M.find_opt u f with Some m => m | None => M.empty end in
    M.add u (M.add v x m) f.

  (** How much more can go from [u] to [v]. *)
  Definition residual wt (f : flow) (u v : S.elt) : W.t :=
    W.add (W.sub (cap wt u v) (fget f u v)) (fget f v u).

  (** [push f (u, v) d]: send [d] from [u] to [v]: back along [v -> u] as
      far as it goes, the rest along [u -> v]. *)
  Definition push (f : flow) (e : S.elt * S.elt) (d : W.t) : flow :=
    let '(u, v) := e in
    let b := fget f v u in
    if W.leb d b then fset f v u (W.sub b d)
    else fset (fset f v u W.zero) u v (W.add (fget f u v) (W.sub d b)).

  (** [pairs p]: the edges of the path [p], one vertex to the next. *)
  Fixpoint pairs (p : list S.elt) : list (S.elt * S.elt) :=
    match p with
    | x :: ((y :: _) as p') => (x, y) :: pairs p'
    | _                     => []
    end.

  (** [augment f es d]: push [d] along each of [es]. *)
  Definition augment (f : flow) (es : list (S.elt * S.elt)) (d : W.t) : flow :=
    fold_left (fun f e => push f e d) es f.

  (** [bottleneck wt f es]: the least residual capacity along [es]. *)
  Definition bottleneck wt (f : flow) (es : list (S.elt * S.elt)) : W.t :=
    match es with
    | []          => W.zero
    | (u, v) :: es => fold_left (fun d e => wmin d (residual wt f (fst e) (snd e))) es (residual wt f u v)
    end.

  (** ** The residual graph *)

  Definition list_at (m : M.t (list S.elt)) (v : S.elt) : list S.elt :=
    match M.find_opt v m with Some l => l | None => [] end.

  Definition set_of (l : list S.elt) : S.t := fold_left (fun s x => S.add x s) l S.empty.

  (** [transpose vs succs]: for each vertex, those with an edge to it. *)
  Definition transpose (vs : list S.elt) (succs : S.elt -> list S.elt) : M.t (list S.elt) :=
    fold_left (fun m u => fold_left (fun m v => M.add v (u :: list_at m v) m) (succs u) m) vs M.empty.

  (** [neighbours vs succs pm]: for each vertex, those it has an edge to or
      from, each once: its successors, then its predecessors ([pm]) that are
      not successors too. *)
  Definition neighbours (vs : list S.elt) (succs : S.elt -> list S.elt) (pm : M.t (list S.elt))
    : M.t (list S.elt) :=
    fold_left (fun m u =>
      let su := set_of (succs u) in
      M.add u (succs u ++ filter (fun v => negb (S.mem v su)) (list_at pm u)) m) vs M.empty.

  (** The successors of [u] in the residual graph. *)
  Definition rsuccs wt (nb : M.t (list S.elt)) (f : flow) (u : S.elt) : list S.elt :=
    filter (fun v => pos (residual wt f u v)) (list_at nb u).

  (** ** One round *)

  (** [trail vr cur acc]: the path to [cur], from the visits [vr], newest
      first: the parent of [cur] was visited before it, so it comes after
      it in [vr]. [acc] is the path from [cur] on. *)
  Fixpoint trail (vr : list item) (cur : S.elt) (acc : list S.elt) : list S.elt :=
    match vr with
    | []          => acc
    | (p, v) :: vr =>
      if same v cur then
        match p with
        | Some u => trail vr u (u :: acc)
        | None   => acc
        end
      else trail vr cur acc
    end.

  (** [search visits vs wt nb f s t]: traverse the residual graph from [s];
      the path to [t], if it is reached, or else the vertices reached. *)
  Definition search (visits : list S.elt -> (S.elt -> list S.elt) -> S.elt -> S.elt -> list item)
      (vs : list S.elt) wt (nb : M.t (list S.elt)) (f : flow) (s t : S.elt) : found S.elt :=
    let vis := visits vs (rsuccs wt nb f) s t in
    if existsb (fun x => same (snd x) t) vis then Path (trail (rev vis) t [t])
    else Cut (map snd vis).

  (** [rounds visits vs wt nb s t fuel f]: augment [f] until no path is
      left, at most [fuel] times. *)
  Fixpoint rounds visits (vs : list S.elt) wt (nb : M.t (list S.elt)) (s t : S.elt)
      (fuel : nat) (f : flow) : outcome flow S.elt :=
    match fuel with
    | O => Stopped f
    | Datatypes.S n =>
      match search visits vs wt nb f s t with
      | Cut c  => Maximum f c
      | Path p =>
        let es := pairs p in
        rounds visits vs wt nb s t n (augment f es (bottleneck wt f es))
      end
    end.

  (** ** Dinitz's algorithm *)

  (** [level_step lv (p, v)]: [lv], with the level of [v]: [0] if it has
      no parent, one more than its parent's if it has one. *)
  Definition level_step (lv : M.t nat) (it : item) : M.t nat :=
    let '(p, v) := it in
    match p with
    | None   => M.add v O lv
    | Some u => match M.find_opt u lv with
                | Some l => M.add v (Datatypes.S l) lv
                | None   => lv
                end
    end.

  (** [levels vis]: the level of each vertex visited, from the visits of
      a breadth-first search, each after its parent. *)
  Definition levels (vis : list item) : M.t nat := fold_left level_step vis M.empty.

  (** [v] is on the level after [u]'s. *)
  Definition next_level (lv : M.t nat) (u v : S.elt) : bool :=
    match M.find_opt u lv, M.find_opt v lv with
    | Some a, Some b => Init.Nat.eqb b (Datatypes.S a)
    | _, _           => false
    end.

  (** [u -> v] is an edge of the level graph, if [v] is a neighbour of
      [u]. *)
  Definition usable (lv : M.t nat) wt (f : flow) (u v : S.elt) : bool :=
    next_level lv u v && pos (residual wt f u v).

  (** The neighbours of [u] that may still lead to the sink: all of them
      at first, fewer as the search finds that some do not. *)
  Definition current (rest : M.t (list S.elt)) (nb : M.t (list S.elt)) (u : S.elt) : list S.elt :=
    match M.find_opt u rest with
    | Some cs => cs
    | None    => list_at nb u
    end.

  (** [scan go ok u cs rest]: try the neighbours [cs] of [u], in turn, that
      [ok] allows, with [go], which searches on from each. The first to find
      a path stays first in what [rest] keeps for [u], so that the next
      search tries it again; those before it are dropped, and all of them
      if none finds one. *)
  Fixpoint scan (go : S.elt -> M.t (list S.elt) -> M.t (list S.elt) * option (list S.elt))
      (ok : S.elt -> bool) (u : S.elt) (cs : list S.elt) (rest : M.t (list S.elt))
      : M.t (list S.elt) * option (list S.elt) :=
    match cs with
    | []       => (M.add u [] rest, None)
    | v :: cs' =>
      if ok v then
        match go v rest with
        | (rest', Some p) => (M.add u cs rest', Some (u :: p))
        | (rest', None)   => scan go ok u cs' rest'
        end
      else scan go ok u cs' rest
    end.

  (** [dfs wt nb lv f t fuel u rest]: a path from [u] to [t] in the level
      graph, depth first, at most [fuel] edges long, and what [rest] keeps
      then. *)
  Fixpoint dfs wt (nb : M.t (list S.elt)) (lv : M.t nat) (f : flow) (t : S.elt) (fuel : nat) (u : S.elt)
      (rest : M.t (list S.elt)) : M.t (list S.elt) * option (list S.elt) :=
    if same u t then (rest, Some [t])
    else match fuel with
         | O             => (rest, None)
         | Datatypes.S n => scan (dfs wt nb lv f t n) (usable lv wt f u) u (current rest nb u) rest
         end.

  (** [block wt nb lv depth s t fuel f rest]: augment [f] along the paths of
      the level graph, at most [fuel] of them, until there is none: then
      [(f', true)]; [(f', false)] if [fuel] runs out first. *)
  Fixpoint block wt (nb : M.t (list S.elt)) (lv : M.t nat) (depth : nat) (s t : S.elt) (fuel : nat) (f : flow)
      (rest : M.t (list S.elt)) : flow * bool :=
    match fuel with
    | O             => (f, false)
    | Datatypes.S n =>
      match dfs wt nb lv f t depth s rest with
      | (_, None)       => (f, true)
      | (rest', Some p) =>
        let es := pairs p in
        block wt nb lv depth s t n (augment f es (bottleneck wt f es)) rest'
      end
    end.

  (** [phases visits vs wt nb na s t fuel f]: at most [fuel] phases of
      Dinitz's algorithm, each of at most [na + 1] paths. *)
  Fixpoint phases (visits : list S.elt -> (S.elt -> list S.elt) -> S.elt -> S.elt -> list item)
      (vs : list S.elt) wt (nb : M.t (list S.elt)) (na : nat) (s t : S.elt) (fuel : nat) (f : flow)
      : outcome flow S.elt :=
    match fuel with
    | O             => Stopped f
    | Datatypes.S n =>
      let vis := visits vs (rsuccs wt nb f) s t in
      if existsb (fun x => same (snd x) t) vis then
        match block wt nb (levels vis) (length vs) s t (Datatypes.S na) f M.empty with
        | (f', true)  => phases visits vs wt nb na s t n f'
        | (f', false) => Stopped f'
        end
      else Maximum f (map snd vis)
    end.

  (** ** Checking a flow to start from *)

  (** Every flow in [f] is at least [zero] and at most its capacity, and at
      every vertex but [s] and [t] what comes in goes out. *)
  Definition feasibleb (vs : list S.elt) (succs : S.elt -> list S.elt) (pm : M.t (list S.elt))
      wt (s t : S.elt) (f : flow) : bool :=
    forallb (fun um =>
      forallb (fun vx => W.leb W.zero (snd vx) && W.leb (snd vx) (cap wt (fst um) (fst vx)))
        (M.bindings (snd um))) (M.bindings f)
    && forallb (fun v =>
         same v s || same v t
         || eqw (sumw (succs v) (fget f v)) (sumw (list_at pm v) (fun u => fget f u v))) vs.

  (** [value succs pm f s]: what leaves [s], less what comes back. *)
  Definition value (succs : S.elt -> list S.elt) (pm : M.t (list S.elt)) (f : flow) (s : S.elt) : W.t :=
    W.sub (sumw (succs s) (fget f s)) (sumw (list_at pm s) (fun u => fget f u s)).

  (** [max_flow visits vs succs wt s t f fuel]: a maximum flow from [s] to
      [t], from the flow [f], by at most [fuel] augmenting paths that
      [visits] finds. *)
  Definition max_flow visits (vs : list S.elt) (succs : S.elt -> list S.elt) wt (s t : S.elt)
      (f : flow) (fuel : nat) : outcome flow S.elt :=
    let pm := transpose vs succs in
    let vset := set_of vs in
    if same s t || negb (S.mem s vset) || negb (S.mem t vset) || negb (feasibleb vs succs pm wt s t f)
    then Rejected
    else rounds visits vs wt (neighbours vs succs pm) s t fuel f.

  (** [dinitz visits vs succs wt s t f fuel]: the same, by Dinitz's
      algorithm, at most [fuel] phases, with [visits] a breadth-first
      search. *)
  Definition dinitz visits (vs : list S.elt) (succs : S.elt -> list S.elt) wt (s t : S.elt)
      (f : flow) (fuel : nat) : outcome flow S.elt :=
    let pm := transpose vs succs in
    let vset := set_of vs in
    let nb := neighbours vs succs pm in
    if same s t || negb (S.mem s vset) || negb (S.mem t vset) || negb (feasibleb vs succs pm wt s t f)
    then Rejected
    else phases visits vs wt nb (length (flat_map (list_at nb) vs)) s t fuel f.
End Augmenting.

(** ** It is right *)

Module AugmentingLaws (W : LawfulPathGroupSig) (S : SetSig) (M : MapSig with Definition key := S.elt).
  Include Augmenting W S M.
  Module N := Network W.
  Module SF := SetFacts S.

  Local Notation "x <=w y" := (W.leb x y = true) (at level 70, no associativity).

  (** *** The tests *)

  Lemma same_spec x y : same x y = true <-> x = y.
  Proof. apply SF.mem_single. Qed.

  Lemma same_refl x : same x x = true.
  Proof. apply same_spec. reflexivity. Qed.

  Lemma same_false x y : same x y = false <-> x <> y.
  Proof. rewrite <- not_true_iff_false, same_spec. tauto. Qed.

  Lemma pos_spec x : pos x = true <-> ~ x <=w W.zero.
  Proof. unfold pos. rewrite negb_true_iff, <- not_true_iff_false. tauto. Qed.

  Lemma pos_nonneg x : pos x = true -> W.zero <=w x.
  Proof. intro H. apply pos_spec in H. destruct (W.leb_total x W.zero); [contradiction | assumption]. Qed.

  Lemma not_pos x : pos x = false -> x <=w W.zero.
  Proof. unfold pos. rewrite negb_false_iff. auto. Qed.

  Lemma eqw_spec x y : eqw x y = true <-> x = y.
  Proof.
    unfold eqw. rewrite andb_true_iff.
    split; [intros [H1 H2]; apply W.leb_antisym; assumption | intros ->; split; apply N.GF.leb_refl].
  Qed.

  Lemma leb_false x y : W.leb x y = false -> y <=w x.
  Proof. intro E. destruct (W.leb_total x y); [congruence | assumption]. Qed.

  Lemma wmin_l x y : wmin x y <=w x.
  Proof. unfold wmin. destruct (W.leb x y) eqn:E; [apply N.GF.leb_refl | exact (leb_false _ _ E)]. Qed.

  Lemma wmin_r x y : wmin x y <=w y.
  Proof. unfold wmin. destruct (W.leb x y) eqn:E; [exact E | apply N.GF.leb_refl]. Qed.

  Lemma wmin_pos x y : pos x = true -> pos y = true -> pos (wmin x y) = true.
  Proof. unfold wmin. destruct (W.leb x y); auto. Qed.

  (** *** Flows *)

  Lemma fget_fset f u v x a b :
    fget (fset f u v x) a b = if same a u && same b v then x else fget f a b.
  Proof.
    unfold fget, fset. destruct (SF.eq_dec a u) as [-> | Hau].
    - rewrite M.find_add_eq, same_refl. cbn [andb]. destruct (SF.eq_dec b v) as [-> | Hbv].
      + rewrite M.find_add_eq, same_refl. reflexivity.
      + rewrite (M.find_add_neq _ b v) by exact Hbv. apply same_false in Hbv. rewrite Hbv.
        destruct (M.find_opt u f); [reflexivity | rewrite M.find_empty; reflexivity].
    - rewrite (M.find_add_neq _ a u) by exact Hau. apply same_false in Hau. rewrite Hau. reflexivity.
  Qed.

  Lemma fget_fset_eq f u v x : fget (fset f u v x) u v = x.
  Proof. rewrite fget_fset, !same_refl. reflexivity. Qed.

  Lemma fget_fset_neq f u v x a b : ~ (a = u /\ b = v) -> fget (fset f u v x) a b = fget f a b.
  Proof.
    intro H. rewrite fget_fset. destruct (same a u) eqn:E1, (same b v) eqn:E2; cbn; try reflexivity.
    apply same_spec in E1, E2. tauto.
  Qed.

  (** *** Lists of vertices *)

  Lemma set_of_gen l s x : S.mem x (fold_left (fun s y => S.add y s) l s) = true <-> In x l \/ S.mem x s = true.
  Proof.
    revert s. induction l as [| y l IH]; intro s; cbn; [tauto |].
    rewrite IH, SF.mem_add_iff. intuition.
  Qed.

  Lemma set_of_spec l x : S.mem x (set_of l) = true <-> In x l.
  Proof. unfold set_of. rewrite set_of_gen, S.mem_empty. intuition discriminate. Qed.

  Lemma list_at_empty y : list_at M.empty y = [].
  Proof. unfold list_at. rewrite M.find_empty. reflexivity. Qed.

  Lemma list_at_add m v l y : list_at (M.add v l m) y = if same y v then l else list_at m y.
  Proof.
    unfold list_at. destruct (SF.eq_dec y v) as [-> | Hne].
    - rewrite M.find_add_eq, same_refl. reflexivity.
    - rewrite (M.find_add_neq _ y v) by exact Hne. apply same_false in Hne. rewrite Hne. reflexivity.
  Qed.

  (** **** The edges the other way *)

  Definition arc (u : S.elt) (m : M.t (list S.elt)) (v : S.elt) : M.t (list S.elt) :=
    M.add v (u :: list_at m v) m.

  Lemma arc_in u ws m y x :
    In x (list_at (fold_left (arc u) ws m) y) <-> (In y ws /\ x = u) \/ In x (list_at m y).
  Proof.
    revert m. induction ws as [| v ws IH]; intro m; cbn; [tauto |].
    rewrite IH. unfold arc. rewrite list_at_add. destruct (same y v) eqn:E.
    - apply same_spec in E. subst v. cbn. intuition.
    - apply same_false in E. intuition congruence.
  Qed.

  Lemma arc_nodup u ws m :
    NoDup ws -> (forall y, In y ws -> ~ In u (list_at m y)) -> (forall y, NoDup (list_at m y)) ->
    forall y, NoDup (list_at (fold_left (arc u) ws m) y).
  Proof.
    revert m. induction ws as [| v ws IH]; intros m Hws Hu Hm; cbn; [exact Hm |].
    inversion Hws as [| ? ? Hv Hws']; subst. apply IH; [exact Hws' | |].
    - intros y Hy. unfold arc. rewrite list_at_add. destruct (same y v) eqn:E.
      + apply same_spec in E. subst. contradiction.
      + apply Hu. right. exact Hy.
    - intro y. unfold arc. rewrite list_at_add. destruct (same y v) eqn:E; [| apply Hm].
      apply same_spec in E. subst. constructor; [apply Hu; left; reflexivity | apply Hm].
  Qed.

  Definition tr_step (succs : S.elt -> list S.elt) (m : M.t (list S.elt)) (u : S.elt) :=
    fold_left (arc u) (succs u) m.

  Lemma transpose_unfold vs succs : transpose vs succs = fold_left (tr_step succs) vs M.empty.
  Proof. reflexivity. Qed.

  Lemma tr_in succs vs m y x :
    In x (list_at (fold_left (tr_step succs) vs m) y) <-> (In x vs /\ In y (succs x)) \/ In x (list_at m y).
  Proof.
    revert m. induction vs as [| u vs IH]; intro m; cbn; [tauto |].
    rewrite IH. unfold tr_step. rewrite arc_in. intuition congruence.
  Qed.

  Lemma tr_nodup succs vs m :
    NoDup vs -> (forall u, In u vs -> NoDup (succs u)) -> (forall y, NoDup (list_at m y)) ->
    (forall y x, In x (list_at m y) -> ~ In x vs) ->
    forall y, NoDup (list_at (fold_left (tr_step succs) vs m) y).
  Proof.
    revert m. induction vs as [| u vs IH]; intros m Hvs Hs Hm Hout; cbn; [exact Hm |].
    inversion Hvs as [| ? ? Hu Hvs']; subst. apply IH.
    - exact Hvs'.
    - intros w Hw. apply Hs. right. exact Hw.
    - apply arc_nodup; [apply Hs; left; reflexivity | | exact Hm].
      intros y _ Hin. exact (Hout y u Hin (or_introl eq_refl)).
    - intros y x Hx. unfold tr_step in Hx. apply arc_in in Hx as [[_ ->] | Hx]; [exact Hu |].
      intro Hxv. exact (Hout y x Hx (or_intror Hxv)).
  Qed.

  Lemma transpose_in vs succs y x : In x (list_at (transpose vs succs) y) <-> In x vs /\ In y (succs x).
  Proof. rewrite transpose_unfold, tr_in, list_at_empty. cbn. tauto. Qed.

  Lemma transpose_nodup vs succs :
    NoDup vs -> (forall u, In u vs -> NoDup (succs u)) -> forall y, NoDup (list_at (transpose vs succs) y).
  Proof.
    intros Hvs Hs. rewrite transpose_unfold. apply tr_nodup; [exact Hvs | exact Hs | |].
    - intro y. rewrite list_at_empty. constructor.
    - intros y x. rewrite list_at_empty. intros [].
  Qed.

  (** **** Neighbours *)

  Definition nb_entry (succs : S.elt -> list S.elt) (pm : M.t (list S.elt)) (u : S.elt) : list S.elt :=
    succs u ++ filter (fun v => negb (S.mem v (set_of (succs u)))) (list_at pm u).

  Lemma nb_gen succs pm vs m y :
    list_at (fold_left (fun m u => M.add u (nb_entry succs pm u) m) vs m) y =
    if existsb (fun u => same y u) vs then nb_entry succs pm y else list_at m y.
  Proof.
    revert m. induction vs as [| u vs IH]; intro m; cbn; [reflexivity |].
    rewrite IH, list_at_add. destruct (same y u) eqn:E; cbn.
    - apply same_spec in E. subst.
      match goal with |- context [existsb ?h vs] => destruct (existsb h vs) end; reflexivity.
    - reflexivity.
  Qed.

  Lemma neighbours_at vs succs pm u :
    In u vs -> list_at (neighbours vs succs pm) u = nb_entry succs pm u.
  Proof.
    intro Hu.
    assert (E : neighbours vs succs pm = fold_left (fun m u => M.add u (nb_entry succs pm u) m) vs M.empty)
      by reflexivity.
    rewrite E, nb_gen. replace (existsb (fun x => same u x) vs) with true; [reflexivity |].
    symmetry. apply existsb_exists. exists u. split; [exact Hu | apply same_refl].
  Qed.
  (** *** The group, a little more *)

  Lemma neg_neg x : N.neg (N.neg x) = x.
  Proof.
    apply (N.GF.add_cancel _ _ (N.neg x)). rewrite N.neg_add_l, W.add_comm, N.neg_add_l. reflexivity.
  Qed.

  Lemma sub_sub x y z : W.sub x (W.sub y z) = W.add (W.sub x y) z.
  Proof. rewrite !N.sub_neg, N.neg_add, neg_neg, W.add_assoc. reflexivity. Qed.

  Lemma add_sub_swap x d b : W.add x (W.sub d b) = W.add (W.sub x b) d.
  Proof.
    rewrite !N.sub_neg, <- !W.add_assoc. f_equal. apply W.add_comm.
  Qed.

  Lemma neg_net a b d : N.neg (W.add (W.sub a b) d) = W.sub (W.sub b a) d.
  Proof.
    rewrite !N.sub_neg, !N.neg_add, neg_neg. f_equal. apply W.add_comm.
  Qed.

  Lemma sub_swap a b : W.sub b a = N.neg (W.sub a b).
  Proof. rewrite !N.sub_neg, N.neg_add, neg_neg. apply W.add_comm. Qed.

  Lemma le_sub_r x y z : x <=w y -> W.sub x z <=w W.sub y z.
  Proof. intro H. apply (W.add_leb_cancel _ _ z). rewrite !W.sub_add. exact H. Qed.


  (** *** The path back from the sink *)

  (** Consecutive vertices of [q] are joined in [r]. *)
  Definition linked (r : S.elt -> list S.elt) (q : list S.elt) : Prop :=
    forall a b, In (a, b) (pairs q) -> In b (r a).

  Lemma linked_cons r a b q : In b (r a) -> linked r (b :: q) -> linked r (a :: b :: q).
  Proof. intros Hab Hq x y [E | H]; [injection E as <- <-; exact Hab | exact (Hq x y H)]. Qed.

  Lemma nodup_app_l (l1 l2 : list S.elt) x : NoDup (l1 ++ l2) -> In x l1 -> ~ In x l2.
  Proof.
    induction l1 as [| a l IH]; cbn; [intros _ [] |].
    intros Hnd Hx HB. apply NoDup_cons_iff in Hnd as [Ha Hnd']. destruct Hx as [<- | Hx].
    - apply Ha, in_or_app. right. exact HB.
    - exact (IH Hnd' Hx HB).
  Qed.

  Lemma nodup_snd_app (A B : list item) x :
    NoDup (map snd (A ++ B)) -> In x (map snd A) -> ~ In x (map snd B).
  Proof. rewrite map_app. apply nodup_app_l. Qed.

  Section Trail.
    Variables (vis : list item) (r : S.elt -> list S.elt) (s : S.elt).
    Hypotheses (Hnd : NoDup (map snd vis))
      (Hpar : forall l1 p v l2, vis = l1 ++ (p, v) :: l2 ->
         match p with None => v = s | Some u => In u (map snd l1) /\ In v (r u) end).

    Lemma trail_gen l : forall post cur rest,
      vis = rev l ++ post -> In cur (map snd (rev l)) -> (forall x, In x rest -> In x (map snd post)) ->
      NoDup (cur :: rest) -> linked r (cur :: rest) ->
      hd cur (trail l cur (cur :: rest)) = s /\ NoDup (trail l cur (cur :: rest)) /\
      linked r (trail l cur (cur :: rest)) /\ exists q', trail l cur (cur :: rest) = q' ++ cur :: rest.
    Proof.
      induction l as [| [p v] l IH]; intros post cur rest Evis Hcur Hrest Hndq Hlk; [destruct Hcur |].
      cbn [rev] in Evis, Hcur. rewrite <- app_assoc in Evis. cbn [app] in Evis.
      cbn [trail]. destruct (same v cur) eqn:E.
      - apply same_spec in E. subst v. pose proof (Hpar _ _ _ _ Evis) as Hp. destruct p as [u |].
        + destruct Hp as [Hu Hcu].
          assert (Hu' : ~ In u (cur :: rest)).
          { intros Hin. rewrite Evis in Hnd. apply (nodup_snd_app _ _ u Hnd Hu).
            destruct Hin as [<- | Hin]; [left; reflexivity | right; exact (Hrest u Hin)]. }
          destruct (IH ((Some u, cur) :: post) u (cur :: rest)) as (H1 & H2 & H3 & q' & Eq).
          * exact Evis.
          * exact Hu.
          * intros x [<- | Hx]; [left; reflexivity | right; exact (Hrest x Hx)].
          * constructor; [exact Hu' | exact Hndq].
          * apply linked_cons; [exact Hcu | exact Hlk].
          * split; [rewrite Eq in H1 |- *; destruct q'; exact H1 |]. split; [exact H2 |]. split; [exact H3 |].
            exists (q' ++ [u]). rewrite Eq, <- app_assoc. reflexivity.
        + subst cur. split; [reflexivity |]. split; [exact Hndq |]. split; [exact Hlk |].
          exists []. reflexivity.
      - apply same_false in E. apply IH with ((p, v) :: post).
        + exact Evis.
        + rewrite map_app, in_app_iff in Hcur. destruct Hcur as [Hc | [Hc | []]]; [exact Hc |].
          cbn in Hc. congruence.
        + intros x Hx. right. exact (Hrest x Hx).
        + exact Hndq.
        + exact Hlk.
    Qed.

    Lemma trail_spec t : In t (map snd vis) ->
      let q := trail (rev vis) t [t] in
      hd t q = s /\ last q t = t /\ NoDup q /\ linked r q.
    Proof.
      intros Ht q. destruct (trail_gen (rev vis) [] t []) as (H1 & H2 & H3 & q' & Eq).
      - rewrite rev_involutive, app_nil_r. reflexivity.
      - rewrite rev_involutive. exact Ht.
      - intros x [].
      - constructor; [intros [] | constructor].
      - intros a b [].
      - subst q. split; [exact H1 |]. split; [rewrite Eq; apply last_last |]. split; assumption.
    Qed.
  End Trail.

  (** *** The network *)

  Section Net.
    Variables (vs : list S.elt) (succs : S.elt -> list S.elt) (wt : S.elt -> S.elt -> option W.t).
    Hypothesis Hnet : net_ok vs succs wt.
    (* its four parts, by the names the proofs use *)
    Let Hvs  := net_nodup Hnet.
    Let Hsnd := net_succs_nodup Hnet.
    Let Hcl  := net_closed Hnet.
    Let Hwt  := net_weights Hnet.

    Local Notation c := (cap wt).
    Local Notation pm := (transpose vs succs).
    Local Notation nb := (neighbours vs succs pm).

    Lemma cap_nonneg u v : W.zero <=w c u v.
    Proof.
      unfold cap. destruct (wt u v) as [w |]; [| apply N.GF.leb_refl].
      destruct (W.leb W.zero w) eqn:E; [exact E | apply N.GF.leb_refl].
    Qed.

    Lemma cap_off u v : ~ (In u vs /\ In v (succs u)) -> c u v = W.zero.
    Proof.
      intro H. unfold cap. destruct (wt u v) as [w |] eqn:E; [| reflexivity]. destruct (H (Hwt _ _ _ E)).
    Qed.

    (** Every flow at least [zero] and at most its capacity. *)
    Definition within (f : flow) : Prop := forall u v, W.zero <=w fget f u v /\ fget f u v <=w c u v.

    Lemma within_off f u v : within f -> ~ (In u vs /\ In v (succs u)) -> fget f u v = W.zero.
    Proof.
      intros Hf H. destruct (Hf u v) as [H1 H2]. rewrite (cap_off u v H) in H2.
      apply W.leb_antisym; assumption.
    Qed.

    Lemma nb_in u v : In u vs -> In v (list_at nb u) <-> In v (succs u) \/ (In v vs /\ In u (succs v)).
    Proof.
      intro Hu. rewrite (neighbours_at vs succs pm u Hu). unfold nb_entry.
      rewrite in_app_iff, filter_In, transpose_in, negb_true_iff, <- not_true_iff_false, set_of_spec.
      split; [intros [H | [H1 H2]]; [left; exact H | right; exact H1] |].
      intros [H | H]; [left; exact H |].
      destruct (in_dec SF.eq_dec v (succs u)) as [Hin | Hnin]; [left; exact Hin | right; split; assumption].
    Qed.

    Lemma nb_nodup u : In u vs -> NoDup (list_at nb u).
    Proof.
      intro Hu. rewrite (neighbours_at vs succs pm u Hu). unfold nb_entry.
      apply NoDup_app; [exact (Hsnd u Hu) | apply NoDup_filter, transpose_nodup; assumption |].
      intros v Hv Hv'. apply filter_In in Hv' as [_ E]. apply negb_true_iff in E.
      rewrite <- not_true_iff_false, set_of_spec in E. contradiction.
    Qed.

    Lemma nb_vertices u v : In u vs -> In v (list_at nb u) -> In v vs.
    Proof. intros Hu Hv. apply (nb_in u v Hu) in Hv as [H | [H _]]; [exact (Hcl u v Hu H) | exact H]. Qed.

    (** No residual capacity between vertices that no edge joins. *)
    Lemma residual_off f u v : within f -> In u vs -> ~ In v (list_at nb u) -> residual wt f u v = W.zero.
    Proof.
      intros Hf Hu Hv. unfold residual.
      assert (H1 : ~ (In u vs /\ In v (succs u))) by (intros [_ H]; apply Hv, (nb_in u v Hu); left; exact H).
      assert (H2 : ~ (In v vs /\ In u (succs v))) by (intros H; apply Hv, (nb_in u v Hu); right; exact H).
      rewrite (cap_off u v H1), (within_off f u v Hf H1), (within_off f v u Hf H2), N.GF.sub_self, W.add_0_l.
      reflexivity.
    Qed.

    (** *** Pushing *)

    Lemma push_other f u v d a b :
      ~ (a = u /\ b = v) -> ~ (a = v /\ b = u) -> fget (push f (u, v) d) a b = fget f a b.
    Proof.
      intros H1 H2. unfold push.
      destruct (W.leb d (fget f v u)); rewrite ?fget_fset_neq by tauto; reflexivity.
    Qed.

    Lemma push_net f u v d : u <> v ->
      W.sub (fget (push f (u, v) d) u v) (fget (push f (u, v) d) v u) = W.add (W.sub (fget f u v) (fget f v u)) d.
    Proof.
      intro Huv. assert (Hne : ~ (u = v /\ v = u)) by tauto. unfold push.
      destruct (W.leb d (fget f v u)) eqn:E.
      - rewrite fget_fset_eq, (fget_fset_neq _ v u _ u v Hne). apply sub_sub.
      - rewrite fget_fset_eq, (fget_fset_neq _ u v _ v u) by tauto. rewrite fget_fset_eq, N.sub_0_r.
        apply add_sub_swap.
    Qed.

    Lemma push_within f u v d :
      within f -> u <> v -> W.zero <=w d -> d <=w residual wt f u v -> within (push f (u, v) d).
    Proof.
      intros Hf Huv Hd Hr a b.
      destruct (SF.eq_dec a u) as [-> | Hau]; [destruct (SF.eq_dec b v) as [-> | Hbv] |].
      - (* u -> v *)
        unfold push. destruct (W.leb d (fget f v u)) eqn:E.
        + rewrite fget_fset_neq by tauto. apply Hf.
        + rewrite fget_fset_eq. apply leb_false in E. split.
          * rewrite <- (W.add_0_l W.zero). apply N.le_add; [apply Hf | apply N.sub_nonneg; exact E].
          * unfold residual in Hr. apply (le_sub_r _ _ (fget f v u)) in Hr. rewrite N.add_sub in Hr.
            apply W.leb_trans with (W.add (fget f u v) (W.sub (c u v) (fget f u v))).
            -- apply N.le_add; [apply N.GF.leb_refl | exact Hr].
            -- rewrite W.add_comm, W.sub_add. apply N.GF.leb_refl.
      - rewrite push_other by (intros [? ?]; congruence). apply Hf.
      - destruct (SF.eq_dec a v) as [-> | Hav]; [| rewrite push_other by tauto; apply Hf].
        destruct (SF.eq_dec b u) as [-> | Hbu]; [| rewrite push_other by tauto; apply Hf].
        (* v -> u *)
        unfold push. destruct (W.leb d (fget f v u)) eqn:E.
        + rewrite fget_fset_eq. split; [exact (N.sub_nonneg _ _ E) |].
          apply W.leb_trans with (fget f v u); [exact (N.sub_le _ _ Hd) | apply Hf].
        + rewrite (fget_fset_neq _ u v) by tauto. rewrite fget_fset_eq.
          split; [apply N.GF.leb_refl | apply cap_nonneg].
    Qed.

    (** What leaves [w], less what comes in. *)
    Definition excess (f : flow) (w : S.elt) : W.t :=
      W.sub (N.outflow vs (fget f) w) (N.inflow vs (fget f) w).

    Lemma excess_sum f w : excess f w = N.sum vs (fun x => W.sub (fget f w x) (fget f x w)).
    Proof. unfold excess, N.outflow, N.inflow. rewrite N.sum_sub. reflexivity. Qed.

    Definition bump (d : W.t) (z w : S.elt) : W.t := if same w z then d else W.zero.

    Lemma sum_bump d z : In z vs -> N.sum vs (fun x => bump d z x) = d.
    Proof.
      intro Hz. rewrite (N.sum_single vs _ z Hvs Hz); [unfold bump; rewrite same_refl; reflexivity |].
      intros x _ Hx. unfold bump. apply same_false in Hx. rewrite Hx. reflexivity.
    Qed.

    Lemma push_term f u v d w x : u <> v ->
      W.sub (fget (push f (u, v) d) w x) (fget (push f (u, v) d) x w) =
      W.sub (W.add (W.sub (fget f w x) (fget f x w)) (if same w u && same x v then d else W.zero))
            (if same w v && same x u then d else W.zero).
    Proof.
      intro Huv.
      destruct (SF.eq_dec w u) as [-> | Hwu]; [destruct (SF.eq_dec x v) as [-> | Hxv] |].
      - rewrite push_net by exact Huv. rewrite !same_refl.
        assert (E : same u v = false) by (apply same_false; exact Huv). rewrite E. cbn.
        rewrite N.sub_0_r. reflexivity.
      - rewrite !push_other by (intros [? ?]; congruence).
        assert (E : same x v = false) by (apply same_false; exact Hxv). rewrite E.
        assert (E' : same u v = false) by (apply same_false; exact Huv). rewrite E', ?same_refl. cbn.
        rewrite W.add_0_r, N.sub_0_r. reflexivity.
      - destruct (SF.eq_dec w v) as [-> | Hwv]; [destruct (SF.eq_dec x u) as [-> | Hxu] |].
        + rewrite (sub_swap (fget (push f (u, v) d) u v)), push_net by exact Huv.
          rewrite !same_refl. assert (E : same v u = false) by (apply same_false; congruence).
          rewrite E. cbn. rewrite W.add_0_r, neg_net. reflexivity.
        + rewrite !push_other by (intros [? ?]; congruence).
          assert (E : same x u = false) by (apply same_false; exact Hxu). rewrite E.
          assert (E' : same v u = false) by (apply same_false; congruence). rewrite E', ?same_refl. cbn.
          rewrite W.add_0_r, N.sub_0_r. reflexivity.
        + rewrite !push_other by (intros [? ?]; congruence).
          assert (E : same w u = false) by (apply same_false; exact Hwu).
          assert (E' : same w v = false) by (apply same_false; exact Hwv). rewrite E, E', ?same_refl, ?andb_false_r. cbn.
          rewrite W.add_0_r, N.sub_0_r. reflexivity.
    Qed.

    Lemma sum_if_pair d (b : bool) z : In z vs ->
      N.sum vs (fun x => if b && same x z then d else W.zero) = if b then d else W.zero.
    Proof.
      intro Hz. destruct b; cbn; [exact (sum_bump d z Hz) |]. apply N.sum_zero. reflexivity.
    Qed.

    Lemma push_excess f u v d w : u <> v -> In u vs -> In v vs ->
      excess (push f (u, v) d) w = W.sub (W.add (excess f w) (bump d u w)) (bump d v w).
    Proof.
      intros Huv Hu Hv. rewrite !excess_sum.
      rewrite (N.sum_ext vs _ _ (fun x _ => push_term f u v d w x Huv)).
      rewrite N.sum_sub, N.sum_add, (sum_if_pair d (same w u) v Hv), (sum_if_pair d (same w v) u Hu).
      reflexivity.
    Qed.

    (** *** Augmenting along a path *)

    Lemma pairs_in l a b : In (a, b) (pairs l) -> In a l /\ In b l.
    Proof.
      induction l as [| x l IH]; cbn; [intros [] |]. destruct l as [| y l]; [intros [] |].
      intros [E | H]; [injection E as <- <-; cbn; tauto |]. apply IH in H. cbn in H |- *. tauto.
    Qed.

    Lemma augment_cons f x y l d : augment f (pairs (x :: y :: l)) d = augment (push f (x, y) d) (pairs (y :: l)) d.
    Proof. reflexivity. Qed.

    Lemma augment_excess p f d w : p <> [] -> NoDup p -> (forall x, In x p -> In x vs) ->
      excess (augment f (pairs p) d) w = W.sub (W.add (excess f w) (bump d (hd w p) w)) (bump d (last p w) w).
    Proof.
      revert f. induction p as [| x p IH]; intros f Hp Hnd Hin; [contradiction |].
      destruct p as [| y p].
      - cbn. rewrite N.add_sub. reflexivity.
      - inversion Hnd as [| ? ? Hx Hnd']; subst.
        rewrite augment_cons, IH; [| discriminate | exact Hnd' | intros z Hz; apply Hin; right; exact Hz].
        rewrite push_excess; [| intros ->; apply Hx; left; reflexivity | apply Hin; left; reflexivity |
                                apply Hin; right; left; reflexivity].
        cbn [hd]. change (last (x :: y :: p) w) with (last (y :: p) w). rewrite W.sub_add. reflexivity.
    Qed.

    Lemma push_residual f u v d a b :
      ~ (a = u /\ b = v) -> ~ (a = v /\ b = u) -> residual wt (push f (u, v) d) a b = residual wt f a b.
    Proof.
      intros H1 H2. unfold residual. rewrite !push_other by tauto. reflexivity.
    Qed.

    Lemma augment_within p f d : within f -> NoDup p -> W.zero <=w d ->
      (forall e, In e (pairs p) -> d <=w residual wt f (fst e) (snd e)) -> within (augment f (pairs p) d).
    Proof.
      revert f. induction p as [| x p IH]; intros f Hf Hnd Hd Hr; [exact Hf |].
      destruct p as [| y p]; [exact Hf |].
      inversion Hnd as [| ? ? Hx Hnd']; subst. rewrite augment_cons.
      apply IH; [| exact Hnd' | exact Hd |].
      - apply push_within; [exact Hf | intros ->; apply Hx; left; reflexivity | exact Hd |].
        apply (Hr (x, y)). left. reflexivity.
      - intros [a b] He. cbn [fst snd]. apply pairs_in in He as Hab. destruct Hab as [Ha Hb].
        rewrite push_residual.
        + exact (Hr (a, b) (or_intror He)).
        + intros [-> ->]. contradiction.
        + intros [-> ->]. contradiction.
    Qed.

    (** *** The bottleneck *)

    Lemma fold_min_le f es d0 :
      fold_left (fun d e => wmin d (residual wt f (fst e) (snd e))) es d0 <=w d0 /\
      forall e, In e es -> fold_left (fun d e => wmin d (residual wt f (fst e) (snd e))) es d0 <=w residual wt f (fst e) (snd e).
    Proof.
      revert d0. induction es as [| e es IH]; intro d0; cbn; [split; [apply N.GF.leb_refl | intros _ []] |].
      destruct (IH (wmin d0 (residual wt f (fst e) (snd e)))) as [H1 H2]. split.
      - apply W.leb_trans with (wmin d0 (residual wt f (fst e) (snd e))); [exact H1 | apply wmin_l].
      - intros e' [<- | He]; [| exact (H2 e' He)].
        apply W.leb_trans with (wmin d0 (residual wt f (fst e) (snd e))); [exact H1 | apply wmin_r].
    Qed.

    Lemma bottleneck_le f es e : In e es -> bottleneck wt f es <=w residual wt f (fst e) (snd e).
    Proof.
      destruct es as [| [u v] es]; [intros [] |]. cbn [bottleneck].
      destruct (fold_min_le f es (residual wt f u v)) as [H1 H2].
      intros [<- | He]; [exact H1 | exact (H2 e He)].
    Qed.

    Lemma fold_min_pos f es d0 : pos d0 = true -> (forall e, In e es -> pos (residual wt f (fst e) (snd e)) = true) ->
      pos (fold_left (fun d e => wmin d (residual wt f (fst e) (snd e))) es d0) = true.
    Proof.
      revert d0. induction es as [| e es IH]; intros d0 H0 H; cbn; [exact H0 |].
      apply IH; [apply wmin_pos; [exact H0 | apply H; left; reflexivity] |].
      intros e' He'. apply H. right. exact He'.
    Qed.

    Lemma bottleneck_pos f es : es <> [] -> (forall e, In e es -> pos (residual wt f (fst e) (snd e)) = true) ->
      pos (bottleneck wt f es) = true.
    Proof.
      destruct es as [| [u v] es]; [contradiction |]. intros _ H. cbn [bottleneck].
      apply fold_min_pos; [apply (H (u, v)); left; reflexivity |]. intros e He. apply H. right. exact He.
    Qed.

    (** *** One round *)

    #[local] Instance elt_dec : DecEq S.elt := SF.eq_dec.

    Lemma rsuccs_ok f : rgraph_ok vs (rsuccs wt nb f).
    Proof.
      intros u Hu. unfold rsuccs. split; [apply NoDup_filter, nb_nodup; exact Hu |].
      intros v Hv. apply filter_In in Hv as [Hv _]. exact (nb_vertices u v Hu Hv).
    Qed.

    Lemma rreach_in r s v : rgraph_ok vs r -> In s vs -> rreach r s v -> In v vs.
    Proof. intros Hr Hs H. induction H as [| u v _ IH Hv]; [exact Hs | exact (proj2 (Hr u IH) v Hv)]. Qed.

    Lemma linked_in r q s : rgraph_ok vs r -> In s vs -> hd s q = s -> linked r q -> forall x, In x q -> In x vs.
    Proof.
      intros Hr Hs. destruct q as [| a q]; [intros _ _ _ [] |]. cbn [hd]. intros -> .
      revert s Hs. induction q as [| b q IH]; intros s Hs Hlk x Hx.
      - destruct Hx as [<- | []]. exact Hs.
      - destruct Hx as [<- | Hx]; [exact Hs |].
        assert (Hb : In b vs) by (apply (proj2 (Hr s Hs)); apply (Hlk s b); left; reflexivity).
        apply (IH b Hb); [| exact Hx]. intros y z Hyz. apply Hlk. right. exact Hyz.
    Qed.

    Section Rounds.
    Variable visits : list S.elt -> (S.elt -> list S.elt) -> S.elt -> S.elt -> list item.
    Hypothesis Hvisits : visits_ok visits.
    Variables (s t : S.elt).
    Hypotheses (Hs : In s vs) (Hst : s <> t).

    Local Notation feasible f := (N.feasible vs c s t (fget f)).
    Local Notation fvalue f := (N.value vs s (fget f)).

    (** The cut of the vertices in [cut]. *)
    Definition in_cut (cut : list S.elt) (v : S.elt) : bool := if in_dec SF.eq_dec v cut then true else false.

    Lemma search_path f q : search visits vs wt nb f s t = Path q ->
      hd t q = s /\ last q t = t /\ NoDup q /\ (forall x, In x q -> In x vs) /\
      forall a b, In (a, b) (pairs q) -> pos (residual wt f a b) = true.
    Proof.
      unfold search. destruct (Hvisits vs (rsuccs wt nb f) s t Hvs (rsuccs_ok f) Hs) as (Hnd & Hpar & _).
      destruct (existsb _ _) eqn:E; [| discriminate]. intro Eq. injection Eq as <-.
      apply existsb_exists in E as ([p x] & Hx & Ex). cbn in Ex. apply same_spec in Ex. subst x.
      destruct (trail_spec _ _ _ Hnd Hpar t) as (H1 & H2 & H3 & H4).
      { apply in_map_iff. exists (p, t). split; [reflexivity | exact Hx]. }
      split; [exact H1 |]. split; [exact H2 |]. split; [exact H3 |]. split.
      - apply (linked_in (rsuccs wt nb f) _ s (rsuccs_ok f) Hs); [| exact H4].
        destruct (trail _ _ _); [discriminate H2 || reflexivity |]. exact H1.
      - intros a b Hab. apply H4 in Hab. unfold rsuccs in Hab. apply filter_In in Hab. apply Hab.
    Qed.

    Lemma search_cut f cut : search visits vs wt nb f s t = Cut cut ->
      ~ In t cut /\ In s cut /\ (forall x, In x cut -> In x vs) /\
      forall u v, In u cut -> In v (rsuccs wt nb f u) -> In v cut.
    Proof.
      unfold search. destruct (Hvisits vs (rsuccs wt nb f) s t Hvs (rsuccs_ok f) Hs) as (_ & _ & Hsound & Hcomp).
      destruct (existsb _ _) eqn:E; [discriminate |]. intro Eq. injection Eq as <-.
      assert (Ht : ~ In t (map snd (visits vs (rsuccs wt nb f) s t))).
      { intro Hin. apply in_map_iff in Hin as ([p x] & Ex & Hx). cbn in Ex. subst x.
        assert (C : existsb (fun x => same (snd x) t) (visits vs (rsuccs wt nb f) s t) = true).
        { apply existsb_exists. exists (p, t). split; [exact Hx | apply same_refl]. }
        congruence. }
      split; [exact Ht |]. split; [| split].
      - apply (Hcomp Ht). constructor.
      - intros x Hx. exact (rreach_in _ s x (rsuccs_ok f) Hs (Hsound x Hx)).
      - intros u v Hu Hv. apply (Hcomp Ht). exact (rr_step _ _ u v (Hsound u Hu) Hv).
    Qed.

    Lemma within_feasible f : feasible f -> within f.
    Proof. intros Hf u v. split; [apply (N.feasible_nonneg _ _ _ _ _ Hf) | apply (N.feasible_cap _ _ _ _ _ Hf)]. Qed.

    Lemma excess_zero f v : excess f v = W.zero <-> N.outflow vs (fget f) v = N.inflow vs (fget f) v.
    Proof.
      unfold excess. split; [apply N.sub_zero_eq | intro E; rewrite E; apply N.GF.sub_self].
    Qed.

    Lemma value_excess f : fvalue f = excess f s.
    Proof. reflexivity. Qed.

    (** Augmenting along any path from [s] to [t] with residual capacity
        left on each edge. *)
    Lemma augment_path f q : feasible f -> hd t q = s -> last q t = t -> NoDup q -> (forall x, In x q -> In x vs) ->
      (forall a b, In (a, b) (pairs q) -> pos (residual wt f a b) = true) ->
      let d := bottleneck wt f (pairs q) in
      feasible (augment f (pairs q) d) /\ pos d = true /\ fvalue (augment f (pairs q) d) = W.add (fvalue f) d.
    Proof.
      intros Hf H1 H2 H3 H4 H5 d.
      assert (Hne : q <> []) by (intros ->; cbn in H1; congruence).
      assert (Hes : pairs q <> []).
      { destruct q as [| a [| b q]]; [contradiction | | discriminate]. cbn in H1, H2. congruence. }
      assert (Hd : pos d = true).
      { apply bottleneck_pos; [exact Hes |]. intros [a b] He. exact (H5 a b He). }
      assert (Hle : forall e, In e (pairs q) -> d <=w residual wt f (fst e) (snd e)).
      { intros e He. apply bottleneck_le. exact He. }
      assert (Hex : forall w, excess (augment f (pairs q) d) w =
                     W.sub (W.add (excess f w) (bump d s w)) (bump d t w)).
      { intro w. rewrite (augment_excess q f d w Hne H3 H4).
        destruct q as [| a q]; [contradiction |]. cbn [hd] in H1 |- *. subst a.
        replace (last (s :: q) w) with t; [reflexivity |].
        rewrite <- H2. clear. revert s. induction q as [| b q IH]; intro a; [reflexivity |].
        exact (IH b). }
      split; [| split; [exact Hd |]].
      - constructor.
        + intros u v. apply (augment_within q f d); [apply within_feasible; exact Hf | exact H3 | apply pos_nonneg; exact Hd | exact Hle].
        + intros u v. apply (augment_within q f d); [apply within_feasible; exact Hf | exact H3 | apply pos_nonneg; exact Hd | exact Hle].
        + intros v Hv Hvs' Hvt. apply excess_zero. rewrite Hex. unfold bump.
          assert (E1 : same v s = false) by (apply same_false; exact Hvs').
          assert (E2 : same v t = false) by (apply same_false; exact Hvt).
          rewrite E1, E2, W.add_0_r, N.sub_0_r. apply excess_zero. exact (N.feasible_kept _ _ _ _ _ Hf v Hv Hvs' Hvt).
      - rewrite !value_excess, Hex. unfold bump. rewrite same_refl.
        assert (E : same s t = false) by (apply same_false; exact Hst). rewrite E, N.sub_0_r. reflexivity.
    Qed.

    Lemma round_path f q : feasible f -> search visits vs wt nb f s t = Path q ->
      let d := bottleneck wt f (pairs q) in
      feasible (augment f (pairs q) d) /\ pos d = true /\ fvalue (augment f (pairs q) d) = W.add (fvalue f) d.
    Proof.
      intros Hf Hq. destruct (search_path f q Hq) as (H1 & H2 & H3 & H4 & H5).
      exact (augment_path f q Hf H1 H2 H3 H4 H5).
    Qed.

    Lemma round_cut f cut : feasible f -> search visits vs wt nb f s t = Cut cut ->
      N.is_cut s t (in_cut cut) /\ N.saturated vs c (fget f) (in_cut cut).
    Proof.
      intros Hf Hc. destruct (search_cut f cut Hc) as (H1 & H2 & H3 & H4). unfold in_cut. split.
      - split; [destruct (in_dec SF.eq_dec s cut); [reflexivity | contradiction] |].
        destruct (in_dec SF.eq_dec t cut); [contradiction | reflexivity].
      - intros u v Hu Hv Hsu Hsv.
        destruct (in_dec SF.eq_dec u cut) as [Hu' | ]; [| discriminate].
        destruct (in_dec SF.eq_dec v cut) as [ | Hv']; [discriminate |].
        destruct (in_dec SF.eq_dec v (list_at nb u)) as [Hn | Hn].
        + destruct (pos (residual wt f u v)) eqn:E; [| apply not_pos; exact E].
          exfalso. apply Hv'. apply (H4 u v Hu'). unfold rsuccs. apply filter_In. split; assumption.
        + change (N.residual c (fget f) u v) with (residual wt f u v).
          rewrite (residual_off f u v (within_feasible f Hf) Hu Hn). apply N.GF.leb_refl.
    Qed.

    (** What the rounds give: a feasible flow, worth at least as much as the
        one they started from; and, when no path is left, the cut that
        shows that it is a maximum. *)
    Lemma rounds_spec fuel : forall f, feasible f ->
      match rounds visits vs wt nb s t fuel f with
      | Maximum f' cut =>
          feasible f' /\ N.is_cut s t (in_cut cut) /\ N.saturated vs c (fget f') (in_cut cut) /\
          (forall x, In x cut -> In x vs) /\ fvalue f <=w fvalue f'
      | Stopped f' => feasible f' /\ fvalue f <=w fvalue f'
      | Rejected => False
      end.
    Proof.
      induction fuel as [| n IH]; intros f Hf; cbn [rounds]; [split; [exact Hf | apply N.GF.leb_refl] |].
      destruct (search visits vs wt nb f s t) as [q | cut] eqn:E.
      - destruct (round_path f q Hf E) as (Hf' & Hd & Hval).
        specialize (IH _ Hf').
        destruct (rounds _ _ _ _ _ _ _ _) as [f' cut | f' |]; [| | exact IH].
        + destruct IH as (H1 & H2 & H3 & H4 & H5). repeat (split; [assumption |]).
          apply W.leb_trans with (fvalue (augment f (pairs q) (bottleneck wt f (pairs q)))); [| exact H5].
          rewrite Hval. rewrite <- (W.add_0_r (fvalue f)) at 1. apply N.le_add; [apply N.GF.leb_refl |].
          apply pos_nonneg. exact Hd.
        + destruct IH as [H1 H5]. split; [exact H1 |].
          apply W.leb_trans with (fvalue (augment f (pairs q) (bottleneck wt f (pairs q)))); [| exact H5].
          rewrite Hval. rewrite <- (W.add_0_r (fvalue f)) at 1. apply N.le_add; [apply N.GF.leb_refl |].
          apply pos_nonneg. exact Hd.
      - destruct (round_cut f cut Hf E) as [H1 H2]. split; [exact Hf |]. split; [exact H1 |].
        split; [exact H2 |]. split; [exact (proj1 (proj2 (proj2 (search_cut f cut E)))) | apply N.GF.leb_refl].
    Qed.

    (** [times n x]: [x] added up [n] times. *)
    Fixpoint times (n : nat) (x : W.t) : W.t :=
      match n with
      | O => W.zero
      | Datatypes.S m => W.add x (times m x)
      end.

    (** When every positive weight is at least [one], as with integers and
        [one] the integer [1], each round adds at least [one]: rounds that
        run out after [fuel] of them have added [fuel] times [one]. *)
    Lemma rounds_stopped (one : W.t) (Hone : forall x, pos x = true -> one <=w x) fuel :
      forall f f', feasible f -> rounds visits vs wt nb s t fuel f = Stopped f' ->
      feasible f' /\ W.add (fvalue f) (times fuel one) <=w fvalue f'.
    Proof.
      induction fuel as [| n IH]; intros f f' Hf E; cbn [rounds] in E.
      - injection E as <-. split; [exact Hf |]. cbn [times]. rewrite W.add_0_r. apply N.GF.leb_refl.
      - destruct (search visits vs wt nb f s t) as [q | cut] eqn:Eq; [| discriminate].
        destruct (round_path f q Hf Eq) as (Hf' & Hd & Hval).
        destruct (IH _ f' Hf' E) as [H1 H2]. split; [exact H1 |].
        apply W.leb_trans with (2 := H2). rewrite Hval. cbn [times]. rewrite W.add_assoc.
        apply N.le_add; [| apply N.GF.leb_refl]. apply N.le_add; [apply N.GF.leb_refl | exact (Hone _ Hd)].
    Qed.

    End Rounds.

    (** *** The checks *)

    Local Notation feasible s t f := (N.feasible vs c s t (fget f)).

    Lemma fget_cases f u v :
      fget f u v = W.zero \/ exists m, In (u, m) (M.bindings f) /\ In (v, fget f u v) (M.bindings m).
    Proof.
      unfold fget. destruct (M.find_opt u f) as [m |] eqn:Eu; [| left; reflexivity].
      destruct (M.find_opt v m) as [x |] eqn:Ev; [| left; reflexivity].
      right. exists m. split; apply M.bindings_spec; assumption.
    Qed.

    Definition capb (f : flow) : bool :=
      forallb (fun um =>
        forallb (fun vx => W.leb W.zero (snd vx) && W.leb (snd vx) (cap wt (fst um) (fst vx)))
          (M.bindings (snd um))) (M.bindings f).

    Lemma capb_spec f : capb f = true <-> within f.
    Proof.
      unfold capb. rewrite forallb_forall. split.
      - intros H u v. destruct (fget_cases f u v) as [E | (m & Hm & Hv)].
        + rewrite E. split; [apply N.GF.leb_refl | apply cap_nonneg].
        + specialize (H (u, m) Hm). apply forallb_forall with (x := (v, fget f u v)) in H; [| exact Hv].
          apply andb_true_iff in H. exact H.
      - intros H [u m] Hm. apply forallb_forall. intros [v x] Hv. cbn [fst snd] in *.
        apply M.bindings_spec in Hm, Hv.
        assert (E : fget f u v = x) by (unfold fget; rewrite Hm, Hv; reflexivity).
        apply andb_true_iff. rewrite <- E. exact (H u v).
    Qed.

    Lemma outflow_succs f v : within f -> In v vs -> N.outflow vs (fget f) v = sumw (succs v) (fget f v).
    Proof.
      intros Hf Hv. apply N.sum_support; [exact Hvs | exact (Hsnd v Hv) | intros x Hx; exact (Hcl v x Hv Hx) |].
      intros x _ Hx. apply within_off; [exact Hf |]. intros [_ H]. contradiction.
    Qed.

    Lemma inflow_preds f v : within f -> N.inflow vs (fget f) v = sumw (list_at pm v) (fun u => fget f u v).
    Proof.
      intros Hf. apply N.sum_support; [exact Hvs | apply transpose_nodup; assumption | |].
      - intros x Hx. apply transpose_in in Hx. apply Hx.
      - intros x Hx Hx'. apply within_off; [exact Hf |]. intros H. apply Hx', transpose_in. exact H.
    Qed.

    Lemma feasibleb_spec s t f : feasibleb vs succs pm wt s t f = true <-> feasible s t f.
    Proof.
      unfold feasibleb. fold (capb f). rewrite andb_true_iff, capb_spec, forallb_forall. split.
      - intros [Hf Hk]. constructor; [intros u v; apply Hf | intros u v; apply Hf |].
        intros v Hv Hvs' Hvt. specialize (Hk v Hv).
        apply same_false in Hvs', Hvt. rewrite Hvs', Hvt in Hk. cbn in Hk. apply eqw_spec in Hk.
        rewrite outflow_succs, inflow_preds by assumption. exact Hk.
      - intro H. assert (Hf : within f) by exact (within_feasible _ _ _ H). split; [exact Hf |].
        intros v Hv. destruct (same v s) eqn:E1; [reflexivity |]. destruct (same v t) eqn:E2; [reflexivity |].
        apply same_false in E1, E2. cbn. apply eqw_spec.
        rewrite <- outflow_succs, <- inflow_preds by assumption. exact (N.feasible_kept _ _ _ _ _ H v Hv E1 E2).
    Qed.

    Lemma value_spec f s : within f -> In s vs -> value succs pm f s = N.value vs s (fget f).
    Proof. intros Hf Hs. unfold value, N.value. rewrite outflow_succs, inflow_preds by assumption. reflexivity. Qed.

    (** *** Maximum flow *)

    (** What [max_flow] gives, from any traversal that does its job: it
        rejects exactly the source equal to the sink, a source or sink
        that is not a vertex, and a starting flow that is not one. Else it
        gives a flow worth at least the one it started from, and, if it
        did not run out of rounds, one worth as much as any other, with a
        cut that no other cut is smaller than: its capacity is the flow's
        value. *)
    Theorem max_flow_spec visits s t f fuel : visits_ok visits ->
      match max_flow visits vs succs wt s t f fuel with
      | Rejected => s = t \/ ~ In s vs \/ ~ In t vs \/ ~ feasible s t f
      | Stopped f' =>
          feasible s t f' /\ N.value vs s (fget f) <=w N.value vs s (fget f')
      | Maximum f' cut =>
          feasible s t f' /\ N.value vs s (fget f) <=w N.value vs s (fget f') /\
          N.is_cut s t (in_cut cut) /\ N.value vs s (fget f') = N.cut_cap vs c (in_cut cut) /\
          (forall g, N.feasible vs c s t g -> N.value vs s g <=w N.value vs s (fget f')) /\
          (forall S', N.is_cut s t S' -> N.cut_cap vs c (in_cut cut) <=w N.cut_cap vs c S')
      end.
    Proof.
      intro Hv. unfold max_flow.
      destruct (same s t) eqn:Est; cbn [orb].
      { left. apply same_spec. exact Est. }
      destruct (S.mem s (set_of vs)) eqn:Es; cbn [negb orb].
      2: { right; left. rewrite <- set_of_spec, Es. discriminate. }
      destruct (S.mem t (set_of vs)) eqn:Et; cbn [negb orb].
      2: { right; right; left. rewrite <- set_of_spec, Et. discriminate. }
      destruct (feasibleb vs succs pm wt s t f) eqn:Ef; cbn [negb].
      2: { right; right; right. rewrite <- feasibleb_spec, Ef. discriminate. }
      apply set_of_spec in Es, Et. apply same_false in Est. apply feasibleb_spec in Ef.
      pose proof (rounds_spec visits Hv s t Es Est fuel f Ef) as H.
      destruct (rounds _ _ _ _ _ _ _ _) as [f' cut | f' |]; [| exact H | contradiction].
      destruct H as (H1 & H2 & H3 & _ & H5).
      split; [exact H1 |]. split; [exact H5 |]. split; [exact H2 |]. split; [| split].
      - exact (N.cut_certificate vs c s t Hvs Es (fget f') _ H1 H2 H3).
      - intros g Hg. exact (N.certificate_max vs c s t Hvs Es (fget f') _ H1 H2 H3 g Hg).
      - exact (N.certificate_min_cut vs c s t Hvs Es (fget f') _ H1 H2 H3).
    Qed.

    (** When every augmenting path carries at least [one] (as with integer
        capacities, and [one] the integer [1]), [max_flow] does not run out
        of rounds, whatever the traversal, if no flow can be worth [fuel]
        times [one] more than [f]. So Ford-Fulkerson ends. *)
    Theorem max_flow_bounded visits s t f fuel one : visits_ok visits ->
      (forall x, pos x = true -> one <=w x) ->
      (s <> t -> In s vs -> forall g, N.feasible vs c s t g ->
         W.add (N.value vs s (fget f)) (times fuel one) <=w N.value vs s g -> False) ->
      finished (max_flow visits vs succs wt s t f fuel).
    Proof.
      intros Hv Hone Hb. unfold finished, max_flow.
      destruct (same s t) eqn:Est; cbn [orb]; [exact I |].
      destruct (S.mem s (set_of vs)) eqn:Es; cbn [negb orb]; [| exact I].
      destruct (S.mem t (set_of vs)) eqn:Et; cbn [negb orb]; [| exact I].
      destruct (feasibleb vs succs pm wt s t f) eqn:Ef; cbn [negb]; [| exact I].
      apply set_of_spec in Es, Et. apply same_false in Est. apply feasibleb_spec in Ef.
      destruct (rounds _ _ _ _ _ _ _ _) as [f' cut | f' |] eqn:E; [exact I | | exact I].
      destruct (rounds_stopped visits Hv s t Es Est one Hone fuel f f' Ef E) as [H1 H2].
      exact (Hb Est Es _ H1 H2).
    Qed.

    (** The same, with the bound that the cut of [s] alone gives every
        flow, the capacity out of [s]: if it is less than [f]'s value and
        [fuel] times [one], [max_flow] does not run out of rounds. With
        integers, [fuel] one more than that capacity, less [f]'s value, is
        enough. *)
    Theorem max_flow_total_cut visits s t f fuel one : visits_ok visits ->
      (forall x, pos x = true -> one <=w x) ->
      W.leb (W.add (N.value vs s (fget f)) (times fuel one)) (N.cut_cap vs c (in_cut [s])) = false ->
      finished (max_flow visits vs succs wt s t f fuel).
    Proof.
      intros Hv Hone Hlt. apply (max_flow_bounded visits s t f fuel one Hv Hone).
      intros Hst Hs g Hg Hle.
      assert (Hcut : N.is_cut s t (in_cut [s])).
      { unfold in_cut. split.
        - destruct (in_dec SF.eq_dec s [s]) as [_ | H]; [reflexivity | exfalso; apply H; left; reflexivity].
        - destruct (in_dec SF.eq_dec t [s]) as [[E | []] | _]; [exfalso; exact (Hst E) | reflexivity]. }
      pose proof (N.weak_duality vs c s t Hvs Hs g _ Hg Hcut) as Hw.
      rewrite (W.leb_trans _ _ _ Hle Hw) in Hlt. discriminate.
    Qed.
  End Net.
End AugmentingLaws.

(** ** The traversals do their job *)

Module VisitsLaws (S : SetSig) (F : LawfulFrontierSig).
  Module L := SearchLaws S F.

  (** The residual graph, as a graph. *)
  Record rgraph : Type := RGraph { rvs : list S.elt; rsu : S.elt -> list S.elt }.

  #[local] Instance rops : GraphOps S.elt rgraph := { vertices := rvs; succs := rsu }.
  #[local] Instance rwf : GraphWf rgraph := fun g => NoDup (rvs g) /\ rgraph_ok (rvs g) (rsu g).
  #[local] Instance rlaws : GraphLaws S.elt rgraph.
  Proof.
    constructor.
    - intros g [H _]. exact H.
    - intros g u [_ H] Hu. exact (proj1 (H u Hu)).
    - intros g u v [_ H] Hu Hv. exact (proj2 (H u Hu) v Hv).
  Qed.

  (** What [Search.visits] does, from [s], to the end. *)
  Lemma search_ok vs r s : NoDup vs -> rgraph_ok vs r -> In s vs ->
    NoDup (map snd (L.visits vs r [s])) /\
    (forall l1 p v l2, L.visits vs r [s] = l1 ++ (p, v) :: l2 ->
       match p with None => v = s | Some u => In u (map snd l1) /\ In v (r u) end) /\
    (forall v, In v (map snd (L.visits vs r [s])) <-> rreach r s v).
  Proof.
    intros Hvs Hr Hs. set (g := RGraph vs r).
    assert (Hwf : wf g) by (split; assumption).
    assert (Hst : incl [s] (vertices g)) by (intros x [<- | []]; exact Hs).
    split; [exact (L.visits_nodup g [s]) |]. split.
    - intros l1 p v l2 E. pose proof (L.visits_parent g [s] l1 p v l2 E) as H.
      destruct p as [u |]; [exact H | destruct H as [<- | []]; reflexivity].
    - intro v. split.
      + intro Hv. pose proof (L.visits_reachable g [s] Hwf Hst v Hv) as H. clear Hv.
        induction H as [x [<- | []] | u x _ IH [_ Hx]]; [constructor |]. exact (rr_step r s u x IH Hx).
      + intro H. apply (L.visits_complete g [s] Hwf Hst).
        assert (Hin : forall x, rreach r s x -> In x vs).
        { intros x Hx. induction Hx as [| u x _ IH Hx]; [exact Hs | exact (proj2 (Hr u IH) x Hx)]. }
        induction H as [| u x Hu IH Hx]; [apply reach_start; left; reflexivity |].
        apply reach_edge with u; [exact IH |]. split; [exact (Hin u Hu) | exact Hx].
  Qed.

  (** *** Stopping at the sink *)

  Module R := Reach S F.

  Definition stopper (t : S.elt) (p : option S.elt) (v : S.elt) (l : list L.item) : step (list L.item) :=
    if S.mem v (S.add t S.empty) then Stop ((p, v) :: l) else Continue ((p, v) :: l).

  (** The visits up to the first of [t]. *)
  Fixpoint upto (t : S.elt) (l : list L.item) : list L.item :=
    match l with
    | []          => []
    | (p, v) :: l => if S.mem v (S.add t S.empty) then [(p, v)] else (p, v) :: upto t l
    end.

  Lemma steps_upto t l : forall acc, L.steps (stopper t) l acc = rev (upto t l) ++ acc.
  Proof.
    induction l as [| [p v] l IH]; intro acc; [reflexivity |]. cbn [L.steps upto].
    assert (E : stopper t p v acc =
                if S.mem v (S.add t S.empty) then Stop ((p, v) :: acc) else Continue ((p, v) :: acc))
      by reflexivity.
    rewrite E. destruct (S.mem v (S.add t S.empty)); cbv beta iota; [reflexivity |].
    rewrite IH. cbn [rev]. rewrite <- app_assoc. reflexivity.
  Qed.

  Lemma upto_prefix t l : exists rest, l = upto t l ++ rest.
  Proof.
    induction l as [| [p v] l [rest IH]]; [exists []; reflexivity |]. cbn [upto].
    destruct (S.mem v (S.add t S.empty)); [exists l; reflexivity |]. exists rest. cbn. rewrite <- IH. reflexivity.
  Qed.

  Lemma upto_all t l : ~ In t (map snd (upto t l)) -> upto t l = l.
  Proof.
    induction l as [| [p v] l IH]; [reflexivity |]. cbn [upto].
    destruct (S.mem v (S.add t S.empty)) eqn:E.
    - intro H. exfalso. apply H. apply L.SF.mem_single in E. subst. left. reflexivity.
    - intro H. rewrite IH; [reflexivity |]. intro Hin. apply H. right. exact Hin.
  Qed.

  Lemma reach_upto vs r s t : R.visits vs r s t = upto t (L.visits vs r [s]).
  Proof.
    transitivity (rev (L.steps (stopper t) (L.visits vs r [s]) [])).
    - unfold R.visits. f_equal. exact (L.fold_until_spec (RGraph vs r) [s] (stopper t) []).
    - rewrite steps_upto, app_nil_r, rev_involutive. reflexivity.
  Qed.

  Lemma nodup_prefix {A : Type} (l1 l2 : list A) : NoDup (l1 ++ l2) -> NoDup l1.
  Proof.
    induction l1 as [| a l1 IH]; intro H; [constructor |]. cbn in H. apply NoDup_cons_iff in H as [Ha H].
    constructor; [| exact (IH H)]. intro Hin. apply Ha, in_or_app. left. exact Hin.
  Qed.

  (** [Reach.visits] does what [max_flow] needs of a traversal. *)
  Theorem visits_ok_reach : visits_ok R.visits.
  Proof.
    intros vs r s t Hvs Hr Hs. rewrite reach_upto.
    destruct (search_ok vs r s Hvs Hr Hs) as (Hnd & Hpar & Hreach).
    destruct (upto_prefix t (L.visits vs r [s])) as (rest & E).
    split; [| split; [| split]].
    - rewrite E, map_app in Hnd. exact (nodup_prefix _ _ Hnd).
    - intros l1 p v l2 El. apply (Hpar l1 p v (l2 ++ rest)). rewrite E, El, <- app_assoc. reflexivity.
    - intros v Hv. apply Hreach. rewrite E, map_app. apply in_or_app. left. exact Hv.
    - intros Ht v Hv. rewrite (upto_all t _ Ht). apply Hreach. exact Hv.
  Qed.
End VisitsLaws.

