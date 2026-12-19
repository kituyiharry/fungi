(** * Traversing a graph: breadth-first, depth-first, or in any order

    One traversal, written over a frontier (Frontier.v): the vertices that it
    has seen an edge to, but not visited yet. Its order is the frontier's. A
    queue gives breadth-first search, and a stack depth-first search, from the
    same code.

    It visits each vertex that can be reached from the start vertices, once,
    and tells which vertex it came from: its parent. It starts from the start
    vertices one after the other: once it has visited all it can reach from
    one, it goes on from the next one that it has not visited yet. So from all
    the vertices of a graph, it visits all of them, as a forest.

    - [Search] is the traversal. It reads a graph only through the list of its
      vertices and the successors of each one, so any representation will do.
    - [Traverse] runs it on any graph that has the view of View.v.

    What is proved, for every well-formed graph of any lawful representation,
    and for every frontier that keeps its laws, whatever its order
    ([SearchLaws]):
    - [visits_nodup]: no vertex is visited twice;
    - [visits_parent]: the parent of a vertex was visited before it, and has an
      edge to it; a vertex with no parent is one of the start vertices;
    - [visits_reachable] and [visits_complete]: the vertices that are visited
      are those that can be reached from the start vertices ([reachable], in
      GraphPath.v), each start vertex being a vertex of the graph;
    - [fold_until_spec] and [fold_spec]: a fold sees the visits in that order,
      up to where it asks to stop.

    [TraverseLaws] states these for the extracted functions, and [order_rt]
    with Rocq's [clos_refl_trans] of the edges.

    How it works: the frontier holds items [(parent, vertex)]. The traversal
    takes one out. If its vertex has been visited already, it is passed over.
    If not, it is visited, and an item for each of its successors goes in. A
    vertex can be in the frontier more than once, from different parents: the
    first to come out is the one that counts. That is what makes a stack give
    a depth-first search: the parent is the vertex visited last that has an
    edge to it.

    What a frontier holds is counted as it goes, so that the search for an
    item that is not visited yet is seen to end. The number of visits is at
    most the number of vertices: [fuel] is their list, and is never used up on
    a well-formed graph. *)

From Stdlib Require Import List Bool Arith Lia Permutation Relation_Operators.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.spec  Require Export GraphPath.
From Fungi.model Require Import Sigs View.
From Fungi.algo.traverse Require Export Frontier.

(** ** The traversal *)

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** What a fold's function says after each visit: go on, or stop here. Both
    carry what the fold has so far. *)
Inductive step (A : Type) : Type :=
| Continue (a : A)
| Stop (a : A).
Arguments Continue {A}.
Arguments Stop {A}.

(** The traversal, with sets [S] of vertices and the frontier [F]. *)
Module Search (S : SetSig) (F : FrontierSig).

  (** What the frontier holds: a vertex, and the one it was reached from, if it
      was not a start vertex. *)
  Definition item : Type := (option S.elt * S.elt)%type.

  (** [push_all p ws f n]: [f], with an item for each of [ws], from [p]. [n] is
      the number of items in [f], and so is the second result of the new one. *)
  Fixpoint push_all (p : option S.elt) (ws : list S.elt) (f : F.t item) (n : nat)
    : F.t item * nat :=
    match ws with
    | []      => (f, n)
    | w :: ws => push_all p ws (F.push (p, w) f) (Datatypes.S n)
    end.

  (** [next n f seen]: the first item to come out of [f] whose vertex is not in
      [seen], if there is one, and what is left of [f]. The items before it are
      dropped. [n] is the number of items in [f], and the last result is the
      number left. *)
  Fixpoint next (n : nat) (f : F.t item) (seen : S.t) : option item * F.t item * nat :=
    match n with
    | O => (None, f, O)
    | Datatypes.S n =>
      match F.pop f with
      | None        => (None, f, O)
      | Some (x, f) => if S.mem (snd x) seen then next n f seen else (Some x, f, n)
      end
    end.

  (** [first_new todo seen]: the first of [todo] that is not in [seen], and the
      ones after it. *)
  Fixpoint first_new (todo : list S.elt) (seen : S.t) : option (S.elt * list S.elt) :=
    match todo with
    | []        => None
    | s :: todo => if S.mem s seen then first_new todo seen else Some (s, todo)
    end.

  (** [go succs visit fuel todo f n seen acc]: go on with the traversal. [seen]
      has the vertices visited so far, [f] the items to look at, [n] of them,
      and [todo] the start vertices still to go to. [visit] is called on each
      vertex that is visited, with its parent and what the fold has so far.
      [fuel] is a list at least as long as the number of vertices that are
      still to be visited: its elements are not used, only its length, to show
      that the traversal ends. *)
  Fixpoint go {A : Type} (succs : S.elt -> list S.elt)
      (visit : option S.elt -> S.elt -> A -> step A)
      (fuel todo : list S.elt) (f : F.t item) (n : nat) (seen : S.t) (acc : A) : A :=
    match fuel with
    | []        => acc
    | _ :: fuel =>
      let expand p v todo f n :=
        match visit p v acc with
        | Stop acc     => acc
        | Continue acc =>
          let '(f, n) := push_all (Some v) (succs v) f n in
          go succs visit fuel todo f n (S.add v seen) acc
        end in
      match next n f seen with
      | (Some (p, v), f, n) => expand p v todo f n
      | (None, f, n) =>
        match first_new todo seen with
        | Some (s, todo) => expand None s todo f n
        | None           => acc
        end
      end
    end.

  (** [fold_until vs succs visit starts acc]: traverse the graph with the
      vertices [vs] and the successors [succs], from [starts], calling [visit]
      on each vertex that is visited, with its parent and what it returned
      last, starting with [acc]. Stop when [visit] says so, or when there is
      nothing more to visit. *)
  Definition fold_until {A : Type} (vs : list S.elt) (succs : S.elt -> list S.elt)
      (visit : option S.elt -> S.elt -> A -> step A) (starts : list S.elt) (acc : A) : A :=
    go succs visit (starts ++ vs) starts (F.empty tt) O S.empty acc.

  (** [fold vs succs visit starts acc]: [fold_until], to the end. *)
  Definition fold {A : Type} (vs : list S.elt) (succs : S.elt -> list S.elt)
      (visit : option S.elt -> S.elt -> A -> A) (starts : list S.elt) (acc : A) : A :=
    fold_until vs succs (fun p v a => Continue (visit p v a)) starts acc.

  (** [visits vs succs starts]: the vertices visited, in order, each with its
      parent. *)
  Definition visits (vs : list S.elt) (succs : S.elt -> list S.elt) (starts : list S.elt)
    : list item :=
    rev (fold vs succs (fun p v l => (p, v) :: l) starts []).
End Search.

(** ** It is right *)

(** The traversal, run on a graph of any lawful representation, with any lawful
    frontier, and its proof. *)
Module SearchLaws (S : SetSig) (F : LawfulFrontierSig).
  Include Search S F.
  Module SF := SetFacts S.

  (** *** What a fold sees *)

  (** [steps visit l acc]: what a fold with [visit] gives on the visits [l]. *)
  Fixpoint steps {A : Type} (visit : option S.elt -> S.elt -> A -> step A)
      (l : list item) (acc : A) : A :=
    match l with
    | []          => acc
    | (p, v) :: l =>
      match visit p v acc with
      | Stop acc     => acc
      | Continue acc => steps visit l acc
      end
    end.

  Section Correct.
    Context {G : Type} {view : GraphOps S.elt G} {inv : GraphWf G} {laws : GraphLaws S.elt G}.
    Implicit Types (u v w x s : S.elt) (todo : list S.elt) (f : F.t item) (n : nat)
                   (seen : S.t) (R l : list item).

    Variables (g : G) (starts : list S.elt).

    (** The visits from here on. It is [go] without the fold, so it does not
        depend on the fold's function: only the proofs use it. *)
    Fixpoint trace (fuel todo : list S.elt) f n seen : list item :=
      match fuel with
      | []        => []
      | _ :: fuel =>
        let expand p v todo f n :=
          (p, v) :: (let '(f, n) := push_all (Some v) (succs g v) f n in
                     trace fuel todo f n (S.add v seen)) in
        match next n f seen with
        | (Some (p, v), f, n) => expand p v todo f n
        | (None, f, n) =>
          match first_new todo seen with
          | Some (s, todo) => expand None s todo f n
          | None           => []
          end
        end
      end.

    Lemma go_trace {A : Type} (visit : option S.elt -> S.elt -> A -> step A) fuel :
      forall todo f n seen acc,
      go (succs g) visit fuel todo f n seen acc = steps visit (trace fuel todo f n seen) acc.
    Proof.
      induction fuel as [| z fuel IH]; intros todo f n seen acc; [reflexivity |]. cbn.
      destruct (next n f seen) as [[[[p v] |] f'] n'].
      - cbn. destruct (visit p v acc) as [a | a]; [| reflexivity].
        destruct (push_all (Some v) (succs g v) f' n'). apply IH.
      - destruct (first_new todo seen) as [[s todo'] |]; [| reflexivity]. cbn.
        destruct (visit None s acc) as [a | a]; [| reflexivity].
        destruct (push_all (Some s) (succs g s) f' n'). apply IH.
    Qed.

    (** *** What holds during the traversal *)

    (** The visits so far, newest first, are right: no vertex twice, and each
        one a start vertex or reached by an edge from one before it. *)
    Fixpoint ok R : Prop :=
      match R with
      | []          => True
      | (p, v) :: R =>
          ok R /\ ~ In v (map snd R) /\
          match p with
          | None   => In v starts
          | Some u => In u (map snd R) /\ In v (succs g u)
          end
      end.

    Record ready todo f n seen R : Prop := {
      r_count  : n = length (F.contents f);
      r_seen   : forall x, S.mem x seen = true <-> In x (map snd R);
      r_front  : forall p w, In (p, w) (F.contents f) ->
                   exists u, p = Some u /\ In u (map snd R) /\ In w (succs g u);
      (* every edge from a vertex visited leads to one visited, or one in [f] *)
      r_closed : forall u w, In u (map snd R) -> In w (succs g u) ->
                   In w (map snd R) \/ exists p, In (p, w) (F.contents f);
      r_starts : forall s, In s starts -> In s todo \/ In s (map snd R);
      r_todo   : incl todo starts;
      r_ok     : ok R
    }.

    (** *** The steps *)

    Lemma push_all_spec p ws : forall f n,
      Permutation (F.contents (fst (push_all p ws f n))) (map (fun w => (p, w)) ws ++ F.contents f) /\
      snd (push_all p ws f n) = length ws + n.
    Proof.
      induction ws as [| w ws IH]; intros f n; cbn; [auto |].
      destruct (IH (F.push (p, w) f) (Datatypes.S n)) as [H1 H2]. split; [| lia].
      rewrite H1, F.contents_push. apply Permutation_sym, Permutation_middle.
    Qed.

    (** [next] drops items whose vertex has been seen, and gives the first
        other one. *)
    Lemma next_spec n : forall f seen, n = length (F.contents f) ->
      let '(o, f', n') := next n f seen in
      n' = length (F.contents f') /\
      exists dropped,
        Permutation (F.contents f)
                    (dropped ++ match o with Some x => [x] | None => [] end ++ F.contents f') /\
        (forall y, In y dropped -> S.mem (snd y) seen = true) /\
        match o with
        | None   => F.contents f' = []
        | Some x => S.mem (snd x) seen = false
        end.
    Proof.
      induction n as [| n IH]; intros f seen Hn; cbn.
      - symmetry in Hn. apply length_zero_iff_nil in Hn.
        split; [now rewrite Hn |]. exists []. cbn. rewrite Hn. auto.
      - destruct (F.pop f) as [[x f1] |] eqn:Ep.
        + pose proof (F.pop_some f x f1 Ep) as Hp.
          assert (Hn1 : n = length (F.contents f1)).
          { apply Permutation_length in Hp. cbn in Hp. lia. }
          destruct (S.mem (snd x) seen) eqn:Ex.
          * specialize (IH f1 seen Hn1). destruct (next n f1 seen) as [[o f'] n'].
            destruct IH as (H1 & dropped & H2 & H3 & H4). split; [exact H1 |].
            exists (x :: dropped). split; [| split; [| exact H4]].
            -- rewrite Hp. cbn. now apply perm_skip.
            -- intros y [<- | Hy]; [exact Ex | exact (H3 y Hy)].
          * split; [exact Hn1 |]. exists []. cbn. split; [exact Hp | split; [contradiction | exact Ex]].
        + pose proof (F.pop_none f Ep) as E. split; [now rewrite E |].
          exists []. cbn. rewrite E. auto.
    Qed.

    Lemma first_new_spec todo seen :
      match first_new todo seen with
      | None => forall t, In t todo -> S.mem t seen = true
      | Some (s, todo') =>
          S.mem s seen = false /\ In s todo /\ incl todo' todo /\
          forall t, In t todo -> t = s \/ In t todo' \/ S.mem t seen = true
      end.
    Proof.
      induction todo as [| t todo IH]; cbn; [contradiction |].
      destruct (S.mem t seen) eqn:Et.
      - destruct (first_new todo seen) as [[s todo'] |].
        + destruct IH as (H1 & H2 & H3 & H4). split; [exact H1 | split; [now right | split]].
          * intros y Hy. right. exact (H3 y Hy).
          * intros y [<- | Hy]; [now right; right | exact (H4 y Hy)].
        + intros y [<- | Hy]; [exact Et | exact (IH y Hy)].
      - split; [exact Et | split; [now left | split]].
        + intros y Hy. now right.
        + intros y [<- | Hy]; [now left | now right; left].
    Qed.

    (** Visiting [v] from [p], with [f] what is left of the frontier, keeps
        what holds. *)
    Lemma ready_visit todo f n seen R p v :
      n = length (F.contents f) ->
      (forall x, S.mem x seen = true <-> In x (map snd R)) ->
      (forall q w, In (q, w) (F.contents f) ->
         exists u, q = Some u /\ In u (map snd R) /\ In w (succs g u)) ->
      (forall u w, In u (map snd R) -> In w (succs g u) ->
         In w (map snd R) \/ w = v \/ exists q, In (q, w) (F.contents f)) ->
      (forall s, In s starts -> In s todo \/ In s (map snd ((p, v) :: R))) ->
      incl todo starts ->
      ok ((p, v) :: R) ->
      let '(f', n') := push_all (Some v) (succs g v) f n in
      ready todo f' n' (S.add v seen) ((p, v) :: R).
    Proof.
      intros Hn Hs Hf Hc Hst Ht Hok.
      destruct (push_all_spec (Some v) (succs g v) f n) as [H1 H2].
      destruct (push_all (Some v) (succs g v) f n) as [f' n']. cbn in H1, H2.
      constructor; cbn.
      - pose proof (Permutation_length H1) as Hl. rewrite length_app, length_map in Hl.
        unfold item in *. lia.
      - intro x. rewrite SF.mem_add_iff, Hs. reflexivity.
      - intros q w Hin. rewrite H1, in_app_iff, in_map_iff in Hin.
        destruct Hin as [(w' & E & Hw) | Hin].
        + injection E as <- <-. exists v. auto.
        + destruct (Hf q w Hin) as (u & -> & Hu & Hw). exists u. auto.
      - intros u w [<- | Hu] Hw.
        + right. exists (Some v). rewrite H1. apply in_or_app. left. apply in_map, Hw.
        + destruct (Hc u w Hu Hw) as [Hin | [<- | (q & Hin)]].
          * left. now right.
          * left. now left.
          * right. exists q. rewrite H1. apply in_or_app. now right.
      - exact Hst.
      - exact Ht.
      - exact Hok.
    Qed.

    (** *** The traversal, from here to the end *)

    Lemma ok_app L : forall R, ok (L ++ R) -> ok R.
    Proof. induction L as [| [p v] L IH]; cbn; [auto | intros R [H _]; exact (IH R H)]. Qed.

    Lemma ok_nodup R : ok R -> NoDup (map snd R).
    Proof.
      induction R as [| [p v] R IH]; cbn; [constructor |].
      intros (H1 & H2 & _). constructor; [exact H2 | exact (IH H1)].
    Qed.

    (** On a well-formed graph, from vertices, only vertices are visited. *)
    Lemma ok_vertices R : wf g -> incl starts (vertices g) -> ok R ->
      forall v, In v (map snd R) -> vertex g v.
    Proof.
      intros Hwf Hst. induction R as [| [p v] R IH]; cbn; [contradiction |].
      intros (H1 & _ & H3) x [<- | Hx]; [| exact (IH H1 x Hx)].
      destruct p as [u |]; [| exact (Hst _ H3)].
      destruct H3 as [Hu Hv]. exact (succs_closed g u _ Hwf (IH H1 u Hu) Hv).
    Qed.

    (** What a traversal visits from a point where it is [ready]: the visits are
        right, and if there is enough fuel, they reach every start vertex and
        every edge from them. *)
    Lemma trace_right fuel : forall todo f n seen R,
      ready todo f n seen R ->
      let D := rev (trace fuel todo f n seen) ++ R in
      ok D /\
      (wf g -> incl starts (vertices g) -> length (vertices g) <= length fuel + length R ->
       (forall s, In s starts -> In s (map snd D)) /\
       (forall u w, In u (map snd D) -> In w (succs g u) -> In w (map snd D))).
    Proof.
      induction fuel as [| z fuel IH]; intros todo f n seen R Hr; cbn [trace].
      - (* out of fuel: every vertex has been visited *)
        split; [exact (r_ok _ _ _ _ _ Hr) |]. intros Hwf Hst Hlen. cbn in *.
        assert (Hall : incl (vertices g) (map snd R)).
        { apply NoDup_length_incl.
          - exact (ok_nodup R (r_ok _ _ _ _ _ Hr)).
          - rewrite length_map. unfold item in *. lia.
          - exact (ok_vertices R Hwf Hst (r_ok _ _ _ _ _ Hr)). }
        split.
        + intros s Hs. exact (Hall s (Hst s Hs)).
        + intros u w Hu Hw. apply Hall. unfold vertex in *.
          exact (succs_closed g u w Hwf (ok_vertices R Hwf Hst (r_ok _ _ _ _ _ Hr) u Hu) Hw).
      - pose proof (next_spec n f seen (r_count _ _ _ _ _ Hr)) as Hnext.
        destruct (next n f seen) as [[o f'] n'].
        destruct Hnext as (Hn' & dropped & Hperm & Hdrop & Ho).
        (* where an item of [f] went *)
        assert (Hwhere : forall q w, In (q, w) (F.contents f) ->
                  In w (map snd R) \/ In (q, w) (match o with Some x => [x] | None => [] end) \/
                  In (q, w) (F.contents f')).
        { intros q w Hin. rewrite Hperm, !in_app_iff in Hin. destruct Hin as [Hd | Hin].
          - left. apply (r_seen _ _ _ _ _ Hr). exact (Hdrop _ Hd).
          - right. exact Hin. }
        destruct o as [[p v] |].
        + (* [v] is visited, from [p] *)
          assert (Hpv : In (p, v) (F.contents f)).
          { rewrite Hperm. apply in_or_app. right. now left. }
          assert (Hv : ~ In v (map snd R)).
          { intro Hin. apply (r_seen _ _ _ _ _ Hr) in Hin. cbn in Ho. congruence. }
          pose proof (ready_visit todo f' n' seen R p v Hn' (r_seen _ _ _ _ _ Hr)) as Hvis.
          match type of Hvis with ?A -> _ => assert (HA : A) end.
          { intros q w Hin. apply (r_front _ _ _ _ _ Hr). rewrite Hperm.
            apply in_or_app. right. now right. }
          specialize (Hvis HA). clear HA.
          match type of Hvis with ?A -> _ => assert (HA : A) end.
          { intros u w Hu Hw. destruct (r_closed _ _ _ _ _ Hr u w Hu Hw) as [Hin | (q & Hin)];
              [now left |].
            destruct (Hwhere q w Hin) as [Hin' | [[E | []] | Hin']].
            - now left.
            - injection E as -> ->. now right; left.
            - right; right. now exists q. }
          specialize (Hvis HA). clear HA.
          assert (Hok : ok ((p, v) :: R)).
          { cbn. split; [exact (r_ok _ _ _ _ _ Hr) | split; [exact Hv |]].
            destruct (r_front _ _ _ _ _ Hr p v Hpv) as (u & -> & Hu & Hw). auto. }
          specialize (Hvis (fun s Hs => match r_starts _ _ _ _ _ Hr s Hs with
                                        | or_introl H => or_introl H
                                        | or_intror H => or_intror (or_intror H) end)
                           (r_todo _ _ _ _ _ Hr) Hok).
          cbn [trace]. destruct (push_all (Some v) (succs g v) f' n') as [f'' n''].
          destruct (IH _ _ _ _ _ Hvis) as [H1 H2]. cbn [rev]. rewrite <- app_assoc. cbn.
          split; [exact H1 |]. intros Hwf Hst Hlen. apply (H2 Hwf Hst). cbn in *. unfold item in *. lia.
        + (* nothing left in the frontier: go on from a start vertex, if one is left *)
          assert (Hcl : forall u w, In u (map snd R) -> In w (succs g u) -> In w (map snd R)).
          { intros u w Hu Hw. destruct (r_closed _ _ _ _ _ Hr u w Hu Hw) as [Hin | (q & Hin)];
              [exact Hin |].
            destruct (Hwhere q w Hin) as [Hin' | [[] | Hin']]; [exact Hin' |].
            cbn in Ho. rewrite Ho in Hin'. contradiction. }
          pose proof (first_new_spec todo seen) as Hfirst.
          destruct (first_new todo seen) as [[s todo'] |].
          * destruct Hfirst as (Hs & Hin & Hincl & Hall).
            assert (Hok : ok ((None, s) :: R)).
            { cbn. split; [exact (r_ok _ _ _ _ _ Hr) | split; [| exact (r_todo _ _ _ _ _ Hr s Hin)]].
              intro Hin'. apply (r_seen _ _ _ _ _ Hr) in Hin'. congruence. }
            pose proof (ready_visit todo' f' n' seen R None s Hn' (r_seen _ _ _ _ _ Hr)) as Hvis.
            match type of Hvis with ?A -> _ => assert (HA : A) end.
            { intros q w Hq. cbn in Ho. rewrite Ho in Hq. contradiction. }
            specialize (Hvis HA). clear HA.
            specialize (Hvis (fun u w Hu Hw => or_introl (Hcl u w Hu Hw))).
            match type of Hvis with ?A -> _ => assert (HA : A) end.
            { intros t Ht. destruct (r_starts _ _ _ _ _ Hr t Ht) as [Htd | Htr]; [| now right; right].
              destruct (Hall t Htd) as [-> | [Htd' | Hseen]].
              - right. now left.
              - now left.
              - right. right. apply (r_seen _ _ _ _ _ Hr), Hseen. }
            specialize (Hvis HA). clear HA.
            specialize (Hvis (fun t Ht => r_todo _ _ _ _ _ Hr t (Hincl t Ht)) Hok).
            cbn [trace]. destruct (push_all (Some s) (succs g s) f' n') as [f'' n''].
            destruct (IH _ _ _ _ _ Hvis) as [H1 H2]. cbn [rev]. rewrite <- app_assoc. cbn.
            split; [exact H1 |]. intros Hwf Hst Hlen. apply (H2 Hwf Hst). cbn in *. unfold item in *. lia.
          * (* the end *)
            cbn. split; [exact (r_ok _ _ _ _ _ Hr) |]. intros _ _ _. split; [| exact Hcl].
            intros t Ht. destruct (r_starts _ _ _ _ _ Hr t Ht) as [Htd | Htr]; [| exact Htr].
            apply (r_seen _ _ _ _ _ Hr), (Hfirst t Htd).
    Qed.

    (** *** The theorems *)

    Let T := trace (starts ++ vertices g) starts (F.empty tt) O S.empty.

    Lemma steps_cons l : forall acc,
      steps (fun p v l => Continue ((p, v) :: l)) l acc = rev l ++ acc.
    Proof.
      induction l as [| [p v] l IH]; intros acc; [reflexivity |].
      cbn. rewrite IH, <- app_assoc. reflexivity.
    Qed.

    Lemma visits_trace : visits (vertices g) (succs g) starts = T.
    Proof.
      unfold visits, fold, fold_until. rewrite go_trace. fold T.
      rewrite steps_cons, app_nil_r, rev_involutive. reflexivity.
    Qed.

    Lemma ready_start : ready starts (F.empty tt) O S.empty [].
    Proof.
      constructor; cbn.
      - now rewrite F.contents_empty.
      - intro x. rewrite S.mem_empty. split; [discriminate | contradiction].
      - intros p w. rewrite F.contents_empty. contradiction.
      - contradiction.
      - auto.
      - intros s Hs. exact Hs.
      - exact I.
    Qed.

    Lemma visits_ok : ok (rev (visits (vertices g) (succs g) starts)).
    Proof.
      rewrite visits_trace. pose proof (proj1 (trace_right (starts ++ vertices g) _ _ _ _ _ ready_start)) as H.
      rewrite app_nil_r in H. exact H.
    Qed.

    (** A fold sees the visits in order, up to where it stops. *)
    Theorem fold_until_spec {A : Type} (visit : option S.elt -> S.elt -> A -> step A) acc :
      fold_until (vertices g) (succs g) visit starts acc
      = steps visit (visits (vertices g) (succs g) starts) acc.
    Proof. unfold fold_until. rewrite go_trace, visits_trace. reflexivity. Qed.

    (** A fold to the end is [fold_left] over the visits. *)
    Theorem fold_spec {A : Type} (visit : option S.elt -> S.elt -> A -> A) acc :
      fold (vertices g) (succs g) visit starts acc
      = fold_left (fun a pv => visit (fst pv) (snd pv) a) (visits (vertices g) (succs g) starts) acc.
    Proof.
      unfold fold. rewrite fold_until_spec. generalize acc.
      induction (visits (vertices g) (succs g) starts) as [| [p v] l IH]; intro a; [reflexivity |].
      cbn. apply IH.
    Qed.

    (** No vertex is visited twice. *)
    Theorem visits_nodup : NoDup (map snd (visits (vertices g) (succs g) starts)).
    Proof.
      pose proof (ok_nodup _ visits_ok) as H. rewrite map_rev in H.
      apply NoDup_rev in H. now rewrite rev_involutive in H.
    Qed.

    (** The parent of a vertex was visited before it, and has an edge to it. A
        vertex with no parent is one of the start vertices. *)
    Theorem visits_parent l1 p v l2 :
      visits (vertices g) (succs g) starts = l1 ++ (p, v) :: l2 ->
      match p with
      | None   => In v starts
      | Some u => In u (map snd l1) /\ In v (succs g u)
      end.
    Proof.
      intro E. pose proof visits_ok as H. rewrite E, rev_app_distr in H. cbn in H.
      rewrite <- app_assoc in H. apply ok_app in H. cbn in H. destruct H as (_ & _ & H).
      destruct p as [u |]; [| exact H]. rewrite map_rev, <- in_rev in H. exact H.
    Qed.

    Lemma ok_reachable R : wf g -> incl starts (vertices g) -> ok R ->
      forall v, In v (map snd R) -> reachable g starts v.
    Proof.
      intros Hwf Hst. induction R as [| [p w] R IH]; cbn; [intros _ v [] |].
      intros (H1 & _ & H3) v [<- | Hv]; [| exact (IH H1 v Hv)].
      destruct p as [u |]; [| now apply reach_start].
      destruct H3 as [Hu Hw]. apply reach_edge with u; [exact (IH H1 u Hu) |].
      split; [exact (ok_vertices R Hwf Hst H1 u Hu) | exact Hw].
    Qed.

    (** From vertices, on a well-formed graph, every vertex visited can be
        reached... *)
    Theorem visits_reachable : wf g -> incl starts (vertices g) ->
      forall v, In v (map snd (visits (vertices g) (succs g) starts)) -> reachable g starts v.
    Proof.
      intros Hwf Hst v Hv. apply (ok_reachable _ Hwf Hst visits_ok).
      rewrite map_rev, <- in_rev. exact Hv.
    Qed.

    (** ...and every vertex that can be reached is visited. *)
    Theorem visits_complete : wf g -> incl starts (vertices g) ->
      forall v, reachable g starts v -> In v (map snd (visits (vertices g) (succs g) starts)).
    Proof.
      intros Hwf Hst. rewrite visits_trace.
      destruct (trace_right (starts ++ vertices g) _ _ _ _ _ ready_start) as [_ H].
      rewrite app_nil_r in H. fold T in H.
      destruct (H Hwf Hst) as [Hs Hc]; [rewrite length_app; cbn; lia |].
      rewrite map_rev in Hs, Hc. intros v Hr.
      induction Hr as [v Hv | u v _ IH [_ Hv]].
      - rewrite in_rev. exact (Hs v Hv).
      - rewrite in_rev. apply (Hc u v); [rewrite <- in_rev; exact IH | exact Hv].
    Qed.
  End Correct.
End SearchLaws.

(** ** Over a view of the graph *)

(** Traversing the graph [G], with sets [S] of its vertices and the frontier
    [F]. From OCaml, use [Traverse.Make], which makes the sets from the order in
    the view, or [Traverse.Bfs] and [Traverse.Dfs]. *)
Module Traverse (S : SetSig) (F : FrontierSig) (G : ViewSig with Definition elt := S.elt).
  Module Run := Search S F.

  (** [fold_until visit g starts acc]: visit each vertex of [g] that can be
      reached from [starts], once, in the frontier's order. [visit p v a] is
      called on each, with [p] the vertex it was reached from, [None] for a
      start vertex, and [a] what [visit] returned last, [acc] at first. If it
      returns [Stop a], the traversal stops there, with [a]. *)
  Definition fold_until {W A : Type} (visit : option S.elt -> S.elt -> A -> step A)
      (g : G.graph W) (starts : list S.elt) (acc : A) : A :=
    Run.fold_until (G.vertices_of g) (G.succs_of g) visit starts acc.

  (** [fold visit g starts acc]: [fold_until], to the end. *)
  Definition fold {W A : Type} (visit : option S.elt -> S.elt -> A -> A)
      (g : G.graph W) (starts : list S.elt) (acc : A) : A :=
    Run.fold (G.vertices_of g) (G.succs_of g) visit starts acc.

  (** [visits g starts]: each vertex visited, in order, with the vertex it was
      reached from. *)
  Definition visits {W : Type} (g : G.graph W) (starts : list S.elt)
    : list (option S.elt * S.elt) :=
    Run.visits (G.vertices_of g) (G.succs_of g) starts.

  (** [order g starts]: the vertices visited, in order. *)
  Definition order {W : Type} (g : G.graph W) (starts : list S.elt) : list S.elt :=
    map snd (visits g starts).
End Traverse.

(** The extracted functions are right, for every graph that keeps the laws of
    the view, and every frontier that keeps its laws. *)
Module TraverseLaws (S : SetSig) (F : LawfulFrontierSig)
                    (G : LawfulViewSig with Definition elt := S.elt).
  Include Traverse S F G.
  Module Any := SearchLaws S F.

  (* The spec's view of [G]. *)
  Module I := ViewInstances G.
  Import I.

  Section Laws.
    Context {W : Type}.
    Implicit Types (g : G.graph W) (starts : list S.elt).

    (** No vertex is visited twice. *)
    Theorem order_nodup g starts : NoDup (order g starts).
    Proof. exact (Any.visits_nodup g starts). Qed.

    (** From vertices of a graph, the vertices visited are those that can be
        reached. *)
    Theorem order_spec g starts : G.inv g -> incl starts (G.vertices_of g) ->
      forall v, In v (order g starts) <-> reachable g starts v.
    Proof.
      intros Hwf Hst v. split.
      - exact (Any.visits_reachable g starts Hwf Hst v).
      - exact (Any.visits_complete g starts Hwf Hst v).
    Qed.

    (** The same, with Rocq's own "in zero steps or more" ([reachable_rt]). *)
    Corollary order_rt g starts : G.inv g -> incl starts (G.vertices_of g) ->
      forall v, In v (order g starts) <->
                exists s, In s starts /\ clos_refl_trans S.elt (edge g) s v.
    Proof. intros Hwf Hst v. rewrite order_spec by assumption. apply reachable_rt. Qed.

    (** The parent of a vertex was visited before it, and has an edge to it. A
        vertex with no parent is a start vertex. *)
    Theorem visits_parent g starts l1 p v l2 :
      visits g starts = l1 ++ (p, v) :: l2 ->
      match p with
      | None   => In v starts
      | Some u => In u (map snd l1) /\ In v (G.succs_of g u)
      end.
    Proof. exact (Any.visits_parent g starts l1 p v l2). Qed.

    (** A fold sees the visits in order, up to where it stops. *)
    Theorem fold_until_spec {A : Type} (visit : option S.elt -> S.elt -> A -> step A) g starts acc :
      fold_until visit g starts acc = Any.steps visit (visits g starts) acc.
    Proof. exact (Any.fold_until_spec g starts visit acc). Qed.

    (** A fold to the end is [fold_left] over the visits. *)
    Theorem fold_spec {A : Type} (visit : option S.elt -> S.elt -> A -> A) g starts acc :
      fold visit g starts acc
      = fold_left (fun a pv => visit (fst pv) (snd pv) a) (visits g starts) acc.
    Proof. exact (Any.fold_spec g starts visit acc). Qed.
  End Laws.
End TraverseLaws.
