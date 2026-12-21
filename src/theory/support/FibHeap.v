(** * A Fibonacci heap

    A purely functional Fibonacci heap, after the one in
    src/applic/legacy/heap.ml. It is a list of heap-ordered trees, the roots,
    with a pointer to a root with the least element:
<<
      Heap m [r1; r2]       m       r1     r2
                            |\      |
                            a b     c
>>
    - [insert] adds a tree of one node to the roots, and [merge] joins two
      lists of roots, the shorter onto the longer: neither links any trees.
    - [delete_min] takes out the least root, makes its children roots, and
      consolidates: it links roots of the same rank, the number of children,
      until no two have the same, the larger root under the smaller. Then it
      picks the least of the roots.
    - [decrease x y] gives [x] the priority of [y]. If that puts [y] before its
      parent, its subtree is cut and made a root. A node that has lost a child
      is marked, and when a marked node loses another, it is cut too: the
      cascading cuts that keep the trees bushy. Without pointers to the nodes,
      [decrease] first searches for [x], in time linear in the size of the
      heap; the trees it does not change are kept as they are, and the least
      root is picked again only among those it made.

    The ranks and the marks are only there for speed: what is proved does not
    depend on them. [Laws] proves the laws of spec/FibHeap.v: each operation
    does to the bag of elements what the model does (model/FibHeap.v), and the
    least element comes out first, for elements whose order is total and
    transitive. The time bounds of a Fibonacci heap are not proved.

    - [Core] is the code: the trees and every function on them.
    - [Make] is [Core] sealed with the spec's [FibHeapOf], extracted to OCaml
      as [Fibheap.Make]: its type [t] is abstract, so code outside can only
      build heaps with the operations, which keep the invariant. The order is
      the [leb] of its elements, fixed for each heap module: a max-heap is a
      min-heap with [leb] flipped, and the laws hold for it too, as the
      flipped order is total and transitive as well. Its [find_min] gives a
      greatest element, and its [decrease] raises one.
    - [Laws] proves the laws of [Core] ([LawfulFibHeapOf]), with the
      invariant [inv]: each tree is heap-ordered, and the pointer is to a
      least root. [invb] decides it, for tests.

    Usage, from OCaml:
[[
      module Min = Fibheap.Make (struct
        type t = int let leb = (<=) let equal = Int.equal end)
      module Max = Fibheap.Make (struct
        type t = int let leb x y = y <= x let equal = Int.equal end)

      Min.to_sorted (Min.of_list [3; 1; 4; 1; 5])   (* [1; 1; 3; 4; 5] *)
      Max.to_sorted (Max.of_list [3; 1; 4; 1; 5])   (* [5; 4; 3; 1; 1] *)
      Max.decrease 3 9 (Max.of_list [3; 1])         (* Some: 3 becomes 9 *)
]]
*)

From Stdlib Require Import List Bool Arith PeanoNat Permutation Sorted Lia.
Import ListNotations.
From Fungi.model Require Import FibHeap.
From Fungi.spec Require Import FibHeap.

(** The code of a Fibonacci heap of elements [E], with its representation
    open, for the proofs; [Make] is what the rest of the world sees. *)
Module Core (E : ElemSig).

  (** A tree: its root, its rank, whether it is marked, and its children. The
      rank is the number of children. A node is marked when it has lost a
      child since it last became a child itself. *)
  (* no eliminators: they would be extracted, and nothing uses them *)
  Local Unset Elimination Schemes.

  Inductive tree : Type := Node (x : E.t) (rank : nat) (mark : bool) (kids : list tree).

  (** A heap: empty, or a least root and the other roots. *)
  Inductive heap : Type := Empty | Heap (m : tree) (roots : list tree).

  (** A heap. *)
  Definition t : Type := heap.

  (** The element at the root of a tree. *)
  Definition root (u : tree) : E.t := let '(Node x _ _ _) := u in x.

  (** The rank of a tree. *)
  Definition rank (u : tree) : nat := let '(Node _ r _ _) := u in r.

  (** The tree of one node. *)
  Definition single (x : E.t) : tree := Node x 0 false [].

  (** [u], unmarked: what a child becomes when it is made a root. *)
  Definition unmark (u : tree) : tree := let '(Node x r _ ks) := u in Node x r false ks.

  (** [link u v]: the larger root of the two, made the first child of the
      smaller. *)
  Definition link (u v : tree) : tree :=
    let '(Node x r _ ks) := u in
    let '(Node y s _ ls) := v in
    if E.leb x y then Node x (S r) false (Node y s false ls :: ks)
    else Node y (S s) false (Node x r false ks :: ls).

  (** [meld u ts]: [u] added to [ts], a list of trees by increasing rank,
      linking it with any tree of the same rank, and the result with the next,
      and so on. *)
  Fixpoint meld (u : tree) (ts : list tree) : list tree :=
    match ts with
    | [] => [u]
    | v :: vs =>
        (* [Init.Nat.eqb], not [Nat.eqb], which extraction would leave behind
           an empty module [Nat] for (see Extract.v) *)
        if Init.Nat.eqb (rank u) (rank v) then meld (link u v) vs
        else if le_lt_dec (rank u) (rank v) then u :: ts
        else v :: meld u vs
    end.

  (** [consolidate ts]: the trees of [ts], linked until no two have the same
      rank. *)
  Definition consolidate (ts : list tree) : list tree :=
    fold_left (fun acc u => meld u acc) ts [].

  (** [pick m ts]: a tree with the least root of [m :: ts], and the others. *)
  Fixpoint pick (m : tree) (ts : list tree) : tree * list tree :=
    match ts with
    | [] => (m, [])
    | u :: us =>
        if E.leb (root m) (root u) then let '(b, r) := pick m us in (b, u :: r)
        else let '(b, r) := pick u us in (b, m :: r)
    end.

  (** The heap with the roots [ts]. *)
  Definition of_roots (ts : list tree) : heap :=
    match ts with
    | [] => Empty
    | u :: us => let '(m, rs) := pick u us in Heap m rs
    end.

  (** The heap with no elements. *)
  Definition empty : t := Empty.

  (** Whether a heap has no elements. *)
  Definition is_empty (h : t) : bool :=
    match h with Empty => true | Heap _ _ => false end.

  (** The number of nodes of a tree. *)
  Fixpoint tsize (u : tree) : nat :=
    let '(Node _ _ _ ks) := u in S (list_sum (map tsize ks)).

  (** [size h]: the number of elements of [h], in time linear in it. *)
  Definition size (h : t) : nat :=
    match h with Empty => 0 | Heap m rs => list_sum (map tsize (m :: rs)) end.

  (** [insert x h]: [h] with [x], as a new root, in constant time. *)
  Definition insert (x : E.t) (h : t) : t :=
    match h with
    | Empty => Heap (single x) []
    | Heap m rs =>
        if E.leb (root m) x then Heap m (single x :: rs) else Heap (single x) (m :: rs)
    end.

  (** [shorter l1 l2]: whether [l1] has no more trees than [l2], in time
      linear in the shorter. *)
  Fixpoint shorter (l1 l2 : list tree) : bool :=
    match l1, l2 with
    | [], _ => true
    | _, [] => false
    | _ :: l1, _ :: l2 => shorter l1 l2
    end.

  (** [join r1 r2]: the trees of both, in any order: the shorter list is
      added onto the longer, which is shared, not copied. *)
  Definition join (r1 r2 : list tree) : list tree :=
    if shorter r1 r2 then rev_append r1 r2 else rev_append r2 r1.

  (** [merge h1 h2]: the roots of both, in time linear in the fewer of
      them. *)
  Definition merge (h1 h2 : t) : t :=
    match h1, h2 with
    | Empty, _ => h2
    | _, Empty => h1
    | Heap m1 r1, Heap m2 r2 =>
        if E.leb (root m1) (root m2) then Heap m1 (m2 :: join r1 r2)
        else Heap m2 (m1 :: join r1 r2)
    end.

  (** [find_min h]: a least element of [h], in constant time. *)
  Definition find_min (h : t) : option E.t :=
    match h with Empty => None | Heap m _ => Some (root m) end.

  (** [delete_min h]: a least element of [h], and [h] without it: its
      children become roots, and the roots are consolidated. *)
  Definition delete_min (h : t) : option (E.t * t) :=
    match h with
    | Empty => None
    | Heap (Node x _ _ ks) rs => Some (x, of_roots (consolidate (map unmark ks ++ rs)))
    end.

  (** [dec_list f ts]: [f] on the first of the trees [ts] for which it gives
      something; [None] if it gives nothing for any. What [f] gives for a tree
      replaces it in [ts]. *)
  Fixpoint dec_list (f : tree -> option (list tree * list tree * bool)) (ts : list tree)
      : option (list tree * list tree * bool) :=
    match ts with
    | [] => None
    | u :: us =>
        match f u with
        | Some (u', cuts, lost) => Some (u' ++ us, cuts, lost)
        | None =>
            match dec_list f us with
            | Some (us', cuts, lost) => Some (u :: us', cuts, lost)
            | None => None
            end
        end
    end.

  (** [dec_tree x y p u]: [y] in place of the first [x] in [u], a child of a
      node [p]; [None] if [u] has no [x]. It gives what replaces [u] among the
      children of [p], none or one tree, the trees cut off, to be made roots,
      and whether [p] lost a child. The node of [x] is cut if [y] does not come
      after [p]. A node that loses a child is cut if it is marked, and marked
      if not. *)
  Fixpoint dec_tree (x y p : E.t) (u : tree) {struct u} : option (list tree * list tree * bool) :=
    let '(Node z r mk ks) := u in
    if E.equal z x then
      if E.leb p y then Some ([Node y r mk ks], [], false)
      else Some ([], [Node y r false ks], true)
    else
      match dec_list (dec_tree x y z) ks with
      | Some (ks', cuts, lost) =>
          let r' := if lost then pred r else r in
          if lost && mk then Some ([], Node z r' false ks' :: cuts, true)
          else Some ([Node z r' (mk || lost) ks'], cuts, false)
      | None => None
      end.

  (** [dec_root x y u]: [y] in place of the first [x] in a root [u]: what
      replaces [u], and the trees cut off, to be made roots; [None] if [u] has
      no [x]. *)
  Definition dec_root (x y : E.t) (u : tree) : option (tree * list tree) :=
    let '(Node z r mk ks) := u in
    if E.equal z x then Some (Node y r mk ks, [])
    else
      match dec_list (dec_tree x y z) ks with
      | Some (ks', cuts, lost) => Some (Node z (if lost then pred r else r) mk ks', cuts)
      | None => None
      end.

  (** [dec_roots x y seen ts]: [dec_root x y] on the first of the roots [ts]
      with an [x], and the other roots, with those of [seen]; [None] if none
      has an [x]. The roots before it are kept in [seen], so that the search
      takes no stack, and the roots after it are shared. *)
  Fixpoint dec_roots (x y : E.t) (seen ts : list tree) : option (tree * list tree * list tree) :=
    match ts with
    | [] => None
    | u :: us =>
        match dec_root x y u with
        | Some (u', cuts) => Some (u', cuts, rev_append seen us)
        | None => dec_roots x y (u :: seen) us
        end
    end.

  (** [decrease x y h]: [h] with [y] in place of [x]; [None] if [h] has no [x],
      or if [y] does not come before or with [x]. It searches the least root
      for [x], then the others. The other roots come after or with the least
      one, so the new least root is among the trees that changed and the old
      least root. *)
  Definition decrease (x y : E.t) (h : t) : option t :=
    if E.leb y x then
      match h with
      | Empty => None
      | Heap m rs =>
          match dec_root x y m with
          | Some (m', cuts) => let '(b, o) := pick m' cuts in Some (Heap b (o ++ rs))
          | None =>
              match dec_roots x y [] rs with
              | Some (u', cuts, rest) => let '(b, o) := pick m (u' :: cuts) in Some (Heap b (o ++ rest))
              | None => None
              end
          end
      end
    else None.

  (** [of_list l]: the heap of the elements of [l]. *)
  Definition of_list (l : list E.t) : t := fold_right insert empty l.

  (** The elements of a tree, root first. *)
  Fixpoint elems (u : tree) : list E.t :=
    let '(Node x _ _ ks) := u in x :: flat_map elems ks.

  (** [elements h]: the elements of [h], in no particular order. *)
  Definition elements (h : t) : list E.t :=
    match h with Empty => [] | Heap m rs => flat_map elems (m :: rs) end.

  (** [drain n h]: the first [n] elements to come out of [h]. *)
  Fixpoint drain (n : nat) (h : t) : list E.t :=
    match n with
    | 0 => []
    | S n =>
        match delete_min h with
        | None => []
        | Some (x, h') => x :: drain n h'
        end
    end.

  (** [to_sorted h]: the elements of [h], least first. *)
  Definition to_sorted (h : t) : list E.t := drain (size h) h.

  (** Whether each child of each node of [u] comes after or with it. *)
  Fixpoint orderedb (u : tree) : bool :=
    let '(Node x _ _ ks) := u in forallb (fun k => E.leb x (root k) && orderedb k) ks.

  (** Whether [h] keeps the invariant: its trees are heap-ordered, and the
      root that [Heap] points to comes before or with the others. *)
  Definition invb (h : t) : bool :=
    match h with
    | Empty => true
    | Heap m rs => forallb orderedb (m :: rs) && forallb (fun u => E.leb (root m) (root u)) rs
    end.
End Core.

(** A Fibonacci heap of elements [E]: [Core], with its type abstract. *)
Module Make (E : ElemSig) : FibHeapOf E.
  Include Core E.
End Make.

(** ** The laws *)

Module Laws (E : LawfulElemSig) <: LawfulFibHeapOf E.
  Include Core E.

  Lemma leb_refl x : E.leb x x = true.
  Proof. destruct (E.leb_total x x); assumption. Qed.

  Lemma leb_flip x y : E.leb x y = false -> E.leb y x = true.
  Proof. intro H. destruct (E.leb_total x y) as [H' | H']; [congruence | exact H']. Qed.

  Lemma equal_refl x : E.equal x x = true.
  Proof. apply E.equal_spec. reflexivity. Qed.

  Definition eq_dec (x y : E.t) : {x = y} + {x <> y}.
  Proof.
    destruct (E.equal x y) eqn:H; [left; apply E.equal_spec, H |].
    right. intro Hxy. apply E.equal_spec in Hxy. congruence.
  Defined.

  (** Two bags are the same when each element is in both as many times: this
      closes the goals about bags, from the ones in the context. *)
  Ltac perm :=
    rewrite ?flat_map_app in *;
    apply (Permutation_count_occ eq_dec);
    let w := fresh "w" in
    intro w;
    repeat match goal with
           | H : @Permutation E.t _ _ |- _ =>
               pose proof (proj1 (Permutation_count_occ eq_dec _ _) H w); clear H
           end;
    repeat match goal with H : count_occ _ _ _ = count_occ _ _ _ |- _ => revert H end;
    repeat progress (cbn [count_occ flat_map elems elements app single]; rewrite ?count_occ_app, ?flat_map_app);
    repeat match goal with |- context [eq_dec ?a ?b] => destruct (eq_dec a b) end;
    intros; lia.

  (** Induction on trees, with the hypothesis for each child. *)
  Fixpoint tree_ind' (P : tree -> Prop)
      (H : forall x r mk ks, Forall P ks -> P (Node x r mk ks)) (u : tree) : P u :=
    let '(Node x r mk ks) := u in
    H x r mk ks
      ((fix go (l : list tree) : Forall P l :=
          match l with
          | [] => Forall_nil _
          | k :: l => Forall_cons _ (tree_ind' P H k) (go l)
          end) ks).

  Lemma Forall_perm {X : Type} (P : X -> Prop) l l' : Permutation l l' -> Forall P l -> Forall P l'.
  Proof.
    rewrite !Forall_forall. intros Hp H z Hz. apply H. exact (Permutation_in _ (Permutation_sym Hp) Hz).
  Qed.

  Lemma perm_flat_map (l l' : list tree) :
    Permutation l l' -> Permutation (flat_map elems l) (flat_map elems l').
  Proof.
    induction 1; cbn; try reflexivity.
    - apply Permutation_app_head. assumption.
    - rewrite !app_assoc. apply Permutation_app_tail, Permutation_app_comm.
    - etransitivity; eassumption.
  Qed.

  (** *** Heap order *)

  (** Each child of a node comes after or with it, and is heap-ordered too. *)
  Inductive ordered : tree -> Prop :=
  | ordered_node x r mk ks :
      (forall k, In k ks -> E.leb x (root k) = true /\ ordered k) -> ordered (Node x r mk ks).

  (** The heaps that the operations make: their trees are heap-ordered, and
      the root that [Heap] points to comes before or with the others. *)
  Definition inv (h : t) : Prop :=
    match h with
    | Empty => True
    | Heap m rs => Forall ordered (m :: rs) /\ Forall (fun u => E.leb (root m) (root u) = true) rs
    end.

  Lemma ordered_inv x r mk ks :
    ordered (Node x r mk ks) <-> forall k, In k ks -> E.leb x (root k) = true /\ ordered k.
  Proof. split; [intro H; inversion H; assumption | apply ordered_node]. Qed.

  Lemma orderedb_spec u : orderedb u = true <-> ordered u.
  Proof.
    induction u as [x r mk ks IH] using tree_ind'. rewrite Forall_forall in IH.
    cbn [orderedb]. rewrite forallb_forall, ordered_inv.
    split; intros H k Hk; specialize (H k Hk).
    - apply andb_true_iff in H as [H1 H2]. split; [exact H1 | apply (IH k Hk); exact H2].
    - destruct H as [H1 H2]. apply andb_true_iff. split; [exact H1 | apply (IH k Hk); exact H2].
  Qed.

  Lemma invb_spec h : invb h = true <-> inv h.
  Proof.
    destruct h as [| m rs]; [cbn; split; auto |].
    change (forallb orderedb (m :: rs) && forallb (fun u => E.leb (root m) (root u)) rs = true <->
            Forall ordered (m :: rs) /\ Forall (fun u => E.leb (root m) (root u) = true) rs).
    rewrite andb_true_iff, !forallb_forall, !Forall_forall.
    split; intros [H1 H2]; split; intros u Hu;
      [apply orderedb_spec, H1, Hu | apply H2, Hu | apply orderedb_spec, H1, Hu | apply H2, Hu].
  Qed.

  Lemma ordered_relabel x r mk ks r' mk' : ordered (Node x r mk ks) -> ordered (Node x r' mk' ks).
  Proof. rewrite !ordered_inv. exact (fun H => H). Qed.

  Lemma single_ordered x : ordered (single x).
  Proof. apply ordered_node. intros k []. Qed.

  Lemma unmark_ordered u : ordered u -> ordered (unmark u).
  Proof. destruct u. apply ordered_relabel. Qed.

  (** The root of a heap-ordered tree comes before or with all of its
      elements. *)
  Lemma ordered_min u : ordered u -> forall y, In y (elems u) -> E.leb (root u) y = true.
  Proof.
    induction u as [x r mk ks IH] using tree_ind'. rewrite Forall_forall in IH.
    rewrite ordered_inv. intros Hok y Hy. cbn in Hy |- *. destruct Hy as [<- | Hy]; [apply leb_refl |].
    apply in_flat_map in Hy as (k & Hk & Hy). destruct (Hok k Hk) as [Hxk Hord].
    exact (E.leb_trans _ _ _ Hxk (IH k Hk Hord y Hy)).
  Qed.

  Lemma inv_min m rs : inv (Heap m rs) -> is_min E.leb (root m) (elements (Heap m rs)).
  Proof.
    cbn [inv elements]. intros [Hord Hroots]. rewrite Forall_forall in Hord, Hroots. split.
    - destruct m. cbn. left. reflexivity.
    - intros y Hy. cbn [flat_map] in Hy. apply in_app_or in Hy as [Hy | Hy].
      + exact (ordered_min m (Hord m (or_introl eq_refl)) y Hy).
      + apply in_flat_map in Hy as (u & Hu & Hy).
        apply (E.leb_trans _ (root u)); [exact (Hroots u Hu) |].
        exact (ordered_min u (Hord u (or_intror Hu)) y Hy).
  Qed.

  (** *** Linking and consolidating *)

  Lemma link_elems u v : Permutation (elems (link u v)) (elems u ++ elems v).
  Proof. destruct u as [x r mk ks], v as [y s ml ls]. cbn. destruct (E.leb x y); perm. Qed.

  Lemma link_ordered u v : ordered u -> ordered v -> ordered (link u v).
  Proof.
    destruct u as [x r mk ks], v as [y s ml ls]. cbn [link]. intros Hu Hv.
    destruct (E.leb x y) eqn:Hxy; apply ordered_node; intros k [<- | Hk].
    - split; [exact Hxy | exact (ordered_relabel _ _ _ _ _ _ Hv)].
    - rewrite ordered_inv in Hu. exact (Hu k Hk).
    - split; [exact (leb_flip _ _ Hxy) | exact (ordered_relabel _ _ _ _ _ _ Hu)].
    - rewrite ordered_inv in Hv. exact (Hv k Hk).
  Qed.

  Lemma meld_elems u ts : Permutation (flat_map elems (meld u ts)) (elems u ++ flat_map elems ts).
  Proof.
    revert u. induction ts as [| v vs IH]; intro u; cbn [meld].
    - perm.
    - destruct (Init.Nat.eqb (rank u) (rank v)); [| destruct (le_lt_dec (rank u) (rank v))].
      + pose proof (IH (link u v)). pose proof (link_elems u v). perm.
      + perm.
      + pose proof (IH u). perm.
  Qed.

  Lemma meld_ordered u ts : ordered u -> Forall ordered ts -> Forall ordered (meld u ts).
  Proof.
    revert u. induction ts as [| v vs IH]; intros u Hu Hts; cbn [meld]; [constructor; auto |].
    inversion Hts as [| ? ? Hv Hvs]; subst.
    destruct (Init.Nat.eqb (rank u) (rank v)); [| destruct (le_lt_dec (rank u) (rank v))].
    - apply IH; [apply link_ordered |]; assumption.
    - constructor; assumption.
    - constructor; [assumption | apply IH; assumption].
  Qed.

  Lemma consolidate_elems ts : Permutation (flat_map elems (consolidate ts)) (flat_map elems ts).
  Proof.
    unfold consolidate.
    enough (G : forall acc, Permutation (flat_map elems (fold_left (fun acc u => meld u acc) ts acc))
                                        (flat_map elems acc ++ flat_map elems ts))
      by exact (G []).
    induction ts as [| u us IH]; intro acc; cbn [fold_left].
    - perm.
    - pose proof (IH (meld u acc)). pose proof (meld_elems u acc). perm.
  Qed.

  Lemma consolidate_ordered ts : Forall ordered ts -> Forall ordered (consolidate ts).
  Proof.
    unfold consolidate.
    enough (G : forall acc, Forall ordered acc -> Forall ordered ts ->
                            Forall ordered (fold_left (fun acc u => meld u acc) ts acc))
      by (intro Hts; exact (G [] (Forall_nil _) Hts)).
    induction ts as [| u us IH]; intros acc Hacc Hts; cbn [fold_left]; [exact Hacc |].
    inversion Hts as [| ? ? Hu Hus]; subst. apply IH; [apply meld_ordered |]; assumption.
  Qed.

  (** *** Picking the least root *)

  Lemma pick_spec m ts b rs : pick m ts = (b, rs) ->
    Permutation (b :: rs) (m :: ts) /\ Forall (fun u => E.leb (root b) (root u) = true) (m :: ts).
  Proof.
    revert m b rs. induction ts as [| u us IH]; intros m b rs H; cbn in H.
    - inversion H; subst. split; [reflexivity | constructor; [apply leb_refl | constructor]].
    - destruct (E.leb (root m) (root u)) eqn:Hmu.
      + destruct (pick m us) as [b' r'] eqn:Hp. inversion H; subst.
        destruct (IH m b r' Hp) as [Hperm Hall]. inversion Hall as [| ? ? Hbm Hbus]; subst. split.
        * etransitivity; [apply perm_swap |]. etransitivity; [apply perm_skip, Hperm |]. apply perm_swap.
        * constructor; [exact Hbm | constructor; [exact (E.leb_trans _ _ _ Hbm Hmu) | exact Hbus]].
      + destruct (pick u us) as [b' r'] eqn:Hp. inversion H; subst.
        destruct (IH u b r' Hp) as [Hperm Hall]. inversion Hall as [| ? ? Hbu Hbus]; subst. split.
        * etransitivity; [apply perm_swap |]. apply perm_skip, Hperm.
        * constructor; [exact (E.leb_trans _ _ _ Hbu (leb_flip _ _ Hmu)) | exact Hall].
  Qed.

  Lemma of_roots_elems ts : Permutation (elements (of_roots ts)) (flat_map elems ts).
  Proof.
    destruct ts as [| u us]; cbn [of_roots]; [reflexivity |].
    destruct (pick u us) as [b rs] eqn:Hp. apply perm_flat_map, (pick_spec u us b rs Hp).
  Qed.

  Lemma of_roots_inv ts : Forall ordered ts -> inv (of_roots ts).
  Proof.
    destruct ts as [| u us]; cbn [of_roots]; [intros _; exact I |].
    destruct (pick u us) as [b rs] eqn:Hp. destruct (pick_spec u us b rs Hp) as [Hperm Hall].
    intro Hord. split.
    - exact (Forall_perm _ _ _ (Permutation_sym Hperm) Hord).
    - pose proof (Forall_perm _ _ _ (Permutation_sym Hperm) Hall) as H. inversion H. assumption.
  Qed.

  (** *** Building heaps *)

  Lemma inv_empty : inv empty.
  Proof. exact I. Qed.

  Lemma inv_insert x h : inv h -> inv (insert x h).
  Proof.
    destruct h as [| m rs]; cbn [insert inv].
    - intros _. split; constructor; [apply single_ordered | constructor].
    - intros [Hord Hroots]. inversion Hord as [| ? ? Hm Hrs]; subst.
      destruct (E.leb (root m) x) eqn:Hmx; split.
      + constructor; [exact Hm | constructor; [apply single_ordered | exact Hrs]].
      + constructor; [exact Hmx | exact Hroots].
      + constructor; [apply single_ordered | exact Hord].
      + pose proof (leb_flip _ _ Hmx) as Hxm. constructor; [exact Hxm |].
        rewrite Forall_forall in *. intros u Hu. exact (E.leb_trans _ _ _ Hxm (Hroots u Hu)).
  Qed.

  Lemma join_perm r1 r2 : Permutation (join r1 r2) (r1 ++ r2).
  Proof.
    unfold join. destruct (shorter r1 r2); rewrite rev_append_rev.
    - apply Permutation_app_tail. symmetry. apply Permutation_rev.
    - etransitivity; [| apply Permutation_app_comm]. apply Permutation_app_tail. symmetry. apply Permutation_rev.
  Qed.

  Lemma join_in u r1 r2 : In u (join r1 r2) -> In u (r1 ++ r2).
  Proof. apply Permutation_in, join_perm. Qed.

  Lemma inv_merge h1 h2 : inv h1 -> inv h2 -> inv (merge h1 h2).
  Proof.
    destruct h1 as [| m1 r1], h2 as [| m2 r2]; cbn [merge]; auto.
    cbn [inv]. rewrite !Forall_forall. intros [O1 R1] [O2 R2].
    destruct (E.leb (root m1) (root m2)) eqn:H12; split; rewrite Forall_forall.
    - intros u [<- | [<- | Hu]]; [apply O1; left; reflexivity | apply O2; left; reflexivity |].
      apply join_in, in_app_or in Hu as [Hu | Hu]; [apply O1 | apply O2]; right; exact Hu.
    - intros u [<- | Hu]; [exact H12 |].
      apply join_in, in_app_or in Hu as [Hu | Hu]; [exact (R1 u Hu) | exact (E.leb_trans _ _ _ H12 (R2 u Hu))].
    - intros u [<- | [<- | Hu]]; [apply O2; left; reflexivity | apply O1; left; reflexivity |].
      apply join_in, in_app_or in Hu as [Hu | Hu]; [apply O1 | apply O2]; right; exact Hu.
    - pose proof (leb_flip _ _ H12) as H21. intros u [<- | Hu]; [exact H21 |].
      apply join_in, in_app_or in Hu as [Hu | Hu]; [exact (E.leb_trans _ _ _ H21 (R1 u Hu)) | exact (R2 u Hu)].
  Qed.

  Lemma elements_empty : elements empty = pq_empty.
  Proof. reflexivity. Qed.

  Lemma elements_insert x h : Permutation (elements (insert x h)) (pq_insert x (elements h)).
  Proof.
    unfold pq_insert. destruct h as [| m rs]; cbn [insert elements]; [perm |].
    destruct (E.leb (root m) x); cbn [single]; perm.
  Qed.

  Lemma elements_merge h1 h2 :
    Permutation (elements (merge h1 h2)) (pq_merge (elements h1) (elements h2)).
  Proof.
    unfold pq_merge. destruct h1 as [| m1 r1], h2 as [| m2 r2]; cbn [merge elements]; [perm .. |].
    pose proof (perm_flat_map _ _ (join_perm r1 r2)). destruct (E.leb (root m1) (root m2)); perm.
  Qed.

  Lemma inv_of_list l : inv (of_list l).
  Proof. induction l as [| x l IH]; [exact I | apply inv_insert, IH]. Qed.

  Lemma elements_of_list l : Permutation (elements (of_list l)) l.
  Proof.
    induction l as [| x l IH]; [reflexivity |]. unfold of_list. cbn [fold_right]. fold (of_list l).
    etransitivity; [apply elements_insert |]. apply perm_skip, IH.
  Qed.

  Lemma is_empty_spec h : is_empty h = true <-> elements h = [].
  Proof. destruct h as [| [x r mk ks] rs]; cbn; split; congruence. Qed.

  Lemma list_sum_cons n l : list_sum (n :: l) = n + list_sum l.
  Proof. reflexivity. Qed.

  Lemma tsize_elems u : tsize u = length (elems u).
  Proof.
    induction u as [x r mk ks IH] using tree_ind'. cbn [tsize elems length]. f_equal.
    induction IH as [| k ks Hk _ IHks]; [reflexivity |].
    cbn [map flat_map]. rewrite list_sum_cons, length_app, Hk, IHks. reflexivity.
  Qed.

  Lemma tsizes_elems ts : list_sum (map tsize ts) = length (flat_map elems ts).
  Proof.
    induction ts as [| u us IH]; [reflexivity |].
    cbn [map flat_map]. rewrite list_sum_cons, length_app, tsize_elems, IH. reflexivity.
  Qed.

  Lemma size_spec h : size h = length (elements h).
  Proof. destruct h as [| m rs]; [reflexivity | apply tsizes_elems]. Qed.

  (** *** The least element *)

  Lemma find_min_none h : find_min h = None <-> elements h = [].
  Proof. destruct h as [| [x r mk ks] rs]; cbn; split; congruence. Qed.

  Lemma find_min_some h m : inv h -> find_min h = Some m -> is_min E.leb m (elements h).
  Proof.
    destruct h as [| u rs]; cbn [find_min]; [discriminate |].
    intros Hinv E. inversion E; subst. exact (inv_min u rs Hinv).
  Qed.

  Lemma delete_min_none h : delete_min h = None <-> elements h = [].
  Proof. destruct h as [| [x r mk ks] rs]; cbn; split; congruence. Qed.

  Lemma unmark_elems ks : flat_map elems (map unmark ks) = flat_map elems ks.
  Proof. induction ks as [| [x r mk ls] ks IH]; cbn; [reflexivity | rewrite IH; reflexivity]. Qed.

  Lemma delete_min_some h m h' : delete_min h = Some (m, h') ->
    find_min h = Some m /\ Permutation (elements h') (pq_delete_min E.equal m (elements h)).
  Proof.
    destruct h as [| [x r mk ks] rs]; cbn [delete_min]; [discriminate |].
    intro E. inversion E; subst. split; [reflexivity |].
    unfold pq_delete_min. cbn [elements flat_map elems app remove_one]. rewrite equal_refl.
    etransitivity; [apply of_roots_elems |]. etransitivity; [apply consolidate_elems |].
    rewrite flat_map_app, unmark_elems. reflexivity.
  Qed.

  Lemma inv_delete_min h m h' : inv h -> delete_min h = Some (m, h') -> inv h'.
  Proof.
    destruct h as [| [x r mk ks] rs]; cbn [delete_min inv]; [discriminate |].
    intros [Hord _] E. inversion E; subst. apply of_roots_inv, consolidate_ordered.
    inversion Hord as [| ? ? Hm Hrs]; subst. apply Forall_app. split; [| exact Hrs].
    apply Forall_map, Forall_forall. intros k Hk. apply unmark_ordered.
    rewrite ordered_inv in Hm. exact (proj2 (Hm k Hk)).
  Qed.

  (** *** Decreasing an element *)

  Section Decrease.
    Variables x y : E.t.

    (** The children [ts] of a node [p]. *)
    Definition kids_ok (p : E.t) (ts : list tree) : Prop :=
      forall k, In k ts -> E.leb p (root k) = true /\ ordered k.

    Lemma kids_ok_node p ts r mk : kids_ok p ts -> ordered (Node p r mk ts).
    Proof. intro H. apply ordered_node. exact H. Qed.

    Lemma some_in_dec ts (o : option (list tree * list tree * bool)) :
      (o = None <-> ~ In x (flat_map elems ts)) -> o <> None -> In x (flat_map elems ts).
    Proof.
      intros Hiff Hs. destruct (in_dec eq_dec x (flat_map elems ts)) as [Hin | Hn]; [exact Hin |].
      apply Hiff in Hn. contradiction.
    Qed.

    (** Adding [y] to the old trees gives what adding [x] to the new ones
        does. *)
    Lemma dec_list_elems_of ts :
      (forall u, In u ts -> forall p u' cuts lost, dec_tree x y p u = Some (u', cuts, lost) ->
         Permutation (y :: elems u) (x :: flat_map elems u' ++ flat_map elems cuts)) ->
      forall p ts' cuts lost, dec_list (dec_tree x y p) ts = Some (ts', cuts, lost) ->
        Permutation (y :: flat_map elems ts) (x :: flat_map elems ts' ++ flat_map elems cuts).
    Proof.
      induction ts as [| u us IH]; intros Ht p ts' cuts lost H; cbn [dec_list] in H; [discriminate |].
      destruct (dec_tree x y p u) as [[[u' c] l] |] eqn:Hu.
      - injection H as <- <- <-. pose proof (Ht u (or_introl eq_refl) p u' c l Hu). perm.
      - destruct (dec_list (dec_tree x y p) us) as [[[us' c] l] |] eqn:Hus; [| discriminate].
        injection H as <- <- <-.
        pose proof (IH (fun v Hv => Ht v (or_intror Hv)) p us' c l Hus). perm.
    Qed.

    Lemma dec_tree_elems u : forall p u' cuts lost, dec_tree x y p u = Some (u', cuts, lost) ->
      Permutation (y :: elems u) (x :: flat_map elems u' ++ flat_map elems cuts).
    Proof.
      induction u as [z r mk ks IH] using tree_ind'. rewrite Forall_forall in IH.
      intros p u' cuts lost H. cbn [dec_tree] in H.
      destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z. destruct (E.leb p y); inversion H; subst; perm.
      - destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |] eqn:Hk; [| discriminate].
        pose proof (dec_list_elems_of ks IH z ks' c' l' Hk). destruct (l' && mk); inversion H; subst; perm.
    Qed.

    Lemma dec_list_elems ts : forall p ts' cuts lost, dec_list (dec_tree x y p) ts = Some (ts', cuts, lost) ->
      Permutation (y :: flat_map elems ts) (x :: flat_map elems ts' ++ flat_map elems cuts).
    Proof. apply dec_list_elems_of. intros u _. apply dec_tree_elems. Qed.

    Lemma dec_list_none_of ts :
      (forall u, In u ts -> forall p, dec_tree x y p u = None <-> ~ In x (elems u)) ->
      forall p, dec_list (dec_tree x y p) ts = None <-> ~ In x (flat_map elems ts).
    Proof.
      induction ts as [| u us IH]; intros Ht p; cbn [dec_list flat_map]; [split; [intros _ [] | reflexivity] |].
      destruct (dec_tree x y p u) as [[[u' c] l] |] eqn:Hu.
      - split; [discriminate |]. intro Hn. exfalso. apply Hn. apply in_or_app. left.
        destruct (in_dec eq_dec x (elems u)) as [Hin | Hn']; [exact Hin |].
        apply (Ht u (or_introl eq_refl) p) in Hn'. congruence.
      - apply (Ht u (or_introl eq_refl) p) in Hu.
        pose proof (IH (fun v Hv => Ht v (or_intror Hv)) p) as IHp.
        destruct (dec_list (dec_tree x y p) us) as [[[us' c] l] |] eqn:Hus.
        + split; [discriminate |]. intro Hn. exfalso. apply Hn. apply in_or_app. right.
          apply (some_in_dec us (Some (us', c, l))); [exact IHp | discriminate].
        + clear Hus. pose proof (proj1 IHp eq_refl) as Hus. split; [| reflexivity]. intros _ Hin.
          apply in_app_or in Hin as [Hin | Hin]; [exact (Hu Hin) | exact (Hus Hin)].
    Qed.

    Lemma dec_tree_none u : forall p, dec_tree x y p u = None <-> ~ In x (elems u).
    Proof.
      induction u as [z r mk ks IH] using tree_ind'. rewrite Forall_forall in IH.
      intro p. cbn [dec_tree elems In]. destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z.
        split; [destruct (E.leb p y); discriminate | intro Hn; exfalso; apply Hn; left; reflexivity].
      - assert (Hzx : z <> x) by (intros ->; rewrite equal_refl in Ezx; discriminate).
        pose proof (dec_list_none_of ks IH z) as Hks.
        destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |] eqn:Hk.
        + split; [destruct (l' && mk); discriminate |]. intro Hn. exfalso. apply Hn. right.
          apply (some_in_dec ks (Some (ks', c', l'))); [exact Hks | discriminate].
        + clear Hk. pose proof (proj1 Hks eq_refl) as Hk. split; [| reflexivity]. intros _ [Hz | Hin]; [exact (Hzx Hz) | exact (Hk Hin)].
    Qed.

    Lemma dec_list_none ts : forall p, dec_list (dec_tree x y p) ts = None <-> ~ In x (flat_map elems ts).
    Proof. apply dec_list_none_of. intros u _. apply dec_tree_none. Qed.

    (** [y] in place of [x] keeps the children of [p] heap-ordered, and the
        trees cut off too. *)
    Lemma dec_list_ordered_of ts :
      (forall u, In u ts -> forall p u' cuts lost, ordered u -> E.leb p (root u) = true ->
         E.leb y x = true -> dec_tree x y p u = Some (u', cuts, lost) ->
         kids_ok p u' /\ Forall ordered cuts) ->
      forall p ts' cuts lost, kids_ok p ts -> E.leb y x = true ->
        dec_list (dec_tree x y p) ts = Some (ts', cuts, lost) -> kids_ok p ts' /\ Forall ordered cuts.
    Proof.
      induction ts as [| u us IH]; intros Ht p ts' cuts lost Hok Hyx H; cbn [dec_list] in H; [discriminate |].
      assert (Hus : kids_ok p us) by (intros k Hk; exact (Hok k (or_intror Hk))).
      destruct (Hok u (or_introl eq_refl)) as [Hpu Hu].
      destruct (dec_tree x y p u) as [[[u' c] l] |] eqn:Hdu.
      - injection H as <- <- <-. destruct (Ht u (or_introl eq_refl) p u' c l Hu Hpu Hyx Hdu) as [Hu' Hc].
        split; [| exact Hc]. intros k Hk. apply in_app_or in Hk as [Hk | Hk]; [exact (Hu' k Hk) | exact (Hus k Hk)].
      - destruct (dec_list (dec_tree x y p) us) as [[[us' c] l] |] eqn:Hdus; [| discriminate].
        injection H as <- <- <-.
        destruct (IH (fun v Hv => Ht v (or_intror Hv)) p us' c l Hus Hyx Hdus) as [Hus' Hc].
        split; [| exact Hc]. intros k [<- | Hk]; [exact (conj Hpu Hu) | exact (Hus' k Hk)].
    Qed.

    Lemma dec_tree_ordered u : forall p u' cuts lost, ordered u -> E.leb p (root u) = true ->
      E.leb y x = true -> dec_tree x y p u = Some (u', cuts, lost) -> kids_ok p u' /\ Forall ordered cuts.
    Proof.
      induction u as [z r mk ks IH] using tree_ind'. rewrite Forall_forall in IH.
      intros p u' cuts lost Hz Hpz Hyx H. cbn [dec_tree] in H. cbn [root] in Hpz.
      rewrite ordered_inv in Hz. destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z.
        assert (Hy : kids_ok y ks).
        { intros k Hk. destruct (Hz k Hk) as [Hxk Hk']. exact (conj (E.leb_trans _ _ _ Hyx Hxk) Hk'). }
        destruct (E.leb p y) eqn:Hpy; inversion H; subst.
        + split; [| constructor]. intros k [<- | []]. exact (conj Hpy (kids_ok_node _ _ _ _ Hy)).
        + split; [intros k [] |]. constructor; [exact (kids_ok_node _ _ _ _ Hy) | constructor].
      - destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |] eqn:Hk; [| discriminate].
        destruct (dec_list_ordered_of ks IH z ks' c' l' Hz Hyx Hk) as [Hks' Hc'].
        destruct (l' && mk); inversion H; subst.
        + split; [intros k [] |]. constructor; [exact (kids_ok_node _ _ _ _ Hks') | exact Hc'].
        + split; [| exact Hc']. intros k [<- | []]. exact (conj Hpz (kids_ok_node _ _ _ _ Hks')).
    Qed.

    Lemma dec_list_ordered ts : forall p ts' cuts lost, kids_ok p ts -> E.leb y x = true ->
      dec_list (dec_tree x y p) ts = Some (ts', cuts, lost) -> kids_ok p ts' /\ Forall ordered cuts.
    Proof. apply dec_list_ordered_of. intros u _. apply dec_tree_ordered. Qed.

    Lemma dec_root_elems u u' cuts : dec_root x y u = Some (u', cuts) ->
      Permutation (y :: elems u) (x :: elems u' ++ flat_map elems cuts).
    Proof.
      destruct u as [z r mk ks]. cbn [dec_root]. intro H. destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z. injection H as <- <-. perm.
      - destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |] eqn:Hk; [| discriminate].
        injection H as <- <-. pose proof (dec_list_elems ks z ks' c' l' Hk). perm.
    Qed.

    Lemma dec_root_none u : dec_root x y u = None <-> ~ In x (elems u).
    Proof.
      destruct u as [z r mk ks]. cbn [dec_root elems In]. destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z. split; [discriminate | intro Hn; exfalso; apply Hn; left; reflexivity].
      - assert (Hzx : z <> x) by (intros ->; rewrite equal_refl in Ezx; discriminate).
        pose proof (dec_list_none ks z) as Hks.
        destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |] eqn:Hk.
        + split; [discriminate |]. intro Hn. exfalso. apply Hn. right.
          apply (some_in_dec ks (Some (ks', c', l'))); [exact Hks | discriminate].
        + clear Hk. pose proof (proj1 Hks eq_refl) as Hk. split; [| reflexivity].
          intros _ [Hz | Hin]; [exact (Hzx Hz) | exact (Hk Hin)].
    Qed.

    Lemma dec_root_ordered u u' cuts : ordered u -> E.leb y x = true ->
      dec_root x y u = Some (u', cuts) -> ordered u' /\ Forall ordered cuts.
    Proof.
      destruct u as [z r mk ks]. cbn [dec_root]. intros Hz Hyx H. rewrite ordered_inv in Hz.
      destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z. injection H as <- <-. split; [| constructor].
        apply ordered_node. intros k Hk. destruct (Hz k Hk) as [Hxk Hk'].
        exact (conj (E.leb_trans _ _ _ Hyx Hxk) Hk').
      - destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |] eqn:Hk; [| discriminate].
        injection H as <- <-. destruct (dec_list_ordered ks z ks' c' l' Hz Hyx Hk) as [Hks' Hc'].
        exact (conj (kids_ok_node _ _ _ _ Hks') Hc').
    Qed.

    (** What replaces a root comes before or with it. *)
    Lemma dec_root_first u u' cuts : E.leb y x = true ->
      dec_root x y u = Some (u', cuts) -> E.leb (root u') (root u) = true.
    Proof.
      destruct u as [z r mk ks]. cbn [dec_root]. intros Hyx H. destruct (E.equal z x) eqn:Ezx.
      - apply E.equal_spec in Ezx. subst z. injection H as <- <-. exact Hyx.
      - destruct (dec_list (dec_tree x y z) ks) as [[[ks' c'] l'] |]; [| discriminate].
        injection H as <- <-. apply leb_refl.
    Qed.

    Lemma dec_roots_some ts : forall seen u' cuts rest, dec_roots x y seen ts = Some (u', cuts, rest) ->
      exists u, dec_root x y u = Some (u', cuts) /\ Permutation (seen ++ ts) (u :: rest).
    Proof.
      induction ts as [| u us IH]; intros seen u' cuts rest H; cbn [dec_roots] in H; [discriminate |].
      destruct (dec_root x y u) as [[v c] |] eqn:Hu.
      - injection H as <- <- <-. exists u. split; [exact Hu |].
        rewrite rev_append_rev. etransitivity; [symmetry; apply Permutation_middle |].
        apply perm_skip, Permutation_app_tail, Permutation_rev.
      - destruct (IH (u :: seen) u' cuts rest H) as (w & Hw & Hp). exists w. split; [exact Hw |].
        etransitivity; [| exact Hp]. cbn [app]. symmetry. apply Permutation_middle.
    Qed.

    Lemma dec_roots_none ts : forall seen, dec_roots x y seen ts = None <-> ~ In x (flat_map elems ts).
    Proof.
      induction ts as [| u us IH]; intro seen; cbn [dec_roots flat_map]; [split; [intros _ [] | reflexivity] |].
      pose proof (dec_root_none u) as Hu.
      destruct (dec_root x y u) as [[v c] |] eqn:Hd.
      - split; [discriminate |]. intro Hn. exfalso. apply Hn. apply in_or_app. left.
        destruct (in_dec eq_dec x (elems u)) as [Hin | Hn']; [exact Hin |]. apply Hu in Hn'. discriminate.
      - rewrite (IH (u :: seen)). pose proof (proj1 Hu eq_refl) as Hx.
        split; intros Hn Hin; [apply in_app_or in Hin as [Hin | Hin]; [exact (Hx Hin) | exact (Hn Hin)] |].
        apply Hn, in_or_app. right. exact Hin.
    Qed.
  End Decrease.

  Lemma decrease_none x y h :
    decrease x y h = None <-> ~ In x (elements h) \/ E.leb y x = false.
  Proof.
    unfold decrease. destruct (E.leb y x) eqn:Hyx; [| split; [intros _; right; reflexivity | reflexivity]].
    destruct h as [| m rs]; cbn [elements flat_map].
    - split; [intros _; left; intros [] | reflexivity].
    - pose proof (dec_root_none x y m) as Hm. pose proof (dec_roots_none x y rs []) as Hr.
      destruct (dec_root x y m) as [[m' cuts] |] eqn:Hd.
      + destruct (pick m' cuts). split; [discriminate |]. intros [Hn | Hf]; [| discriminate].
        exfalso. apply Hn, in_or_app. left.
        destruct (in_dec eq_dec x (elems m)) as [Hin | Hn']; [exact Hin |]. apply Hm in Hn'. discriminate.
      + pose proof (proj1 Hm eq_refl) as Hxm.
        destruct (dec_roots x y [] rs) as [[[u' cuts] rest] |] eqn:Hds.
        * destruct (pick m (u' :: cuts)). split; [discriminate |]. intros [Hn | Hf]; [| discriminate].
          exfalso. apply Hn, in_or_app. right.
          destruct (in_dec eq_dec x (flat_map elems rs)) as [Hin | Hn']; [exact Hin |]. apply Hr in Hn'. discriminate.
        * pose proof (proj1 Hr eq_refl) as Hxr. split; [| reflexivity]. intros _. left.
          intro Hin. apply in_app_or in Hin as [Hin | Hin]; [exact (Hxm Hin) | exact (Hxr Hin)].
  Qed.

  Lemma decrease_some x y h h' : decrease x y h = Some h' ->
    Permutation (elements h') (pq_decrease E.equal x y (elements h)).
  Proof.
    unfold decrease. destruct (E.leb y x); [| discriminate].
    destruct h as [| m rs]; [discriminate |].
    intro E. apply (swap_decrease E.equal E.equal_spec).
    - destruct (in_dec eq_dec x (elements (Heap m rs))) as [Hin | Hn]; [exact Hin |].
      exfalso. cbn [elements flat_map] in Hn.
      destruct (dec_root x y m) as [[m' cuts] |] eqn:Hd.
      + apply Hn, in_or_app. left.
        destruct (in_dec eq_dec x (elems m)) as [Hin | Hn']; [exact Hin |].
        apply (dec_root_none x y) in Hn'. congruence.
      + destruct (dec_roots x y [] rs) as [[[u' cuts] rest] |] eqn:Hds; [| discriminate].
        apply Hn, in_or_app. right.
        destruct (in_dec eq_dec x (flat_map elems rs)) as [Hin | Hn']; [exact Hin |].
        apply (dec_roots_none x y rs []) in Hn'. congruence.
    - destruct (dec_root x y m) as [[m' cuts] |] eqn:Hd.
      + destruct (pick m' cuts) as [b o] eqn:Hp. injection E as <-.
        pose proof (dec_root_elems x y m m' cuts Hd).
        pose proof (perm_flat_map _ _ (proj1 (pick_spec m' cuts b o Hp))). perm.
      + destruct (dec_roots x y [] rs) as [[[u' cuts] rest] |] eqn:Hds; [| discriminate].
        destruct (pick m (u' :: cuts)) as [b o] eqn:Hp. injection E as <-.
        destruct (dec_roots_some x y rs [] u' cuts rest Hds) as (u & Hu & Hrs).
        pose proof (dec_root_elems x y u u' cuts Hu).
        pose proof (perm_flat_map _ _ Hrs).
        pose proof (perm_flat_map _ _ (proj1 (pick_spec m (u' :: cuts) b o Hp))). perm.
  Qed.

  Lemma inv_decrease x y h h' : inv h -> decrease x y h = Some h' -> inv h'.
  Proof.
    unfold decrease. destruct (E.leb y x) eqn:Hyx; [| discriminate].
    destruct h as [| m rs]; [discriminate |]. intros [Hord Hroots].
    inversion Hord as [| ? ? Hm Hrs]; subst.
    destruct (dec_root x y m) as [[m' cuts] |] eqn:Hd.
    - destruct (pick m' cuts) as [b o] eqn:Hp. intro E. injection E as <-.
      destruct (pick_spec m' cuts b o Hp) as [Hperm Hall].
      destruct (dec_root_ordered x y m m' cuts Hm Hyx Hd) as [Hm' Hc].
      pose proof (Forall_perm _ _ _ (Permutation_sym Hperm) (Forall_cons _ Hm' Hc)) as Hbo.
      pose proof (Forall_perm _ _ _ (Permutation_sym Hperm) Hall) as Hbo'.
      inversion Hbo as [| ? ? Hb Ho]; subst. inversion Hbo' as [| ? ? _ Ho']; subst.
      inversion Hall as [| ? ? Hbm' _]; subst.
      pose proof (E.leb_trans _ _ _ Hbm' (dec_root_first x y m m' cuts Hyx Hd)) as Hbm.
      split; [constructor; [exact Hb |]; apply Forall_app; split; assumption |].
      apply Forall_app. split; [exact Ho' |]. rewrite Forall_forall in Hroots |- *. intros u Hu. exact (E.leb_trans _ _ _ Hbm (Hroots u Hu)).
    - destruct (dec_roots x y [] rs) as [[[u' cuts] rest] |] eqn:Hds; [| discriminate].
      destruct (pick m (u' :: cuts)) as [b o] eqn:Hp. intro E. injection E as <-.
      destruct (dec_roots_some x y rs [] u' cuts rest Hds) as (u & Hu & Hperm_rs). cbn [app] in Hperm_rs.
      pose proof (Forall_perm _ _ _ Hperm_rs Hrs) as Hurest. inversion Hurest as [| ? ? Hou Hrest]; subst.
      pose proof (Forall_perm _ _ _ Hperm_rs Hroots) as Hr'. inversion Hr' as [| ? ? _ Hrest']; subst.
      destruct (pick_spec m (u' :: cuts) b o Hp) as [Hperm Hall].
      destruct (dec_root_ordered x y u u' cuts Hou Hyx Hu) as [Hu' Hc].
      pose proof (Forall_perm _ _ _ (Permutation_sym Hperm) (Forall_cons _ Hm (Forall_cons _ Hu' Hc))) as Hbo.
      pose proof (Forall_perm _ _ _ (Permutation_sym Hperm) Hall) as Hbo'.
      inversion Hbo as [| ? ? Hb Ho]; subst. inversion Hbo' as [| ? ? _ Ho']; subst.
      inversion Hall as [| ? ? Hbm _]; subst.
      split; [constructor; [exact Hb |]; apply Forall_app; split; assumption |].
      apply Forall_app. split; [exact Ho' |]. rewrite Forall_forall in Hrest' |- *. intros v Hv. exact (E.leb_trans _ _ _ Hbm (Hrest' v Hv)).
  Qed.

  (** *** Sorting *)

  Lemma drain_spec n : forall h, inv h -> length (elements h) <= n ->
    StronglySorted (pq_le E.leb) (drain n h) /\ Permutation (drain n h) (elements h).
  Proof.
    induction n as [| n IH]; intros h Hinv Hlen; cbn [drain].
    - destruct (elements h); [split; constructor | cbn in Hlen; lia].
    - destruct (delete_min h) as [[m h'] |] eqn:Hd.
      + destruct (delete_min_some h m h' Hd) as [Hf Hp]. unfold pq_delete_min in Hp.
        destruct (find_min_some h m Hinv Hf) as [Hin Hle].
        pose proof (remove_one_perm E.equal E.equal_spec m (elements h) Hin) as Hr.
        assert (Hh : Permutation (elements h) (m :: elements h')) by perm.
        destruct (IH h' (inv_delete_min h m h' Hinv Hd)) as [Hs Hp'].
        { apply Permutation_length in Hh. cbn in Hh. lia. }
        split.
        * constructor; [exact Hs |]. apply Forall_forall. intros z Hz. apply Hle.
          apply (Permutation_in _ (Permutation_sym Hh)). right. exact (Permutation_in _ Hp' Hz).
        * etransitivity; [apply perm_skip, Hp' | symmetry; exact Hh].
      + apply delete_min_none in Hd. rewrite Hd. split; constructor.
  Qed.

  Lemma to_sorted_spec h : inv h ->
    Sorted (pq_le E.leb) (to_sorted h) /\ Permutation (to_sorted h) (elements h).
  Proof.
    intro Hinv. unfold to_sorted. rewrite size_spec.
    destruct (drain_spec (length (elements h)) h Hinv (le_n _)) as [Hs Hp].
    split; [apply StronglySorted_Sorted, Hs | exact Hp].
  Qed.
End Laws.
