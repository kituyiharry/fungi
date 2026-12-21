(** * A union-find

    A persistent union-find, after the one in src/applic/legacy/unionfind.ml:
    each element has an index, [0] to [n - 1], in the order it was added, and
    the node at its index in a persistent array is a root of a class, or a
    link to the index of its parent. Following the links from an element leads
    to the root of its class, its representative:
<<
      a -> b -> d       c -> d       d (root)       e (root)
>>
    - [add x] gives [x] the next index, and a root of its own there.
    - [find x] follows the links from [x] to its root.
    - [union x y] links the root of one class to the root of the other: union
      by rank. Each node has a rank, a bound on the height of its tree; the
      root of lower rank goes under the other, and when the ranks are equal,
      the rank of the root that stays goes up by one. The trees stay at most
      logarithmic in height.
    - Path compression: [union x y] links every element on the way from [x]
      to its root, and from [y] to its, straight to the root, so that finding
      them is faster from then on. [compress x] does the same for [x] alone.
      [find] and [same] cannot, as they give back no union-find for the
      caller to keep.
    - [union x y] stops early, giving back the union-find it was given,
      unchanged, when [x] and [y] are already in the same class, or when
      either is missing.

    The array is [A] ([PArraySig], model/Sigs.v); in OCaml, the library's
    [Parray], whose [get] and [set] take constant time on the newest version.
    The map [M] from the elements to their indexes is used once for each
    element an operation is given, not for each link it follows.

    The ranks keep the links from going round in circles: the rank goes up
    along every link. So following the links from an element meets each index
    at most once, and [find] follows them at most as many times as there are
    elements, the length of the array.

    [Laws] proves the laws of spec/UnionFind.v: each operation does to "in the
    same class" what the model does (model/UnionFind.v), for any map and array
    that keep the laws of [MapSig] and [PArraySig]. The time bounds are not
    proved.

    - [Core] is the code: the nodes and every function on them.
    - [Make] is [Core] sealed with the spec's [UnionFindOf], extracted to
      OCaml as [Disjoint.Make], over OCaml's maps and the library's
      persistent arrays: [Disjoint.Make (String) (Map.Make (String)) (Parray)].
      Its type [t] is abstract, so code outside can only build union-finds
      with the operations, which keep the invariant.
    - [Laws] proves the laws of [Core] ([LawfulUnionFindOf]), with the
      invariant [inv]: every link goes to an index of the array, of a higher
      rank, and the map and the array of elements are inverses. [invb]
      decides it, and [depth] counts the steps of [find], for tests.

    Usage, from OCaml:
[[
      module Uf = Disjoint.Make (String) (Map.Make (String)) (Parray)

      let u = List.fold_left (fun u x -> Uf.add x u) Uf.empty
                ["a"; "b"; "c"; "d"]
      let u = Uf.union "a" "b" (Uf.union "c" "d" u)
      let _ = Uf.same "a" "b" u      (* true *)
      let _ = Uf.same "a" "c" u      (* false *)
      let _ = Uf.count u             (* 2 *)
      let _ = Uf.union "a" "b" u == u  (* true: already together *)
]]
*)

From Stdlib Require Import List Bool Arith PeanoNat Lia.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.model Require Import UnionFind.
From Fungi.spec Require Import UnionFind.

(** The code of a union-find of elements [E], over maps [M] from them and
    persistent arrays [A], with its representation open, for the proofs;
    [Make] is what the rest of the world sees. *)
Module Core (E : EqSig) (M : MapSig with Definition key := E.t) (A : PArraySig).
  (* no eliminators: they would be extracted, and nothing uses them *)
  Local Unset Elimination Schemes.

  (** A node: a root of a class, or a link to the index of its parent. Each
      has a rank; that of a link is the rank it had as a root, which no
      longer changes. *)
  Inductive node : Type := Root (rank : nat) | Link (parent : nat) (rank : nat).

  (** The rank of a node. *)
  Definition rank_of (n : node) : nat := match n with Root r => r | Link _ r => r end.

  (** A union-find: the index of each element, the element at each index, and
      the node at each index. *)
  Record uf : Type := Uf { index : M.t nat; elts : A.t E.t; nodes : A.t node }.

  (** A union-find. *)
  Definition t : Type := uf.

  (** No elements. *)
  Definition empty : t := Uf M.empty A.empty A.empty.

  (** [mem x u]: whether [u] holds [x]. *)
  Definition mem (x : E.t) (u : t) : bool :=
    match M.find_opt x (index u) with Some _ => true | None => false end.

  (** [add x u]: [u], with [x] at the next index, a root of rank 0, if it is
      new. *)
  Definition add (x : E.t) (u : t) : t :=
    match M.find_opt x (index u) with
    | Some _ => u
    | None => Uf (M.add x (A.length (nodes u)) (index u)) (A.push (elts u) x) (A.push (nodes u) (Root 0))
    end.

  (** The node at index [i]. *)
  Definition node_at (ns : A.t node) (i : nat) : node := A.get ns i (Root 0).

  (** [walk fuel ns i]: the index of the root that the links from [i] lead
      to, and its rank, following at most [fuel] of them. The proofs show
      that the fuel does not run out. *)
  Fixpoint walk (fuel : nat) (ns : A.t node) (i : nat) : nat * nat :=
    match fuel with
    | O => (i, 0)
    | S f =>
        match node_at ns i with
        | Root r => (i, r)
        | Link p _ => walk f ns p
        end
    end.

  (** The root of index [i], and its rank: the links from [i] are fewer than
      the indexes. *)
  Definition root_of (ns : A.t node) (i : nat) : nat * nat := walk (S (A.length ns)) ns i.

  (** [find x u]: the representative of the class of [x], its root; [None]
      if [u] has no [x]. *)
  Definition find (x : E.t) (u : t) : option E.t :=
    match M.find_opt x (index u) with
    | Some i => Some (A.get (elts u) (fst (root_of (nodes u) i)) x)
    | None => None
    end.

  (** [same x y u]: whether [x] and [y] are both in [u], in the same class. *)
  Definition same (x y : E.t) (u : t) : bool :=
    match M.find_opt x (index u), M.find_opt y (index u) with
    | Some i, Some j => Init.Nat.eqb (fst (root_of (nodes u) i)) (fst (root_of (nodes u) j))
    | _, _ => false
    end.

  (** [relink fuel ns i r]: [ns], with each index on the way from [i] to its
      root [r] linked to [r] straight; those already are, and their ranks,
      stay as they are. *)
  Fixpoint relink (fuel : nat) (ns : A.t node) (i r : nat) : A.t node :=
    match fuel with
    | O => ns
    | S f =>
        match node_at ns i with
        | Root _ => ns
        | Link p k => if Init.Nat.eqb p r then ns else relink f (A.set ns i (Link r k)) p r
        end
    end.

  (** Path compression: every index from [i] to its root [r], linked to it. *)
  Definition compress_from (ns : A.t node) (i r : nat) : A.t node := relink (S (A.length ns)) ns i r.

  (** [compress x u]: [u], with every element on the way from [x] to its
      root linked to it straight. The classes and representatives stay the
      same. *)
  Definition compress (x : E.t) (u : t) : t :=
    match M.find_opt x (index u) with
    | Some i => Uf (index u) (elts u) (compress_from (nodes u) i (fst (root_of (nodes u) i)))
    | None => u
    end.

  (** [union x y u]: [u], with the classes of [x] and [y] joined. The paths
      from [x] and [y] are compressed, then the root of lower rank is linked
      to the other, and if the ranks are equal, the root of [y] goes under
      that of [x], whose rank goes up. [u] itself if either is missing, or if
      they are in the same class already. *)
  Definition union (x y : E.t) (u : t) : t :=
    match M.find_opt x (index u), M.find_opt y (index u) with
    | Some i, Some j =>
        let ns := nodes u in
        let (rx, kx) := root_of ns i in
        let (ry, ky) := root_of ns j in
        if Init.Nat.eqb rx ry then u
        else
          let ns := compress_from (compress_from ns i rx) j ry in
          if le_lt_dec ky kx then
            (* [Init.Nat.eqb], not [Nat.eqb], which extraction would leave behind
               an empty module [Nat] for (see Extract.v) *)
            if Init.Nat.eqb kx ky
            then Uf (index u) (elts u) (A.set (A.set ns ry (Link rx ky)) rx (Root (S kx)))
            else Uf (index u) (elts u) (A.set ns ry (Link rx ky))
          else Uf (index u) (elts u) (A.set ns rx (Link ry kx))
    | _, _ => u
    end.

  (** The elements, each once, in the order of the map's bindings. *)
  Definition elements (u : t) : list E.t := map fst (M.bindings (index u)).

  (** Whether a node is a root. *)
  Definition is_root_node (n : node) : bool := match n with Root _ => true | Link _ _ => false end.

  (** [count u]: the number of classes, which is the number of roots, in time
      linear in the number of elements. *)
  Definition count (u : t) : nat :=
    length (filter (fun b => is_root_node (node_at (nodes u) (snd b))) (M.bindings (index u))).

  (** [steps fuel ns i]: the number of links from [i] to its root, counting
      at most [fuel] of them. *)
  Fixpoint steps (fuel : nat) (ns : A.t node) (i : nat) : nat :=
    match fuel with
    | O => 0
    | S f => match node_at ns i with Root _ => 0 | Link p _ => S (steps f ns p) end
    end.

  (** [depth x u]: the number of links from [x] to its root; [0] if [u] has
      no [x]. *)
  Definition depth (x : E.t) (u : t) : nat :=
    match M.find_opt x (index u) with
    | Some i => steps (S (A.length (nodes u))) (nodes u) i
    | None => 0
    end.

  (** Whether [u] keeps the invariant: the map and the array of elements are
      inverses, with as many elements as nodes, and every link goes to an
      index, of a higher rank. *)
  Definition invb (u : t) : bool :=
    let n := A.length (nodes u) in
    Init.Nat.eqb (A.length (elts u)) n &&
    Init.Nat.eqb (length (M.bindings (index u))) n &&
    forallb (fun b => Init.Nat.ltb (snd b) n && E.equal (A.get (elts u) (snd b) (fst b)) (fst b))
      (M.bindings (index u)) &&
    forallb (fun i => match node_at (nodes u) i with
                      | Root _ => true
                      | Link p k => Init.Nat.ltb p n && Init.Nat.ltb k (rank_of (node_at (nodes u) p))
                      end) (seq 0 n).
End Core.

(** A union-find of elements [E], over maps [M] from them and persistent
    arrays [A]: [Core], with its type abstract. *)
Module Make (E : EqSig) (M : MapSig with Definition key := E.t) (A : PArraySig) : UnionFindOf E.
  Include Core E M A.
End Make.

(** ** The laws *)

Module Laws (E : EqSig) (M : MapSig with Definition key := E.t) (A : PArraySig) <: LawfulUnionFindOf E.
  Include Core E M A.
  Local Set Elimination Schemes.

  Definition eq_dec (x y : E.t) : {x = y} + {x <> y} := dec_of_eqb E.equal E.equal_spec x y.

  Lemma equal_refl x : E.equal x x = true.
  Proof. apply E.equal_spec. reflexivity. Qed.

  Lemma equal_false x y : x <> y -> E.equal x y = false.
  Proof. intro H. destruct (E.equal x y) eqn:E'; [apply E.equal_spec in E'; contradiction | reflexivity]. Qed.

  Lemma find_add {X : Type} k k' (v : X) m :
    M.find_opt k (M.add k' v m) = if eq_dec k k' then Some v else M.find_opt k m.
  Proof. destruct (eq_dec k k') as [-> | Hne]; [apply M.find_add_eq | apply M.find_add_neq; exact Hne]. Qed.

  Lemma option_ext {X : Type} (o o' : option X) : (forall y, o = Some y <-> o' = Some y) -> o = o'.
  Proof.
    intro H. destruct o as [y |], o' as [y' |]; try reflexivity.
    - symmetry. apply H. reflexivity.
    - discriminate (proj1 (H y) eq_refl).
    - discriminate (proj2 (H y') eq_refl).
  Qed.

  (** *** Arrays *)

  Lemma get_set {X : Type} (a : A.t X) i j v d : i < A.length a ->
    A.get (A.set a i v) j d = if Nat.eq_dec j i then v else A.get a j d.
  Proof.
    intro H. destruct (Nat.eq_dec j i) as [-> | Hne];
      [apply A.get_set_eq; exact H | apply A.get_set_neq; congruence].
  Qed.

  Lemma get_push {X : Type} (a : A.t X) j v d :
    A.get (A.push a v) j d = if Nat.eq_dec j (A.length a) then v else A.get a j d.
  Proof. destruct (Nat.eq_dec j (A.length a)) as [-> | Hne]; [apply A.get_push_eq | apply A.get_push_neq; exact Hne]. Qed.

  Lemma node_set ns i j v : i < A.length ns ->
    node_at (A.set ns i v) j = if Nat.eq_dec j i then v else node_at ns j.
  Proof. apply get_set. Qed.

  Lemma node_push ns j v : node_at (A.push ns v) j = if Nat.eq_dec j (A.length ns) then v else node_at ns j.
  Proof. apply get_push. Qed.

  (** *** The invariant *)

  Definition rank_at (ns : A.t node) (i : nat) : nat := rank_of (node_at ns i).

  (** Every link goes to an index, of a higher rank. *)
  Definition ranked (ns : A.t node) : Prop :=
    forall i p k, i < A.length ns -> node_at ns i = Link p k -> p < A.length ns /\ k < rank_at ns p.

  (** The map and the array of elements are inverses, over the indexes of
      the nodes: each element's index holds it, and each index is an
      element's. *)
  Definition indexed (u : t) : Prop :=
    A.length (elts u) = A.length (nodes u) /\
    (forall x i, M.find_opt x (index u) = Some i -> i < A.length (nodes u) /\ A.get (elts u) i x = x) /\
    (forall r, r < A.length (nodes u) -> exists x, M.find_opt x (index u) = Some r).

  (** The element at an index has that index. *)
  Lemma index_elt u : indexed u ->
    forall r d, r < A.length (nodes u) -> M.find_opt (A.get (elts u) r d) (index u) = Some r.
  Proof.
    intros (Hel & Hidx & Hsurj) r d Hr. destruct (Hsurj r Hr) as [x Hx].
    destruct (Hidx x r Hx) as [_ Hg]. rewrite (A.get_default _ _ r d x) by (rewrite Hel; exact Hr).
    rewrite Hg. exact Hx.
  Qed.

  (** The union-finds that the operations make. *)
  Definition inv (u : t) : Prop := ranked (nodes u) /\ indexed u.

  Lemma indexed_nodes u u' : index u' = index u -> elts u' = elts u ->
    A.length (nodes u') = A.length (nodes u) -> indexed u -> indexed u'.
  Proof.
    intros Hi He Hl (H1 & H2 & H3). unfold indexed. rewrite Hi, He, Hl. auto.
  Qed.

  Lemma ranked_update ns ns' : ranked ns -> A.length ns' = A.length ns ->
    (forall j, j < A.length ns -> rank_at ns j <= rank_at ns' j) ->
    (forall z p r, z < A.length ns -> node_at ns' z = Link p r ->
       node_at ns z = Link p r \/ (p < A.length ns /\ r < rank_at ns' p)) ->
    ranked ns'.
  Proof.
    intros Hr Hl Hmono Hnew z p r Hz Hf. rewrite Hl in Hz |- *.
    destruct (Hnew z p r Hz Hf) as [Hold | Hj]; [| exact Hj].
    destruct (Hr z p r Hz Hold) as [Hp Hlt]. split; [exact Hp |]. specialize (Hmono p Hp). lia.
  Qed.

  (** *** The fuel is enough *)

  Lemma filter_length_le' {X : Type} (f : X -> bool) l : length (filter f l) <= length l.
  Proof. induction l as [| a l IH]; cbn; [lia | destruct (f a); cbn; lia]. Qed.

  Lemma filter_lt_length {X : Type} (f : X -> bool) l w :
    In w l -> f w = false -> length (filter f l) < length l.
  Proof.
    induction l as [| a l IH]; intros Hw Hf; [destruct Hw |]. cbn.
    destruct Hw as [-> | Hw].
    - rewrite Hf. pose proof (filter_length_le' f l). lia.
    - specialize (IH Hw Hf). destruct (f a); cbn; lia.
  Qed.

  Lemma filter_le {X : Type} (f g : X -> bool) l : (forall k, In k l -> f k = true -> g k = true) ->
    length (filter f l) <= length (filter g l).
  Proof.
    induction l as [| a l IH]; intro H; cbn; [lia |].
    assert (H' : forall k, In k l -> f k = true -> g k = true) by (intros k Hk; apply H; right; exact Hk).
    specialize (IH H'). destruct (f a) eqn:Hf; destruct (g a) eqn:Hg; cbn; try lia.
    rewrite (H a (or_introl eq_refl) Hf) in Hg. discriminate.
  Qed.

  Lemma filter_lt {X : Type} (f g : X -> bool) l w : (forall k, In k l -> f k = true -> g k = true) ->
    In w l -> g w = true -> f w = false -> length (filter f l) < length (filter g l).
  Proof.
    induction l as [| a l IH]; intros H Hw Hg Hf; [destruct Hw |].
    assert (H' : forall k, In k l -> f k = true -> g k = true) by (intros k Hk; apply H; right; exact Hk).
    destruct Hw as [-> | Hw].
    - cbn. rewrite Hf, Hg. cbn. pose proof (filter_le f g l H'). lia.
    - specialize (IH H' Hw Hg Hf). cbn. destruct (f a) eqn:Hfa; destruct (g a) eqn:Hga; cbn; try lia.
      rewrite (H a (or_introl eq_refl) Hfa) in Hga. discriminate.
  Qed.

  (** The number of indexes of a higher rank than [i]: it goes down along
      each link, so it bounds the links from [i]. *)
  Definition above (ns : A.t node) (i : nat) : nat :=
    length (filter (fun j => Nat.ltb (rank_at ns i) (rank_at ns j)) (seq 0 (A.length ns))).

  (** [is_root ns i r]: the links from [i] lead to the root [r]. *)
  Inductive is_root (ns : A.t node) : nat -> nat -> Prop :=
  | is_root_here i r : i < A.length ns -> node_at ns i = Root r -> is_root ns i i
  | is_root_up i p k j : i < A.length ns -> node_at ns i = Link p k -> is_root ns p j -> is_root ns i j.

  Lemma walk_spec ns : ranked ns -> forall n i, i < A.length ns -> above ns i < n ->
    is_root ns i (fst (walk n ns i)) /\ node_at ns (fst (walk n ns i)) = Root (snd (walk n ns i)).
  Proof.
    intro Hr. induction n as [| n IH]; intros i Hi Ha; [lia |].
    cbn [walk]. destruct (node_at ns i) as [r | p k] eqn:Hn.
    - cbn. split; [exact (is_root_here ns i r Hi Hn) | exact Hn].
    - destruct (Hr i p k Hi Hn) as [Hp Hlt].
      assert (Ri : rank_at ns i = k) by (unfold rank_at; rewrite Hn; reflexivity).
      assert (Hab : above ns p < above ns i).
      { unfold above. apply (filter_lt _ _ _ p).
        - intros j _ Hj. rewrite Ri. apply Nat.ltb_lt in Hj. apply Nat.ltb_lt. lia.
        - apply in_seq. lia.
        - rewrite Ri. apply Nat.ltb_lt. exact Hlt.
        - apply Nat.ltb_irrefl. }
      destruct (IH p Hp ltac:(lia)) as [H1 H2]. split; [exact (is_root_up ns i p k _ Hi Hn H1) | exact H2].
  Qed.

  Lemma root_of_spec ns i : ranked ns -> i < A.length ns ->
    is_root ns i (fst (root_of ns i)) /\ node_at ns (fst (root_of ns i)) = Root (snd (root_of ns i)).
  Proof.
    intros Hr Hi. apply walk_spec; [exact Hr | exact Hi |].
    assert (above ns i < A.length ns).
    { unfold above. rewrite <- (length_seq (A.length ns) 0) at 2.
      apply (filter_lt_length _ _ i); [apply in_seq; lia | apply Nat.ltb_irrefl]. }
    lia.
  Qed.

  (** *** Roots *)

  Lemma is_root_at_root ns x r y : node_at ns x = Root r -> is_root ns x y -> y = x.
  Proof. intros Hf H. inversion H; subst; [reflexivity | congruence]. Qed.

  Lemma is_root_at_link ns x p r y : node_at ns x = Link p r -> is_root ns x y -> is_root ns p y.
  Proof.
    intros Hf H. inversion H; subst; [congruence |].
    match goal with Hf' : node_at ns x = Link ?q _ |- _ =>
      assert (q = p) by congruence; subst q end.
    assumption.
  Qed.

  Lemma is_root_fun ns x y y' : is_root ns x y -> is_root ns x y' -> y = y'.
  Proof.
    intro H. revert y'. induction H as [x r _ Hf | x p r y _ Hf Hp IH]; intros y' H'.
    - symmetry. exact (is_root_at_root ns x r y' Hf H').
    - exact (IH y' (is_root_at_link ns x p r y' Hf H')).
  Qed.

  Lemma is_root_target ns x y : is_root ns x y -> y < A.length ns /\ exists k, node_at ns y = Root k.
  Proof. induction 1; eauto. Qed.

  Lemma is_root_source ns x y : is_root ns x y -> x < A.length ns.
  Proof. destruct 1; assumption. Qed.

  Lemma is_root_self ns r : is_root ns r r <-> r < A.length ns /\ exists k, node_at ns r = Root k.
  Proof.
    split; [apply is_root_target |]. intros [Hr [k Hk]]. exact (is_root_here ns r k Hr Hk).
  Qed.

  (** The rank goes up on the way to the root. *)
  Lemma is_root_rank ns i r : ranked ns -> is_root ns i r -> i = r \/ rank_at ns i < rank_at ns r.
  Proof.
    intros Hr. induction 1 as [i s _ _ | i p k j Hi Hn Hp IH]; [left; reflexivity |].
    right. destruct (Hr i p k Hi Hn) as [_ Hlt].
    assert (Ri : rank_at ns i = k) by (unfold rank_at; rewrite Hn; reflexivity).
    destruct IH as [<- | IH]; lia.
  Qed.

  (** *** Path compression *)

  (** Linking [i] straight to its root [r] changes no root, and no rank. *)
  Lemma set_link ns i p k r : ranked ns -> is_root ns i r -> node_at ns i = Link p k ->
    A.length (A.set ns i (Link r k)) = A.length ns /\
    (forall j, rank_at (A.set ns i (Link r k)) j = rank_at ns j) /\
    ranked (A.set ns i (Link r k)) /\
    (forall a b, is_root (A.set ns i (Link r k)) a b <-> is_root ns a b).
  Proof.
    intros Hr Hir Hn. pose proof (is_root_source _ _ _ Hir) as Hi.
    destruct (is_root_target _ _ _ Hir) as [Lr [kr Hkr]].
    assert (Hri : r <> i) by (intros ->; congruence).
    set (ns' := A.set ns i (Link r k)).
    assert (Hlen : A.length ns' = A.length ns) by apply A.length_set.
    assert (Hrank : forall j, rank_at ns' j = rank_at ns j).
    { intro j. unfold rank_at, ns'. rewrite (node_set _ _ _ _ Hi).
      destruct (Nat.eq_dec j i) as [-> | _]; [rewrite Hn; reflexivity | reflexivity]. }
    split; [exact Hlen | split; [exact Hrank | split]].
    - intros j q m Hj Hq. rewrite Hlen in Hj |- *. unfold ns' in Hq. rewrite (node_set _ _ _ _ Hi) in Hq.
      destruct (Nat.eq_dec j i) as [-> | Hji].
      + injection Hq as <- <-. split; [exact Lr |]. rewrite Hrank.
        destruct (is_root_rank ns i r Hr Hir) as [E' | Hlt]; [congruence |].
        unfold rank_at in Hlt at 1. rewrite Hn in Hlt. exact Hlt.
      + destruct (Hr j q m Hj Hq) as [Hq' Hlt]. split; [exact Hq' | rewrite Hrank; exact Hlt].
    - intros a b. split.
      + induction 1 as [a s Ha Hf | a q m b Ha Hf Hq IH]; rewrite Hlen in Ha;
          unfold ns' in Hf; rewrite (node_set _ _ _ _ Hi) in Hf.
        * destruct (Nat.eq_dec a i); [discriminate |]. exact (is_root_here ns a s Ha Hf).
        * destruct (Nat.eq_dec a i) as [-> | Hai].
          -- injection Hf as <- <-. rewrite (is_root_at_root ns r kr b Hkr IH). exact Hir.
          -- exact (is_root_up ns a q m b Ha Hf IH).
      + induction 1 as [a s Ha Hf | a q m b Ha Hf Hq IH].
        * assert (a <> i) by (intros ->; congruence).
          apply (is_root_here _ a s); [rewrite Hlen; exact Ha |].
          unfold ns'. rewrite (node_set _ _ _ _ Hi). destruct (Nat.eq_dec a i); [contradiction | exact Hf].
        * destruct (Nat.eq_dec a i) as [-> | Hai].
          -- assert (b = r) by exact (is_root_fun ns i b r (is_root_up ns i q m b Ha Hf Hq) Hir). subst b.
             apply (is_root_up _ i r k); [rewrite Hlen; exact Ha | |].
             ++ unfold ns'. rewrite (node_set _ _ _ _ Hi). destruct (Nat.eq_dec i i); [reflexivity | contradiction].
             ++ apply (is_root_here _ r kr); [rewrite Hlen; exact Lr |].
                unfold ns'. rewrite (node_set _ _ _ _ Hi). destruct (Nat.eq_dec r i); [contradiction | exact Hkr].
          -- apply (is_root_up _ a q m b); [rewrite Hlen; exact Ha | | exact IH].
             unfold ns'. rewrite (node_set _ _ _ _ Hi). destruct (Nat.eq_dec a i); [contradiction | exact Hf].
  Qed.

  Lemma relink_spec n : forall ns i r, ranked ns -> is_root ns i r ->
    A.length (relink n ns i r) = A.length ns /\
    (forall j, rank_at (relink n ns i r) j = rank_at ns j) /\
    ranked (relink n ns i r) /\
    (forall a b, is_root (relink n ns i r) a b <-> is_root ns a b).
  Proof.
    induction n as [| n IH]; intros ns i r Hr Hir; cbn [relink].
    - exact (conj eq_refl (conj (fun _ => eq_refl) (conj Hr (fun _ _ => iff_refl _)))).
    - destruct (node_at ns i) as [s | p k] eqn:Hn;
        [exact (conj eq_refl (conj (fun _ => eq_refl) (conj Hr (fun _ _ => iff_refl _)))) |].
      destruct (Init.Nat.eqb p r);
        [exact (conj eq_refl (conj (fun _ => eq_refl) (conj Hr (fun _ _ => iff_refl _)))) |].
      destruct (set_link ns i p k r Hr Hir Hn) as (L1 & R1 & K1 & I1).
      assert (Hp : is_root (A.set ns i (Link r k)) p r) by (apply I1; exact (is_root_at_link ns i p k r Hn Hir)).
      destruct (IH _ p r K1 Hp) as (L2 & R2 & K2 & I2).
      split; [congruence | split; [intro j; rewrite R2, R1; reflexivity | split; [exact K2 |]]].
      intros a b. rewrite I2, I1. reflexivity.
  Qed.

  Lemma compress_from_spec ns i r : ranked ns -> is_root ns i r ->
    A.length (compress_from ns i r) = A.length ns /\
    (forall j, rank_at (compress_from ns i r) j = rank_at ns j) /\
    ranked (compress_from ns i r) /\
    (forall a b, is_root (compress_from ns i r) a b <-> is_root ns a b).
  Proof. apply relink_spec. Qed.

  (** A root stays a root, of the same rank, when no root and no rank
      changes. *)
  Lemma root_kept ns ns' r k : (forall a b, is_root ns' a b <-> is_root ns a b) ->
    (forall j, rank_at ns' j = rank_at ns j) -> r < A.length ns -> node_at ns r = Root k ->
    r < A.length ns' /\ node_at ns' r = Root k.
  Proof.
    intros I R Hr Hn. assert (H : is_root ns' r r) by (apply I; exact (is_root_here ns r k Hr Hn)).
    destruct (is_root_target _ _ _ H) as [Hr' [k' Hk']]. split; [exact Hr' |].
    rewrite Hk'. f_equal. specialize (R r). unfold rank_at in R. rewrite Hk', Hn in R. exact R.
  Qed.

  (** *** Joining classes *)

  (** Linking the root [r1] to the root [r2]: the class of [r1] joins that of
      [r2]. *)
  Lemma is_root_link ns r1 r2 k1 k2 k : r1 <> r2 -> r1 < A.length ns -> r2 < A.length ns ->
    node_at ns r1 = Root k1 -> node_at ns r2 = Root k2 ->
    forall z w, is_root (A.set ns r1 (Link r2 k)) z w <->
                (is_root ns z w /\ w <> r1) \/ (is_root ns z r1 /\ w = r2).
  Proof.
    intros Hne L1 L2 H1 H2 z w.
    assert (Hlen : A.length (A.set ns r1 (Link r2 k)) = A.length ns) by apply A.length_set.
    split.
    - induction 1 as [z r Hz Hf | z p r w Hz Hf Hp IH]; rewrite Hlen in Hz; rewrite (node_set _ _ _ _ L1) in Hf.
      + destruct (Nat.eq_dec z r1) as [-> | Hzr]; [discriminate |].
        left. split; [exact (is_root_here ns z r Hz Hf) | exact Hzr].
      + destruct (Nat.eq_dec z r1) as [-> | Hzr].
        * injection Hf as <- <-. right. split; [exact (is_root_here ns r1 k1 L1 H1) |].
          destruct IH as [[IH _] | [IH _]].
          -- exact (is_root_at_root ns r2 k2 w H2 IH).
          -- exfalso. apply Hne. exact (is_root_at_root ns r2 k2 r1 H2 IH).
        * destruct IH as [[IH Hw] | [IH Hw]].
          -- left. split; [exact (is_root_up ns z p r w Hz Hf IH) | exact Hw].
          -- right. split; [exact (is_root_up ns z p r r1 Hz Hf IH) | exact Hw].
    - intros [[H Hw] | [H ->]].
      + induction H as [z r Hz Hf | z p r w Hz Hf Hp IH].
        * apply (is_root_here _ z r); [rewrite Hlen; exact Hz |].
          rewrite (node_set _ _ _ _ L1). destruct (Nat.eq_dec z r1); [contradiction | exact Hf].
        * apply (is_root_up _ z p r w); [rewrite Hlen; exact Hz | | exact (IH Hw)].
          rewrite (node_set _ _ _ _ L1). destruct (Nat.eq_dec z r1) as [-> | _]; [congruence | exact Hf].
      + assert (G : forall c d, is_root ns c d -> d = r1 -> is_root (A.set ns r1 (Link r2 k)) c r2).
        { clear z H. induction 1 as [c r Hc Hf | c p r d Hc Hf Hp IH]; intros Ed.
          - subst c. apply (is_root_up _ r1 r2 k); [rewrite Hlen; exact L1 | |].
            + rewrite (node_set _ _ _ _ L1). destruct (Nat.eq_dec r1 r1); [reflexivity | contradiction].
            + apply (is_root_here _ r2 k2); [rewrite Hlen; exact L2 |].
              rewrite (node_set _ _ _ _ L1). destruct (Nat.eq_dec r2 r1); [congruence | exact H2].
          - apply (is_root_up _ c p r r2); [rewrite Hlen; exact Hc | | exact (IH Ed)].
            rewrite (node_set _ _ _ _ L1). destruct (Nat.eq_dec c r1) as [-> | _]; [congruence | exact Hf]. }
        exact (G z r1 H eq_refl).
  Qed.

  (** A new rank for a root changes no class. *)
  Lemma is_root_relabel ns r k k' : r < A.length ns -> node_at ns r = Root k ->
    forall z w, is_root (A.set ns r (Root k')) z w <-> is_root ns z w.
  Proof.
    intros Lr Hr z w. assert (Hlen : A.length (A.set ns r (Root k')) = A.length ns) by apply A.length_set.
    split.
    - induction 1 as [z r' Hz Hf | z p r' w Hz Hf Hp IH]; rewrite Hlen in Hz; rewrite (node_set _ _ _ _ Lr) in Hf.
      + destruct (Nat.eq_dec z r) as [-> | _]; [exact (is_root_here ns r k Lr Hr) |].
        exact (is_root_here ns z r' Hz Hf).
      + destruct (Nat.eq_dec z r); [discriminate |]. exact (is_root_up ns z p r' w Hz Hf IH).
    - induction 1 as [z r' Hz Hf | z p r' w Hz Hf Hp IH].
      + apply (is_root_here _ z (if Nat.eq_dec z r then k' else r')); [rewrite Hlen; exact Hz |].
        rewrite (node_set _ _ _ _ Lr). destruct (Nat.eq_dec z r); [reflexivity | exact Hf].
      + apply (is_root_up _ z p r' w); [rewrite Hlen; exact Hz | | exact IH].
        rewrite (node_set _ _ _ _ Lr). destruct (Nat.eq_dec z r) as [-> | _]; [congruence | exact Hf].
  Qed.

  (** What [union] does, when it links two roots: [r1] goes under [r2]. *)
  Lemma union_link x y u i j rx kx ry ky : inv u ->
    M.find_opt x (index u) = Some i -> M.find_opt y (index u) = Some j ->
    root_of (nodes u) i = (rx, kx) -> root_of (nodes u) j = (ry, ky) -> rx <> ry ->
    exists r1 r2, ((r1 = rx /\ r2 = ry) \/ (r1 = ry /\ r2 = rx)) /\
      index (union x y u) = index u /\ elts (union x y u) = elts u /\
      A.length (nodes (union x y u)) = A.length (nodes u) /\
      (forall z w, is_root (nodes (union x y u)) z w <->
                   (is_root (nodes u) z w /\ w <> r1) \/ (is_root (nodes u) z r1 /\ w = r2)) /\
      ranked (nodes (union x y u)).
  Proof.
    intros [Hr (Hel & Hidx & Hinv)] Hi Hj Ex Ey Hne.
    destruct (Hidx x i Hi) as [Li _]. destruct (Hidx y j Hj) as [Lj _].
    destruct (root_of_spec _ i Hr Li) as [Rx Nx]. rewrite Ex in Rx, Nx. cbn in Rx, Nx.
    destruct (root_of_spec _ j Hr Lj) as [Ry Ny]. rewrite Ey in Ry, Ny. cbn in Ry, Ny.
    destruct (is_root_target _ _ _ Rx) as [Lrx _]. destruct (is_root_target _ _ _ Ry) as [Lry _].
    destruct (compress_from_spec _ i rx Hr Rx) as (L1 & R1 & K1 & I1).
    set (ns1 := compress_from (nodes u) i rx) in *.
    assert (Ry1 : is_root ns1 j ry) by (apply I1; exact Ry).
    destruct (compress_from_spec _ j ry K1 Ry1) as (L2 & R2 & K2 & I2).
    set (ns2 := compress_from ns1 j ry) in *.
    assert (I : forall a b, is_root ns2 a b <-> is_root (nodes u) a b) by (intros a b; rewrite I2, I1; reflexivity).
    assert (R : forall j, rank_at ns2 j = rank_at (nodes u) j) by (intro j'; rewrite R2, R1; reflexivity).
    destruct (root_kept _ _ rx kx I R Lrx Nx) as [Lrx2 Nx2].
    destruct (root_kept _ _ ry ky I R Lry Ny) as [Lry2 Ny2].
    unfold union. rewrite Hi, Hj, Ex, Ey. cbv beta iota zeta.
    destruct (Init.Nat.eqb rx ry) eqn:E0; [apply Nat.eqb_eq in E0; contradiction |].
    fold ns1. fold ns2.
    destruct (le_lt_dec ky kx) as [Hle | Hlt]; [destruct (Init.Nat.eqb kx ky) eqn:Heq |]; cbn [index elts nodes].
    - (* equal ranks: [ry] under [rx], whose rank goes up *)
      apply Nat.eqb_eq in Heq. subst ky.
      set (ns3 := A.set ns2 ry (Link rx kx)).
      assert (L3 : A.length ns3 = A.length ns2) by apply A.length_set.
      assert (Nx3 : node_at ns3 rx = Root kx).
      { unfold ns3. rewrite (node_set _ _ _ _ Lry2). destruct (Nat.eq_dec rx ry); [contradiction | exact Nx2]. }
      assert (Lrx3 : rx < A.length ns3) by (rewrite L3; exact Lrx2).
      exists ry, rx. split; [right; split; reflexivity |].
      split; [reflexivity | split; [reflexivity | split; [| split]]].
      + rewrite A.length_set, L3, L2, L1. reflexivity.
      + intros z w. rewrite (is_root_relabel _ rx kx (S kx) Lrx3 Nx3).
        unfold ns3. rewrite (is_root_link ns2 ry rx kx kx kx (not_eq_sym Hne) Lry2 Lrx2 Ny2 Nx2 z w), !I.
        reflexivity.
      + apply (ranked_update ns2); [exact K2 | rewrite A.length_set; exact L3 | |].
        * intros j' Hj'. unfold rank_at. rewrite (node_set _ _ _ _ Lrx3). unfold ns3. rewrite (node_set _ _ _ _ Lry2).
          destruct (Nat.eq_dec j' rx) as [-> | _]; [rewrite Nx2; cbn; lia |].
          destruct (Nat.eq_dec j' ry) as [-> | _]; [rewrite Ny2; cbn; lia | lia].
        * intros z p r Hz Hf. rewrite (node_set _ _ _ _ Lrx3) in Hf. unfold ns3 in Hf. rewrite (node_set _ _ _ _ Lry2) in Hf.
          destruct (Nat.eq_dec z rx); [discriminate |]. destruct (Nat.eq_dec z ry) as [-> | _]; [| left; exact Hf].
          injection Hf as <- <-. right. split; [exact Lrx2 |].
          unfold rank_at. rewrite (node_set _ _ _ _ Lrx3). destruct (Nat.eq_dec rx rx); [cbn; lia | contradiction].
    - (* [ry] of lower rank, under [rx] *)
      apply Nat.eqb_neq in Heq. assert (Hlt : ky < kx) by lia.
      exists ry, rx. split; [right; split; reflexivity |].
      split; [reflexivity | split; [reflexivity | split; [| split]]].
      + rewrite A.length_set, L2, L1. reflexivity.
      + intros z w. rewrite (is_root_link ns2 ry rx ky kx ky (not_eq_sym Hne) Lry2 Lrx2 Ny2 Nx2 z w), !I.
        reflexivity.
      + apply (ranked_update ns2); [exact K2 | apply A.length_set | |].
        * intros j' Hj'. unfold rank_at. rewrite (node_set _ _ _ _ Lry2).
          destruct (Nat.eq_dec j' ry) as [-> | _]; [rewrite Ny2; cbn; lia | lia].
        * intros z p r Hz Hf. rewrite (node_set _ _ _ _ Lry2) in Hf.
          destruct (Nat.eq_dec z ry) as [-> | _]; [| left; exact Hf].
          injection Hf as <- <-. right. split; [exact Lrx2 |].
          unfold rank_at. rewrite (node_set _ _ _ _ Lry2). destruct (Nat.eq_dec rx ry); [contradiction |].
          rewrite Nx2. exact Hlt.
    - (* [rx] of lower rank, under [ry] *)
      exists rx, ry. split; [left; split; reflexivity |].
      split; [reflexivity | split; [reflexivity | split; [| split]]].
      + rewrite A.length_set, L2, L1. reflexivity.
      + intros z w. rewrite (is_root_link ns2 rx ry kx ky kx Hne Lrx2 Lry2 Nx2 Ny2 z w), !I.
        reflexivity.
      + apply (ranked_update ns2); [exact K2 | apply A.length_set | |].
        * intros j' Hj'. unfold rank_at. rewrite (node_set _ _ _ _ Lrx2).
          destruct (Nat.eq_dec j' rx) as [-> | _]; [rewrite Nx2; cbn; lia | lia].
        * intros z p r Hz Hf. rewrite (node_set _ _ _ _ Lrx2) in Hf.
          destruct (Nat.eq_dec z rx) as [-> | _]; [| left; exact Hf].
          injection Hf as <- <-. right. split; [exact Lry2 |].
          unfold rank_at. rewrite (node_set _ _ _ _ Lrx2). destruct (Nat.eq_dec ry rx) as [E' | _]; [congruence |].
          rewrite Ny2. exact Hlt.
  Qed.

  (** *** Classes *)

  (** [cls u a r]: [a] is in [u], and its root is [r]. *)
  Definition cls (u : t) (a : E.t) (r : nat) : Prop :=
    exists i, M.find_opt a (index u) = Some i /\ is_root (nodes u) i r.

  Lemma cls_fun u a r r' : cls u a r -> cls u a r' -> r = r'.
  Proof. intros (i & Hi & Hr) (i' & Hi' & Hr'). rewrite Hi in Hi'. injection Hi' as <-. exact (is_root_fun _ _ _ _ Hr Hr'). Qed.

  Lemma same_iff u a b : inv u -> same a b u = true <-> exists r, cls u a r /\ cls u b r.
  Proof.
    intros [Hr (_ & Hidx & _)]. unfold same, cls.
    destruct (M.find_opt a (index u)) as [ia |] eqn:Ha;
      [| split; [discriminate | intros (r & (i & Hi & _) & _); discriminate]].
    destruct (M.find_opt b (index u)) as [ib |] eqn:Hb;
      [| split; [discriminate | intros (r & _ & (i & Hi & _)); discriminate]].
    destruct (root_of_spec _ ia Hr (proj1 (Hidx a ia Ha))) as [Ra _].
    destruct (root_of_spec _ ib Hr (proj1 (Hidx b ib Hb))) as [Rb _].
    split.
    - intro E'. apply Nat.eqb_eq in E'. exists (fst (root_of (nodes u) ia)).
      split; [exists ia; split; [reflexivity | exact Ra] | exists ib; split; [reflexivity | rewrite E'; exact Rb]].
    - intros (r & (i & Hi & Hir) & (j & Hj & Hjr)). injection Hi as <-. injection Hj as <-.
      apply Nat.eqb_eq. rewrite (is_root_fun _ _ _ _ Ra Hir), (is_root_fun _ _ _ _ Rb Hjr). reflexivity.
  Qed.

  Lemma per_same u : inv u -> per (fun a b => same a b u = true).
  Proof.
    intro Hu. split.
    - intros a b H. apply (same_iff u _ _ Hu) in H as (r & Ha & Hb). apply (same_iff u _ _ Hu). eauto.
    - intros a b c Hab Hbc. apply (same_iff u _ _ Hu) in Hab as (r & Ha & Hb), Hbc as (r' & Hb' & Hc).
      apply (same_iff u _ _ Hu). exists r. split; [exact Ha |].
      rewrite (cls_fun _ _ _ _ Hb Hb'). exact Hc.
  Qed.

  (** "In the same class as [x]" is "with the root of [x]". *)
  Lemma rel_root u a x rx : cls u x rx -> (exists w, cls u a w /\ cls u x w) <-> cls u a rx.
  Proof.
    intro Hx. split.
    - intros (w & Ha & Hw). rewrite (cls_fun _ _ _ _ Hx Hw). exact Ha.
    - intro Ha. eauto.
  Qed.

  Lemma rel_root' u b y ry : cls u y ry -> (exists w, cls u y w /\ cls u b w) <-> cls u b ry.
  Proof.
    intro Hy. split.
    - intros (w & Hw & Hb). rewrite (cls_fun _ _ _ _ Hy Hw). exact Hb.
    - intro Hb. eauto.
  Qed.

  Lemma mem_cls u x : inv u -> mem x u = true -> exists r, cls u x r.
  Proof.
    intros [Hr (_ & Hidx & _)] Hm. unfold mem in Hm.
    destruct (M.find_opt x (index u)) as [i |] eqn:Hi; [| discriminate].
    exists (fst (root_of (nodes u) i)), i. split; [exact Hi |].
    exact (proj1 (root_of_spec _ i Hr (proj1 (Hidx x i Hi)))).
  Qed.

  (** The representative is the element at the index of the root. *)
  Lemma find_iff u x y : inv u -> find x u = Some y <-> exists r, cls u x r /\ M.find_opt y (index u) = Some r.
  Proof.
    intros [Hr Hix]. pose proof Hix as (Hel & Hidx & _). pose proof (index_elt u Hix) as Hinv. unfold find, cls.
    destruct (M.find_opt x (index u)) as [i |] eqn:Hi;
      [| split; [discriminate | intros (r & (i & Hi' & _) & _); discriminate]].
    destruct (root_of_spec _ i Hr (proj1 (Hidx x i Hi))) as [Ri _].
    destruct (is_root_target _ _ _ Ri) as [Lr _].
    split.
    - intro E'. injection E' as <-. exists (fst (root_of (nodes u) i)).
      split; [exists i; split; [reflexivity | exact Ri] | exact (Hinv _ x Lr)].
    - intros (r & (i' & Hi' & Hir) & Hy). injection Hi' as <-.
      rewrite <- (is_root_fun _ _ _ _ Ri Hir) in Hy. f_equal.
      destruct (Hidx y _ Hy) as [_ Hget]. rewrite <- Hget.
      apply A.get_default. rewrite Hel. exact Lr.
  Qed.

  (** Two union-finds with the same index and the same roots have the same
      classes. *)
  Lemma cls_same_roots u u' : index u' = index u ->
    (forall a b, is_root (nodes u') a b <-> is_root (nodes u) a b) ->
    forall a w, cls u' a w <-> cls u a w.
  Proof.
    intros Hi I a w. unfold cls. rewrite Hi. split; intros (i & H1 & H2); exists i; split; try exact H1; apply I; exact H2.
  Qed.

  (** *** Building *)

  Lemma inv_empty : inv empty.
  Proof.
    split; [| split; [| split]]; cbn.
    - intros i p k Hi. rewrite A.length_empty in Hi. lia.
    - rewrite !A.length_empty. reflexivity.
    - intros x i H. rewrite M.find_empty in H. discriminate.
    - intros r Hr. rewrite A.length_empty in Hr. lia.
  Qed.

  Lemma same_empty a b : same a b empty = true <-> part_empty a b.
  Proof.
    unfold part_empty. split; [| contradiction].
    unfold same. cbn. rewrite M.find_empty. discriminate.
  Qed.

  Lemma add_mem x u : mem x u = true -> add x u = u.
  Proof. unfold add, mem. destruct (M.find_opt x (index u)); [reflexivity | discriminate]. Qed.

  Lemma add_fresh x u : mem x u = false ->
    add x u = Uf (M.add x (A.length (nodes u)) (index u)) (A.push (elts u) x) (A.push (nodes u) (Root 0)).
  Proof. unfold add, mem. destruct (M.find_opt x (index u)); [discriminate | reflexivity]. Qed.

  Lemma mem_none x u : mem x u = false -> M.find_opt x (index u) = None.
  Proof. unfold mem. destruct (M.find_opt x (index u)); congruence. Qed.

  (** A new index is a root of its own. *)
  Lemma is_root_push ns : ranked ns ->
    forall z w, is_root (A.push ns (Root 0)) z w <-> is_root ns z w \/ (z = A.length ns /\ w = A.length ns).
  Proof.
    intros Hr z w. assert (Hlen : A.length (A.push ns (Root 0)) = S (A.length ns)) by apply A.length_push.
    split.
    - induction 1 as [z r Hz Hf | z p r w Hz Hf Hp IH]; rewrite Hlen in Hz; rewrite node_push in Hf.
      + destruct (Nat.eq_dec z (A.length ns)) as [-> | Hzn]; [right; split; reflexivity |].
        left. apply (is_root_here ns z r); [lia | exact Hf].
      + destruct (Nat.eq_dec z (A.length ns)) as [-> | Hzn]; [discriminate |].
        assert (Lz : z < A.length ns) by lia.
        destruct IH as [IH | [-> ->]]; [left; exact (is_root_up ns z p r w Lz Hf IH) |].
        destruct (Hr z _ r Lz Hf) as [Hp' _]. lia.
    - intros [H | [-> ->]].
      + induction H as [z r Hz Hf | z p r w Hz Hf Hp IH].
        * apply (is_root_here _ z r); [rewrite Hlen; lia |].
          rewrite node_push. destruct (Nat.eq_dec z (A.length ns)); [lia | exact Hf].
        * apply (is_root_up _ z p r w); [rewrite Hlen; lia | | exact IH].
          rewrite node_push. destruct (Nat.eq_dec z (A.length ns)); [lia | exact Hf].
      + apply (is_root_here _ _ 0); [rewrite Hlen; lia |].
        rewrite node_push. destruct (Nat.eq_dec (A.length ns) (A.length ns)); [reflexivity | contradiction].
  Qed.

  Lemma inv_add x u : inv u -> inv (add x u).
  Proof.
    intros [Hr (Hel & Hidx & Hinv)]. destruct (mem x u) eqn:Hm; [rewrite (add_mem x u Hm); split; [| split; [| split]]; assumption |].
    rewrite (add_fresh x u Hm). pose proof (mem_none x u Hm) as Hx.
    unfold inv, indexed. cbn [index elts nodes]. rewrite !A.length_push.
    split; [| split; [| split]].
    - intros z p r Hz Hf. rewrite A.length_push in Hz |- *. rewrite node_push in Hf.
      destruct (Nat.eq_dec z (A.length (nodes u))) as [-> | Hzn]; [discriminate |].
      destruct (Hr z p r ltac:(lia) Hf) as [Hp Hlt]. split; [lia |].
      unfold rank_at. rewrite node_push. destruct (Nat.eq_dec p (A.length (nodes u))); [lia | exact Hlt].
    - rewrite Hel. reflexivity.
    - intros z i Hz. rewrite find_add in Hz. rewrite get_push. destruct (eq_dec z x) as [-> | Hzx].
      + injection Hz as <-. split; [lia |]. rewrite Hel. destruct (Nat.eq_dec _ _); [reflexivity | contradiction].
      + destruct (Hidx z i Hz) as [Li Hg]. split; [lia |].
        destruct (Nat.eq_dec i (A.length (elts u))); [lia | exact Hg].
    - intros r Lr. destruct (Nat.eq_dec r (A.length (nodes u))) as [-> | Hrn].
      + exists x. rewrite find_add. destruct (eq_dec x x); [reflexivity | contradiction].
      + destruct (Hinv r ltac:(lia)) as [y Hy]. exists y. rewrite find_add.
        destruct (eq_dec y x) as [-> | _]; [congruence | exact Hy].
  Qed.

  Lemma same_add x u a b : inv u ->
    same a b (add x u) = true <-> part_add x (fun a b => same a b u = true) a b.
  Proof.
    intro Hu. unfold part_add. destruct (mem x u) eqn:Hm.
    - rewrite (add_mem x u Hm). split; [tauto |]. intros [H | [-> ->]]; [exact H |].
      apply (same_iff u _ _ Hu). destruct (mem_cls u x Hu Hm) as (r & Hr). eauto.
    - pose proof (inv_add x u Hu) as Hu'. pose proof (mem_none x u Hm) as Hx.
      rewrite (same_iff _ _ _ Hu'), (same_iff _ _ _ Hu).
      set (n := A.length (nodes u)).
      assert (Hcls : forall c w, cls (add x u) c w <-> cls u c w \/ (c = x /\ w = n)).
      { intros c w. rewrite (add_fresh x u Hm). unfold cls. cbn [index nodes].
        destruct Hu as [Hr (_ & Hidx & _)]. split.
        - intros (i & Hi & Hiw). apply (is_root_push _ Hr) in Hiw. rewrite find_add in Hi.
          destruct (eq_dec c x) as [-> | Hcx].
          + injection Hi as <-. destruct Hiw as [Hiw | [_ ->]]; [| right; split; reflexivity].
            pose proof (is_root_source _ _ _ Hiw). unfold n in *. lia.
          + destruct (Hidx c i Hi) as [Li _]. destruct Hiw as [Hiw | [-> _]]; [| unfold n in *; lia].
            left. exists i. split; assumption.
        - intros [(i & Hi & Hiw) | [-> ->]].
          + exists i. rewrite find_add. destruct (eq_dec c x) as [-> | _]; [congruence |].
            split; [exact Hi | apply (is_root_push _ Hr); left; exact Hiw].
          + exists n. rewrite find_add. destruct (eq_dec x x); [| contradiction].
            split; [reflexivity | apply (is_root_push _ Hr); right; split; reflexivity]. }
      assert (Hnx : forall c, ~ cls u c n).
      { intros c (i & _ & Hc). destruct (is_root_target _ _ _ Hc) as [Ln _]. unfold n in Ln. lia. }
      split.
      + intros (r & Ha & Hb). apply Hcls in Ha, Hb.
        destruct Ha as [Ha | [-> ->]], Hb as [Hb | [-> Hrx]].
        * left. eauto.
        * subst r. exfalso. exact (Hnx _ Ha).
        * exfalso. exact (Hnx _ Hb).
        * right. split; reflexivity.
      + intros [(r & Ha & Hb) | [-> ->]].
        * exists r. split; apply Hcls; left; assumption.
        * exists n. split; apply Hcls; right; split; reflexivity.
  Qed.

  (** *** Union *)

  Lemma union_missing x y u : M.find_opt x (index u) = None \/ M.find_opt y (index u) = None -> union x y u = u.
  Proof.
    unfold union. intros [Hx | Hy]; [rewrite Hx; reflexivity |].
    destruct (M.find_opt x (index u)); [rewrite Hy |]; reflexivity.
  Qed.

  (** [union] stops early: the same class gives back the same union-find. *)
  Lemma union_same x y u : inv u -> same x y u = true -> union x y u = u.
  Proof.
    intros _ H. unfold same in H. unfold union.
    destruct (M.find_opt x (index u)) as [i |]; [| discriminate].
    destruct (M.find_opt y (index u)) as [j |]; [| discriminate].
    destruct (root_of (nodes u) i) as [rx kx], (root_of (nodes u) j) as [ry ky].
    cbn [fst] in H. cbv beta iota zeta. rewrite H. reflexivity.
  Qed.

  Lemma inv_union x y u : inv u -> inv (union x y u).
  Proof.
    intro Hu.
    destruct (M.find_opt x (index u)) as [i |] eqn:Hi; [| rewrite union_missing by auto; exact Hu].
    destruct (M.find_opt y (index u)) as [j |] eqn:Hj; [| rewrite union_missing by auto; exact Hu].
    destruct (root_of (nodes u) i) as [rx kx] eqn:Ex, (root_of (nodes u) j) as [ry ky] eqn:Ey.
    destruct (Nat.eq_dec rx ry) as [<- | Hne].
    - rewrite union_same; [exact Hu | exact Hu |].
      unfold same. rewrite Hi, Hj, Ex, Ey. apply Nat.eqb_refl.
    - destruct (union_link x y u i j rx kx ry ky Hu Hi Hj Ex Ey Hne) as (r1 & r2 & _ & HI & HE & HL & _ & HR).
      split; [exact HR |]. exact (indexed_nodes u _ HI HE HL (proj2 Hu)).
  Qed.

  Lemma same_union x y u a b : inv u ->
    same a b (union x y u) = true <-> part_union x y (fun a b => same a b u = true) a b.
  Proof.
    intro Hu. pose proof (per_same u Hu) as Hper.
    assert (Hmissing : forall z, M.find_opt z (index u) = None -> forall c, same c z u = false /\ same z c u = false).
    { intros z Hz c. unfold same. rewrite Hz. destruct (M.find_opt c (index u)); split; reflexivity. }
    destruct (M.find_opt x (index u)) as [i |] eqn:Hi.
    2:{ rewrite union_missing by auto. unfold part_union. pose proof (Hmissing x Hi) as Hn.
        split; [tauto |]. intros [H | [[H _] | [_ H]]]; [exact H | rewrite (proj1 (Hn a)) in H | rewrite (proj2 (Hn b)) in H]; discriminate. }
    destruct (M.find_opt y (index u)) as [j |] eqn:Hj.
    2:{ rewrite union_missing by auto. unfold part_union. pose proof (Hmissing y Hj) as Hn.
        split; [tauto |]. intros [H | [[_ H] | [H _]]]; [exact H | rewrite (proj2 (Hn b)) in H | rewrite (proj1 (Hn a)) in H]; discriminate. }
    destruct (root_of (nodes u) i) as [rx kx] eqn:Ex, (root_of (nodes u) j) as [ry ky] eqn:Ey.
    destruct Hu as [Hr Hix]. pose proof Hix as (_ & Hidx & _).
    destruct (root_of_spec _ i Hr (proj1 (Hidx x i Hi))) as [Rx _]. rewrite Ex in Rx. cbn in Rx.
    destruct (root_of_spec _ j Hr (proj1 (Hidx y j Hj))) as [Ry _]. rewrite Ey in Ry. cbn in Ry.
    assert (Cx : cls u x rx) by (exists i; split; assumption).
    assert (Cy : cls u y ry) by (exists j; split; assumption).
    assert (Hu : inv u) by (split; assumption).
    destruct (Nat.eq_dec rx ry) as [<- | Hne].
    - assert (Hs : same x y u = true) by (apply (same_iff u _ _ Hu); eauto).
      rewrite (union_same x y u Hu Hs). symmetry. exact (part_union_same x y _ Hper Hs a b).
    - pose proof (inv_union x y u Hu) as Hu'.
      destruct (union_link x y u i j rx kx ry ky Hu Hi Hj Ex Ey Hne) as (r1 & r2 & Hr12 & HI & _ & _ & Hiff & _).
      assert (Hne12 : r1 <> r2) by (destruct Hr12 as [[-> ->] | [-> ->]]; congruence).
      assert (Hc : forall z w, cls (union x y u) z w <-> (cls u z w /\ w <> r1) \/ (cls u z r1 /\ w = r2)).
      { intros z w. unfold cls. rewrite HI. split.
        - intros (k & Hk & Hkw). apply Hiff in Hkw as [[H1 H2] | [H1 H2]]; [left | right]; split; eauto.
        - intros [[(k & Hk & H1) H2] | [(k & Hk & H1) H2]]; exists k; split; try exact Hk; apply Hiff; [left | right]; auto. }
      rewrite (same_iff _ _ _ Hu'). unfold part_union. rewrite !(same_iff u _ _ Hu).
      assert (G : forall a b, (exists w, cls (union x y u) a w /\ cls (union x y u) b w) <->
                  (exists w, cls u a w /\ cls u b w) \/ (cls u a r1 /\ cls u b r2) \/ (cls u a r2 /\ cls u b r1)).
      { intros a' b'. split.
        - intros (w & Ha & Hb). apply Hc in Ha, Hb.
          destruct Ha as [[Ha Ha'] | [Ha ->]], Hb as [[Hb Hb'] | [Hb Hb']].
          + left. eauto.
          + subst w. right. right. split; assumption.
          + right. left. split; assumption.
          + left. eauto.
        - intros [(w & Ha & Hb) | [[Ha Hb] | [Ha Hb]]].
          + destruct (Nat.eq_dec w r1) as [-> | Hw].
            * exists r2. split; apply Hc; right; split; (assumption || reflexivity).
            * exists w. split; apply Hc; left; split; assumption.
          + exists r2. split; apply Hc; [right; split; [exact Ha | reflexivity] | left; split; [exact Hb | congruence]].
          + exists r2. split; apply Hc; [left; split; [exact Ha | congruence] | right; split; [exact Hb | reflexivity]]. }
      rewrite G, (rel_root u a x rx Cx), (rel_root u a y ry Cy), (rel_root' u b y ry Cy), (rel_root' u b x rx Cx).
      destruct Hr12 as [[-> ->] | [-> ->]]; tauto.
  Qed.

  (** *** Compression *)

  Lemma compress_cases x u : inv u ->
    compress x u = u \/
    (index (compress x u) = index u /\ elts (compress x u) = elts u /\
     A.length (nodes (compress x u)) = A.length (nodes u) /\ ranked (nodes (compress x u)) /\
     forall a b, is_root (nodes (compress x u)) a b <-> is_root (nodes u) a b).
  Proof.
    intros [Hr (_ & Hidx & _)]. unfold compress.
    destruct (M.find_opt x (index u)) as [i |] eqn:Hi; [right | left; reflexivity]. cbn [index elts nodes].
    destruct (root_of_spec _ i Hr (proj1 (Hidx x i Hi))) as [Ri _].
    destruct (compress_from_spec _ _ _ Hr Ri) as (L & _ & K & I).
    auto.
  Qed.

  Lemma inv_compress x u : inv u -> inv (compress x u).
  Proof.
    intro Hu. destruct (compress_cases x u Hu) as [-> | (HI & HE & HL & HR & _)]; [exact Hu |].
    split; [exact HR | exact (indexed_nodes u _ HI HE HL (proj2 Hu))].
  Qed.

  Lemma find_compress x a u : inv u -> find a (compress x u) = find a u.
  Proof.
    intro Hu. pose proof (inv_compress x u Hu) as Hu'.
    destruct (compress_cases x u Hu) as [-> | (HI & HE & HL & HR & I)]; [reflexivity |].
    apply option_ext. intro y. rewrite (find_iff _ _ _ Hu'), (find_iff _ _ _ Hu), HI.
    split; intros (r & Hc & Hy); exists r; split; try exact Hy; revert Hc; apply cls_same_roots; auto.
    intros a' b'. symmetry. apply I.
  Qed.

  (** *** Elements, representatives and classes *)

  Lemma mem_same x u : inv u -> mem x u = same x x u.
  Proof.
    intro Hu. destruct (mem x u) eqn:Hm.
    - symmetry. apply (same_iff u _ _ Hu). destruct (mem_cls u x Hu Hm) as (r & Hr). eauto.
    - unfold same. rewrite (mem_none x u Hm). reflexivity.
  Qed.

  Lemma find_none x u : inv u -> find x u = None <-> mem x u = false.
  Proof. intros _. unfold find, mem. destruct (M.find_opt x (index u)); split; congruence. Qed.

  Lemma find_same x r u : inv u -> find x u = Some r -> same x r u = true.
  Proof.
    intros Hu Hf. apply (find_iff u _ _ Hu) in Hf as (w & Hx & Hr). apply (same_iff u _ _ Hu).
    exists w. split; [exact Hx |]. exists w. split; [exact Hr |].
    destruct Hx as (i & _ & Hiw). apply is_root_self. exact (is_root_target _ _ _ Hiw).
  Qed.

  Lemma same_find a b u : inv u -> same a b u = true <-> find a u <> None /\ find a u = find b u.
  Proof.
    intro Hu. rewrite (same_iff u _ _ Hu). split.
    - intros (r & Ha & Hb).
      assert (Lr : r < A.length (nodes u)).
      { destruct Ha as (i & _ & Hir). exact (proj1 (is_root_target _ _ _ Hir)). }
      pose proof (index_elt u (proj2 Hu) r a Lr) as Hy.
      assert (Fa : find a u = Some (A.get (elts u) r a)) by (apply (find_iff u _ _ Hu); eauto).
      assert (Fb : find b u = Some (A.get (elts u) r a)) by (apply (find_iff u _ _ Hu); eauto).
      rewrite Fa, Fb. split; [discriminate | reflexivity].
    - intros [Hn Heq]. destruct (find a u) as [y |] eqn:Fa; [| contradiction].
      symmetry in Heq.
      apply (find_iff u _ _ Hu) in Fa as (r & Ha & Hy), Heq as (r' & Hb & Hy').
      rewrite Hy in Hy'. injection Hy' as <-. eauto.
  Qed.

  Lemma elements_spec x u : In x (elements u) <-> mem x u = true.
  Proof.
    unfold elements, mem. rewrite in_map_iff. split.
    - intros [[k i] [<- Hin]]. apply M.bindings_spec in Hin. cbn. rewrite Hin. reflexivity.
    - intro H. destruct (M.find_opt x (index u)) as [i |] eqn:Hf; [| discriminate].
      exists (x, i). split; [reflexivity |]. apply M.bindings_spec. exact Hf.
  Qed.

  Lemma elements_nodup u : NoDup (elements u).
  Proof. apply M.bindings_nodup. Qed.

  Lemma count_spec u : inv u ->
    count u = length (filter (fun x => match find x u with
                                       | Some r => E.equal r x
                                       | None => false
                                       end) (elements u)).
  Proof.
    intro Hu. pose proof Hu as [Hr Hix]. pose proof Hix as (Hel & Hidx & _).
    pose proof (index_elt u Hix) as Hinv. unfold count, elements.
    assert (G : forall l, (forall b, In b l -> M.find_opt (fst b) (index u) = Some (snd b)) ->
      length (filter (fun b => is_root_node (node_at (nodes u) (snd b))) l) =
      length (filter (fun x => match find x u with Some r => E.equal r x | None => false end) (map fst l))).
    { induction l as [| [k i] l IH]; intro Hl; [reflexivity |].
      assert (Hk : M.find_opt k (index u) = Some i) by exact (Hl (k, i) (or_introl eq_refl)).
      specialize (IH (fun b Hb => Hl b (or_intror Hb))).
      destruct (Hidx k i Hk) as [Li Hget].
      destruct (root_of_spec _ i Hr Li) as [Ri _].
      assert (E' : is_root_node (node_at (nodes u) i) =
                   match find k u with Some r => E.equal r k | None => false end).
      { unfold find. rewrite Hk.
        destruct (node_at (nodes u) i) as [s | p s] eqn:Hn; cbn [is_root_node].
        - rewrite (is_root_at_root _ _ _ _ Hn Ri), Hget. symmetry. apply equal_refl.
        - symmetry. apply equal_false. intro Heq.
          destruct (is_root_target _ _ _ Ri) as [Lr [kr Hkr]].
          pose proof (Hinv _ k Lr) as Hk'. rewrite Heq, Hk in Hk'. injection Hk' as Hk'.
          rewrite <- Hk' in Hkr. congruence. }
      cbn [filter map snd fst]. rewrite <- E'. destruct (is_root_node (node_at (nodes u) i)); cbn; rewrite IH; reflexivity. }
    apply G. intros [k i] Hin. apply M.bindings_spec. exact Hin.
  Qed.
  (** *** Depth *)

  Lemma depth_find x u : inv u -> find x u = Some x -> depth x u = 0.
  Proof.
    intros Hu Hf. apply (find_iff u _ _ Hu) in Hf as (r & (i & Hi & Hir) & Hx).
    rewrite Hi in Hx. injection Hx as <-.
    unfold depth. rewrite Hi. destruct (is_root_target _ _ _ Hir) as [_ [k Hk]].
    cbn [steps]. rewrite Hk. reflexivity.
  Qed.

  Lemma depth_missing x u : mem x u = false -> depth x u = 0.
  Proof. unfold depth, mem. destruct (M.find_opt x (index u)); [discriminate | reflexivity]. Qed.

  (** *** The invariant, decided *)

  (** The second parts of a list of pairs are distinct when the first parts
      are, and the second part determines the first. *)
  Lemma nodup_snd {X Y : Type} (l : list (X * Y)) : NoDup (map fst l) ->
    (forall a b, In a l -> In b l -> snd a = snd b -> fst a = fst b) -> NoDup (map snd l).
  Proof.
    induction l as [| [x y] l IH]; cbn; intros Hd Hinj; [constructor |].
    inversion Hd as [| ? ? Hx Hd']; subst. constructor.
    - intro Hy. apply in_map_iff in Hy as [[x' y'] [Ey Hin]]. cbn in Ey. subst y'.
      assert (x' = x) by exact (Hinj (x', y) (x, y) (or_intror Hin) (or_introl eq_refl) eq_refl). subst x'.
      apply Hx. apply in_map_iff. exists (x, y). split; [reflexivity | exact Hin].
    - apply IH; [exact Hd' | intros a b Ha Hb; apply Hinj; right; assumption].
  Qed.

  (** Each index is the index of one element at most. *)
  Lemma snd_nodup u : A.length (elts u) = A.length (nodes u) ->
    (forall x i, M.find_opt x (index u) = Some i -> i < A.length (nodes u) /\ A.get (elts u) i x = x) ->
    NoDup (map snd (M.bindings (index u))).
  Proof.
    intros Hel Hidx. apply nodup_snd; [apply M.bindings_nodup |].
    intros [x i] [y j] Hx Hy Eij. cbn in *. subst j. apply M.bindings_spec in Hx, Hy.
    destruct (Hidx x i Hx) as [Li Gx]. destruct (Hidx y i Hy) as [_ Gy].
    rewrite <- Gx, <- Gy. apply A.get_default. rewrite Hel. exact Li.
  Qed.

  Lemma invb_spec u : invb u = true <-> inv u.
  Proof.
    unfold invb, inv, indexed, ranked, rank_at.
    set (n := A.length (nodes u)). set (bs := M.bindings (index u)).
    rewrite !andb_true_iff, !forallb_forall.
    assert (Hbs : forall x i, In (x, i) bs <-> M.find_opt x (index u) = Some i) by (intros; apply M.bindings_spec).
    split.
    - intros [[[E1 E2] F1] F2]. apply Nat.eqb_eq in E1, E2.
      assert (Hidx : forall x i, M.find_opt x (index u) = Some i -> i < n /\ A.get (elts u) i x = x).
      { intros x i Hx. apply Hbs in Hx. specialize (F1 _ Hx). cbn [fst snd] in F1.
        apply andb_true_iff in F1 as [F1 F1'].
        split; [apply Nat.ltb_lt; exact F1 | apply E.equal_spec; exact F1']. }
      split; [| split; [exact E1 | split; [exact Hidx |]]].
      + intros i p k Hi Hn. assert (Hs : In i (seq 0 n)) by (apply in_seq; lia).
        specialize (F2 i Hs). rewrite Hn in F2. apply andb_true_iff in F2 as [F2 F2'].
        split; apply Nat.ltb_lt; assumption.
      + intros r Hr.
        assert (Hincl : incl (seq 0 n) (map snd bs)).
        { apply NoDup_length_incl.
          - exact (snd_nodup u E1 Hidx).
          - rewrite length_seq, length_map. lia.
          - intros i Hi. apply in_map_iff in Hi as [[x i'] [<- Hx]]. apply Hbs in Hx.
            apply in_seq. destruct (Hidx x i' Hx). cbn. lia. }
        assert (Hin : In r (map snd bs)) by (apply Hincl, in_seq; lia).
        apply in_map_iff in Hin as [[x r'] [Er Hx]]. cbn in Er. subst r'. exists x. apply Hbs. exact Hx.
    - intros (Hr & E1 & Hidx & Hsurj).
      split; [split; [split |] |].
      + apply Nat.eqb_eq. exact E1.
      + apply Nat.eqb_eq.
        pose proof (snd_nodup u E1 Hidx) as Hnd.
        assert (I1 : incl (map snd bs) (seq 0 n)).
        { intros i Hi. apply in_map_iff in Hi as [[x i'] [<- Hx]]. apply Hbs in Hx.
          apply in_seq. destruct (Hidx x i' Hx). cbn. lia. }
        assert (I2 : incl (seq 0 n) (map snd bs)).
        { intros r Hr'. apply in_seq in Hr'. destruct (Hsurj r ltac:(lia)) as [x Hx].
          apply in_map_iff. exists (x, r). split; [reflexivity | apply Hbs; exact Hx]. }
        assert (L1 : length (map snd bs) <= length (seq 0 n)) by (apply NoDup_incl_length; assumption).
        assert (L2 : length (seq 0 n) <= length (map snd bs)) by (apply NoDup_incl_length; [apply seq_NoDup | exact I2]).
        rewrite length_map, length_seq in L1, L2. lia.
      + intros [x i] Hx. apply Hbs in Hx. destruct (Hidx x i Hx) as [Li Gi]. cbn [fst snd].
        apply andb_true_iff. split; [apply Nat.ltb_lt; exact Li | apply E.equal_spec; exact Gi].
      + intros i Hi. apply in_seq in Hi. destruct (node_at (nodes u) i) as [s | p k] eqn:Hn; [reflexivity |].
        destruct (Hr i p k ltac:(lia) Hn) as [Hp Hlt]. apply andb_true_iff. split; apply Nat.ltb_lt; assumption.
  Qed.
End Laws.
