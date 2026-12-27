(** * Link-cut trees

    A forest that changes, as DynForest.v asks: [link], [cut] and
    [path_max], each in [O(log n)] amortized for [n] nodes (Sleator and
    Tarjan's link-cut trees, with splay trees). Each vertex and each edge of
    the forest is a node, and an edge is linked to the nodes of its ends, so
    the heaviest edge on a path is the heaviest node on it.

    - The nodes are in a persistent array ([PArraySig]), each with its
      parent, its children, whether its subtree is to be turned round
      ([rev]), its edge ([key]) and the heaviest edge of its subtree
      ([agg]). The forest is cut into paths, each held by a splay tree, in
      order from the top down; the root of each splay tree keeps, as its
      parent, the node its path hangs from.
    - [push], [rotate], [splay]: the splay tree of a node, with the node at
      its root, after its marks to turn round are pushed down. [access v]:
      the path from [v] up to the root of its tree, made one splay tree, with
      [v] at its root. [evert v]: the tree, with [v] as its root: its path
      to the root, turned round. [find_root v]: the root of the tree of [v].
    - [vertex x], [edge_node e]: the node of [x], new if [x] has none; a new
      node for [e], from the free list ([free]) if there is one. [link e]
      hangs the node of [e] from that of one end, and that of the other end
      from it ([hang]); [cut e] takes both links out ([unhang]) and frees
      the node of [e]. [verts] maps each vertex to its node, [eidx] each pair
      of ends to the node of the edge between them.
    - [path_max u v]: [evert u], then the root of the tree of [v]: if it is
      [u], [v] is in the tree of [u], [access v] has made the path from [u]
      to [v] one splay tree, and the [agg] of its root is the heaviest edge
      on it.

    The splay trees lose and gain nodes only through [hang] and [unhang], so
    the proofs (LinkCutTree.v to LinkCutLaws.v) follow them as trees of
    indexes. *)

From Stdlib Require Import List Bool Arith Permutation Lia.
Import ListNotations.
From Fungi.spec  Require Import Graph.
From Fungi.model Require Import Sigs.
From Fungi.algo.span Require Import Forest DynForest.

(* no induction principles: they would be extracted *)
#[local] Unset Elimination Schemes.

(** ** The code *)

Module LinkCut (W : WeightSig) (V : EqSig) (M : MapSig with Definition key := V.t) (A : PArraySig).
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  Definition edge : Type := (V.t * V.t * W.t)%type.

  (** A node: its parent in its splay tree, or the parent of its path if it
      is the root of one; its children; whether its subtree is to be turned
      round; its edge, for the node of an edge; and the heaviest edge of its
      subtree. *)
  Record node : Type := Node {
    par : option nat; lc : option nat; rc : option nat; rev : bool;
    key : option edge; agg : option edge }.

  Definition blank : node := Node None None None false None None.

  (** The nodes, in a persistent array; the index of the node of each
      vertex; of each edge, by its ends, both ways; and the indexes of
      the nodes of edges that were cut, to use again. *)
  Record lct : Type := Lct { nodes : A.t node; verts : M.t nat; eidx : M.t (M.t nat); free : list nat }.
  Definition t : Type := lct.

  Definition empty : t := Lct A.empty M.empty M.empty [].

  (** **** One node *)

  Definition rd (a : A.t node) (i : nat) : node := A.get a i blank.

  Definition set_par (n : node) (p : option nat) : node := Node p (lc n) (rc n) (rev n) (key n) (agg n).
  Definition set_lc (n : node) (c : option nat) : node := Node (par n) c (rc n) (rev n) (key n) (agg n).
  Definition set_rc (n : node) (c : option nat) : node := Node (par n) (lc n) c (rev n) (key n) (agg n).
  Definition set_rev (n : node) (b : bool) : node := Node (par n) (lc n) (rc n) b (key n) (agg n).
  Definition set_agg (n : node) (g : option edge) : node := Node (par n) (lc n) (rc n) (rev n) (key n) g.

  (* the child on the right if [d], else on the left *)
  Definition child (n : node) (d : bool) : option nat := if d then rc n else lc n.
  Definition set_child (n : node) (d : bool) (c : option nat) : node := if d then set_rc n c else set_lc n c.

  (** The heavier of two edges, if any. *)
  Definition heavier (o1 o2 : option edge) : option edge :=
    match o1, o2 with
    | None, _ => o2
    | _, None => o1
    | Some e1, Some e2 => if W.leb (snd e1) (snd e2) then o2 else o1
    end.

  Definition agg_at (a : A.t node) (c : option nat) : option edge :=
    match c with None => None | Some c => agg (rd a c) end.

  (** [pull a x]: the heaviest edge of the subtree of [x], again. *)
  Definition pull (a : A.t node) (x : nat) : A.t node :=
    let n := rd a x in
    A.set a x (set_agg n (heavier (agg_at a (lc n)) (heavier (key n) (agg_at a (rc n))))).

  (** [flip a c]: the subtree of [c] to be turned round, or not any more. *)
  Definition flip (a : A.t node) (c : option nat) : A.t node :=
    match c with None => a | Some c => let n := rd a c in A.set a c (set_rev n (negb (rev n))) end.

  (** [push a x]: if the subtree of [x] is to be turned round, its children
      change sides, and their subtrees are to be turned round. *)
  Definition push (a : A.t node) (x : nat) : A.t node :=
    let n := rd a x in
    if rev n then flip (flip (A.set a x (Node (par n) (rc n) (lc n) false (key n) (agg n))) (lc n)) (rc n)
    else a.

  Definition is_child (c : option nat) (x : nat) : bool :=
    match c with Some y => Nat.eqb y x | None => false end.

  (** [is_root a x]: whether [x] is the root of its splay tree: no parent,
      or one of which it is not a child, the parent of its path. *)
  Definition is_root (a : A.t node) (x : nat) : bool :=
    match par (rd a x) with
    | None => true
    | Some y => let m := rd a y in negb (is_child (lc m) x || is_child (rc m) x)
    end.

  (** **** Splay trees *)

  (** [rotate a x]: [x] in the place of its parent [y], which becomes its
      child, on the other side: the nodes stay in the same order. [x] and
      [y] are not to be turned round. *)
  Definition rotate (a : A.t node) (x : nat) : A.t node :=
    match par (rd a x) with
    | None => a
    | Some y =>
        let ny := rd a y in
        let d := is_child (rc ny) x in
        let z := par ny in
        let b := child (rd a x) (negb d) in
        let a := A.set a y (set_child (set_par ny (Some x)) d b) in
        let a := match b with Some b => A.set a b (set_par (rd a b) (Some y)) | None => a end in
        let a := A.set a x (set_child (set_par (rd a x) z) (negb d) (Some y)) in
        let a := match z with
                 | Some z =>
                     let nz := rd a z in
                     if is_child (lc nz) y then A.set a z (set_lc nz (Some x))
                     else if is_child (rc nz) y then A.set a z (set_rc nz (Some x))
                     else a
                 | None => a
                 end in
        pull (pull a y) x
    end.

  (** [splay_loop a x fuel]: [x] up to the root of its splay tree, two
      levels at a time: if [x] and its parent are on the same side, the
      parent goes up first (zig-zig); else [x] goes up twice (zig-zag). *)
  Fixpoint splay_loop (a : A.t node) (x : nat) (fuel : nat) {struct fuel} : A.t node :=
    match fuel with
    | O => a
    | S k =>
        if is_root a x then a else
        match par (rd a x) with
        | None => a
        | Some y =>
            if is_root a y then splay_loop (rotate (push (push a y) x) x) x k
            else
              match par (rd a y) with
              | None => a
              | Some z =>
                  let a := push (push (push a z) y) x in
                  let same := Bool.eqb (is_child (rc (rd a y)) x) (is_child (rc (rd a z)) y) in
                  splay_loop (if same then rotate (rotate a y) x else rotate (rotate a x) x) x k
              end
        end
    end.

  (** [splay a x]: [x] at the root of its splay tree, not to be turned
      round. *)
  Definition splay (a : A.t node) (x : nat) : A.t node := push (splay_loop a x (A.length a)) x.

  (** **** Paths *)

  Fixpoint access_loop (a : A.t node) (x : nat) (last : option nat) (fuel : nat) {struct fuel} : A.t node :=
    match fuel with
    | O => a
    | S k =>
        let a := splay a x in
        let a := pull (A.set a x (set_rc (rd a x) last)) x in
        match par (rd a x) with
        | None => a
        | Some w => access_loop a w (Some x) k
        end
    end.

  (** [access a v]: the path from the root of the tree of [v] to [v], in
      one splay tree, with [v] at its root. *)
  Definition access (a : A.t node) (v : nat) : A.t node := splay (access_loop a v None (A.length a)) v.

  (** [evert a v]: [v] the root of its tree: the path to it turned round. *)
  Definition evert (a : A.t node) (v : nat) : A.t node := flip (access a v) (Some v).

  Fixpoint leftmost (a : A.t node) (x : nat) (fuel : nat) {struct fuel} : nat * A.t node :=
    match fuel with
    | O => (x, a)
    | S k =>
        let a := push a x in
        match lc (rd a x) with None => (x, a) | Some c => leftmost a c k end
    end.

  (** [find_root a v]: the root of the tree of [v], at the root of its
      splay tree. *)
  Definition find_root (a : A.t node) (v : nat) : nat * A.t node :=
    let a := access a v in
    let r := leftmost a v (A.length a) in
    (fst r, splay (snd r) (fst r)).

  (** [hang a x y]: the tree of [x] hung from [y], in another tree. *)
  Definition hang (a : A.t node) (x y : nat) : A.t node :=
    let a := evert a x in A.set a x (set_par (rd a x) (Some y)).

  (** [unhang a u v]: the link between [u] and [v] taken out. *)
  Definition unhang (a : A.t node) (u v : nat) : A.t node :=
    let a := access (evert a u) v in
    let n := rd a v in
    let a := pull (A.set a v (set_lc n None)) v in
    match lc n with Some c => A.set a c (set_par (rd a c) None) | None => a end.

  (** **** Forests *)

  (** [vertex x f]: the node of [x], a new one if [x] has none. *)
  Definition vertex (x : V.t) (f : t) : nat * t :=
    match M.find_opt x (verts f) with
    | Some i => (i, f)
    | None =>
        let i := A.length (nodes f) in
        (i, Lct (A.push (nodes f) blank) (M.add x i (verts f)) (eidx f) (free f))
    end.

  (** [edge_node e f]: a node for [e], one that was freed if any. *)
  Definition edge_node (e : edge) (f : t) : nat * t :=
    let n := Node None None None false (Some e) (Some e) in
    match free f with
    | i :: fr => (i, Lct (A.set (nodes f) i n) (verts f) (eidx f) fr)
    | [] => (A.length (nodes f), Lct (A.push (nodes f) n) (verts f) (eidx f) [])
    end.

  Definition inner (m : M.t (M.t nat)) (x : V.t) : M.t nat :=
    match M.find_opt x m with Some m' => m' | None => M.empty end.

  Definition put (x y : V.t) (i : nat) (m : M.t (M.t nat)) : M.t (M.t nat) := M.add x (M.add y i (inner m x)) m.
  Definition unput (x y : V.t) (m : M.t (M.t nat)) : M.t (M.t nat) := M.add x (M.remove y (inner m x)) m.

  (** [link e f]: [f] with the edge [e], whose ends it does not join: a
      node for [e], hung from one end, and the tree of the other end hung
      from it. *)
  Definition link (e : edge) (f : t) : t :=
    let a := fst (fst e) in
    let b := snd (fst e) in
    let '(ia, f) := vertex a f in
    let '(ib, f) := vertex b f in
    let '(ix, f) := edge_node e f in
    let arr := hang (hang (nodes f) ix ib) ia ix in
    Lct arr (verts f) (put a b ix (put b a ix (eidx f))) (free f).

  (** [cut e f]: [f] without its edge [e]: the node of [e] taken out of
      its tree, and freed. *)
  Definition cut (e : edge) (f : t) : t :=
    let a := fst (fst e) in
    let b := snd (fst e) in
    match M.find_opt a (verts f), M.find_opt b (verts f), M.find_opt b (inner (eidx f) a) with
    | Some ia, Some ib, Some ix =>
        let arr := A.set (unhang (unhang (nodes f) ia ix) ix ib) ix blank in
        Lct arr (verts f) (unput a b (unput b a (eidx f))) (ix :: free f)
    | _, _, _ => f
    end.

  (** [path_max u v f]: [u] made the root of its tree; if it is the root of
      the tree of [v], the path from [u] to [v] is in one splay tree, whose
      root knows its heaviest edge. *)
  Definition path_max (u v : V.t) (f : t) : option edge * t :=
    if V.equal u v then (None, f) else
    match M.find_opt u (verts f), M.find_opt v (verts f) with
    | Some iu, Some iv =>
        let a := evert (nodes f) iu in
        let r := find_root a iv in
        (if Nat.eqb (fst r) iu then agg (rd (snd r) iu) else None, Lct (snd r) (verts f) (eidx f) (free f))
    | _, _ => (None, f)
    end.

  Fixpoint collect (a : A.t node) (i : nat) (acc : list edge) : list edge :=
    match i with
    | O => acc
    | S k => collect a k (match key (rd a k) with Some e => e :: acc | None => acc end)
    end.

  (** The edges: those of the nodes. *)
  Definition edges (f : t) : list edge := collect (nodes f) (A.length (nodes f)) [].

  Definition touches (v : V.t) (f : t) : bool :=
    match M.bindings (inner (eidx f) v) with [] => false | _ => true end.

  Definition joins (u v : V.t) (f : t) : bool :=
    match M.find_opt v (inner (eidx f) u) with Some _ => true | None => false end.
End LinkCut.
