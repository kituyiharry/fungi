(** * Union-find: the specification

    A union-find is specified against its model, a partition, as the relation
    "in the same class" (model/UnionFind.v): [same a b u] says whether [a] and
    [b] are in the same class of [u], and each operation does to that relation
    what the operation of the model does.
    - [UnionFindOf E]: the operations of a union-find of elements [E], which
      have a boolean equality ([EqSig], model/Sigs.v).
    - [UnionFindLaws]: the laws, for the union-finds that keep the invariant
      [inv], which every one built by the operations keeps. [same] on the
      result of each operation is what the model gives:
<<
        u  ---- union x y ---->  union x y u
        |                            |
        | same                       | same
        v                            v
        R  -- part_union x y -->  R, with the classes of x and y joined
>>
      [find] gives a representative of the class, the same for the whole
      class, and [count] the number of classes. [union] gives back [u] itself
      when [x] and [y] are already in the same class, and [compress] changes
      no representative.

    support/UnionFind.v has a union-find that keeps these laws. *)

From Stdlib Require Import List.
Import ListNotations.
From Fungi.model Require Import Sigs.
From Fungi.model Require Export UnionFind.

(** The operations of a union-find of elements [E]. *)
Module Type UnionFindOf (E : EqSig).
  (** A union-find: disjoint classes of elements. *)
  Parameter t : Type.

  (** No elements. *)
  Parameter empty    : t.
  (** [add x u]: [u], with [x] in a class of its own if it is new; [u] if
      [x] is already there. *)
  Parameter add      : E.t -> t -> t.
  (** [mem x u]: whether [u] holds [x]. *)
  Parameter mem      : E.t -> t -> bool.
  (** [find x u]: the representative of the class of [x], an element of it,
      the same for every element of the class; [None] if [u] has no [x]. *)
  Parameter find     : E.t -> t -> option E.t.
  (** [union x y u]: [u], with the classes of [x] and [y] joined; [u] if
      either is missing, or if they are already in the same class. *)
  Parameter union    : E.t -> E.t -> t -> t.
  (** [same x y u]: whether [x] and [y] are both in [u], in the same class. *)
  Parameter same     : E.t -> E.t -> t -> bool.
  (** [compress x u]: [u], with the same classes and representatives,
      reorganised so that finding those of [x] and the elements on its way
      is faster from then on. *)
  Parameter compress : E.t -> t -> t.
  (** The elements, each once, in no particular order. *)
  Parameter elements : t -> list E.t.
  (** The number of classes. *)
  Parameter count    : t -> nat.
  (** [depth x u]: how many steps [find x u] takes to the representative,
      for tests and measurements; [0] for a representative, and for an
      element [u] does not have. *)
  Parameter depth    : E.t -> t -> nat.
  (** Whether a union-find keeps the invariant [inv] of the laws, decided:
      every union-find that the operations make does. For tests. *)
  Parameter invb     : t -> bool.
End UnionFindOf.

Module Type UnionFindLaws (E : EqSig) (Import U : UnionFindOf E).
  (** What every union-find made by the operations keeps. *)
  Parameter inv : t -> Prop.

  Axiom inv_empty : inv empty.
  Axiom inv_add   : forall x u, inv u -> inv (add x u).
  Axiom inv_union : forall x y u, inv u -> inv (union x y u).
  Axiom inv_compress : forall x u, inv u -> inv (compress x u).
  (** [invb] decides [inv]. *)
  Axiom invb_spec : forall u, invb u = true <-> inv u.

  (** Each operation does to "in the same class" what the model does. *)
  Axiom same_empty : forall a b, same a b empty = true <-> part_empty a b.
  Axiom same_add   : forall x u a b, inv u ->
    same a b (add x u) = true <-> part_add x (fun a b => same a b u = true) a b.
  Axiom same_union : forall x y u a b, inv u ->
    same a b (union x y u) = true <-> part_union x y (fun a b => same a b u = true) a b.

  (** An element is held when it is in a class: its own. *)
  Axiom mem_same : forall x u, inv u -> mem x u = same x x u.

  (** The representative: one for each class, and in it. *)
  Axiom find_none : forall x u, inv u -> find x u = None <-> mem x u = false.
  Axiom find_same : forall x r u, inv u -> find x u = Some r -> same x r u = true.
  Axiom same_find : forall a b u, inv u ->
    same a b u = true <-> find a u <> None /\ find a u = find b u.

  (** [union] of two elements in the same class gives back the union-find it
      was given, without changing it. *)
  Axiom union_same : forall x y u, inv u -> same x y u = true -> union x y u = u.

  (** [compress] changes no representative, so no class. *)
  Axiom find_compress : forall x a u, inv u -> find a (compress x u) = find a u.

  (** A representative, and a missing element, are no steps away. *)
  Axiom depth_find    : forall x u, inv u -> find x u = Some x -> depth x u = 0.
  Axiom depth_missing : forall x u, mem x u = false -> depth x u = 0.

  Axiom elements_spec  : forall x u, In x (elements u) <-> mem x u = true.
  Axiom elements_nodup : forall u, NoDup (elements u).

  (** One class for each representative: the elements that represent
      themselves. *)
  Axiom count_spec : forall u, inv u ->
    count u = length (filter (fun x => match find x u with
                                       | Some r => E.equal r x
                                       | None => false
                                       end) (elements u)).
End UnionFindLaws.

Module Type LawfulUnionFindOf (E : EqSig) := UnionFindOf E <+ UnionFindLaws E.
