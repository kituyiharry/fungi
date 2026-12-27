(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/support/UnionFind.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** A union-find.

    A persistent union-find, after the one in src/legacy/unionfind.ml:
    each element has an index, [0] to [n - 1], in the order it was added, and
    the node at its index in a persistent array is a root of a class, or a
    link to the index of its parent. Following the links from an element leads
    to the root of its class, its representative:
    {v
      a -> b -> d       c -> d       d (root)       e (root)
    v}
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
    {[
      module Uf = Disjoint.Make (String) (Map.Make (String)) (Parray)

      let u = List.fold_left (fun u x -> Uf.add x u) Uf.empty
                ["a"; "b"; "c"; "d"]
      let u = Uf.union "a" "b" (Uf.union "c" "d" u)
      let _ = Uf.same "a" "b" u      (* true *)
      let _ = Uf.same "a" "c" u      (* false *)
      let _ = Uf.count u             (* 2 *)
      let _ = Uf.union "a" "b" u == u  (* true: already together *)
    ]} *)

val seq : int -> int -> int list

module type EqSig = Sigs.EqSig

module type MapSig = Sigs.MapSig

module type PArraySig = Sigs.PArraySig

(** A union-find of elements [E], over maps [M] from them and persistent
    arrays [A]: [Core], with its type abstract. *)
module Make :
 functor (E:EqSig) ->
 functor (M:MapSig with type key = E.t) ->
 functor (A:PArraySig) ->
 sig
  (** A union-find. *)
  type t

  (** No elements. *)
  val empty : t

  (** [add x u]: [u], with [x] at the next index, a root of rank 0, if it is
      new. *)
  val add : E.t -> t -> t

  (** [mem x u]: whether [u] holds [x]. *)
  val mem : E.t -> t -> bool

  (** [find x u]: the representative of the class of [x], its root; [None]
      if [u] has no [x]. *)
  val find : E.t -> t -> E.t option

  (** [union x y u]: [u], with the classes of [x] and [y] joined. The paths
      from [x] and [y] are compressed, then the root of lower rank is linked
      to the other, and if the ranks are equal, the root of [y] goes under
      that of [x], whose rank goes up. [u] itself if either is missing, or if
      they are in the same class already. *)
  val union : E.t -> E.t -> t -> t

  (** [same x y u]: whether [x] and [y] are both in [u], in the same class. *)
  val same : E.t -> E.t -> t -> bool

  (** [compress x u]: [u], with every element on the way from [x] to its
      root linked to it straight. The classes and representatives stay the
      same. *)
  val compress : E.t -> t -> t

  (** The elements, each once, in the order of the map's bindings. *)
  val elements : t -> E.t list

  (** [count u]: the number of classes, which is the number of roots, in time
      linear in the number of elements. *)
  val count : t -> int

  (** [depth x u]: the number of links from [x] to its root; [0] if [u] has
      no [x]. *)
  val depth : E.t -> t -> int

  (** Whether [u] keeps the invariant: the map and the array of elements are
      inverses, with as many elements as nodes, and every link goes to an
      index, of a higher rank. *)
  val invb : t -> bool
 end
