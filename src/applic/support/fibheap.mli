(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/support/FibHeap.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** A Fibonacci heap.

    A purely functional Fibonacci heap, after the one in
    src/legacy/heap.ml. It is a list of heap-ordered trees, the roots,
    with a pointer to a root with the least element:
    {v
      Heap m [r1; r2]       m       r1     r2
                            |\      |
                            a b     c
    v}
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
    {[
      module Min = Fibheap.Make (struct
        type t = int let leb = (<=) let equal = Int.equal end)
      module Max = Fibheap.Make (struct
        type t = int let leb x y = y <= x let equal = Int.equal end)

      Min.to_sorted (Min.of_list [3; 1; 4; 1; 5])   (* [1; 1; 3; 4; 5] *)
      Max.to_sorted (Max.of_list [3; 1; 4; 1; 5])   (* [5; 4; 3; 1; 1] *)
      Max.decrease 3 9 (Max.of_list [3; 1])         (* Some: 3 becomes 9 *)
    ]} *)

val pred : int -> int



val list_sum : int list -> int

(** The elements of a heap. From OCaml, for integers, least first:
    [struct type t = int let leb = (<=) let equal = Int.equal end]; and
    greatest first, with [leb] flipped:
    [struct type t = int let leb x y = y <= x let equal = Int.equal end]. *)
module type ElemSig =
 sig
  (** The elements. *)
  type t

  (** The priority order: [leb x y] when [x] may come out before [y]. *)
  val leb : t -> t -> bool

  (** The equality of elements, by which [decrease] finds the one to
      change. It need not agree with [leb]: two elements may have the same
      priority. *)
  val equal : t -> t -> bool
 end

(** A Fibonacci heap of elements [E]: [Core], with its type abstract. *)
module Make :
 functor (E:ElemSig) ->
 sig
  (** A heap. *)
  type t

  (** The heap with no elements. *)
  val empty : t

  (** Whether a heap has no elements. *)
  val is_empty : t -> bool

  (** [size h]: the number of elements of [h], in time linear in it. *)
  val size : t -> int

  (** [insert x h]: [h] with [x], as a new root, in constant time. *)
  val insert : E.t -> t -> t

  (** [merge h1 h2]: the roots of both, in time linear in the fewer of
      them. *)
  val merge : t -> t -> t

  (** [find_min h]: a least element of [h], in constant time. *)
  val find_min : t -> E.t option

  (** [delete_min h]: a least element of [h], and [h] without it: its
      children become roots, and the roots are consolidated. *)
  val delete_min : t -> (E.t * t) option

  (** [decrease x y h]: [h] with [y] in place of [x]; [None] if [h] has no [x],
      or if [y] does not come before or with [x]. It searches the least root
      for [x], then the others. The other roots come after or with the least
      one, so the new least root is among the trees that changed and the old
      least root. *)
  val decrease : E.t -> E.t -> t -> t option

  (** [of_list l]: the heap of the elements of [l]. *)
  val of_list : E.t list -> t

  (** [to_sorted h]: the elements of [h], least first. *)
  val to_sorted : t -> E.t list

  (** [elements h]: the elements of [h], in no particular order. *)
  val elements : t -> E.t list

  (** Whether [h] keeps the invariant: its trees are heap-ordered, and the
      root that [Heap] points to comes before or with the others. *)
  val invb : t -> bool
 end
