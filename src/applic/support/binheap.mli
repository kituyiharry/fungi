(** A binary heap in an array: the usual priority queue.

    Handwritten and not verified, unlike {!Fibheap}: test/structures/binheap_tests.ml
    checks it against a sorted list instead. It is imperative, where Fibheap is
    purely functional: [insert], [delete_min] and [decrease] change the heap.

    It takes the same elements as {!Fibheap.Make}: [leb x y] when [x] may come
    out before [y], and [equal], by which [decrease] finds an element. As for
    Fibheap, a max-heap is a min-heap with [leb] flipped.

    {[
      module Min = Binheap.Make (struct
        type t = int let leb = (<=) let equal = Int.equal end)
      module Max = Binheap.Make (struct
        type t = int let leb x y = y <= x let equal = Int.equal end)

      let h = Min.of_list [3; 1; 4; 1; 5]
      let () = Min.insert 0 h
      let _ = Min.delete_min h              (* Some 0 *)
      let _ = Min.to_sorted h               (* [1; 1; 3; 4; 5], h unchanged *)
      let _ = Max.to_sorted (Max.of_list [3; 1; 4; 1; 5])   (* [5; 4; 3; 1; 1] *)
    ]}

    Costs, for a heap of [n] elements: [insert] and [delete_min] take
    [O(log n)], [find_min], [size] and [is_empty] constant time, [of_list] and
    [merge] linear time, and [decrease] linear time, as it searches for the
    element: there are no handles to the elements. *)

module Make (E : Fibheap.ElemSig) : sig
  (** A heap of elements [E.t]. It is mutable. *)
  type t

  (** A new heap, with no elements. *)
  val create : unit -> t

  (** Whether a heap has no elements. *)
  val is_empty : t -> bool

  (** The number of elements, in constant time. *)
  val size : t -> int

  (** [insert x h] adds [x] to [h]. *)
  val insert : E.t -> t -> unit

  (** A least element, left in the heap; [None] if it is empty. *)
  val find_min : t -> E.t option

  (** Takes a least element out of the heap; [None] if it is empty. *)
  val delete_min : t -> E.t option

  (** [decrease x y h] gives an element equal to [x] the priority of [y]: [y]
      takes its place. False, and [h] unchanged, if [h] has no [x] or if [y]
      does not come before or with [x]. *)
  val decrease : E.t -> E.t -> t -> bool

  (** [merge h1 h2]: a new heap with the elements of both, in linear time.
      [h1] and [h2] are left as they are. *)
  val merge : t -> t -> t

  (** A new heap with the elements of the list, in linear time. *)
  val of_list : E.t list -> t

  (** A new heap with the elements of the array, in linear time. The array is
      copied, not changed. *)
  val of_array : E.t array -> t

  (** A heap with the same elements, which changes independently. *)
  val copy : t -> t

  (** The elements, in no particular order. *)
  val elements : t -> E.t list

  (** The elements, least first. The heap is left as it is. *)
  val to_sorted : t -> E.t list
end
