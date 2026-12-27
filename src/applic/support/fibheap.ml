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

(** val pred : int -> int **)

let pred = fun n -> Stdlib.max 0 (n-1)



(** val list_sum : int list -> int **)

let list_sum l =
  (fun f a l -> List.fold_right f l a) (+) 0 l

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
module Make =
 functor (E:ElemSig) ->
 struct
  type tree =
  | Node of E.t * int * bool * tree list

  (** A heap: empty, or a least root and the other roots. *)
  type heap =
  | Empty
  | Heap of tree * tree list

  (** A heap. *)
  type t = heap

  (** val root : tree -> E.t **)

  (** The element at the root of a tree. *)
  let root = function
  | Node (x, _, _, _) -> x

  (** val rank : tree -> int **)

  (** The rank of a tree. *)
  let rank = function
  | Node (_, r, _, _) -> r

  (** val single : E.t -> tree **)

  (** The tree of one node. *)
  let single x =
    Node (x, 0, false, [])

  (** val unmark : tree -> tree **)

  (** [u], unmarked: what a child becomes when it is made a root. *)
  let unmark = function
  | Node (x, r, _, ks) -> Node (x, r, false, ks)

  (** val link : tree -> tree -> tree **)

  (** [link u v]: the larger root of the two, made the first child of the
      smaller. *)
  let link u v =
    let Node (x, r, _, ks) = u in
    let Node (y, s, _, ls) = v in
    if E.leb x y
    then Node (x, (Stdlib.Int.succ r), false, ((Node (y, s, false,
           ls)) :: ks))
    else Node (y, (Stdlib.Int.succ s), false, ((Node (x, r, false,
           ks)) :: ls))

  (** val meld : tree -> tree list -> tree list **)

  (** [meld u ts]: [u] added to [ts], a list of trees by increasing rank,
      linking it with any tree of the same rank, and the result with the next,
      and so on. *)
  let rec meld u ts = match ts with
  | [] -> u :: []
  | v :: vs ->
    if (=) (rank u) (rank v)
    then meld (link u v) vs
    else if (<=) (rank u) (rank v) then u :: ts else v :: (meld u vs)

  (** val consolidate : tree list -> tree list **)

  (** [consolidate ts]: the trees of [ts], linked until no two have the same
      rank. *)
  let consolidate ts =
    (fun f l a -> List.fold_left  f a l) (fun acc u -> meld u acc) ts []

  (** val pick : tree -> tree list -> tree * tree list **)

  (** [pick m ts]: a tree with the least root of [m :: ts], and the others. *)
  let rec pick m = function
  | [] -> (m, [])
  | u :: us ->
    if E.leb (root m) (root u)
    then let (b, r) = pick m us in (b, (u :: r))
    else let (b, r) = pick u us in (b, (m :: r))

  (** val of_roots : tree list -> heap **)

  (** The heap with the roots [ts]. *)
  let of_roots = function
  | [] -> Empty
  | u :: us -> let (m, rs) = pick u us in Heap (m, rs)

  (** val empty : t **)

  (** The heap with no elements. *)
  let empty =
    Empty

  (** val is_empty : t -> bool **)

  (** Whether a heap has no elements. *)
  let is_empty = function
  | Empty -> true
  | Heap (_, _) -> false

  (** val tsize : tree -> int **)

  (** The number of nodes of a tree. *)
  let rec tsize = function
  | Node (_, _, _, ks) -> Stdlib.Int.succ (list_sum (List.map tsize ks))

  (** val size : t -> int **)

  (** [size h]: the number of elements of [h], in time linear in it. *)
  let size = function
  | Empty -> 0
  | Heap (m, rs) -> list_sum (List.map tsize (m :: rs))

  (** val insert : E.t -> t -> t **)

  (** [insert x h]: [h] with [x], as a new root, in constant time. *)
  let insert x = function
  | Empty -> Heap ((single x), [])
  | Heap (m, rs) ->
    if E.leb (root m) x
    then Heap (m, ((single x) :: rs))
    else Heap ((single x), (m :: rs))

  (** val shorter : tree list -> tree list -> bool **)

  (** [shorter l1 l2]: whether [l1] has no more trees than [l2], in time
      linear in the shorter. *)
  let rec shorter l1 l2 =
    match l1 with
    | [] -> true
    | _ :: l3 -> (match l2 with
                  | [] -> false
                  | _ :: l4 -> shorter l3 l4)

  (** val join : tree list -> tree list -> tree list **)

  (** [join r1 r2]: the trees of both, in any order: the shorter list is
      added onto the longer, which is shared, not copied. *)
  let join r1 r2 =
    if shorter r1 r2 then List.rev_append r1 r2 else List.rev_append r2 r1

  (** val merge : t -> t -> t **)

  (** [merge h1 h2]: the roots of both, in time linear in the fewer of
      them. *)
  let merge h1 h2 =
    match h1 with
    | Empty -> h2
    | Heap (m1, r1) ->
      (match h2 with
       | Empty -> h1
       | Heap (m2, r2) ->
         if E.leb (root m1) (root m2)
         then Heap (m1, (m2 :: (join r1 r2)))
         else Heap (m2, (m1 :: (join r1 r2))))

  (** val find_min : t -> E.t option **)

  (** [find_min h]: a least element of [h], in constant time. *)
  let find_min = function
  | Empty -> None
  | Heap (m, _) -> Some (root m)

  (** val delete_min : t -> (E.t * t) option **)

  (** [delete_min h]: a least element of [h], and [h] without it: its
      children become roots, and the roots are consolidated. *)
  let delete_min = function
  | Empty -> None
  | Heap (m, rs) ->
    let Node (x, _, _, ks) = m in
    Some (x, (of_roots (consolidate (List.append (List.map unmark ks) rs))))

  (** val dec_list :
      (tree -> ((tree list * tree list) * bool) option) -> tree list ->
      ((tree list * tree list) * bool) option **)

  (** [dec_list f ts]: [f] on the first of the trees [ts] for which it gives
      something; [None] if it gives nothing for any. What [f] gives for a tree
      replaces it in [ts]. *)
  let rec dec_list f = function
  | [] -> None
  | u :: us ->
    (match f u with
     | Some p ->
       let (p0, lost) = p in
       let (u', cuts) = p0 in Some (((List.append u' us), cuts), lost)
     | None ->
       (match dec_list f us with
        | Some p ->
          let (p0, lost) = p in
          let (us', cuts) = p0 in Some (((u :: us'), cuts), lost)
        | None -> None))

  (** val dec_tree :
      E.t -> E.t -> E.t -> tree -> ((tree list * tree list) * bool) option **)

  (** [dec_tree x y p u]: [y] in place of the first [x] in [u], a child of a
      node [p]; [None] if [u] has no [x]. It gives what replaces [u] among the
      children of [p], none or one tree, the trees cut off, to be made roots,
      and whether [p] lost a child. The node of [x] is cut if [y] does not come
      after [p]. A node that loses a child is cut if it is marked, and marked
      if not. *)
  let rec dec_tree x y p = function
  | Node (z, r, mk, ks) ->
    if E.equal z x
    then if E.leb p y
         then Some ((((Node (y, r, mk, ks)) :: []), []), false)
         else Some (([], ((Node (y, r, false, ks)) :: [])), true)
    else (match dec_list (dec_tree x y z) ks with
          | Some p0 ->
            let (p1, lost) = p0 in
            let (ks', cuts) = p1 in
            let r' = if lost then pred r else r in
            if (&&) lost mk
            then Some (([], ((Node (z, r', false, ks')) :: cuts)), true)
            else Some ((((Node (z, r', ((||) mk lost), ks')) :: []), cuts),
                   false)
          | None -> None)

  (** val dec_root : E.t -> E.t -> tree -> (tree * tree list) option **)

  (** [dec_root x y u]: [y] in place of the first [x] in a root [u]: what
      replaces [u], and the trees cut off, to be made roots; [None] if [u] has
      no [x]. *)
  let dec_root x y = function
  | Node (z, r, mk, ks) ->
    if E.equal z x
    then Some ((Node (y, r, mk, ks)), [])
    else (match dec_list (dec_tree x y z) ks with
          | Some p ->
            let (p0, lost) = p in
            let (ks', cuts) = p0 in
            Some ((Node (z, (if lost then pred r else r), mk, ks')), cuts)
          | None -> None)

  (** val dec_roots :
      E.t -> E.t -> tree list -> tree list -> ((tree * tree list) * tree
      list) option **)

  (** [dec_roots x y seen ts]: [dec_root x y] on the first of the roots [ts]
      with an [x], and the other roots, with those of [seen]; [None] if none
      has an [x]. The roots before it are kept in [seen], so that the search
      takes no stack, and the roots after it are shared. *)
  let rec dec_roots x y seen = function
  | [] -> None
  | u :: us ->
    (match dec_root x y u with
     | Some p -> Some (p, (List.rev_append seen us))
     | None -> dec_roots x y (u :: seen) us)

  (** val decrease : E.t -> E.t -> t -> t option **)

  (** [decrease x y h]: [h] with [y] in place of [x]; [None] if [h] has no [x],
      or if [y] does not come before or with [x]. It searches the least root
      for [x], then the others. The other roots come after or with the least
      one, so the new least root is among the trees that changed and the old
      least root. *)
  let decrease x y h =
    if E.leb y x
    then (match h with
          | Empty -> None
          | Heap (m, rs) ->
            (match dec_root x y m with
             | Some p ->
               let (m', cuts) = p in
               let (b, o) = pick m' cuts in
               Some (Heap (b, (List.append o rs)))
             | None ->
               (match dec_roots x y [] rs with
                | Some p ->
                  let (p0, rest) = p in
                  let (u', cuts) = p0 in
                  let (b, o) = pick m (u' :: cuts) in
                  Some (Heap (b, (List.append o rest)))
                | None -> None)))
    else None

  (** val of_list : E.t list -> t **)

  (** [of_list l]: the heap of the elements of [l]. *)
  let of_list l =
    (fun f a l -> List.fold_right f l a) insert empty l

  (** val elems : tree -> E.t list **)

  (** The elements of a tree, root first. *)
  let rec elems = function
  | Node (x, _, _, ks) -> x :: (List.concat_map elems ks)

  (** val elements : t -> E.t list **)

  (** [elements h]: the elements of [h], in no particular order. *)
  let elements = function
  | Empty -> []
  | Heap (m, rs) -> List.concat_map elems (m :: rs)

  (** val drain : int -> t -> E.t list **)

  (** [drain n h]: the first [n] elements to come out of [h]. *)
  let rec drain n h =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> [])
      (fun n0 ->
      match delete_min h with
      | Some p -> let (x, h') = p in x :: (drain n0 h')
      | None -> [])
      n

  (** val to_sorted : t -> E.t list **)

  (** [to_sorted h]: the elements of [h], least first. *)
  let to_sorted h =
    drain (size h) h

  (** val orderedb : tree -> bool **)

  (** Whether each child of each node of [u] comes after or with it. *)
  let rec orderedb = function
  | Node (x, _, _, ks) ->
    List.for_all (fun k -> (&&) (E.leb x (root k)) (orderedb k)) ks

  (** val invb : t -> bool **)

  (** Whether [h] keeps the invariant: its trees are heap-ordered, and the
      root that [Heap] points to comes before or with the others. *)
  let invb = function
  | Empty -> true
  | Heap (m, rs) ->
    (&&) (List.for_all orderedb (m :: rs))
      (List.for_all (fun u -> E.leb (root m) (root u)) rs)
 end
