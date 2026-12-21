(* A binary heap in an array: the usual priority queue. Handwritten and not
   verified, unlike Fibheap; binheap.mli says how to use it, and
   test/structures/binheap_tests.ml checks it against a sorted list.

   The elements are in [data.(0)] to [data.(size - 1)], each before or with its
   children: those of [i] are at [2i + 1] and [2i + 2], so a least element is
   at 0. The slots after [size] hold elements that are still in the heap, or
   nothing: an element taken out is never kept alive by the array.

     module Min = Binheap.Make (struct
       type t = int let leb = (<=) let equal = Int.equal end)
     let h = Min.of_list [3; 1; 4]
     let () = Min.insert 0 h
     let _ = Min.delete_min h      (* Some 0 *)
*)

(** A binary heap of elements [E], mutable. The same element module fits
    {!Fibheap.Make}: [leb] is the order, [equal] finds the element that
    [decrease] changes. A max-heap is a min-heap with [leb] flipped. *)
module Make (E : Fibheap.ElemSig) = struct
  type t = { mutable data : E.t array; mutable size : int }

  let create () = { data = [||]; size = 0 }
  let is_empty h = h.size = 0
  let size h = h.size

  let swap a i j =
    let x = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- x

  let rec sift_up a i =
    if i > 0 then begin
      let p = (i - 1) / 2 in
      if not (E.leb a.(p) a.(i)) then begin
        swap a i p;
        sift_up a p
      end
    end

  let rec sift_down a n i =
    let l = (2 * i) + 1 in
    if l < n then begin
      let r = l + 1 in
      let c = if r < n && not (E.leb a.(l) a.(r)) then r else l in
      if not (E.leb a.(i) a.(c)) then begin
        swap a i c;
        sift_down a n c
      end
    end

  (* the array doubles when it is full; [x] fills the new slots, as there is
     no other element to fill them with before the first *)
  let insert x h =
    if h.size = Array.length h.data then begin
      let d = Array.make (max 16 (2 * h.size)) x in
      Array.blit h.data 0 d 0 h.size;
      h.data <- d
    end;
    h.data.(h.size) <- x;
    h.size <- h.size + 1;
    sift_up h.data (h.size - 1)

  let find_min h = if h.size = 0 then None else Some h.data.(0)

  let delete_min h =
    if h.size = 0 then None
    else begin
      let m = h.data.(0) in
      h.size <- h.size - 1;
      if h.size = 0 then h.data <- [||]
      else begin
        (* the last element moves to the top: its old slot still holds it,
           so the array keeps nothing that has left the heap *)
        h.data.(0) <- h.data.(h.size);
        sift_down h.data h.size 0
      end;
      Some m
    end

  let decrease x y h =
    if not (E.leb y x) then false
    else begin
      let rec find i =
        if i >= h.size then -1 else if E.equal h.data.(i) x then i else find (i + 1)
      in
      let i = find 0 in
      if i < 0 then false
      else begin
        h.data.(i) <- y;
        sift_up h.data i;
        true
      end
    end

  (* Floyd's heapify: linear time *)
  let heapify a n =
    for i = (n / 2) - 1 downto 0 do
      sift_down a n i
    done

  let of_array a =
    let a = Array.copy a in
    heapify a (Array.length a);
    { data = a; size = Array.length a }

  let of_list l = of_array (Array.of_list l)

  let merge h1 h2 =
    let n = h1.size + h2.size in
    if n = 0 then create ()
    else begin
      let a = Array.make n (if h1.size > 0 then h1.data.(0) else h2.data.(0)) in
      Array.blit h1.data 0 a 0 h1.size;
      Array.blit h2.data 0 a h1.size h2.size;
      heapify a n;
      { data = a; size = n }
    end

  let copy h = { data = Array.sub h.data 0 h.size; size = h.size }

  let elements h = Array.to_list (Array.sub h.data 0 h.size)

  let to_sorted h =
    let h = copy h in
    let rec go acc = match delete_min h with None -> List.rev acc | Some x -> go (x :: acc) in
    go []
end
