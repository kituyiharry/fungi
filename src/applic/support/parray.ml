(* Persistent arrays, by rerooting (Baker; Conchon and Filliatre, "A
   Persistent Union-Find Data Structure", 2007).

   One version holds a real array; every other one is a difference from
   another version: a value at an index, a value pushed, or one taken off the
   end. Reading or writing a version first makes it the one with the array
   ([reroot]), turning the differences on the way round. On the newest
   version, which is where a program that uses its arrays one after the
   other always is, [get] and [set] take constant time; going back to an
   older one costs the number of changes between them.

   Handwritten, not extracted, and not verified: test/structures/parray_tests.ml
   checks it against lists. *)

type 'a data =
  | Arr of 'a array * int          (* the values, and the length: the slots past it are spare *)
  | Diff of int * 'a * 'a data ref (* that version, with the value at an index replaced *)
  | Push of 'a * 'a data ref       (* that version, with a value added at the end *)
  | Pop of 'a data ref             (* that version, without its last value *)

(* [Empty] is a constant, so that [empty] is polymorphic. *)
type 'a t = Empty | P of 'a data ref

let empty = Empty

(* a larger copy of the first [n] values of [a], the spare slots filled with [v] *)
let grow a n v =
  let b = Array.make (max 8 (2 * n)) v in
  Array.blit a 0 b 0 n;
  b

(* makes [r] the version that holds the array *)
let rec reroot r =
  match !r with
  | Arr _ -> ()
  | Diff (i, v, r') ->
      reroot r';
      (match !r' with
       | Arr (a, n) ->
           let old = a.(i) in
           a.(i) <- v;
           r := Arr (a, n);
           r' := Diff (i, old, r)
       | _ -> assert false)
  | Push (v, r') ->
      reroot r';
      (match !r' with
       | Arr (a, n) ->
           let a = if n < Array.length a then a else grow a n v in
           a.(n) <- v;
           r := Arr (a, n + 1);
           r' := Pop r
       | _ -> assert false)
  | Pop r' ->
      reroot r';
      (match !r' with
       | Arr (a, n) ->
           r := Arr (a, n - 1);
           r' := Push (a.(n - 1), r)
       | _ -> assert false)

let length = function
  | Empty -> 0
  | P r ->
      reroot r;
      (match !r with Arr (_, n) -> n | _ -> assert false)

let get t i d =
  match t with
  | Empty -> d
  | P r ->
      reroot r;
      (match !r with
       | Arr (a, n) -> if 0 <= i && i < n then Array.unsafe_get a i else d
       | _ -> assert false)

let set t i v =
  match t with
  | Empty -> Empty
  | P r ->
      reroot r;
      (match !r with
       | Arr (a, n) ->
           if i < 0 || i >= n then t
           else begin
             let old = Array.unsafe_get a i in
             Array.unsafe_set a i v;
             let r' = ref (Arr (a, n)) in
             r := Diff (i, old, r');
             P r'
           end
       | _ -> assert false)

let push t v =
  match t with
  | Empty -> P (ref (Arr (Array.make 8 v, 1)))
  | P r ->
      reroot r;
      (match !r with
       | Arr (a, n) ->
           let a = if n < Array.length a then a else grow a n v in
           a.(n) <- v;
           let r' = ref (Arr (a, n + 1)) in
           r := Pop r';
           P r'
       | _ -> assert false)

let of_list l = List.fold_left push empty l

let to_list = function
  | Empty -> []
  | P r ->
      reroot r;
      (match !r with Arr (a, n) -> Array.to_list (Array.sub a 0 n) | _ -> assert false)
