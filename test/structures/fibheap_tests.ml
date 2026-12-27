(* Fibheap: the Fibonacci heap extracted from
   rocq-fungi/src/theory/support/FibHeap.v. Its laws are proved in Rocq against
   the model of a priority queue, the bag of its elements; what is tested here
   is the extracted code, and the trusted mappings it runs on, against that
   model: a sorted list. *)

open Fungi
open Alcotest

module H = Fibheap.Make (struct
    type t = int
    let leb = ( <= )
    let equal = Int.equal
end)

(* a max-heap: the same functor, with [leb] flipped *)
module Max = Fibheap.Make (struct
    type t = int
    let leb x y = y <= x
    let equal = Int.equal
end)

(* a vertex and its distance, nearest first *)
module D = Fibheap.Make (struct
    type t = string * int
    let leb (_, d) (_, e) = d <= e
    let equal = ( = )
end)

let sorted l = List.sort compare l

let rec remove_one x = function
    | [] -> []
    | y :: l -> if y = x then l else y :: remove_one x l

let sorts _ =
    check (list int) "least first" [1; 2; 3; 5; 7; 8; 9] (H.to_sorted (H.of_list [5; 3; 8; 1; 9; 2; 7]));
    check (list int) "duplicates kept" [1; 1; 2; 2; 3] (H.to_sorted (H.of_list [2; 2; 1; 3; 1]))

let empty _ =
    check bool "empty" true (H.is_empty H.empty);
    check (option int) "no least" None (H.find_min H.empty);
    check bool "nothing to take" true (H.delete_min H.empty = None);
    check int "size" 0 (H.size H.empty)

let delete_min _ =
    match H.delete_min (H.of_list [4; 2; 6]) with
    | None -> fail "empty"
    | Some (m, h) ->
        check int "least" 2 m;
        check (list int) "the rest" [4; 6] (H.to_sorted h)

let decrease _ =
    (* after delete_min, the roots are trees: 9 is under another node *)
    let h = match H.delete_min (H.of_list [1; 2; 3; 4; 5; 6; 7; 8; 9]) with
        | Some (_, h) -> h | None -> fail "empty" in
    (match H.decrease 9 0 h with
     | None -> fail "9 is there"
     | Some h -> check (option int) "now least" (Some 0) (H.find_min h);
                 check (list int) "replaced" [0; 2; 3; 4; 5; 6; 7; 8] (H.to_sorted h));
    check bool "missing" true (H.decrease 1 0 h = None);
    check bool "not lower" true (H.decrease 3 6 h = None);
    check bool "same priority" true (H.decrease 3 3 h <> None)

let distances _ =
    let h = D.of_list [("a", 0); ("b", 9); ("c", 5)] in
    match D.decrease ("b", 9) ("b", 4) h with
    | None -> fail "b is there"
    | Some h -> check (list (pair string int)) "nearest first"
                    [("a", 0); ("b", 4); ("c", 5)] (D.to_sorted h)

let merge _ =
    let h = H.merge (H.of_list [5; 1]) (H.of_list [4; 0; 9]) in
    check (list int) "both" [0; 1; 4; 5; 9] (H.to_sorted h);
    check int "size" 5 (H.size h)

(* the example of the Fibheap docs *)
let max_heap _ =
    let h = Max.of_list [3; 1; 4; 1; 5] in
    check (list int) "greatest first" [5; 4; 3; 1; 1] (Max.to_sorted h);
    check (option int) "find_min is the greatest" (Some 5) (Max.find_min h);
    (match Max.delete_min h with
     | None -> fail "not empty"
     | Some (x, h') ->
         check int "takes out the greatest" 5 x;
         check (list int) "the rest" [4; 3; 1; 1] (Max.to_sorted h'));
    (match Max.decrease 3 9 (Max.of_list [3; 1]) with
     | None -> fail "3 is there, and 9 comes before it"
     | Some h -> check (list int) "decrease raises" [9; 1] (Max.to_sorted h));
    check bool "decrease refuses to lower" true (Max.decrease 3 0 (Max.of_list [3; 1]) = None)

(* ---- against the model ---- *)

type op =
    | Insert of int
    | Delete_min
    | Decrease of int * int   (* the nth element, lowered by this much *)
    | Merge of int list

let show_op = function
    | Insert x -> Printf.sprintf "Insert %d" x
    | Delete_min -> "Delete_min"
    | Decrease (i, d) -> Printf.sprintf "Decrease (%d, %d)" i d
    | Merge l -> Printf.sprintf "Merge [%s]" (String.concat "; " (List.map string_of_int l))

(* small values, so that there are duplicates *)
let gen_op =
    QCheck.Gen.(oneof_weighted [
        4, map (fun x -> Insert x) (int_range 0 20);
        3, return Delete_min;
        3, map2 (fun i d -> Decrease (i, d)) (int_range 0 30) (int_range 0 10);
        1, map (fun l -> Merge l) (list_size (int_range 0 5) (int_range 0 20)) ])

let arb_ops = QCheck.make ~print:(QCheck.Print.list show_op) QCheck.Gen.(list_size (int_range 0 60) gen_op)

(* one step on the heap and on the model, a list of the same elements; false if
   they disagree *)
let step (h, m) op =
    match op with
    | Insert x -> Some (H.insert x h, x :: m)
    | Delete_min ->
        (match H.delete_min h, sorted m with
         | None, [] -> Some (h, m)
         | Some (x, h'), y :: _ when x = y -> Some (h', remove_one x m)
         | _ -> None)
    | Decrease (i, d) ->
        if m = [] then (if H.decrease 0 0 h = None then Some (h, m) else None)
        else
            let x = List.nth m (i mod List.length m) in
            (match H.decrease x (x - d) h with
             | Some h' -> Some (h', (x - d) :: remove_one x m)
             | None -> None)
    | Merge l -> Some (H.merge h (H.of_list l), m @ l)

let agrees (h, m) =
    H.invb h
    && sorted (H.elements h) = sorted m
    && H.to_sorted h = sorted m
    && H.size h = List.length m
    && H.is_empty h = (m = [])
    && H.find_min h = (match sorted m with [] -> None | x :: _ -> Some x)

let model =
    QCheck.Test.make ~count:2000 ~name:"agrees with a sorted list" arb_ops (fun ops ->
        let rec go s = function
            | [] -> agrees s
            | op :: ops -> agrees s && (match step s op with Some s -> go s ops | None -> false)
        in
        go (H.empty, []) ops)

(* a priority that is not raised, or an element that is not there: refused *)
let refusals =
    QCheck.Test.make ~count:500 ~name:"decrease refuses"
        QCheck.(pair (list nat_small) nat_small) (fun (l, x) ->
        let h = H.of_list l in
        H.decrease x (x + 1) h = None
        && (List.mem x l || H.decrease x x h = None))

(* with [leb] flipped, everything comes out greatest first *)
let max_sorts =
    QCheck.Test.make ~count:500 ~name:"a max-heap sorts greatest first"
        QCheck.(list nat_small) (fun l ->
        let desc = List.sort (fun a b -> compare b a) l in
        let h = Max.of_list l in
        Max.invb h
        && Max.to_sorted h = desc
        && Max.find_min h = (match desc with [] -> None | x :: _ -> Some x))

let () =
    run "Fibheap" [
        ("operations", [
            test_case "sorts" `Quick sorts;
            test_case "empty" `Quick empty;
            test_case "delete_min" `Quick delete_min;
            test_case "decrease" `Quick decrease;
            test_case "distances" `Quick distances;
            test_case "merge" `Quick merge;
            test_case "max-heap" `Quick max_heap;
        ]);
        ("model", List.map QCheck_alcotest.to_alcotest [ model; refusals; max_sorts ]);
    ]
