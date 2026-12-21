(* Binheap: the binary heap of src/applic/support/binheap.ml. It is not
   verified, so what Fibheap has proved is tested here instead: every
   operation agrees with the model of a priority queue, a sorted list. *)

open Fungi
open Alcotest

module H = Binheap.Make (struct
    type t = int
    let leb = ( <= )
    let equal = Int.equal
end)

(* a max-heap: [leb] flipped *)
module Max = Binheap.Make (struct
    type t = int
    let leb x y = y <= x
    let equal = Int.equal
end)

let sorts _ =
    let h = H.of_list [5; 3; 8; 1; 9; 1; 0] in
    check (list int) "least first" [0; 1; 1; 3; 5; 8; 9] (H.to_sorted h);
    check int "to_sorted leaves the heap" 7 (H.size h)

let empty _ =
    let h = H.create () in
    check bool "is_empty" true (H.is_empty h);
    check (option int) "find_min" None (H.find_min h);
    check (option int) "delete_min" None (H.delete_min h);
    check (list int) "to_sorted" [] (H.to_sorted h)

let insert_delete _ =
    let h = H.create () in
    List.iter (fun x -> H.insert x h) [4; 2; 7];
    check (option int) "find_min" (Some 2) (H.find_min h);
    check (option int) "delete_min" (Some 2) (H.delete_min h);
    check (option int) "then" (Some 4) (H.delete_min h);
    check int "size" 1 (H.size h);
    check (option int) "last" (Some 7) (H.delete_min h);
    check bool "empty again" true (H.is_empty h);
    H.insert 1 h;
    check (option int) "usable again" (Some 1) (H.find_min h)

let decrease _ =
    let h = H.of_list [5; 3; 9] in
    check bool "9 to 0" true (H.decrease 9 0 h);
    check (list int) "after" [0; 3; 5] (H.to_sorted h);
    check bool "missing" false (H.decrease 1 0 h);
    check bool "not lower" false (H.decrease 3 6 h);
    check bool "same priority" true (H.decrease 3 3 h);
    check (list int) "unchanged by refusals" [0; 3; 5] (H.to_sorted h)

let merge _ =
    let a = H.of_list [5; 1] and b = H.of_list [4; 0; 9] in
    let h = H.merge a b in
    check (list int) "both" [0; 1; 4; 5; 9] (H.to_sorted h);
    check (list int) "first left as it is" [1; 5] (H.to_sorted a);
    check (list int) "second left as it is" [0; 4; 9] (H.to_sorted b);
    check (list int) "with an empty one" [1; 5] (H.to_sorted (H.merge (H.create ()) a))

let copy _ =
    let h = H.of_list [2; 1] in
    let c = H.copy h in
    H.insert 0 c;
    check (list int) "the copy changes" [0; 1; 2] (H.to_sorted c);
    check (list int) "the original does not" [1; 2] (H.to_sorted h)

let max_heap _ =
    let h = Max.of_list [3; 1; 4; 1; 5] in
    check (list int) "greatest first" [5; 4; 3; 1; 1] (Max.to_sorted h);
    check (option int) "find_min is the greatest" (Some 5) (Max.find_min h);
    check bool "decrease raises" true (Max.decrease 3 9 h);
    check (option int) "now first" (Some 9) (Max.find_min h);
    check bool "decrease refuses to lower" false (Max.decrease 4 0 h)

(* ---- against the model ---- *)

type op =
    | Insert of int
    | Delete_min
    | Decrease of int * int   (* the nth element, lowered by this much *)
    | Merge of int list

let show = function
    | Insert x -> Printf.sprintf "Insert %d" x
    | Delete_min -> "Delete_min"
    | Decrease (i, d) -> Printf.sprintf "Decrease (%d, %d)" i d
    | Merge l -> Printf.sprintf "Merge [%s]" (String.concat "; " (List.map string_of_int l))

let arb_ops =
    let open QCheck.Gen in
    let op = oneof_weighted [
        5, map (fun x -> Insert x) (int_range 0 20);
        3, return Delete_min;
        3, map2 (fun i d -> Decrease (i, d)) (int_range 0 30) (int_range 0 10);
        1, map (fun l -> Merge l) (list_size (int_range 0 5) (int_range 0 20)) ]
    in
    QCheck.make ~print:(fun ops -> String.concat "; " (List.map show ops)) (list_size (int_range 0 60) op)

let sorted = List.sort compare

let rec remove_one x = function
    | [] -> []
    | y :: ys -> if y = x then ys else y :: remove_one x ys

(* the heap changes in place; [merge] gives a new one *)
let step (h, m) = function
    | Insert x -> H.insert x h; Some (h, x :: m)
    | Delete_min ->
        (match H.delete_min h, sorted m with
         | None, [] -> Some (h, m)
         | Some x, y :: _ when x = y -> Some (h, remove_one x m)
         | _ -> None)
    | Decrease (i, d) ->
        if m = [] then (if H.decrease 0 0 h then None else Some (h, m))
        else
            let x = List.nth m (i mod List.length m) in
            if H.decrease x (x - d) h then Some (h, (x - d) :: remove_one x m) else None
    | Merge l -> Some (H.merge h (H.of_list l), m @ l)

let agrees (h, m) =
    sorted (H.elements h) = sorted m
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
        go (H.create (), []) ops)

(* a priority that is not raised, or an element that is not there: refused *)
let refusals =
    QCheck.Test.make ~count:500 ~name:"decrease refuses"
        QCheck.(pair (list nat_small) nat_small) (fun (l, x) ->
        let h = H.of_list l in
        not (H.decrease x (x + 1) h)
        && (List.mem x l || not (H.decrease x x h))
        && H.to_sorted h = sorted l)

(* the same order as Fibheap, on the same elements *)
module F = Fibheap.Make (struct
    type t = int
    let leb = ( <= )
    let equal = Int.equal
end)

let same_as_fibheap =
    QCheck.Test.make ~count:500 ~name:"sorts as Fibheap does"
        QCheck.(list nat_small) (fun l ->
        H.to_sorted (H.of_list l) = F.to_sorted (F.of_list l)
        && Max.to_sorted (Max.of_list l) = List.rev (sorted l))

let () =
    run "Binheap" [
        ("operations", [
            test_case "sorts" `Quick sorts;
            test_case "empty" `Quick empty;
            test_case "insert and delete_min" `Quick insert_delete;
            test_case "decrease" `Quick decrease;
            test_case "merge" `Quick merge;
            test_case "copy" `Quick copy;
            test_case "max-heap" `Quick max_heap;
        ]);
        ("model", List.map QCheck_alcotest.to_alcotest [ model; refusals; same_as_fibheap ]);
    ]
