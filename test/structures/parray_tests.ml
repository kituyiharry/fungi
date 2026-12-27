(* Parray: the persistent arrays that Disjoint keeps its nodes in. It is
   handwritten and not verified, so it is tested here against lists, on
   random operations applied to random older versions, which moves the one
   real array from version to version. *)

open Fungi
open Alcotest

let example _ =
    let a = Parray.of_list [ 1; 2; 3 ] in
    let b = Parray.set a 0 10 in
    check (list int) "a" [ 1; 2; 3 ] (Parray.to_list a);
    check (list int) "b" [ 10; 2; 3 ] (Parray.to_list b);
    check int "outside" 0 (Parray.get b 5 0)

let empty _ =
    check int "length" 0 (Parray.length Parray.empty);
    check int "get" 7 (Parray.get Parray.empty 0 7);
    check (list int) "to_list" [] (Parray.to_list (Parray.set Parray.empty 0 1))

let outside _ =
    let a = Parray.of_list [ 1; 2 ] in
    check bool "set outside: the same array" true (Parray.set a 2 9 == a);
    check bool "set below 0: the same array" true (Parray.set a (-1) 9 == a);
    check int "get below 0" 0 (Parray.get a (-1) 0)

(* a long run of pushes, then each version read back from the oldest *)
let large _ =
    let n = 100_000 in
    let vs = Array.make (n + 1) Parray.empty in
    for i = 1 to n do vs.(i) <- Parray.push vs.(i - 1) i done;
    check int "length" n (Parray.length vs.(n));
    check int "the last" n (Parray.get vs.(n) (n - 1) 0);
    check int "an old one" 10 (Parray.length vs.(10));
    check int "the newest again" n (Parray.length vs.(n))

(* ---- against lists ---- *)

type op = Set of int * int * int | Push of int * int  (* the version to start from, ... *)

let show = function
    | Set (v, i, x) -> Printf.sprintf "Set (%d, %d, %d)" v i x
    | Push (v, x) -> Printf.sprintf "Push (%d, %d)" v x

let arb_ops =
    let open QCheck.Gen in
    let op = oneof_weighted [
        3, map3 (fun v i x -> Set (v, i, x)) nat_small (int_range (-1) 12) nat_small;
        2, map2 (fun v x -> Push (v, x)) nat_small nat_small ] in
    QCheck.make ~print:(fun ops -> String.concat "; " (List.map show ops)) (list_size (int_range 0 80) op)

let list_set l i x = List.mapi (fun j y -> if j = i then x else y) l

let agrees (a, l) =
    Parray.to_list a = l
    && Parray.length a = List.length l
    && List.for_all (fun i -> Parray.get a i (-1) = (if i < 0 then -1 else Option.value (List.nth_opt l i) ~default:(-1)))
         (List.init 14 (fun i -> i - 1))

let model =
    QCheck.Test.make ~count:1000 ~name:"agrees with lists, every version" arb_ops (fun ops ->
        (* the versions so far, newest first; each op starts from one of them *)
        let vs = List.fold_left (fun vs op ->
            let n = List.length vs in
            match op with
            | Set (v, i, x) ->
                let a, l = List.nth vs (v mod n) in
                (Parray.set a i x, if i >= 0 && i < List.length l then list_set l i x else l) :: vs
            | Push (v, x) ->
                let a, l = List.nth vs (v mod n) in
                (Parray.push a x, l @ [ x ]) :: vs)
            [ (Parray.empty, []) ] ops in
        List.for_all agrees vs && List.for_all agrees (List.rev vs))

let () =
    run "Parray" [
        ("operations", [
            test_case "example" `Quick example;
            test_case "empty" `Quick empty;
            test_case "outside" `Quick outside;
            test_case "large" `Quick large;
        ]);
        ("model", List.map QCheck_alcotest.to_alcotest [ model ]);
    ]
