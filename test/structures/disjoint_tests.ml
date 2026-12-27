(* Disjoint: the union-find extracted from
   rocq-fungi/src/theory/support/UnionFind.v. Its laws are proved in Rocq
   against the model of a partition; what is tested here is the extracted code,
   over OCaml's Map and the library's Parray, against that model: a list of
   classes. *)

open Fungi
open Alcotest

module IM = Map.Make (Int)
module U = Disjoint.Make (Int) (IM) (Parray)
module S = Disjoint.Make (String) (Map.Make (String)) (Parray)

let of_list xs = List.fold_left (fun u x -> U.add x u) U.empty xs

(* the example of the Disjoint docs *)
let example _ =
    let u = List.fold_left (fun u x -> S.add x u) S.empty ["a"; "b"; "c"; "d"] in
    let u = S.union "a" "b" (S.union "c" "d" u) in
    check bool "a with b" true (S.same "a" "b" u);
    check bool "a apart from c" false (S.same "a" "c" u);
    check int "two classes" 2 (S.count u);
    check bool "already together" true (S.union "a" "b" u == u)

let empty _ =
    check bool "mem" false (U.mem 0 U.empty);
    check (option int) "find" None (U.find 0 U.empty);
    check bool "same" false (U.same 0 0 U.empty);
    check int "count" 0 (U.count U.empty);
    check (list int) "elements" [] (U.elements U.empty)

let singletons _ =
    let u = of_list [1; 2; 3] in
    check int "a class each" 3 (U.count u);
    check (option int) "its own representative" (Some 2) (U.find 2 u);
    check bool "itself" true (U.same 2 2 u);
    check bool "apart" false (U.same 1 2 u);
    check bool "adding again changes nothing" true (U.add 2 u == u)

let unions _ =
    let u = of_list [0; 1; 2; 3; 4; 5] in
    let u = U.union 0 1 (U.union 2 3 (U.union 1 2 u)) in
    check bool "0 with 3" true (U.same 0 3 u);
    check bool "0 apart from 4" false (U.same 0 4 u);
    check int "three classes" 3 (U.count u);
    check bool "one representative" true (U.find 0 u = U.find 3 u);
    check bool "joined again: nothing changes" true (U.union 3 0 u == u);
    check bool "with a missing one: nothing changes" true (U.union 0 9 u == u);
    check bool "missing is with nothing" false (U.same 9 9 u)

(* the number of links from [x] to its root *)
let depth u x = U.depth x u

let deepest u n = List.fold_left (fun d x -> max d (depth u x)) 0 (List.init n Fun.id)

(* many unions: the trees stay shallow, and nothing overflows *)
let large _ =
    let n = 100_000 in
    let u0 = of_list (List.init n Fun.id) in
    (* a chain *)
    let u = List.fold_left (fun u i -> U.union i (i + 1) u) u0 (List.init (n - 1) Fun.id) in
    check int "one class" 1 (U.count u);
    check bool "the invariant" true (U.invb u);
    check bool "the ends" true (U.same 0 (n - 1) u);
    check bool "chain: logarithmic depth" true (deepest u n <= 17);
    (* in rounds, pairs of classes of the same size: the worst case for rank *)
    let rec rounds u step = if step >= n then u else
        rounds (List.fold_left (fun u i -> if i + step < n then U.union (i + step) i u else u) u
                  (List.filter (fun i -> i mod (2 * step) = 0) (List.init n Fun.id))) (2 * step) in
    let u = rounds u0 1 in
    check int "rounds: one class" 1 (U.count u);
    check bool "rounds: logarithmic depth" true (deepest u n <= 17)

(* [compress x] links every element on the way from [x] straight to its root,
   and changes no representative; [union] does the same to both paths *)
let compression _ =
    let n = 64 in
    let u0 = of_list (List.init n Fun.id) in
    (* pairs, then pairs of pairs, ...: always joining two roots, the tree
       of 0 grows a level each round *)
    let rec rounds u step = if step >= n then u else
        rounds (List.fold_left (fun u i -> U.union (i + step) i u) u
                  (List.filter (fun i -> i mod (2 * step) = 0) (List.init n Fun.id))) (2 * step) in
    let u = rounds u0 1 in
    let x = List.fold_left (fun x y -> if depth u y > depth u x then y else x) 0 (List.init n Fun.id) in
    let d = depth u x in
    check bool "a deep element" true (d >= 3);
    let c = U.compress x u in
    check int "compressed: straight to the root" 1 (depth c x);
    check bool "compressed: the invariant" true (U.invb c);
    check bool "same representatives" true (List.for_all (fun y -> U.find y c = U.find y u) (List.init n Fun.id));
    check int "the old one is as it was" d (depth u x);
    check bool "compressing a missing element changes nothing" true (U.compress 999 u == u);
    check bool "a representative is no steps away" true
        (List.for_all (fun y -> U.find y u <> Some y || depth u y = 0) (List.init n Fun.id));
    check int "a missing element is no steps away" 0 (depth u 999);
    let v = U.union x n (U.add n u) in
    check bool "union compresses: x straight to its root, or one below" true (depth v x <= 2)

(* ---- against the model ---- *)

type op = Add of int | Union of int * int | Compress of int

let show = function
    | Add x -> Printf.sprintf "Add %d" x
    | Union (x, y) -> Printf.sprintf "Union (%d, %d)" x y
    | Compress x -> Printf.sprintf "Compress %d" x

let arb_ops =
    let open QCheck.Gen in
    let elt = int_range 0 15 in
    let op = oneof_weighted [ 2, map (fun x -> Add x) elt; 3, map2 (fun x y -> Union (x, y)) elt elt;
                              1, map (fun x -> Compress x) elt ] in
    QCheck.make ~print:(fun ops -> String.concat "; " (List.map show ops)) (list_size (int_range 0 60) op)

(* the model: the classes *)
let class_of x cs = List.find_opt (List.mem x) cs

let model_step cs = function
    | Add x -> if class_of x cs = None then [x] :: cs else cs
    | Union (x, y) ->
        (match class_of x cs, class_of y cs with
         | Some a, Some b when a != b -> (a @ b) :: List.filter (fun c -> c != a && c != b) cs
         | _ -> cs)
    | Compress _ -> cs

let model_same a b cs = match class_of a cs with Some c -> List.mem b c | None -> false

let elts = List.init 18 Fun.id   (* 16 and 17 are never added *)

let agrees u cs =
    U.invb u
    && List.for_all (fun a ->
        U.mem a u = (class_of a cs <> None)
        && (match U.find a u, class_of a cs with
            | None, None -> true
            | Some r, Some c -> List.mem r c
            | _ -> false)
        && List.for_all (fun b -> U.same a b u = model_same a b cs) elts) elts
    && U.count u = List.length cs
    && List.sort compare (U.elements u) = List.sort compare (List.concat cs)

let step u = function
    | Add x -> U.add x u
    | Union (x, y) -> U.union x y u
    | Compress x -> U.compress x u

(* [union] of two elements in the same class gives back the same union-find *)
let stops_early u = function
    | Union (x, y) when U.same x y u -> U.union x y u == u
    | _ -> true

let model =
    QCheck.Test.make ~count:1000 ~name:"agrees with a list of classes" arb_ops (fun ops ->
        let rec go u cs = function
            | [] -> agrees u cs
            | op :: ops -> agrees u cs && stops_early u op && go (step u op) (model_step cs op) ops
        in
        go U.empty [] ops)

(* persistent: every version agrees with its model, read in any order after
   all of them are built, which sends the arrays back and forth *)
let persistent =
    QCheck.Test.make ~count:300 ~name:"is persistent" arb_ops (fun ops ->
        let u = of_list (List.init 16 Fun.id) in
        let cs = List.init 16 (fun x -> [x]) in
        let _, _, versions = List.fold_left (fun (u, cs, vs) op ->
            let u = step u op and cs = model_step cs op in (u, cs, (u, cs) :: vs))
            (u, cs, [ (u, cs) ]) ops in
        List.for_all (fun (u, cs) -> agrees u cs) versions
        && List.for_all (fun (u, cs) -> agrees u cs) (List.rev versions)
        && List.for_all (fun (u, cs) -> agrees u cs) versions)

let () =
    run "Disjoint" [
        ("operations", [
            test_case "example" `Quick example;
            test_case "empty" `Quick empty;
            test_case "singletons" `Quick singletons;
            test_case "unions" `Quick unions;
            test_case "large" `Quick large;
            test_case "compression" `Quick compression;
        ]);
        ("model", List.map QCheck_alcotest.to_alcotest [ model; persistent ]);
    ]
