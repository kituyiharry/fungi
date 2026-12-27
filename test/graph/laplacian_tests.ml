(* Laplacian: the Laplacian of the matrix of a graph. It must be D - A for the
   graph itself, whichever representation the matrix is made from, directed or
   undirected, and each row must sum to zero. The reference below reads the
   graph, not the matrix. *)

open Fungi
open Alcotest

module L  = Laplacian.Make (Int)
module LF = Laplacian.Make (Float)

let rows l = Array.to_list (Array.map Array.to_list l)
let ints = list (list int)

(* ---- small graphs ---- *)

module Net   = Ordgraph.Make_ord (String)
module Conv  = Convert.Make_matrix (Net)
module Roads = Ordgraph.Make_undirected (String)
module Uconv = Convert.Make_matrix_undirected (Roads)

(* a --7--> b, a --> c: the example of laplacian.mli *)
let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
             |> add_weight 7 "a" "b" |> add_edge "a" "c")

let directed () =
    let m = Conv.to_matrix g in
    check (list string) "vertices" [ "a"; "b"; "c" ] (Matrix.vertices_of m);
    check ints "rows" [ [ 8; -7; -1 ]; [ 0; 0; 0 ]; [ 0; 0; 0 ] ] (rows (L.laplacian m))

let undirected () =
    let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                   |> add_weight 3 "a" "b" |> add_edge "b" "c") in
    check ints "rows" [ [ 3; -3; 0 ]; [ -3; 4; -1 ]; [ 0; -1; 1 ] ]
        (rows (L.laplacian (Uconv.to_matrix r)))

let self_loop () =
    let m = Conv.to_matrix g and m' = Conv.to_matrix (Net.add_weight 5 "a" "a" g) in
    check (list string) "same vertices" (Matrix.vertices_of m) (Matrix.vertices_of m');
    check ints "same rows" (rows (L.laplacian m)) (rows (L.laplacian m'));
    check int "but a larger degree" 13 (L.degree m' 0)

let empty () =
    check ints "no rows" [] (rows (L.laplacian (Conv.to_matrix Net.empty)))

let entries () =
    let m = Conv.to_matrix g in
    let l = L.laplacian m in
    Array.iteri (fun i row -> Array.iteri (fun j x ->
        check int (Printf.sprintf "entry %d %d" i j) x (L.entry m i j)) row) l;
    check int "degree of a" 8 (L.degree m 0);
    check int "a cell" 7 (L.value (Matrix.get m 0 1));
    check int "an edge with no weight" 1 (L.value (Matrix.get m 0 2));
    check int "no edge" 0 (L.value (Matrix.get m 1 0))

(* the transposed matrix gives the Laplacian of the in-degrees *)
let in_degrees () =
    let m = Conv.to_matrix g in
    let t = Matrix.mapi (fun i j _ -> Matrix.get m j i) m in
    (* b has 7 coming in, from a, and c has 1 *)
    check ints "rows" [ [ 0; 0; 0 ]; [ -7; 7; 0 ]; [ -1; 0; 1 ] ] (rows (L.laplacian t))

let floats () =
    let module FNet  = Ordgraph.Make_ord (String) in
    let module FConv = Convert.Make_matrix (FNet) in
    let f = FNet.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c" |> add_vertex "d"
                  |> add_weight 0.1 "a" "b" |> add_weight 0.2 "a" "c" |> add_weight 0.3 "a" "d") in
    let l = LF.laplacian (FConv.to_matrix f) in
    check (float 1e-12) "degree" 0.6 l.(0).(0);
    check (float 1e-12) "an edge" (-0.2) l.(0).(2);
    Array.iter (fun row -> check (float 1e-12) "a row" 0. (Array.fold_left ( +. ) 0. row)) l;
    (* no edge is 0., not -0. *)
    check bool "no -0." false (Float.sign_bit l.(1).(0))

(* ---- random graphs ---- *)

type op =
    | Vertex of int
    | Edge of int * int
    | Weight of int * int * int
    | Remove of int

let print_op = function
    | Vertex v         -> Printf.sprintf "vertex %d" v
    | Edge (u, v)      -> Printf.sprintf "edge %d %d" u v
    | Weight (w, u, v) -> Printf.sprintf "weight %d %d %d" w u v
    | Remove v         -> Printf.sprintf "remove %d" v

(* self-loops, edges with no weight, and negative weights included *)
let arb_ops =
    let open QCheck.Gen in
    let v  = int_bound 6 in
    let op = oneof_weighted [
        (5, map (fun v -> Vertex v) v);
        (2, map2 (fun u v -> Edge (u, v)) v v);
        (6, map3 (fun w u v -> Weight (w, u, v)) (int_range (-9) 9) v v);
        (1, map (fun v -> Remove v) v);
    ] in
    QCheck.make ~print:QCheck.Print.(list print_op) ~shrink:QCheck.Shrink.list
        (list_size (int_bound 50) op)

let test name p =
    QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name arb_ops p)

(* The Laplacian at u, v, from the graph: on the diagonal the sum of the edges
   that leave u, less the one to u itself; elsewhere, minus the edge. *)
let reference succs weight u v =
    let value u v =
        if List.mem v (succs u) then Option.value (weight u v) ~default:1 else 0 in
    if u = v then List.fold_left (fun s w -> s + value u w) 0 (succs u) - value u u
    else - (value u v)

(* the Laplacian of m is the reference, at the vertices of each index *)
let agrees succs weight m =
    let l = L.laplacian m in
    let vs = Array.of_list (Matrix.vertices_of m) in
    Array.length l = Array.length vs
    && Array.for_all2 (fun u row ->
        Array.length row = Array.length vs
        && Array.for_all2 (fun v x -> x = reference succs weight u v) vs row) vs l

let rows_sum_to_zero l = Array.for_all (fun row -> Array.fold_left ( + ) 0 row = 0) l

let symmetric l =
    let n = Array.length l in
    List.for_all (fun i -> List.for_all (fun j -> l.(i).(j) = l.(j).(i)) (List.init n Fun.id))
        (List.init n Fun.id)

module Directed (G : Adjarc.DirectedSig with type elt = int) = struct
    module M = Convert.Make_matrix (G)

    let run ops = List.fold_left (fun g -> function
        | Vertex v         -> G.add_vertex v g
        | Edge (u, v)      -> G.add_edge u v g
        | Weight (w, u, v) -> G.add_weight w u v g
        | Remove v         -> G.remove_vertex v g) G.empty ops

    let tests name = [
        test (name ^ ", D - A") (fun ops ->
            let g = run ops in
            agrees (G.succs_of g) (G.weight_of g) (M.to_matrix g));
        test (name ^ ", rows sum to zero") (fun ops ->
            rows_sum_to_zero (L.laplacian (M.to_matrix (run ops))));
    ]
end

module Undirected (G : Adjarc.DirectedSig with type elt = int) = struct
    module U = Ugraph.Make (G)
    module M = Convert.Make_matrix_undirected (U)

    let run ops = List.fold_left (fun g -> function
        | Vertex v         -> U.add_vertex v g
        | Edge (u, v)      -> U.add_edge u v g
        | Weight (w, u, v) -> U.add_weight w u v g
        | Remove v         -> U.remove_vertex v g) U.empty ops

    let tests name = [
        test (name ^ ", D - A") (fun ops ->
            let g = run ops in
            agrees (U.neighbours_of g) (U.weight_of g) (M.to_matrix g));
        test (name ^ ", symmetric, rows and columns sum to zero") (fun ops ->
            let l = L.laplacian (M.to_matrix (run ops)) in
            symmetric l && rows_sum_to_zero l);
    ]
end

module DAdj = Directed (Ordgraph.Make_ord (Int))
module DArc = Directed (Arcgraph.Make (Int))
module UAdj = Undirected (Ordgraph.Make_ord (Int))
module UArc = Undirected (Arcgraph.Make (Int))

(* adjacency sets and arc lists of the same graph: the same Laplacian, once the
   vertices are in the same order *)
module Both = Convert.Make (Ordgraph.Make_ord (Int)) (Arcgraph.Make (Int))

let by_vertex m =
    let l = L.laplacian m and vs = Matrix.vertices_of m in
    List.sort compare (List.concat (List.mapi (fun i u ->
        List.mapi (fun j v -> ((u, v), l.(i).(j))) vs) vs))

let same_graph = test "adjacency sets and arc lists agree" (fun ops ->
    let g = DAdj.run ops in
    by_vertex (DAdj.M.to_matrix g) = by_vertex (DArc.M.to_matrix (Both.adj_to_arc g)))

let () =
    Alcotest.run "Laplacian" [
        ("small graphs", [
            test_case "directed"            `Quick directed;
            test_case "undirected"          `Quick undirected;
            test_case "edge to itself"      `Quick self_loop;
            test_case "empty"               `Quick empty;
            test_case "entries and degrees" `Quick entries;
            test_case "in-degrees"          `Quick in_degrees;
            test_case "floats"              `Quick floats;
        ]);
        ("directed", DAdj.tests "adjacency sets" @ DArc.tests "arc lists" @ [ same_graph ]);
        ("undirected", UAdj.tests "adjacency sets" @ UArc.tests "arc lists");
    ]
