(* Matrix, and Convert.Make_matrix: a graph as a matrix. The matrix must hold the
   same graph, whichever representation it is made from, and an algorithm that
   works by index must give the right answer on it. *)

open Fungi
open Alcotest

module Adj = Ordgraph.Make_ord (String)
module Arc = Arcgraph.Make (String)
module Adj_matrix = Convert.Make_matrix (Adj)
module Arc_matrix = Convert.Make_matrix (Arc)

let pp_cell fmt = function
    | Matrix.NoEdge        -> Format.fprintf fmt "-"
    | Matrix.Edge None     -> Format.fprintf fmt "_"
    | Matrix.Edge (Some w) -> Format.fprintf fmt "%d" w

let cell  = testable pp_cell ( = )
let cells = list (list cell)

let rows m =
    let n = Matrix.size m in
    List.init n (fun i -> List.init n (Matrix.get m i))

(* a -> b has no weight, b -> a has 2, c has an edge to itself, d has none *)
let adj = Adj.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c" |> add_vertex "d"
               |> add_edge "a" "b" |> add_weight 2 "b" "a" |> add_weight 3 "c" "c")
(* newest first, so that the vertices come in the same order *)
let arc = Arc.(empty |> add_vertex "d" |> add_vertex "c" |> add_vertex "b" |> add_vertex "a"
               |> add_edge "a" "b" |> add_weight 2 "b" "a" |> add_weight 3 "c" "c")

let expected = Matrix.[
    [ NoEdge;        Edge None; NoEdge;        NoEdge ];
    [ Edge (Some 2); NoEdge;    NoEdge;        NoEdge ];
    [ NoEdge;        NoEdge;    Edge (Some 3); NoEdge ];
    [ NoEdge;        NoEdge;    NoEdge;        NoEdge ];
]

let from_both () =
    let m = Adj_matrix.to_matrix adj and r = Arc_matrix.to_matrix arc in
    check (list string) "vertices"           [ "a"; "b"; "c"; "d" ] (Matrix.vertices_of m);
    check cells         "cells"              expected               (rows m);
    check (list string) "vertices from arcs" [ "a"; "b"; "c"; "d" ] (Matrix.vertices_of r);
    check cells         "cells from arcs"    expected               (rows r)

let to_both () =
    let m = Adj_matrix.to_matrix adj in
    let a = Adj_matrix.of_matrix m and r = Arc_matrix.of_matrix m in
    let edges = [ ("a", "b"); ("b", "a"); ("c", "c") ] in
    check (list (pair string string)) "edges"      edges (Adj.edges_of a);
    check (list (pair string string)) "arcs"       edges (List.sort compare (Arc.edges_of r));
    check (option int) "weight"                 (Some 2) (Adj.weight_of a "b" "a");
    check (option int) "no weight"              None     (Arc.weight_of r "a" "b");
    check bool "a vertex with no edges"         true     (Adj.has_vertex a "d")

let empty () =
    let m = Adj_matrix.to_matrix Adj.empty in
    check int "size" 0 (Matrix.size m);
    check cell "no cells" Matrix.NoEdge (Matrix.get m 0 0);
    check (list string) "back" [] (Adj.vertices_of (Adj_matrix.of_matrix m))

let out_of_range () =
    let m = Adj_matrix.to_matrix adj in
    check cell "row too large"    Matrix.NoEdge (Matrix.get m 4 0);
    check cell "column too large" Matrix.NoEdge (Matrix.get m 0 4);
    check_raises "negative" (Invalid_argument "index out of bounds")
        (fun () -> ignore (Matrix.get m (-1) 0))

let mapped () =
    let m = Adj_matrix.to_matrix adj in
    let d = Matrix.mapi (fun i j c -> match c with
        | Matrix.Edge (Some w) -> Matrix.Edge (Some (string_of_int w))
        | _ -> if i = j then Matrix.Edge (Some "diagonal") else Matrix.NoEdge) m in
    check bool "the weights change type" true
        (Matrix.get d 1 0 = Matrix.Edge (Some "2") && Matrix.get d 0 0 = Matrix.Edge (Some "diagonal"));
    check (list string) "the same vertices" (Matrix.vertices_of m) (Matrix.vertices_of d);
    check cells "the first is unchanged" expected (rows m)

let made_by_hand () =
    let m = Matrix.make [ "x"; "y" ] (fun u v ->
        if u < v then Matrix.Edge (Some 5) else Matrix.NoEdge) in
    check (list (pair (pair string string) int)) "the graph" [ (("x", "y"), 5) ]
        (Adj.wedges_of (Adj_matrix.of_matrix m))

(* ---- on random graphs ---- *)

type op =
    | Vertex of int
    | Edge   of int * int
    | Weight of int * int * int
    | Remove of int
    | Remove_edge of int * int

let print_op = function
    | Vertex v           -> Printf.sprintf "vertex %d" v
    | Edge (u, v)        -> Printf.sprintf "edge %d %d" u v
    | Weight (w, u, v)   -> Printf.sprintf "weight %d: %d %d" w u v
    | Remove v           -> Printf.sprintf "remove %d" v
    | Remove_edge (u, v) -> Printf.sprintf "remove edge %d %d" u v

let arb_ops =
    let open QCheck.Gen in
    let v  = int_bound 6 in
    let op = oneof_weighted [
        (5, map (fun v -> Vertex v) v);
        (2, map2 (fun u v -> Edge (u, v)) v v);
        (6, map3 (fun w u v -> Weight (w, u, v)) (int_bound 9) v v);
        (1, map (fun v -> Remove v) v);
        (1, map2 (fun u v -> Remove_edge (u, v)) v v);
    ] in
    QCheck.make ~print:QCheck.Print.(list print_op) ~shrink:QCheck.Shrink.list
        (list_size (int_bound 50) op)

module Run (G : Adjarc.DirectedSig with type elt = int) = struct
    let run ops = List.fold_left (fun g -> function
        | Vertex v           -> G.add_vertex v g
        | Edge (u, v)        -> G.add_edge u v g
        | Weight (w, u, v)   -> G.add_weight w u v g
        | Remove v           -> G.remove_vertex v g
        | Remove_edge (u, v) -> G.remove_edge u v g) G.empty ops

    (* what a graph holds, in a fixed order *)
    let contents g =
        ( List.sort compare (G.vertices_of g),
          List.sort compare (List.concat_map (fun u ->
              List.map (fun v -> (u, v, G.weight_of g u v)) (G.succs_of g u))
              (G.vertices_of g)) )
end

(* the same, for a matrix *)
let matrix_contents m =
    let vs = List.mapi (fun i v -> (i, v)) (Matrix.vertices_of m) in
    ( List.sort compare (Matrix.vertices_of m),
      List.sort compare (List.concat_map (fun (i, u) ->
          List.filter_map (fun (j, v) -> match Matrix.get m i j with
              | Matrix.NoEdge -> None
              | Matrix.Edge w -> Some (u, v, w)) vs) vs) )

module IAdj = Ordgraph.Make_ord (Int)
module IArc = Arcgraph.Make (Int)
module RAdj = Run (IAdj)
module RArc = Run (IArc)
module MAdj = Convert.Make_matrix (IAdj)
module MArc = Convert.Make_matrix (IArc)
module Conv = Convert.Make (IAdj) (IArc)

let test name p =
    QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name arb_ops p)

let same_graph = [
    test "adjacency sets" (fun ops ->
        let g = RAdj.run ops in
        matrix_contents (MAdj.to_matrix g) = RAdj.contents g);
    test "arc lists" (fun ops ->
        let g = RArc.run ops in
        matrix_contents (MArc.to_matrix g) = RArc.contents g);
    test "adjacency sets, there and back" (fun ops ->
        let g = RAdj.run ops in
        RAdj.contents (MAdj.of_matrix (MAdj.to_matrix g)) = RAdj.contents g);
    test "arc lists, there and back" (fun ops ->
        let g = RArc.run ops in
        RArc.contents (MArc.of_matrix (MArc.to_matrix g)) = RArc.contents g);
]

(* ---- undirected graphs ---- *)

module Undirected (G : Adjarc.DirectedSig with type elt = int) = struct
    module U = Ugraph.Make (G)
    module M = Convert.Make_matrix (G)

    let run ops = List.fold_left (fun g -> function
        | Vertex v           -> U.add_vertex v g
        | Edge (u, v)        -> U.add_edge u v g
        | Weight (w, u, v)   -> U.add_weight w u v g
        | Remove v           -> U.remove_vertex v g
        | Remove_edge (u, v) -> U.remove_edge u v g) U.empty ops

    (* every edge from both of its ends, as the undirected graph has it *)
    let contents g =
        ( List.sort compare (U.vertices_of g),
          List.sort compare (List.concat_map (fun u ->
              List.map (fun v -> (u, v, U.weight_of g u v)) (U.neighbours_of g u))
              (U.vertices_of g)) )

    let symmetric m =
        let is = List.init (Matrix.size m) Fun.id in
        List.for_all (fun i -> List.for_all (fun j -> Matrix.get m i j = Matrix.get m j i) is) is

    module UM = Convert.Make_matrix_undirected (U)

    let tests name = [
        test (name ^ ", symmetric") (fun ops ->
            symmetric (UM.to_matrix (run ops)));
        test (name ^ ", the same graph") (fun ops ->
            let g = run ops in
            matrix_contents (UM.to_matrix g) = contents g);
        test (name ^ ", there and back") (fun ops ->
            let g = run ops in
            match UM.of_matrix Int.equal (UM.to_matrix g) with
            | Some h -> contents h = contents g
            | None   -> false);
        test (name ^ ", through the directed graph") (fun ops ->
            let g = run ops in
            let m = UM.to_matrix g and d = M.to_matrix (U.to_directed g) in
            Matrix.vertices_of m = Matrix.vertices_of d && rows m = rows d);
        (* the matrix of a directed graph need not be symmetric *)
        test (name ^ ", only from a symmetric matrix") (fun ops ->
            let m = MAdj.to_matrix (RAdj.run ops) in
            match UM.of_matrix Int.equal m with
            | Some g -> symmetric m && contents g = matrix_contents m
            | None   -> not (symmetric m));
    ]
end

module UAdj = Undirected (IAdj)
module UArc = Undirected (IArc)

module U  = Ordgraph.Make_undirected (String)
module UM = Convert.Make_matrix_undirected (U)

let undirected_cells () =
    (* a -- b has weight 7, b -- c has none, c has an edge to itself *)
    let g = U.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
               |> add_weight 7 "a" "b" |> add_edge "b" "c" |> add_weight 1 "c" "c") in
    let m = UM.to_matrix g in
    check (list string) "vertices" [ "a"; "b"; "c" ] (Matrix.vertices_of m);
    check cells "each edge both ways" Matrix.[
        [ NoEdge;        Edge (Some 7); NoEdge ];
        [ Edge (Some 7); NoEdge;        Edge None ];
        [ NoEdge;        Edge None;     Edge (Some 1) ];
    ] (rows m);
    match UM.of_matrix Int.equal m with
    | None   -> fail "the matrix is symmetric"
    | Some h ->
        check (list (pair string string)) "edges" (U.edges_of g) (U.edges_of h);
        check (option int) "weight"    (Some 7) (U.weight_of h "b" "a");
        check (option int) "no weight" None     (U.weight_of h "c" "b")

(* matrices that no undirected graph has *)
let undirected_refuses () =
    let refused what m =
        check bool what true (Option.is_none (UM.of_matrix Int.equal m)) in
    let of_rows vs rows =
        Matrix.mapi (fun i j _ -> List.nth (List.nth rows i) j)
            (Matrix.make vs (fun _ _ -> Matrix.NoEdge)) in
    let open Matrix in
    refused "one way"           (of_rows [ "a"; "b" ] [ [ NoEdge; Edge (Some 1) ]; [ NoEdge; NoEdge ] ]);
    refused "two weights"       (of_rows [ "a"; "b" ] [ [ NoEdge; Edge (Some 1) ]; [ Edge (Some 2); NoEdge ] ]);
    refused "weight one way"    (of_rows [ "a"; "b" ] [ [ NoEdge; Edge (Some 1) ]; [ Edge None; NoEdge ] ]);
    refused "a vertex twice"    (of_rows [ "a"; "a" ] [ [ NoEdge; Edge (Some 1) ]; [ Edge (Some 1); NoEdge ] ]);
    let m = UM.to_matrix U.empty in
    check bool "the empty matrix is fine" true (Option.is_some (UM.of_matrix Int.equal m))

(* converting through a third format gives what converting directly does *)
let triangles = [
    test "to a matrix" (fun ops ->
        let a = RAdj.run ops and r = RArc.run ops in
        matrix_contents (MArc.to_matrix (Conv.adj_to_arc a)) = matrix_contents (MAdj.to_matrix a)
        && matrix_contents (MAdj.to_matrix (Conv.arc_to_adj r)) = matrix_contents (MArc.to_matrix r));
    test "through a matrix" (fun ops ->
        let a = RAdj.run ops and r = RArc.run ops in
        RArc.contents (MArc.of_matrix (MAdj.to_matrix a)) = RArc.contents (Conv.adj_to_arc a)
        && RAdj.contents (MAdj.of_matrix (MArc.to_matrix r)) = RAdj.contents (Conv.arc_to_adj r));
    test "from a matrix" (fun ops ->
        let m = MAdj.to_matrix (RAdj.run ops) in
        RArc.contents (Conv.adj_to_arc (MAdj.of_matrix m)) = RArc.contents (MArc.of_matrix m)
        && RAdj.contents (Conv.arc_to_adj (MArc.of_matrix m)) = RAdj.contents (MAdj.of_matrix m));
]

(* ---- an algorithm by index: Floyd-Warshall ---- *)

(* the one in the documentation of Matrix *)
let through d k =
    Matrix.mapi (fun i j best ->
        match Matrix.get d i k, Matrix.get d k j, best with
        | Edge (Some x), Edge (Some y), Edge (Some z) when z <= x + y -> best
        | Edge (Some x), Edge (Some y), _ -> Edge (Some (x + y))
        | _ -> best) d

let floyd_warshall m =
    let start = Matrix.mapi (fun i j c -> if i = j then Matrix.Edge (Some 0) else c) m in
    List.fold_left through start (List.init (Matrix.size m) Fun.id)

(* Distances from [s] on the graph itself, by relaxing every weighted edge as many
   times as there are vertices (Bellman-Ford). *)
let distances g s =
    let relax d =
        List.fold_left (fun d ((u, v), w) -> match List.assoc_opt u d with
            | None    -> d
            | Some du -> (match List.assoc_opt v d with
                | Some dv when dv <= du + w -> d
                | _ -> (v, du + w) :: List.remove_assoc v d)) d (IAdj.wedges_of g) in
    List.fold_left (fun d _ -> relax d) [ (s, 0) ] (IAdj.vertices_of g)

let shortest_paths = test "agrees with Bellman-Ford" (fun ops ->
    let g  = RAdj.run ops in
    let d  = floyd_warshall (MAdj.to_matrix g) in
    let vs = List.mapi (fun i v -> (i, v)) (Matrix.vertices_of d) in
    List.for_all (fun (i, u) ->
        let from_u = distances g u in
        List.for_all (fun (j, v) ->
            (* an edge without a weight is not a path *)
            let found = match Matrix.get d i j with
                | Matrix.Edge w -> w
                | Matrix.NoEdge -> None in
            found = List.assoc_opt v from_u) vs) vs)

let () =
    Alcotest.run "Matrix" [
        ("strings", [
            test_case "from both graphs"  `Quick from_both;
            test_case "to both graphs"    `Quick to_both;
            test_case "empty"             `Quick empty;
            test_case "out of range"      `Quick out_of_range;
            test_case "mapi"              `Quick mapped;
            test_case "made by hand"      `Quick made_by_hand;
        ]);
        ("the same graph", same_graph);
        ("undirected",
            test_case "cells"           `Quick undirected_cells
            :: test_case "not symmetric" `Quick undirected_refuses
            :: UAdj.tests "adjacency sets" @ UArc.tests "arc lists");
        ("triangles",      triangles);
        ("Floyd-Warshall", [ shortest_paths ]);
    ]
