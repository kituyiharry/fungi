(* Ordgraph.Make_ord: the verified graph built from one vertex order. It must
   agree with the arc-list reference model whatever the order is. *)

open Fungi
open Alcotest

module G = Ordgraph.Make_ord (String)

let strings = list string
let edges   = list (pair string string)

let abc = G.(empty |> add_vertex "c" |> add_vertex "a" |> add_vertex "b"
             |> add_weight 1 "a" "c" |> add_edge "a" "b" |> add_weight 2 "b" "c")

let listed_in_order () =
    check strings "vertices" [ "a"; "b"; "c" ] (G.vertices_of abc);
    check strings "succs"    [ "b"; "c" ]      (G.succs_of abc "a");
    check strings "preds"    [ "a"; "b" ]      (G.preds_of abc "c");
    check edges   "edges"    [ ("a", "b"); ("a", "c"); ("b", "c") ] (G.edges_of abc)

let weights () =
    check (option int) "weighted"       (Some 1) (G.wgt abc "a" "c");
    check (option int) "unweighted"     None     (G.wgt abc "a" "b");
    check (option int) "no such edge"   None     (G.wgt abc "c" "a");
    check (option int) "replaced"       (Some 9) (G.wgt (G.add_weight 9 "a" "c" abc) "a" "c");
    check (option int) "kept by add_edge" (Some 1) (G.wgt (G.add_edge "a" "c" abc) "a" "c")

let missing_vertices () =
    check edges   "edge ignored" (G.edges_of abc) (G.edges_of (G.add_edge "a" "z" abc));
    check strings "no succs"     []               (G.succs_of abc "z")

let removal () =
    let g = G.remove_vertex "b" abc in
    check edges "edges" [ ("a", "c") ] (G.edges_of g);
    check edges "not restored" [ ("a", "c") ] (G.edges_of (G.add_vertex "b" g))

(* a vertex type of the user's own *)
module Cell = struct
    type t = { row : int; col : int }
    let compare a b =
        match Int.compare a.row b.row with 0 -> Int.compare a.col b.col | c -> c
end

let own_vertex_type () =
    let module C = Ordgraph.Make_ord (Cell) in
    let cell row col = { Cell.row; col } in
    let g = C.(empty |> add_vertex (cell 1 0) |> add_vertex (cell 0 5)
               |> add_edge (cell 1 0) (cell 0 5)) in
    check bool "edge"     true  (C.has_edge g (cell 1 0) (cell 0 5));
    check bool "reversed" false (C.has_edge g (cell 0 5) (cell 1 0));
    check bool "order"    true  (C.vertices_of g = [ cell 0 5; cell 1 0 ])

(* Make_ord adds no type of its own: its graphs are Adjgraph.Make's *)
module Int_ord = Ordgraph.Make_ord (Int)
module Int_adj = Adjgraph.Make (Set.Make (Int)) (Map.Make (Int))
let _same : int Int_adj.graph -> int Int_ord.graph = Fun.id

(* ---- against the reference model ---- *)

type op =
    | Vertex of int
    | Edge   of int * int
    | Weight of int * int * int
    | Remove of int

let print_op = function
    | Vertex v         -> Printf.sprintf "vertex %d" v
    | Edge (u, v)      -> Printf.sprintf "edge %d %d" u v
    | Weight (w, u, v) -> Printf.sprintf "weight %d: %d %d" w u v
    | Remove v         -> Printf.sprintf "remove %d" v

let arb_ops =
    let open QCheck.Gen in
    let v  = int_bound 6 in
    let op = oneof_weighted [
        (4, map (fun v -> Vertex v) v);
        (4, map2 (fun u v -> Edge (u, v)) v v);
        (4, map3 (fun w u v -> Weight (w, u, v)) (int_bound 9) v v);
        (1, map (fun v -> Remove v) v);
    ] in
    QCheck.make ~print:QCheck.Print.(list print_op) ~shrink:QCheck.Shrink.list
        (list_size (int_bound 40) op)

module Arc = Arcgraph.Make (Int)

let arc = List.fold_left (fun g -> function
    | Vertex v         -> Arc.add_vertex v g
    | Edge (u, v)      -> Arc.add_edge u v g
    | Weight (w, u, v) -> Arc.add_weight w u v g
    | Remove v         -> Arc.remove_vertex v g) Arc.empty

let agrees name (module O : Set.OrderedType with type t = int) =
    let module G = Ordgraph.Make_ord (O) in
    let build = List.fold_left (fun g -> function
        | Vertex v         -> G.add_vertex v g
        | Edge (u, v)      -> G.add_edge u v g
        | Weight (w, u, v) -> G.add_weight w u v g
        | Remove v         -> G.remove_vertex v g) G.empty in
    let sorted l = List.sort compare l in
    QCheck.Test.make ~count:1000 ~name arb_ops (fun ops ->
        let g = build ops and r = arc ops in
        G.invb g
        && G.vertices_of g = List.sort O.compare (Arc.vertices_of r)
        && sorted (G.edges_of g)  = sorted (Arc.edges_of r)
        && sorted (G.wedges_of g) = sorted (Arc.wedges_of r)
        && List.for_all (fun v ->
            G.succs_of g v = List.sort O.compare (Arc.succs_of r v)
            && G.preds_of g v = List.sort O.compare (Arc.preds_of r v))
            (List.init 7 Fun.id))

module Descending = struct
    type t = int
    let compare a b = Int.compare b a
end

let () =
    Alcotest.run "Ordgraph" [
        ("strings", [
            test_case "listed in order"  `Quick listed_in_order;
            test_case "weights"          `Quick weights;
            test_case "missing vertices" `Quick missing_vertices;
            test_case "removal"          `Quick removal;
        ]);
        ("vertex types", [ test_case "a record" `Quick own_vertex_type ]);
        ("agrees with Arcgraph", List.map QCheck_alcotest.to_alcotest [
            agrees "ascending"  (module Int);
            agrees "descending" (module Descending);
        ]);
    ]
