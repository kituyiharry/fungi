(* Convert.Make: the conversions between adjacency sets and arc lists. A
   converted graph must be the same graph, and converting must commute with
   every operation, so that it does not matter when a graph is converted. *)

open Fungi
open Alcotest

module Adj = Ordgraph.Make_ord (String)
module Arc = Arcgraph.Make (String)
module C   = Convert.Make (Adj) (Arc)

let strings = list string
let edges   = list (pair string string)
let wedges  = list (pair (pair string string) int)
let sort l  = List.sort compare l

(* c has no edges, a -> b has no weight, and b has an edge to itself *)
let adj = Adj.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
               |> add_edge "a" "b" |> add_weight 2 "b" "a" |> add_weight 3 "b" "b")

let arc = Arc.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
               |> add_edge "a" "b" |> add_weight 2 "b" "a" |> add_weight 3 "b" "b")

let all_edges = [ ("a", "b"); ("b", "a"); ("b", "b") ]
let weighted  = [ (("b", "a"), 2); (("b", "b"), 3) ]

let adj_to_arc () =
    let r = C.adj_to_arc adj in
    check strings "vertices"     [ "a"; "b"; "c" ] (sort (Arc.vertices_of r));
    check edges   "edges"        all_edges         (sort (Arc.edges_of r));
    check wedges  "weights"      weighted          (sort (Arc.wedges_of r));
    check strings "predecessors" [ "a"; "b" ]      (sort (Arc.preds_of r "b"));
    check (option int) "no weight" None            (Arc.weight_of r "a" "b")

let arc_to_adj () =
    let a = C.arc_to_adj arc in
    check strings "vertices"     [ "a"; "b"; "c" ] (Adj.vertices_of a);
    check edges   "edges"        all_edges         (Adj.edges_of a);
    check wedges  "weights"      weighted          (Adj.wedges_of a);
    check strings "predecessors" [ "a"; "b" ]      (Adj.preds_of a "b");
    check (option int) "no weight" None            (Adj.weight_of a "a" "b")

let empty () =
    check strings "to arcs"  [] (Arc.vertices_of (C.adj_to_arc Adj.empty));
    check strings "to adj"   [] (Adj.vertices_of (C.arc_to_adj Arc.empty))

(* An arc list keeps repeated arcs and old weights; only the last weight counts. *)
let repeated () =
    let r = Arc.(arc |> add_vertex "a" |> add_edge "b" "a" |> add_weight 7 "b" "a") in
    let a = C.arc_to_adj r in
    check strings "vertices once"   [ "a"; "b"; "c" ] (Adj.vertices_of a);
    check edges   "edges once"      all_edges         (Adj.edges_of a);
    check (option int) "the last weight" (Some 7)     (Adj.weight_of a "b" "a")

(* The converted graph is a graph like any other: a removed edge is gone, with
   its weight. *)
let change_after () =
    let a = Adj.(C.arc_to_adj arc |> remove_edge "b" "a" |> add_edge "b" "a") in
    check edges "edges" all_edges (Adj.edges_of a);
    check (option int) "the old weight is gone" None (Adj.weight_of a "b" "a")

(* ---- the theorems, on random graphs ---- *)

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
        (4, map (fun v -> Vertex v) v);
        (4, map2 (fun u v -> Edge (u, v)) v v);
        (4, map3 (fun w u v -> Weight (w, u, v)) (int_bound 9) v v);
        (1, map (fun v -> Remove v) v);
        (3, map2 (fun u v -> Remove_edge (u, v)) v v);
    ] in
    QCheck.make ~print:QCheck.Print.(list print_op) ~shrink:QCheck.Shrink.list
        (list_size (int_bound 40) op)

(* What a graph holds, in a fixed order: equal for two graphs when they are the
   same graph ([wequiv] in the theory). *)
module Run (G : Adjarc.DirectedSig with type elt = int) = struct
    let run ops g = List.fold_left (fun g -> function
        | Vertex v           -> G.add_vertex v g
        | Edge (u, v)        -> G.add_edge u v g
        | Weight (w, u, v)   -> G.add_weight w u v g
        | Remove v           -> G.remove_vertex v g
        | Remove_edge (u, v) -> G.remove_edge u v g) g ops

    let contents g =
        ( sort (G.vertices_of g),
          sort (List.concat_map (fun u ->
              List.map (fun v -> (u, v, G.weight_of g u v)) (G.succs_of g u))
              (G.vertices_of g)) )

    let same g h = contents g = contents h
end

(* [A] and [B] are any two graphs, and [f] and [back] convert between them. *)
module Laws (A : Adjarc.DirectedSig with type elt = int)
            (B : Adjarc.DirectedSig with type elt = int)
            (F : sig
                val f    : 'w A.graph -> 'w B.graph
                val back : 'w B.graph -> 'w A.graph
             end) = struct
    module RA = Run (A)
    module RB = Run (B)

    let test name arb p = QCheck.Test.make ~count:1000 ~name arb p

    let all = List.map QCheck_alcotest.to_alcotest [
        test "the same graph" arb_ops (fun ops ->
            let a = RA.run ops A.empty in
            RA.contents a = RB.contents (F.f a));
        (* converting after [first], or after [first] and [later] *)
        test "commutes with the operations" (QCheck.pair arb_ops arb_ops)
            (fun (first, later) ->
                let a = RA.run first A.empty in
                RB.same (F.f (RA.run later a)) (RB.run later (F.f a)));
        test "there and back" arb_ops (fun ops ->
            let a = RA.run ops A.empty in
            RA.same (F.back (F.f a)) a);
    ]
end

module IAdj = Adjgraph.Make (Set.Make (Int)) (Map.Make (Int))
module IArc = Arcgraph.Make (Int)
module IC   = Convert.Make (IAdj) (IArc)

module To_arc = Laws (IAdj) (IArc) (struct let f = IC.adj_to_arc let back = IC.arc_to_adj end)
module To_adj = Laws (IArc) (IAdj) (struct let f = IC.arc_to_adj let back = IC.adj_to_arc end)

let invariant =
    let module R = Run (IArc) in
    QCheck.Test.make ~count:1000 ~name:"arc_to_adj gives a well-formed graph" arb_ops
        (fun ops -> IAdj.invb (IC.arc_to_adj (R.run ops IArc.empty)))

let () =
    Alcotest.run "Convert" [
        ("strings", [
            test_case "adjacency sets to arc lists" `Quick adj_to_arc;
            test_case "arc lists to adjacency sets" `Quick arc_to_adj;
            test_case "empty"                       `Quick empty;
            test_case "repeated arcs"               `Quick repeated;
            test_case "changed after converting"    `Quick change_after;
        ]);
        ("adj_to_arc", To_arc.all);
        ("arc_to_adj", To_adj.all @ [ QCheck_alcotest.to_alcotest invariant ]);
    ]
