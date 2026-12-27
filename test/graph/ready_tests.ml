(* The ready-made graphs: Ready.Directed and Ready.Undirected, and the
   instances Int_graph and String_graph. Each algorithm is the library's,
   applied, so these only check that each module is there, applied to the
   right graph and weights, on small graphs whose answers are known. *)

open Fungi
open Alcotest

module S = String_graph

(* A -> B (2), B -> C (3), A -> C (7): the example at the start of README.md *)
let g = S.(empty |> add_vertex "A" |> add_vertex "B" |> add_vertex "C"
           |> add_weight 2. "A" "B" |> add_weight 3. "B" "C" |> add_weight 7. "A" "C")

let strings = list string

let shortest () =
    let t = Result.get_ok (S.Shortest.dijkstra g "A") in
    check (option strings) "path" (Some ["A"; "B"; "C"]) (S.Shortest.path t "C");
    check (option (float 0.)) "distance" (Some 5.) (S.Shortest.distance t "C");
    let tb = Result.get_ok (S.Shortest.All.johnson g) in
    check (option strings) "all pairs" (Some ["A"; "B"; "C"]) (S.Shortest.All.path tb "A" "C");
    check (option (float 0.)) "none back" None (S.Shortest.All.distance tb "C" "A")

let structure () =
    check bool "acyclic" true (S.Acyclic.is_acyclic g);
    check bool "a cycle" true (S.Acyclic.find_cycle (S.add_edge "C" "A" g) <> None);
    check (result strings strings) "sorted" (Ok ["A"; "B"; "C"]) (S.Toposort.sort g);
    check int "components" 3 (S.Scc.count (S.Scc.tarjan g));
    check int "one component" 1 (S.Scc.count (S.Scc.kosaraju (S.add_edge "C" "A" g)));
    check strings "bfs" ["A"; "B"; "C"] (S.Traverse.Bfs.order g ["A"]);
    check strings "dfs" ["B"; "C"] (S.Traverse.Dfs.order g ["B"]);
    check int "cliques" 3 (List.length (S.Clique.cliques g));
    check (option strings) "trail" (Some ["A"; "B"; "C"; "A"])
        (S.Euler.circuit S.(g |> remove_edge "A" "C" |> add_edge "C" "A"))

let weighted () =
    check (float 0.) "kruskal" 5. (S.Span.cost (S.Span.kruskal g));
    let f = Result.get_ok (S.Flow.dinitz g ~source:"A" ~sink:"C") in
    check (float 0.) "flow" 9. f.S.Flow.value;
    check bool "saturates" true (Result.is_ok (S.Matching.Bipartite.saturate g ["A"; "B"]));
    check (list (pair string string)) "stable" [("A", "C")]
        (S.Matching.Stable.stable (S.add_weight 1. "C" "A" g) ~proposers:["A"] ~acceptors:["C"]);
    check strings "matrix" ["A"; "B"; "C"] (Matrix.vertices_of (S.Convert.to_matrix g))

let serde () =
    match S.Serde.of_dot (S.Serde.to_dot g) with
    | Error _ -> fail "does not read back"
    | Ok h ->
        check strings "vertices" (S.vertices_of g) (S.vertices_of h);
        check (option (float 0.)) "weight" (Some 7.) (S.weight_of h "A" "C")

(* S -> T (3), S -> M (2), M -> T (1), as 0, 1 and 2 *)
let ints () =
    let n = Int_graph.(empty |> add_vertex 0 |> add_vertex 1 |> add_vertex 2
                       |> add_weight 3 0 1 |> add_weight 2 0 2 |> add_weight 1 2 1) in
    let f = Result.get_ok (Int_graph.Flow.dinitz n ~source:0 ~sink:1) in
    check int "flow" 4 f.Int_graph.Flow.value;
    check (list int) "cut" [0; 2] (List.sort compare f.Int_graph.Flow.cut);
    check (option int) "distance" (Some 3)
        (Int_graph.Shortest.distance (Result.get_ok (Int_graph.Shortest.dijkstra n 0)) 1)

module Roads = Ready.Undirected (String) (Float)

let undirected () =
    let r = Roads.(empty |> add_vertex "A" |> add_vertex "B" |> add_vertex "C"
                   |> add_weight 2. "A" "B" |> add_weight 1. "B" "C" |> add_weight 5. "A" "C") in
    check (float 0.) "prim" 3. (Roads.Span.cost (Roads.Span.prim r "A"));
    check bool "a cycle" false (Roads.Acyclic.is_acyclic r);
    check (option (float 0.)) "both ways" (Some 3.)
        (Roads.Shortest.distance (Result.get_ok (Roads.Shortest.dijkstra r "C")) "A")

let () =
    run "Ready" [
        ("String_graph", [
            test_case "shortest" `Quick shortest;
            test_case "structure" `Quick structure;
            test_case "weighted" `Quick weighted;
            test_case "serde" `Quick serde;
        ]);
        ("Int_graph", [ test_case "flow" `Quick ints ]);
        ("Undirected", [ test_case "roads" `Quick undirected ]);
    ]
