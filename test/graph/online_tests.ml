(* The online algorithms (Scc.Online, Flow.Online, Matching.Online,
   Shortest.All.Online, Span.Online and Toposort.Online), against the
   offline ones on the same graph, after each change of random sequences of
   changes: connectivity against reachability by brute force, maximum flows
   against Flow's Dinitz, maximum matchings against Matching.Bipartite, the
   shortest paths between every two vertices against Floyd-Warshall
   (Shortest.All), minimum spanning forests against Span's Kruskal, and
   topological orders against Toposort's sort. *)

open Fungi
open Alcotest

(* ** Changes *)

type op =
    | Add_vertex of int
    | Add_edge of int * int
    | Add_weight of int * int * int
    | Remove_vertex of int
    | Remove_edge of int * int
    | Add_left of int
    | Remove_left of int

let print_op = function
    | Add_vertex v -> Printf.sprintf "+%d" v
    | Add_edge (u, v) -> Printf.sprintf "+%d-%d" u v
    | Add_weight (u, v, w) -> Printf.sprintf "+%d-%d:%d" u v w
    | Remove_vertex v -> Printf.sprintf "-%d" v
    | Remove_edge (u, v) -> Printf.sprintf "-%d-%d" u v
    | Add_left v -> Printf.sprintf "+L%d" v
    | Remove_left v -> Printf.sprintf "-L%d" v

let print_ops ops = "[" ^ String.concat "; " (List.map print_op ops) ^ "]"

(* changes to a graph on the vertices 0 .. n - 1, mostly additions, the
   weights from [lo] to [hi] *)
let ops_gen ~n ~lo ~hi ~sides =
    let open QCheck.Gen in
    let v = int_range 0 (n - 1) in
    let op = oneof_weighted ([
        3, map (fun v -> Add_vertex v) v;
        2, map2 (fun u v -> Add_edge (u, v)) v v;
        6, map3 (fun u v w -> Add_weight (u, v, w)) v v (int_range lo hi);
        1, map (fun v -> Remove_vertex v) v;
        1, map2 (fun u v -> Remove_edge (u, v)) v v ]
        @ if sides then [ 2, map (fun v -> Add_left v) v; 1, map (fun v -> Remove_left v) v ] else []) in
    list_size (int_range 0 30) op

let ops_arb ~n ~lo ~hi ~sides = QCheck.make ~print:print_ops (ops_gen ~n ~lo ~hi ~sides)

(* ** Connectivity *)

module U = Ordgraph.Make_undirected (Int)
module C = Scc.Online (U) (Int)

(* whether [x] is a vertex and [y] can be reached from it *)
let reaches g x y =
    let rec go seen = function
        | [] -> List.mem y seen
        | v :: rest ->
            let next = List.filter (fun w -> not (List.mem w seen)) (U.neighbours_of g v) in
            go (next @ seen) (next @ rest) in
    U.has_vertex g x && go [x] [x]

let conn_apply c = function
    | Add_vertex v -> C.add_vertex v c
    | Add_edge (u, v) -> C.add_edge u v c
    | Add_weight (u, v, w) -> C.add_weight w u v c
    | Remove_vertex v -> C.remove_vertex v c
    | Remove_edge (u, v) -> C.remove_edge u v c
    | Add_left _ | Remove_left _ -> c

let conn_agrees c =
    let g = C.graph c in
    let vs = List.init 6 Fun.id in
    let parts = U.vertices_of g |> List.map (fun v -> C.representative c v) |> List.sort_uniq compare in
    List.for_all (fun x -> List.for_all (fun y -> C.connected c x y = reaches g x y) vs) vs
    && List.length parts = C.count c
    && C.connected (C.of_graph g) 0 1 = C.connected c 0 1

let conn_prop ops =
    let rec go c = function
        | [] -> true
        | op :: rest -> let c = conn_apply c op in conn_agrees c && go c rest in
    go C.empty ops

let conn_unit () =
    let c = C.(empty |> add_vertex 1 |> add_vertex 2 |> add_vertex 3 |> add_edge 1 2) in
    check bool "1 - 2" true (C.connected c 1 2);
    check bool "1 - 3" false (C.connected c 1 3);
    check int "two parts" 2 (C.count c);
    let c = C.add_edge 2 3 c in
    check bool "1 - 3 after 2 - 3" true (C.connected c 1 3);
    check int "one part" 1 (C.count c);
    let c = C.remove_edge 1 2 c in
    check bool "1 - 3 after removing 1 - 2" false (C.connected c 1 3);
    check bool "not a vertex" false (C.connected c 7 7)

(* ** Maximum flows *)

module N = Ordgraph.Make_ord (Int)
module F = Flow.Online (N) (Int) (Int)
module Off = Flow.Make (N) (Int)

let flow_apply n = function
    | Add_vertex v -> F.add_vertex v n
    | Add_edge (u, v) -> F.add_edge u v n
    | Add_weight (u, v, w) -> F.add_weight w u v n
    | Remove_vertex v -> F.remove_vertex v n
    | Remove_edge (u, v) -> F.remove_edge u v n
    | Add_left _ | Remove_left _ -> n

let flow_agrees n =
    let g = F.graph n in
    match F.maximum n, Off.dinitz g ~source:(F.source n) ~sink:(F.sink n) with
    | Ok m, Ok m' ->
        m.F.value = m'.Off.value
        && Off.is_flow g ~source:(F.source n) ~sink:(F.sink n) (Off.of_list (F.to_list n))
        && Off.value g (Off.of_list (F.to_list n)) (F.source n) = m.F.value
    | Error F.Same_vertex, Error Off.Same_vertex -> true
    | Error (F.Not_a_vertex v), Error (Off.Not_a_vertex v') -> v = v'
    | _ -> false

let flow_prop ops =
    let rec go n = function
        | [] -> true
        | op :: rest -> let n = flow_apply n op in flow_agrees n && go n rest in
    go (F.create N.empty ~source:0 ~sink:4) ops

let flow_unit () =
    let g = N.(empty |> add_vertex 0 |> add_vertex 1 |> add_weight 2 0 1) in
    let n = F.create g ~source:0 ~sink:1 in
    let value n = match F.maximum n with Ok m -> m.F.value | Error _ -> fail "no maximum" in
    check int "one edge" 2 (value n);
    let n = F.(n |> add_vertex 2 |> add_weight 3 0 2 |> add_weight 1 2 1) in
    check int "through 2" 3 (value n);
    let n = F.add_weight 5 0 1 n in
    check int "a wider edge" 6 (value n);
    let n = F.remove_vertex 2 n in
    check int "without 2" 5 (value n);
    let n = F.add_weight 1 0 1 n in
    check int "a narrower edge" 1 (value n);
    check bool "the sink removed" true (F.maximum (F.remove_vertex 1 n) = Error (F.Not_a_vertex 1))

(* ** Maximum matchings *)

module M = Matching.Online (U) (Int)
module B = Matching.Bipartite (U)

let match_apply m = function
    | Add_vertex v -> M.add_vertex v m
    | Add_edge (u, v) -> M.add_edge u v m
    | Add_weight (u, v, _) -> M.add_edge u v m
    | Remove_vertex v -> M.remove_vertex v m
    | Remove_edge (u, v) -> M.remove_edge u v m
    | Add_left v -> M.add_left v m
    | Remove_left v -> M.remove_left v m

(* pairs (l, r), l on the side and a vertex, r a neighbour, no vertex twice
   on the left nor twice on the right (Bipartite.v): with a loop, (l, l) is
   one *)
let is_matching m ms =
    let g = M.graph m in
    let distinct l = List.length (List.sort_uniq compare l) = List.length l in
    List.for_all (fun (l, r) -> List.mem l (M.side m) && U.has_vertex g l && U.has_edge g l r) ms
    && distinct (List.map fst ms) && distinct (List.map snd ms)

let match_agrees m =
    let ms = M.matching m in
    is_matching m ms && List.length ms = M.size m
    && M.size m = List.length (B.maximum (M.graph m) (M.side m))

let match_prop ops =
    let rec go m = function
        | [] -> true
        | op :: rest -> let m = match_apply m op in match_agrees m && go m rest in
    go (M.create U.empty [0; 1; 2]) ops

let match_unit () =
    let g = U.(empty |> add_vertex 1 |> add_vertex 2 |> add_vertex 10 |> add_edge 1 10 |> add_edge 2 10) in
    let m = M.create g [1; 2] in
    check int "one job for two" 1 (M.size m);
    let m = M.(m |> add_vertex 11 |> add_edge 2 11) in
    check int "a second job" 2 (M.size m);
    check bool "a matching" true (is_matching m (M.matching m));
    let m = M.remove_left 2 m in
    check int "2 no longer on the side" 1 (M.size m);
    let m = M.add_left 3 m in
    check int "3 not a vertex yet" 1 (M.size m)

(* ** Shortest paths *)

module P = Shortest.All.Online (N) (Int) (Int)
module A = Shortest.All.Make (N) (Int)

let paths_apply p = function
    | Add_vertex v -> P.add_vertex v p
    | Add_edge (u, v) -> P.add_edge u v p
    | Add_weight (u, v, w) -> P.add_weight w u v p
    | Remove_vertex v -> P.remove_vertex v p
    | Remove_edge (u, v) -> P.remove_edge u v p
    | Add_left _ | Remove_left _ -> p

(* the cost of a walk, if it is one *)
let cost g = function
    | [] -> None
    | x :: l ->
        let rec go x acc = function
            | [] -> Some acc
            | y :: l -> (match N.weight_of g x y with Some w -> go y (acc + w) l | None -> None) in
        go x 0 l

let paths_agrees p =
    let g = P.graph p in
    let vs = List.init 6 Fun.id in
    match P.negative_cycle p, A.floyd_warshall g with
    | Some c, Error _ ->
        c = [] || (match cost g c with
                   | Some x -> x < 0 && List.hd c = List.nth c (List.length c - 1)
                   | None -> false)
    | None, Ok tb ->
        List.for_all (fun s -> List.for_all (fun t ->
            P.distance p s t = A.distance tb s t
            && (match P.path p s t with
                | Some q -> List.hd q = s && cost g q = P.distance p s t
                | None -> P.distance p s t = None)) vs) vs
    | _ -> false

let paths_prop ops =
    let rec go p = function
        | [] -> true
        | op :: rest -> let p = paths_apply p op in paths_agrees p && go p rest in
    go P.empty ops

let paths_unit () =
    let p = P.(empty |> add_vertex 1 |> add_vertex 2 |> add_vertex 3 |> add_weight 5 1 3) in
    check (option int) "1 -> 3" (Some 5) (P.distance p 1 3);
    let p = P.(p |> add_weight 1 1 2 |> add_weight 1 2 3) in
    check (option int) "through 2" (Some 2) (P.distance p 1 3);
    check (option (list int)) "the path" (Some [1; 2; 3]) (P.path p 1 3);
    let p = P.add_weight 4 2 3 p in
    check (option int) "heavier: straight" (Some 5) (P.distance p 1 3);
    let p = P.add_weight (-6) 3 1 p in
    check bool "a negative cycle" true (P.negative_cycle p <> None);
    check (option int) "no distance then" None (P.distance p 1 3);
    let p = P.remove_edge 3 1 p in
    check bool "gone" true (P.negative_cycle p = None);
    check (option int) "back" (Some 5) (P.distance p 1 3)

(* ** Minimum spanning forests *)

module S = Span.Online (U) (Int) (Int)
module K = Span.Make (U) (Int)

let span_apply m = function
    | Add_vertex v -> S.add_vertex v m
    | Add_edge (u, v) -> S.add_edge u v m
    | Add_weight (u, v, w) -> S.add_weight w u v m
    | Remove_vertex v -> S.remove_vertex v m
    | Remove_edge (u, v) -> S.remove_edge u v m
    | Add_left _ | Remove_left _ -> m

(* whether the edges [es], either way, join [x] and [y] *)
let joins es x y =
    let next v = List.concat_map (fun ((a, b), _) -> if a = v then [b] else if b = v then [a] else []) es in
    let rec go seen = function
        | [] -> List.mem y seen
        | v :: rest ->
            let n = List.filter (fun w -> not (List.mem w seen)) (next v) in
            go (n @ seen) (n @ rest) in
    x = y || go [x] [x]

(* edges of the graph, with their weights, no cycle, joining what the graph
   joins, and costing what Kruskal's forest does *)
let span_agrees ?(n = 6) m =
    let g = S.graph m in
    let f = S.forest m in
    let vs = List.init n Fun.id in
    let rec acyclic seen = function
        | [] -> true
        | (((u, v), _) as e) :: rest -> not (joins seen u v) && acyclic (e :: seen) rest in
    List.for_all (fun ((u, v), w) -> U.weight_of g u v = Some w) f
    && acyclic [] f
    && List.for_all (fun x -> List.for_all (fun y -> joins f x y = joins (K.edges g) x y) vs) vs
    && S.cost m = K.cost (K.kruskal g)

let span_prop ops =
    let rec go m = function
        | [] -> true
        | op :: rest -> let m = span_apply m op in span_agrees m && go m rest in
    go S.empty ops

(* only edges added, or made lighter or heavier, on 12 vertices: each new
   edge joins two trees, leaves the forest as it was, or takes the place of
   the heaviest edge on a path that may be long *)
let span_inserts es =
    let m = List.fold_left (fun m v -> S.add_vertex v m) S.empty (List.init 12 Fun.id) in
    let rec go m = function
        | [] -> true
        | (u, v, w) :: rest -> let m = S.add_weight w u v m in span_agrees ~n:12 m && go m rest in
    go m es

let inserts_arb =
    let print es = String.concat " " (List.map (fun (u, v, w) -> Printf.sprintf "%d-%d:%d" u v w) es) in
    QCheck.make ~print QCheck.Gen.(list_size (int_range 1 60)
                                     (triple (int_bound 11) (int_bound 11) (int_range (-5) 20)))

module Roads = Ordgraph.Make_undirected (String)
module R = Span.Online (Roads) (String) (Int)

let span_unit () =
    let m = S.(empty |> add_vertex 1 |> add_vertex 2 |> add_vertex 3 |> add_weight 3 1 2 |> add_weight 1 2 3) in
    check int "two edges" 4 (S.cost m);
    let m = S.add_weight 1 3 1 m in
    check int "a lighter way" 2 (S.cost m);
    let m = S.add_weight 5 2 3 m in
    check int "heavier: again" 4 (S.cost m);
    let m = S.remove_edge 1 3 m in
    check int "without it" 8 (S.cost m);
    let m = S.remove_vertex 2 m in
    check int "nothing joined" 0 (S.cost m);
    (* the example of span.mli *)
    let r = R.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
               |> add_weight 3 "a" "b" |> add_weight 1 "b" "c") in
    let r = R.add_weight 1 "c" "a" r in
    check int "the example" 2 (R.cost r);
    check int "two edges" 2 (List.length (R.forest r));
    (* the heaviest edge in the middle of a path gives way *)
    let m = S.(empty |> add_vertex 1 |> add_vertex 2 |> add_vertex 3 |> add_vertex 4
               |> add_weight 5 1 2 |> add_weight 9 2 3 |> add_weight 2 3 4) in
    check int "a path" 16 (S.cost m);
    let m = S.add_weight 4 1 4 m in
    check int "swapped" 11 (S.cost m);
    check bool "the middle edge is out" false
        (List.exists (fun ((a, b), _) -> (a, b) = (2, 3) || (a, b) = (3, 2)) (S.forest m));
    let m = S.add_weight 10 1 3 m in
    check int "kept" 11 (S.cost m);
    let m = S.add_weight 7 4 4 m in
    check int "a loop" 11 (S.cost m)

(* ** Topological orders *)

module T = Toposort.Online (N) (Int)
module TS = Toposort.Make (N)

let topo_apply o = function
    | Add_vertex v -> T.add_vertex v o
    | Add_edge (u, v) -> T.add_edge u v o
    | Add_weight (u, v, w) -> T.add_weight w u v o
    | Remove_vertex v -> T.remove_vertex v o
    | Remove_edge (u, v) -> T.remove_edge u v o
    | Add_left _ | Remove_left _ -> o

(* [l] lists each vertex of [g] once, every edge going forward *)
let is_order g l =
    let rec pos x i = function [] -> -1 | y :: l -> if y = x then i else pos x (i + 1) l in
    List.sort compare l = List.sort compare (N.vertices_of g)
    && List.length (List.sort_uniq compare l) = List.length l
    && List.for_all (fun u -> List.for_all (fun v -> pos u 0 l < pos v 0 l) (N.succs_of g u)) l

(* [c] is a cycle of [g]: each vertex once, an edge from each to the next,
   and from the last to the first *)
let is_cycle g c =
    let rec edges = function
        | x :: (y :: _ as l) -> N.has_edge g x y && edges l
        | _ -> true in
    c <> [] && List.length (List.sort_uniq compare c) = List.length c
    && edges (c @ [List.hd c])

let topo_agrees o =
    let g = T.graph o in
    let vs = List.init 6 Fun.id in
    (match T.sort o with Ok l -> is_order g l | Error c -> is_cycle g c)
    && T.is_dag o = TS.is_dag g
    && List.for_all (fun u -> List.for_all (fun v ->
         Option.is_none (T.try_add_edge u v o) = not (TS.is_dag (N.add_edge u v g))) vs) vs

let topo_prop ops =
    let rec go o = function
        | [] -> true
        | op :: rest -> let o = topo_apply o op in topo_agrees o && go o rest in
    go T.empty ops

module Plan = Ordgraph.Make_ord (String)
module PL = Toposort.Online (Plan) (String)
module PS = Toposort.Make (Plan)

let topo_unit () =
    (* the example of toposort.mli *)
    let p = PL.(empty |> add_vertex "wake" |> add_vertex "dress" |> add_vertex "shower"
               |> add_edge "shower" "dress" |> add_edge "wake" "shower") in
    check (option (list string)) "the order" (Some ["wake"; "shower"; "dress"]) (PL.order p);
    check bool "refused" true (Option.is_none (PL.try_add_edge "dress" "wake" p));
    check bool "accepted" true (Option.is_some (PL.try_add_edge "wake" "dress" p));
    let p = PL.add_edge "dress" "wake" p in
    check bool "a cycle" false (PL.is_dag p);
    let p = PL.remove_edge "wake" "shower" p in
    check bool "gone" true (PL.is_dag p);
    (* sorted again, by the sort of Toposort.Make *)
    check (option (list string)) "sorted again" (PS.order (PL.graph p)) (PL.order p)

let () =
    run "Online" [
        "connectivity", [
            test_case "joins and splits" `Quick conn_unit;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"as reachability, after each change"
                 (ops_arb ~n:6 ~lo:1 ~hi:3 ~sides:false) conn_prop);
        ];
        "flow", [
            test_case "grows and shrinks" `Quick flow_unit;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"as Dinitz from no flow, after each change"
                 (ops_arb ~n:5 ~lo:(-1) ~hi:6 ~sides:false) flow_prop);
        ];
        "matching", [
            test_case "grows and shrinks" `Quick match_unit;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"as Bipartite.maximum, after each change"
                 (ops_arb ~n:6 ~lo:1 ~hi:1 ~sides:true) match_prop);
        ];
        "all pairs", [
            test_case "lighter, heavier, negative" `Quick paths_unit;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"as Floyd-Warshall, after each change"
                 (ops_arb ~n:6 ~lo:(-2) ~hi:8 ~sides:false) paths_prop);
        ];
        "spanning", [
            test_case "lighter, heavier, removed" `Quick span_unit;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"as Kruskal's, after each change"
                 (ops_arb ~n:6 ~lo:(-3) ~hi:9 ~sides:false) span_prop);
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"edges added, on more vertices" inserts_arb span_inserts);
        ];
        "toposort", [
            test_case "reordered, refused, cycle" `Quick topo_unit;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:300 ~name:"as Toposort, after each change"
                 (ops_arb ~n:6 ~lo:1 ~hi:3 ~sides:false) topo_prop);
        ];
    ]
