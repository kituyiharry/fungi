(* View.Check and View.Check_weighted: the laws of a view, tested on a graph.
   The verified graphs keep them on every graph they build; views of our own,
   each written to break one law, are caught with the right violation; and on
   random tables of successors and weights, the violations are exactly those
   worked out from the laws directly. A view that cleans up what it returns
   keeps the laws on every table. *)

open Fungi
open Alcotest

(* Adj, Uadj, Arc and Uarc, and their views, are in fixtures.ml *)
open Fixtures

(* ** Views of our own *)

(* each vertex with its successors, as the example in view.ml *)
module Table (K : sig val kind : View.kind end) = struct
    type elt = int
    let compare = Int.compare
    type 'w graph = (int * int list) list
    let kind = K.kind
    let vertices_of g = List.map fst g
    let succs_of g u = Option.value (List.assoc_opt u g) ~default:[]
end
module Dtable = Table (struct let kind = View.Directed end)
module Utable = Table (struct let kind = View.Undirected end)

(* a table, and weights kept apart from it, so that a weight can be given to
   a pair that is not an edge *)
type 'w wtable = { adj : (int * int list) list; ws : ((int * int) * 'w) list }

module Wtable (K : sig val kind : View.kind end) = struct
    module T = Table (K)
    type elt = int
    let compare = Int.compare
    type 'w graph = 'w wtable
    let kind = K.kind
    let vertices_of g = T.vertices_of g.adj
    let succs_of g u = T.succs_of g.adj u
    let weight_of g u v = List.assoc_opt (u, v) g.ws
end
module Dwtable = Wtable (struct let kind = View.Directed end)
module Uwtable = Wtable (struct let kind = View.Undirected end)

(* a compare that ignores case: 0 for different strings *)
module Caseless = struct
    type elt = string
    let compare a b = String.compare (String.lowercase_ascii a) (String.lowercase_ascii b)
    type 'w graph = (string * string list) list
    let kind = View.Directed
    let vertices_of g = List.map fst g
    let succs_of g u = Option.value (List.assoc_opt u g) ~default:[]
end

(* a compare that never gives 0, not even for a vertex and itself *)
module Never_equal = struct
    include Dtable
    let compare _ _ = 1
end

(* the table cleaned up: each vertex once, and each successor once and only
   if it is a vertex. It keeps the laws on every table. *)
module Clean = struct
    include Dtable
    let vertices_of g = List.sort_uniq Int.compare (List.map fst g)
    let succs_of g u =
        let vs = vertices_of g in
        List.sort_uniq Int.compare (List.filter (fun v -> List.mem v vs) (Dtable.succs_of g u))
end

module Dcheck  = View.Check (Dtable)
module Ucheck  = View.Check (Utable)
module Dwcheck = View.Check_weighted (Dwtable)
module Uwcheck = View.Check_weighted (Uwtable)
module Ccheck  = View.Check (Caseless)
module Ncheck  = View.Check (Never_equal)
module Clean_check = View.Check (Clean)

(* the verified graphs, with their weights *)
module Adj_check  = View.Check_weighted (Adj)
module Uadj_check = View.Check_weighted (Uadj)
module Arc_check  = View.Check_weighted (View.With_weights (Arc_view) (Arc))
module Uarc_check = View.Check_weighted (View.With_weights (Uarc_view) (Uarc))

let violations show =
    testable (fun ppf l ->
        Format.pp_print_string ppf
            ("[" ^ String.concat "; " (List.map (View.violation_to_string show) l) ^ "]"))
        ( = )
let ints = violations string_of_int

(* ** Examples *)

let unit_tests = [
    test_case "the example in view.ml" `Quick (fun () ->
        check bool "a table that keeps the laws" true (Dcheck.ok [ (1, [ 2 ]); (2, []) ]);
        check ints "2 twice, and not a vertex"
            [ Duplicate_successor (1, 2); Not_a_vertex (1, 2) ]
            (Dcheck.violations [ (1, [ 2; 2 ]) ]));
    test_case "a vertex twice" `Quick (fun () ->
        check ints "1" [ Duplicate_vertex 1 ] (Dcheck.violations [ (1, []); (1, []) ]));
    test_case "a successor that is not a vertex" `Quick (fun () ->
        check ints "3" [ Not_a_vertex (1, 3) ] (Dcheck.violations [ (1, [ 3 ]); (2, [ 1 ]) ]));
    test_case "an undirected edge listed one way" `Quick (fun () ->
        let g = [ (1, [ 2 ]); (2, []) ] in
        check ints "undirected" [ One_way (1, 2) ] (Ucheck.violations g);
        check ints "directed, it is right" [] (Dcheck.violations g));
    test_case "a compare that ignores case" `Quick (fun () ->
        check (violations Fun.id) "a and A" [ Bad_compare ("a", "A") ]
            (Ccheck.violations [ ("a", []); ("A", []) ]);
        check bool "with different letters, it is a total order" true
            (Ccheck.ok [ ("a", [ "b" ]); ("b", []) ]));
    test_case "a compare that is never 0" `Quick (fun () ->
        let v = Ncheck.violations [ (1, []) ] in
        check bool "1 and itself" true (List.mem (View.Bad_compare (1, 1)) v));
    test_case "a weight without an edge" `Quick (fun () ->
        let g = { adj = [ (1, [ 2 ]); (2, []) ]; ws = [ ((1, 2), 5); ((2, 1), 7) ] } in
        check ints "2 -> 1" [ Weight_without_edge (2, 1) ] (Dwcheck.violations g));
    test_case "an undirected edge with two weights" `Quick (fun () ->
        let g = { adj = [ (1, [ 2 ]); (2, [ 1 ]) ]; ws = [ ((1, 2), 5); ((2, 1), 7) ] } in
        check ints "1 - 2" [ Weight_one_way (1, 2) ] (Uwcheck.violations g);
        check bool "the same weight both ways" true
            (Uwcheck.ok { g with ws = [ ((1, 2), 5); ((2, 1), 5) ] }));
    test_case "each violation in words" `Quick (fun () ->
        let all = View.[ Bad_compare (1, 1); Bad_compare (1, 2); Duplicate_vertex 1;
                         Duplicate_successor (1, 2); Not_a_vertex (1, 2); One_way (1, 2);
                         Weight_without_edge (1, 2); Weight_one_way (1, 2) ] in
        let words = List.map (View.violation_to_string string_of_int) all in
        check int "all different" (List.length all) (List.length (List.sort_uniq compare words)));
    test_case "the verified graphs" `Quick (fun () ->
        check bool "Ordgraph" true (Adj_check.ok (adj diamond));
        check bool "Ordgraph.Make_undirected" true (Uadj_check.ok (uadj diamond));
        check bool "Arcgraph" true (Arc_check.ok (arc diamond));
        check bool "Ugraph over Arcgraph" true (Uarc_check.ok (uarc diamond)));
]

(* ** Properties *)

(* the verified graphs, with random weights: never a violation *)

let weighted add_vertex add_weight empty (n, es) =
    let g = List.fold_left (fun g v -> add_vertex v g) empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> add_weight w u v g) g es

let print_graph (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v, w) -> Printf.sprintf "%d->%d:%d" u v w) es))

let graph = QCheck.make ~print:print_graph QCheck.Gen.(
    int_range 1 8 >>= fun n ->
    list_size (int_bound (2 * n)) (triple (int_bound (n - 1)) (int_bound (n - 1)) (int_bound 9)) >>= fun es ->
    return (n, es))

(* random tables, which may list a vertex twice, a successor twice, a
   successor that is not a vertex, and weights anywhere *)

let print_table t =
    Printf.sprintf "%s, weights %s"
        (String.concat " " (List.map (fun (u, ss) ->
            Printf.sprintf "%d:[%s]" u (String.concat "," (List.map string_of_int ss))) t.adj))
        (String.concat " " (List.map (fun ((u, v), w) -> Printf.sprintf "%d->%d:%d" u v w) t.ws))

let table = QCheck.make ~print:print_table QCheck.Gen.(
    int_range 1 6 >>= fun n ->
    list_size (int_range 1 (n + 2)) (pair (int_bound (n - 1)) (list_size (int_bound 4) (int_bound (n + 1)))) >>= fun adj ->
    list_size (int_bound 6) (pair (pair (int_bound (n + 1)) (int_bound (n + 1))) (int_bound 3)) >>= fun ws ->
    return { adj; ws })

(* the violations of a table, worked out from the laws: a vertex listed more
   than once; and of the successors that the first entry of each vertex
   lists, one listed more than once, one that is not a vertex, and, if
   undirected, one that does not list it back *)
let expected kind adj =
    let keys = List.sort_uniq compare (List.map fst adj) in
    let first u = List.assoc u adj in
    let count x l = List.length (List.filter (( = ) x) l) in
    List.filter_map (fun u -> if count u (List.map fst adj) > 1 then Some (View.Duplicate_vertex u) else None) keys
    @ List.concat_map (fun u ->
        let ss = first u in
        List.concat_map (fun v ->
            (if count v ss > 1 then [ View.Duplicate_successor (u, v) ] else [])
            @ (if not (List.mem v keys) then [ View.Not_a_vertex (u, v) ]
               else if kind = View.Undirected && not (List.mem u (first v)) then [ View.One_way (u, v) ]
               else []))
            (List.sort_uniq compare ss)) keys

(* and those of its weights: a weight on a pair of vertices that is not an
   edge, and, if undirected, an edge whose weights differ both ways *)
let expected_weights kind t =
    let keys = List.sort_uniq compare (List.map fst t.adj) in
    let first u = List.assoc u t.adj in
    let w u v = List.assoc_opt (u, v) t.ws in
    List.concat_map (fun u -> List.concat_map (fun v ->
        if w u v <> None && not (List.mem v (first u)) then [ View.Weight_without_edge (u, v) ]
        else if kind = View.Undirected && List.mem v (first u) && u < v && w u v <> w v u then
            [ View.Weight_one_way (u, v) ]
        else []) keys) keys

let same a b = List.sort_uniq compare a = List.sort_uniq compare b

let prop count name arb f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count ~name arb f)

let props = [
    prop 500 "the verified graphs keep the laws" graph (fun x ->
        Adj_check.ok (weighted Adj.add_vertex Adj.add_weight Adj.empty x)
        && Uadj_check.ok (weighted Uadj.add_vertex Uadj.add_weight Uadj.empty x)
        && Arc_check.ok (weighted Arc.add_vertex Arc.add_weight Arc.empty x)
        && Uarc_check.ok (weighted Uarc.add_vertex Uarc.add_weight Uarc.empty x));
    prop 1000 "a table: exactly the violations of the laws" table (fun t ->
        same (Dcheck.violations t.adj) (expected View.Directed t.adj)
        && same (Ucheck.violations t.adj) (expected View.Undirected t.adj));
    prop 1000 "a table with weights: exactly the violations of the laws" table (fun t ->
        same (Dwcheck.violations t) (expected View.Directed t.adj @ expected_weights View.Directed t)
        && same (Uwcheck.violations t) (expected View.Undirected t.adj @ expected_weights View.Undirected t));
    prop 1000 "each violation once" table (fun t ->
        let once l = List.length (List.sort_uniq compare l) = List.length l in
        once (Dcheck.violations t.adj) && once (Uwcheck.violations t));
    prop 1000 "a view that cleans up keeps the laws on every table" table (fun t ->
        Clean_check.ok t.adj);
]

let () =
    run "View.Check" [
        "examples",   unit_tests;
        "properties", props;
    ]
