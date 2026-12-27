(* Toposort: topological sorts. The proofs are in
   rocq-fungi/src/theory/algo/toposort; these tests check the extracted code and
   the wrapper on real graphs, of two representations, that what is sorted is an
   order and what is not has a cycle, and that on a DAG the order is that of the
   legacy Graph.toposort. *)

open Fungi
open Fungi_legacy
open Alcotest

(* Adj, Uadj, Arc, Old and the graphs over them are in fixtures.ml *)
open Fixtures

module Sort    = Toposort.Make (Adj)
module Usort   = Toposort.Make (Uadj)
module Arcsort = Toposort.Make (Arc_view)
module Cycle   = Acyclic.Make (Adj)

let ints = list int
let sorting = result ints ints

(* ** The worked examples *)

(* the example of toposort.mli *)
module Plan  = Ordgraph.Make_ord (String)
module Psort = Toposort.Make (Plan)

let plan () =
    let g = Plan.(empty |> add_vertex "wake" |> add_vertex "shower"
                  |> add_vertex "dress" |> add_vertex "coffee"
                  |> add_edge "wake" "shower" |> add_edge "shower" "dress"
                  |> add_edge "wake" "coffee") in
    let strings = result (list string) (list string) in
    check strings "order" (Ok [ "wake"; "shower"; "dress"; "coffee" ]) (Psort.sort g);
    check strings "cycle" (Error [ "dress"; "wake"; "shower" ])
        (Psort.sort (Plan.add_edge "dress" "wake" g))

let examples () =
    (* from 0: down to 1 and 3, listed 3 then 1, then 2, then 0 in front *)
    check sorting "diamond" (Ok [ 0; 2; 1; 3 ]) (Sort.sort (adj diamond));
    check sorting "empty" (Ok []) (Sort.sort Adj.empty);
    (* each vertex is listed in front of those before it, as in Graph.toposort *)
    check sorting "no edges" (Ok [ 2; 1; 0 ]) (Sort.sort (adj (3, [])));
    check sorting "a loop" (Error [ 1 ]) (Sort.sort (adj (2, [ (1, 1) ])));
    check (option ints) "order of a cycle" None (Sort.order (adj (2, [ (0, 1); (1, 0) ])));
    check bool "is_dag" true (Sort.is_dag (adj diamond));
    check bool "is_dag, a cycle" false (Sort.is_dag (adj (3, [ (0, 1); (1, 2); (2, 0) ])))

let undirected () =
    (* one edge is two arcs: no order, and the two ends as a cycle *)
    check sorting "an edge" (Error [ 0; 1 ]) (Usort.sort (uadj (2, [ (0, 1) ])));
    check sorting "no edges" (Ok [ 1; 0 ]) (Usort.sort (uadj (2, [])));
    check bool "is_dag" false (Usort.is_dag (uadj (3, [ (1, 2) ])))

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d->%d" u v) es))

let gen_graph edges = QCheck.make ~print QCheck.Gen.(
    int_range 1 9 >>= fun n -> edges n >>= fun es -> return (n, es))

(* any edges *)
let graph = gen_graph (fun n ->
    QCheck.Gen.(list_size (int_bound (2 * n)) (pair (int_bound (n - 1)) (int_bound (n - 1)))))

(* edges from a vertex to a greater one only: a DAG *)
let dag = gen_graph (fun n ->
    QCheck.Gen.(list_size (int_bound (2 * n)) (pair (int_bound (n - 1)) (int_bound (n - 1)))
                >|= List.filter_map (fun (u, v) ->
                        if u < v then Some (u, v) else if v < u then Some (v, u) else None)))

let prop name gen f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name gen f)

let has_edge es u v = List.mem (u, v) es

(* each vertex once, and every edge forward *)
let is_order (n, es) l =
    List.sort compare l = List.init n Fun.id
    && List.for_all (fun (u, v) ->
           let rec before = function
               | [] -> false
               | x :: rest -> if x = u then List.mem v rest else x <> v && before rest in
           before l) es

(* each vertex once, an edge from each to the next, and from the last to the first *)
let is_cycle (_, es) c =
    match c with
    | [] -> false
    | x :: _ ->
        List.length (List.sort_uniq compare c) = List.length c
        && (let rec walk = function
                | [ y ] -> has_edge es y x
                | y :: (z :: _ as rest) -> has_edge es y z && walk rest
                | [] -> false in
            walk c)

let right x =
    match Sort.sort (adj x) with
    | Ok l -> is_order x l
    | Error c -> is_cycle x c

let agrees_with_acyclic x =
    Sort.is_dag (adj x) = Cycle.is_acyclic (adj x)
    && Sort.order (adj x) = (match Sort.sort (adj x) with Ok l -> Some l | Error _ -> None)

let dag_sorted x = match Sort.sort (adj x) with Ok l -> is_order x l | Error _ -> false

(* the same order as the legacy one, which also lists the vertices in their
   order and goes through the successors in order *)
let as_legacy x = Sort.sort (adj x) = Ok (Old.toposort (old x))

(* another representation: the same graph, so a DAG or not alike *)
let other_representation x =
    let r = Arcsort.sort (arc x) in
    (match r with Ok l -> is_order x l | Error c -> is_cycle x c)
    && Result.is_ok r = Result.is_ok (Sort.sort (adj x))

let () =
    run "Toposort" [
        "examples", [
            test_case "toposort.mli" `Quick plan;
            test_case "small graphs" `Quick examples;
            test_case "undirected graphs" `Quick undirected;
        ];
        "properties", [
            prop "an order, or a cycle" graph right;
            prop "is_dag = Acyclic.is_acyclic" graph agrees_with_acyclic;
            prop "a DAG is sorted" dag dag_sorted;
            prop "the order of Graph.toposort" dag as_legacy;
            prop "arc lists, the same answer" graph other_representation;
        ];
    ]
