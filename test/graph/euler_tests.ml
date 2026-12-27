(* Euler: Eulerian trails and circuits. The proofs are in
   rocq-fungi/src/theory/algo/euler; these tests check the extracted code and
   the wrapper on real graphs, of two representations, directed and undirected:
   that what is found is a trail or a circuit, and that it is found whenever
   there is one, by trying every walk; and they check the legacy
   Graph.Path.hierholzer in the same way, on the cases where it used to be
   wrong, too. *)

open Fungi
open Fungi_legacy
open Alcotest

(* Adj, Uadj, Arc, Uarc, Old and the graphs over them are in fixtures.ml *)
open Fixtures

module Eu   = Euler.Make (Adj)
module Ueu  = Euler.Make (Uadj)
module Areu = Euler.Make (Arc_view)
module Uaeu = Euler.Make (Uarc_view)

let walk = option (list int)

(* ** Trails, by brute force *)

(* the edges of the graph, each once: undirected, with the smaller end first *)
let edges ~directed (_, es) =
    let norm (u, v) = if directed || u <= v then (u, v) else (v, u) in
    List.sort_uniq compare (List.map norm es)

let rec steps = function
    | u :: (v :: _ as rest) -> (u, v) :: steps rest
    | _ -> []

(* [w] takes every edge once: a graph with no edges has the trail [] *)
let is_trail ~directed x w =
    let norm (u, v) = if directed || u <= v then (u, v) else (v, u) in
    match w with
    | [] -> edges ~directed x = []
    | [ _ ] -> false
    | _ -> List.sort compare (List.map norm (steps w)) = edges ~directed x

let is_circuit ~directed x w =
    is_trail ~directed x w && (w = [] || List.hd w = List.nth w (List.length w - 1))

(* whether there is a trail (or a circuit), trying every walk *)
let exists_trail ~directed ~closed x =
    let es = edges ~directed x in
    let rec go start u left =
        match left with
        | [] -> (not closed) || u = start
        | _ ->
            List.exists (fun e ->
                match (if fst e = u then Some (snd e)
                       else if not directed && snd e = u then Some (fst e) else None) with
                | None -> false
                | Some v -> go start v (List.filter (( <> ) e) left)) left
    in
    es = [] || List.exists (fun (a, b) -> go a a es || ((not directed) && go b b es)) es

(* ** The worked examples *)

(* the example of euler.mli *)
module Town  = Ordgraph.Make_undirected (String)
module Walks = Euler.Make (Town)

let town () =
    let g = Town.(empty |> add_vertex "inn" |> add_vertex "mill"
                  |> add_vertex "well" |> add_vertex "gate"
                  |> add_edge "inn" "mill" |> add_edge "mill" "well"
                  |> add_edge "well" "inn" |> add_edge "well" "gate") in
    let strings = option (list string) in
    check strings "trail" (Some [ "gate"; "well"; "inn"; "mill"; "well" ]) (Walks.trail g);
    check strings "no circuit" None (Walks.circuit g)

(* the example of README.md *)
module Readme = Ordgraph.Make_ord (String)
module Rwalks = Euler.Make (Readme)

let readme () =
    let g = Readme.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B") in
    let strings = option (list string) in
    check strings "trail" (Some [ "A"; "B" ]) (Rwalks.trail g);
    check strings "no circuit" None (Rwalks.circuit g);
    check strings "a circuit, both ways" (Some [ "A"; "B"; "A" ]) (Rwalks.circuit (Readme.add_edge "B" "A" g))

let examples () =
    check walk "no edges" (Some []) (Eu.trail (adj (3, [])));
    check walk "no vertices" (Some []) (Eu.circuit Adj.empty);
    check walk "a path" (Some [ 0; 1; 2 ]) (Eu.trail (adj (3, [ (0, 1); (1, 2) ])));
    check walk "a path is no circuit" None (Eu.circuit (adj (3, [ (0, 1); (1, 2) ])));
    check walk "a cycle" (Some [ 0; 1; 2; 0 ]) (Eu.circuit (adj (3, [ (0, 1); (1, 2); (2, 0) ])));
    check walk "the start, where more leave" (Some [ 1; 2; 0 ]) (Eu.trail (adj (3, [ (1, 2); (2, 0) ])));
    check walk "a loop" (Some [ 0; 0 ]) (Eu.circuit (adj (1, [ (0, 0) ])));
    check walk "two separate cycles" None (Eu.trail (adj (4, [ (0, 1); (1, 0); (2, 3); (3, 2) ])));
    check walk "a vertex with no edges is left out" (Some [ 1; 2; 1 ])
        (Eu.trail (adj (3, [ (1, 2); (2, 1) ])));
    check walk "two leave 0" None (Eu.trail (adj (3, [ (0, 1); (0, 2) ])));
    check walk "the directed diamond" None (Eu.trail (adj diamond));
    check walk "undirected: a path" (Some [ 0; 1; 2 ]) (Ueu.trail (uadj (3, [ (0, 1); (1, 2) ])));
    check walk "undirected: the diamond" (Some [ 0; 1; 3; 2; 0 ]) (Ueu.circuit (uadj diamond));
    check walk "undirected: a star" None (Ueu.trail (uadj (4, [ (0, 1); (0, 2); (0, 3) ])));
    check walk "undirected: a loop is one edge" (Some [ 0; 0; 1 ])
        (Ueu.trail (uadj (2, [ (0, 0); (0, 1) ])))

(* Graph.Path.hierholzer, on the graphs where it used to be wrong *)
let legacy () =
    let two_cycles = (4, [ (0, 1); (1, 0); (2, 3); (3, 2) ]) in
    check walk "legacy: two separate cycles, no trail" None (Old.Path.hierholzer (old two_cycles));
    let lonely = (3, [ (1, 2); (2, 1) ]) in
    check walk "legacy: starts on an edge" (Some [ 1; 2; 1 ]) (Old.Path.hierholzer (old lonely));
    check walk "legacy: no edges" (Some []) (Old.Path.hierholzer (old (3, [])));
    check walk "legacy: no vertices" (Some []) (Old.Path.hierholzer Old.empty);
    let path = (3, [ (0, 1); (1, 2) ]) in
    check walk "legacy, undirected: each edge once" (Some [ 0; 1; 2 ])
        (Old.Path.hierholzer ~endpoints:Old.undeulpath (uold path));
    check walk "legacy, undirected: the same with the flag" (Some [ 0; 1; 2 ])
        (Old.Path.hierholzer ~undirected:true (uold path));
    check walk "legacy, undirected: each edge stored one way" (Some [ 0; 1; 2 ])
        (Old.Path.hierholzer ~undirected:true (old path));
    check walk "legacy, undirected: a star" None
        (Old.Path.hierholzer ~undirected:true (uold (4, [ (0, 1); (0, 2); (0, 3) ])));
    check (option (triple int int int)) "legacy: the two odd vertices" (Some (0, 2, 3))
        (Old.undeulpath (uold path));
    check (option (triple int int int)) "legacy: no circuit where the start is unbalanced" None
        (Old.direulpath (old (3, [ (0, 1); (0, 2) ])))

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d->%d" u v) es))

(* small enough to try every walk; many have a trail, as most edges come in
   cycles *)
let graph = QCheck.make ~print QCheck.Gen.(
    int_range 1 6 >>= fun n ->
    let edge = pair (int_bound (n - 1)) (int_bound (n - 1)) in
    let cycle = list_size (int_range 1 4) (int_bound (n - 1)) >|= fun vs ->
        steps (vs @ [ List.hd vs ]) in
    list_size (int_bound 3) (oneof_weighted [ (1, edge >|= fun e -> [ e ]); (2, cycle) ]) >|= fun ess ->
    (n, List.concat ess))

let prop name gen f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:500 ~name gen f)

(* a trail, if and only if there is one *)
let right ~directed ~closed found x =
    let ok = if closed then is_circuit else is_trail in
    match found with
    | Some w -> ok ~directed x w
    | None -> not (exists_trail ~directed ~closed x)

let trail x = right ~directed:true ~closed:false (Eu.trail (adj x)) x
let circuit x = right ~directed:true ~closed:true (Eu.circuit (adj x)) x
let utrail x = right ~directed:false ~closed:false (Ueu.trail (uadj x)) x
let ucircuit x = right ~directed:false ~closed:true (Ueu.circuit (uadj x)) x

(* a circuit, if there is one, is the trail that is found *)
let circuit_is_trail x =
    match Eu.circuit (adj x), Ueu.circuit (uadj x) with
    | Some c, Some u -> Eu.trail (adj x) = Some c && Ueu.trail (uadj x) = Some u
    | Some c, None -> Eu.trail (adj x) = Some c
    | None, Some u -> Ueu.trail (uadj x) = Some u
    | None, None -> true

(* another representation: a trail when there is one, too; the successors may
   come in another order, and so the trail *)
let other_representation x =
    right ~directed:true ~closed:false (Areu.trail (arc x)) x
    && right ~directed:false ~closed:false (Uaeu.trail (uarc x)) x
    && right ~directed:true ~closed:true (Areu.circuit (arc x)) x
    && right ~directed:false ~closed:true (Uaeu.circuit (uarc x)) x

(* the legacy algorithm: a trail, if and only if there is one, directed and
   undirected, with the edges stored both ways or one way *)
let legacy_trail x = right ~directed:true ~closed:false (Old.Path.hierholzer (old x)) x
let legacy_utrail x =
    right ~directed:false ~closed:false (Old.Path.hierholzer ~undirected:true (uold x)) x
    && right ~directed:false ~closed:false (Old.Path.hierholzer ~endpoints:Old.undeulpath (uold x)) x
let legacy_one_way x =
    (* stored one way, an edge and its reverse are two edges between the same
       vertices, which an undirected graph does not have *)
    let (n, es) = x in
    let es = List.filter (fun (u, v) -> not (List.mem (v, u) es) || u <= v) es in
    right ~directed:false ~closed:false (Old.Path.hierholzer ~undirected:true (old (n, es))) (n, es)

let () =
    run "Euler" [
        "examples", [
            test_case "euler.mli" `Quick town;
            test_case "README" `Quick readme;
            test_case "small graphs" `Quick examples;
            test_case "against Graph.Path.hierholzer" `Quick legacy;
        ];
        "properties", [
            prop "a trail, if and only if there is one" graph trail;
            prop "a circuit, if and only if there is one" graph circuit;
            prop "undirected, a trail" graph utrail;
            prop "undirected, a circuit" graph ucircuit;
            prop "a circuit is the trail found" graph circuit_is_trail;
            prop "arc lists, a trail too" graph other_representation;
            prop "Graph.Path.hierholzer: a trail, if and only if there is one" graph legacy_trail;
            prop "Graph.Path.hierholzer, undirected" graph legacy_utrail;
            prop "Graph.Path.hierholzer, undirected, stored one way" graph legacy_one_way;
        ];
    ]
