(* Scc: strongly connected components. The proofs are in
   rocq-fungi/src/theory/algo/scc; these tests check the extracted code and the
   wrapper on real graphs, of two representations, directed and undirected,
   against the definition: two vertices are in one component exactly when each
   reaches the other, found here by brute force. They check the order, the
   numbers and the condensation too, and the legacy Graph.Scc against the
   same. *)

open Fungi
open Fungi_legacy
open Alcotest

(* Adj, Uadj, Arc, Uarc, Old and the graphs over them are in fixtures.ml *)
open Fixtures

module C  = Scc.Make (Adj)
module Uc = Scc.Make (Uadj)
module Ac = Scc.Make (Arc_view)

(* ** By brute force *)

(* [reach.(u).(v)]: whether [v] can be reached from [u], by Warshall's
   algorithm, with each vertex reaching itself *)
let reach ~directed (n, es) =
    let r = Array.init n (fun i -> Array.init n (fun j -> i = j)) in
    List.iter (fun (u, v) -> r.(u).(v) <- true; if not directed then r.(v).(u) <- true) es;
    for k = 0 to n - 1 do
        for i = 0 to n - 1 do
            if r.(i).(k) then for j = 0 to n - 1 do if r.(k).(j) then r.(i).(j) <- true done
        done
    done;
    r

(* the components, each sorted, sorted: to compare two answers *)
let normal cs = List.sort compare (List.map (List.sort compare) cs)

let position cs v =
    let rec go i = function
        | [] -> None
        | c :: rest -> if List.mem v c then Some i else go (i + 1) rest in
    go 0 cs

(* [cs] are the components of the graph: each vertex once, none empty, the
   same component exactly when each reaches the other, and edges forward *)
let are_components ~directed ((n, es) as x) cs =
    let r = reach ~directed x in
    let pos v = Option.get (position cs v) in
    List.for_all (fun c -> c <> []) cs
    && List.sort compare (List.concat cs) = List.init n Fun.id
    && List.for_all (fun u -> List.for_all (fun v ->
           (pos u = pos v) = (r.(u).(v) && r.(v).(u))) (List.init n Fun.id)) (List.init n Fun.id)
    && List.for_all (fun (u, v) -> pos u <= pos v) es

(* the numbers, members and condensation agree with the list *)
let numbers_right (type t) (module S : Scc.S with type elt = int and type t = t) ~directed (n, es) (t : t) =
    let cs = S.components t in
    let edges = if directed then es else es @ List.map (fun (u, v) -> (v, u)) es in
    S.count t = List.length cs
    && List.for_all (fun v -> S.component t v = position cs v) (List.init (n + 2) Fun.id)
    && List.for_all (fun i -> S.members t i = List.nth cs i) (List.init (List.length cs) Fun.id)
    && List.for_all (fun u -> List.for_all (fun v ->
           S.same t u v = (position cs u = position cs v)) (List.init n Fun.id)) (List.init n Fun.id)
    && S.condensation t
       = List.sort_uniq compare (List.filter_map (fun (u, v) ->
             let i = Option.get (position cs u) and j = Option.get (position cs v) in
             if i <> j then Some (i, j) else None) edges)

(* ** Examples *)

module Net = Ordgraph.Make_ord (String)
module Sn  = Scc.Make (Net)

(* the example in scc.mli *)
let doc () =
    let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                 |> add_vertex "d" |> add_edge "a" "b" |> add_edge "b" "a"
                 |> add_edge "b" "c" |> add_edge "c" "d" |> add_edge "d" "c") in
    let t = Sn.tarjan g in
    check (list (list string)) "components" [ [ "a"; "b" ]; [ "c"; "d" ] ] (normal (Sn.components t));
    check (list (list string)) "components, in order" [ [ "a"; "b" ]; [ "c"; "d" ] ]
        (List.map (List.sort compare) (Sn.components t));
    check (option int) "component" (Some 1) (Sn.component t "d");
    check bool "same" false (Sn.same t "a" "c");
    check (list (pair int int)) "condensation" [ (0, 1) ] (Sn.condensation t);
    check (list (list string)) "kosaraju" [ [ "a"; "b" ]; [ "c"; "d" ] ]
        (List.map (List.sort compare) (Sn.components (Sn.kosaraju g)))

let examples () =
    let both x =
        let t = C.tarjan (adj x) and k = C.kosaraju (adj x) in
        (C.components t, C.components k) in
    let ints = list (list int) in
    let t, k = both (0, []) in
    check ints "no vertices: tarjan" [] t;
    check ints "no vertices: kosaraju" [] k;
    let t, k = both (3, []) in
    check ints "no edges: one each" [ [ 0 ]; [ 1 ]; [ 2 ] ] (normal t);
    check ints "no edges: kosaraju" [ [ 0 ]; [ 1 ]; [ 2 ] ] (normal k);
    let t, k = both (3, [ (0, 1); (1, 2); (2, 0) ]) in
    check ints "a cycle: one" [ [ 0; 1; 2 ] ] (normal t);
    check ints "a cycle: kosaraju" [ [ 0; 1; 2 ] ] (normal k);
    let t, _ = both diamond in
    check ints "a DAG: in its order" [ [ 0 ]; [ 1 ]; [ 2 ]; [ 3 ] ] (normal t);
    check bool "a DAG: 0 first, 3 last" true (List.hd t = [ 0 ] && List.nth t 3 = [ 3 ]);
    let t, k = both (2, [ (0, 0); (1, 1) ]) in
    check ints "loops" [ [ 0 ]; [ 1 ] ] (normal t);
    check ints "loops: kosaraju" [ [ 0 ]; [ 1 ] ] (normal k);
    (* two cycles, one into the other *)
    let x = (6, [ (3, 4); (4, 5); (5, 3); (0, 1); (1, 2); (2, 0); (2, 3) ]) in
    let t, k = both x in
    check ints "two cycles, in order" [ [ 0; 1; 2 ]; [ 3; 4; 5 ] ] (List.map (List.sort compare) t);
    check ints "two cycles, in order: kosaraju" [ [ 0; 1; 2 ]; [ 3; 4; 5 ] ] (List.map (List.sort compare) k);
    check (list (pair int int)) "condensation" [ (0, 1) ] (C.condensation (C.tarjan (adj x)));
    check_raises "members: no such component" (Invalid_argument "Scc.members: no such component")
        (fun () -> ignore (C.members (C.tarjan (adj x)) 2))

let undirected () =
    let ints = list (list int) in
    let x = (5, [ (0, 1); (1, 2); (3, 4) ]) in
    check ints "connected components" [ [ 0; 1; 2 ]; [ 3; 4 ] ] (normal (Uc.components (Uc.tarjan (uadj x))));
    check ints "connected components: kosaraju" [ [ 0; 1; 2 ]; [ 3; 4 ] ]
        (normal (Uc.components (Uc.kosaraju (uadj x))));
    check (list (pair int int)) "no condensation" [] (Uc.condensation (Uc.tarjan (uadj x)))

(* a path of many vertices: the search goes as deep *)
let long_path () =
    let n = 20_000 in
    let x = (n, List.init (n - 1) (fun i -> (i, i + 1)) @ [ (n - 1, 0) ]) in
    check int "one cycle: tarjan" 1 (C.count (C.tarjan (adj x)));
    check int "one cycle: kosaraju" 1 (C.count (C.kosaraju (adj x)));
    let y = (n, List.init (n - 1) (fun i -> (i, i + 1))) in
    check int "a path: tarjan" n (C.count (C.tarjan (adj y)));
    check int "a path: kosaraju" n (C.count (C.kosaraju (adj y)))

(* ** The legacy Graph.Scc *)

(* the components of a legacy solution, by their number *)
let legacy_components (s : Old.Scc.solution) =
    let groups = Old.Scc.SccTbl.fold (fun k v acc -> (k.Old.Scc.link, v) :: acc) s.sccs [] in
    let ids = List.sort_uniq compare (List.map fst groups) in
    List.map (fun i -> List.filter_map (fun (j, v) -> if i = j then Some v else None) groups) ids

let legacy () =
    let ints = list (list int) in
    let x = (6, [ (3, 4); (4, 5); (5, 3); (0, 1); (1, 2); (2, 0); (2, 3) ]) in
    check ints "tarjan" [ [ 0; 1; 2 ]; [ 3; 4; 5 ] ] (normal (legacy_components (Old.Scc.tarjan (old x))));
    check ints "kosaraju" [ [ 0; 1; 2 ]; [ 3; 4; 5 ] ] (normal (legacy_components (Old.Scc.kosaraju (old x))))

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d->%d" u v) es))

let graph = QCheck.make ~print QCheck.Gen.(
    int_range 1 9 >>= fun n ->
    list_size (int_bound (2 * n)) (pair (int_bound (n - 1)) (int_bound (n - 1))) >>= fun es ->
    return (n, es))

let prop name f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name graph f)

let tarjan_right x = are_components ~directed:true x (C.components (C.tarjan (adj x)))
let kosaraju_right x = are_components ~directed:true x (C.components (C.kosaraju (adj x)))
let numbers x =
    numbers_right (module C) ~directed:true x (C.tarjan (adj x))
    && numbers_right (module C) ~directed:true x (C.kosaraju (adj x))
let agree x = normal (C.components (C.tarjan (adj x))) = normal (C.components (C.kosaraju (adj x)))
let undirected_right x =
    are_components ~directed:false x (Uc.components (Uc.tarjan (uadj x)))
    && are_components ~directed:false x (Uc.components (Uc.kosaraju (uadj x)))
    && numbers_right (module Uc) ~directed:false x (Uc.tarjan (uadj x))
let arc_lists x =
    are_components ~directed:true x (Ac.components (Ac.tarjan (arc x)))
    && are_components ~directed:true x (Ac.components (Ac.kosaraju (arc x)))
let legacy_tarjan x = normal (legacy_components (Old.Scc.tarjan (old x))) = normal (C.components (C.tarjan (adj x)))
let legacy_kosaraju x = normal (legacy_components (Old.Scc.kosaraju (old x))) = normal (C.components (C.tarjan (adj x)))

let () =
    run "Scc" [
        "examples", [
            test_case "scc.mli" `Quick doc;
            test_case "small graphs" `Quick examples;
            test_case "undirected graphs" `Quick undirected;
            test_case "a long path" `Quick long_path;
            test_case "legacy Graph.Scc" `Quick legacy;
        ];
        "properties", [
            prop "tarjan: the components" tarjan_right;
            prop "kosaraju: the components" kosaraju_right;
            prop "numbers, members and condensation" numbers;
            prop "tarjan and kosaraju agree" agree;
            prop "undirected: connected components" undirected_right;
            prop "arc lists: the components" arc_lists;
            prop "legacy tarjan: the same components" legacy_tarjan;
            prop "legacy kosaraju: the same components" legacy_kosaraju;
        ];
    ]
