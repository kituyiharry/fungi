(* Clique: maximal cliques. The proofs are in rocq-fungi/src/theory/algo/clique;
   these tests check the extracted code and the wrapper on real graphs, of two
   representations: that each maximal clique is listed once, found by trying
   every set of vertices, that the pivot changes nothing in what is found, and
   that the cliques are those of the legacy Graph.Cluster. *)

open Fungi
open Fungi_legacy
open Alcotest

(* Adj, Uadj, Arc, Old and the graphs over them are in fixtures.ml *)
open Fixtures

module Cl   = Clique.Make (Adj)
module Ucl  = Clique.Make (Uadj)
module Arcl = Clique.Make (Arc_view)

let cliques = list (list int)

(* the cliques as sets: each sorted, and the list of them sorted *)
let canon cs = List.sort compare (List.map (List.sort compare) cs)

(* ** The worked examples *)

(* the example of clique.mli *)
module Net    = Ordgraph.Make_undirected (String)
module Groups = Clique.Make (Net)

let net () =
    let g = Net.(empty |> add_vertex "ann" |> add_vertex "bob"
                 |> add_vertex "cy" |> add_vertex "dee"
                 |> add_edge "ann" "bob" |> add_edge "bob" "cy"
                 |> add_edge "ann" "cy" |> add_edge "cy" "dee") in
    let strings = list (list string) in
    check strings "cliques" [ [ "dee"; "cy" ]; [ "cy"; "bob"; "ann" ] ] (Groups.cliques g);
    check strings "with the pivot, the same sets"
        (List.map (List.sort compare) (Groups.cliques g) |> List.sort compare)
        (List.map (List.sort compare) (Groups.cliques_pivot g) |> List.sort compare)

(* the example of README.md: a directed graph, with an edge one way, then both *)
module Readme  = Ordgraph.Make_ord (String)
module Rgroups = Clique.Make (Readme)

let readme () =
    let g = Readme.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B") in
    let strings = list (list string) in
    check strings "one way" [ [ "B" ]; [ "A" ] ] (Rgroups.cliques g);
    check strings "both ways" [ [ "B"; "A" ] ] (Rgroups.cliques (Readme.add_edge "B" "A" g))

let examples () =
    (* the undirected diamond with the edge 1 - 2 across it: two triangles *)
    let chorded = (4, [ (0, 1); (0, 2); (1, 3); (2, 3); (1, 2) ]) in
    check cliques "two triangles" [ [ 0; 1; 2 ]; [ 1; 2; 3 ] ] (canon (Ucl.cliques (uadj chorded)));
    check cliques "with the pivot" [ [ 0; 1; 2 ]; [ 1; 2; 3 ] ]
        (canon (Ucl.cliques_pivot (uadj chorded)));
    check cliques "no vertices: the empty clique" [ [] ] (Cl.cliques Adj.empty);
    check cliques "no edges: each vertex alone" [ [ 0 ]; [ 1 ]; [ 2 ] ] (canon (Cl.cliques (adj (3, []))));
    check cliques "a loop does not count" [ [ 0 ]; [ 1 ] ] (canon (Cl.cliques (adj (2, [ (1, 1) ]))));
    check cliques "an edge one way does not count" [ [ 0 ]; [ 1 ] ]
        (canon (Cl.cliques (adj (2, [ (0, 1) ]))));
    check cliques "both ways does" [ [ 0; 1 ] ] (canon (Cl.cliques (adj (2, [ (0, 1); (1, 0) ]))))

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d->%d" u v) es))

let graph = QCheck.make ~print QCheck.Gen.(
    int_range 1 9 >>= fun n ->
    list_size (int_bound (3 * n)) (pair (int_bound (n - 1)) (int_bound (n - 1))) >>= fun es ->
    return (n, es))

let prop name gen f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:500 ~name gen f)

(* adjacent: two vertices, each with an edge to the other *)
let adjacent (_, es) u v = u <> v && List.mem (u, v) es && List.mem (v, u) es

(* undirected, an edge either way is both *)
let uadjacent (_, es) u v = u <> v && (List.mem (u, v) es || List.mem (v, u) es)

(* every maximal clique, from every set of vertices *)
let maximal_cliques adj (n, es) =
    let vs = List.init n Fun.id in
    let rec subsets = function
        | [] -> [ [] ]
        | v :: rest -> let s = subsets rest in s @ List.map (fun c -> v :: c) s in
    let clique c = List.for_all (fun u -> List.for_all (fun v -> u = v || adj (n, es) u v) c) c in
    let maximal c =
        clique c
        && List.for_all (fun w -> List.mem w c || not (List.for_all (fun y -> adj (n, es) y w) c)) vs in
    canon (List.filter maximal (subsets vs))

let each_once x = canon (Cl.cliques (adj x)) = maximal_cliques adjacent x
let each_once_pivot x = canon (Cl.cliques_pivot (adj x)) = maximal_cliques adjacent x
let undirected x = canon (Ucl.cliques (uadj x)) = maximal_cliques uadjacent x
let undirected_pivot x = canon (Ucl.cliques_pivot (uadj x)) = maximal_cliques uadjacent x

(* each clique lists its vertices once *)
let no_repeats x =
    List.for_all (fun c -> List.length (List.sort_uniq compare c) = List.length c)
        (Cl.cliques (adj x) @ Cl.cliques_pivot (adj x))

let legacy_sets cs = canon (List.map Old.AdjSet.to_list cs)

(* the legacy cliques, with and without its pivot *)
let as_legacy x =
    let c = canon (Cl.cliques (adj x)) in
    c = legacy_sets (Old.Cluster.bronkerbosch (old x))
    && c = legacy_sets (Old.Cluster.bronkerbosch2 (old x))

let as_legacy_undirected x =
    let c = canon (Ucl.cliques (uadj x)) in
    c = legacy_sets (Old.Cluster.bronkerbosch (uold x))
    && c = legacy_sets (Old.Cluster.bronkerbosch2 (uold x))

(* another representation: the same cliques *)
let other_representation x = canon (Arcl.cliques (arc x)) = canon (Cl.cliques (adj x))

let () =
    run "Clique" [
        "examples", [
            test_case "clique.mli" `Quick net;
            test_case "README" `Quick readme;
            test_case "small graphs" `Quick examples;
        ];
        "properties", [
            prop "each maximal clique once" graph each_once;
            prop "each maximal clique once, with the pivot" graph each_once_pivot;
            prop "undirected" graph undirected;
            prop "undirected, with the pivot" graph undirected_pivot;
            prop "no vertex twice in a clique" graph no_repeats;
            prop "the cliques of Graph.Cluster" graph as_legacy;
            prop "the cliques of Graph.Cluster, undirected" graph as_legacy_undirected;
            prop "arc lists, the same cliques" graph other_representation;
        ];
    ]
