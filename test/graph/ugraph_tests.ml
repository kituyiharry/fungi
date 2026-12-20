(* Ugraph.Make and Ugraph.MakeOrd: the undirected graph over each directed
   one. Each must agree with a naive model, written here, on the same random
   operations; MakeOrd must list each edge from its smaller end. *)

open Fungi
open Alcotest

module G = Ordgraph.Make_undirected (String)

let strings = list string

(* triangle a-b-c, with c-b given in the other direction *)
let abc = G.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
             |> add_edge "a" "b" |> add_weight 5 "c" "b" |> add_weight 7 "a" "c")

let both_ways () =
    check bool "a-b" true (G.has_edge abc "a" "b");
    check bool "b-a" true (G.has_edge abc "b" "a");
    check (option int) "weight b-c" (Some 5) (G.weight_of abc "b" "c");
    check (option int) "weight c-b" (Some 5) (G.weight_of abc "c" "b");
    check (option int) "unweighted" None     (G.weight_of abc "a" "b");
    check strings "neighbours" [ "a"; "c" ] (G.neighbours_of abc "b");
    check strings "of a missing vertex" [] (G.neighbours_of abc "z")

let listed_once () =
    check (list (pair string string)) "edges"
        [ ("a", "b"); ("a", "c"); ("b", "c") ] (G.edges_of abc);
    check (list (pair (pair string string) int)) "weighted edges"
        [ (("a", "c"), 7); (("b", "c"), 5) ] (G.wedges_of abc);
    let loop = G.add_edge "a" "a" abc in
    check int "a loop is one edge" 4 (List.length (G.edges_of loop))

let removal () =
    let g = G.remove_edge "c" "a" abc in
    check bool "a-c"  false (G.has_edge g "a" "c");
    check bool "c-a"  false (G.has_edge g "c" "a");
    check (option int) "no weight" None (G.weight_of g "a" "c");
    check strings "vertices stay" [ "a"; "b"; "c" ] (G.vertices_of g);
    let g = G.remove_vertex "b" abc in
    check (list (pair string string)) "edges without b" [ ("a", "c") ] (G.edges_of g)

(* the directed graph underneath has both arcs *)
let directed () =
    let module D = Ordgraph.Make_ord (String) in
    let d = G.to_directed abc in
    check int "arcs" 6 (List.length (D.edges_of d));
    check strings "preds = succs" (D.preds_of d "c") (D.succs_of d "c")

(* ---- against a naive model ---- *)

(* the vertices, and each edge under both orders of its ends *)
module Naive = struct
    module V = Set.Make (Int)
    module E = Map.Make (struct type t = int * int let compare = compare end)
    type t = { vs : V.t; es : int option E.t }

    let empty = { vs = V.empty; es = E.empty }
    let both f u v es = f (u, v) (f (v, u) es)
    let joins g u v = V.mem u g.vs && V.mem v g.vs
    let weight g u v = Option.join (E.find_opt (u, v) g.es)
    let add g w u v =
        if joins g u v then { g with es = both (fun e -> E.add e w) u v g.es } else g
end

type op =
    | Vertex of int
    | Edge   of int * int
    | Weight of int * int * int
    | Remove of int
    | Remove_edge of int * int

let naive = List.fold_left (fun (g : Naive.t) -> function
    | Vertex v         -> { g with vs = Naive.V.add v g.vs }
    | Edge (u, v)      -> Naive.add g (Naive.weight g u v) u v
    | Weight (w, u, v) -> Naive.add g (Some w) u v
    | Remove x         ->
        { vs = Naive.V.remove x g.vs;
          es = Naive.E.filter (fun (u, v) _ -> u <> x && v <> x) g.es }
    | Remove_edge (u, v) -> { g with es = Naive.both Naive.E.remove u v g.es }) Naive.empty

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

let agrees_on ?(ordered = false) name (module G : Graphmatrix.UndirectedSig with type elt = int) =
    let build = List.fold_left (fun g -> function
        | Vertex v           -> G.add_vertex v g
        | Edge (u, v)        -> G.add_edge u v g
        | Weight (w, u, v)   -> G.add_weight w u v g
        | Remove v           -> G.remove_vertex v g
        | Remove_edge (u, v) -> G.remove_edge u v g) G.empty in
    let sorted l = List.sort compare l in
    let ends (u, v) = (min u v, max u v) in
    let vs = List.init 8 Fun.id in
    QCheck.Test.make ~count:1000 ~name arb_ops (fun ops ->
        let g = build ops and n = naive ops in
        let once = Naive.E.filter (fun (u, v) _ -> u <= v) n.es |> Naive.E.bindings in
        sorted (G.vertices_of g) = Naive.V.elements n.vs
        && sorted (List.map ends (G.edges_of g)) = List.map fst once
        && (not ordered || List.for_all (fun (u, v) -> u <= v) (G.edges_of g))
        && sorted (List.map (fun (e, w) -> (ends e, w)) (G.wedges_of g))
           = List.filter_map (fun (e, w) -> Option.map (fun w -> (e, w)) w) once
        && List.for_all (fun u ->
            G.has_vertex g u = Naive.V.mem u n.vs
            && sorted (G.neighbours_of g u)
               = List.filter (fun v -> Naive.E.mem (u, v) n.es) vs
            && List.for_all (fun v ->
                G.has_edge g u v = Naive.E.mem (u, v) n.es
                && G.weight_of g u v = Naive.weight n u v) vs) vs)

let agrees name (module D : Ugraph.DirectedSig with type elt = int) =
    agrees_on name (module Ugraph.Make (D))

let agrees_ord name (module D : Ugraph.DirectedSig with type elt = int) =
    agrees_on ~ordered:true name (module Ugraph.MakeOrd (D) (Ordgraph.Leb (Int)))

let () =
    Alcotest.run "Ugraph" [
        ("strings", [
            test_case "both ways"   `Quick both_ways;
            test_case "listed once" `Quick listed_once;
            test_case "removal"     `Quick removal;
            test_case "to_directed" `Quick directed;
        ]);
        ("agrees with a naive model", List.map QCheck_alcotest.to_alcotest [
            agrees "over Adjgraph" (module Adjgraph.Make (Set.Make (Int)) (Map.Make (Int)));
            agrees "over Ordgraph" (module Ordgraph.Make_ord (Int));
            agrees "over Arcgraph" (module Arcgraph.Make (Int));
            agrees_ord "ordered, over Ordgraph" (module Ordgraph.Make_ord (Int));
            agrees_ord "ordered, over Arcgraph" (module Arcgraph.Make (Int));
            agrees_on ~ordered:true "Ordgraph.Make_undirected" (module Ordgraph.Make_undirected (Int));
        ]);
    ]
