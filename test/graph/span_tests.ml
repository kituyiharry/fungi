(* Span: minimum spanning trees, by Kruskal's and Prim's algorithms. The proofs
   are in rocq-fungi/src/theory/algo/span; these tests check the extracted code
   and the wrapper on real graphs, against the least cost found by trying every
   set of edges, with the library's union-find and heap and with ones of our
   own. *)

open Fungi
open Fungi_legacy
open Alcotest

module Roads = Ordgraph.Make_undirected (Int)
module Arcs  = Ordgraph.Make_ord (Int)

module T  = Span.Make (Roads) (Int)
module D  = Span.Make (Arcs) (Int)
module Tf = Span.Make (Roads) (Float)

(* another graph, through View.With_weights *)
module Arc  = Arcgraph.Make (Int)
module Ad   = Span.Make (View.With_weights (View.Of_directed (Arc) (Int)) (Arc)) (Int)

(* a heap of our own: a sorted list *)
module List_heap (E : Fibheap.ElemSig) = struct
    type t = E.t list
    let empty = []
    let rec insert x = function
        | [] -> [x]
        | y :: h as l -> if E.leb x y then x :: l else y :: insert x h
    let find_min = function [] -> None | x :: _ -> Some x
    let delete_min = function [] -> None | x :: h -> Some (x, h)
    let elements h = h
end

module Int_vertex = struct type t = int let equal = Int.equal let compare = Int.compare end
module Uf = Disjoint.Make (Int_vertex) (Map.Make (Int)) (Parray)
module L  = Span.Make_with (Roads) (Int) (Uf) (List_heap)

let edges = list (pair (pair int int) int)

(* a graph with vertices [0 .. n - 1] and the weighted edges [es] *)
let roads (n, es) =
    let g = List.fold_left (fun g v -> Roads.add_vertex v g) Roads.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Roads.add_weight w u v g) g es

let arcs (n, es) =
    let g = List.fold_left (fun g v -> Arcs.add_vertex v g) Arcs.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Arcs.add_weight w u v g) g es

(* ** The reference answers, worked out without the algorithms *)

(* the classes of the vertices joined by [es], as an array of representatives *)
let classes n es =
    let p = Array.init n Fun.id in
    let rec find x = if p.(x) = x then x else find p.(x) in
    List.iter (fun ((u, v), _) -> let a = find u and b = find v in if a <> b then p.(a) <- b) es;
    Array.init n find

(* whether [es] has no cycle *)
let acyclic n es =
    let p = Array.init n Fun.id in
    let rec find x = if p.(x) = x then x else find p.(x) in
    List.for_all (fun ((u, v), _) ->
        let a = find u and b = find v in
        if a = b then false else (p.(a) <- b; true)) es

(* whether [f] joins the same vertices as [es] *)
let same_classes n es f =
    let c = classes n es and d = classes n f in
    List.for_all (fun u -> List.for_all (fun v -> (c.(u) = c.(v)) = (d.(u) = d.(v)))
                       (List.init n Fun.id)) (List.init n Fun.id)

let cost es = List.fold_left (fun c (_, w) -> c + w) 0 es

(* the least cost of a spanning forest of [es], trying every subset *)
let least n es =
    let es = Array.of_list es in
    let m = Array.length es in
    let best = ref max_int in
    for mask = 0 to (1 lsl m) - 1 do
        let f = List.filteri (fun i _ -> mask land (1 lsl i) <> 0) (Array.to_list es) in
        if acyclic n f && same_classes n (Array.to_list es) f then best := min !best (cost f)
    done;
    !best

let is_edge g ((u, v), w) = Roads.weight_of g u v = Some w

(* ** The worked examples *)

(* a - b - c - a, weighing 1, 2 and 3, as in span.mli, with vertices 0, 1, 2 *)
let triangle = roads (3, [ (0, 1, 1); (1, 2, 2); (2, 0, 3) ])

(* the square of Examples.v: 1 - 2 - 3 - 4 - 1, and the diagonal 1 - 3 *)
let square = roads (5, [ (1, 2, 2); (2, 3, 3); (3, 4, 5); (4, 1, 4); (1, 3, 1) ])

let examples () =
    check edges "kruskal, triangle" [ ((0, 1), 1); ((1, 2), 2) ] (T.kruskal triangle);
    check edges "prim, triangle" [ ((2, 1), 2); ((1, 0), 1) ] (T.prim triangle 2);
    check int "cost" 3 (T.cost (T.kruskal triangle));
    check (list int) "weights, square" [ 1; 2; 4 ] (List.map snd (T.kruskal square));
    check edges "prim, square" [ ((4, 1), 4); ((1, 3), 1); ((1, 2), 2) ] (T.prim square 4);
    (* 0 has no edges: a tree of its own, and Prim's from it is empty *)
    check edges "prim, alone" [] (T.prim square 0)

(* the example of the README, with strings and floats *)
module Sroads = Ordgraph.Make_undirected (String)
module St     = Span.Make (Sroads) (Float)

let readme () =
    let t = Sroads.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B"
                    |> add_vertex "C" |> add_weight 1. "B" "C" |> add_weight 5. "A" "C") in
    let sedges = list (pair (pair string string) (float 0.)) in
    check sedges "kruskal" [ (("B", "C"), 1.); (("B", "A"), 2.) ] (St.kruskal t);
    check sedges "prim" [ (("A", "B"), 2.); (("B", "C"), 1.) ] (St.prim t "A");
    check (float 0.) "cost" 3. (St.cost (St.kruskal t))

let edge_cases () =
    check edges "empty" [] (T.kruskal Roads.empty);
    check edges "not a vertex" [] (T.prim triangle 7);
    (* two parts: a forest of two trees *)
    let g = roads (5, [ (0, 1, 4); (1, 2, 1); (0, 2, 2); (3, 4, 9) ]) in
    check int "forest" 3 (List.length (T.kruskal g));
    check int "forest cost" 12 (T.cost (T.kruskal g));
    check int "prim, one part" 3 (T.cost (T.prim g 0));
    check int "prim, other part" 9 (T.cost (T.prim g 4));
    (* an edge with no weight is left out *)
    let g = Roads.add_edge 0 2 (roads (3, [ (0, 1, 1) ])) in
    check edges "unweighted" [ ((0, 1), 1) ] (T.kruskal g);
    (* a loop is never chosen *)
    check edges "loop" [ ((0, 1), 1) ] (T.kruskal (roads (2, [ (0, 0, 0); (0, 1, 1) ])));
    (* Float weights *)
    let g = List.fold_left (fun g (u, v, w) -> Roads.add_weight w u v g)
              (List.fold_left (fun g v -> Roads.add_vertex v g) Roads.empty [ 0; 1; 2 ])
              [ (0, 1, 0.5); (1, 2, 0.25); (0, 2, 1.0) ] in
    check (float 0.) "float" 0.75 (Tf.cost (Tf.kruskal g))

let directed () =
    (* Kruskal's takes the arcs as edges: of 0 -> 1 and 1 -> 0, the lighter *)
    let g = arcs (3, [ (0, 1, 5); (1, 0, 2); (1, 2, 3) ]) in
    check edges "kruskal" [ ((1, 0), 2); ((1, 2), 3) ] (D.kruskal g);
    check_raises "prim" (Invalid_argument "Span.prim: the graph is directed")
        (fun () -> ignore (D.prim g 0))

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v, w) -> Printf.sprintf "%d-%d:%d" u v w) es))

(* small enough to try every set of edges *)
let graph = QCheck.make ~print QCheck.Gen.(
    int_range 1 7 >>= fun n ->
    list_size (int_bound 10)
        (triple (int_bound (n - 1)) (int_bound (n - 1)) (int_range (-3) 9)) >>= fun es ->
    return (n, es))

let prop name f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:500 ~name graph f)

(* the edges of the graph, each once *)
let once g = Roads.wedges_of g

let kruskal_right (n, es) =
    let g = roads (n, es) in
    let t = T.kruskal g in
    List.for_all (is_edge g) t && acyclic n t && same_classes n (once g) t
    && T.cost t = least n (once g)

let prim_right (n, es) =
    let g = roads (n, es) in
    let c = classes n (once g) in
    List.for_all (fun s ->
        let t = T.prim g s in
        (* the edges of the part that [s] is in *)
        let part = List.filter (fun ((u, _), _) -> c.(u) = c.(s)) (once g) in
        let d = classes n t in
        List.for_all (is_edge g) t && acyclic n t
        && List.for_all (fun v -> (c.(v) = c.(s)) = (d.(v) = d.(s))) (List.init n Fun.id)
        && T.cost t = least n part) (List.init n Fun.id)

(* on a directed graph, Kruskal's is the forest of the undirected graph with
   the lighter of two opposite arcs *)
let directed_right (n, es) =
    let g = arcs (n, es) in
    let lighter u v = match Arcs.weight_of g u v, Arcs.weight_of g v u with
        | Some a, Some b -> min a b | Some a, None | None, Some a -> a | None, None -> assert false in
    let u = List.fold_left (fun h ((a, b), _) -> Roads.add_weight (lighter a b) a b h)
              (roads (n, [])) (Arcs.wedges_of g) in
    let t = D.kruskal g in
    List.for_all (fun ((a, b), w) -> Arcs.weight_of g a b = Some w) t
    && acyclic n t && D.cost t = T.cost (T.kruskal u)

(* the same on another graph, given its weights by View.With_weights *)
let with_weights (n, es) =
    let g = List.fold_left (fun g v -> Arc.add_vertex v g) Arc.empty (List.init n Fun.id) in
    let g = List.fold_left (fun g (u, v, w) -> Arc.add_weight w u v g) g es in
    Ad.cost (Ad.kruskal g) = D.cost (D.kruskal (arcs (n, es)))

(* the legacy Graph.Span, on a connected graph (its Kruskal's assumes that
   every vertex has an edge): the same costs, loops included. Its Prim's
   used to take a loop at the start vertex into the tree. *)
module Old      = Graph.MakeGraph (struct type t = int type edge = int let compare = Int.compare end)
module Old_span = Old.Span (Graph.Adapt (Int))

let connected (n, es) = (n, List.init (n - 1) (fun i -> (i, i + 1, 5)) @ es)

let legacy x =
    let n, es = connected x in
    let g = roads (n, es) in
    let o = List.fold_left (fun g (u, v, w) -> Old.add_weight2 w u v g)
              (List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id)) es in
    Old_span.cost (Old_span.kruskal o) = T.cost (T.kruskal g)
    && Old_span.cost (Old_span.prim 0 o) = T.cost (T.prim g 0)

(* the legacy Prim's used to visit a vertex again each time it took out an
   edge to it, pushing its edges again, so that its heap grew without bound:
   on a complete graph of 30 vertices, it did not finish *)
let legacy_prim_ends () =
    let n = 30 in
    let es = List.concat_map (fun u -> List.init n (fun v -> (u, v, (u * 7 + v * 13) mod 17))) (List.init n Fun.id) in
    let _, es = connected (n, es) in
    let g = roads (n, es) in
    let o = List.fold_left (fun g (u, v, w) -> Old.add_weight2 w u v g)
              (List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id)) es in
    check int "cost" (T.cost (T.prim g 0)) (Old_span.cost (Old_span.prim 0 o))

(* the same costs with a heap of our own *)
let own_heap (n, es) =
    let g = roads (n, es) in
    L.cost (L.kruskal g) = T.cost (T.kruskal g)
    && List.for_all (fun s -> L.cost (L.prim g s) = T.cost (T.prim g s)) (List.init n Fun.id)

let () =
    run "Span" [
        "examples", [
            test_case "worked examples" `Quick examples;
            test_case "README" `Quick readme;
            test_case "edge cases" `Quick edge_cases;
            test_case "directed graphs" `Quick directed;
            test_case "the legacy Prim's ends" `Quick legacy_prim_ends;
        ];
        "properties", [
            prop "Kruskal's is a minimum spanning forest" kruskal_right;
            prop "Prim's is a minimum spanning tree of its part" prim_right;
            prop "Kruskal's on a directed graph" directed_right;
            prop "a heap of our own" own_heap;
            prop "View.With_weights" with_weights;
            prop "the legacy Graph.Span" legacy;
        ];
    ]
