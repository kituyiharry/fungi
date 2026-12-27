(* Shortest: shortest paths from a vertex, by Dijkstra's algorithm and
   Bellman-Ford, and between every two vertices, by Floyd-Warshall and
   Johnson's algorithm (Shortest.All). The proofs are in
   rocq-fungi/src/theory/algo/path; these tests check the extracted code and the
   wrapper on real graphs, directed and undirected, against the answers found by
   trying every simple path and every simple closed walk, with the library's
   heap and with one of our own; and they check the legacy Graph's shortest
   paths against them. *)

open Fungi
open Fungi_legacy
open Alcotest

module Arcs  = Ordgraph.Make_ord (Int)
module Roads = Ordgraph.Make_undirected (Int)

module D = Shortest.Make (Arcs) (Int)
module U = Shortest.Make (Roads) (Int)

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

module L = Shortest.Make_with (Arcs) (Int) (List_heap)

module A  = Shortest.All.Make (Arcs) (Int)
module AU = Shortest.All.Make (Roads) (Int)
module AL = Shortest.All.Make_with (Arcs) (Int) (List_heap)

(* a graph with vertices [0 .. n - 1] and the weighted edges [es]; a later
   weight on the same edge replaces an earlier one *)
let arcs (n, es) =
    let g = List.fold_left (fun g v -> Arcs.add_vertex v g) Arcs.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Arcs.add_weight w u v g) g es

let roads (n, es) =
    let g = List.fold_left (fun g v -> Roads.add_vertex v g) Roads.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Roads.add_weight w u v g) g es

(* ** The reference answers, worked out without the algorithms *)

(* [n] vertices and the weights [wt] of the edges *)
type ref_graph = { n : int; wt : int -> int -> int option }

let succs r u = List.filter (fun v -> r.wt u v <> None) (List.init r.n Fun.id)

(* the cost of the walk [p], if it is one *)
let rec cost r = function
    | u :: (v :: _ as rest) ->
        (match r.wt u v, cost r rest with Some w, Some c -> Some (w + c) | _ -> None)
    | _ -> Some 0

(* every simple path from [s], as its vertices, [s] first *)
let simple_paths r s =
    let rec go p u acc =
        let acc = List.rev (u :: p) :: acc in
        List.fold_left (fun acc v -> if List.mem v (u :: p) then acc else go (u :: p) v acc)
            acc (succs r u)
    in
    go [] s []

let reachable r s = List.sort_uniq compare (List.map (fun p -> List.nth p (List.length p - 1)) (simple_paths r s))

(* the least (cost, edges) of a simple path from [s] to [t] *)
let best r s t =
    List.fold_left (fun b p ->
        if List.nth p (List.length p - 1) <> t then b
        else match cost r p with
            | None -> b
            | Some c -> let x = (c, List.length p - 1) in
                        (match b with Some y when compare y x <= 0 -> b | _ -> Some x))
        None (simple_paths r s)

(* whether a closed walk of negative cost through a vertex that [s] reaches:
   one of the simple ones is, if any is *)
let negative_cycle r s =
    List.exists (fun x ->
        List.exists (fun v ->
            (* the simple paths from [v] back to [x], then the edge [x -> v] *)
            List.exists (fun p ->
                List.nth p (List.length p - 1) = x
                && (match r.wt x v, cost r p with Some w, Some c -> w + c < 0 | _ -> false))
                (simple_paths r v))
            (succs r x))
        (reachable r s)

let ref_arcs g = { n = List.length (Arcs.vertices_of g); wt = Arcs.weight_of g }
let ref_roads g = { n = List.length (Roads.vertices_of g); wt = Roads.weight_of g }

(* ** What a tree must be *)

(* every vertex: its distance is the least cost, its path a walk from [s] to
   it of that cost, with the fewest edges of such walks *)
let tree_right r s ~distance ~path ~source t =
    source t = s
    && List.for_all (fun v ->
        match best r s v, path t v, distance t v with
        | None, None, None -> true
        | Some (c, k), Some p, Some d ->
            d = c && List.hd p = s && List.nth p (List.length p - 1) = v
            && cost r p = Some c && List.length p - 1 = k
        | _ -> false) (List.init r.n Fun.id)

(* a closed walk of negative cost, from a vertex that [s] reaches *)
let cycle_right r s c =
    c <> [] && List.hd c = List.nth c (List.length c - 1) && List.length c >= 2
    && List.mem (List.hd c) (reachable r s)
    && (match cost r c with Some x -> x < 0 | None -> false)

let d_bf_right g s =
    let r = ref_arcs g in
    match D.bellman_ford g s with
    | Ok t -> (not (negative_cycle r s)) && tree_right r s ~distance:D.distance ~path:D.path ~source:D.source t
    | Error (D.Negative_cycle c) -> negative_cycle r s && cycle_right r s c
    | Error (D.Negative_edge _) -> false

let u_bf_right g s =
    let r = ref_roads g in
    match U.bellman_ford g s with
    | Ok t -> (not (negative_cycle r s)) && tree_right r s ~distance:U.distance ~path:U.path ~source:U.source t
    | Error (U.Negative_cycle c) -> negative_cycle r s && cycle_right r s c
    | Error (U.Negative_edge _) -> false

let negative_edge r =
    List.exists (fun u -> List.exists (fun v -> match r.wt u v with Some w -> w < 0 | None -> false)
                              (List.init r.n Fun.id)) (List.init r.n Fun.id)

let d_dijkstra_right g s =
    let r = ref_arcs g in
    match D.dijkstra g s with
    | Ok t -> (not (negative_edge r)) && tree_right r s ~distance:D.distance ~path:D.path ~source:D.source t
    | Error (D.Negative_edge (u, v)) -> (match r.wt u v with Some w -> w < 0 | None -> false)
    | Error (D.Negative_cycle _) -> false

let u_dijkstra_right g s =
    let r = ref_roads g in
    match U.dijkstra g s with
    | Ok t -> (not (negative_edge r)) && tree_right r s ~distance:U.distance ~path:U.path ~source:U.source t
    | Error (U.Negative_edge (u, v)) -> (match r.wt u v with Some w -> w < 0 | None -> false)
    | Error (U.Negative_cycle _) -> false

(* ** What a table must be *)

(* a closed walk of negative cost anywhere *)
let negative_anywhere r = List.exists (negative_cycle r) (List.init r.n Fun.id)

let any_cycle_right r c =
    List.length c >= 2 && List.hd c = List.nth c (List.length c - 1)
    && (match cost r c with Some x -> x < 0 | None -> false)

(* each row, the tree of its vertex; or a closed walk of negative cost *)
let table_right r ~distance ~path = function
    | Ok tb ->
        (not (negative_anywhere r))
        && List.for_all (fun s ->
               tree_right r s ~distance:(fun tb v -> distance tb s v) ~path:(fun tb v -> path tb s v)
                 ~source:(fun _ -> s) tb)
            (List.init r.n Fun.id)
    | Error c -> negative_anywhere r && any_cycle_right r c

let a_fw_right g = table_right (ref_arcs g) ~distance:A.distance ~path:A.path
    (Result.map_error (fun (A.Negative_cycle c) -> c) (A.floyd_warshall g))
let a_jo_right g = table_right (ref_arcs g) ~distance:A.distance ~path:A.path
    (Result.map_error (fun (A.Negative_cycle c) -> c) (A.johnson g))
let u_fw_right g = table_right (ref_roads g) ~distance:AU.distance ~path:AU.path
    (Result.map_error (fun (AU.Negative_cycle c) -> c) (AU.floyd_warshall g))
let u_jo_right g = table_right (ref_roads g) ~distance:AU.distance ~path:AU.path
    (Result.map_error (fun (AU.Negative_cycle c) -> c) (AU.johnson g))

(* ** The worked examples *)

let walk = option (list int)
let dist = option int

(* the graph of Examples.v: 1 -> 2 of 4, 1 -> 3 of 1, 3 -> 2 of 2,
   3 -> 4 of 5, 2 -> 4 of -2, and 5 on its own *)
let zg = arcs (6, [ (1, 2, 4); (1, 3, 1); (3, 2, 2); (3, 4, 5); (2, 4, -2) ])

let examples () =
    (match D.dijkstra zg 1 with
     | Error (D.Negative_edge (u, v)) -> check (pair int int) "dijkstra refuses" (2, 4) (u, v)
     | _ -> fail "dijkstra should refuse");
    let t = Result.get_ok (D.bellman_ford zg 1) in
    check walk "to 4" (Some [ 1; 3; 2; 4 ]) (D.path t 4);
    check dist "to 4, cost" (Some 1) (D.distance t 4);
    check walk "to 1" (Some [ 1 ]) (D.path t 1);
    check dist "to 1, cost" (Some 0) (D.distance t 1);
    check walk "to 5" None (D.path t 5);
    check dist "to 5, cost" None (D.distance t 5);
    check (list (pair int int)) "distances" [ (1, 0); (2, 3); (3, 1); (4, 1) ] (D.distances t);
    (* with 4 -> 3 of -1, the closed walk 2 -> 4 -> 3 -> 2 costs -1 *)
    let zc = Arcs.add_weight (-1) 4 3 zg in
    (match D.bellman_ford zc 1 with
     | Error (D.Negative_cycle c) ->
         (* Examples.v has [2; 4; 3; 2]: where it starts depends on the order of
            the vertices *)
         check bool "the closed walk" true
           (List.mem c [ [ 2; 4; 3; 2 ]; [ 4; 3; 2; 4 ]; [ 3; 2; 4; 3 ] ])
     | _ -> fail "bellman_ford should find the closed walk");
    (* with 2 -> 4 of 2, no weight is below zero, and both agree *)
    let zp = Arcs.add_weight 2 2 4 zg in
    let a = Result.get_ok (D.dijkstra zp 1) and b = Result.get_ok (D.bellman_ford zp 1) in
    check walk "dijkstra, to 4" (Some [ 1; 3; 2; 4 ]) (D.path a 4);
    check dist "dijkstra, to 4, cost" (Some 5) (D.distance a 4);
    check (list (pair int int)) "agree" (D.distances a) (D.distances b)

(* the example of shortest.mli *)
module Sroads = Ordgraph.Make_ord (String)
module Sp     = Shortest.Make (Sroads) (Int)

let mli () =
    let g = Sroads.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                    |> add_vertex "d" |> add_weight 4 "a" "b" |> add_weight 1 "a" "c"
                    |> add_weight 2 "c" "b" |> add_weight (-2) "b" "d") in
    (match Sp.dijkstra g "a" with
     | Error (Sp.Negative_edge (u, v)) -> check (pair string string) "negative edge" ("b", "d") (u, v)
     | _ -> fail "dijkstra should refuse");
    let t = Result.get_ok (Sp.bellman_ford g "a") in
    check (option (list string)) "path" (Some [ "a"; "c"; "b"; "d" ]) (Sp.path t "d");
    check dist "distance" (Some 1) (Sp.distance t "d")

(* the example at the start of README.md *)
module Rnet   = Ordgraph.Make_ord (String)
module Rpaths = Shortest.Make (Rnet) (Float)

let readme () =
    let g = Rnet.(empty |> add_vertex "A" |> add_vertex "B" |> add_vertex "C"
                  |> add_weight 2. "A" "B" |> add_weight 3. "B" "C" |> add_weight 7. "A" "C") in
    let t = Result.get_ok (Rpaths.dijkstra g "A") in
    check (option (list string)) "path" (Some [ "A"; "B"; "C" ]) (Rpaths.path t "C");
    check (option (float 0.)) "distance" (Some 5.) (Rpaths.distance t "C")

(* all pairs: the graph of Examples.v, and the example of shortest.mli *)
let all_examples () =
    let rows tb = List.map (fun s -> List.map (A.distance tb s) [ 1; 2; 3; 4; 5 ]) [ 1; 2; 3; 4; 5 ] in
    let d = [ [ Some 0; Some 3; Some 1; Some 1; None ];
              [ None; Some 0; None; Some (-2); None ];
              [ None; Some 2; Some 0; Some 0; None ];
              [ None; None; None; Some 0; None ];
              [ None; None; None; None; Some 0 ] ] in
    let fw = Result.get_ok (A.floyd_warshall zg) and jo = Result.get_ok (A.johnson zg) in
    check (list (list dist)) "floyd_warshall" d (rows fw);
    check (list (list dist)) "johnson" d (rows jo);
    check walk "path 3 4" (Some [ 3; 2; 4 ]) (A.path jo 3 4);
    check walk "path 1 4" (Some [ 1; 3; 2; 4 ]) (A.path fw 1 4);
    check walk "path 4 1" None (A.path fw 4 1);
    check (list (pair int int)) "distances from 3" [ (2, 2); (3, 0); (4, 0) ] (A.distances jo 3);
    let zc = Arcs.add_weight (-1) 4 3 zg in
    let rotation c = List.mem c [ [ 2; 4; 3; 2 ]; [ 4; 3; 2; 4 ]; [ 3; 2; 4; 3 ] ] in
    (match A.floyd_warshall zc, A.johnson zc with
     | Error (A.Negative_cycle c1), Error (A.Negative_cycle c2) ->
         check bool "floyd_warshall, the closed walk" true (rotation c1);
         check bool "johnson, the closed walk" true (rotation c2)
     | _ -> fail "both should find the closed walk");
    let module Sa = Shortest.All.Make (Sroads) (Int) in
    let g = Sroads.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                    |> add_vertex "d" |> add_weight 4 "a" "b" |> add_weight 1 "a" "c"
                    |> add_weight 2 "c" "b" |> add_weight (-2) "b" "d") in
    let tb = Result.get_ok (Sa.johnson g) in
    check (option (list string)) "mli path" (Some [ "c"; "b"; "d" ]) (Sa.path tb "c" "d");
    check dist "mli distance" (Some 0) (Sa.distance tb "c" "d");
    check dist "mli unreached" None (Sa.distance tb "d" "a");
    (* a loop of negative weight, and an isolated one: both anywhere count *)
    (match A.floyd_warshall (arcs (3, [ (0, 1, 1); (2, 2, -1) ])) with
     | Error (A.Negative_cycle c) -> check (list int) "negative loop" [ 2; 2 ] c
     | _ -> fail "a negative loop anywhere")

let edge_cases () =
    (* the start need not be a vertex: it reaches itself, at zero *)
    let t = Result.get_ok (D.bellman_ford zg 9) in
    check walk "not a vertex" (Some [ 9 ]) (D.path t 9);
    check (list (pair int int)) "not a vertex, distances" [ (9, 0) ] (D.distances t);
    (* an edge with no weight is left out *)
    let g = Arcs.add_edge 0 1 (arcs (2, [])) in
    check walk "unweighted" None (D.path (Result.get_ok (D.bellman_ford g 0)) 1);
    (* a closed walk of cost zero: the path with the fewest edges *)
    let g = arcs (3, [ (0, 1, 0); (1, 0, 0); (1, 2, 0) ]) in
    check walk "zero cycle, dijkstra" (Some [ 0; 1; 2 ]) (D.path (Result.get_ok (D.dijkstra g 0)) 2);
    check walk "zero cycle, bellman_ford" (Some [ 0; 1; 2 ]) (D.path (Result.get_ok (D.bellman_ford g 0)) 2);
    (* a loop of negative weight is a closed walk *)
    (match D.bellman_ford (arcs (1, [ (0, 0, -1) ])) 0 with
     | Error (D.Negative_cycle c) -> check (list int) "negative loop" [ 0; 0 ] c
     | _ -> fail "a negative loop");
    (* one that the start does not reach does not count *)
    let g = arcs (3, [ (0, 1, 1); (2, 2, -1) ]) in
    check dist "unreached negative loop" (Some 1) (D.distance (Result.get_ok (D.bellman_ford g 0)) 1);
    (* undirected: an edge of negative weight is a closed walk, there and back *)
    (match U.bellman_ford (roads (2, [ (0, 1, -1) ])) 0 with
     | Error (U.Negative_cycle c) -> check int "there and back" 3 (List.length c)
     | _ -> fail "an undirected negative edge");
    (* undirected, both ways *)
    let g = roads (3, [ (0, 1, 2); (1, 2, 3) ]) in
    check walk "undirected" (Some [ 2; 1; 0 ]) (U.path (Result.get_ok (U.dijkstra g 2)) 0)

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v, w) -> Printf.sprintf "%d->%d:%d" u v w) es))

(* small enough to try every simple path *)
let graph lo = QCheck.make ~print QCheck.Gen.(
    int_range 1 6 >>= fun n ->
    list_size (int_bound 10)
        (triple (int_bound (n - 1)) (int_bound (n - 1)) (int_range lo 9)) >>= fun es ->
    return (n, es))

let prop ?(lo = -3) name f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:500 ~name (graph lo) f)

let every_start (n, _) f = List.for_all f (List.init n Fun.id)

(* the same distances with our heap, and shortest paths too *)
let same_heap (n, es) =
    let g = arcs (n, es) in
    let r = ref_arcs g in
    every_start (n, es) (fun s ->
        match D.dijkstra g s, L.dijkstra g s with
        | Ok a, Ok b ->
            (* where two shortest paths tie, each heap may take a different
               one: the paths are checked against the reference, not each
               other *)
            D.distances a = L.distances b
            && tree_right r s ~distance:L.distance ~path:L.path ~source:L.source b
        | Error (D.Negative_edge (u, v)), Error (L.Negative_edge (u', v')) -> (u, v) = (u', v')
        | _ -> false)

(* where both give a tree, the distances are the same *)
let agree (n, es) =
    let g = arcs (n, es) in
    every_start (n, es) (fun s ->
        match D.dijkstra g s, D.bellman_ford g s with
        | Ok a, Ok b -> D.distances a = D.distances b
        | Ok _, Error _ -> false
        | Error _, _ -> true)

(* all pairs: Floyd-Warshall, Johnson's algorithm and Bellman-Ford from each
   vertex give the same distances; and the same with our heap *)
let all_agree (n, es) =
    let g = arcs (n, es) in
    match A.floyd_warshall g, A.johnson g, AL.johnson g with
    | Ok a, Ok b, Ok c ->
        every_start (n, es) (fun s ->
            let bf = Result.get_ok (D.bellman_ford g s) in
            A.distances a s = D.distances bf && A.distances b s = D.distances bf
            && AL.distances c s = D.distances bf)
    | Error _, Error _, Error _ -> true
    | _ -> false

(* ** The legacy Graph, checked against the verified answers *)

module Old    = Graph.MakeGraph (struct type t = int type edge = int let compare = Int.compare end)
module Old_sp = Old.Path.Compute (Graph.Adapt (Int))

let old (n, es) =
    let g = List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Old.add_weight w u v g) g es

(* a walk with its measures, from the legacy Graph: [[]] where [d] has no
   distance, else from [s] to [v], with the measure of each vertex the cost
   of the walk to it, and [d] at the end *)
let old_walk_right r s v d p = match d, p with
    | None, [] -> true
    | Some c, (_ :: _) ->
        let vs = List.map fst p in
        List.hd vs = s && List.nth vs (List.length vs - 1) = v
        && List.for_all2 (fun (_, m) k ->
            cost r (List.filteri (fun i _ -> i <= k) vs) |> Option.map (fun c -> `Val c) = Some m)
            p (List.init (List.length p) Fun.id)
        && cost r vs = Some c
    | _ -> false

(* every target, reachable or not *)
let legacy_dijkstra (n, es) =
    let g = arcs (n, es) and o = old (n, es) in
    let r = ref_arcs g in
    every_start (n, es) (fun s ->
        let t = Result.get_ok (D.dijkstra g s) in
        List.for_all (fun v -> old_walk_right r s v (D.distance t v) (Old_sp.dijkstra s v o))
            (List.init n Fun.id))

(* A* with the exact distances to the target as the guess, and with a
   guess that is never too much but not consistent: zero at odd vertices *)
let legacy_astar (n, es) =
    let g = arcs (n, es) and o = old (n, es) in
    let r = ref_arcs g in
    let tb = Result.get_ok (A.johnson g) in
    every_start (n, es) (fun s ->
        let t = Result.get_ok (D.dijkstra g s) in
        List.for_all (fun v ->
            let exact u = match A.distance tb u v with Some c -> `Val c | None -> `Inf in
            let half u = if u mod 2 = 1 then `Val 0 else exact u in
            old_walk_right r s v (D.distance t v) (Old_sp.astar exact s v o)
            && old_walk_right r s v (D.distance t v) (Old_sp.astar half s v o)
            && old_walk_right r s v (D.distance t v) (Old_sp.astar (fun _ -> `Val 0) s v o))
            (List.init n Fun.id))

(* the edges of a closed walk of negative cost: each vertex at the head of
   one edge and the tail of one, and the weights add up below zero *)
let edges_cycle_right r es =
    let ends f = List.sort compare (List.map f es) in
    es <> [] && ends fst = List.sort_uniq compare (List.map fst es) && ends fst = ends snd
    && (List.fold_left (fun acc (u, v) -> match acc, r.wt u v with
            | Some a, Some w -> Some (a + w) | _ -> None) (Some 0) es
        |> function Some c -> c < 0 | None -> false)

let legacy_bellmanford (n, es) =
    let g = arcs (n, es) and o = old (n, es) in
    let r = ref_arcs g in
    every_start (n, es) (fun s ->
        List.for_all (fun v ->
            let (p, c) = Old_sp.bellmanford s v o in
            match D.bellman_ford g s with
            | Ok t -> Old.EdgeSet.is_empty c && old_walk_right r s v (D.distance t v) p
            | Error _ -> p = [] && edges_cycle_right r (Old.EdgeSet.to_list c))
            (List.init n Fun.id))

(* every pair, through floydwresolve; with no closed walk of negative cost,
   the verified distances, and each vertex at zero from itself. With one,
   some vertex is below zero from itself, and with [~negcycles:true] a
   pair has a walk exactly when it is a shortest one *)
let legacy_floydwarshall (n, es) =
    let g = arcs (n, es) and o = old (n, es) in
    let r = ref_arcs g in
    let (d, nx, map) = Old_sp.floydwarshall o in
    let idx v = fst (List.find (fun (_, u) -> u = v) map) in
    let all = List.init n Fun.id in
    match A.floyd_warshall g with
    | Ok tb ->
        List.for_all (fun s -> d.(idx s).(idx s) = `Val 0
            && List.for_all (fun v ->
                old_walk_right r s v (A.distance tb s v)
                    (Option.value ~default:[] (Old_sp.floydwresolve s v d nx map))) all) all
    | Error _ ->
        List.exists (fun s -> Axiom.wcompare Int.compare d.(idx s).(idx s) (`Val 0) < 0) all
        && (let (d, nx, map) = Old_sp.floydwarshall ~negcycles:true o in
            List.for_all (fun s -> List.for_all (fun v ->
                match Old_sp.floydwresolve s v d nx map with
                | None -> true
                | Some p -> old_walk_right r s v (Option.map fst (best r s v)) p) all) all)

(* the new weights are at least zero and give back the old ones; a closed
   walk of negative cost raises Failure *)
let legacy_johnsons (n, es) =
    let g = arcs (n, es) and o = old (n, es) in
    let r = ref_arcs g in
    match Old_sp.johnsons n o with
    | exception Failure _ -> negative_anywhere r
    | (o', restore) ->
        (not (negative_anywhere r)) && Old.cardinal o' = n
        && List.for_all (fun (u, v, w) -> w >= 0 && Some (restore u v w) = r.wt u v)
            (List.of_seq (Old.edgewgtseq o'))
        && List.length (List.of_seq (Old.edgewgtseq o')) = List.length (List.of_seq (Old.edgewgtseq o))

let legacy_examples () =
    let o = old (3, [ (0, 1, 2); (1, 0, 3) ]) in
    let (d, _, map) = Old_sp.floydwarshall o in
    let i = fst (List.find (fun (_, u) -> u = 0) map) in
    check bool "a vertex is at zero from itself" true (d.(i).(i) = `Val 0);
    check bool "dijkstra, unreachable" true (Old_sp.dijkstra 0 2 o = []);
    check bool "bellmanford, unreachable" true (Old_sp.bellmanford 0 2 o = ([], Old.EdgeSet.empty));
    let neg = old (3, [ (0, 1, 1); (1, 2, -3); (2, 1, 1) ]) in
    let (p, c) = Old_sp.bellmanford 0 2 neg in
    check bool "bellmanford, negative cycle" true
        (p = [] && List.sort compare (Old.EdgeSet.to_list c) = [ (1, 2); (2, 1) ]);
    check_raises "johnsons, temp in the graph"
        (Invalid_argument "johnsons: the temporary vertex is a vertex of the graph")
        (fun () -> ignore (Old_sp.johnsons 0 o))

let () =
    run "shortest" [
        ("examples", [
            test_case "Examples.v" `Quick examples;
            test_case "shortest.mli" `Quick mli;
            test_case "README" `Quick readme;
            test_case "edge cases" `Quick edge_cases;
            test_case "all pairs" `Quick all_examples;
        ]);
        ("properties", [
            prop "bellman_ford, directed" (fun x -> every_start x (d_bf_right (arcs x)));
            prop "bellman_ford, undirected" (fun x -> every_start x (u_bf_right (roads x)));
            prop "dijkstra, directed" (fun x -> every_start x (d_dijkstra_right (arcs x)));
            prop "dijkstra, undirected" (fun x -> every_start x (u_dijkstra_right (roads x)));
            prop ~lo:0 "dijkstra, directed, weights from zero" (fun x -> every_start x (d_dijkstra_right (arcs x)));
            prop ~lo:0 "dijkstra, undirected, weights from zero" (fun x -> every_start x (u_dijkstra_right (roads x)));
            prop ~lo:0 "both agree" agree;
            prop "another heap" same_heap;
            prop "floyd_warshall, directed" (fun x -> a_fw_right (arcs x));
            prop "floyd_warshall, undirected" (fun x -> u_fw_right (roads x));
            prop "johnson, directed" (fun x -> a_jo_right (arcs x));
            prop "johnson, undirected" (fun x -> u_jo_right (roads x));
            prop ~lo:0 "johnson, weights from zero" (fun x -> a_jo_right (arcs x));
            prop "all pairs agree" all_agree;
        ]);
        ("legacy", [
            test_case "examples" `Quick legacy_examples;
            prop ~lo:0 "Graph dijkstra" legacy_dijkstra;
            prop ~lo:0 "Graph astar" legacy_astar;
            prop "Graph bellmanford" legacy_bellmanford;
            prop "Graph floydwarshall" legacy_floydwarshall;
            prop "Graph johnsons" legacy_johnsons;
        ]);
    ]
