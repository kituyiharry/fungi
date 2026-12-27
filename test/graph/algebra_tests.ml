(* Shortest.Algebra: path problems over a semiring
   (rocq-fungi/src/theory/algo/path/ PathAlgebra.v and Algebraic.v). The proofs
   say what each semiring computes; these tests check the extracted code and the
   wrapper on real graphs, directed and undirected, each semiring against an
   answer worked out another way: reachability by adding successors until
   nothing changes, shortest walks by Floyd-Warshall (Shortest.All), the number
   of walks by a recursion from the other end, and the widest walk by trying
   every simple path. *)

open Fungi
open Alcotest
module Alg = Shortest.Algebra

module Arcs  = Ordgraph.Make_ord (Int)
module Roads = Ordgraph.Make_undirected (Int)

module B  = Alg.Make (Arcs) (Alg.Boolean)
module T  = Alg.Make (Arcs) (Alg.Tropical (Int))
module TU = Alg.Make (Roads) (Alg.Tropical (Int))
module C  = Alg.Make (Arcs) (Alg.Counting)
module W  = Alg.Make (Arcs) (Alg.Bottleneck (Int))
module A  = Shortest.All.Make (Arcs) (Int)
module AU = Shortest.All.Make (Roads) (Int)

(* a graph with vertices [0 .. n - 1] and the weighted edges [es]; a later
   weight on the same edge replaces an earlier one *)
let arcs (n, es) =
    let g = List.fold_left (fun g v -> Arcs.add_vertex v g) Arcs.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Arcs.add_weight w u v g) g es

let roads (n, es) =
    let g = List.fold_left (fun g v -> Roads.add_vertex v g) Roads.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Roads.add_weight w u v g) g es

let every n f = List.for_all f (List.init n Fun.id)
let every2 n f = every n (fun s -> every n (fun t -> f s t))

(* ** The example of shortest.mli *)

module S = Ordgraph.Make_ord (String)
module SB = Alg.Make (S) (Alg.Boolean)
module ST = Alg.Make (S) (Alg.Tropical (Int))
module SC = Alg.Make (S) (Alg.Counting)

let mli () =
    let g = S.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
               |> add_vertex "d" |> add_weight 4 "a" "b" |> add_weight 1 "a" "c"
               |> add_weight 2 "c" "b" |> add_weight (-2) "b" "d") in
    check bool "reached" true (SB.get (SB.closure (fun _ -> true) g "a") "d");
    check bool "not reached" false (SB.get (SB.closure (fun _ -> true) g "d") "a");
    check (option int) "shortest" (Some 1) (ST.get (ST.closure (fun w -> w) g "a") "d");
    check int "walks of 3 edges" 1 (SC.get (SC.walks (fun _ -> 1) g 3 "a") "d");
    check int "walks of 2 edges" 1 (SC.get (SC.walks (fun _ -> 1) g 2 "a") "d");
    check int "at most 3 edges" 2 (SC.get (SC.upto (fun _ -> 1) g 3 "a") "d")

(* the example of the README *)
module RB = Alg.Make (S) (Alg.Boolean)
module RW = Alg.Make (S) (Alg.Bottleneck (Float))

let readme () =
    let g = S.(empty |> add_vertex "A" |> add_vertex "B" |> add_weight 2. "A" "B") in
    check bool "reach" true (RB.get (RB.closure (fun _ -> true) g "A") "B");
    let width = Option.fold ~none:Alg.Bottom ~some:(fun w -> Alg.Value w) in
    check bool "widest" true (RW.get (RW.closure width g "A") "B" = Alg.Value 2.);
    check bool "nothing back" true (RW.get (RW.closure width g "B") "A" = Alg.Bottom)

(* edge cases: no vertices, a start that is not a vertex, a cycle *)
let edge_cases () =
    check bool "empty graph, from itself" true (B.get (B.closure (fun _ -> true) Arcs.empty 0) 0);
    check bool "empty graph, elsewhere" false (B.get (B.closure (fun _ -> true) Arcs.empty 0) 1);
    let g = arcs (2, [ (0, 1, 3); (1, 0, 4) ]) in
    check bool "not a vertex, from itself" true (B.get (B.closure (fun _ -> true) g 7) 7);
    check bool "not a vertex, to a vertex" false (B.get (B.closure (fun _ -> true) g 7) 0);
    check (option int) "round the cycle" (Some 0) (T.get (T.closure (fun w -> w) g 0) 0);
    check (option int) "one way" (Some 3) (T.get (T.closure (fun w -> w) g 0) 1);
    (* walks round the cycle: one of each even length from 0 to 0 *)
    check int "walks of 4 edges" 1 (C.get (C.walks (fun _ -> 1) g 4 0) 0);
    check int "walks of 3 edges" 0 (C.get (C.walks (fun _ -> 1) g 3 0) 0);
    check int "at most 4 edges" 3 (C.get (C.upto (fun _ -> 1) g 4 0) 0);
    check (option int) "no weight, no edge" None
        (T.get (T.closure (fun _ -> None) g 0) 1);
    let tb = B.closures (fun _ -> true) g in
    check bool "entry" true (B.entry tb 1 0);
    check bool "entry, not a vertex" true (B.entry tb 9 9)

(* ** The answers worked out another way *)

let succs g u = Arcs.succs_of g u

(* what [s] reaches: add successors until nothing changes *)
let reach g n s =
    let rec go seen = function
        | [] -> seen
        | u :: rest ->
            let next = List.filter (fun v -> not (List.mem v seen)) (succs g u) in
            go (next @ seen) (next @ rest)
    in
    let r = go [ s ] [ s ] in
    List.init n (fun t -> List.mem t r)

(* the number of walks of [k] edges from [s] to [t], by their first edge *)
let rec count g k s t =
    if k = 0 then (if s = t then 1 else 0)
    else List.fold_left (fun acc v -> acc + count g (k - 1) v t) 0 (succs g s)

(* every simple path from [s], as its vertices, [s] first *)
let simple_paths g s =
    let rec go p u acc =
        let acc = List.rev (u :: p) :: acc in
        List.fold_left (fun acc v -> if List.mem v (u :: p) then acc else go (u :: p) v acc)
            acc (succs g u)
    in
    go [] s []

(* the widest walk from [s] to [t]: the best simple path, as going round a
   cycle never makes a walk wider *)
let widest g s t =
    let width p =
        let rec go = function
            | u :: (v :: _ as rest) ->
                (match Arcs.weight_of g u v with
                 | Some w -> Alg.(match go rest with Top -> Value w | Value x -> Value (min w x) | Bottom -> Bottom)
                 | None -> Alg.Bottom)
            | _ -> Alg.Top
        in
        go p
    in
    let better a b =
        Alg.(match a, b with
             | Top, _ | _, Top -> Top
             | Bottom, x | x, Bottom -> x
             | Value x, Value y -> Value (max x y))
    in
    List.fold_left (fun best p -> if List.nth p (List.length p - 1) = t then better best (width p) else best)
        Alg.Bottom (simple_paths g s)

(* ** Properties, on random graphs *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v, w) -> Printf.sprintf "%d->%d:%d" u v w) es))

let graph = QCheck.make ~print QCheck.Gen.(
    int_range 1 6 >>= fun n ->
    list_size (int_bound 10) (triple (int_bound (n - 1)) (int_bound (n - 1)) (int_range 0 9)) >>= fun es ->
    return (n, es))

let prop name f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:500 ~name graph f)

let boolean_reach ((n, _) as x) =
    let g = arcs x in
    every n (fun s ->
        let c = B.closure (fun _ -> true) g s in
        List.for_all2 ( = ) (List.init n (B.get c)) (reach g n s))

let tropical_floyd ((n, _) as x) =
    let g = arcs x in
    let tb = Result.get_ok (A.floyd_warshall g) in
    every2 n (fun s t -> T.get (T.closure (fun w -> w) g s) t = A.distance tb s t)

let tropical_undirected ((n, _) as x) =
    let g = roads x in
    let tb = Result.get_ok (AU.floyd_warshall g) in
    every2 n (fun s t -> TU.get (TU.closure (fun w -> w) g s) t = AU.distance tb s t)

let counting ((n, _) as x) =
    let g = arcs x in
    List.for_all (fun k ->
        every n (fun s ->
            let c = C.walks (fun _ -> 1) g k s in
            every n (fun t -> C.get c t = count g k s t)))
        [ 0; 1; 2; 3; 4 ]

let upto_sums ((n, _) as x) =
    let g = arcs x in
    every2 n (fun s t ->
        List.for_all (fun k ->
            let sum = List.fold_left (fun acc j -> acc + C.get (C.walks (fun _ -> 1) g j s) t) 0
                        (List.init (k + 1) Fun.id) in
            C.get (C.upto (fun _ -> 1) g k s) t = sum)
            [ 0; 1; 3 ])

let bottleneck ((n, _) as x) =
    let g = arcs x in
    let lift = function Some w -> Alg.Value w | None -> Alg.Bottom in
    every2 n (fun s t -> W.get (W.closure lift g s) t = widest g s t)

let closures_entry ((n, _) as x) =
    let g = arcs x in
    let tb = T.closures (fun w -> w) g in
    every2 n (fun s t -> T.entry tb s t = T.get (T.closure (fun w -> w) g s) t)

let () =
    run "algebra" [
        ("examples", [
            test_case "shortest.mli" `Quick mli;
            test_case "README" `Quick readme;
            test_case "edge cases" `Quick edge_cases;
        ]);
        ("properties", [
            prop "boolean closure is reachability" boolean_reach;
            prop "tropical closure is floyd_warshall, directed" tropical_floyd;
            prop "tropical closure is floyd_warshall, undirected" tropical_undirected;
            prop "counting walks" counting;
            prop "upto sums the walks" upto_sums;
            prop "bottleneck closure is the widest path" bottleneck;
            prop "closures and entry" closures_entry;
        ]);
    ]
