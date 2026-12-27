(* Matching: Hall's theorem and stable matchings. The proofs are in
   rocq-fungi/src/theory/algo/matching; these tests check the extracted code and
   the wrapper on real graphs, against the definitions, by brute force: Hall's
   condition over every subset, a matching by trying every assignment, and
   the stable matchings by trying every matching. They check the legacy
   Graph.Matching against the same. *)

open Fungi
open Fungi_legacy
open Alcotest

(* Adj, Uadj, Arc_view, Old and the graphs over them are in fixtures.ml *)
open Fixtures

module B  = Matching.Bipartite (Adj)
module Ub = Matching.Bipartite (Uadj)
module Ab = Matching.Bipartite (Arc_view)

module St  = Matching.Stable (Adj) (Int)
module Ust = Matching.Stable (Uadj) (Int)

(* ** Hall's theorem, by brute force *)

let rec nodup = function [] -> true | x :: xs -> not (List.mem x xs) && nodup xs
let undup l = List.fold_left (fun acc x -> if List.mem x acc then acc else acc @ [ x ]) [] l

(* the successors of [v] in the graph (n, es) *)
let succs ~directed (n, es) v =
    if v < 0 || v >= n then []
    else undup (List.filter_map (fun (a, b) ->
             if a = v then Some b else if (not directed) && b = v then Some a else None) es)

let rec subsets = function
    | [] -> [ [] ]
    | x :: xs -> let s = subsets xs in s @ List.map (fun t -> x :: t) s

(* Hall's condition, over every subset of [ls] *)
let hall_brute ~directed x ls =
    List.for_all (fun s ->
        List.length (undup (List.concat_map (succs ~directed x) s)) >= List.length s)
        (subsets (undup ls))

(* whether a matching saturates [ls], by trying every assignment *)
let exists_brute ~directed x ls =
    let rec go used = function
        | [] -> true
        | l :: rest -> List.exists (fun r -> not (List.mem r used) && go (r :: used) rest) (succs ~directed x l) in
    go [] (undup ls)

(* [ms] is a matching of the graph that saturates [ls], with only [ls] on the left *)
let is_matching ~directed x ls ms =
    List.for_all (fun (l, r) -> List.mem r (succs ~directed x l)) ms
    && nodup (List.map fst ms) && nodup (List.map snd ms)
    && List.for_all (fun l -> List.mem_assoc l ms) ls
    && List.for_all (fun (l, _) -> List.mem l ls) ms

(* [d] breaks Hall's condition on [ls] *)
let is_deficiency ~directed x ls { Matching.group; successors } =
    nodup group && List.for_all (fun l -> List.mem l ls) group
    && nodup successors
    && List.for_all (fun l -> List.for_all (fun r -> List.mem r successors) (succs ~directed x l)) group
    && List.length successors < List.length group

(* the most pairs that a matching with its left vertices in [ls] can have,
   by trying every assignment *)
let max_brute ~directed x ls =
    let rec go used = function
        | [] -> 0
        | l :: rest ->
            List.fold_left (fun best r -> if List.mem r used then best else max best (1 + go (r :: used) rest))
              (go used rest) (succs ~directed x l) in
    go [] (undup ls)

(* [ms] is a matching of the graph, with its left vertices in [ls] *)
let is_partial ~directed x ls ms =
    List.for_all (fun (l, r) -> List.mem r (succs ~directed x l)) ms
    && nodup (List.map fst ms) && nodup (List.map snd ms)
    && List.for_all (fun (l, _) -> List.mem l ls) ms

(* what [saturate] gives is right, and it gives a matching exactly when one exists *)
let saturate_right ~directed x ls r =
    match r with
    | Ok ms -> is_matching ~directed x ls ms && exists_brute ~directed x ls
    | Error d -> is_deficiency ~directed x ls d && not (exists_brute ~directed x ls)

(* ** Examples *)

module Jobs = Ordgraph.Make_undirected (String)
module Bj   = Matching.Bipartite (Jobs)

let strings = list (pair string string)

let deficiency_t = testable
    (fun f { Matching.group; successors } ->
        Format.fprintf f "{group = [%s]; successors = [%s]}" (String.concat "; " group) (String.concat "; " successors))
    ( = )

let result_t = result strings deficiency_t

(* the example in matching.mli *)
let doc_hall () =
    let g = Jobs.(empty |> add_vertex "ann" |> add_vertex "bob" |> add_vertex "cat"
                  |> add_vertex "cook" |> add_vertex "drive"
                  |> add_edge "ann" "cook" |> add_edge "ann" "drive"
                  |> add_edge "bob" "cook" |> add_edge "cat" "cook") in
    check result_t "no matching" (Error { Matching.group = [ "cat"; "bob" ]; successors = [ "cook" ] })
        (Bj.saturate g [ "ann"; "bob"; "cat" ]);
    check bool "hall" false (Bj.hall g [ "ann"; "bob"; "cat" ]);
    let g' = Jobs.(g |> add_vertex "wash" |> add_edge "cat" "wash") in
    check result_t "a matching" (Ok [ ("bob", "cook"); ("ann", "drive"); ("cat", "wash") ])
        (Bj.saturate g' [ "ann"; "bob"; "cat" ]);
    check bool "hall'" true (Bj.hall g' [ "ann"; "bob"; "cat" ])

(* the example of maximum in matching.mli *)
let doc_maximum () =
    let g = Jobs.(empty |> add_vertex "ann" |> add_vertex "bob" |> add_vertex "cat"
                  |> add_vertex "cook" |> add_vertex "drive"
                  |> add_edge "ann" "cook" |> add_edge "ann" "drive"
                  |> add_edge "bob" "cook" |> add_edge "cat" "cook") in
    check strings "two of three" [ ("ann", "drive"); ("bob", "cook") ] (Bj.maximum g [ "ann"; "bob"; "cat" ]);
    let g' = Jobs.(g |> add_vertex "wash" |> add_edge "cat" "wash") in
    check int "all three" 3 (List.length (Bj.maximum g' [ "ann"; "bob"; "cat" ]))

let ints = list (pair int int)
let ires = result ints (testable (fun f { Matching.group; successors } ->
    Format.fprintf f "{group = [%s]; successors = [%s]}"
        (String.concat "; " (List.map string_of_int group))
        (String.concat "; " (List.map string_of_int successors))) ( = ))

let small () =
    let x = (4, [ (0, 2); (1, 2); (1, 3) ]) in
    check ires "nothing to match" (Ok []) (B.saturate (adj x) []);
    check ires "a vertex not in the graph" (Error { Matching.group = [ 7 ]; successors = [] })
        (B.saturate (adj x) [ 0; 7 ]);
    check ires "a vertex with no successor" (Error { Matching.group = [ 2 ]; successors = [] })
        (B.saturate (adj x) [ 2 ]);
    check bool "twice in the list" true (saturate_right ~directed:true x [ 0; 1; 0 ] (B.saturate (adj x) [ 0; 1; 0 ]));
    check bool "both sides" true (saturate_right ~directed:true x [ 0; 1 ] (B.saturate (adj x) [ 0; 1 ]));
    (* undirected: 2 and 3 have 1 between them, and 2 has 0 too *)
    check bool "undirected" true (saturate_right ~directed:false x [ 2; 3 ] (Ub.saturate (uadj x) [ 2; 3 ]));
    (* a triangle matches each vertex to a successor of its own *)
    let t = (3, [ (0, 1); (1, 2); (2, 0) ]) in
    check bool "a cycle" true (Result.is_ok (B.saturate (adj t) [ 0; 1; 2 ]))

(* The left vertex [i] goes to the right ones [i] and [i - 1]. Taken from the
   last, each takes [i - 1], so the first must push every one of them along:
   an augmenting path through all of them. *)
let long_chain () =
    let k = 20000 in
    let es = List.concat (List.init k (fun i -> (i, k + i) :: (if i > 0 then [ (i, k + i - 1) ] else []))) in
    let ls = List.rev (List.init k Fun.id) in
    match B.saturate (adj (2 * k, es)) ls with
    | Ok ms ->
        check int "every left vertex" k (List.length ms);
        check bool "each to its own" true (List.for_all (fun (l, r) -> r = k + l) ms)
    | Error _ -> fail "no matching"

(* more left vertices than right ones: each of the [n] on the left has two
   of the [n / 2] on the right, so a maximum matching pairs all those *)
let maximum_large () =
    let n = 1000 in
    let m = n / 2 in
    let es = List.concat (List.init n (fun i -> [ (i, n + (i mod m)); (i, n + ((i + 1) mod m)) ])) in
    let x = (n + m, es) in
    let ms = B.maximum (adj x) (List.init n Fun.id) in
    check int "every right vertex" m (List.length ms);
    check bool "a matching" true (is_partial ~directed:true x (List.init n Fun.id) ms)

let complete () =
    let n = 300 in
    let es = List.concat (List.init n (fun i -> List.init n (fun j -> (i, n + j)))) in
    match B.saturate (adj (2 * n, es)) (List.init n Fun.id) with
    | Ok ms -> check int "a perfect matching" n (List.length ms)
    | Error _ -> fail "no matching"

(* ** Stable matchings, by brute force *)

(* An instance: the proposers 0 .. np - 1, the acceptors np .. np + na - 1,
   and the weights (u, v, w) of the edges u -> v, with no edge twice. *)
type inst = { np : int; na : int; ws : (int * int * int) list }

let proposers i = List.init i.np Fun.id
let acceptors i = List.init i.na (fun k -> i.np + k)

(* the weight of u -> v; both ways, if undirected *)
let weight ~directed i u v =
    match List.find_opt (fun (a, b, _) -> a = u && b = v) i.ws with
    | Some (_, _, w) -> Some w
    | None when not directed -> Option.map (fun (_, _, w) -> w) (List.find_opt (fun (a, b, _) -> a = v && b = u) i.ws)
    | None -> None

let wgraph i : int Adj.graph =
    let g = List.fold_left (fun g v -> Adj.add_vertex v g) Adj.empty (List.init (i.np + i.na) Fun.id) in
    List.fold_left (fun g (u, v, w) -> Adj.add_weight w u v g) g i.ws

let uwgraph i : int Uadj.graph =
    let g = List.fold_left (fun g v -> Uadj.add_vertex v g) Uadj.empty (List.init (i.np + i.na) Fun.id) in
    List.fold_left (fun g (u, v, w) -> Uadj.add_weight w u v g) g i.ws

(* [p] and [a] can be a pair *)
let rated ~directed i p a = weight ~directed i p a <> None && weight ~directed i a p <> None

(* [v] likes [x] better than its partner [m], or has none *)
let better ~directed i v x m =
    match m with
    | None -> true
    | Some m -> (match weight ~directed i v x, weight ~directed i v m with
                 | Some wx, Some wm -> wx > wm
                 | _ -> false)

let is_stable ~directed i ms =
    let partner_p p = List.assoc_opt p ms in
    let partner_a a = List.assoc_opt a (List.map (fun (p, a) -> (a, p)) ms) in
    List.for_all (fun (p, a) -> List.mem p (proposers i) && List.mem a (acceptors i) && rated ~directed i p a) ms
    && nodup (List.map fst ms) && nodup (List.map snd ms)
    && List.for_all (fun p -> List.for_all (fun a ->
           not (rated ~directed i p a
                && better ~directed i p a (partner_p p)
                && better ~directed i a p (partner_a a))) (acceptors i)) (proposers i)

(* every matching of pairs that can be *)
let matchings ~directed i =
    let rec go ps used = match ps with
        | [] -> [ [] ]
        | p :: rest ->
            go rest used
            @ List.concat_map (fun a ->
                  if List.mem a used || not (rated ~directed i p a) then []
                  else List.map (fun m -> (p, a) :: m) (go rest (a :: used))) (acceptors i) in
    go (proposers i) []

(* each proposer has the best partner it has in any stable matching *)
let is_optimal ~directed i ms =
    let score p m = match List.assoc_opt p m with
        | None -> min_int
        | Some a -> Option.get (weight ~directed i p a) in
    let stables = List.filter (is_stable ~directed i) (matchings ~directed i) in
    List.for_all (fun p -> List.for_all (fun m' -> score p ms >= score p m') stables) (proposers i)

let sorted ms = List.sort compare ms

(* the example in matching.mli *)
module Pref = Ordgraph.Make_ord (String)
module Sp   = Matching.Stable (Pref) (Int)

let doc_stable () =
    let g = Pref.(empty |> add_vertex "a" |> add_vertex "b"
                  |> add_vertex "x" |> add_vertex "y"
                  |> add_weight 2 "a" "x" |> add_weight 1 "a" "y"
                  |> add_weight 2 "b" "x" |> add_weight 1 "b" "y"
                  |> add_weight 1 "x" "a" |> add_weight 2 "x" "b"
                  |> add_weight 1 "y" "a" |> add_weight 2 "y" "b") in
    check strings "stable" [ ("b", "x"); ("a", "y") ] (Sp.stable g ~proposers:[ "a"; "b" ] ~acceptors:[ "x"; "y" ])

let stable_examples () =
    (* more proposers than acceptors: one is left over *)
    let i = { np = 3; na = 1; ws = [ (0, 3, 1); (1, 3, 1); (2, 3, 1); (3, 0, 1); (3, 1, 3); (3, 2, 2) ] } in
    check ints "one acceptor" [ (1, 3) ] (St.stable (wgraph i) ~proposers:(proposers i) ~acceptors:(acceptors i));
    (* an acceptor that does not rate a proposer will not take it *)
    let i = { np = 1; na = 1; ws = [ (0, 1, 5) ] } in
    check ints "not rated back" [] (St.stable (wgraph i) ~proposers:[ 0 ] ~acceptors:[ 1 ]);
    (* nobody to propose *)
    check ints "no proposers" [] (St.stable (wgraph i) ~proposers:[] ~acceptors:[ 1 ]);
    (* ranks: first choice 1, with the order reversed *)
    let module Rank = struct type t = int let compare a b = Int.compare b a end in
    let module R = Matching.Stable (Adj) (Rank) in
    let i = { np = 2; na = 2; ws = [ (0, 2, 1); (0, 3, 2); (1, 2, 1); (1, 3, 2);
                                     (2, 0, 2); (2, 1, 1); (3, 0, 1); (3, 1, 2) ] } in
    check ints "ranks" [ (0, 3); (1, 2) ]
        (sorted (R.stable (wgraph i) ~proposers:[ 0; 1 ] ~acceptors:[ 2; 3 ]))

(* the classic instance with a cycle of preferences: the proposers get their
   first choices, and the acceptors their last *)
let proposers_first () =
    let first = [ (0, 3); (1, 4); (2, 5) ] and second = [ (0, 4); (1, 5); (2, 3) ] in
    let ws = List.concat_map (fun (p, a) -> [ (p, a, 3); (a, p, 1) ]) first
             @ List.concat_map (fun (p, a) -> [ (p, a, 2); (a, p, 3) ]) second
             @ [ (0, 5, 1); (1, 3, 1); (2, 4, 1); (5, 0, 2); (3, 1, 2); (4, 2, 2) ] in
    let i = { np = 3; na = 3; ws } in
    check ints "proposers" first (sorted (St.stable (wgraph i) ~proposers:[ 0; 1; 2 ] ~acceptors:[ 3; 4; 5 ]));
    (* swapped, the acceptors propose, and get their first choices *)
    check ints "acceptors" [ (3, 2); (4, 0); (5, 1) ]
        (sorted (St.stable (wgraph i) ~proposers:[ 3; 4; 5 ] ~acceptors:[ 0; 1; 2 ]))

let large () =
    let n = 400 in
    (* every proposer likes the acceptors in the same order, and every
       acceptor the proposers: the k-th of each are a pair *)
    let ws = List.concat (List.init n (fun p -> List.init n (fun k ->
                 [ (p, n + k, n - k); (n + k, p, n - p) ]) |> List.concat)) in
    let i = { np = n; na = n; ws } in
    let ms = St.stable (wgraph i) ~proposers:(proposers i) ~acceptors:(acceptors i) in
    check bool "the k-th with the k-th" true (sorted ms = List.init n (fun k -> (k, n + k)))

(* ** The legacy Graph.Matching *)

module Lw = Graph.MakeGraph (struct type t = int type edge = float let compare = Int.compare end)
module Lm = Lw.Matching.Compute (Graph.Adapt (Float))

let lgraph i =
    let g = List.fold_left (fun g v -> Lw.add v g) Lw.empty (List.init (i.np + i.na) Fun.id) in
    List.fold_left (fun g (u, v, w) -> Lw.add_weight (Float.of_int w) u v g) g i.ws

let legacy_stable i =
    let m = Lm.galeshapely (lgraph i) (Lw.AdjSet.of_list (proposers i)) (Lw.AdjSet.of_list (acceptors i)) in
    sorted (List.map (fun (a, p) -> (p, a)) (Lw.EdgeSet.to_list m))

let legacy () =
    let x = (3, [ (0, 2); (1, 2) ]) in
    check bool "hall fails" false (Old.Matching.hall (old x) (Old.AdjSet.of_list [ 0; 1 ]));
    check bool "hall holds" true (Old.Matching.hall (old (3, [ (0, 2); (1, 2); (1, 0) ])) (Old.AdjSet.of_list [ 0; 1 ]));
    (* incomplete lists, and more proposers than acceptors: it used to raise *)
    let i = { np = 3; na = 1; ws = [ (0, 3, 1); (1, 3, 1); (2, 3, 1); (3, 0, 1); (3, 1, 3); (3, 2, 2) ] } in
    check ints "one acceptor" [ (1, 3) ] (legacy_stable i);
    let i = { np = 1; na = 1; ws = [ (0, 1, 5) ] } in
    check ints "not rated back" [] (legacy_stable i)

(* ** Properties, on random graphs *)

let print_graph (n, es) =
    Printf.sprintf "%d vertices: %s" n (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d->%d" u v) es))

(* a bipartite graph: the left vertices 0 .. nl - 1, and edges to the right
   ones nl .. nl + nr - 1; with the left ones *)
let bipartite = QCheck.make ~print:(fun (x, ls) -> print_graph x ^ " | left " ^ String.concat " " (List.map string_of_int ls))
    QCheck.Gen.(
        int_range 0 6 >>= fun nl -> int_range 0 6 >>= fun nr ->
        (if nl = 0 || nr = 0 then return []
         else list_size (int_bound (3 * nl)) (pair (int_bound (nl - 1)) (map (fun r -> nl + r) (int_bound (nr - 1)))))
        >>= fun es -> return ((nl + nr, List.sort_uniq compare es), List.init nl Fun.id))

(* any graph, and any list of vertices, some maybe twice or not in it *)
let general = QCheck.make ~print:(fun (x, ls) -> print_graph x ^ " | list " ^ String.concat " " (List.map string_of_int ls))
    QCheck.Gen.(
        int_range 1 8 >>= fun n ->
        list_size (int_bound (2 * n)) (pair (int_bound (n - 1)) (int_bound (n - 1))) >>= fun es ->
        list_size (int_bound 6) (int_bound n) >>= fun ls ->
        return ((n, List.sort_uniq compare es), ls))

let prop ?(count = 1000) name arb f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count ~name arb f)

let hall_right ~directed sat hall (x, ls) =
    let r = sat x ls in
    saturate_right ~directed x ls r
    && hall x ls = Result.is_ok r
    && hall x ls = hall_brute ~directed x ls

let bipartite_directed = hall_right ~directed:true (fun x -> B.saturate (adj x)) (fun x -> B.hall (adj x))
let bipartite_undirected = hall_right ~directed:false (fun x -> Ub.saturate (uadj x)) (fun x -> Ub.hall (uadj x))
let general_directed = hall_right ~directed:true (fun x -> B.saturate (adj x)) (fun x -> B.hall (adj x))
let general_undirected = hall_right ~directed:false (fun x -> Ub.saturate (uadj x)) (fun x -> Ub.hall (uadj x))
let arc_lists = hall_right ~directed:true (fun x -> Ab.saturate (arc x)) (fun x -> Ab.hall (arc x))
(* [maximum] gives a matching from [ls], as large as any, which saturates
   [ls] exactly when Hall's condition holds *)
let maximum_right ~directed maxi hall (x, ls) =
    let ms = maxi x ls in
    is_partial ~directed x ls ms
    && List.length ms = max_brute ~directed x ls
    && (List.length ms = List.length (undup ls)) = hall x ls

let maximum_directed = maximum_right ~directed:true (fun x -> B.maximum (adj x)) (fun x -> B.hall (adj x))
let maximum_undirected = maximum_right ~directed:false (fun x -> Ub.maximum (uadj x)) (fun x -> Ub.hall (uadj x))
let maximum_arcs = maximum_right ~directed:true (fun x -> Ab.maximum (arc x)) (fun x -> Ab.hall (arc x))

let legacy_hall (x, ls) = Old.Matching.hall (old x) (Old.AdjSet.of_list ls) = B.hall (adj x) ls

(* An instance: each proposer and acceptor rates some of the other side.
   [distinct]: no two edges weigh the same, so there are no ties. *)
let instance ~distinct ~directed = QCheck.make
    ~print:(fun i -> Printf.sprintf "%d proposers, %d acceptors: %s" i.np i.na
               (String.concat " " (List.map (fun (u, v, w) -> Printf.sprintf "%d->%d:%d" u v w) i.ws)))
    QCheck.Gen.(
        int_range 0 4 >>= fun np -> int_range 0 4 >>= fun na ->
        let ps = List.init np Fun.id and accs = List.init na (fun k -> np + k) in
        let pairs = List.concat_map (fun p -> List.concat_map (fun a ->
                        if directed then [ (p, a); (a, p) ] else [ (p, a) ]) accs) ps in
        (* most pairs are there, some not *)
        flatten_list (List.map (fun e -> map (fun keep -> (e, keep)) (oneof_weighted [ (4, return true); (1, return false) ])) pairs)
        >>= fun kept ->
        let es = List.filter_map (fun (e, keep) -> if keep then Some e else None) kept in
        (if distinct then shuffle_list (List.init (List.length es) Fun.id) else flatten_list (List.map (fun _ -> int_bound 2) es))
        >>= fun ws -> return { np; na; ws = List.map2 (fun (u, v) w -> (u, v, w)) es ws })

let stable_right ~directed f i = is_stable ~directed i (f i)

let gs i = St.stable (wgraph i) ~proposers:(proposers i) ~acceptors:(acceptors i)
let ugs i = Ust.stable (uwgraph i) ~proposers:(proposers i) ~acceptors:(acceptors i)

let directed_stable = stable_right ~directed:true gs
let directed_optimal i = is_optimal ~directed:true i (gs i)
let undirected_stable = stable_right ~directed:false ugs
let undirected_optimal i = is_optimal ~directed:false i (ugs i)
let any_order i =
    sorted (gs i) = sorted (St.stable (wgraph i) ~proposers:(List.rev (proposers i)) ~acceptors:(acceptors i))
let legacy_same i = legacy_stable i = sorted (gs i)
let legacy_ties = stable_right ~directed:true legacy_stable

let () =
    run "Matching" [
        "hall", [
            test_case "matching.mli" `Quick doc_hall;
            test_case "small graphs" `Quick small;
            test_case "a long augmenting path" `Quick long_chain;
            test_case "a complete bipartite graph" `Quick complete;
        ];
        "maximum", [
            test_case "matching.mli" `Quick doc_maximum;
            test_case "a large graph" `Quick maximum_large;
        ];
        "stable", [
            test_case "matching.mli" `Quick doc_stable;
            test_case "small graphs" `Quick stable_examples;
            test_case "the best for the proposers" `Quick proposers_first;
            test_case "a large graph" `Quick large;
        ];
        "legacy", [ test_case "Graph.Matching" `Quick legacy ];
        "hall properties", [
            prop "bipartite: a matching, or why not" bipartite bipartite_directed;
            prop "bipartite, undirected" bipartite bipartite_undirected;
            prop "any graph, any list" general general_directed;
            prop "any graph, undirected" general general_undirected;
            prop "arc lists" general arc_lists;
            prop ~count:300 "legacy hall: the same answer" bipartite legacy_hall;
        ];
        "maximum properties", [
            prop "bipartite: as large as any" bipartite maximum_directed;
            prop "bipartite, undirected" bipartite maximum_undirected;
            prop "any graph, any list" general maximum_directed;
            prop "any graph, undirected" general maximum_undirected;
            prop "arc lists" general maximum_arcs;
        ];
        "stable properties", [
            prop "stable, with ties" (instance ~distinct:false ~directed:true) directed_stable;
            prop "stable, no ties" (instance ~distinct:true ~directed:true) directed_stable;
            prop "the best for the proposers" (instance ~distinct:true ~directed:true) directed_optimal;
            prop "undirected: stable, with ties" (instance ~distinct:false ~directed:false) undirected_stable;
            prop "undirected: the best for the proposers" (instance ~distinct:true ~directed:false) undirected_optimal;
            prop "the order of the proposers does not matter" (instance ~distinct:true ~directed:true) any_order;
            prop "legacy galeshapely: the same, with no ties" (instance ~distinct:true ~directed:true) legacy_same;
            prop "legacy galeshapely: stable, with ties" (instance ~distinct:false ~directed:true) legacy_ties;
        ];
    ]
