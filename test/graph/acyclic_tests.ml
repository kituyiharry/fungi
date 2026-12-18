(* Acyclic: finding a cycle, in directed and undirected graphs. The proofs are in
   src/theory/algo/acyclic; these tests check the extracted code, and the wrapper,
   on real graphs. A cycle that is found is checked against the definition, and
   "acyclic" against other ways to tell that don't search for a cycle. *)

open Fungi
open Alcotest

(* these have a view as they are... *)
module Adj  = Ordgraph.Make_ord (Int)
module Uadj = Ordgraph.Make_undirected (Int)

(* ...and these need an order and a kind *)
module Arc  = struct
    include Arcgraph.Make (Int)
    let compare = Int.compare
    let kind    = View.Directed
end
module Uarc = struct
    include Ugraph.Make (Arcgraph.Make (Int))
    let compare  = Int.compare
    let kind     = View.Undirected
    let succs_of = neighbours_of
end

(* two representations with no proofs: a matrix of booleans, and the library's
   first graph, whose algorithms are not verified. They are stored the same way
   for both kinds. *)
module type Kind = sig val kind : View.kind end
module Grid (K : Kind) = struct
    type elt      = int
    type 'w graph = bool array array
    let compare = Int.compare
    let kind    = K.kind
    let vertices_of g = List.init (Array.length g) Fun.id
    let succs_of g u  = List.filter (fun v -> g.(u).(v)) (vertices_of g)
end
module Old = Graph.MakeGraph (struct type t = int type edge = unit let compare = Int.compare end)
module Old_view (K : Kind) = struct
    type elt      = int
    type 'w graph = Old.adj Old.NodeMap.t
    let compare = Int.compare
    let kind    = K.kind
    let vertices_of g   = List.map fst (Old.NodeMap.bindings g)
    let succs_of g u    = Old.AdjSet.to_list (Old.outgoingof u g)
end

module One = struct let kind = View.Directed end
module Two = struct let kind = View.Undirected end

module Adj_cycle   = Acyclic.Make (Adj)
module Arc_cycle   = Acyclic.Make (Arc)
module Grid_cycle  = Acyclic.Make (Grid (One))
module Old_cycle   = Acyclic.Make (Old_view (One))

module Uadj_cycle  = Acyclic.Make (Uadj)
module Uarc_cycle  = Acyclic.Make (Uarc)
module Ugrid_cycle = Acyclic.Make (Grid (Two))
module Uold_cycle  = Acyclic.Make (Old_view (Two))

(* vertices 0 to n - 1, and the edges es *)
let fold add_vertex add_edge empty (n, es) =
    let g = List.fold_left (fun g v -> add_vertex v g) empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v) -> add_edge u v g) g es

let adj  x = fold Adj.add_vertex  Adj.add_edge  Adj.empty  x
let arc  x = fold Arc.add_vertex  Arc.add_edge  Arc.empty  x
let uadj x = fold Uadj.add_vertex Uadj.add_edge Uadj.empty x
let uarc x = fold Uarc.add_vertex Uarc.add_edge Uarc.empty x
let old  x = fold Old.add Old.add_edge Old.empty x
let uold x = fold Old.add (fun u v g -> Old.add_edge v u (Old.add_edge u v g)) Old.empty x

let grid (n, es) =
    let g = Array.make_matrix n n false in
    List.iter (fun (u, v) -> g.(u).(v) <- true) es; g
let ugrid (n, es) = grid (n, es @ List.map (fun (u, v) -> (v, u)) es)

(* ---- by hand ---- *)

let directed name expected x = test_case name `Quick (fun () ->
    check (option (list int)) name expected (Adj_cycle.find_cycle (adj x));
    check bool "is_acyclic" (expected = None) (Adj_cycle.is_acyclic (adj x)))

let undirected name expected x = test_case name `Quick (fun () ->
    check (option (list int)) name expected (Uadj_cycle.find_cycle (uadj x));
    check bool "is_acyclic" (expected = None) (Uadj_cycle.is_acyclic (uadj x)))

let diamond = (4, [ (0, 1); (0, 2); (1, 3); (2, 3) ])

(* the search goes as deep as the path is long *)
let long_path () =
    let n = 50_000 in
    let path = (n, List.init (n - 1) (fun i -> (i, i + 1))) in
    check bool "directed"   true (Adj_cycle.is_acyclic  (adj path));
    check bool "undirected" true (Uadj_cycle.is_acyclic (uadj path));
    let round = (n, (n - 1, 0) :: snd path) in
    check (option int) "closed" (Some n)
        (Option.map List.length (Uadj_cycle.find_cycle (uadj round)))

(* ---- other ways to tell ---- *)

(* a directed graph is acyclic when no vertex reaches itself *)
let reaches_itself (n, es) =
    let r = grid (n, es) in
    for k = 0 to n - 1 do
        for i = 0 to n - 1 do
            for j = 0 to n - 1 do
                if r.(i).(k) && r.(k).(j) then r.(i).(j) <- true
            done
        done
    done;
    List.exists (fun v -> r.(v).(v)) (List.init n Fun.id)

(* an undirected graph is acyclic when each edge, as it is added, joins two parts
   that were apart *)
let joins_twice (n, es) =
    let part = Array.init n Fun.id in
    let es = List.sort_uniq compare (List.map (fun (u, v) -> (min u v, max u v)) es) in
    List.exists (fun (u, v) ->
        let a = part.(u) and b = part.(v) in
        Array.iteri (fun i p -> if p = a then part.(i) <- b) part;
        a = b) es

(* the definition of a cycle *)
let is_cycle has_edge c = match c with
    | []     -> false
    | x :: _ ->
        let rec walk = function
            | u :: (v :: _ as l) -> has_edge u v && walk l
            | [ z ]              -> has_edge z x
            | []                 -> false
        in walk c && List.length (List.sort_uniq compare c) = List.length c

(* ---- random graphs ---- *)

let print (n, es) =
    Printf.sprintf "%d vertices: %s" n
        (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d-%d" u v) es))

let shrink (n, es) yield = QCheck.Shrink.list es (fun es -> yield (n, es))

(* few enough edges that about half of the graphs are acyclic *)
let graph most = QCheck.make ~print ~shrink QCheck.Gen.(
    int_range 1 8 >>= fun n ->
    int_range 0 (most n) >>= fun m ->
    list_size (return m) (pair (int_bound (n - 1)) (int_bound (n - 1))) >|= fun es -> (n, es))

let sparse = graph (fun n -> n + 1)
let usparse = graph (fun n -> n)

(* every edge goes to a higher vertex, in a random numbering *)
let dag = QCheck.make ~print QCheck.Gen.(
    int_range 2 9 >>= fun n ->
    shuffle_list (List.init n Fun.id) >>= fun names ->
    list_size (int_bound 20) (pair (int_bound (n - 1)) (int_bound (n - 1))) >|= fun es ->
    let name = List.nth names in
    (n, List.filter_map (fun (u, v) ->
        if u = v then None else Some (name (min u v), name (max u v))) es))

(* each vertex but the first is joined to an earlier one *)
let tree = QCheck.make ~print QCheck.Gen.(
    int_range 3 9 >>= fun n ->
    shuffle_list (List.init n Fun.id) >>= fun names ->
    flatten_list (List.init (n - 1) (fun i -> int_bound i >|= fun j -> (i + 1, j))) >|= fun es ->
    (n, List.map (fun (u, v) -> (List.nth names u, List.nth names v)) es))

let prop name arb f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name arb f)

let same = function [] -> true | a :: l -> List.for_all (Bool.equal a) l

let directed_props = [
    prop "acyclic when nothing reaches itself" sparse (fun x ->
        Adj_cycle.is_acyclic (adj x) = not (reaches_itself x));
    prop "what is found is a cycle" sparse (fun x ->
        let g = adj x in
        match Adj_cycle.find_cycle g with
        | Some c -> is_cycle (Adj.has_edge g) c
        | None   -> true);
    prop "the same in every representation" sparse (fun x ->
        same [ Adj_cycle.is_acyclic (adj x);   Arc_cycle.is_acyclic (arc x);
               Grid_cycle.is_acyclic (grid x); Old_cycle.is_acyclic (old x) ]);
    prop "the same as Graph.is_acyclic" sparse (fun x ->
        Adj_cycle.is_acyclic (adj x) = Old.is_acyclic (old x));
    prop "edges that all go one way" dag (fun x -> Adj_cycle.is_acyclic (adj x));
    prop "removing an edge makes no cycle" dag (fun (n, es) ->
        List.for_all (fun (u, v) ->
            Adj_cycle.is_acyclic (Adj.remove_edge u v (adj (n, es)))) es);
]

let undirected_props = [
    prop "acyclic when no edge joins a part twice" usparse (fun x ->
        Uadj_cycle.is_acyclic (uadj x) = not (joins_twice x));
    prop "what is found is a cycle" usparse (fun x ->
        let g = uadj x in
        match Uadj_cycle.find_cycle g with
        | Some c -> is_cycle (Uadj.has_edge g) c && List.length c <> 2
        | None   -> true);
    prop "the same in every representation" usparse (fun x ->
        same [ Uadj_cycle.is_acyclic (uadj x);   Uarc_cycle.is_acyclic (uarc x);
               Ugrid_cycle.is_acyclic (ugrid x); Uold_cycle.is_acyclic (uold x) ]);
    prop "a tree" tree (fun x -> Uadj_cycle.is_acyclic (uadj x));
    prop "a tree with one more edge" tree (fun (n, es) ->
        let g = uadj (n, es) in
        List.for_all (fun u -> List.for_all (fun v ->
            Uadj.has_edge g u v || not (Uadj_cycle.is_acyclic (Uadj.add_edge u v g)))
            (List.init n Fun.id)) (List.init n Fun.id));
    prop "read as directed, any edge is a cycle" usparse (fun x ->
        Adj_cycle.is_acyclic (Uadj.to_directed (uadj x)) = (snd x = []));
]

let () =
    run "Acyclic" [
        "directed", [
            directed "empty"               None               (0, []);
            directed "no edges"            None               (3, []);
            directed "a path"              None               (3, [ (0, 1); (1, 2) ]);
            directed "two ways down"       None               diamond;
            directed "to itself"           (Some [ 1 ])       (2, [ (0, 1); (1, 1) ]);
            directed "there and back"      (Some [ 0; 1 ])    (2, [ (0, 1); (1, 0) ]);
            directed "a triangle"          (Some [ 0; 1; 2 ]) (3, [ (0, 1); (1, 2); (2, 0) ]);
            directed "after a path"        (Some [ 2; 3 ])    (4, [ (0, 1); (1, 2); (2, 3); (3, 2) ]);
            directed "in the second part"  (Some [ 2; 3 ])    (4, [ (0, 1); (2, 3); (3, 2) ]);
        ];
        "undirected", [
            undirected "empty"              None                  (0, []);
            undirected "one edge"           None                  (2, [ (0, 1) ]);
            undirected "one edge, twice"    None                  (2, [ (0, 1); (1, 0) ]);
            undirected "a star"             None                  (4, [ (0, 1); (0, 2); (0, 3) ]);
            undirected "to itself"          (Some [ 1 ])          (2, [ (0, 1); (1, 1) ]);
            undirected "a triangle"         (Some [ 0; 1; 2 ])    (3, [ (0, 1); (1, 2); (2, 0) ]);
            undirected "down and up"        (Some [ 0; 1; 3; 2 ]) diamond;
            undirected "in the second part" (Some [ 2; 3; 4 ])    (5, [ (0, 1); (2, 3); (3, 4); (4, 2) ]);
        ];
        "long",                  [ test_case "path" `Quick long_path ];
        "directed, at random",   directed_props;
        "undirected, at random", undirected_props;
    ]
