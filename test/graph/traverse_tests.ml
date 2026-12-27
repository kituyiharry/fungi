(* Traverse: breadth-first, depth-first, and any other frontier. The proofs are in
   rocq-fungi/src/theory/algo/traverse, and hold for every frontier; these tests
   check the extracted code and the wrapper on real graphs, with frontiers of
   OCaml's and of our own. They also check what is not proved: that a queue
   gives shortest distances, that a stack gives the order of a recursive
   depth-first search, and that both agree with Graph.bfs and Graph.dfs. *)

open Fungi
open Fungi_legacy
open Alcotest

(* Adj, Uadj, Old (the library's first graph, whose traversals are not verified)
   and the graphs over them are in fixtures.ml *)
open Fixtures

(* frontiers of our own: a stack, as in traverse.mli, and one that takes items
   from the middle, so that its order is neither a queue's nor a stack's *)
module My_stack = struct
    type 'a t = 'a list
    let empty () = []
    let push x s = x :: s
    let pop = function [] -> None | x :: s -> Some (x, s)
end
module Middle = struct
    type 'a t = 'a list
    let empty () = []
    let push x s = x :: s
    let pop s = match s with
        | [] -> None
        | _  -> let i = List.length s / 2 in
                Some (List.nth s i, List.filteri (fun j _ -> j <> i) s)
end

module Bfs  = Traverse.Bfs (Adj)
module Dfs  = Traverse.Dfs (Adj)
module Qbfs = Traverse.Make (Traverse.Queue) (Adj)
module Sdfs = Traverse.Make (Traverse.Stack) (Adj)
module Mine = Traverse.Make (My_stack) (Adj)
module Mid  = Traverse.Make (Middle) (Adj)
module Ubfs = Traverse.Bfs (Uadj)
module Udfs = Traverse.Dfs (Uadj)

(* every traversal of Adj, by name *)
let all : (string * (unit Adj.graph -> int list -> (int option * int) list)) list = [
    "Bfs", Bfs.visits; "Dfs", Dfs.visits; "Queue", Qbfs.visits; "Stack", Sdfs.visits;
    "My_stack", Mine.visits; "Middle", Mid.visits ]

let ints = list int
let pairs = list (pair (option int) int)

(* ** The reference answers, worked out without a traversal *)

(* what can be reached from [starts]: add successors until nothing changes *)
let reachable succs n starts =
    let r = Array.make n false in
    List.iter (fun s -> r.(s) <- true) starts;
    let changed = ref true in
    while !changed do
        changed := false;
        for u = 0 to n - 1 do
            if r.(u) then List.iter (fun v -> if not r.(v) then (r.(v) <- true; changed := true)) (succs u)
        done
    done;
    List.filter (fun v -> r.(v)) (List.init n Fun.id)

(* the fewest edges from [s] to each vertex: relax every edge, n times *)
let distances succs n s =
    let d = Array.make n max_int in
    d.(s) <- 0;
    for _ = 1 to n do
        for u = 0 to n - 1 do
            if d.(u) < max_int then List.iter (fun v -> d.(v) <- min d.(v) (d.(u) + 1)) (succs u)
        done
    done;
    d

(* a recursive depth-first search, which follows the edges of a vertex from the
   last to the first *)
let recursive_dfs succs n starts =
    let seen = Array.make n false in
    let out = ref [] in
    let rec go p v =
        if not seen.(v) then begin
            seen.(v) <- true;
            out := (p, v) :: !out;
            List.iter (go (Some v)) (List.rev (succs v))
        end in
    List.iter (go None) starts;
    List.rev !out

(* Graph.bfs and Graph.dfs, from one vertex: the order of the visits *)
let old_order traverse g s =
    List.rev (traverse (fun _ c -> { c with Old.acc = c.Old.elt :: c.Old.acc }) (fun _ c -> c) g s [])

(* ** Examples *)

let unit_tests = [
    test_case "diamond, breadth-first" `Quick (fun () ->
        check pairs "visits" [ (None, 0); (Some 0, 1); (Some 0, 2); (Some 1, 3) ]
            (Bfs.visits (adj diamond) [0]));
    test_case "diamond, depth-first" `Quick (fun () ->
        check pairs "visits" [ (None, 0); (Some 0, 2); (Some 2, 3); (Some 0, 1) ]
            (Dfs.visits (adj diamond) [0]));
    test_case "OCaml's Queue and Stack give the same" `Quick (fun () ->
        let g = adj diamond in
        check pairs "queue" (Bfs.visits g [0]) (Qbfs.visits g [0]);
        check pairs "stack" (Dfs.visits g [0]) (Sdfs.visits g [0]);
        check pairs "my stack" (Dfs.visits g [0]) (Mine.visits g [0]));
    test_case "fold counts, fold_until stops" `Quick (fun () ->
        let g = adj diamond in
        check int "all" 4 (Bfs.fold (fun _ _ n -> n + 1) g [0] 0);
        check int "before 2" 2
            (Bfs.fold_until (fun _ v n -> if v = 2 then Traverse.Stop n else Traverse.Continue (n + 1)) g [0] 0);
        let seen = ref [] in
        ignore (Dfs.fold_until (fun _ v () -> seen := v :: !seen; if v = 2 then Traverse.Stop () else Traverse.Continue ())
                    g [0] ());
        check ints "stops at 2" [ 2; 0 ] !seen);
    test_case "from part of the graph" `Quick (fun () ->
        let g = adj diamond in
        check ints "from 1" [ 1; 3 ] (Bfs.order g [1]);
        check ints "from 3" [ 3 ] (Dfs.order g [3]);
        check ints "from none" [] (Bfs.order g []));
    test_case "from every vertex: a forest" `Quick (fun () ->
        (* 0 -> 1, and 2 -> 3, 3 -> 2 *)
        let g = adj (5, [ (0, 1); (2, 3); (3, 2) ]) in
        let all = Adj.vertices_of g in
        check pairs "bfs" [ (None, 0); (Some 0, 1); (None, 2); (Some 2, 3); (None, 4) ] (Bfs.visits g all);
        check pairs "dfs" [ (None, 0); (Some 0, 1); (None, 2); (Some 2, 3); (None, 4) ] (Dfs.visits g all));
    test_case "a cycle back to the start is not visited again" `Quick (fun () ->
        let g = adj (3, [ (0, 1); (1, 2); (2, 0) ]) in
        check ints "bfs" [ 0; 1; 2 ] (Bfs.order g [0]);
        check ints "dfs" [ 0; 1; 2 ] (Dfs.order g [0]));
    test_case "undirected" `Quick (fun () ->
        (* 0 - 1 - 2, 0 - 3 *)
        let g = uadj (4, [ (0, 1); (1, 2); (0, 3) ]) in
        check pairs "bfs" [ (None, 1); (Some 1, 0); (Some 1, 2); (Some 0, 3) ] (Ubfs.visits g [1]);
        check pairs "dfs" [ (None, 1); (Some 1, 2); (Some 1, 0); (Some 0, 3) ] (Udfs.visits g [1]));
    test_case "the same as Graph.bfs and Graph.dfs" `Quick (fun () ->
        check ints "bfs" (old_order Old.bfs (old diamond) 0) (Bfs.order (adj diamond) [0]);
        check ints "dfs" (old_order Old.dfs (old diamond) 0) (Dfs.order (adj diamond) [0]));
]

(* a path of 200,000 vertices, through a view of its own: the traversals are
   loops, and take no stack *)
module Line = struct
    type elt      = int
    type 'w graph = int
    let compare = Int.compare
    let kind    = View.Directed
    let vertices_of n = List.init n Fun.id
    let succs_of n v  = if v + 1 < n then [ v + 1 ] else []
end
module Lbfs = Traverse.Bfs (Line)
module Ldfs = Traverse.Dfs (Line)

let long_path () =
    let n = 200_000 in
    check int "bfs" n (Lbfs.fold (fun _ _ k -> k + 1) n [0] 0);
    check int "dfs" n (Ldfs.fold (fun _ _ k -> k + 1) n [0] 0);
    check (option int) "last" (Some (n - 1)) (Ldfs.fold (fun _ v _ -> Some v) n [0] None)

(* ** Properties, on random graphs *)

let print (n, es, starts) =
    Printf.sprintf "%d vertices, from [%s]: %s" n
        (String.concat "; " (List.map string_of_int starts))
        (String.concat " " (List.map (fun (u, v) -> Printf.sprintf "%d->%d" u v) es))

let graph = QCheck.make ~print QCheck.Gen.(
    int_range 1 9 >>= fun n ->
    list_size (int_bound (2 * n)) (pair (int_bound (n - 1)) (int_bound (n - 1))) >>= fun es ->
    list_size (int_range 1 3) (int_bound (n - 1)) >>= fun starts ->
    return (n, es, starts))

let prop name f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name graph f)

let succs_of g = Adj.succs_of g

(* what the proofs say, for one traversal *)
let right visits (n, es, starts) =
    let g = adj (n, es) in
    let vs = visits g starts in
    let order = List.map snd vs in
    let rec parents before = function
        | [] -> true
        | (None, v) :: l   -> List.mem v starts && parents (v :: before) l
        | (Some u, v) :: l -> List.mem u before && List.mem v (succs_of g u) && parents (v :: before) l in
    List.length (List.sort_uniq compare order) = List.length order
    && List.sort compare order = reachable (succs_of g) n starts
    && parents [] vs

let props = List.map (fun (name, visits) -> prop (name ^ ": what is proved") (right visits)) all @ [
    prop "Queue = Bfs, Stack = Dfs" (fun (n, es, starts) ->
        let g = adj (n, es) in
        Qbfs.visits g starts = Bfs.visits g starts && Sdfs.visits g starts = Dfs.visits g starts);
    prop "Bfs: each vertex one edge further than its parent" (fun (n, es, starts) ->
        let g = adj (n, es) in
        let s = List.hd starts in
        let d = distances (succs_of g) n s in
        let vs = Bfs.visits g [s] in
        List.for_all (function (None, v) -> d.(v) = 0 | (Some u, v) -> d.(v) = d.(u) + 1) vs
        && (let ds = List.map (fun (_, v) -> d.(v)) vs in ds = List.sort compare ds));
    prop "Dfs = a recursive depth-first search" (fun (n, es, starts) ->
        let g = adj (n, es) in
        Dfs.visits g starts = recursive_dfs (succs_of g) n starts);
    prop "undirected: what can be reached, each once" (fun (n, es, starts) ->
        let g = uadj (n, es) in
        let order t = List.sort compare (t g starts) in
        let r = reachable (Uadj.succs_of g) n starts in
        order Ubfs.order = r && order Udfs.order = r);
    (* Graph.bfs visits its start again if an edge leads back to it, so leave
       those edges out *)
    prop "the same as Graph.bfs and Graph.dfs" (fun (n, es, starts) ->
        let s = List.hd starts in
        let es = List.filter (fun (_, v) -> v <> s) es in
        old_order Old.bfs (old (n, es)) s = Bfs.order (adj (n, es)) [s]
        && old_order Old.dfs (old (n, es)) s = Dfs.order (adj (n, es)) [s]);
]

let () =
    run "Traverse" [
        "examples",   unit_tests;
        "long",       [ test_case "path" `Quick long_path ];
        "properties", props;
    ]
