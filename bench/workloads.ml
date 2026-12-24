(* The workloads that the benchmarks (bench.ml) and the profiles (profile.ml)
   run: the code extracted from Rocq, through the modules that wrap it, on
   graphs of a given size. The heap workloads run the same work on three
   priority queues, side by side: Fibheap, Binheap, a binary heap, and the
   legacy Heap.MakeFibHeap. The union-find workloads, in the same way, run
   Disjoint and the legacy Unionfind.MakeDisjointSet, the spanning tree
   workloads Span and the legacy Graph.Span, the toposort ones Toposort
   and the legacy Graph.toposort, the clique ones Clique and the legacy
   Graph.Cluster, each with and without its pivot, the Euler ones Euler
   and the legacy Graph.Path.hierholzer, and the shortest-path ones Shortest
   and the legacy Graph.Path.dijkstra and bellmanford, Shortest.All and
   the legacy Graph.Path.floydwarshall, the strongly connected component
   ones Scc and the legacy Graph.Scc, the matching ones Matching and the
   legacy Graph.Matching, and the maximum flow ones Flow and the legacy
   Graph.Flow.

   Each workload builds its input once, in [prepare], outside what is measured,
   and returns the function to measure. The graphs are random but fixed: the
   same size gives the same graph, every run.

   This file is compiled twice: here, against the library, and in landmarks/,
   against a copy of the library that records every call. *)

open Fungi
open Fungi_legacy

module Adj  = Ordgraph.Make_ord (Int)
module Uadj = Ordgraph.Make_undirected (Int)   (* Ugraph.MakeOrd *)
module Ugen = Ugraph.Make (Adj)                (* the same, without the order *)
module Arc  = Arcgraph.Make (Int)

module Conv   = Convert.Make (Adj) (Arc)
module Mat    = Convert.Make_matrix (Adj)
module Cycle  = Acyclic.Make (Adj)
module Ucycle = Acyclic.Make (Uadj)
module Topo   = Toposort.Make (Adj)
module Groups = Clique.Make (Uadj)
module Walk   = Euler.Make (Adj)
module Uwalk  = Euler.Make (Uadj)
module Comps  = Scc.Make (Adj)
module Pairs  = Matching.Bipartite (Adj)
module Stab   = Matching.Stable (Adj) (Int)
module Bfs    = Traverse.Bfs (Adj)
module Dfs    = Traverse.Dfs (Adj)
module Qbfs   = Traverse.Make (Traverse.Queue) (Adj)
module Sdfs   = Traverse.Make (Traverse.Stack) (Adj)
module Lap    = Laplacian.Make (Int)
module Io     = Serde.Make (Serde.Int) (Serde.Int) (Adj)
module Uio    = Serde.Make_undirected (Serde.Int) (Serde.Int) (Uadj)

module Elem = struct
    type t = int
    let leb (x : int) y = x <= y
    let equal = Int.equal
end
module Fib    = Fibheap.Make (Elem)
module Bin    = Binheap.Make (Elem)
module Legacy = Heap.MakeFibHeap (Heap.Adapt (Int))

module Tree     = Span.Make (Uadj) (Int)
module Old      = Graph.MakeGraph (struct type t = int type edge = int let compare = Int.compare end)
module Old_span = Old.Span (Graph.Adapt (Int))
module Paths    = Shortest.Make (Adj) (Int)
module All_paths = Shortest.All.Make (Adj) (Int)
module Old_path = Old.Path.Compute (Graph.Adapt (Int))
module Old_match = Old.Matching.Compute (Graph.Adapt (Int))
module Flows    = Flow.Make (Adj) (Int)
module Flows_z  = Flow.Make (Adj) (Z)   (* Zarith: exact integers *)
module Flows_q  = Flow.Make (Adj) (Q)   (* Zarith: exact rationals *)
module Old_flow = Old.Flow (Graph.Adapt (Int))

module Dsu    = Disjoint.Make (Int) (Map.Make (Int)) (Parray)
module Oldsu  = Unionfind.MakeDisjointSet (struct
    type t = int
    let equal = Int.equal
    let hash = Hashtbl.hash
end)

type t = {
    name    : string;              (* group/name *)
    doc     : string;
    sizes   : int list;            (* the sizes to benchmark *)
    profile : int;                 (* the size to profile *)
    prepare : int -> unit -> unit; (* the input of a size, then the work *)
}

(* ---- inputs ---- *)

(* about four random edges per vertex, between vertices 0 to n - 1 *)
let random_edges n =
    let st = Random.State.make [| n |] in
    List.init (4 * n) (fun _ -> (Random.State.int st n, Random.State.int st n))

(* edges that only go from a vertex to a greater one: no cycle *)
let forward_edges n =
    List.filter_map (fun (u, v) -> if u < v then Some (u, v) else if v < u then Some (v, u) else None)
        (random_edges n)

(* a random tree: each vertex after 0 is joined to one before it *)
let tree_edges n =
    let st = Random.State.make [| n |] in
    List.init (max 0 (n - 1)) (fun i -> (Random.State.int st (i + 1), i + 1))

let build add_vertex add_edge empty n es =
    let g = List.fold_left (fun g v -> add_vertex v g) empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v) -> add_edge u v g) g es

let adj n es : unit Adj.graph   = build Adj.add_vertex  Adj.add_edge  Adj.empty  n es
let uadj n es : unit Uadj.graph = build Uadj.add_vertex Uadj.add_edge Uadj.empty n es
let ugen n es : unit Ugen.graph = build Ugen.add_vertex Ugen.add_edge Ugen.empty n es
let arc n es : unit Arc.graph   = build Arc.add_vertex  Arc.add_edge  Arc.empty  n es

(* the random graph, each edge weighted by the sum of its ends *)
let wadj n es : int Adj.graph =
    build Adj.add_vertex (fun u v -> Adj.add_weight (u + v) u v) Adj.empty n es
let wuadj n es : int Uadj.graph =
    build Uadj.add_vertex (fun u v -> Uadj.add_weight (u + v) u v) Uadj.empty n es

(* a connected undirected graph for the spanning trees: a random tree, so
   that Prim's reaches every vertex, and the random edges, about five edges
   per vertex in all, each with a random weight. The same edges, as an Uadj
   graph and as a legacy Graph, both ways. *)
let span_edges n =
    let st = Random.State.make [| n; 7 |] in
    List.map (fun (u, v) -> (u, v, Random.State.int st 1_000)) (tree_edges n @ random_edges n)

let span_uadj n es : int Uadj.graph =
    let g = List.fold_left (fun g v -> Uadj.add_vertex v g) Uadj.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Uadj.add_weight w u v g) g es

let span_old n es =
    let g = List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Old.add_weight2 w u v g) g es

let span_sizes = [ 1_000; 10_000 ]

(* a directed graph for the shortest paths: the random tree, each edge from
   the vertex before to the one after, so that 0 reaches every vertex, and the
   random edges, about five edges per vertex in all, each with a random weight
   from 0 to 999. The same edges, as an Adj graph and as a legacy Graph. *)
let path_edges n =
    let st = Random.State.make [| n; 17 |] in
    List.map (fun (u, v) -> (u, v, Random.State.int st 1_000)) (tree_edges n @ random_edges n)

let path_adj n es : int Adj.graph =
    let g = List.fold_left (fun g v -> Adj.add_vertex v g) Adj.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Adj.add_weight w u v g) g es

let path_old n es =
    let g = List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Old.add_weight w u v g) g es

let path_sizes = [ 1_000; 10_000 ]

(* between every two vertices: n^3 for Floyd-Warshall, so smaller graphs *)
let all_sizes = [ 100; 300 ]

(* each pair of vertices joined with probability 1/2: a dense graph, with
   many maximal cliques *)
let dense_edges n =
    let st = Random.State.make [| n; 11 |] in
    List.concat (List.init n (fun u ->
        List.filter_map (fun v -> if v > u && Random.State.bool st then Some (u, v) else None)
            (List.init n Fun.id)))

(* the same undirected graph as a legacy Graph: each edge both ways *)
let uold n es = build Old.add (fun u v g -> Old.add_edge v u (Old.add_edge u v g)) Old.empty n es

let clique_sizes = [ 1_000; 10_000 ]
let dense_sizes  = [ 30; 50 ]

(* a graph with an Eulerian circuit: the vertices in a random order, each
   joined to the four after it, round the end. Directed, one edge leaves each
   vertex and one arrives for each of the four; undirected, each vertex has
   eight neighbours. 4n edges, all different when n > 8. *)
let euler_edges n =
    let st = Random.State.make [| n; 13 |] in
    let p = Array.init n Fun.id in
    for i = n - 1 downto 1 do
        let j = Random.State.int st (i + 1) in
        let t = p.(i) in p.(i) <- p.(j); p.(j) <- t
    done;
    List.concat_map (fun s -> List.init n (fun j -> (p.(j), p.((j + s) mod n)))) [ 1; 2; 3; 4 ]

let euler_sizes = [ 1_000; 10_000 ]

(* about one random edge per vertex: many components, most of one vertex,
   and one large one *)
let sparse_edges n =
    let st = Random.State.make [| n; 1 |] in
    List.init n (fun _ -> (Random.State.int st n, Random.State.int st n))

let scc_sizes = [ 1_000; 10_000 ]

(* a bipartite graph with a perfect matching: the left vertices 0 .. n - 1,
   the right ones n .. 2n - 1, each left one joined to a right one of its
   own, in a random order, and to three more at random *)
let hall_edges n =
    let st = Random.State.make [| n; 17 |] in
    let p = Array.init n Fun.id in
    for i = n - 1 downto 1 do
        let j = Random.State.int st (i + 1) in
        let t = p.(i) in p.(i) <- p.(j); p.(j) <- t
    done;
    List.concat (List.init n (fun l ->
        (l, n + p.(l)) :: List.init 3 (fun _ -> (l, n + Random.State.int st n))))

let hall_sizes = [ 1_000; 10_000 ]

(* stable matching preferences: the proposers 0 .. n - 1 and the acceptors
   n .. 2n - 1, each rating [k] of the other side at random (all of them if
   [k = n]), with all the weights different, given both ways: (u, v, w) is
   u -> v of weight w *)
let stable_weights n k =
    let st = Random.State.make [| n; k; 19 |] in
    let pick () = if k = n then List.init n Fun.id
                  else List.sort_uniq compare (List.init k (fun _ -> Random.State.int st n)) in
    let half side other = List.concat (List.init n (fun u ->
        List.map (fun v -> (side + u, other + v)) (pick ()))) in
    let es = half 0 n @ half n 0 in
    List.mapi (fun i (u, v) -> (u, v, Random.State.int st 1_000_000 * 1_000_000 + i)) es

let rated_adj n ws : int Adj.graph =
    let g = List.fold_left (fun g v -> Adj.add_vertex v g) Adj.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Adj.add_weight w u v g) g ws

let rated_old n ws =
    let g = List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, w) -> Old.add_weight w u v g) g ws

let stable_dense_sizes  = [ 100; 300 ]
let stable_sparse_sizes = [ 1_000; 10_000 ]

(* maximum flows: networks of n vertices, the source 0 and the sink n - 1,
   (u, v, capacity), at most one edge each way *)

(* about four random edges per vertex, capacities 1 to [cmax] *)
let flow_edges cmax n =
    let st = Random.State.make [| n; cmax; 23 |] in
    let seen = Hashtbl.create (4 * n) in
    List.filter_map (fun _ ->
        let u = Random.State.int st n and v = Random.State.int st n in
        if u = v || Hashtbl.mem seen (u, v) then None
        else (Hashtbl.add seen (u, v) (); Some (u, v, 1 + Random.State.int st cmax)))
        (List.init (4 * n) Fun.id)

(* a k x k grid, about n vertices, edges right and down, capacities 1 to 10:
   long paths, many of them *)
let grid_edges n =
    let k = max 2 (int_of_float (sqrt (float_of_int n))) in
    let st = Random.State.make [| n; 29 |] in
    let id r c = r * k + c in
    let cell r c =
        (if c + 1 < k then [ (id r c, id r (c + 1), 1 + Random.State.int st 10) ] else [])
        @ (if r + 1 < k then [ (id r c, id (r + 1) c, 1 + Random.State.int st 10) ] else []) in
    (List.concat (List.init k (fun r -> List.concat (List.init k (cell r)))), k * k)

(* the unit network of [hall_edges n]: the source 2n, the left side, the
   right side, the sink 2n + 1, every capacity 1 *)
let unit_flow_edges n =
    List.init n (fun l -> (2 * n, l, 1))
    @ List.map (fun (l, r) -> (l, r, 1)) (List.sort_uniq compare (hall_edges n))
    @ List.init n (fun r -> (n + r, 2 * n + 1, 1))

let flow_adj n es : int Adj.graph =
    let g = List.fold_left (fun g v -> Adj.add_vertex v g) Adj.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, c) -> Adj.add_weight c u v g) g es

let flow_old n es =
    let g = List.fold_left (fun g v -> Old.add v g) Old.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, c) -> Old.add_weight c u v g) g es

(* Networks of yen: capacities log-uniform from 1 to 10^12, so that some
   lines carry a few yen and others a trillion. [jpy_random n]: n vertices,
   about 4n random lines, from 0 to n - 1. [jpy_layered n]: settlement, a
   source, 20 layers of n / 20 banks, each bank with lines to 5 banks of
   the next layer, and a sink; [(vertices, lines, source, sink)]. *)
let jpy st = max 1 (int_of_float (10. ** Random.State.float st 12.))

let jpy_random n =
    let st = Random.State.make [| n; 101 |] in
    let seen = Hashtbl.create (4 * n) in
    let es = List.filter_map (fun _ ->
        let u = Random.State.int st n and v = Random.State.int st n and c = jpy st in
        if u = v || Hashtbl.mem seen (u, v) then None else (Hashtbl.add seen (u, v) (); Some (u, v, c)))
        (List.init (4 * n) Fun.id) in
    (n, es, 0, n - 1)

let jpy_layered n =
    let layers = 20 in
    let width = max 1 (n / layers) in
    let st = Random.State.make [| layers; width; 107 |] in
    let m = layers * width + 2 in
    let s = m - 2 and t = m - 1 in
    let id l i = l * width + i in
    let seen = Hashtbl.create (5 * m) in
    let fresh (u, v, c) = if Hashtbl.mem seen (u, v) then None else (Hashtbl.add seen (u, v) (); Some (u, v, c)) in
    let es =
        List.init width (fun i -> (s, id 0 i, jpy st))
        @ List.concat (List.init (layers - 1) (fun l -> List.concat (List.init width (fun i ->
              List.init 5 (fun _ -> (id l i, id (l + 1) (Random.State.int st width), jpy st))))))
        @ List.init width (fun i -> (id (layers - 1) i, t, jpy st)) in
    (m, List.filter_map fresh es, s, t)

(* the same capacities as exact integers, and as fractions of yen: each
   over a denominator from 1 to 997 *)
let jpy_z es = List.map (fun (u, v, c) -> (u, v, Z.of_int c)) es

let jpy_q es =
    let st = Random.State.make [| 109 |] in
    List.map (fun (u, v, c) -> (u, v, Q.make (Z.of_int c) (Z.of_int (1 + Random.State.int st 997)))) es

let weighted_adj n es =
    let g = List.fold_left (fun g v -> Adj.add_vertex v g) Adj.empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v, c) -> Adj.add_weight c u v g) g es

(* a run of a network from s to t, which must give a maximum flow *)
let flow_ok run = fun () -> if Result.is_error (run ()) then failwith "no maximum flow"

(* the verified and the legacy runs of one network, from s to t *)
let flow_verified algo n es s t =
    let g = flow_adj n es in
    fun () -> match algo g s t with Ok _ -> () | Error _ -> failwith "no maximum flow"

let flow_legacy algo n es s t =
    let g = flow_old n es in
    fun () -> ignore (algo (Old_flow.Flowtbl.create 64) s t g)

let flow_sizes = [ 1_000; 10_000 ]

(* a round searches the whole residual graph, and the unit network needs n
   rounds: smaller sizes. The capacities of the heavy network make
   Ford-Fulkerson take thousands of rounds, seconds at 1000 vertices: that
   size only *)
let flow_small_sizes = [ 300; 1_000 ]

(* n random priorities, some of them the same *)
let random_ints n =
    let st = Random.State.make [| n |] in
    List.init n (fun _ -> Random.State.int st 1_000_000)

(* 10, 20, ..., 10n, in a random order, and the tenth of them to decrease:
   each [x] to [x - 5], which no other element has *)
let decrease_input n =
    let st = Random.State.make [| n |] in
    let a = Array.init n (fun i -> 10 * (i + 1)) in
    for i = n - 1 downto 1 do
        let j = Random.State.int st (i + 1) in
        let x = a.(i) in a.(i) <- a.(j); a.(j) <- x
    done;
    let xs = Array.to_list a in
    let st = Random.State.make [| n + 1 |] in
    let ds = List.init (n / 10) (fun _ -> 10 * (1 + Random.State.int st n)) in
    (xs, List.sort_uniq Int.compare ds)

(* the same work for each heap: [fill] inserts the elements one at a time,
   [drain] takes out the least until none is left *)
let fib_fill xs = List.fold_left (fun h x -> Fib.insert x h) Fib.empty xs
let rec fib_drain h = match Fib.delete_min h with None -> () | Some (_, h) -> fib_drain h

let bin_fill xs = let h = Bin.create () in List.iter (fun x -> Bin.insert x h) xs; h
let rec bin_drain h = match Bin.delete_min h with None -> () | Some _ -> bin_drain h

let legacy_fill xs = List.fold_left (fun h x -> Legacy.insert x h) Legacy.empty xs
let rec legacy_drain h = match Legacy.extract_opt h with None -> () | Some (_, h) -> legacy_drain h

(* [k] heaps of n / k random elements each *)
let pieces k n fill =
    let xs = random_ints n in
    List.init k (fun i -> fill (List.filteri (fun j _ -> j mod k = i) xs))

let heap_sizes = [ 1_000; 10_000; 100_000 ]

(* n random pairs of elements 0 to n - 1 *)
let random_pairs n =
    let st = Random.State.make [| n; 7 |] in
    List.init n (fun _ -> (Random.State.int st n, Random.State.int st n))

(* the same work for each union-find: [build] makes the n elements 0 to n - 1,
   each its own class. The legacy one is imperative and is built at its size
   in one go; Disjoint is persistent and adds the elements one at a time. *)
let dsu_build n =
    let rec go i u = if i = n then u else go (i + 1) (Dsu.add i u) in
    go 0 Dsu.empty
let dsu_unions ps u = List.fold_left (fun u (x, y) -> Dsu.union x y u) u ps

let old_build n = Oldsu.create n (Seq.init n Fun.id)
let old_unions ps s = List.iter (fun (x, y) -> Oldsu.union s x y) ps
let old_same s x y = Oldsu.find x s = Oldsu.find y s

let uf_sizes = [ 1_000; 10_000; 100_000 ]

(* ---- the workloads ---- *)

let all = [
    { name = "adj/build"; doc = "add n vertices, then 4n random edges, to adjacency sets";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let es = random_edges n in fun () -> ignore (adj n es)) };

    { name = "adj/remove_vertex"; doc = "remove every vertex of a random graph, one at a time";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = adj n (random_edges n) in
          fun () -> ignore (List.fold_left (fun g v -> Adj.remove_vertex v g) g (List.init n Fun.id))) };

    { name = "adj/neighbours"; doc = "succs_of and preds_of of every vertex";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = adj n (random_edges n) in
          fun () -> List.iter (fun v -> ignore (Adj.succs_of g v); ignore (Adj.preds_of g v))
                        (Adj.vertices_of g)) };

    { name = "uadj/build"; doc = "add n vertices, then 4n random edges, to an undirected graph";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let es = random_edges n in fun () -> ignore (uadj n es)) };

    { name = "uadj/edges_of"; doc = "each edge of an undirected graph once, from its smaller end";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = uadj n (random_edges n) in fun () -> ignore (Uadj.edges_of g)) };

    { name = "uadj/edges_of-unordered"; doc = "the same, with Ugraph.Make, which removes vertices from a copy";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = ugen n (random_edges n) in fun () -> ignore (Ugen.edges_of g)) };

    { name = "arc/build"; doc = "add n vertices, then 4n random edges, to arc lists (quadratic)";
      sizes = [ 100; 1_000 ]; profile = 2_000;
      prepare = (fun n -> let es = random_edges n in fun () -> ignore (arc n es)) };

    { name = "convert/adj_to_arc"; doc = "adjacency sets to arc lists";
      sizes = [ 100; 1_000 ]; profile = 2_000;
      prepare = (fun n -> let g = adj n (random_edges n) in fun () -> ignore (Conv.adj_to_arc g)) };

    { name = "convert/arc_to_adj"; doc = "arc lists to adjacency sets";
      sizes = [ 100; 1_000 ]; profile = 2_000;
      prepare = (fun n -> let r = arc n (random_edges n) in fun () -> ignore (Conv.arc_to_adj r)) };

    { name = "matrix/to_matrix"; doc = "the n x n matrix of adjacency sets";
      sizes = [ 100; 300 ]; profile = 1_000;
      prepare = (fun n -> let g = adj n (random_edges n) in fun () -> ignore (Mat.to_matrix g)) };

    { name = "matrix/of_matrix"; doc = "adjacency sets from an n x n matrix";
      sizes = [ 100; 300 ]; profile = 1_000;
      prepare = (fun n ->
          let m = Mat.to_matrix (adj n (random_edges n)) in
          fun () -> ignore (Mat.of_matrix m : unit Adj.graph)) };

    { name = "laplacian/directed"; doc = "the Laplacian of an n x n matrix, each edge counting 1";
      sizes = [ 100; 300 ]; profile = 1_000;
      prepare = (fun n ->
          let m = Mat.to_matrix (adj n (random_edges n)) in
          let m : (int, int) Matrix.t = Matrix.mapi (fun _ _ -> function
              | Matrix.NoEdge -> Matrix.NoEdge
              | Matrix.Edge _ -> Matrix.Edge None) m in
          fun () -> ignore (Lap.laplacian m)) };

    { name = "serde/to_dot"; doc = "a weighted random graph as DOT text";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = wadj n (random_edges n) in fun () -> ignore (Io.to_dot g)) };

    { name = "serde/of_dot"; doc = "a weighted random graph from DOT text: parsing, then building";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let s = Io.to_dot (wadj n (random_edges n)) in
          fun () -> ignore (Io.of_dot s)) };

    { name = "serde/to_dot-undirected"; doc = "an undirected weighted random graph as DOT text";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = wuadj n (random_edges n) in fun () -> ignore (Uio.to_dot g)) };

    { name = "serde/of_dot-undirected"; doc = "an undirected weighted random graph from DOT text";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let s = Uio.to_dot (wuadj n (random_edges n)) in
          fun () -> ignore (Uio.of_dot s)) };

    { name = "acyclic/directed"; doc = "find_cycle on a graph with none: it searches all of it";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = adj n (forward_edges n) in fun () -> ignore (Cycle.find_cycle g)) };

    { name = "acyclic/undirected"; doc = "find_cycle on a random tree, which has none";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = uadj n (tree_edges n) in fun () -> ignore (Ucycle.find_cycle g)) };

    { name = "toposort/dag-verified"; doc = "Toposort.sort on a DAG: every edge from a vertex to a greater one";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = adj n (forward_edges n) in fun () -> ignore (Topo.sort g)) };

    { name = "toposort/dag-legacy"; doc = "legacy Graph.toposort on the same DAG";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = build Old.add Old.add_edge Old.empty n (forward_edges n) in
          fun () -> ignore (Old.toposort g)) };

    { name = "toposort/cyclic-verified"; doc = "Toposort.sort on a random graph, with cycles: the sort stops at the cycle it closes";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n -> let g = adj n (random_edges n) in fun () -> ignore (Topo.sort g)) };

    { name = "clique/sparse-verified"; doc = "Clique.cliques, no pivot, on a random undirected graph";
      sizes = clique_sizes; profile = 50_000;
      prepare = (fun n -> let g = uadj n (random_edges n) in fun () -> ignore (Groups.cliques g)) };

    { name = "clique/sparse-pivot"; doc = "Clique.cliques_pivot, Tomita's pivot, on the same graph";
      sizes = clique_sizes; profile = 50_000;
      prepare = (fun n -> let g = uadj n (random_edges n) in fun () -> ignore (Groups.cliques_pivot g)) };

    { name = "clique/sparse-legacy"; doc = "legacy Graph.Cluster.bronkerbosch, no pivot, on the same graph";
      sizes = clique_sizes; profile = 50_000;
      prepare = (fun n -> let g = uold n (random_edges n) in fun () -> ignore (Old.Cluster.bronkerbosch g)) };

    { name = "clique/sparse-legacy-pivot"; doc = "legacy Graph.Cluster.bronkerbosch2, the smallest vertex as pivot";
      sizes = clique_sizes; profile = 50_000;
      prepare = (fun n -> let g = uold n (random_edges n) in fun () -> ignore (Old.Cluster.bronkerbosch2 g)) };

    { name = "clique/dense-verified"; doc = "Clique.cliques, no pivot, each edge with probability 1/2";
      sizes = dense_sizes; profile = 60;
      prepare = (fun n -> let g = uadj n (dense_edges n) in fun () -> ignore (Groups.cliques g)) };

    { name = "clique/dense-pivot"; doc = "Clique.cliques_pivot, Tomita's pivot, on the same graph";
      sizes = dense_sizes; profile = 60;
      prepare = (fun n -> let g = uadj n (dense_edges n) in fun () -> ignore (Groups.cliques_pivot g)) };

    { name = "clique/dense-legacy"; doc = "legacy Graph.Cluster.bronkerbosch, no pivot, on the same graph";
      sizes = dense_sizes; profile = 60;
      prepare = (fun n -> let g = uold n (dense_edges n) in fun () -> ignore (Old.Cluster.bronkerbosch g)) };

    { name = "clique/dense-legacy-pivot"; doc = "legacy Graph.Cluster.bronkerbosch2, the smallest vertex as pivot";
      sizes = dense_sizes; profile = 60;
      prepare = (fun n -> let g = uold n (dense_edges n) in fun () -> ignore (Old.Cluster.bronkerbosch2 g)) };

    { name = "euler/directed-verified"; doc = "Euler.circuit on a directed graph with a circuit, 4n edges";
      sizes = euler_sizes; profile = 50_000;
      prepare = (fun n -> let g = adj n (euler_edges n) in fun () -> ignore (Walk.circuit g)) };

    { name = "euler/directed-legacy"; doc = "legacy Graph.Path.hierholzer on the same graph";
      sizes = euler_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = build Old.add Old.add_edge Old.empty n (euler_edges n) in
          fun () -> ignore (Old.Path.hierholzer g)) };

    { name = "euler/undirected-verified"; doc = "Euler.circuit on the same edges, undirected";
      sizes = euler_sizes; profile = 50_000;
      prepare = (fun n -> let g = uadj n (euler_edges n) in fun () -> ignore (Uwalk.circuit g)) };

    { name = "euler/undirected-legacy"; doc = "legacy Graph.Path.hierholzer ~undirected:true on the same graph, both ways";
      sizes = euler_sizes; profile = 50_000;
      prepare = (fun n -> let g = uold n (euler_edges n) in fun () -> ignore (Old.Path.hierholzer ~undirected:true g)) };

    { name = "scc/tarjan-verified"; doc = "Scc.tarjan, 4n random edges: one large component";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n -> let g = adj n (random_edges n) in fun () -> ignore (Comps.tarjan g)) };

    { name = "scc/kosaraju-verified"; doc = "Scc.kosaraju on the same graph";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n -> let g = adj n (random_edges n) in fun () -> ignore (Comps.kosaraju g)) };

    { name = "scc/tarjan-legacy"; doc = "legacy Graph.Scc.tarjan on the same graph";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = build Old.add Old.add_edge Old.empty n (random_edges n) in
          fun () -> ignore (Old.Scc.tarjan g)) };

    { name = "scc/kosaraju-legacy"; doc = "legacy Graph.Scc.kosaraju on the same graph";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = build Old.add Old.add_edge Old.empty n (random_edges n) in
          fun () -> ignore (Old.Scc.kosaraju g)) };

    { name = "scc/sparse-tarjan-verified"; doc = "Scc.tarjan, n random edges: many components";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n -> let g = adj n (sparse_edges n) in fun () -> ignore (Comps.tarjan g)) };

    { name = "scc/sparse-kosaraju-verified"; doc = "Scc.kosaraju on the same graph";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n -> let g = adj n (sparse_edges n) in fun () -> ignore (Comps.kosaraju g)) };

    { name = "scc/sparse-tarjan-legacy"; doc = "legacy Graph.Scc.tarjan on the same graph";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = build Old.add Old.add_edge Old.empty n (sparse_edges n) in
          fun () -> ignore (Old.Scc.tarjan g)) };

    { name = "scc/sparse-kosaraju-legacy"; doc = "legacy Graph.Scc.kosaraju on the same graph";
      sizes = scc_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = build Old.add Old.add_edge Old.empty n (sparse_edges n) in
          fun () -> ignore (Old.Scc.kosaraju g)) };

    { name = "matching/hall-verified"; doc = "Matching.Bipartite.saturate, n + n vertices, 4n edges, a perfect matching";
      sizes = hall_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = adj (2 * n) (hall_edges n) and ls = List.init n Fun.id in
          fun () -> ignore (Pairs.saturate g ls)) };

    { name = "matching/stable-verified"; doc = "Matching.Stable.stable, n proposers and n acceptors, each rating all";
      sizes = stable_dense_sizes; profile = 300;
      prepare = (fun n ->
          let g = rated_adj (2 * n) (stable_weights n n) in
          let ps = List.init n Fun.id and accs = List.init n (fun i -> n + i) in
          fun () -> ignore (Stab.stable g ~proposers:ps ~acceptors:accs)) };

    { name = "matching/stable-legacy"; doc = "legacy Graph.Matching.Compute.galeshapely on the same graph";
      sizes = stable_dense_sizes; profile = 300;
      prepare = (fun n ->
          let g = rated_old (2 * n) (stable_weights n n) in
          let ps = Old.AdjSet.of_list (List.init n Fun.id) in
          let accs = Old.AdjSet.of_list (List.init n (fun i -> n + i)) in
          fun () -> ignore (Old_match.galeshapely g ps accs)) };

    { name = "matching/sparse-stable-verified"; doc = "Matching.Stable.stable, each rating 10 of the other side";
      sizes = stable_sparse_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = rated_adj (2 * n) (stable_weights n 10) in
          let ps = List.init n Fun.id and accs = List.init n (fun i -> n + i) in
          fun () -> ignore (Stab.stable g ~proposers:ps ~acceptors:accs)) };

    { name = "matching/sparse-stable-legacy"; doc = "legacy Graph.Matching.Compute.galeshapely on the same graph";
      sizes = stable_sparse_sizes; profile = 50_000;
      prepare = (fun n ->
          let g = rated_old (2 * n) (stable_weights n 10) in
          let ps = Old.AdjSet.of_list (List.init n Fun.id) in
          let accs = Old.AdjSet.of_list (List.init n (fun i -> n + i)) in
          fun () -> ignore (Old_match.galeshapely g ps accs)) };

    { name = "flow/random-edmonds-karp-verified";
      doc = "Flow.edmonds_karp from 0 to n - 1, n vertices, about 4n random edges, capacities 1 to 100";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.edmonds_karp g ~source:s ~sink:t) n (flow_edges 100 n) 0 (n - 1)) };

    { name = "flow/random-edmonds-karp-legacy"; doc = "legacy Graph.Flow.edmondskarp on the same network";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> flow_legacy (fun c -> Old_flow.edmondskarp c) n (flow_edges 100 n) 0 (n - 1)) };

    { name = "flow/random-ford-fulkerson-verified"; doc = "Flow.ford_fulkerson on the same network";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.ford_fulkerson g ~source:s ~sink:t) n (flow_edges 100 n) 0 (n - 1)) };

    { name = "flow/random-ford-fulkerson-legacy"; doc = "legacy Graph.Flow.fordfulkerson on the same network";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> flow_legacy (fun c -> Old_flow.fordfulkerson c) n (flow_edges 100 n) 0 (n - 1)) };

    { name = "flow/random-dinitz-verified"; doc = "Flow.dinitz on the same network";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.dinitz g ~source:s ~sink:t) n (flow_edges 100 n) 0 (n - 1)) };

    { name = "flow/grid-edmonds-karp-verified";
      doc = "Flow.edmonds_karp across a sqrt n x sqrt n grid, edges right and down, capacities 1 to 10";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> let es, m = grid_edges n in
                  flow_verified (fun g s t -> Flows.edmonds_karp g ~source:s ~sink:t) m es 0 (m - 1)) };

    { name = "flow/grid-edmonds-karp-legacy"; doc = "legacy Graph.Flow.edmondskarp on the same grid";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> let es, m = grid_edges n in
                  flow_legacy (fun c -> Old_flow.edmondskarp c) m es 0 (m - 1)) };

    { name = "flow/grid-dinitz-verified"; doc = "Flow.dinitz on the same grid";
      sizes = flow_sizes; profile = 10_000;
      prepare = (fun n -> let es, m = grid_edges n in
                  flow_verified (fun g s t -> Flows.dinitz g ~source:s ~sink:t) m es 0 (m - 1)) };

    { name = "flow/unit-edmonds-karp-verified";
      doc = "Flow.edmonds_karp on the unit network of matching/hall: n + n vertices, a source and a sink";
      sizes = flow_small_sizes; profile = 1_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.edmonds_karp g ~source:s ~sink:t)
                            (2 * n + 2) (unit_flow_edges n) (2 * n) (2 * n + 1)) };

    { name = "flow/unit-maximum-matching-verified";
      doc = "Matching.Bipartite.maximum on the graph of matching/hall, by a maximum flow of its unit network";
      sizes = flow_small_sizes; profile = 1_000;
      prepare = (fun n ->
          let g = adj (2 * n) (hall_edges n) and ls = List.init n Fun.id in
          fun () -> ignore (Pairs.maximum g ls)) };

    { name = "flow/unit-edmonds-karp-legacy"; doc = "legacy Graph.Flow.edmondskarp on the same network";
      sizes = flow_small_sizes; profile = 1_000;
      prepare = (fun n -> flow_legacy (fun c -> Old_flow.edmondskarp c) (2 * n + 2) (unit_flow_edges n) (2 * n) (2 * n + 1)) };

    { name = "flow/unit-dinitz-verified"; doc = "Flow.dinitz on the same network";
      sizes = flow_small_sizes; profile = 1_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.dinitz g ~source:s ~sink:t)
                            (2 * n + 2) (unit_flow_edges n) (2 * n) (2 * n + 1)) };

    { name = "flow/heavy-edmonds-karp-verified";
      doc = "Flow.edmonds_karp, n vertices, 4n random edges, capacities 1 to 10000";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.edmonds_karp g ~source:s ~sink:t) n (flow_edges 10_000 n) 0 (n - 1)) };

    { name = "flow/heavy-dinitz-verified"; doc = "Flow.dinitz on the same network";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.dinitz g ~source:s ~sink:t) n (flow_edges 10_000 n) 0 (n - 1)) };

    { name = "flow/heavy-ford-fulkerson-verified"; doc = "Flow.ford_fulkerson on the same network: rounds can grow with the capacities";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> flow_verified (fun g s t -> Flows.ford_fulkerson g ~source:s ~sink:t) n (flow_edges 10_000 n) 0 (n - 1)) };

    { name = "flow/heavy-ford-fulkerson-legacy"; doc = "legacy Graph.Flow.fordfulkerson on the same network";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> flow_legacy (fun c -> Old_flow.fordfulkerson c) n (flow_edges 10_000 n) 0 (n - 1)) };

    { name = "flow/jpy-random-dinitz-verified";
      doc = "Flow.dinitz in yen: n vertices, about 4n random lines, capacities log-uniform from 1 to 10^12";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> let n, es, s, t = jpy_random n in let g = weighted_adj n es in
                  flow_ok (fun () -> Flows.dinitz g ~source:s ~sink:t)) };

    { name = "flow/jpy-random-edmonds-karp-verified"; doc = "Flow.edmonds_karp on the same network";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> let n, es, s, t = jpy_random n in let g = weighted_adj n es in
                  flow_ok (fun () -> Flows.edmonds_karp g ~source:s ~sink:t)) };

    { name = "flow/jpy-random-dinitz-zarith-z"; doc = "Flow.dinitz on the same network, in Zarith integers";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> let n, es, s, t = jpy_random n in let g = weighted_adj n (jpy_z es) in
                  flow_ok (fun () -> Flows_z.dinitz g ~source:s ~sink:t)) };

    { name = "flow/jpy-random-dinitz-zarith-q";
      doc = "Flow.dinitz on the same network, in Zarith rationals, each capacity over 1 to 997";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> let n, es, s, t = jpy_random n in let g = weighted_adj n (jpy_q es) in
                  flow_ok (fun () -> Flows_q.dinitz g ~source:s ~sink:t)) };

    { name = "flow/jpy-layered-dinitz-verified";
      doc = "Flow.dinitz in yen: settlement, 20 layers of n / 20 banks, 5 lines each to the next, capacities log-uniform from 1 to 10^12";
      sizes = [ 500; 2_000 ]; profile = 2_000;
      prepare = (fun n -> let n, es, s, t = jpy_layered n in let g = weighted_adj n es in
                  flow_ok (fun () -> Flows.dinitz g ~source:s ~sink:t)) };

    { name = "flow/jpy-layered-edmonds-karp-verified";
      doc = "Flow.edmonds_karp on the same network (only 500: it takes about 18 s at 2000)";
      sizes = [ 500 ]; profile = 500;
      prepare = (fun n -> let n, es, s, t = jpy_layered n in let g = weighted_adj n es in
                  flow_ok (fun () -> Flows.edmonds_karp g ~source:s ~sink:t)) };

    { name = "flow/jpy-layered-dinitz-zarith-z"; doc = "Flow.dinitz on the same network, in Zarith integers";
      sizes = [ 500; 2_000 ]; profile = 2_000;
      prepare = (fun n -> let n, es, s, t = jpy_layered n in let g = weighted_adj n (jpy_z es) in
                  flow_ok (fun () -> Flows_z.dinitz g ~source:s ~sink:t)) };

    { name = "flow/jpy-layered-dinitz-zarith-q";
      doc = "Flow.dinitz on the same network, in Zarith rationals, each capacity over 1 to 997";
      sizes = [ 500; 2_000 ]; profile = 2_000;
      prepare = (fun n -> let n, es, s, t = jpy_layered n in let g = weighted_adj n (jpy_q es) in
                  flow_ok (fun () -> Flows_q.dinitz g ~source:s ~sink:t)) };

    { name = "traverse/bfs"; doc = "Traverse.Bfs from every vertex, as a forest";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = adj n (random_edges n) in
          let vs = Adj.vertices_of g in
          fun () -> ignore (Bfs.order g vs)) };

    { name = "traverse/dfs"; doc = "Traverse.Dfs from every vertex, as a forest";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = adj n (random_edges n) in
          let vs = Adj.vertices_of g in
          fun () -> ignore (Dfs.order g vs)) };

    { name = "traverse/bfs-queue"; doc = "breadth-first, with OCaml's Queue for the frontier";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = adj n (random_edges n) in
          let vs = Adj.vertices_of g in
          fun () -> ignore (Qbfs.order g vs)) };

    { name = "traverse/dfs-stack"; doc = "depth-first, with OCaml's Stack for the frontier";
      sizes = [ 1_000; 10_000 ]; profile = 50_000;
      prepare = (fun n ->
          let g = adj n (random_edges n) in
          let vs = Adj.vertices_of g in
          fun () -> ignore (Sdfs.order g vs)) };

    (* ---- priority queues: -only heap/sort, heap/insert, ... ---- *)

    { name = "heap/insert-fibheap"; doc = "insert n random elements into Fibheap";
      sizes = heap_sizes; profile = 1_000_000;
      prepare = (fun n -> let xs = random_ints n in fun () -> ignore (fib_fill xs)) };

    { name = "heap/insert-binary"; doc = "insert n random elements into a binary heap";
      sizes = heap_sizes; profile = 1_000_000;
      prepare = (fun n -> let xs = random_ints n in fun () -> ignore (bin_fill xs)) };

    { name = "heap/insert-legacy"; doc = "insert n random elements into the legacy Heap";
      sizes = heap_sizes; profile = 1_000_000;
      prepare = (fun n -> let xs = random_ints n in fun () -> ignore (legacy_fill xs)) };

    { name = "heap/sort-fibheap"; doc = "heap sort with Fibheap: insert n random elements, then delete_min each";
      sizes = heap_sizes; profile = 100_000;
      prepare = (fun n -> let xs = random_ints n in fun () -> fib_drain (fib_fill xs)) };

    { name = "heap/sort-binary"; doc = "heap sort with a binary heap: push n random elements, then pop each";
      sizes = heap_sizes; profile = 100_000;
      prepare = (fun n -> let xs = random_ints n in fun () -> bin_drain (bin_fill xs)) };

    { name = "heap/sort-legacy"; doc = "heap sort with the legacy Heap: insert, then extract each";
      sizes = heap_sizes; profile = 100_000;
      prepare = (fun n -> let xs = random_ints n in fun () -> legacy_drain (legacy_fill xs)) };

    { name = "heap/merge-fibheap"; doc = "merge 16 Fibheaps of n/16 elements, then delete_min once";
      sizes = heap_sizes; profile = 1_000_000;
      prepare = (fun n ->
          match pieces 16 n fib_fill with
          | [] -> fun () -> ()
          | h :: hs -> fun () -> ignore (Fib.delete_min (List.fold_left Fib.merge h hs))) };

    { name = "heap/merge-binary"; doc = "merge 16 binary heaps of n/16 elements (each merge heapifies), then pop once";
      sizes = heap_sizes; profile = 1_000_000;
      prepare = (fun n ->
          match pieces 16 n bin_fill with
          | [] -> fun () -> ()
          | h :: hs -> fun () -> ignore (Bin.delete_min (List.fold_left Bin.merge h hs))) };

    { name = "heap/merge-legacy"; doc = "join the roots of 16 legacy Heaps of n/16 elements, then extract once";
      sizes = heap_sizes; profile = 1_000_000;
      prepare = (fun n ->
          let hs = pieces 16 n legacy_fill in
          fun () -> ignore (Legacy.extract_opt (List.concat hs))) };

    { name = "heap/decrease-fibheap"; doc = "Fibheap of n elements: decrease a tenth of them, then delete_min each";
      sizes = [ 1_000; 10_000 ]; profile = 10_000;
      prepare = (fun n ->
          let xs, ds = decrease_input n in
          fun () ->
              let h = List.fold_left (fun h x ->
                  match Fib.decrease x (x - 5) h with Some h -> h | None -> assert false)
                  (fib_fill xs) ds in
              fib_drain h) };

    { name = "heap/decrease-binary"; doc = "binary heap of n elements: decrease a tenth of them, then pop each";
      sizes = [ 1_000; 10_000 ]; profile = 10_000;
      prepare = (fun n ->
          let xs, ds = decrease_input n in
          fun () ->
              let h = bin_fill xs in
              List.iter (fun x -> if not (Bin.decrease x (x - 5) h) then assert false) ds;
              bin_drain h) };

    { name = "heap/decrease-legacy"; doc = "legacy Heap of n elements: decrease a tenth of them, then extract each";
      sizes = [ 1_000; 10_000 ]; profile = 10_000;
      prepare = (fun n ->
          let xs, ds = decrease_input n in
          fun () ->
              let h = List.fold_left (fun h x -> Legacy.decrease x (x - 5) h) (legacy_fill xs) ds in
              legacy_drain h) };

    (* ---- union-find: -only uf/union, uf/mixed, ... ---- *)

    { name = "uf/build-disjoint"; doc = "Disjoint: add the n elements, each its own class";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> fun () -> ignore (dsu_build n)) };

    { name = "uf/build-legacy"; doc = "legacy Unionfind: create it with the n elements";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> fun () -> ignore (old_build n)) };

    { name = "uf/union-disjoint"; doc = "Disjoint: n elements, then n unions of random pairs";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> let ps = random_pairs n in
          fun () -> ignore (dsu_unions ps (dsu_build n))) };

    { name = "uf/union-legacy"; doc = "legacy Unionfind: n elements, then n unions of random pairs";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> let ps = random_pairs n in
          fun () -> old_unions ps (old_build n)) };

    { name = "uf/mixed-disjoint"; doc = "Disjoint: n elements, then n random pairs, each a same query and then a union";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> let ps = random_pairs n in
          fun () ->
              ignore (List.fold_left (fun u (x, y) ->
                  if Dsu.same x y u then u else Dsu.union x y u) (dsu_build n) ps)) };

    { name = "uf/mixed-legacy"; doc = "legacy Unionfind: n elements, then n random pairs, each a same query and then a union";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> let ps = random_pairs n in
          fun () ->
              let s = old_build n in
              List.iter (fun (x, y) -> if not (old_same s x y) then Oldsu.union s x y) ps) };

    { name = "uf/count-disjoint"; doc = "Disjoint: the number of classes after n random unions (counts the roots)";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> let u = dsu_unions (random_pairs n) (dsu_build n) in
          fun () -> ignore (Dsu.count u)) };

    { name = "uf/count-legacy"; doc = "legacy Unionfind: the number of classes after n random unions (a field)";
      sizes = uf_sizes; profile = 1_000_000;
      prepare = (fun n -> let s = old_build n in old_unions (random_pairs n) s;
          fun () -> ignore (Sys.opaque_identity s.Oldsu.count)) };

    { name = "span/kruskal-verified"; doc = "Span.kruskal (Disjoint, Fibheap) on a connected undirected graph of n vertices, 5n edges";
      sizes = span_sizes; profile = 100_000;
      prepare = (fun n -> let g = span_uadj n (span_edges n) in fun () -> ignore (Tree.kruskal g)) };

    { name = "span/kruskal-legacy"; doc = "legacy Graph.Span.kruskal (sort, Unionfind) on the same graph";
      sizes = span_sizes; profile = 100_000;
      prepare = (fun n -> let g = span_old n (span_edges n) in fun () -> ignore (Old_span.kruskal g)) };

    { name = "span/prim-verified"; doc = "Span.prim (Fibheap, a Set) from vertex 0, on the same graph";
      sizes = span_sizes; profile = 100_000;
      prepare = (fun n -> let g = span_uadj n (span_edges n) in fun () -> ignore (Tree.prim g 0)) };

    { name = "span/prim-legacy"; doc = "legacy Graph.Span.prim (Heap.MakeFibHeap) from vertex 0, on the same graph";
      sizes = span_sizes; profile = 100_000;
      prepare = (fun n -> let g = span_old n (span_edges n) in fun () -> ignore (Old_span.prim 0 g)) };

    { name = "shortest/dijkstra-verified"; doc = "Shortest.dijkstra (Fibheap) from vertex 0, on a directed graph of n vertices, 5n edges";
      sizes = path_sizes; profile = 100_000;
      prepare = (fun n -> let g = path_adj n (path_edges n) in fun () -> ignore (Paths.dijkstra g 0)) };

    { name = "shortest/dijkstra-legacy"; doc = "legacy Graph.Path.dijkstra from vertex 0 to vertex n - 1, on the same graph";
      sizes = path_sizes; profile = 10_000;
      prepare = (fun n -> let g = path_old n (path_edges n) in fun () -> ignore (Old_path.dijkstra 0 (n - 1) g)) };

    { name = "shortest/bellman-ford-verified"; doc = "Shortest.bellman_ford from vertex 0, on the same graph";
      sizes = path_sizes; profile = 100_000;
      prepare = (fun n -> let g = path_adj n (path_edges n) in fun () -> ignore (Paths.bellman_ford g 0)) };

    (* a minute a run at 10000 vertices: only the smaller size *)
    { name = "shortest/bellman-ford-legacy"; doc = "legacy Graph.Path.bellmanford from vertex 0 to vertex n - 1, on the same graph";
      sizes = [ 1_000 ]; profile = 1_000;
      prepare = (fun n -> let g = path_old n (path_edges n) in fun () -> ignore (Old_path.bellmanford 0 (n - 1) g)) };

    { name = "shortest/all-floyd-warshall-verified"; doc = "Shortest.All.floyd_warshall, on a directed graph of n vertices, 5n edges";
      sizes = all_sizes; profile = 300;
      prepare = (fun n -> let g = path_adj n (path_edges n) in fun () -> ignore (All_paths.floyd_warshall g)) };

    { name = "shortest/all-johnson-verified"; doc = "Shortest.All.johnson (Fibheap), on the same graph";
      sizes = all_sizes; profile = 1_000;
      prepare = (fun n -> let g = path_adj n (path_edges n) in fun () -> ignore (All_paths.johnson g)) };

    { name = "shortest/all-floyd-warshall-legacy"; doc = "legacy Graph.Path.floydwarshall, on the same graph";
      sizes = all_sizes; profile = 300;
      prepare = (fun n -> let g = path_old n (path_edges n) in fun () -> ignore (Old_path.floydwarshall g)) };
]

let find name = List.find_opt (fun w -> w.name = name) all

let print_list () =
    List.iter (fun w ->
        Printf.printf "%-24s %s (sizes %s; profile %d)\n" w.name w.doc
            (String.concat ", " (List.map string_of_int w.sizes)) w.profile) all
