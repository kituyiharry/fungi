(* The workloads that the benchmarks (bench.ml) and the profiles (profile.ml)
   run: the code extracted from Rocq, through the modules that wrap it, on
   graphs of a given size.

   Each workload builds its input once, in [prepare], outside what is measured,
   and returns the function to measure. The graphs are random but fixed: the
   same size gives the same graph, every run.

   This file is compiled twice: here, against the library, and in landmarks/,
   against a copy of the library that records every call. *)

open Fungi

module Adj  = Ordgraph.Make_ord (Int)
module Uadj = Ordgraph.Make_undirected (Int)   (* Ugraph.MakeOrd *)
module Ugen = Ugraph.Make (Adj)                (* the same, without the order *)
module Arc  = Arcgraph.Make (Int)

module Conv   = Convert.Make (Adj) (Arc)
module Mat    = Convert.Make_matrix (Adj)
module Cycle  = Acyclic.Make (Adj)
module Ucycle = Acyclic.Make (Uadj)
module Bfs    = Traverse.Bfs (Adj)
module Dfs    = Traverse.Dfs (Adj)
module Qbfs   = Traverse.Make (Traverse.Queue) (Adj)
module Sdfs   = Traverse.Make (Traverse.Stack) (Adj)
module Lap    = Laplacian.Make (Int)
module Io     = Serde.Make (Serde.Int) (Serde.Int) (Adj)
module Uio    = Serde.Make_undirected (Serde.Int) (Serde.Int) (Uadj)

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
]

let find name = List.find_opt (fun w -> w.name = name) all

let print_list () =
    List.iter (fun w ->
        Printf.printf "%-20s %s (sizes %s; profile %d)\n" w.name w.doc
            (String.concat ", " (List.map string_of_int w.sizes)) w.profile) all
