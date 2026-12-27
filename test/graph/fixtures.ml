(* Graphs over int vertices, shared by the tests of the verified algorithms
   (acyclic_tests, traverse_tests). A test graph is a pair (n, es): the vertices
   0 to n - 1, and the edges es. *)

open Fungi
open Fungi_legacy

(* the verified graphs. Ordgraph's have a view as they are... *)
module Adj  = Ordgraph.Make_ord (Int)
module Uadj = Ordgraph.Make_undirected (Int)

(* ...and these are given one *)
module Arc  = Arcgraph.Make (Int)
module Uarc = Ugraph.Make (Arc)
module Arc_view  = View.Of_directed (Arc) (Int)
module Uarc_view = View.Of_undirected (Uarc) (Int)

(* the library's first graph, whose algorithms are not verified *)
module Old = Graph.MakeGraph (struct type t = int type edge = unit let compare = Int.compare end)

(* the graph (n, es), built with the given operations *)
let build add_vertex add_edge empty (n, es) =
    let g = List.fold_left (fun g v -> add_vertex v g) empty (List.init n Fun.id) in
    List.fold_left (fun g (u, v) -> add_edge u v g) g es

let adj  x : unit Adj.graph  = build Adj.add_vertex  Adj.add_edge  Adj.empty  x
let uadj x : unit Uadj.graph = build Uadj.add_vertex Uadj.add_edge Uadj.empty x
let arc  x : unit Arc.graph  = build Arc.add_vertex  Arc.add_edge  Arc.empty  x
let uarc x : unit Uarc.graph = build Uarc.add_vertex Uarc.add_edge Uarc.empty x
let old  x = build Old.add Old.add_edge Old.empty x
(* an undirected graph in Old: each edge both ways *)
let uold x = build Old.add (fun u v g -> Old.add_edge v u (Old.add_edge u v g)) Old.empty x

(* a -> b, a -> c, b -> d, c -> d, numbered *)
let diamond = (4, [ (0, 1); (0, 2); (1, 3); (2, 3) ])
