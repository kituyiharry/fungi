(* First-order views of the fungi library for the Rocq properties in
   ../theory/GraphProps.v. Rocq's [nat] extracts to [int] (ExtrOcamlNatInt,
   via QuickChick), and [nat * nat * nat] to [(int * int) * int].

   The extracted model applies to OCaml's own Set and Map as they are. *)

open Fungi

module G = Adjgraph.Make (Set.Make (Int)) (Map.Make (Int))

let vertices n = Seq.fold_left (Fun.flip G.add_vertex) G.empty (Seq.init n Fun.id)

let edges n arcs =
  G.edges_of (List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs)

let wedges n arcs =
  G.wedges_of (List.fold_left (fun g ((u, v), w) -> G.add_weight w u v g) (vertices n) arcs)

let remove n arcs rs =
  let g = List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs in
  let g = List.fold_left (fun g v -> G.remove_vertex v g) g rs in
  ((G.invb g, G.vertices_of g), G.edges_of g)

let remove_edges n arcs rs =
  let g = List.fold_left (fun g ((u, v), w) -> G.add_weight w u v g) (vertices n) arcs in
  let g = List.fold_left (fun g (u, v) -> G.remove_edge u v g) g rs in
  (((G.invb g, G.vertices_of g), G.edges_of g), G.wedges_of g)

module U = Ugraph.Make (G)
module Gview = View.Of_directed (G) (Int)
module Cycle  = Acyclic.Make (Gview)
module Ucycle = Acyclic.Make (View.Of_undirected (U) (Int))

let find_cycle directed n arcs =
  if directed then
    Cycle.find_cycle (List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs)
  else
    let g = List.fold_left (Fun.flip U.add_vertex) U.empty (List.init n Fun.id) in
    Ucycle.find_cycle (List.fold_left (fun g (u, v) -> U.add_edge u v g) g arcs)

module Bfs = Traverse.Bfs (Gview)
module Dfs = Traverse.Dfs (Gview)

let traverse bfs n arcs starts =
  let g = List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs in
  if bfs then Bfs.order g starts else Dfs.order g starts
