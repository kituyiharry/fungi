(* Flights between cities, on the verified graph.

     dune exec examples/ordgraph/flights.exe

   An edge is a direct flight, and its weight the flight's length in hours. *)

open Fungi
open Fungi_legacy

(* The order on the vertices is all it needs. *)
module Net = Ordgraph.Make_ord (String)

let cities = [ "Nairobi"; "Cairo"; "Paris"; "Oslo"; "Lima" ]

let flights = [
    ("Nairobi", "Cairo", 5.0);
    ("Cairo",   "Paris", 4.5);
    ("Nairobi", "Paris", 8.5);
    ("Paris",   "Oslo",  2.5);
    ("Cairo",   "Oslo",  8.0);
    (* ignored: Tokyo is not one of the cities *)
    ("Paris",   "Tokyo", 12.0);
]

let net =
    let g = List.fold_left (fun g c -> Net.add_vertex c g) Net.empty cities in
    List.fold_left (fun g (a, b, hours) -> Net.add_weight hours a b g) g flights

let show = function [] -> "nowhere" | cs -> String.concat ", " cs

let departures title g =
    Printf.printf "%s\n" title;
    List.iter (fun c -> Printf.printf "  %-8s-> %s\n" c (show (Net.succs_of g c)))
        (Net.vertices_of g)

(* The library's algorithms run on any graph with these folds (Graph.View). *)
module View = struct
    type t = float Net.graph
    let fold f l acc = List.fold_left (fun acc v -> f v acc) acc l
    let fold_vertices f g acc = fold f (Net.vertices_of g) acc
    let fold_succs f u g acc  = fold f (Net.succs_of g u) acc
    let fold_preds f v g acc  = fold f (Net.preds_of g v) acc
    let weight u v g          = Net.weight_of g u v
end

module G = Graph.MakeGraph (struct
    type t      = string
    type edge   = float
    let compare = String.compare
end)
module Algo = G.Algorithms (G.Derive (View))
module Path = Algo.Path.Compute (Graph.Adapt (Float))

let () =
    departures "Departures" net;
    Printf.printf "Into Paris: %s\n" (show (Net.preds_of net "Paris"));

    Printf.printf "Nairobi to Oslo, fastest:\n";
    List.iter (function
        | (city, `Val hours) -> Printf.printf "  %-8s%.1f h\n" city hours
        | (city, _)          -> Printf.printf "  %-8sunreachable\n" city)
        (Path.dijkstra "Nairobi" "Oslo" net);

    (* Graphs are immutable: [net] itself keeps Paris. *)
    departures "With Paris closed" (Net.remove_vertex "Paris" net);
    Printf.printf "Cities before: %d\n" (List.length (Net.vertices_of net))
