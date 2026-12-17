(* The fastest way between every two cities, on the matrix of a verified graph.

     dune exec examples/matrix/distances.exe

   The flights are those of examples/ordgraph/flights.ml: an edge is a direct
   flight, and its weight the flight's length in hours. *)

open Fungi

module Net  = Ordgraph.Make_ord (String)
module Conv = Convert.Make_matrix (Net)

let cities = [ "Nairobi"; "Cairo"; "Paris"; "Oslo"; "Lima" ]

let flights = [
    ("Nairobi", "Cairo", 5.0);
    ("Cairo",   "Paris", 4.5);
    ("Nairobi", "Paris", 8.5);
    ("Paris",   "Oslo",  2.5);
    ("Cairo",   "Oslo",  8.0);
]

let net =
    let g = List.fold_left (fun g c -> Net.add_vertex c g) Net.empty cities in
    List.fold_left (fun g (a, b, hours) -> Net.add_weight hours a b g) g flights

let direct = Conv.to_matrix net

(* The vertices say which city an index stands for. *)
let names = Array.of_list (Matrix.vertices_of direct)

(* Floyd-Warshall. A cell holds the hours of the best way found so far, and the
   index of its first stop, so [mapi] changes the type of the weights. *)

let start =
    Matrix.mapi (fun i j c -> match c with
        | _ when i = j             -> Matrix.Edge (Some (0.0, j))
        | Matrix.Edge (Some hours) -> Matrix.Edge (Some (hours, j))
        (* a flight of unknown length is no use here *)
        | Matrix.Edge None | Matrix.NoEdge -> Matrix.NoEdge) direct

(* the better of the way so far and the one through [k] *)
let through best k =
    Matrix.mapi (fun i j c -> match Matrix.get best i k, Matrix.get best k j, c with
        | Edge (Some (x, _)), Edge (Some (y, _)), Edge (Some (z, _)) when z <= x +. y -> c
        | Edge (Some (x, stop)), Edge (Some (y, _)), _ -> Edge (Some (x +. y, stop))
        | _ -> c) best

let fastest = List.fold_left through start (List.init (Matrix.size start) Fun.id)

(* the cities on the fastest way from [i] to [j], which must exist *)
let rec route i j =
    if i = j then [ names.(j) ]
    else match Matrix.get fastest i j with
        | Matrix.Edge (Some (_, stop)) -> names.(i) :: route stop j
        | Matrix.Edge None | Matrix.NoEdge -> []

let table title hours =
    Printf.printf "%s\n%-8s" title "";
    Array.iter (Printf.printf "%8s") names;
    print_newline ();
    Array.iteri (fun i city ->
        Printf.printf "%-8s" city;
        Array.iteri (fun j _ -> match hours i j with
            | Some h -> Printf.printf "%8.1f" h
            | None   -> Printf.printf "%8s" "-") names;
        print_newline ()) names

let () =
    table "Direct flights, in hours" (fun i j -> match Matrix.get direct i j with
        | Matrix.Edge hours -> hours
        | Matrix.NoEdge     -> None);
    table "Fastest, with stops" (fun i j -> match Matrix.get fastest i j with
        | Matrix.Edge (Some (hours, _)) -> Some hours
        | Matrix.Edge None | Matrix.NoEdge -> None);
    print_endline "Routes with a stop";
    Array.iteri (fun i _ -> Array.iteri (fun j _ -> match route i j with
        | _ :: _ :: _ :: _ as r -> Printf.printf "  %s\n" (String.concat " -> " r)
        | _ -> ()) names) names
