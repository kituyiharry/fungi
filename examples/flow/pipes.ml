(* Water through pipes, and mentors for students, as maximum flows.

     dune exec examples/flow/pipes.exe

   First, a network of pipes from a reservoir to a town, each pipe carrying
   so many litres a second at most. A maximum flow says how much can reach
   the town, and how much goes through each pipe; a minimum cut says which
   pipes hold it back: the ones from the side of the reservoir to the
   other. Widening any other pipe does not help.

   Then the network changes: one of those pipes is widened. The search
   starts again from the water already flowing, and only adds to it.

   Last, students and mentors: who can mentor whom is a network too, from a
   source to each student, along each pair, and from each mentor to a sink,
   each with room for one. A maximum flow pairs as many as can be; it pairs
   every student exactly when Hall's condition holds, as Matching says.
   Matching.Bipartite.maximum does the same from the graph of who can
   mentor whom, and is proved to: it builds such a network itself. *)

open Fungi

module Net = Ordgraph.Make_ord (String)
module F   = Flow.Make (Net) (Int)

let network pipes =
    let names = List.sort_uniq compare (List.concat_map (fun (u, v, _) -> [ u; v ]) pipes) in
    let g = List.fold_left (fun g v -> Net.add_vertex v g) Net.empty names in
    List.fold_left (fun g (u, v, c) -> Net.add_weight c u v g) g pipes

let show_flow f =
    String.concat ", " (List.map (fun (u, v, x) -> Printf.sprintf "%s -> %s: %d" u v x) (F.to_list f))

(* the pipes from the cut to the rest *)
let bottleneck pipes cut =
    List.filter (fun (u, v, _) -> List.mem u cut && not (List.mem v cut)) pipes
    |> List.map (fun (u, v, c) -> Printf.sprintf "%s -> %s (%d)" u v c)
    |> String.concat ", "

let report title pipes ?initial () =
    let g = network pipes in
    Printf.printf "%s:\n" title;
    match F.edmonds_karp ?initial g ~source:"reservoir" ~sink:"town" with
    | Ok r ->
        Printf.printf "  %d litres a second reach the town\n" r.F.value;
        Printf.printf "  through %s\n" (show_flow r.F.flow);
        Printf.printf "  held back by %s\n" (bottleneck pipes r.F.cut);
        Some r.F.flow
    | Error _ ->
        Printf.printf "  no flow\n";
        None

let pipes = [ ("reservoir", "dam", 10); ("reservoir", "well", 4);
              ("dam", "mill", 4); ("dam", "well", 3); ("well", "mill", 2);
              ("mill", "town", 9); ("well", "town", 5) ]

let () =
    let now = report "the pipes" pipes () in
    let wider = List.map (fun (u, v, c) -> if (u, v) = ("dam", "mill") then (u, v, 8) else (u, v, c)) pipes in
    ignore (report "with dam -> mill widened to 8, from the water flowing now" wider ?initial:now ());
    (* depth first, one path at a time *)
    match F.ford_fulkerson ~max_rounds:2 (network pipes) ~source:"reservoir" ~sink:"town" with
    | Error (F.Out_of_rounds f) ->
        Printf.printf "two paths depth first: %d litres a second so far\n"
            (F.value (network pipes) f "reservoir")
    | _ -> Printf.printf "two paths depth first: done\n"

(* ** Mentors, as a flow *)

let students = [ "ada"; "ben"; "cy"; "dee" ]
let mentors  = [ "mo"; "nia"; "oz"; "pat" ]

module Can = Ordgraph.Make_undirected (String)
module B   = Matching.Bipartite (Can)

let pair_up title pairs =
    (* the unit network: source -> student -> mentor -> sink *)
    let g = network (List.map (fun s -> ("source", s, 1)) students
                     @ List.map (fun (s, m) -> (s, m, 1)) pairs
                     @ List.map (fun m -> (m, "sink", 1)) mentors) in
    let can = List.fold_left (fun g (s, m) -> Can.add_edge s m g)
                (List.fold_left (fun g v -> Can.add_vertex v g) Can.empty (students @ mentors)) pairs in
    Printf.printf "%s:\n" title;
    match F.edmonds_karp g ~source:"source" ~sink:"sink" with
    | Ok r ->
        let ms = List.filter (fun (u, v, _) -> List.mem u students && List.mem v mentors) (F.to_list r.F.flow) in
        Printf.printf "  %d of %d paired: %s\n" r.F.value (List.length students)
            (String.concat ", " (List.map (fun (s, m, _) -> s ^ " - " ^ m) ms));
        Printf.printf "  Hall's condition: %b, and every student paired: %b\n"
            (B.hall can students) (r.F.value = List.length students);
        let ms' = B.maximum can students in
        Printf.printf "  Matching.Bipartite.maximum: %d paired: %s\n" (List.length ms')
            (String.concat ", " (List.map (fun (s, m) -> s ^ " - " ^ m) ms'))
    | Error _ -> Printf.printf "  no flow\n"

let () =
    let pairs = [ ("ada", "mo"); ("ada", "nia"); ("ben", "mo"); ("cy", "nia"); ("cy", "mo");
                  ("dee", "oz"); ("dee", "pat") ] in
    pair_up "who can mentor whom" pairs;
    pair_up "with ben able to work with oz" (("ben", "oz") :: pairs)
