(* Students and mentors, matched two ways.

     dune exec examples/matching/mentors.exe

   First, who can mentor whom: an undirected graph, each student joined to the
   mentors who know the subject. Hall's theorem says when each student can
   have a mentor of their own, and when not, which students are short of
   mentors between them.

   Then, who would like whom: a directed graph, each edge weighing how much
   its tail likes its head, from 1 to 3. The Gale-Shapley algorithm finds a
   stable matching: no student and mentor would both rather be together
   than with whom they have. When the students propose, each gets the best
   mentor it can have in any stable matching; when the mentors propose, the
   mentors do. *)

open Fungi

let students = [ "ada"; "ben"; "cy"; "dee" ]
let mentors  = [ "mo"; "nia"; "oz"; "pat" ]

let show_pairs ms = String.concat ", " (List.map (fun (a, b) -> a ^ " - " ^ b) ms)

(* ** Who can mentor whom *)

module Can = Ordgraph.Make_undirected (String)
module B   = Matching.Bipartite (Can)

let can pairs =
    let g = List.fold_left (fun g v -> Can.add_vertex v g) Can.empty (students @ mentors) in
    List.fold_left (fun g (s, m) -> Can.add_edge s m g) g pairs

let report title g =
    Printf.printf "%s:\n" title;
    match B.saturate g students with
    | Ok ms -> Printf.printf "  each student has a mentor: %s\n" (show_pairs ms)
    | Error { Matching.group; successors } ->
        Printf.printf "  no: %s have only %s between them\n"
            (String.concat ", " (List.sort compare group)) (String.concat ", " (List.sort compare successors))

let () =
    let pairs = [ ("ada", "mo"); ("ada", "nia"); ("ben", "mo"); ("cy", "nia"); ("cy", "mo");
                  ("dee", "oz"); ("dee", "pat") ] in
    report "who can mentor whom" (can pairs);
    report "with ben able to work with oz" (can (("ben", "oz") :: pairs));
    report "with dee only working with oz" (can (List.filter (fun (s, _) -> s <> "dee") pairs @ [ ("dee", "oz"); ("ben", "oz") ]))

(* ** Who would like whom *)

module Likes = Ordgraph.Make_ord (String)
module S     = Matching.Stable (Likes) (Int)

let likes = [
    (* each student, the mentors from best to worst *)
    ("ada", [ "mo", 3; "nia", 2; "oz", 1 ]);
    ("ben", [ "nia", 3; "oz", 2; "mo", 1 ]);
    ("cy",  [ "oz", 3; "mo", 2; "nia", 1 ]);
    ("dee", [ "pat", 3; "mo", 1 ]);
    (* each mentor, the students from best to worst *)
    ("mo",  [ "ben", 3; "cy", 2; "ada", 1 ]);
    ("nia", [ "cy", 3; "ada", 2; "ben", 1 ]);
    ("oz",  [ "ada", 3; "ben", 2; "cy", 1 ]);
    ("pat", [ "dee", 3; "cy", 1 ]);
]

let g =
    let g = List.fold_left (fun g v -> Likes.add_vertex v g) Likes.empty (students @ mentors) in
    List.fold_left (fun g (u, vs) -> List.fold_left (fun g (v, w) -> Likes.add_weight w u v g) g vs) g likes

let weight u v = Option.value (List.assoc_opt v (List.assoc u likes)) ~default:0

(* the pairs that block [ms]: a student and a mentor who like each other
   better than whom they have *)
let blocking ms =
    let partner v = List.find_map (fun (a, b) -> if a = v then Some b else if b = v then Some a else None) ms in
    let prefers u v = weight u v > 0 && match partner u with
        | None -> true
        | Some p -> weight u v > weight u p in
    List.concat_map (fun s -> List.filter_map (fun m ->
        if prefers s m && prefers m s then Some (s, m) else None) mentors) students

let () =
    let by_students = S.stable g ~proposers:students ~acceptors:mentors in
    Printf.printf "\nthe students propose: %s\n" (show_pairs (List.sort compare by_students));
    Printf.printf "  pairs that would rather swap: %d\n" (List.length (blocking by_students));
    let by_mentors = S.stable g ~proposers:mentors ~acceptors:students in
    let flipped = List.sort compare (List.map (fun (m, s) -> (s, m)) by_mentors) in
    Printf.printf "the mentors propose: %s\n" (show_pairs flipped);
    Printf.printf "  pairs that would rather swap: %d\n" (List.length (blocking flipped));
    List.iter (fun s ->
        let a = List.assoc_opt s by_students and b = List.assoc_opt s flipped in
        if a <> b then
            Printf.printf "  %s does better when the students propose: %s rather than %s\n" s
                (Option.value a ~default:"no one") (Option.value b ~default:"no one")) students
