(* The modules of a program, and which calls which, in strongly connected
   components.

     dune exec examples/scc/modules.exe

   An edge [a -> b] says that module [a] calls [b]. Modules that call each
   other, directly or through others, can't be built apart: each strongly
   connected component must be built at once, and the components in the
   reverse of their order, since each calls only itself and those after it.
   Writing the graph with the components as clusters shows them in Graphviz:

     dune exec examples/scc/modules.exe | sed -n '/^digraph/,$p' | dot -Tsvg > modules.svg *)

open Fungi

module Calls = Ordgraph.Make_ord (String)
module C     = Scc.Make (Calls)
module IO    = Serde.Make (Serde.String) (Serde.Unit) (Calls)

let modules = [ "main"; "cli"; "config"; "parser"; "lexer"; "ast"; "eval"; "env"; "builtins"; "log" ]

let calls = [
    ("main", "cli"); ("main", "eval"); ("main", "log");
    ("cli", "config"); ("config", "cli");               (* each reads the other's options *)
    ("cli", "parser");
    ("parser", "lexer"); ("lexer", "parser");           (* the lexer asks the parser for its mode *)
    ("parser", "ast"); ("lexer", "log");
    ("eval", "env"); ("env", "builtins"); ("builtins", "eval");   (* builtins call back *)
    ("eval", "ast"); ("builtins", "log");
]

let g =
    let g = List.fold_left (fun g m -> Calls.add_vertex m g) Calls.empty modules in
    List.fold_left (fun g (a, b) -> Calls.add_edge a b g) g calls

let show c = "{" ^ String.concat ", " (List.sort compare c) ^ "}"

let () =
    let t = C.tarjan g in
    Printf.printf "%d components, in order: each calls only itself and those after it\n" (C.count t);
    List.iteri (fun i c -> Printf.printf "  %d: %s\n" i (show c)) (C.components t);

    (* Kosaraju's algorithm finds the same components *)
    let k = C.kosaraju g in
    let normal t = List.sort compare (List.map (List.sort compare) (C.components t)) in
    Printf.printf "Kosaraju's algorithm finds the same: %b\n" (normal t = normal k);

    Printf.printf "lexer and parser together: %b\n" (C.same t "lexer" "parser");
    Printf.printf "main and cli together: %b\n" (C.same t "main" "cli");
    Printf.printf "eval is in component %s\n"
        (match C.component t "eval" with Some i -> string_of_int i | None -> "none");

    print_endline "calls between components:";
    List.iter (fun (i, j) ->
        Printf.printf "  %s -> %s\n" (show (C.members t i)) (show (C.members t j))) (C.condensation t);

    print_endline "build order:";
    List.iter (fun c -> Printf.printf "  %s\n" (show c)) (List.rev (C.components t));

    (* the components with more than one module, as clusters *)
    let clusters v =
        match C.component t v with
        | Some i when List.length (C.members t i) > 1 -> Some i
        | _ -> None in
    print_string (IO.to_dot g ~name:"calls" ~attrs:[ ("rankdir", "LR") ] ~clusters
        ~cluster_attrs:(fun i -> [ ("label", Printf.sprintf "component %d" i); ("style", "rounded") ]))
