(* Serde: writing graphs out and reading them back. The documents are proved in
   Rocq to give back the graph; what is tested here is the DOT text, the
   labels, and the whole way round, on random graphs. *)

open Fungi
open Alcotest

module Net  = Ordgraph.Make_ord (String)
module IO   = Serde.Make (Serde.String) (Serde.Int) (Net)
module Roads = Ordgraph.Make_undirected (String)
module UIO  = Serde.Make_undirected (Serde.String) (Serde.Int) (Roads)

(* a graph's vertices, and its edges with their weights, in a fixed order *)
let contents g =
    ( List.sort compare (Net.vertices_of g),
      List.sort compare (List.concat_map (fun u ->
          List.map (fun v -> (u, v, Net.weight_of g u v)) (Net.succs_of g u)) (Net.vertices_of g)) )

let ok = function
    | Ok x    -> x
    | Error e -> failf "unexpected error: %s" (Serde.string_of_error e)

let error = testable (fun f e -> Format.pp_print_string f (Serde.string_of_error e)) ( = )
let read_error s = match IO.of_dot s with Ok _ -> fail "read" | Error e -> e

let edges = list (triple string string (option int))

let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
             |> add_weight 7 "a" "b" |> add_edge "b" "c")

(* ---- writing ---- *)

let write () =
    check string "dot"
        "digraph \"net\" {\n\
         \t\"a\";\n\t\"b\";\n\t\"c\";\n\
         \t\"a\" -> \"b\" [\"label\"=\"7\"];\n\
         \t\"b\" -> \"c\";\n\
         }\n"
        (IO.to_dot ~name:"net" g)

let write_attrs () =
    let s = IO.to_dot g ~attrs:[ ("rankdir", "LR") ]
        ~vertex_attrs:(fun v -> if v = "a" then [ ("color", "red") ] else [])
        ~edge_attrs:(fun _ _ _ -> [ ("label", "dropped"); ("style", "bold") ]) in
    check string "dot"
        "digraph {\n\
         \t\"rankdir\"=\"LR\";\n\
         \t\"a\" [\"color\"=\"red\"];\n\t\"b\";\n\t\"c\";\n\
         \t\"a\" -> \"b\" [\"label\"=\"7\", \"style\"=\"bold\"];\n\
         \t\"b\" -> \"c\" [\"style\"=\"bold\"];\n\
         }\n" s;
    check (pair (list string) edges) "read back" (contents g) (contents (ok (IO.of_dot s)))

let write_undirected () =
    let r = Roads.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b") in
    check string "once" "graph {\n\t\"a\";\n\t\"b\";\n\t\"a\" -- \"b\" [\"label\"=\"3\"];\n}\n"
        (UIO.to_dot r)

let quoting () =
    let odd = "say \"hi\"\\ \n -> {x}" in
    let h = Net.(empty |> add_vertex odd |> add_vertex "" |> add_weight 1 odd "") in
    check (pair (list string) edges) "read back" (contents h) (contents (ok (IO.of_dot (IO.to_dot h))))

(* ---- reading ---- *)

let read_dot () =
    let s = {|
        # a line for the preprocessor
        strict digraph G {
          // the vertices
          rankdir = LR
          node [shape=box]
          a; b [shape=circle] c
          /* a chain,
             with a weight for each edge */
          a -> b -> c [label=2]
          edge [label=5]
          c -> d:port:n
          subgraph cluster_x { e -> f [label=-1] }
          d -> { e f } [label=9 label=8]
          "long " + "name" -> <html <b>x</b>>
          1.5 -> -.5
        }
    |} in
    let h = ok (IO.of_dot s) in
    check (list string) "vertices"
        [ "-.5"; "1.5"; "a"; "b"; "c"; "d"; "e"; "f"; "html <b>x</b>"; "long name" ]
        (fst (contents h));
    check edges "edges"
        [ ("1.5", "-.5", Some 5);
          ("a", "b", Some 2); ("b", "c", Some 2); ("c", "d", Some 5);
          ("d", "e", Some 8); ("d", "f", Some 8); ("e", "f", Some (-1));
          ("long name", "html <b>x</b>", Some 5) ]
        (snd (contents h));
    let d = ok (Serde.Dot.read s) in
    check string "name" "G" d.Serde.doc_name;
    check (list (pair string string)) "graph attributes" [ ("rankdir", "LR") ] d.Serde.doc_attrs;
    check bool "defaults" true
        (List.mem (Serde.Node ("a", [ ("shape", "box") ])) d.Serde.doc_stmts
         && List.mem (Serde.Node ("b", [ ("shape", "circle") ])) d.Serde.doc_stmts)

(* a subgraph on its own is a Group; one at an end of an edge is not *)
let read_subgraphs () =
    let s = {|
        digraph {
          subgraph cluster_x { label="X"; e -> f; subgraph inner { g } }
          { rank=same; a b }
          {a b} -> c
        }
    |} in
    let d = ok (Serde.Dot.read s) in
    check bool "groups" true
        (d.Serde.doc_stmts = [
            Serde.Group ("cluster_x", [ ("label", "X") ],
                         [ Serde.Link ("e", "f", []); Serde.Group ("inner", [], [ Serde.Node ("g", []) ]) ]);
            Serde.Group ("", [ ("rank", "same") ], [ Serde.Node ("a", []); Serde.Node ("b", []) ]);
            Serde.Node ("a", []); Serde.Node ("b", []);
            Serde.Link ("a", "c", []); Serde.Link ("b", "c", []) ]);
    check (list string) "the vertices in subgraphs too"
        [ "a"; "b"; "c"; "e"; "f"; "g" ] (fst (contents (ok (IO.of_doc d))));
    check (list string) "the graph has no attributes from subgraphs" []
        (List.map fst d.Serde.doc_attrs)

(* ---- clusters ---- *)

module C = Scc.Make (Net)

let clusters () =
    let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                 |> add_vertex "d" |> add_edge "a" "b" |> add_edge "b" "a"
                 |> add_edge "b" "c" |> add_edge "c" "d" |> add_edge "d" "c") in
    let t = C.tarjan g in
    check string "the components, as clusters"
        "digraph {\n\
         \tsubgraph \"cluster_0\" {\n\
         \t\t\"label\"=\"component 0\";\n\
         \t\t\"a\";\n\t\t\"b\";\n\t\t\"a\" -> \"b\";\n\t\t\"b\" -> \"a\";\n\
         \t};\n\
         \tsubgraph \"cluster_1\" {\n\
         \t\t\"label\"=\"component 1\";\n\
         \t\t\"c\";\n\t\t\"d\";\n\t\t\"c\" -> \"d\";\n\t\t\"d\" -> \"c\";\n\
         \t};\n\
         \t\"b\" -> \"c\";\n\
         }\n"
        (IO.to_dot g ~clusters:(C.component t)
             ~cluster_attrs:(fun i -> [ ("label", Printf.sprintf "component %d" i) ]));
    check string "names of your own, and vertices in none"
        "digraph {\n\tsubgraph \"x1\" {\n\t\t\"b\";\n\t\t\"d\";\n\t};\n\
         \t\"a\";\n\t\"c\";\n\
         \t\"a\" -> \"b\";\n\t\"b\" -> \"a\";\n\t\"b\" -> \"c\";\n\
         \t\"c\" -> \"d\";\n\t\"d\" -> \"c\";\n}\n"
        (IO.to_dot g ~clusters:(fun v -> if v = "b" || v = "d" then Some 1 else None)
             ~cluster_name:(Printf.sprintf "x%d"));
    check (pair (list string) edges) "read back" (contents g)
        (contents (ok (IO.of_dot (IO.to_dot g ~clusters:(C.component t)))))

let read_undirected () =
    let s = "graph { a -- b [label=4]; c }" in
    let h = ok (IO.of_dot s) in
    check edges "both ways" [ ("a", "b", Some 4); ("b", "a", Some 4) ] (snd (contents h));
    let r = ok (UIO.of_dot s) in
    check (option int) "undirected" (Some 4) (Roads.weight_of r "b" "a");
    check (list string) "and c" [ "a"; "b"; "c" ] (List.sort compare (Roads.vertices_of r));
    let r = ok (UIO.of_dot "digraph { a -> b [label=4] }") in
    check bool "a directed file" true (Roads.has_edge r "b" "a")

let errors () =
    let syntax line column = function
        | Serde.Syntax s -> s.line = line && s.column = column
        | _ -> false in
    let at name l c s =
        let e = read_error s in
        if not (syntax l c e) then failf "%s: %s" name (Serde.string_of_error e) in
    at "wrong edge" 2 5 "graph {\n  a -> b }";
    at "wrong edge" 1 13 "digraph { a -- b }";
    at "unclosed string" 1 11 "digraph { \"a -> b }";
    at "unclosed comment" 1 13 "digraph { a /* b }";
    at "keyword" 1 16 "digraph { node -> b }";
    at "after the end" 1 15 "digraph { a } x";
    at "no graph" 1 1 "a -> b";
    at "no closing brace" 1 18 "digraph { a -> b ";
    check error "bad weight" (Serde.Bad_weight "x") (read_error "digraph { a -> b [label=x] }");
    let module Ints = Serde.Make (Serde.Int) (Serde.Unit) (Ordgraph.Make_ord (Int)) in
    (match Ints.of_dot "digraph { 1 -> two }" with
     | Error e -> check error "bad vertex" (Serde.Bad_vertex "two") e
     | Ok _    -> fail "read")

(* ---- labels ---- *)

let labels () =
    check string "0.1" "0.1" (Serde.Float.to_label 0.1);
    check string "1e100" "1e+100" (Serde.Float.to_label 1e100);
    check string "1/3" "0.3333333333333333" (Serde.Float.to_label (1. /. 3.));
    check string "inf" "inf" (Serde.Float.to_label infinity);
    check (option (float 0.)) "-0." (Some (-0.)) (Serde.Float.of_label (Serde.Float.to_label (-0.)));
    check (option int) "int" (Some (-12)) Serde.Int.(of_label (to_label (-12)));
    check (option bool) "bool" None (Serde.Bool.of_label "yes");
    let module Hex = Serde.Of_string (struct
        type t = int
        let to_string = Printf.sprintf "%#x"
        let of_string = int_of_string
    end) in
    check string "hex" "0xff" (Hex.to_label 255);
    check (option int) "hex back" (Some 255) (Hex.of_label "0xff");
    check (option int) "not hex" None (Hex.of_label "ff")

let floats =
    QCheck_alcotest.to_alcotest
        (QCheck.Test.make ~count:2000 ~name:"floats read back exactly" QCheck.float (fun x ->
             Float.is_nan x || Serde.Float.of_label (Serde.Float.to_label x) = Some x))

(* a type of your own, with derived labels *)
open Sexplib0.Sexp_conv

type city = Paris | Rome | Stop of int [@@deriving sexp]

module City  = struct type t = city [@@deriving sexp] let compare = compare end
module Trips = Ordgraph.Make_ord (City)
module TIO   = Serde.Make (Fungi_sexp.Label (City)) (Serde.Float) (Trips)

let derived () =
    let t = Trips.(empty |> add_vertex Paris |> add_vertex (Stop 3) |> add_weight 2.5 Paris (Stop 3)) in
    let s = TIO.to_dot t in
    check bool "as an S-expression" true
        (String.length s > 0 &&
         let d = ok (Serde.Dot.read s) in
         List.mem (Serde.Link ("Paris", "(Stop 3)", [ ("label", "2.5") ])) d.Serde.doc_stmts);
    let t' = ok (TIO.of_dot s) in
    check (option (float 0.)) "weight" (Some 2.5) (Trips.weight_of t' Paris (Stop 3));
    match TIO.of_dot "digraph { Paris -> Berlin }" with
    | Error (Serde.Bad_vertex "Berlin") -> ()
    | _ -> fail "Berlin is not a city"

(* any format will do: here, OCaml's own *)
module Marshalled = struct
    let write (d : Serde.doc) = Marshal.to_string d []
    let read s : (Serde.doc, Serde.error) result = Ok (Marshal.from_string s 0)
end

let custom_format () =
    let s = IO.write (module Marshalled) g in
    check (pair (list string) edges) "read back" (contents g)
        (contents (ok (IO.read (module Marshalled) s)))

(* ---- random documents through the text ---- *)

let gen_string =
    QCheck.Gen.(string_size ~gen:(oneof [ char; oneof_list [ '"'; '\\'; '\n'; ' '; '-'; '>' ] ]) (int_bound 6))

(* attribute lists with no key twice, which reading would merge *)
let gen_attrs =
    QCheck.Gen.(map (fun l ->
        List.sort_uniq (fun (a, _) (b, _) -> compare a b) l) (list_size (int_bound 3) (pair gen_string gen_string)))

let gen_doc =
    QCheck.Gen.(
        (* subgraphs two deep at most *)
        let rec stmt depth =
            oneof_weighted ([
                (3, map2 (fun v a -> Serde.Node (v, a)) gen_string gen_attrs);
                (3, map3 (fun u v a -> Serde.Link (u, v, a)) gen_string gen_string gen_attrs) ]
                @ if depth = 0 then [] else [
                (1, map3 (fun id a b -> Serde.Group (id, a, b)) gen_string gen_attrs
                        (list_size (int_bound 4) (stmt (depth - 1)))) ]) in
        let stmt = stmt 2 in
        map (fun (k, name, attrs, stmts) ->
            { Serde.doc_kind = (if k then View.Directed else View.Undirected);
              doc_name = name; doc_attrs = attrs; doc_stmts = stmts })
            (quad bool gen_string gen_attrs (list_size (int_bound 10) stmt)))

let docs =
    QCheck_alcotest.to_alcotest
        (QCheck.Test.make ~count:2000 ~name:"read (write d) = d"
             (QCheck.make ~print:Serde.Dot.write gen_doc)
             (fun d -> Serde.Dot.read (Serde.Dot.write d) = Ok d))

(* ---- random graphs through DOT ---- *)

type op = Vertex of int | Edge of int * int | Weight of int * int * int | Remove of int

let arb_ops =
    let open QCheck.Gen in
    let v = int_bound 6 in
    QCheck.make
        ~print:(fun ops -> string_of_int (List.length ops) ^ " operations")
        ~shrink:QCheck.Shrink.list
        (list_size (int_bound 40) (oneof_weighted [
            (5, map (fun v -> Vertex v) v);
            (2, map2 (fun u v -> Edge (u, v)) v v);
            (6, map3 (fun w u v -> Weight (w, u, v)) (int_range (-9) 9) v v);
            (1, map (fun v -> Remove v) v) ]))

let test name p = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count:1000 ~name arb_ops p)

(* some vertices in clusters, by their remainder: 0, 3, 6 in none *)
let by_remainder v = if v mod 3 = 0 then None else Some (v mod 3)

(* each cluster once, with its vertices and the edges between them, and the
   others outside *)
let clustered (d : Serde.doc) =
    let key s = by_remainder (int_of_string s) in
    let rec ok_stmt inside = function
        | Serde.Node (v, _) -> key v = inside
        | Serde.Link (u, v, _) ->
            (match inside with
             | Some _ -> key u = inside && key v = inside
             | None -> key u = None || key v = None || key u <> key v)
        | Serde.Group (id, _, body) ->
            inside = None
            && List.for_all (ok_stmt (Some (int_of_string (String.sub id 8 (String.length id - 8))))) body in
    let ids = List.filter_map (function Serde.Group (id, _, _) -> Some id | _ -> None) d.Serde.doc_stmts in
    List.for_all (ok_stmt None) d.Serde.doc_stmts
    && List.length (List.sort_uniq compare ids) = List.length ids

module Directed (G : Adjarc.DirectedSig with type elt = int) = struct
    module S = Serde.Make (Serde.Int) (Serde.Int) (G)
    let run = List.fold_left (fun g -> function
        | Vertex v -> G.add_vertex v g | Edge (u, v) -> G.add_edge u v g
        | Weight (w, u, v) -> G.add_weight w u v g | Remove v -> G.remove_vertex v g) G.empty
    let contents g =
        ( List.sort compare (G.vertices_of g),
          List.sort compare (List.concat_map (fun u ->
              List.map (fun v -> (u, v, G.weight_of g u v)) (G.succs_of g u)) (G.vertices_of g)) )
    let tests name = [
        test (name ^ ", the same graph") (fun ops ->
            let g = run ops in
            match S.of_dot (S.to_dot g) with Ok h -> contents h = contents g | Error _ -> false);
        test (name ^ ", in clusters") (fun ops ->
            let g = run ops in
            match S.of_dot (S.to_dot ~clusters:by_remainder g) with
            | Ok h -> contents h = contents g && clustered (S.to_doc ~clusters:by_remainder g)
            | Error _ -> false);
    ]
end

module Undirected (U : Graphmatrix.UndirectedSig with type elt = int) = struct
    module S = Serde.Make_undirected (Serde.Int) (Serde.Int) (U)
    let run = List.fold_left (fun g -> function
        | Vertex v -> U.add_vertex v g | Edge (u, v) -> U.add_edge u v g
        | Weight (w, u, v) -> U.add_weight w u v g | Remove v -> U.remove_vertex v g) U.empty
    let contents g =
        ( List.sort compare (U.vertices_of g),
          List.sort compare (List.concat_map (fun u ->
              List.map (fun v -> (u, v, U.weight_of g u v)) (U.neighbours_of g u)) (U.vertices_of g)) )
    let tests name = [
        test (name ^ ", the same graph") (fun ops ->
            let g = run ops in
            match S.of_dot (S.to_dot g) with Ok h -> contents h = contents g | Error _ -> false);
        test (name ^ ", in clusters") (fun ops ->
            let g = run ops in
            match S.of_dot (S.to_dot ~clusters:by_remainder g) with
            | Ok h -> contents h = contents g && clustered (S.to_doc ~clusters:by_remainder g)
            | Error _ -> false);
        test (name ^ ", each edge once") (fun ops ->
            let g = run ops in
            let d = S.to_doc g in
            let links = List.filter (function Serde.Link _ -> true | _ -> false) d.Serde.doc_stmts in
            List.length links = List.length (U.edges_of g));
    ]
end

module DAdj = Directed (Ordgraph.Make_ord (Int))
module DArc = Directed (Arcgraph.Make (Int))
module UAdj = Undirected (Ordgraph.Make_undirected (Int))        (* MakeOrd *)
module UArc = Undirected (Ugraph.Make (Arcgraph.Make (Int)))     (* Make *)

let () =
    Alcotest.run "Serde" [
        ("writing", [
            test_case "dot"              `Quick write;
            test_case "attributes"       `Quick write_attrs;
            test_case "undirected"       `Quick write_undirected;
            test_case "any string"       `Quick quoting;
        ]);
        ("reading", [
            test_case "dot"              `Quick read_dot;
            test_case "undirected"       `Quick read_undirected;
            test_case "errors"           `Quick errors;
            test_case "subgraphs"        `Quick read_subgraphs;
        ]);
        ("clusters", [
            test_case "components"       `Quick clusters;
        ]);
        ("labels", [
            test_case "labels"           `Quick labels;
            floats;
            test_case "derived"          `Quick derived;
            test_case "a format of your own" `Quick custom_format;
        ]);
        ("at random", [ docs ]
            @ DAdj.tests "adjacency sets" @ DArc.tests "arc lists"
            @ UAdj.tests "undirected adjacency sets" @ UArc.tests "undirected arc lists");
    ]
