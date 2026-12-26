(* views_graph prints, in DOT, four graphs of how the theory is put
   together. Arrows go from a module to what it depends on, and each is
   labelled with the relation. They are built with the library itself: an
   Ordgraph over strings, weighted by the relation, written by Serde with a
   cluster for each group.

   - views: the views and graph signatures, and what uses each. Which
     signature includes which, which functor implements or takes which, the
     view each algorithm runs on and the lawful view its laws are proved
     over, and how each online variant is proved against its offline
     algorithm, in Rocq and in OCaml.
   - weights: the weight signatures, and which each algorithm needs. The
     signatures built on monoids or orders (by inclusion, or laws over
     them), what each includes, every functor that takes one, and the
     modules that implement one, such as those of ListImpl.
   - spec: the spec classes, and what provides them. What each class
     requires, the modules that give exported instances or hints of it, and
     the module types whose axioms state it. Drawn as a transitive
     reduction: an arrow that a longer path implies is left out.
   - containers: the signatures of sets, maps, arrays, union-finds, priority
     queues and their elements, frontiers, labels, vectors and matrices, what
     each includes, the modules that implement one (ListImpl, FibHeap,
     UnionFind, ...), and what the functors of each directory take. Those
     are drawn by directory, as almost every algorithm takes a set or a map.

     dune build @views          writes views.dot, weights.dot, spec.dot and
                                containers.dot in _build/default/scripts,
                                and renders
                                them with Graphviz into docs/assets

   The views graph is written by hand below, from the module headers in
   src/theory (model/View.v, Directed.v, UGraph.v, and algo/), and View and
   Ordgraph in OCaml: update it when a signature or an algorithm functor
   changes its parameters. Each algorithm is one node for its code and its
   Laws module; the kernels that take functions rather than a view are left
   out, but for FlowMatching, which OnlineMatching is proved against.

   The weights, spec and containers graphs are read from the Rocq sources, which dune
   passes on the command line, so they follow them. The reader knows only
   enough Rocq to find declarations: see Reading the Rocq sources. *)

open Fungi

module Net = Ordgraph.Make_ord (String)
module IO  = Serde.Make (Serde.String) (Serde.String) (Net)
module Bfs = Traverse.Bfs (Net)

(* cluster of each vertex *)
let groups = [
  0, "Spec classes (spec/Graph.v)", ["GraphOps"; "GraphLaws"];
  1, "Graph signatures (model/Directed.v, UGraph.v)",
     ["DirectedSig"; "UndirectedSig"; "UndirectedOf"];
  2, "View signatures (model/View.v)",
     ["ViewSig"; "WeightedViewSig"; "LawfulViewSig"; "LawfulWeightedViewSig"];
  3, "Models and adapters",
     ["AdjGraph.Make"; "ArcGraph.Make"; "UGraph.Make"; "UGraph.MakeOrd";
      "DirectedView"; "UndirectedView"];
  4, "Offline algorithms (code on the view, Laws on the lawful view)",
     ["Traverse"; "TopoSort"; "Cycles"; "Scc.Components"; "Cliques";
      "Euler.Trails"; "Hall"; "Flow"; "Stable"; "AllPairs"; "SingleSource";
      "Edges"; "Kruskal"; "Prim"; "FlowMatching (no view)"];
  5, "Online variants (keep a graph, so take the full signature)",
     ["OnlineFlow"; "OnlinePaths"; "OnlineTopoSort"; "OnlineConnectivity";
      "OnlineSpanning"; "OnlineMatching"];
  6, "Build or transform graphs", ["GraphSerde.Make"; "GraphSerde.MakeUndirected";
      "Laplacian.DirectedLaws"; "Laplacian.UndirectedLaws"];
  7, "OCaml (View, Ordgraph)",
     ["View.S"; "View.Weighted"; "View.Of_directed"; "View.Of_undirected";
      "View.With_weights"; "Ordgraph.Make_ord"];
]

let plain    = ["Traverse"; "TopoSort"; "Cycles"; "Scc.Components"; "Cliques"; "Euler.Trails"; "Hall"]
let weighted = ["Flow"; "Stable"; "AllPairs"; "SingleSource"; "Edges"; "Kruskal"; "Prim"]

let online = [
  (* variant, signature it keeps, adapter its proof uses, offline it is proved against *)
  "OnlineFlow",         "DirectedSig",   "DirectedView",   "Flow";
  "OnlinePaths",        "DirectedSig",   "DirectedView",   "AllPairs";
  "OnlineTopoSort",     "DirectedSig",   "DirectedView",   "TopoSort";
  "OnlineConnectivity", "UndirectedSig", "UndirectedView", "Scc.Components";
  "OnlineSpanning",     "UndirectedSig", "UndirectedView", "Kruskal";
  "OnlineMatching",     "UndirectedSig", "UndirectedView", "FlowMatching (no view)";
]

let edges =
  [ (* inclusion *)
    "LawfulViewSig",         "ViewSig",          "includes";
    "WeightedViewSig",       "ViewSig",          "includes";
    "LawfulWeightedViewSig", "LawfulViewSig",    "includes";
    "LawfulWeightedViewSig", "WeightedViewSig",  "subsumes";
    "UndirectedOf",          "UndirectedSig",    "includes";
    "View.Weighted",         "View.S",           "includes";
    (* views and the spec's classes *)
    "ViewSig",               "GraphOps",         "gives";
    "LawfulViewSig",         "GraphLaws",        "states";
    "GraphLaws",             "GraphOps",         "requires";
    (* models and adapters *)
    "AdjGraph.Make",         "DirectedSig",      "meets";
    "ArcGraph.Make",         "DirectedSig",      "meets";
    "UGraph.Make",           "DirectedSig",      "takes";
    "UGraph.Make",           "UndirectedOf",     "implements";
    "UGraph.MakeOrd",        "DirectedSig",      "takes";
    "UGraph.MakeOrd",        "UndirectedOf",     "implements";
    "DirectedView",          "DirectedSig",      "takes";
    "DirectedView",          "LawfulWeightedViewSig", "implements";
    "UndirectedView",        "UndirectedSig",    "takes";
    "UndirectedView",        "LawfulWeightedViewSig", "implements";
    (* build side *)
    "GraphSerde.Make",          "DirectedSig",   "takes";
    "GraphSerde.MakeUndirected","UndirectedSig", "takes";
    "Laplacian.DirectedLaws",   "DirectedSig",   "proved over";
    "Laplacian.UndirectedLaws", "UndirectedSig", "proved over";
    (* OCaml *)
    "View.S",                "ViewSig",          "mirrors";
    "View.Weighted",         "WeightedViewSig",  "mirrors";
    "View.Of_directed",      "View.S",           "implements";
    "View.Of_directed",      "DirectedView",     "mirrors";
    "View.Of_undirected",    "View.S",           "implements";
    "View.Of_undirected",    "UndirectedView",   "mirrors";
    "View.With_weights",     "View.S",           "takes";
    "View.With_weights",     "View.Weighted",    "implements";
    "Ordgraph.Make_ord",     "View.Weighted",    "meets";
    "Ordgraph.Make_ord",     "AdjGraph.Make",    "extracted from";
  ]
  @ List.concat_map (fun a -> [a, "ViewSig", "runs on"; a, "LawfulViewSig", "proved over"]) plain
  @ List.concat_map (fun a -> [a, "WeightedViewSig", "runs on"; a, "LawfulWeightedViewSig", "proved over"]) weighted
  @ List.concat_map (fun (o, s, v, a) -> [o, s, "runs on"; o, v, "proved via"; o, a, "proved against"]) online

(* ---------- Drawing ---------- *)

let style = function
  | "includes"       -> ["color", "black"; "penwidth", "2"]
  | "subsumes"       -> ["color", "black"; "style", "dashed"]
  | "implements"     -> ["color", "blue"; "penwidth", "1.5"]
  | "meets"          -> ["color", "blue"; "style", "dashed"]
  | "instance"       -> ["color", "blue"]
  | "hint"           -> ["color", "blue"; "style", "dashed"]
  | "takes" | "requires" -> ["color", "gray40"]
  | "over"           -> ["color", "gray40"; "style", "dashed"]
  | "runs on" | "needs" -> ["color", "darkgreen"]
  | "proved over"    -> ["color", "purple"; "style", "dashed"]
  | "proved via"     -> ["color", "purple"; "style", "dotted"]
  | "proved against" -> ["color", "red"]
  | "mirrors" | "extracted from" -> ["color", "orange"; "style", "dotted"]
  | _                -> ["color", "brown"]

(* [g] without the edges that a longer path implies: [u -> v] goes if [v] is
   still reachable from [u] without it. *)
let reduce g =
  List.fold_left (fun h ((u, v), _) ->
      if List.mem v (Bfs.order (Net.remove_edge u v h) [u]) then Net.remove_edge u v h else h)
    g (Net.wedges_of g)

(* [draw name groups edges shape]: the DOT of the graph with a cluster for
   each group, its label and vertices, and the edges [(u, v, relation)]. The
   first relation of a pair is kept. With [reduced], so is only the
   transitive reduction of the edges. *)
let draw ?(reduced = false) name groups edges shape =
  let groups = List.mapi (fun i (l, vs) -> (i, l, vs)) groups in
  let g = List.fold_left (fun g (_, _, vs) -> List.fold_left (fun g v -> Net.add_vertex v g) g vs) Net.empty groups in
  let edges = List.fold_left (fun acc (u, v, k) ->
      if u = v || List.exists (fun (u', v', _) -> u = u' && v = v') acc then acc else (u, v, k) :: acc) [] edges in
  let g = List.fold_left (fun g (u, v, k) -> Net.add_weight k u v g) g edges in
  (* every edge made it in: add_weight ignores an edge whose ends are missing *)
  let n = List.length (Net.wedges_of g) in
  if n <> List.length edges then begin
    List.iter (fun (u, v, _) -> if Net.weight_of g u v = None then Printf.eprintf "missing: %s -> %s\n" u v) edges;
    failwith (Printf.sprintf "%s: %d of %d edges" name n (List.length edges))
  end;
  let g = if reduced then reduce g else g in
  let cluster_of v = List.find_map (fun (i, _, vs) -> if List.mem v vs then Some i else None) groups in
  IO.to_dot g ~name
    ~attrs:["rankdir", "RL"; "nodesep", "0.12"; "ranksep", "0.9"; "fontname", "Helvetica"; "compound", "true"; "newrank", "true"]
    ~vertex_attrs:(fun v -> ["shape", shape v; "fontname", "Helvetica"; "fontsize", "11"])
    ~edge_attrs:(fun _ _ w -> ("fontsize", "8") :: ("fontname", "Helvetica")
                              :: style (Option.value w ~default:""))
    ~clusters:cluster_of
    ~cluster_attrs:(fun i ->
      let _, l, _ = List.find (fun (j, _, _) -> i = j) groups in
      ["label", l; "style", "rounded"; "color", "gray60"; "fontname", "Helvetica"])

let views () =
  let groups = List.map (fun (_, l, vs) -> (l, vs)) groups in
  let shape v = match List.find_index (fun (_, vs) -> List.mem v vs) groups with
    | Some 0 -> "note" | Some (1 | 2) -> "box" | Some 7 -> "component" | _ -> "ellipse" in
  draw "views" groups edges shape

(* ---------- Reading the Rocq sources ----------

   Enough of Rocq to find the declarations: comments and strings are blanked,
   the text is cut into sentences at a period before a space, and each
   sentence that starts with a keyword is read from its tokens. Proofs are
   sentences too, but start with no keyword that is read here. *)

let blank_comments s =
  let n = String.length s in
  let b = Buffer.create n in
  let rec code i depth =
    if i >= n then ()
    else if i + 1 < n && s.[i] = '(' && s.[i + 1] = '*' then (Buffer.add_string b "  "; code (i + 2) (depth + 1))
    else if depth > 0 && i + 1 < n && s.[i] = '*' && s.[i + 1] = ')' then (Buffer.add_string b "  "; code (i + 2) (depth - 1))
    else if s.[i] = '"' then (Buffer.add_char b ' '; text (i + 1) depth)
    else (Buffer.add_char b (if depth > 0 && s.[i] <> '\n' then ' ' else s.[i]); code (i + 1) depth)
  and text i depth =
    if i >= n then ()
    else if s.[i] = '"' && i + 1 < n && s.[i + 1] = '"' then text (i + 2) depth
    else if s.[i] = '"' then (Buffer.add_char b ' '; code (i + 1) depth)
    else text (i + 1) depth
  in
  code 0 0;
  Buffer.contents b

let is_space c = c = ' ' || c = '\n' || c = '\t' || c = '\r'

let sentences s =
  let n = String.length s in
  let acc = ref [] and start = ref 0 in
  for i = 0 to n - 1 do
    if s.[i] = '.' && (i + 1 = n || is_space s.[i + 1]) then begin
      acc := String.sub s !start (i - !start) :: !acc;
      start := i + 1
    end
  done;
  List.rev !acc

let is_ident c = match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' | '@' -> true
  | _ -> false

let tokens s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else if is_space s.[i] then go (i + 1) acc
    else if is_ident s.[i] then begin
      let j = ref i in
      while !j < n && is_ident s.[!j] do incr j done;
      go !j (String.sub s i (!j - i) :: acc)
    end
    else if i + 1 < n && s.[i] = ':' && s.[i + 1] = '=' then go (i + 2) (":=" :: acc)
    else if i + 1 < n && s.[i] = '<' && (s.[i + 1] = ':' || s.[i + 1] = '+') then go (i + 2) (String.sub s i 2 :: acc)
    else go (i + 1) (String.make 1 s.[i] :: acc)
  in
  go 0 []

(* the last part of a qualified name: [spec.UnionFind.UnionFindOf] is [UnionFindOf] *)
let base q =
  let q = if q <> "" && q.[0] = '@' then String.sub q 1 (String.length q - 1) else q in
  match List.rev (String.split_on_char '.' q) with x :: _ -> x | [] -> q

let opens = ["("; "{"; "["] and closes = [")"; "}"; "]"]

(* the tokens of a group opened before [toks], and the tokens after it *)
let group toks =
  let rec go toks depth acc = match toks with
    | [] -> (List.rev acc, [])
    | t :: r when List.mem t closes && depth = 1 -> (List.rev acc, r)
    | t :: r -> go r (if List.mem t opens then depth + 1 else if List.mem t closes then depth - 1 else depth) (t :: acc)
  in
  go toks 1 []

(* skip a term, up to a token that ends it at depth 0 *)
let rec skip_term toks depth = match toks with
  | [] -> []
  | t :: _ when depth = 0 && List.mem t ["with"; "<:"; ":"; ":="; "<+"] -> toks
  | t :: r -> skip_term r (if List.mem t opens then depth + 1 else if List.mem t closes then depth - 1 else depth)

(* skip the [with Definition x := t] that refine a signature *)
let rec skip_withs = function
  | "with" :: ("Definition" | "Module") :: _ :: ":=" :: r -> skip_withs (skip_term r 0)
  | toks -> toks

(* A module or module type header after its name: the signatures of its
   parameters, those it is ascribed ([<:] or [:]), and, if it is defined
   with [:=], the modules it is made of ([A <+ B], or a functor [F] applied). *)
type header = { params : string list; ascribed : string list; made_of : string list option }

let header toks =
  let rec binders toks acc = match toks with
    | "(" :: r ->
      let inner, rest = group r in
      let inner = List.filter (fun t -> t <> "Import" && t <> "Export") inner in
      let rec split names = function
        | ":" :: sg :: _ -> List.map (fun _ -> sg) names
        | x :: r -> split (x :: names) r
        | [] -> [] in
      binders rest (List.rev_append (split [] inner) acc)
    | _ -> (List.rev acc, toks) in
  let params, toks = binders toks [] in
  let rec ascr toks acc = match toks with
    | ("<:" | ":") :: sg :: r -> ascr (skip_withs r) (sg :: acc)
    | ":=" :: r ->
      let rec parts toks acc = match toks with
        | m :: r ->
          let r = skip_withs r in
          (match r with "<+" :: r -> parts r (m :: acc) | _ -> List.rev (m :: acc))
        | [] -> List.rev acc in
      (List.rev acc, Some (parts r []))
    | _ -> (List.rev acc, None) in
  let ascribed, made_of = ascr toks [] in
  { params; ascribed; made_of }

type mtype = { name : string; file : string; h : header; mutable incl : string list; mutable mentions : string list }
type modl = { path : string; mfile : string; mh : header }
type cls = { cname : string; cfile : string; requires : string list }
type provides = { ppath : string; pfile : string; pcls : string; how : string }

(* a module type, a module, a class, or a module that provides a class *)
type decl = Mtype of mtype | Modl of modl | Cls of cls | Provides of provides

(* the attributes before a sentence: whether it is local, and the rest *)
let rec attributes local = function
  | "#" :: "[" :: r ->
    let inner, r = group r in
    attributes (local || List.mem "local" inner) r
  | "Local" :: r -> attributes true r
  | ("Global" | "Program" | "Polymorphic") :: r -> attributes local r
  | toks -> (local, toks)

let file_base f = Filename.remove_extension (Filename.basename f)

let read_file f =
  let ic = open_in_bin f in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let scan f =
  let decls = ref [] in
  (* the open modules, module types and sections, innermost first *)
  let stack = ref [] in
  let path () =
    String.concat "." (file_base f :: List.rev_map snd (List.filter (fun (k, _) -> k = `Module) !stack)) in
  let in_mtype () = List.find_map (fun (k, n) -> match k with `Mtype d -> Some (n, d) | _ -> None) !stack in
  List.iter (fun sentence ->
    let local, toks = attributes false (tokens sentence) in
    match toks with
    | "Module" :: "Type" :: name :: r ->
      let h = header r in
      let d = Mtype { name; file = f; h; incl = Option.value h.made_of ~default:[]; mentions = [] } in
      decls := d :: !decls;
      if h.made_of = None then stack := (`Mtype d, name) :: !stack
    | "Module" :: r ->
      let r = match r with ("Import" | "Export") :: r -> r | r -> r in
      (match r with
       | name :: r ->
         let h = header r in
         if h.made_of = None then begin
           if in_mtype () = None then decls := Modl { path = path () ^ "." ^ name; mfile = f; mh = h } :: !decls;
           stack := (`Module, name) :: !stack
         end
         else if h.params <> [] || h.ascribed <> [] then
           decls := Modl { path = path () ^ "." ^ name; mfile = f; mh = h } :: !decls
       | [] -> ())
    | "Section" :: name :: _ -> stack := (`Section, name) :: !stack
    | "End" :: name :: _ ->
      let rec pop = function (_, n) :: r -> if n = name then r else pop r | [] -> [] in
      stack := pop !stack
    | "Include" :: m :: _ ->
      (match in_mtype () with
       | Some (_, Mtype d) -> d.incl <- d.incl @ [m]
       | _ -> ())
    | ("Axiom" | "Parameter" | "Parameters" | "Axioms") :: r ->
      (match in_mtype () with
       | Some (_, Mtype d) -> d.mentions <- d.mentions @ List.map base r
       | _ -> ())
    | "Class" :: name :: r ->
      let rec reqs acc = function
        | "`" :: ("{" | "(" | "[") :: r ->
          let r = match r with "!" :: r -> r | r -> r in
          (match r with c :: r -> reqs (base c :: acc) r | [] -> acc)
        | _ :: r -> reqs acc r
        | [] -> List.rev acc in
      decls := Cls { cname = name; cfile = f; requires = reqs [] r } :: !decls
    | "Instance" :: r when not local ->
      let r = match r with ":" :: _ -> r | _ :: r -> r | [] -> [] in
      let rec colon toks depth = match toks with
        | ":" :: r when depth = 0 -> Some r
        | t :: r -> colon r (if List.mem t opens then depth + 1 else if List.mem t closes then depth - 1 else depth)
        | [] -> None in
      let rec after_forall = function
        | "forall" :: r -> let rec comma = function "," :: r -> r | _ :: r -> comma r | [] -> [] in after_forall (comma r)
        | toks -> toks in
      (match colon r 0 with
       | Some r -> (match after_forall r with
           | c :: _ -> decls := Provides { ppath = path (); pfile = f; pcls = base c; how = "instance" } :: !decls
           | [] -> ())
       | None -> ())
    | "Hint" :: "Extern" :: _ :: "(" :: c :: _ when not local ->
      decls := Provides { ppath = path (); pfile = f; pcls = base c; how = "hint" } :: !decls
    | _ -> ())
    (sentences (blank_comments (read_file f)));
  List.rev !decls

(* where a file is: [algo/path] for [src/theory/algo/path/Dijkstra.v], [model] for [src/theory/model/Sigs.v] *)
let area f =
  let parts = String.split_on_char '/' (Filename.dirname f) in
  let rec after = function "theory" :: r -> r | _ :: r -> after r | [] -> [] in
  match after parts with [] -> Filename.dirname f | r -> String.concat "/" r

(* clusters, in order of first use, from [(cluster, vertex)] *)
let clusters pairs =
  List.fold_left (fun acc (c, v) ->
      match List.assoc_opt c acc with
      | Some vs -> if List.mem v !vs then acc else (vs := !vs @ [v]; acc)
      | None -> acc @ [c, ref [v]]) [] pairs
  |> List.map (fun (c, vs) -> (c, !vs))

(* ---------- The weights: which laws each algorithm needs ---------- *)

let weights decls =
  let mtypes = List.filter_map (function Mtype d -> Some (d.name, d) | _ -> None) decls in
  let stdlib q = String.length q > 7 && String.sub q 0 7 = "Orders." in
  (* the algebra: built on monoids or orders, by inclusion, or laws over them *)
  let alg = Hashtbl.create 32 in
  List.iter (fun n -> Hashtbl.replace alg n ()) ["MonoidSig"; "OrderSig"];
  let is_alg q = stdlib q || Hashtbl.mem alg (base q) in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter (fun (n, (d : mtype)) ->
      if not (Hashtbl.mem alg n)
         && (List.exists is_alg d.incl || (d.h.params <> [] && List.for_all is_alg d.h.params)) then
        (Hashtbl.replace alg n (); changed := true)) mtypes
  done;
  let sig_node q = if stdlib q then q else base q in
  let pairs = ref [] and edges = ref [] in
  let add c v = pairs := (c, v) :: !pairs in
  List.iter (fun (n, (d : mtype)) -> if Hashtbl.mem alg n then begin
      add ("Signatures: " ^ area d.file ^ "/" ^ Filename.basename d.file) n;
      List.iter (fun q -> if is_alg q then begin
          if stdlib q then add "Stdlib Orders" q;
          edges := (n, sig_node q, "includes") :: !edges end) d.incl;
      List.iter (fun q -> if is_alg q then edges := (n, sig_node q, "over") :: !edges) d.h.params
    end) mtypes;
  List.iter (function
    | Modl m when List.exists is_alg m.mh.params || List.exists is_alg m.mh.ascribed ->
      add (area m.mfile) m.path;
      List.iter (fun q -> if is_alg q then begin
          if stdlib q then add "Stdlib Orders" q;
          edges := (m.path, sig_node q, "needs") :: !edges end) m.mh.params;
      List.iter (fun q -> if is_alg q then edges := (m.path, sig_node q, "implements") :: !edges) m.mh.ascribed
    | _ -> ()) decls;
  let groups = clusters (List.rev !pairs) in
  let shape v =
    if stdlib v || Hashtbl.mem alg v then "box" else "ellipse" in
  draw "weights" groups (List.rev !edges) shape

(* ---------- The containers: which sets, maps and queues each module takes ---------- *)

let containers decls =
  let mtypes = List.filter_map (function Mtype d -> Some (d.name, d) | _ -> None) decls in
  let ends_with suffix n =
    let k = String.length suffix and l = String.length n in
    l >= k && String.sub n (l - k) k = suffix in
  (* the containers: these, what includes one, and laws over them *)
  let con = Hashtbl.create 32 in
  List.iter (fun n -> Hashtbl.replace con n ())
    ["EqSig"; "SetSig"; "MapSig"; "PArraySig"; "VecSig"; "MatSig"; "ElemSig"; "PQueueOf";
     "FibHeapOf"; "UnionFindOf"; "FrontierSig"; "LabelSig"; "FiniteSig"];
  let is_con q = Hashtbl.mem con (base q) in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter (fun (n, (d : mtype)) ->
      if not (Hashtbl.mem con n)
         && (List.exists is_con d.incl
             || (ends_with "Laws" n && d.h.params <> [] && List.for_all is_con d.h.params)) then
        (Hashtbl.replace con n (); changed := true)) mtypes
  done;
  let pairs = ref [] and edges = ref [] in
  let add c v = pairs := (c, v) :: !pairs in
  List.iter (fun (n, (d : mtype)) -> if Hashtbl.mem con n then begin
      add ("Signatures: " ^ area d.file ^ "/" ^ Filename.basename d.file) n;
      List.iter (fun q -> if is_con q then edges := (n, base q, "includes") :: !edges) d.incl;
      List.iter (fun q -> if is_con q then edges := (n, base q, "over") :: !edges) d.h.params
    end) mtypes;
  (* a module that implements a container is drawn on its own; the others
     that take one, by directory, as almost every algorithm takes a set or a
     map: [algo/path (9 files)] needs what any functor of those files takes *)
  let takers = List.filter_map (function
    | Modl m when not (List.exists is_con m.mh.ascribed) && List.exists is_con m.mh.params ->
      Some (area m.mfile, m.mfile, List.filter is_con m.mh.params)
    | _ -> None) decls in
  let dir a =
    let n = List.length (List.sort_uniq compare (List.filter_map (fun (a', f, _) -> if a = a' then Some f else None) takers)) in
    Printf.sprintf "%s (%d file%s)" a n (if n = 1 then "" else "s") in
  let dirs = ref [] in
  List.iter (function
    | Modl m when List.exists is_con m.mh.ascribed ->
      add ("Implementations: " ^ area m.mfile) m.path;
      List.iter (fun q -> if is_con q then edges := (m.path, base q, "implements") :: !edges) m.mh.ascribed;
      List.iter (fun q -> if is_con q then edges := (m.path, base q, "takes") :: !edges) m.mh.params
    | _ -> ()) decls;
  List.iter (fun (a, _, qs) ->
      let d = dir a in
      add "Taken by the functors in" d;
      if not (List.mem d !dirs) then dirs := d :: !dirs;
      List.iter (fun q -> edges := (d, base q, "needs") :: !edges) qs) takers;
  let groups = clusters (List.rev !pairs) in
  let shape v =
    if Hashtbl.mem con v then "box" else if List.mem v !dirs then "folder" else "ellipse" in
  draw "containers" groups (List.rev !edges) shape

(* ---------- The spec classes: what a graph provides ---------- *)

let spec decls =
  let classes = List.filter_map (function Cls c -> Some c.cname | _ -> None) decls in
  let is_class c = List.mem c classes in
  let pairs = ref [] and edges = ref [] in
  let add c v = pairs := (c, v) :: !pairs in
  List.iter (function
    | Cls c ->
      add ("Classes: " ^ area c.cfile ^ "/" ^ Filename.basename c.cfile) c.cname;
      List.iter (fun r -> if is_class r then edges := (c.cname, r, "requires") :: !edges) c.requires
    | _ -> ()) decls;
  List.iter (function
    | Mtype d ->
      let stated = List.sort_uniq compare (List.filter is_class d.mentions) in
      if stated <> [] then begin
        add "Signatures that state them" d.name;
        List.iter (fun c -> edges := (d.name, c, "states") :: !edges) stated
      end
    | Provides p when is_class p.pcls ->
      add ("Provided in " ^ area p.pfile) p.ppath;
      edges := (p.ppath, p.pcls, p.how) :: !edges
    | _ -> ()) decls;
  let groups = clusters (List.rev !pairs) in
  let shape v = if is_class v then "note" else if List.exists (function Mtype d -> d.name = v | _ -> false) decls then "box" else "ellipse" in
  draw ~reduced:true "spec" groups (List.rev !edges) shape

let () =
  match List.tl (Array.to_list Sys.argv) with
  | [] | ["views"] -> print_string (views ())
  | "weights" :: files -> print_string (weights (List.concat_map scan files))
  | "spec" :: files -> print_string (spec (List.concat_map scan files))
  | "containers" :: files -> print_string (containers (List.concat_map scan files))
  | _ -> prerr_endline "usage: views_graph [views | weights FILES | spec FILES | containers FILES]"; exit 2
