## Fungi (Fun-ctional G-raph Implementation)

Persistent graphs and their algorithms, in OCaml, extracted from a Rocq model
in which each is proved correct: traversals, cycles, topological sorting,
maximal cliques, Eulerian trails, strongly connected components, minimum
spanning trees, shortest paths, matchings and maximum flows, with the
Fibonacci heap and the union-find they use. The OCaml library, `fungi`, is in
`src/applic`; 

The extracted files are committed here, so building and using fungi needs only
OCaml: no Rocq. 

> Authors note: AI (claude specifically) was used to generate unit and some 
> property tests in the test directory. The library originally itself is 90% 
> organic human development. :-)

### Usage

Add `fungi` to the `libraries` of your dune stanza. `String_graph` and
`Int_graph` are graphs with every algorithm already applied:

```ocaml
    open Fungi;;

    let g = String_graph.(empty |> add_vertex "A" |> add_vertex "B" |> add_vertex "C"
                          |> add_weight 2. "A" "B" |> add_weight 3. "B" "C" |> add_weight 7. "A" "C");;

    let t = Result.get_ok (String_graph.Shortest.dijkstra g "A");;
    String_graph.Shortest.path t "C";;          (* Some ["A"; "B"; "C"] *)
    String_graph.Scc.count (String_graph.Scc.tarjan g);;   (* 3 *)
```

`Ready.Directed (V) (W)` makes one for any vertices `V` and weights `W`, and
`Ready.Undirected` an undirected one. Underneath, a graph is a functor over
an order on its vertices, and each algorithm a functor over a graph (and its
weights, when it needs them), which you can apply yourself:

```ocaml
    open Fungi;;

    module Net = Ordgraph.Make_ord(String);;

    let g = Net.(empty |> add_vertex "A"        |> add_vertex "B"        |> add_vertex "C"
                       |> add_weight 2. "A" "B" |> add_weight 3. "B" "C" |> add_weight 7. "A" "C");;

    module Paths = Shortest.Make(Net)(Float);;

    let t = Result.get_ok (Paths.dijkstra g "A");;
    Paths.path t "C";;          (* Some ["A"; "B"; "C"] *)
    Paths.distance t "C";;      (* Some 5. *)
```

The weights are any module with `zero`, `add` and `compare` (and `sub`, for
the flows): `Int`, `Float`, or Zarith's `Z` and `Q`, as they are. `Weight`
has the signatures. 

### Concepts

The library is designed in a manner that the algorithms always assume that the
Graph is "_well formed_". Technically you can adapt any structure you have into
a graph as long as you can supply the *vertices* and *successors of a given
vertex*. The correctness of the algorithms is partly dependent on the
well-formedness invariant. 

The algorithms typically use a common `View` interface to maintain a consistent
access pattern accross different graph structures. outside of the internal
`invb` function which checks if the graph invariant holds for your structure,
you can also use the `Check` functor to check for violations of the integrity of
your graph structure that may cause issues with the algorithms. 

```ocaml
    module Table = struct
        type elt          = int
        type 'w graph     = (int * int list) list
        let compare       = Int.compare
        let kind          = View.Directed
        let vertices_of g = List.map fst g
        let succs_of g u  = Option.value (List.assoc_opt u g) ~default:[]
    end

     module Table_check = View.Check (Table)

      let () = assert (Table_check.ok [ (1, [ 2 ]); (2, []) ])
      let v  = Table_check.violations [ (1, [ 2; 2 ]) ]
      (* [Duplicate_successor (1, 2); Not_a_vertex (1, 2)]: 1 lists 2 twice,
         and 2 is not a vertex *)

```

The Algorithms are mostly defined as functors accepting Graph structures with
a view that should after the fact follow certain laws acceptable by that
algorithm e.g. algorithms that use graph weights would need to satisfy the
`View.Weighted` interface. Additionaly some algorithms allow you to supply your
own critical data structures it can use in place of the default ones as long as
they also obey the supplied interface e.g. a `FrontierSig` for either a Stack or
Queue devices for use in traversal algorithms. To view specific algorithm usage
implementation see AGENTS.md file or docs

### The legacy graph (`fungi.legacy`)

`Fungi_legacy.Graph` is the older graph of this library, an adjacency list with
mutable tables of weights, and its algorithms. It is not verified: the tests
check it against the verified modules above, and several of its algorithms
were wrong until they did. It is kept for code that uses it, in a library of
its own: add `fungi.legacy` to the `libraries` of your dune stanza and
`open Fungi_legacy`. Each of its modules (`Graph`, `Heap`, `Treeset`,
`Unionfind`, `Axiom`) raises the alert `legacy`, which names the verified
module to use instead; `(flags (:standard -alert -legacy))` silences it. Where
this README says "the legacy `Graph`", it means `Fungi_legacy.Graph`.


```ocaml
    open Fungi_legacy;;
    (* create a graph with string nodes and float edges *)
    module SGraph = Graph.MakeGraph(struct 
        type t     = string
        type edge  = float
        let compare= String.compare
    end);;

    (* empty graph *)
    let s  = SGraph.empty;;

    (* add nodes *)
    let s'  = SGraph.add "A" s;;
    let s'' = SGraph.add "B" s';;

    (* add edge without weight *)
    let s'' = SGraph.add_edge "B" "A" s'';;
    (* add directed edges (with weights on them) *)
    let s'' = SGraph.add_weight 2. "A" "B" s'';;
    (* add bidirectional weighted edges (with weights on them) *)
    let s'' = SGraph.add_weight 2. "A" "B" s'';;

    (* Use dijkstra to find the shortest path - we need the AST of our edge type
    to compute paths (i.e Float.sub, Float.min ... etc) *)
    module SPath = SGraph.Path.Compute(Graph.Adapt(Float));;
    let path = SPath.dijkstra "A" "B" s'';;

    (* export graph to dot - build a serializer *)
    module Ser = struct 
        let string_of_elt = Fun.id
        let string_of_wgt = (Float.to_string)
        let elt_of_string = Fun.id
        let wgt_of_string = Float.of_string
    end;;
    module SGSer = SGraph.Serialize (Ser);;

    (* global attributes (applied to the whole graph) *)
    let gt   = SGSer.StyleTbl.create 1;;
    (* per edge style attributes, keyed by "<from>-<to>" *)
    let et   = SGSer.AttrbTbl.create 1;;
    (* per node style attributes, keyed by the node id *)
    let nt   = SGSer.AttrbTbl.create 1;;
    (* add a global attribute ... *)
    SGSer.StyleTbl.add gt "rankdir" "LR";;
    (* ... and a per-node one: colour node "A" green *)
    let na = SGSer.StyleTbl.create 1;;
    SGSer.StyleTbl.add na "color" "green";;
    SGSer.AttrbTbl.add nt "A" na;;

    (* render straight to a dot string - ids/labels/values are quoted+escaped *)
    let dot = SGSer.to_dot_string ~dir:true "toposort" gt nt et s'';;
    print_string dot;;

    (* or write directly to a file/channel *)
    let oc = open_out "graph.dot" in
    SGSer.to_dot_channel ~dir:true "toposort" gt nt et s'' oc;
    close_out oc;;

    (* the lazy sequence form is still available and is safely re-forceable *)
    let z = SGSer.to_dot ~dir:true "toposort" gt nt et s'';;
    z |> Seq.concat |> Seq.iter (fun s -> print_string (s ())) ;;

```

### Benchmarks, profiles and coverage

`bench/` measures the extracted code: `dune build @bench` runs its benchmarks,
`scripts/profile.py WORKLOAD` draws flame graphs of where a workload spends its
time and memory (or, with `--trace`, a Perfetto timeline of its garbage
collection), and `scripts/coverage.sh` reports which lines the tests run.
`bench/README.md` explains each.


