(******************************************************************************
 *                                                                            *
 *                                Fungi Graph                                 *
 *                        Functional Graph algorithms                         *
 *                                                                            *
 ******************************************************************************)
open Treeset;;
open Heap;;
open Unionfind;;
open Axiom;;

(**
    {1:graph Fungi Graph Library}


    The graph is held as an adjacency list representation with an optional
    persistent map to hold edge weights. Self edges are supported by their
    presence in both incoming and outgoing sets

    {v
    Map
        elt =>  inc       out       adj(Hashtbl)
    {
        "A" => ("B")     ("C")     <["C" -> 10.]>
        "B" => ("C","B") ("A","B") <["A" -> 20., "B" -> 30.]>
        "C" => ("A")     ("B")     <["B" -> 40.]>
    }
    v}

    {2:build building the graph}
    we can construct the graph above by defining our GraphElt with a string
    element and float edge like so.

    {@ocaml[
        module SGraph = Graph.MakeGraph(struct
            type t      = string
            type edge   = float
            let  compare= String.compare
        end);;
    ]}

    then we can add our elements into the graph.

    {@ocaml[
        let sg = SGraph.empty
            |> SGraph.add "A"
            |> SGraph.add "B"
            |> SGraph.add "C"
        ;;
    ]}

    then we can connect edges between elements. in our case we want a directed
    graph with float weights like so. (For unweighted graphs a separate {i
    SGraph.add_edge } to connect edges)

    {@ocaml[
        let sg = sg
            |> SGraph.add_weight 10. "A" "C"
            |> SGraph.add_weight 20. "B" "A"
            |> SGraph.add_weight 30. "B" "B"
            |> SGraph.add_weight 40. "C" "A"
        ;;
    ]}

    we could also construct an adjacency list representation ahead and add all
    at once. This may still need the elements to have already been added in the
    graph.

    {@ocaml[
        [
            ("A", [("C", 10.);]);
            ("B", [("A", 20.);("B", 30.)]);
            ("C", [("A", 40.);]);
        ] |> SGraph.of_weights adjlist
    ]}

    {3:undirected Undirected graphs }

    For undirected graphs, the edges representation will be such that the
    element will be mirrored in both incoming of the head and outgoing of the
    tail. Here we use {i SGraph.of_weights2 } which creates a bidirectional edge
    which is structurally an undirected graph (we use {i SGraph.ensure } to
    ensure the elements are already in the graph!).

    {@ocaml[
        [
            ("A", [("C", 10.);]);
            ("B", [("A", 20.);("B", 30.)]);
            ("C", [("A", 40.);]);
        ] |> SGraph.of_weights2 adjlist
          (List.fold_left
            (Fun.flip (SGraph.ensure)) SGraph.empty ["A";"B";"C";])
    ]}

    the graph will structurally look like so:

    {v
    Map
        elt =>  inc       out       adj(Map)
    {
        "A" => ("B")     ("C","B")  <["C" -> 10., "B" -> 20.]>
        "B" => ("C","B") ("A","B")  <["A" -> 20., "B" -> 30., "C" -> 40.]>
        "C" => ("A","B") ("B","A")  <["B" -> 40., "A" -> 10.]>
    }
    v}
*)

(** {2:views Views}

    Algorithms read a graph through a {!module-type-View}: anything that can enumerate
    its vertices, the successors and predecessors of a vertex, and the
    weight of an edge. This mirrors [GraphOps], [PredOps] and [Weighted] in
    the Rocq specification (src/theory/spec/Graph.v).

    The adjacency-set graph built by {!MakeGraph} is one view; a matrix, a
    map to lists, or any other structure can be another. With a graph module
    [G = MakeGraph (E)], run the algorithms on your own representation:

    {@ocaml[
        module M = G.Algorithms (G.Derive (MatrixView))
        let order = M.toposort matrix
    ]}

    Results use [G]'s vertex and edge sets, so they can be compared with,
    or fed into, the adjacency-set graph directly. *)

(** The minimum a representation provides. For every well-formed graph [g]
    (the laws of [GraphLaws], [PredLaws] and [WeightedLaws] in the Rocq
    spec):
    - [fold_vertices] visits each vertex exactly once;
    - [fold_succs f u g] visits each successor of the vertex [u] exactly
      once, and every successor is a vertex of [g];
    - [fold_preds f v g] visits exactly the [u] with an edge [u -> v];
    - [weight u v g = Some _] only if [u -> v] is an edge. An edge may have
      no weight, but weighted algorithms raise [Not_found] on it.

    Algorithms visit vertices and neighbours in ascending order of the
    element's [compare] (they collect them into ordered sets), so the fold
    order of a view doesn't change results. The one exception is the order
    of [fold_vertices], which sets the vertex order of matrix results such
    as [wgtmatrix] and [floydwarshall]. *)
module type View = sig
    type t
    type elt
    type edge

    val fold_vertices: (elt -> 'a -> 'a) -> t -> 'a -> 'a
    val fold_succs:    (elt -> 'a -> 'a) -> elt -> t -> 'a -> 'a
    val fold_preds:    (elt -> 'a -> 'a) -> elt -> t -> 'a -> 'a
    val weight:        elt -> elt -> t -> edge option
end

(** What the algorithms consume: a {!module-type-View} plus the operations they call in
    inner loops. Get one from a [View] with [Derive], or implement it
    directly when the representation answers these faster (as the
    adjacency-set graph does). *)
module type Access = sig
    include View

    module AdjSet: TSet with type t := elt

    (** number of vertices *)
    val cardinal:   t -> int

    (** successors of a vertex *)
    val succset:    elt -> t -> elt AdjSet.set

    (** predecessors of a vertex *)
    val predset:    elt -> t -> elt AdjSet.set

    (** [weights_of u g v] is [weight u v g], staged so a representation can
        look [u] up once for all its edges *)
    val weights_of: elt -> t -> elt -> edge option
end

(** Implementation signature for algorithms for working with strongly connected
    components *)
module type SccImpl = sig

    type elt
    type graph

    type sccnode = {
        link: int;
        node: elt;
        indx: int
    };;

    module AdjSet : TSet     with type t   := elt

    module SccTbl: Hashtbl.S with type key := sccnode
    module SccSet: TSet      with type t   := sccnode
    module SccMap: Map.S     with type key := int

    type solution =  {
        disc: sccnode SccSet.set;
        onst: elt     AdjSet.set;
        stck: sccnode list;
        sccs: elt     SccTbl.t;
        time: int;
    }

    val tarjan:   graph -> solution
    val kosaraju: graph -> solution
end

(** Implementation signature for generating Cliques  *)
module type ClusterImpl = sig
    type elt
    type graph

    module AdjSet:  TSet     with type t   := elt

    val bronkerbosch:  graph -> elt AdjSet.set list
    val bronkerbosch2: graph -> elt AdjSet.set list
end

(** Signature abstracting edge values from implementation. Measurable could be int
    or float or any ast implementing space. concepts such as infinity are
    handled separately from the final implementation so they can be used in
    places like Path finding or Flow algorithms `*)
module type Measurable = sig
    include Space

    type edge

    val measure: edge -> t wrap
end

(** Simple adapter for some types to save some boilerplate in some cases
    example: Building a Compute module to compute the shortest path using dijkstra

    {@ocaml [

      (* create a graph type using string nodes and float edges *)
      module SGraph = MakeGraph(struct
        type t      = string
        type edge   = float
        let compare = String.compare
      end)

      (* ... add nodes and edges ... *)

      (* Use compute to build a Path module - use biject to simplify the code *)
      module SPath = SGraph.Path.Compute(Adapt(Float));;

      (* perform the computation *)
      let _ = SPath.dijkstra (* arguments... *)
    ]}*)
module Adapt(T: Space): Measurable with type edge = T.t and type t = T.t = struct

    include T

    type t         = T.t
    type edge      = t

    let  compare   = T.compare
    let  measure e = `Val e
end

(** Path finding: everything except the measured algorithms in [Compute] *)
module type PathBase = sig
    type elt
    type edge
    type graph
    type 'b ctx

    type 'c pathelt = { from: elt; next: elt; via: elt; value: 'c; }
    type path      := (edge option pathelt) list

    val mkpath: elt -> elt -> 'a -> 'a pathelt

    val hierholzer: ?undirected:bool -> ?endpoints:(graph -> (elt * elt * int) option) -> graph -> (elt list) option
    val naivedfs:   graph -> (path ctx -> bool) -> elt -> path
    val naivebfs:   graph -> (path ctx -> bool) -> elt -> path
end

(** Measured path finding algorithms; [mt] is the measure's value type *)
module type PathCompute = sig
    type elt
    type edge
    type graph
    type mt
    type 'c pathelt

    module EdgeSet:  TSet  with type t    := (elt * elt)

    type measure = mt wrap

    module PathList: Ordinal with type order = measure         and type t     = measure pathelt
    module PathHeap: FibHeap with type node  = measure pathelt and type order = measure
    module PathSet : TSet    with type t    := measure pathelt

    val dijkresolve:   elt -> (elt * measure) list -> (elt * elt * measure) list -> (elt * measure) list
    val dijkstra:      elt -> elt -> graph -> ((elt * measure) list)
    val astar:         (elt -> measure) -> elt -> elt -> graph -> (elt * measure) list
    val bellresolve:   elt -> elt -> PathList.t PathSet.set -> (elt * measure) list
    val bellmanford:   elt -> elt -> graph -> ((elt * measure) list * (elt * elt) EdgeSet.set)
    val floydwresolve: elt -> elt -> measure array array -> int wrap array array -> (int * elt) list -> (elt * measure) list option
    val floydwarshall: ?negcycles:(bool) -> graph -> (measure array array * int wrap array array * (int * elt) list)
end

(** Flow algorithms; [mt] is the measure's value type *)
module type FlowImpl = sig
    type elt
    type edge
    type graph
    type mt

    type measure = mt wrap
    type state = {
        mutable flow: edge
    }
    module Flowtbl: Hashtbl.S with type key = (elt * elt)

    val fordfulkerson:  ?maxit:int -> state Flowtbl.t -> elt -> elt -> graph -> measure
    val edmondskarp:    ?maxit:int -> state Flowtbl.t -> elt -> elt -> graph -> measure
end

(** Matching algorithms on graphs e.g gale-shapely *)
module type MatchingImpl = sig
    type elt
    type edge
    type graph

    module AdjSet:  TSet with type t := elt
    module EdgeSet: TSet with type t := (elt * elt)

    val hall: graph -> elt AdjSet.set -> bool
    module Compute(_: Measurable with type t = edge and type edge = edge): sig
        val galeshapely: graph -> elt AdjSet.set -> elt AdjSet.set -> (elt * elt) EdgeSet.set
    end
end

(** Minimum spanning trees over any representation: the tree is returned
    as its weighted edges, in the order they were chosen; [mt] is the
    measure's value type *)
module type SpanImpl = sig
    type elt
    type edge
    type graph
    type mt

    module EdgeDisj: UnionFind with type elt = elt
    val cost:    graph -> mt
    val prim:    elt -> graph -> (elt * elt * edge) list
    val kruskal: graph -> (elt * elt * edge) list
end

(** Every algorithm, over a graph of type [graph] read through an [Access] *)
module type AlgoImpl = sig
    type elt
    type edge
    type graph
    type 'b ctx

    module AdjSet:  TSet with type t := elt
    module EdgeSet: TSet with type t := (elt * elt)

    (* traversal state *)
    type state := (elt option * elt)

    (* traversal callback *)
    type ('a, 'b) cback := 'a -> 'b ctx -> 'b ctx

    (** breadth first search, see [Graph.bfs] *)
    val bfs:        (state Queue.t, 'b) cback -> (state Queue.t, 'b) cback -> graph -> elt -> 'b -> 'b

    (** depth first search, see [Graph.dfs] *)
    val dfs:        (state Stack.t, 'b) cback -> (state Stack.t, 'b) cback -> graph -> elt -> 'b -> 'b

    (** vertices in [fold_vertices] order *)
    val vertices:   graph -> elt list

    (** whether edge from f to t exists *)
    val has_edge:   elt -> elt -> graph -> bool

    (** sequence of edges *)
    val edgeseq:    graph -> (elt * elt) Seq.t

    (** sequence of edges and weight values *)
    val edgewgtseq: graph -> (elt * elt * edge) Seq.t

    (** in and out degree for each elt *)
    val degtable:   (elt, int * int) Hashtbl.t -> graph -> unit

    (** 2d weights (edge values) and the elt for each array index *)
    val wgtmatrix:  (edge -> 'b) -> 'b -> graph -> ('b array array) * ((int * elt) list)

    (** undirected eulerian path: start and end points *)
    val undeulpath: graph -> (elt * elt * int) option

    (** directed eulerian path: start and end points *)
    val direulpath: graph -> (elt * elt * int) option

    (** toposort (happens-before), assuming a DAG *)
    val toposort:   graph -> elt list

    (** acyclic if no cycle can be formed from any element, for directed graphs
        only: in an undirected graph, any edge counts as a cycle, as it goes both
        ways. {!Acyclic} handles both kinds. *)
    val is_acyclic: graph -> bool

    module Scc: SccImpl with
        type       elt     := elt
        and type   graph   := graph
        and module AdjSet  := AdjSet

    module Cluster: ClusterImpl with
        type       elt     := elt
        and type   graph   := graph
        and module AdjSet  := AdjSet

    module Path: sig
        include PathBase with
            type       elt     := elt
            and type   edge    := edge
            and type   graph   := graph
            and type   'b ctx  := 'b ctx

        module Compute(Measure: Measurable with type t = edge and type edge = edge): PathCompute with
            type       elt       := elt
            and type   edge      := edge
            and type   graph     := graph
            and type   mt        := Measure.t
            and type   'c pathelt:= 'c pathelt
            and module EdgeSet   := EdgeSet
    end

    module Flow(Measure: Measurable with type t = edge and type edge = edge): FlowImpl with
        type       elt     := elt
        and type   edge    := edge
        and type   graph   := graph
        and type   mt      := Measure.t

    module Matching: MatchingImpl with
        type       elt     := elt
        and type   edge    := edge
        and type   graph   := graph
        and module AdjSet  := AdjSet
        and module EdgeSet := EdgeSet

    module Span(Measure: Measurable with type edge = edge): SpanImpl with
        type       elt     := elt
        and type   edge    := edge
        and type   graph   := graph
        and type   mt      := Measure.t
end

(** Vertex carries node information  *)
module type VertexImpl = sig
    type elt
    type adj
    type edge
    type weights

    include Set.OrderedType  with type t   := adj
    module  NodeMap: Map.S   with type key := elt

    val empty  : elt -> adj
    val weights: elt -> adj NodeMap.t -> weights
    val edge   : elt -> elt -> adj NodeMap.t -> edge
    val edge2  : elt -> weights -> edge
    val edgeo  : elt -> elt -> adj NodeMap.t -> edge option
    val update : elt -> weights -> edge -> weights
    val ensure : elt -> weights -> edge -> weights
end

(** Routines for dumping out graphs *)
module type SerDe = sig
    type elt
    type edge

    val string_of_elt: elt  -> string
    val string_of_wgt: edge -> string

    val elt_of_string: string -> elt
    val wgt_of_string: string -> edge
end

(** the graph node (GraphElt.t) and edge types *)
module type GraphElt = sig
    type edge
    include Set.OrderedType
end

(** Graph Signature *)
module type Graph = sig

    type 'a t
    type elt    (* Main graph node *)
    type edge   (* Type of edge *)

    (** Adjacency set hold either incoming or outgoing elements *)
    module AdjSet:  TSet      with type t   := elt

    (** Weights hold a mapping of a Vertex node to outgoing edges in the
        adjacency list with the weight values of type edge. It is a persistent
        map so edge weights share the same immutable/functional semantics as the
        rest of the graph *)
    module Weights: Map.S with type key := elt

    (** Vertex adjacency type  *)
    type adj = {
        inc: elt AdjSet.set; (* incoming set *)
        out: elt AdjSet.set; (* outgoing set *)
        lab: elt;            (* label *)
        edg: edge Weights.t; (* Weights edges *)
    }

    (** traversal context for breadth and depth first search *)
    type 'b ctx = {
        stop: bool;           (* whether to stop a recurse *)
        prev: elt option;     (* the previous element, None if start *)
        elt:  elt;            (* the current node *)
        vis:  elt AdjSet.set; (* the visited nodes *)
        acc:  'b;             (* the accumulator *)
    }

    (** Mapping of nodes to their adjacency sets and Vertex information *)
    module NodeMap: Map.S with type key := elt

    (** Set for holding edges for use in some algorithms *)
    module EdgeSet: TSet  with type t   := (elt * elt)

    (** Vertex implementation holding adjacency information *)
    module Vertex: VertexImpl with
        type       elt     := elt             (* The node element *)
        and type   adj     := adj             (* The adjacency information *)
        and type   weights := edge Weights.t  (* Persistent map holding edge weights *)
        and type   edge    := edge            (* The edge type *)
        and module NodeMap := NodeMap         (* Module for manipulating the map *)

    module Scc: sig
        include SccImpl with
            type       elt     := elt      (* The node element *)
            and type   graph   := adj NodeMap.t
            and module AdjSet  := AdjSet   (* Adjacency set manipulation *)

        type sccedge = (int list * adj NodeMap.t)

        val induced: adj NodeMap.t -> elt SccTbl.t -> sccedge SccMap.t
    end

    module Cluster: ClusterImpl with
        type       elt     := elt      (* The node element *)
        and type   graph   := adj NodeMap.t
        and module AdjSet  := AdjSet   (* Adjacency set manipulation *)

    module Path: sig
        include PathBase with
            type       elt     := elt            (* The node element *)
            and type   edge    := edge           (* The edge type *)
            and type   graph   := adj NodeMap.t
            and type   'b ctx  := 'b ctx         (* traversal context *)

        module Compute(Measure: Measurable with type t = edge and type edge = edge): sig
            include PathCompute with
                type       elt       := elt
                and type   edge      := edge
                and type   graph     := adj NodeMap.t
                and type   mt        := Measure.t
                and type   'c pathelt:= 'c pathelt
                and module EdgeSet   := EdgeSet

            val johnsons: elt -> adj NodeMap.t -> (adj NodeMap.t * (elt -> elt -> edge -> edge))
        end
    end

    (** converting the graph into serializable formats *)
    module Serialize(_:SerDe with type elt := elt and type edge := edge): sig

        module StyleTbl: Hashtbl.S with type key = string
        module AttrbTbl: Hashtbl.S with type key = string
        module ClstrTbl: Hashtbl.S with type key = int

        type attrs   := (string StyleTbl.t)
        type attrmap := (string StyleTbl.t) AttrbTbl.t
        type clstmap := (string StyleTbl.t) ClstrTbl.t

        val to_csv: adj NodeMap.t -> ((unit -> string) Seq.t) Seq.t
        val to_dot: ?dir:bool -> ?sub:bool -> string -> attrs -> attrmap -> attrmap -> adj NodeMap.t -> (unit -> string) Seq.t Seq.t
        (* to_dot_string: render to a single graphviz dot string. Node ids,
           labels and attribute values are quoted/escaped so arbitrary
           element/weight strings are safe. Undirected graphs collapse
           reciprocal edges to a single edge statement. *)
        val to_dot_string: ?dir:bool -> ?sub:bool -> string -> attrs -> attrmap -> attrmap -> adj NodeMap.t -> string
        (* to_dot_channel: like to_dot_string but writes to an out_channel *)
        val to_dot_channel: ?dir:bool -> ?sub:bool -> string -> attrs -> attrmap -> attrmap -> adj NodeMap.t -> out_channel -> unit
        val to_dot_cluster: ?dir:bool -> string -> (int -> int list -> string) -> attrs -> clstmap  -> attrmap -> attrmap -> (int list * adj NodeMap.t) Scc.SccMap.t -> (unit -> string) Seq.t Seq.t

    end

    (** Graph Flow algorithms *)
    module Flow(Measure: Measurable with type t = edge and type edge = edge): FlowImpl with
        type       elt     := elt
        and type   edge    := edge
        and type   graph   := adj NodeMap.t
        and type   mt      := Measure.t

    (** Matching algorithms on graphs  e.g gale-shapely *)
    module Matching: MatchingImpl with
        type       elt     := elt
        and type   edge    := edge
        and type   graph   := adj NodeMap.t
        and module AdjSet  := AdjSet
        and module EdgeSet := EdgeSet

    (** Minimum Spanning Trees algorithms on graphs i.e kruskal and prims *)
    module Span: functor(Measure: Measurable with type edge = edge) -> sig
        module EdgeDisj: UnionFind with type elt = elt
        val cost:    adj NodeMap.t -> Measure.t
        val prim:    elt -> adj NodeMap.t -> adj NodeMap.t
        val kruskal: ?connect:(Measure.edge -> elt -> elt -> adj NodeMap.t -> adj NodeMap.t) -> adj NodeMap.t -> adj NodeMap.t
    end

    (** {3 Other representations} *)

    (** A representation's minimal interface: see {!module-type-View} *)
    module type VIEW   = View   with type elt := elt and type edge := edge

    (** What the algorithms consume: see {!Access} *)
    module type ACCESS = Access with type elt := elt and type edge := edge and module AdjSet := AdjSet

    (** Complete a [VIEW] into an [ACCESS] by folding *)
    module Derive(V: VIEW): ACCESS with type t = V.t

    (** This adjacency-set graph as an [ACCESS] *)
    module Canonical: ACCESS with type t = adj NodeMap.t

    (** Every algorithm over a representation [G]. [Algorithms (Canonical)]
        gives the algorithms of this module, except that [Span] returns edge
        lists instead of graphs and [Scc.induced] / [Path.Compute.johnsons],
        which build adjacency-set graphs, are missing. *)
    module Algorithms(G: ACCESS): AlgoImpl with
        type       elt     := elt
        and type   edge    := edge
        and type   graph   := G.t
        and type   'b ctx  := 'b ctx
        and module AdjSet  := AdjSet
        and module EdgeSet := EdgeSet

    (** An empty graph *)
    val empty:       adj NodeMap.t

    val equal:       elt -> elt -> bool

    (** Add a new node with its label -> ( ... , nodedata), this will replace
        existing entries *)
    val add:         elt -> adj NodeMap.t -> adj NodeMap.t

    (** only adds and updates if the value was not already present, otherwise
        leaves as is to avoid overwriting *)
    val ensure:      elt -> adj NodeMap.t -> adj NodeMap.t

    (** same as ensure but verifies a sequence of elements *)
    val ensureall:   adj NodeMap.t -> elt Seq.t -> adj NodeMap.t

    (** only adds and updates if the value was not already present, otherwise
        leaves as is but adds edge from nodeKey as a contingency *)
    val ensureof:    elt -> elt -> adj NodeMap.t -> adj NodeMap.t

    (** directly place elements into the graph - does not check if all edges
       are resolvable *)
    val emplace:     adj -> elt -> adj NodeMap.t -> adj NodeMap.t

    (** directly place elements into the graph - ensures edges exist and
       adds them otherwise *)
    val emplaceadj:  adj -> elt -> adj NodeMap.t -> adj NodeMap.t

    (**
    Add a directed edge [(tail)] --> [(head)] such that the tails outgoing
    set points to the heads incoming set. nonexistent nodes don't resolve
    and no error is raised in that case - it is up to the user to ensure the nodes already exist in
    the graph e.g using `Graph.ensure` function
    *)
    val add_edge:    elt -> elt -> adj NodeMap.t -> adj NodeMap.t

    (** Bidirectionally add an edge - if they nodes exist *)
    val add_edge2:   elt -> elt -> adj NodeMap.t -> adj NodeMap.t

    (** add all elements *)
    val add_all:     elt -> elt list -> adj NodeMap.t -> adj NodeMap.t

    (** add all elements (bidirectional) *)
    val add_all2:    elt -> elt list -> adj NodeMap.t -> adj NodeMap.t

    (** add elements with respective weights *)
    val allweighted: elt -> (elt * edge) list -> adj NodeMap.t -> adj NodeMap.t

    (** bidirectionally add all elements with respective weights - if they exist *)
    val allweighted2:elt -> (elt * edge) list -> adj NodeMap.t -> adj NodeMap.t

    (** add edge with a weight if the nodes exist *)
    val add_weight:  edge -> elt -> elt -> adj NodeMap.t -> adj NodeMap.t

    (** bidirectional add edge with a weight if the nodes exist *)
    val add_weight2: edge -> elt -> elt -> adj NodeMap.t -> adj NodeMap.t

    (** build graph from list - nodes should have already been added *)
    val of_list:     (elt * elt list) list -> adj NodeMap.t -> adj NodeMap.t

    (** build a bidirectional (undirected) graph *)
    val of_list2:    (elt * elt list) list -> adj NodeMap.t -> adj NodeMap.t

    (** build a directed graph with weight values -> edges already existing *)
    val of_weights:  (elt * (elt * edge) list) list -> adj NodeMap.t -> adj NodeMap.t

    (** build an undirected (bidirecitional) graph with weights  *)
    val of_weights2: (elt * (elt * edge) list) list -> adj NodeMap.t -> adj NodeMap.t

    (** number of nodes in the graph *)
    val cardinal:    adj NodeMap.t -> int

    (** Connect all nodes in the graph to form a complete graph *)
    val complete:    adj NodeMap.t -> adj NodeMap.t

    (** Get the vertex information of a node in the graph  *)
    val vertexof:    elt -> adj NodeMap.t -> adj

    (** Set of nodes forming the incoming set  *)
    val incomingof:  elt -> adj NodeMap.t -> elt AdjSet.set

    (** Incoming nodes and respective weights on the edges *)
    val incweights:  elt -> adj NodeMap.t -> elt AdjSet.set * edge Weights.t

    (** Set of nodes in the outgoing edges *)
    val outgoingof:  elt -> adj NodeMap.t -> elt AdjSet.set

    (** Outgoing nodes and respective weights on the edges *)
    val outweights:  elt -> adj NodeMap.t -> elt AdjSet.set * edge Weights.t

    (** both incoming and outgoing edges of a graph - self edges included *)
    val neighbours:  elt -> adj NodeMap.t -> elt AdjSet.set

    (** both incoming and outgoing edges of a graph - self edges NOT included *)
    val xorneighbors:elt -> adj NodeMap.t -> elt AdjSet.set

    (** items in both incoming and outgoing edges of a graph - self edges included *)
    val mutuals:     elt -> adj NodeMap.t -> elt AdjSet.set

    (** items in both incoming and outgoing edges of a graph - self edges NOT included *)
    val xormutuals:  elt -> adj NodeMap.t -> elt AdjSet.set

    (** degree of a single node *)
    val degree:      elt -> adj NodeMap.t -> int

    (** incoming + outgoing degree *)
    val iodeg:       elt -> adj NodeMap.t -> (int * int)

    (** eulerian circuit test for undirected graphs (all edges visited exactly
        once) *)
    val undcircuit:  adj NodeMap.t -> bool

    (** eulerian circuit test for directed graphs (all edges visited exactly once) *)
    val dircircuit:  adj NodeMap.t -> bool

    (** undirected eulerian path for undirected graph return start and end points *)
    val undeulpath:  adj NodeMap.t -> (elt * elt * int) option

    (** directed eulerian path for directed graph return start and end points any circuit is an eulerian path *)
    val direulpath:  adj NodeMap.t -> (elt * elt * int) option

    (** degree of incoming nodes *)
    val incdeg:      elt -> adj NodeMap.t -> int

    (** degree of outgoing nodes *)
    val outdeg:      elt -> adj NodeMap.t -> int

    (** all edges as pairs in the form (from, to) for edge from -> to *)
    val allpairs:    adj NodeMap.t -> (elt * elt) list

    (** all edges and respective weights *)
    val allweights:  adj NodeMap.t -> (elt * elt * edge) list

    (** Removes a node from the graph - weights aren't altered and may still be
    available from an opposite end of the edge depending oon how the graph is
    structured *)
    val remove:      elt -> adj NodeMap.t -> adj NodeMap.t

    (** Removes all nodes in the list from the graph - weights aren't altered and may still be
    available from an opposite end of the edge depending oon how the graph is
    structured *)
    val removeall:   adj NodeMap.t -> elt list -> adj NodeMap.t

    (** edge removal, call twice flipped if undirected graph *)
    val remove_edge: adj NodeMap.t -> elt -> elt -> adj NodeMap.t

    (** Remove self edges from a graph *)
    val cull:        adj NodeMap.t -> adj NodeMap.t

    (** Remove "free" or dangling vertices from a graph (no inc or out) *)
    val prune:       adj NodeMap.t -> adj NodeMap.t

    (** find "dangling" nodes in the graph with no incoming or outgoing edges *)
    val allfree:     adj NodeMap.t -> elt AdjSet.set

    (** toposort (happens-before) - assumes the graph is acyclic (DAG) otherwise the
        result is wrong. *)
    val toposort:    adj NodeMap.t -> elt list

    (* traversal state *)
    type state := (elt option * elt)

    (* traversal callback *)
    type ('a, 'b) cback := 'a -> 'b ctx -> 'b ctx

    (** breadth first search starting from start node applying f until stop is
        true or queue is empty applying f on each node and b on backtrack
        filters already visited nodes, in bidirectional cases,
        backedges will not be visited twice
    *)
    val bfs:         (state Queue.t, 'b) cback -> (state Queue.t, 'b) cback -> adj NodeMap.t -> elt -> 'b -> 'b

    (** depth first search starting from start node applying f until returns
        true applying f until returns
        true or stack is empty applying f on each node and b on backtrack *)
    val dfs:         (state Stack.t, 'b) cback -> (state Stack.t, 'b) cback -> adj NodeMap.t -> elt -> 'b -> 'b

    (** Get adjacency list of a node *)
    val adj_list_of: elt -> adj NodeMap.t -> elt list

    (** Get adjacency list of a node *)
    val adj_seq_of:  elt -> adj NodeMap.t -> elt Seq.t

    (** swap the incoming and outgoing edge direction - preserving edge weights
        use transpose2 if you do not use edge weights! *)
    val transpose:   adj NodeMap.t -> adj NodeMap.t

    (** swap the incoming and outgoing edge direction - WITHOUT preserving edge
        weights saving some computation time *)
    val transpose2:  adj NodeMap.t -> adj NodeMap.t

    (** collect graph into a simple [(key,  adj list), ...] *)
    val outlist:     adj NodeMap.t -> (elt * elt AdjSet.set) list

    (** create a graph from 2d adjacency matrix with keys defining which elt maps to what index *)
    val of_matrix:   int array array -> (int * elt) list -> adj NodeMap.t

    (** convert a graph to a 2d array and a key list defining the elt for each array index *)
    val adjmatrix:   adj NodeMap.t -> int array array * (int * elt) list

    (** convert a graph to 2d weights (edge values) and a key list defining the elt for each array index *)
    val wgtmatrix:   (edge -> 'b) -> 'b -> adj NodeMap.t -> ('b array array) * ((int * elt) list)

    (** inout degree matrix along the diagonal - can be used to construct a laplacian *)
    val degmatrix:   adj NodeMap.t -> int array array * (int * elt) list

    (** graph -> incidence matrix, node array, elt array
       useful in spectral clustering: https://math.stackexchange.com/a/3726603 *)
    val incmatrix:   adj NodeMap.t -> int array array * elt array * (elt * elt) array

    (** in and out degree for each elt *)
    val degtable:    (elt, int * int) Hashtbl.t -> adj NodeMap.t -> unit

    (** create a set of all edges *)
    val edgeset:     adj NodeMap.t -> (elt * elt) EdgeSet.set

    (** create a sequence of edges *)
    val edgeseq:     adj NodeMap.t -> (elt * elt) Seq.t

    (** create a sequence of edges and weight values *)
    val edgewgtseq:  adj NodeMap.t -> (elt * elt * edge) Seq.t

    (** like edgeset but returns the size to avoid recomputing if needed. returns
       the node count, edge count and edge set in that order *)
    val edgesetsz:   adj NodeMap.t -> int * int * (elt * elt) EdgeSet.set

    (** whether edge from f to t exists in nodeMap *)
    val has_edge:    elt -> elt -> adj NodeMap.t -> bool

    (** acyclic if i cant form a cycle from each element, for directed graphs
        only: in an undirected graph, any edge counts as a cycle, as it goes both
        ways. {!Acyclic} handles both kinds. *)
    val is_acyclic : adj NodeMap.t -> bool
end

(** simple adapter for some types to save some boilerplate in some cases - in this case making edges unitary *)
module Plain(T: Set.OrderedType): GraphElt with type edge = unit = struct
    type t       = T.t
    let  compare = T.compare
    type edge    = unit
end

(** Functor to create a graph using an adjacency set representation.

    example: To create a graph of String nodes and float edge weights

    {@ocaml[
        module SGraph = Graph.MakeGraph(struct
            type t     = string
            type edge  = float
            let compare= String.compare
        end);;
        ...
    ]}

    The structure of the graph is roughly as follows:
    For a graph consisting of nodes A,B,C with a self edge on A

    {[
        {
         "A"  => { inc:("A","B"); out:("C","A"); <{"C"-> 1.0,"A" -> 0.}>};;
         "B"  => { inc:("C");     out:("A");     <{"A"-> 1.0}>};;
         "C"  => { inc:("A");     out:("B");     <{"B"-> 2.0}>};;
         ...
        }
    ]}

    This is a simple map from each element to the `adj` structure holding the
    incoming and outgoing edges in separate sets and a Hashtbl of edge values

*)
module MakeGraph(Unique: GraphElt): Graph with type elt := Unique.t and type edge := Unique.edge = struct

    let (let*) = Option.bind

    type elt  = Unique.t
    type edge = Unique.edge

    (** compare 2 nodes in the graph *)
    let equal lnode rnode = (Unique.compare lnode rnode) = 0

    (** Weights hold edge values should they exist. elt is the `to` direction of
        the weight, on undirected graphs it may be duplicated on both nodes
        vertex values as a to in one and a from in another *)
    module Weights = Map.Make (Unique)

    (** Module for manipulating the Set structure holding the Adjacency list *)
    module AdjSet  = TreeSet(Unique)

    (** The adjacency representation *)
    type adj    = {
        inc: elt AdjSet.set; (* incoming set *)
        out: elt AdjSet.set; (* outgoing set *)
        lab: elt;            (* label *)
        edg: edge Weights.t; (* Weights edges *)
    }

    (** Module for manipulating the Map (Node -> (set , set , label)) *)
    module NodeMap = Map.Make(Unique)

    (** Module for manipulating pairs of elements used mainly to represent edges *)
    module EdgeSet = TreeSet (struct
        type t = (elt * elt)
        let compare (x, y) (x', y') = match Unique.compare x x' with
            | 0 -> Unique.compare y y'
            | z -> z
    end)

    (** Nodes forming the graph *)
    module Vertex  = struct
        type t          = adj
        let compare     = fun {lab=lnode;_} {lab=rnode;_} -> Unique.compare lnode rnode
        let empty   lbl = {inc=AdjSet.empty; out=AdjSet.empty; lab=lbl; edg=Weights.empty}
        let weights n g = let {edg;_} = NodeMap.find n g in edg
        let edge  f t g = Weights.find t (weights f g)
        let edge2   t o = Weights.find t o
        let edgeo  f t g= Weights.find_opt t (weights f g)
        let update t o v= Weights.add t v o
        let ensure t o v= if Weights.mem t o then o else Weights.add t v o
    end

    (** Adjacency list graph definition **)
    type +'a t     = (Vertex.t) NodeMap.t

    (*************************************************************************
    *                    Representation-independent core                     *
    *  Everything below reads graphs through an [ACCESS] module only, so it  *
    *  runs on any representation. The adjacency-set graph is [Canonical].   *
    **************************************************************************)

    (** a graph traversal context *)
    type 'b ctx = {
        (* whether to stop a recurse or traversal *)
        stop: bool;
        (* the previous node, None at the start *)
        prev: elt option;
        (* the current node *)
        elt:  elt;
        (* the visited nodes so far in the traversal *)
        vis:  elt AdjSet.set;
        (* the accumulator *)
        acc:  'b;
    }

    let mkctx p l v a s =  {prev=p; elt=l; vis=v; acc=a; stop=s;}
    ;;

    (* rev compat *)
    let _find_index p =
      let rec aux i = function
        [] -> None
        | a::l -> if p a then Some i else aux (i+1) l in
      aux 0
    ;;

    let _init_matrix sx sy f =
      let res = Array.make sx [||] in
      (* We must not evaluate [f x 0] when [sy <= 0]: *)
      if sy > 0 then begin
        for x = 0 to pred sx do
          let row = Array.make sy (f x 0) in
          for y = 1 to pred sy do
            Array.unsafe_set row y (f x y)
          done;
          Array.unsafe_set res x row
        done;
      end;
      res
    ;;

    module type VIEW   = View   with type elt := elt and type edge := edge
    module type ACCESS = Access with type elt := elt and type edge := edge and module AdjSet := AdjSet

    (** Complete a [VIEW] into an [ACCESS] by folding *)
    module Derive(V: VIEW): ACCESS with type t = V.t = struct
        include V
        let cardinal g       = V.fold_vertices (fun _ n -> n + 1) g 0
        let succset u g      = V.fold_succs AdjSet.add u g AdjSet.empty
        let predset v g      = V.fold_preds AdjSet.add v g AdjSet.empty
        let weights_of u g v = V.weight u v g
    end

    (* the same graph with every edge reversed; weights follow their edge *)
    module Reverse(G: ACCESS): ACCESS with type t = G.t = struct
        type t = G.t
        let fold_vertices    = G.fold_vertices
        let fold_succs       = G.fold_preds
        let fold_preds       = G.fold_succs
        let weight u v g     = G.weight v u g
        let cardinal         = G.cardinal
        let succset          = G.predset
        let predset          = G.succset
        let weights_of u g v = G.weight v u g
    end

    module Traverse(G: ACCESS) = struct

        (** breadth first search starting from start node applying f until stop is
            true or queue is empty applying f on each node and b on backtrack
            filters already visited nodes, in bidirectional cases,
            backedges will not be visited twice
        *)
        let bfs f b graph start init =
            let que     = Queue.create () in
            let _       = Queue.add (None, start) que in
            let visited = AdjSet.empty in
            let rec iter vis nxt acc =
                if Queue.is_empty nxt then
                    (vis, acc)
                else
                    let (prev, curr) = Queue.take nxt in
                    let out = G.succset curr graph in
                    let {stop;vis=vis';acc=acc';_} = f que (mkctx (prev) curr vis acc false) in
                    let (vis'', acc'') = if stop then (vis', acc') else
                        let diff= AdjSet.diff out vis' in
                        let _   = AdjSet.iter (fun x -> Queue.add ((Some curr), x) nxt) (diff) in
                        iter (AdjSet.union diff vis') nxt acc'
                    in (vis'', (b que (mkctx prev curr vis'' acc'' stop)).acc)
            in let (_, acc) = iter visited que init in acc
        ;;

        (** depth first search starting from start node applying f until returns
            true applying f until returns
            true or stack is empty applying f on each node and b on backtrack *)
        let dfs f b graph start init =
            let stck    = Stack.create () in
            let _       = Stack.push (None, start) stck in
            let visited = AdjSet.empty in
            let rec iter vis nxt acc =
                if Stack.is_empty nxt then
                    (vis, acc)
                else
                    let (prev, curr) = Stack.pop nxt in
                    if AdjSet.mem curr vis then
                        iter (vis) nxt acc
                    else
                        let out = G.succset curr graph in
                        (* callback can functionally rewrite these values *)
                        let {stop;acc=acc';vis=vis';_} = f nxt (mkctx (prev) curr vis acc false) in
                        let (vis'', acc'') = (
                            if stop then
                                (vis', acc')
                            else
                                let _   = AdjSet.iter (fun x -> Stack.push ((Some curr), x) nxt) (out) in
                                iter (AdjSet.add curr vis') nxt acc'
                        ) in
                        let { acc=acc'''; vis=vis'''; _ } = (b nxt (mkctx (prev) curr vis'' acc'' stop)) in
                        (vis''', acc''')
            in let (_, acc) = iter visited stck init in acc
        ;;
    end

    (** All algorithms over the representation [G] *)
    module Algorithms(G: ACCESS) = struct

        include Traverse (G)

        (* traversal of the reversed graph (used by kosaraju) *)
        module Rev = Traverse (Reverse (G))

        (* weight of an existing edge, raising [Not_found] when it has none *)
        let wfind lookup v = match lookup v with
            | Some w -> w
            | None   -> raise Not_found
        ;;

        (* first vertex in fold order, [Not_found] when empty *)
        let first graph =
            match G.fold_vertices (fun k acc -> match acc with
                | None -> Some k
                | s    -> s) graph None with
            | Some k -> k
            | None   -> raise Not_found
        ;;

        let vertices graph =
            List.rev @@ G.fold_vertices List.cons graph []
        ;;

        (** whether edge from f to t exists *)
        let has_edge f t graph =
            AdjSet.mem t (G.succset f graph)
        ;;

        (** create a sequence of edges *)
        let edgeseq graph =
            List.to_seq (vertices graph)
            |> Seq.map (fun el ->
                AdjSet.to_seq (G.succset el graph) |> Seq.map (fun nx -> (el, nx))
            ) |> Seq.concat
        ;;

        (** create a sequence of edges and weight values *)
        let edgewgtseq graph =
            List.to_seq (vertices graph)
            |> Seq.map (fun el ->
                let w = G.weights_of el graph in
                AdjSet.to_seq (G.succset el graph) |> Seq.map (fun nx -> (el, nx, wfind w nx))
            ) |> Seq.concat
        ;;

        (** in and out degree for each elt *)
        let degtable tbl graph =
            G.fold_vertices (fun k () ->
                Hashtbl.add tbl k
                    (AdjSet.cardinal (G.predset k graph), AdjSet.cardinal (G.succset k graph))
            ) graph ()
        ;;

        (** convert a graph to 2d weights (edge values) and a key list defining the elt for each array index *)
        let wgtmatrix transform defval graph =
            let keys = vertices graph in
            let sz   = List.length keys in
            (* map each key to its index and list of outgoing indices *)
            let (adjs) = List.mapi (fun i k ->
                let w = G.weights_of k graph in
                (* any outgoing node has to be in the keys list *)
                ((i, k), AdjSet.fold (fun elt acc ->
                    (* return the index of the outgoing edge *)
                    (Option.get (
                        (_find_index (fun b -> equal b elt) keys)
                    ), wfind w elt) :: acc
                ) (G.succset k graph) [])
            ) keys in
            let b = _init_matrix sz sz (fun i j ->
                (* bool value of whether j is in the outgoing index *)
                let v = List.find_opt (fun (idx, _) -> idx = j) @@ (snd @@ List.nth adjs i)
                in match v with
                    | Some (_, msr) -> transform msr
                    | _             -> defval
            ) in
            (* return matrix and keys showing which elt is which index *)
            (b, List.map (fst) adjs)
        ;;

        (* the first vertex in fold order with an edge, or the first one if
           none has: where a trail starts when no vertex is unbalanced *)
        let first_with_edge has graph =
            match G.fold_vertices (fun k acc -> match acc with
                | None when has k -> Some k
                | s               -> s) graph None with
            | Some k -> k
            | None   -> first graph
        ;;

        (* the neighbours of k other than itself, in an undirected graph: its
           successors and predecessors, so that an edge stored one way counts as
           well as one stored both ways *)
        let neighbours k graph =
            AdjSet.remove k (AdjSet.union (G.succset k graph) (G.predset k graph))
        ;;

        (** undirected eulerian path for undirected graph return start and end points.
            The degree of a vertex counts each neighbour once; an edge from a
            vertex to itself adds 2, so does not change whether it is even.
            Either every degree is even, and the trail is a circuit, from the
            first vertex with an edge; or exactly two are odd, and the trail goes
            from one to the other. [None] otherwise, and for an empty graph. *)
        let undeulpath graph =
            let (odd, sz) = G.fold_vertices (fun k (odd, sz) ->
                let deg = AdjSet.cardinal (neighbours k graph) in
                ((if deg mod 2 = 1 then k :: odd else odd), sz + 1)
            ) graph ([], 0) in
            if sz = 0 then None
            else match List.rev odd with
                | [] ->
                    let has k = not (AdjSet.is_empty (G.succset k graph))
                                || not (AdjSet.is_empty (G.predset k graph)) in
                    let k = first_with_edge has graph in
                    Some (k, k, sz)
                | [ l; r ] -> Some (l, r, sz)
                | _ -> None
        ;;

        (** directed eulerian path for directed graph return start and end points
            any circuit is an eulerian path.
            Either every vertex has as many edges in as out, and the trail is a
            circuit, from the first vertex with an edge out; or one has one more
            out than in, where the trail starts, one has one more in than out,
            where it ends, and the rest are balanced. [None] otherwise, and for
            an empty graph. *)
        let direulpath graph =
            let (start, fin, bad, sz) = G.fold_vertices
                (fun k (start, fin, bad, sz) ->
                    let indeg = AdjSet.cardinal (G.predset k graph) in
                    let oudeg = AdjSet.cardinal (G.succset k graph) in
                    if oudeg - indeg = 1 then (k :: start, fin, bad, sz + 1)
                    else if indeg - oudeg = 1 then (start, k :: fin, bad, sz + 1)
                    else if indeg = oudeg then (start, fin, bad, sz + 1)
                    else (start, fin, bad + 1, sz + 1)
                ) graph ([], [], 0, 0) in
            if sz = 0 || bad > 0 then None
            else match start, fin with
                | [], [] ->
                    let k = first_with_edge (fun k -> not (AdjSet.is_empty (G.succset k graph))) graph in
                    Some (k, k, sz)
                | [ x ], [ y ] -> Some (x, y, sz)
                | _ -> None
        ;;

        (** toposort (happens-before) - assumes the graph is acyclic (DAG) otherwise the
            result is wrong.

            Recursive post-order DFS: a node is prepended to the accumulator only
            once all of its out-neighbours have finished, so predecessors precede
            successors (tail-before-head) in the returned list. This deliberately
            does not use the shared [dfs] whose backtrack callback fires in
            discovery order rather than finish order. *)
        let toposort graph =
            let rec visit node (vis, acc) =
                if AdjSet.mem node vis then
                    (vis, acc)
                else
                    let out = G.succset node graph in
                    let (vis', acc') = AdjSet.fold visit out (AdjSet.add node vis, acc) in
                    (vis', node :: acc')
            in
            snd @@ G.fold_vertices visit graph (AdjSet.empty, [])
        ;;

        (** acyclic if i cant form a cycle from each element *)
        let is_acyclic graph =
            G.fold_vertices (fun x acyc ->
                acyc && not @@ dfs (fun _ s ->
                    let cyc = has_edge s.elt x graph in
                    { s with acc=cyc; stop=cyc }
                ) (fun _ -> Fun.id) graph x false
            ) graph true
        ;;

        (*************************************************************************
        *                    Strongly connected Components                       *
        *                  Every vertex is reachable in a SCC                    *
        **************************************************************************)

        module Scc = struct

            type sccnode = { link: int; node: elt; indx: int };;

            module SccNode = struct
                type t      = sccnode
                let compare = fun x y -> (Unique.compare x.node y.node)
                let equal   = fun {link=left;_} {link=right;_} -> (Int.compare left right) = 0
                let hash    = fun x   -> x.link
            end

            module SccTbl: Hashtbl.S with type key := sccnode = Hashtbl.Make(SccNode)
            module SccSet: TSet      with type t   := sccnode = TreeSet(SccNode)
            module SccMap: Map.S     with type key := int     = Map.Make(Int)

            let hasnode e x = equal x.node e
            ;;

            (** data holding the solution for strongly connected components *)
            type solution =
                {
                    (* discovered nodes *)
                    disc: sccnode SccSet.set;
                    (* visited nodes or nodes on the 'stck' of this solution *)
                    onst: elt     AdjSet.set;
                    (* stacked nodes *)
                    stck: sccnode list;
                    (* mapping from link values to nodes in an SCC *)
                    sccs: elt     SccTbl.t;
                    (* discovery time *)
                    time: int;
                }
            ;;

            let empty (size: int) =
                {
                    disc = SccSet.empty;
                    onst = AdjSet.empty;
                    stck = [];
                    sccs = SccTbl.create size;
                    time = 0
                }
            ;;

            let whereis edg tarj = SccSet.find_first (hasnode edg) tarj.disc
            ;;

            let findby pred dset = Option.is_some (SccSet.find_first_opt (pred) dset)
            ;;

            (** tarjans visit args: function graph  root-node  neighbour-node solution*)
            let visit apply g root visited tarj =
                if not (findby (hasnode visited) tarj.disc) then
                    (* unvisited edge - recurse and update *)
                    let tarj' = apply   visited g tarj  in
                    let uss'  = whereis visited   tarj' in
                    let ngbr  = whereis root      tarj' in
                    { tarj'
                        with disc = (SccSet.add ({
                            ngbr with link = (min ngbr.link uss'.link)
                        }) tarj'.disc)
                    }
                else if (AdjSet.mem visited tarj.onst) then
                    (* the visited is on the stack *)
                    (* update roots lowlink to visiteds discovery time index *)
                    let ngbr = whereis (root)    tarj in
                    let usss = whereis (visited) tarj in
                    { tarj
                        with disc = (SccSet.add ({
                            ngbr with link = (min ngbr.link usss.indx)
                        }) tarj.disc);
                    }
                else
                    tarj
            ;;

            (* How Tarjan builds an SCC until pred is met *)
            let rec popscc pred tarj id =
                match tarj.stck with
                | sccel :: rest ->
                    let tarj' = {
                        tarj with
                        stck = rest;
                        onst = AdjSet.remove (sccel.node) tarj.onst;
                    } in
                    let x = { sccel with link=id } in
                    let _ = SccTbl.add tarj'.sccs x x.node in
                    if pred sccel then
                        tarj'
                    else
                        popscc pred tarj' id
                | [] ->
                    tarj
            ;;

            let mksccnode n time = {node=n;link=time;indx=time}
            ;;


            (* how tarjan creates a link for later use *)
            let tarjanadd n s =
                {
                    s with
                    disc = (SccSet.add n      s.disc);
                    onst = (AdjSet.add n.node s.onst);
                    stck = (n :: s.stck);
                    time = s.time + 1
                }
            ;;

            (** Tarjans SCC algorithm
            basically we should pop until we find our own
            low-link when we started (lowlink = index) - this shows that it
            is an SCC on backtrack - otherwise we keep pushing on to the stack
            The stack is there to maintain an invariance over the visited nodes
            during Depth first search

            In the end remaining elements in the Stack are their own SCCs this way
            All elements always belong to an SCC
            *)
            let tarjan graph =
                let count = ref 0 in
                let rec strongconnect n g s =
                    (* mark as discovered and add onto the stack *)
                    let r     = (tarjanadd (mksccnode n s.time) s) in
                    let out   = (G.succset n g) in
                    (* recurse while adding *)
                    let s'    = AdjSet.fold (visit (strongconnect) g n) (out) r in
                    (* get the low link of this node and compare to discovery time *)
                    let ngbr' = (whereis (n) s') in
                    if  ngbr'.link = ngbr'.indx then
                        let _ = incr count in
                        (* pop elements into an scc until the elt is the same as ours *)
                        popscc (hasnode n) s' !count
                    else
                        s'
                in
                G.fold_vertices (fun elt acc ->
                    if findby (hasnode elt) acc.disc then acc else (strongconnect elt graph acc)
                ) graph (empty 8)
            ;;

            (* How Kosaraju builds an scc within the f (el) constraint *)
            let rec popwhile f t id =
                match t.stck with
                | el :: rest ->
                    if f el then
                        let _ = SccTbl.add t.sccs {el with link=id} el.node in
                        let t' = { t with
                            onst = AdjSet.add el.node t.onst;
                            stck = rest;
                        } in
                        popwhile f t' id
                    else
                        t
                | [] -> t
            ;;

            (* how kosaraju composes a solution for later use *)
            let kosaradd elt scc scc' =
                (* if already on the stack then already discovered again *)
                if AdjSet.mem elt scc'.onst then
                    scc'
                else
                    (* not on the stack after recursion, stack and mark discovered *)
                    {
                        scc' with
                        stck = (mksccnode elt scc.time) :: scc.stck;
                        onst = AdjSet.add elt scc.onst;
                    }
            ;;

            (* Kosaraju visits all nodes until the first nodes with all edges going
               back into the discovered or has none and builds a stack. After that
               we traverse the reversed graph popping from the stack, seeing which
               elements in the stack are still reachable on pop
               time values are not really as relevant for this algorithm *)
            let kosaraju graph =
                let count  = ref 0 in
                let rec iter node out scc =
                    let scc'' =
                        (* If already on the stack it has been discovered *)
                        if AdjSet.mem node scc.onst then scc else
                            (* If all out edges are a subset of the discovered elements *)
                            if AdjSet.for_all (fun el -> findby (hasnode el) scc.disc) (out) then
                                (* stack it and move on *)
                                {
                                    scc with
                                    stck = (mksccnode node scc.time) :: scc.stck;
                                    onst = AdjSet.add node scc.onst;
                                }
                            else
                                (* Mark this node as discovered at this time *)
                                let nvst = { scc with disc = SccSet.add (mksccnode node scc.time) scc.disc } in
                                (* Get the subset of undiscovered elements for recurse *)
                                let diff = AdjSet.filter (fun oe -> not (findby (hasnode oe) nvst.disc)) out in
                                AdjSet.fold (fun elt state ->
                                    iter elt (G.succset elt graph) state
                                    |> kosaradd elt scc
                                ) (diff) (nvst)
                    in
                    (* If already on the stack after first recursion then ok *)
                    kosaradd node scc'' scc''
                in
                let fscc = G.fold_vertices (fun node scc ->
                    iter node (G.succset node graph) scc
                ) graph (empty 8) in
                let iter2 scc sccnode =
                    (* if onst the we consider it already a part of an scc *)
                    if AdjSet.mem sccnode.node scc.onst then
                        scc
                    else
                        let _ = incr count in
                        (* find all reachable nodes in the reversed graph *)
                        let vstd = Rev.dfs (fun _ -> Fun.id)
                            (fun _ s' -> { s' with acc=s'.vis }) graph sccnode.node (AdjSet.empty)
                        in
                        (* popelements into an scc while they are visited *)
                        popwhile (fun e -> AdjSet.mem e.node vstd) scc (!count)
                in List.fold_left iter2 {fscc with onst = AdjSet.empty} fscc.stck
            ;;

        end

        (*************************************************************************
        *                           Clusters                                     *
        * Clique: Induced subgraph is fully connected every pair of distinct     *
        * vertices is* adjacent with distance 1 or k - paths outside the clique  *
        * seem to be allowed                                                     *
        *                                                                        *
        * Club: A generalization of a clique, where a set of vertices induces a  *
        * subgraph with a diameter at most (s) - the diameter must remain within *
        * the club!                                                              *
        *                                                                        *
        * Clan: A subclass of an (n)-clique with diameter (n), which makes       *
        * it connected within the clan - part of the point is whether a clique is*
        * restricted to be maximal. k-clans have to be k-cliques                 *
        **************************************************************************)
        module Cluster = struct

            (* both incoming and outgoing, self edges excluded *)
            let xormutuals node graph =
                AdjSet.remove node (AdjSet.inter (G.predset node graph) (G.succset node graph))
            ;;

            (**
                Bron–Kerbosch algorithm  (Maximal Cliques)
                Warning: Self edges can cause p to run into an infinite loop so we
                have to filter them out with `xormutuals`
                This implementation does not use pivoting, use bronkerbosch2 for
                that depending on your graph (it does extra computations)
            *)
            let bronkerbosch graph =
                (*
                    r: clique being built
                    p: candidate vertices
                    x: exclusion set (already processed) - ensures r is maximal
                *)
                let rec bk r p x cqs =
                    if AdjSet.is_empty p && AdjSet.is_empty x then
                        (r :: cqs)
                    else
                        let _, _, ncqs =
                            AdjSet.fold (fun v (np, nx, cqs') ->
                                let ngb = (xormutuals v graph) in
                                (* r + {v} *)
                                let br  = (AdjSet.add v r) in
                                (* p intersect ngb *)
                                let bp  = (AdjSet.inter ngb np) in
                                (* x intersect ngb *)
                                let bx  = (AdjSet.inter ngb nx) in
                                (* any new cliques *)
                                let cqs'' = bk (br) (bp) (bx) cqs' in
                                ((AdjSet.remove v np), (AdjSet.add v nx), cqs'')
                            ) (p) (p, x, cqs)
                        in ncqs
                in
                (* collect all nodes as candidates *)
                let keys = G.fold_vertices AdjSet.add graph AdjSet.empty in
                bk (AdjSet.empty) (keys) (AdjSet.empty) []
            ;;

            (** Same as bronkerbosch but with pivoting - can be usefull in some
               cases with a tradeoff in extra computation! *)
            let bronkerbosch2 graph =
                (*
                    r: clique being built
                    p: candidate vertices
                    x: exclusion set (already processed) - ensures r is maximal
                *)
                let rec bk r p x cqs =
                    if AdjSet.is_empty p && AdjSet.is_empty x then
                        (r :: cqs)
                    else
                        let _, _, ncqs =
                            let u = AdjSet.choose (AdjSet.union p x) in
                            AdjSet.fold (fun v (np, nx, cqs') ->
                                let ngb = (xormutuals v graph) in
                                (* r + {v} *)
                                let br  = (AdjSet.add v r) in
                                (* p intersect ngb *)
                                let bp  = (AdjSet.inter ngb np) in
                                (* x intersect ngb *)
                                let bx  = (AdjSet.inter ngb nx) in
                                (* any new cliques *)
                                let cqs'' = bk (br) (bp) (bx) cqs' in
                                ((AdjSet.remove v np), (AdjSet.add v nx), cqs'')
                            ) (AdjSet.diff p (xormutuals u graph)) (p, x, cqs)
                        in ncqs
                in
                (* collect all nodes as candidates *)
                let keys = G.fold_vertices AdjSet.add graph AdjSet.empty in
                bk (AdjSet.empty) (keys) (AdjSet.empty) []
            ;;

        end

        (*************************************************************************
        *                           Spanning Trees                               *
        **************************************************************************)
        (** Minimum Spanning Tree algorithms, returning the tree's weighted edges
            in the order they were chosen *)
        module Span(Measure: Measurable with type edge = edge) = struct

            let ecompare e e' = wcompare (Measure.compare) (Measure.measure e) (Measure.measure e')

            module EdgeDisj = MakeDisjointSet (struct
                type t    = elt
                let equal = equal
                let hash  = Hashtbl.hash
            end)

            module EdgeHeap = MakeFibHeap (struct
                type t = (elt * elt * edge)
                type order  = edge

                let bind (_, _, e) = e
                let compare (x, y, _) (x', y', _) =
                    let xc = Unique.compare x x' in
                    let yc = Unique.compare y y' in
                    match  xc with
                    | 0 ->  yc
                    | x ->  x
                ;;
                let order =  ecompare
            end)

            (** Total cost from summing all edges in the graph (e.g. a minimum
                spanning tree) *)
            let cost mst =
                edgewgtseq mst
                |> Seq.fold_left (fun acc (_, _, ed) ->
                    wapply (Measure.add acc) (Measure.measure ed)
                ) (Measure.zero)
            ;;

            (** Prims minimum spanning tree algo
               only works for undirected graphs!!

               [visit] adds a vertex to the tree, marking it as visited before
               it pushes its edges, so that a loop at it is never pushed.
               [next] takes out the lightest edge to a vertex not yet
               visited, and drops the ones to visited vertices without
               visiting them again: each vertex is visited, and its edges
               pushed, once. *)
            let prim start graph =
                let rec visit node vis pheap mst =
                    let vis  = AdjSet.add node vis in
                    let out  = G.succset node graph in
                    let wgts = G.weights_of node graph in
                    let pheap = AdjSet.fold (fun el ac ->
                        EdgeHeap.insert (node, el, (wfind wgts el)) ac
                    ) (AdjSet.diff out vis) pheap in
                    next vis pheap mst
                and next vis pheap mst =
                    match EdgeHeap.extract_opt pheap with
                    | Some ((c, n, e), pheap') ->
                        if AdjSet.mem n vis then
                            next vis pheap' mst
                        else
                            visit n vis pheap' ((c, n, e) :: mst)
                    | None ->
                        List.rev mst
                in visit start AdjSet.empty EdgeHeap.empty []
            ;;

            (** kruskals minimum spanning tree using disjoint set. assumes the
                graph has no disconnected nodes (i.e dangling solo vertices) *)
            let kruskal graph =
                let nodeseq = List.to_seq (vertices graph) in
                let wgts = EdgeDisj.create (G.cardinal graph) nodeseq in
                edgewgtseq graph
                |> List.of_seq
                |> List.fast_sort (fun (_,_,x) (_,_,y) ->
                    ecompare x y
                )
                |> List.fold_left (fun acc (cur, nxt, edj) ->
                    if EdgeDisj.find cur wgts = EdgeDisj.find nxt wgts then
                        acc
                    else
                        let _ = EdgeDisj.union wgts cur nxt in
                        (cur, nxt, edj) :: acc
                ) []
                |> List.rev
            ;;

        end

        (*************************************************************************
        *                             Path Algos                                 *
        **************************************************************************)
        module Path = struct

            type 'c pathelt = { from: elt; next: elt; via: elt; value: 'c; }

            let mkpath f t cost =
                { from=f; next=t; via=f; value=cost; }
            ;;

            let viapath f v t cost =
                { from=f; next=t; via=v; value=cost; }
            ;;

            module Compute(Measure: Measurable with type t = edge and type edge = edge) = struct

                type measure = Measure.t wrap

                (* implement an ordinal interface with the measure compare for the
                   heap order of paths (edges in the graph) *)
                module PathList: Ordinal with type t = measure pathelt and type order = measure = struct
                    type t          = measure pathelt
                    type order      = measure
                    let  bind t     = t.value
                    let  compare l r= match  Unique.compare l.next r.next with
                        | 0 -> Unique.compare l.from r.from
                        | x ->  x
                    ;;
                    let  order l r = wcompare (Measure.compare) l r
                end

                module PathHeap = MakeFibHeap (PathList)
                module PathSet  = TreeSet     (PathList)

                let shorterpathto e p =  PathSet.find_first_opt (fun e' -> equal e'.next e) p

                (*
                   resolve djikstra path by skipping over non-interlinked nodes
                   e.g. for a sample output path

                   [("G", "E", `Val 7.); ("S", "A", `Val 7.); ("B", "D", `Val 6.);
                    ("H", "F", `Val 6.); ("B", "A", `Val 5.); ("H", "G", `Val 5.);
                    ("C", "L", `Val 5.); ("S", "C", `Val 3.); ("B", "H", `Val 3.);
                    ("S", "B", `Val 2.); ("S", "S", `Val 0.)]

                    we interlink on edges and reverse the path

                   [("S", "S", `Val 0.); ("S", "B", `Val 2.); ("B", "H", `Val 3.);
                    ("H", "G", `Val 5.); ("G", "E", `Val 7.)]

                    due to commonality of the from origin
                *)
                let rec dijkresolve target acc = function
                    | [] -> acc
                    | (from, next, value) :: rest ->
                        if equal target next then
                            (dijkresolve[@tailcall]) from ((next, value) :: acc) rest
                        else
                            (dijkresolve[@tailcall]) target acc rest
                ;;

                (** Single source shortest path implementation of dijkstra *)
                (* WARN: when [target] is unreachable this still returns it, because
                   it is pre-seeded and extracted at `Inf; the returned pair for the
                   target then carries an `Inf cost and a bogus (start) predecessor.
                   TODO(revisit): signal unreachability directly (e.g. return None /
                   an option, or stop reconstructing when the target cost is `Inf)
                   instead of leaving callers to test the goal's cost is finite. *)
                let dijkstra start target graph =
                    (* we take the path to ourselves as 0 *)
                    let startp = (viapath start start start (`Val Measure.zero)) in
                    (*
                    Set all start to out edges to infinity except the pseudo edge to
                    self to denote the start point of dijkstra

                    caveat: this may take longer but does not duplicate nodes hence
                    save some memory. Tradeoff for dense graphs
                    *)
                    let init =
                        G.fold_vertices (fun k acc ->
                            (PathHeap.insert (viapath start start k `Inf) acc)
                        ) graph (PathHeap.singleton startp)
                    in
                    let rec iter ps heap elp =
                        if PathHeap.is_empty heap then
                            elp
                        else
                            let (u, rest) = PathHeap.extract heap in
                            if equal u.next target  then
                                ((u.via, u.next, u.value) :: elp)
                            else
                                let out = G.succset    u.next graph in
                                let w   = G.weights_of u.next graph in
                                let (ps'', h') = AdjSet.fold (fun e (p, a) ->
                                    (* get distance from u to e *)
                                    let d   = Measure.measure (wfind w e) in
                                    (* add to distance from start to u *)
                                    let alt = wbind (Measure.add) u.value d in
                                    (* demarkate edge with distance from start *)
                                    let pe  = viapath start u.next e alt in
                                    (* Relaxation *)
                                    match shorterpathto e ps with
                                    | Some v ->
                                        (* If alternative path is shorter than
                                           previous we 'override it' in the set and
                                           decrease the value in the heap *)
                                        if wcompare (Measure.compare) alt v.value = -1 then
                                            (PathSet.add pe p, PathHeap.decrease pe pe a)
                                        else
                                            (p, a)
                                    | None   ->
                                        (* First sighting *)
                                        (PathSet.add pe p, PathHeap.decrease pe pe a)
                                ) out (ps, rest)
                                in iter ps'' h' ((u.via, u.next, u.value) :: elp)
                    in dijkresolve target [] @@ iter (PathSet.singleton startp) init []
                ;;

                (** shortest path with heuristics called on a node to align dijkstra outputs *)
                let astar heuristic start target graph =
                    (* we take the path to ourselves as 0. Entries are keyed on
                       (next, from) by PathList.compare, so - exactly like dijkstra -
                       we fix [from = start] via [viapath] and pre-seed every node at
                       infinity. That keeps a node's heap identity stable no matter
                       which predecessor relaxes it, so [decrease] can always find it
                       (using [mkpath], where [from] is the predecessor, made the key
                       shift between relaxations and raised "value not in heap").

                       WARN: [value] conflates the path cost g and the ordering key
                       f = g + heuristic in a single field, and the relaxation then
                       reuses it as if it were g (`alt = u.value + d`), double
                       counting the heuristic. With a NON-trivial heuristic this
                       yields wrong predecessors and non-optimal / broken paths (it
                       only behaves for a zero heuristic, where A* degenerates to
                       dijkstra). TODO(revisit): track g and f separately (e.g. add a
                       cost field to pathelt, order the heap by f, report/relax on g)
                       so A* returns optimal paths for real heuristics. *)
                    let startp = (viapath start start start (`Val Measure.zero)) in
                    let init =
                        G.fold_vertices (fun k acc ->
                            (PathHeap.insert (viapath start start k `Inf) acc)
                        ) graph (PathHeap.singleton startp)
                    in
                    let rec iter ps heap elp =
                        if PathHeap.is_empty heap then
                            elp
                        else
                            let (u, rest) = PathHeap.extract heap in
                            if equal u.next target  then
                                ((u.via, u.next, u.value) :: elp)
                            else
                                let out = G.succset    u.next graph in
                                let w   = G.weights_of u.next graph in
                                let (ps'', h') = AdjSet.fold (fun e (p, a) ->
                                    (* get distance from u to e *)
                                    let d   = Measure.measure (wfind w e) in
                                    (* add to distance from start to u *)
                                    (* WARN: u.value already includes h(u) here, so
                                       this double counts the heuristic - see the A*
                                       TODO above. *)
                                    let alt  = wbind (Measure.add) u.value d in
                                    let alt' = wbind (Measure.add) alt (heuristic e) in
                                    (* demarkate edge with distance from start
                                       accounting for the heuristic cost *)
                                    let pe  = viapath start u.next e alt' in
                                    match shorterpathto e ps with
                                    | Some v ->
                                        (* If alternative path is shorter than
                                           previous we 'override it' *)
                                        if wcompare (Measure.compare) alt' v.value = -1 then
                                            (PathSet.add pe p, PathHeap.decrease pe pe a)
                                        else
                                            (p, a)
                                    | None   ->
                                        (* First sighting: the node is pre-seeded at
                                           infinity, so decrease it in place *)
                                        (PathSet.add pe p, PathHeap.decrease pe pe a)
                                ) out (ps, rest)
                                in iter ps'' h' ((u.from, u.next, u.value) :: elp)
                    in dijkresolve target [] @@ iter (PathSet.singleton startp) init []
                ;;

                (* similar idea to dijkstraresolve *)
                let bellresolve start target nodes =
                    if PathSet.is_empty nodes then [] else
                        let rec iter target cycle acc =
                            let {from; next=nxt; value;_} = PathSet.find_first (fun {from;_} -> equal from target) nodes in
                            if equal start from then
                                (from, value) :: acc
                            else
                            if equal start nxt then
                                let  {from=from'; value=value';_} = PathSet.find_first (fun {from;_} -> equal from start) nodes in
                                (from', value') :: ((from, value) :: acc)
                            else
                            if EdgeSet.mem (from, nxt) cycle then
                                failwith "cycle in resolution"
                            else
                                iter nxt (EdgeSet.add (from, nxt) cycle) ((from, value) :: acc)
                        in  iter target EdgeSet.empty []
                ;;

                (* how bellman ford updates values. [belltable] maps each vertex
                   to its predecessor so far, its distance from the source and
                   the weights of its outgoing edges ([G.weights_of]) *)
                let belliter belltable maxsz graph =
                    (* every sweep visits each vertex's edges: collect them once *)
                    let adjs = List.rev @@ G.fold_vertices (fun elt acc ->
                        (elt, G.predset elt graph, G.succset elt graph) :: acc
                    ) graph [] in
                    let rec iter sweep =
                        if sweep = maxsz then () else
                            let _ = List.iter (fun (elt, inc, out) ->
                                let (_, sofar, wgts) =  Hashtbl.find belltable elt in
                                (* All incoming edges *)
                                let sofar'' = AdjSet.fold (fun prv sofar' ->
                                    let (_, value, wgts') = Hashtbl.find belltable prv in
                                    let cost   = wfind wgts' elt |> Measure.measure in
                                    let value' = wbind (Measure.add) cost value in
                                    (* relaxation *)
                                    if wcompare (Measure.compare)  value' sofar' = -1 then
                                        let _ = Hashtbl.replace belltable elt (Some prv, value', wgts) in
                                        value'
                                    else
                                        sofar'
                                ) inc sofar in
                                (* All outgoing edges *)
                                let _ = AdjSet.fold (fun nxt sofar'' ->
                                    let (_, value, wgts') = Hashtbl.find belltable nxt in
                                    let cost    = wfind wgts nxt |> Measure.measure in
                                    let value'  = wbind (Measure.add) cost sofar'' in
                                    (* relaxation *)
                                    if wcompare (Measure.compare) value' value = -1 then
                                        let _ = Hashtbl.replace belltable nxt (Some elt, value', wgts') in
                                        sofar''
                                    else
                                        sofar''
                                ) out sofar'' in ()
                            ) adjs in iter (sweep + 1)
                    in let _  = iter 0 in ()
                ;;

                (**
                   the Bellman-Ford algorithm can handle directed and undirected graphs with non-negative weights
                   it can only handle directed graphs with negative weights, as long as we don't have negative cycles
                   If there is a negative cycle we return it as part of the EdgeSet
                *)
                let bellmanford start target graph =
                    (* Set initial distance at `Inf except start *)
                    let (sz, lst) = (G.fold_vertices (fun k (acc, lst) ->
                        let w = G.weights_of k graph in
                        if equal k start then
                            acc + 1,
                            (k, (None, `Val Measure.zero, w)) :: lst
                        else
                            acc + 1,
                            (k, (None, `Inf, w)) :: lst
                    ) graph (0, [])) in
                    (* Hashtbl for tracking predecessors *)
                    let belltable = Hashtbl.create sz in
                    let _ = List.iter (fun (k, v) -> Hashtbl.add belltable k v) lst in
                    (* upper bound of n - 1 sweeps for convergence *)
                    let maxsz = sz - 1 in
                    let _  = belliter belltable maxsz graph in
                    (* Do an extra iteration to detect a negative cycle by marking
                       edges that relax as part of a negative cycle
                       *)
                    let negcycles =  G.fold_vertices (
                        fun elt acc ->
                        let inc  = G.predset    elt graph in
                        let out  = G.succset    elt graph in
                        let (_, sofar, wgts) =  Hashtbl.find belltable elt in
                        let (sofar'', acc') = AdjSet.fold (fun prv (sofar', acc') ->
                            let (_, value, wgts') = Hashtbl.find belltable prv in
                            let cost   = wfind wgts' elt |> Measure.measure  in
                            let value' = wbind (Measure.add) cost value in
                            (* relaxation *)
                            if wcompare (Measure.compare)  value' sofar' = -1 then
                                let _ = Hashtbl.replace belltable elt (Some prv, value', wgts) in
                                (value', EdgeSet.add (prv, elt) acc')
                            else
                                (sofar', acc')
                        ) inc (sofar, acc) in
                        (* All outgoing edges *)
                        let (_, acc'') = AdjSet.fold (fun nxt (sofar'', acc'') ->
                            let (_, value, wgts') = Hashtbl.find belltable nxt in
                            let cost    = wfind wgts nxt |> Measure.measure in
                            let value'  = wbind (Measure.add) cost sofar'' in
                            (* relaxation *)
                            if wcompare (Measure.compare) value' value = -1 then
                                let _ = Hashtbl.replace belltable nxt (Some elt, value', wgts') in
                                (sofar'', EdgeSet.add (elt, nxt) acc'')
                            else
                                (sofar'', acc'')
                        ) out (sofar'', acc') in acc''
                    ) graph EdgeSet.empty in
                    let pl = PathSet.of_seq @@ Seq.map (fun (k, (p,v,_)) ->
                        let p' = Option.value ~default:k p in mkpath k p' v
                    ) @@ Hashtbl.to_seq belltable in
                    (bellresolve start target pl, negcycles)
                ;;

                let floydwresolve start target dist pred map =
                    (* decode node indices *)
                    let  decode idx = snd @@ List.nth map idx in
                    let* sidx = List.find_opt (fun (_i, n) -> equal n start)  map in
                    let* tidx = List.find_opt (fun (_i, n) -> equal n target) map in
                    let  s,e = fst sidx, fst tidx in
                    let rec iter at path  =
                        if not (at = s) then
                            let d   = dist.(s).(at) in
                            let at' = pred.(s).(at) in
                            if wcompare (Int.compare) at' `Nan = 0  then
                                (* denote a negative cycle! *)
                                Some ((target, `Nan) :: path)
                            else
                                let v  = decode at in
                                let c' = wapply (Fun.id) at' in
                                iter c' ((v, d) :: path)
                        else
                            Some ((start, `Val Measure.zero) :: path)
                    in iter e []
                ;;

                (** All pairs shortest path via Floyd Warshall using a matrix, negative cycles are not detected by
                    default  *)
                let floydwarshall ?(negcycles=false) graph =
                    (* get distance matrix with non-existent edges at infinity *)
                    let dist, map = wgtmatrix (fun x -> `Val x) `Inf graph in

                    let sz = List.length map in
                    (* reconstruction matrix should point to i by default or null *)
                    let next = _init_matrix sz sz (fun i j ->
                        if wcompare (Measure.compare) dist.(i).(j) `Inf != 0 then
                            `Val i
                        else
                            `Nan
                    ) in

                    let idx = sz - 1 in
                    let _ =

                        (for k = 0 to idx do
                            for i = 0 to idx do
                                for j = 0 to idx do
                                    let ij    = dist.(i).(j) in
                                    let ik    = dist.(i).(k) in
                                    let kj    = dist.(k).(j) in
                                    let ik_kj = wbind (Measure.add) ik kj in
                                    (* min (i->j), ((i->k at k') + (k->j at k')) *)
                                    if wcompare (Measure.compare) ik_kj ij = -1 then
                                        let _ = next.(i).(j) <- next.(k).(j) in
                                        dist.(i).(j) <- ik_kj
                                done
                            done
                        done) in

                    let _ = if not negcycles then () else
                        (* extra iterations which check if a path is improved to
                           detect a negative cycle similar to bellmanford *)
                        (for k = 0 to idx do
                            for i = 0 to idx do
                                for j = 0 to idx do
                                    let ik     = dist.(i).(k) in
                                    let kj     = dist.(k).(j) in
                                    let ik_kj  = wbind (Measure.add) ik kj in
                                    let ik_kj' = dist.(i).(j) in
                                    (* compare widist.th current calculation *)
                                    if wcompare (Measure.compare) ik_kj ik_kj' = -1 then
                                        let _  = next.(i).(j) <- `NegInf in
                                        dist.(i).(j) <- `NegInf
                                done
                            done
                        done) in
                    dist, next, map
                ;;

            end

            (** construct an eulerian path: the vertices of a walk that takes every
                edge once, from its start; [None] if there is none, and [Some []]
                for a graph with no edges. [endpoints] says where it starts
                ([direulpath] by default). With [~undirected:true], or with
                [~endpoints:undeulpath], the graph is undirected: an edge stored
                one way or both is taken once, either way. Hierholzer's
                algorithm, with a stack: from the start, take edges not taken yet
                until stuck, and splice in a circuit at each vertex left with
                edges, on the way back. If edges are left at the end, they can't be
                reached from the start: [None]. *)
            let hierholzer ?(undirected=false) ?endpoints graph =
                let undirected = undirected
                    || (match endpoints with Some f -> f == undeulpath | None -> false) in
                let endpoints = match endpoints with
                    | Some f -> f
                    | None   -> if undirected then undeulpath else direulpath in
                (* the edges out of each vertex, in order: undirected, each
                   neighbour, and the vertex itself if it has a loop *)
                let outs k =
                    let n = if undirected then AdjSet.union (G.succset k graph) (G.predset k graph)
                            else G.succset k graph in
                    AdjSet.elements n in
                let tbl = Hashtbl.create 64 in
                let total = G.fold_vertices (fun k total ->
                    let o = outs k in
                    Hashtbl.replace tbl k o;
                    if undirected then
                        (* each edge counted from both ends, a loop from its one *)
                        total + List.fold_left (fun n v -> n + if equal v k then 2 else 1) 0 o
                    else total + List.length o
                ) graph 0 in
                let total = if undirected then total / 2 else total in
                if total = 0 then Some []
                else
                let* start, _, _ = endpoints graph in
                (* undirected, the edges taken, both ways *)
                let used = ref EdgeSet.empty in
                let rec next u = match Hashtbl.find tbl u with
                    | [] -> None
                    | v :: rest ->
                        Hashtbl.replace tbl u rest;
                        if undirected && EdgeSet.mem (u, v) !used then next u
                        else begin
                            if undirected then used := EdgeSet.add (u, v) (EdgeSet.add (v, u) !used);
                            Some v
                        end in
                let rec walk stack trail = match stack with
                    | [] -> trail
                    | u :: rest -> match next u with
                        | Some v -> walk (v :: stack) trail
                        | None   -> walk rest (u :: trail) in
                let trail = walk [ start ] [] in
                (* a trail of every edge has one more vertex than there are edges *)
                if List.length trail = total + 1 then Some trail else None
            ;;

            (** single source depth first walk until (f ctx -> bool) is true or all nodes
               are exhausted. Requires the node edges to be weighted  Uses simple
               dfs to append edges and their corresponding weights to a list *)
            let naivedfs graph f start =
                List.rev @@ dfs (fun _ s -> (
                    match s.prev with
                    | Some prev ->
                        ({
                            s with stop=f s;
                            acc={from=prev; next=s.elt; via=prev;
                                value=(G.weight prev s.elt graph);} :: s.acc
                        })
                    | None ->
                        { s with stop = f s; }
                )) (Fun.const Fun.id) graph start []
            ;;

            (** single source breadth first walk until (f ctx -> bool) is true or all nodes
               are exhausted. Requires the node edges to be weighted. Uses simple
               bfs to append edges and their corresponding weights to a list *)
            let naivebfs graph f start =
                List.rev @@ bfs (fun _q s -> (
                    match s.prev with
                    | Some prev ->
                        {  s with stop=f s; acc = (
                            {
                                from=prev; next=s.elt; via=prev;
                                value=(G.weight prev s.elt graph);
                            } :: s.acc
                        )}
                    | None ->
                        { s with stop = f s; }
                )) (Fun.const Fun.id) graph start []
            ;;
        end

        (** Graph flow algorithms *)
        module Flow(Measure: Measurable with type t = edge and type edge = edge) = struct
            (* NB: Capacity is always non negative *)
            type measure = Measure.t wrap

            type state = {
                mutable flow: edge
            }

            let mkstate f = { flow=f }
            let zero = Measure.zero

            (* measure Captbl.t - holds current filled capacity *)
            module Flowtbl = Hashtbl.Make (struct
                type t = (elt * elt)
                let equal (x, y) (x', y') = match Unique.compare x x' with
                    | 0 -> (Unique.compare y y') = 0
                    | _ -> false
                let hash = Hashtbl.hash
            end)

            (* the residual graph: every edge plus a zero-capacity back edge, so
               flow can be pushed back. Maps each vertex to its residual
               successors and their capacities. *)
            let residual graph =
                G.fold_vertices (fun u acc ->
                    let out  = G.succset    u graph in
                    let inc  = G.predset    u graph in
                    let wgts = G.weights_of u graph in
                    let cap v = if AdjSet.mem v out then wfind wgts v else Measure.zero in
                    NodeMap.add u (AdjSet.union out inc, cap) acc
                ) graph NodeMap.empty
            ;;

            (* make sure every edge and its back edge have a flow entry, keeping
               existing flow values *)
            let initcap cap graph =
                edgeseq graph |> Seq.iter (fun (k, v) ->
                    match Flowtbl.mem cap (k,v), Flowtbl.mem cap (v, k) with
                    | (true, true)  ->
                        ()
                    | (true, false) ->
                        Flowtbl.replace cap (v,k) (mkstate zero)
                    | (false, true) ->
                        Flowtbl.replace cap (k,v) (mkstate zero)
                    | _             ->
                        let _ = Flowtbl.replace cap (k,v) (mkstate zero) in
                        Flowtbl.replace cap (v,k) (mkstate zero)
                )
            ;;

            (** dfs ford fulkerson - exists to grok the idea behind flow
                pushes flow to the sink if there is any available capacity along a
                chosen path until no more flow can be pushed. residual edges are
                added so flow can be `pushed back` if there is capacity towards the
                opposite direction. Path finding is the main addition here to ford
                fulkerson

               TODO: Capacity scaling or Dinics level graph heuristic ???
               NB: This algo does not always terminate
            *)
            let fordfulkerson ?(maxit=Int.max_int) cap source sink graph =
                (* if there are flow values already in the tbl we keep it - it can
                   reduce the total number of iterations since this algo depends on
                   Flow capacity *)
                let _ = initcap cap graph in

                (* back edges need to be available *)
                let graph' = residual graph in

                let break = ref false in

                let rec iter prev node flow vis path =
                    if equal node sink then
                        (flow, AdjSet.add node vis, Seq.cons (prev, sink) path)
                    else if !break then
                        (flow, AdjSet.add node vis, path)
                    else
                        let (out, edg) = NodeMap.find node graph' in
                        (* TODO: refactor to favor 'take_while' style *)
                        let (flow', vis', path') = AdjSet.fold (fun el (flow', vis', path') ->
                            if !break || AdjSet.mem el vis' then
                                (flow', vis', path')
                            else
                                let mcap = edg el in
                                let cflw = Flowtbl.find cap (node, el) in
                                let favl = Measure.sub mcap cflw.flow in
                                if Measure.compare favl Measure.zero = 1 then
                                    let (flow'', vis'', path'') = iter (Some (node, mcap)) el (`Val favl) vis' path' in
                                    (* is there an augmenting path *)
                                    if wcompare (Measure.compare) flow'' (`Val Measure.zero) = 1 then
                                        let _ = break := true in
                                        (flow'', vis'', path'')
                                    else
                                        (flow', vis'',  path')
                                else
                                    (flow', vis', path')
                        ) out (flow, (AdjSet.add node vis), path) in

                        if !break then
                            let minflow = (wmin (Measure.compare) flow flow') in
                            (minflow, vis', Seq.cons (prev, node) path')
                        else
                            (`Val Measure.zero, vis', path')
                in
                let maxiter = ref 0 in
                (* setup a loop *)
                let rec terminal maxf =
                    if !maxiter = maxit then
                        raise Not_found
                    else
                        (* reset flow control *)
                        let _ = break := false in
                        let (x, _y, z) = (iter None source `Inf AdjSet.empty Seq.empty) in
                        let _ = Seq.iter (fun (f, t) ->
                            match f with
                            | Some (f',_) ->
                                let fwd  = Flowtbl.find cap (f', t)  in
                                let bwd  = Flowtbl.find cap (t, f')  in
                                let _    = fwd.flow <- wapply (Measure.add fwd.flow) x in
                                let _    = bwd.flow <- wapply (Measure.sub bwd.flow) x in
                                ()
                            | _ -> ()
                        ) z in
                        if wcompare (Measure.compare) x (`Val Measure.zero) = 0 then
                            maxf
                        else
                            (terminal[@tailcall]) @@ wbind (Measure.add) maxf x
                in terminal (`Val Measure.zero)
            ;;

            (** Edmund karp - depends more on Edges and Vertices and not the
               capacity values itself, mostyly like ford fulkerson.
               tends to find shorter paths with bfs whereas dfs (in ford fulkerson above) can zigzag through
               small capacity weights
            *)
            let edmondskarp ?(maxit=Int.max_int) cap source sink graph =

                (* preserve flow value if they exist already *)
                let _ = initcap cap graph in

                let que = Queue.create () in

                (* back edges (residual) need to be available *)
                let graph' = residual graph in

                let break = ref false in

                let fmin  = wmin     (Measure.compare) in
                let fcmp  = wcompare (Measure.compare) in

                let rec iter flow vis path =
                    if Queue.is_empty que then
                        (`Val Measure.zero, vis, [])
                    else
                        let prev, cur  = Queue.pop que in
                        let (out, edg) = NodeMap.find cur graph' in
                        (* be careful not to add all paths as only some need to be considered *)
                        let diff = AdjSet.fold (fun nxt vis ->
                            if !break || AdjSet.mem nxt vis then
                                vis
                            else
                                let mcap = edg nxt in
                                let cflw = Flowtbl.find cap (cur, nxt) in
                                let favl = Measure.sub mcap cflw.flow in
                                if Measure.compare favl Measure.zero = 1 then
                                    if equal nxt sink then
                                        let _ = break := true in
                                        (AdjSet.add nxt vis)
                                    else
                                        let _ = Queue.add (Some (cur, favl), nxt) que in
                                        (AdjSet.add nxt vis)
                                else
                                    vis
                        ) out vis in
                        if !break then
                            let mcap = edg sink in
                            let cflw = Flowtbl.find cap (cur, sink) in
                            let favl = Measure.sub  mcap cflw.flow in
                            let btnk = fmin (`Val favl) flow in
                            let cpth = (Some (cur, favl)) in
                            let path'= (prev, cur) :: (cpth, sink) :: path in
                            match prev with
                            | Some (_pelt, pcap) ->
                                (fmin (`Val pcap) btnk), (AdjSet.union diff vis), path'
                            | None ->
                                btnk, (AdjSet.union diff vis), path'
                        else
                            let f, v, p = iter flow (AdjSet.union diff vis) path
                            in if !break then
                                match prev with
                                | Some (_pelt, pcap) ->
                                    (fmin (`Val pcap) (fmin f flow)), v, (prev, cur) :: p
                                | None ->
                                    (fmin f flow), v, (prev, cur) :: p
                            else
                                `Val Measure.zero, v, p
                in

                let maxiter = ref 0 in

                (* setup a loop *)
                let rec loop maxf =
                    if !maxiter = maxit then
                        raise Not_found
                    else
                        (* reset flow control *)
                        let _ = break := false in
                        let _ = incr maxiter in
                        let _ = Queue.clear que in
                        let _ = Queue.push (None, source) que in
                        let (x, _, z) = (iter `Inf (AdjSet.singleton source) []) in
                        if fcmp x (`Val Measure.zero) = 0 then
                            maxf
                        else
                            let (_, _z') = List.fold_left (fun (sink', p) (f, t) ->
                                match f with
                                | Some (f',_) ->
                                    if equal sink' t then
                                        let fwd  = Flowtbl.find cap (f', t)  in
                                        let bwd  = Flowtbl.find cap (t, f')  in
                                        let _    = fwd.flow <- wapply (Measure.add fwd.flow) x in
                                        let _    = bwd.flow <- wapply (Measure.sub bwd.flow) x in
                                        (f', sink' :: p)
                                    else
                                        (sink', p)
                                | _ ->
                                    (sink', sink' :: p)
                            ) (sink, []) (List.rev z) in
                            let maxf' = wbind (Measure.add) maxf x in
                            (loop[@tailcall]) maxf'
                in loop (`Val Measure.zero)
            ;;

        end

        module Matching = struct

            (** halls theorem:
               checks if all edges can be matched in a bipartite graph. pass in the
               graph and one half of the bipartite graph
               only really useful for small sets :-) as it generates
               many subsets

                you can use flow algorithms do find this match by adding dummy nodes
                to the graph and adding "binary (0,1)" weights. weights that are 1
                at the end of the flow will give the matching
               *)
            let hall graph tset  =
                let break = ref true in
                let _ = Seq.take_while(fun tset' ->
                    let (crd, nbr) = (AdjSet.fold (fun el (sm, ac) ->
                        sm + 1, AdjSet.union (AdjSet.union (G.predset el graph) (G.succset el graph)) ac
                    ) tset' (0, AdjSet.empty) )
                    in
                    if (crd <= AdjSet.cardinal nbr) then true else
                        let _ = break := false in
                        false
                ) (AdjSet.subset_seq tset) |> Seq.iter (ignore) in
                !break
            ;;

            module Compute(Measure: Measurable with type t = edge and type edge = edge) = struct

                type rank = (elt * Measure.t)
                module RankElt: Ordinal with type t = rank and type order = Measure.t = struct
                    type t          = rank
                    type order      = Measure.t
                    let bind t      = snd t
                    let compare l r = Unique.compare (fst l) (fst r)
                    let order   l r = Measure.compare l r
                end
                module RankHeap = MakeFibHeap (RankElt)

                (* Graph is modeled as a complete graph with edges representing
                   the rankings - higher values mean better rankings *)
                let galeshapely graph proposers acceptors =
                    (* matching from acceptors to proposers *)
                    let matching = EdgeSet.empty in

                    (* max heap - higher ranked first meaning more preffered *)
                    let cmp = RankHeap.maxify in
                    let _   = RankHeap.churn_threshold := 16 in

                    let proprank = AdjSet.fold (fun el ac ->
                        let ranks  = RankHeap.empty in
                        let wgts   = G.weights_of el graph in
                        let ranks' = AdjSet.fold (fun el' ac' ->
                            let rate = wfind wgts el' in
                            RankHeap.insert ~cmp:cmp (el', rate) ac'
                        ) acceptors ranks in
                        (el, ranks') :: ac
                    ) proposers  [] in

                    (* closure over proprank for 'recalling' proposers for
                       rematching *)
                    let recall elt = List.find (fun (x,_) ->  equal elt x) proprank in

                    let rec iter matches props complete =
                        match props with
                        | []  ->
                            matches
                        | ((prps, prnk) :: rest) ->
                            (* our next choice
                               TODO: what if we run out of choices ?? *)
                            let ((acp, _), rem) = RankHeap.extract ~cmp:cmp prnk in

                            if AdjSet.mem acp complete then

                                (* Find the partner *)
                                let (_, curp) = EdgeSet.find_first (
                                    fun (a, _) -> equal a acp
                                ) matches in

                                (* how do they rank us against their current partner *)
                                let wgt = G.weights_of acp graph in

                                let rnk = wfind wgt prps in
                                let cur = wfind wgt curp in

                                (* higher weight = more preferred: the acceptor swaps
                                   only if it ranks the new proposer above its current
                                   partner *)
                                if Measure.compare rnk cur = 1 then
                                    (* prefers the new proposer over the current one *)
                                    let newmtch = EdgeSet.add (acp, prps) (EdgeSet.remove (acp, curp) matches) in
                                    (* curp is now unmatched and must propose again *)
                                    let np = recall curp in
                                    iter newmtch (np :: rest) complete
                                else
                                    (* keeps the current partner, prps tries the next
                                       acceptor on its list *)
                                    iter matches ((prps, rem) :: rest) complete
                            else
                                (* match them and move on *)
                                let  matches' = EdgeSet.add (acp, prps) matches in
                                (* cross them off our lists *)
                                iter matches' rest (AdjSet.add acp complete)
                    in
                    iter matching proprank AdjSet.empty
                ;;
            end
        end
    end

    (** The adjacency-set graph as an [ACCESS]: sets and weights are read
        straight from each vertex's record *)
    module Canonical: ACCESS with type t = adj NodeMap.t = struct
        type t = adj NodeMap.t
        let fold_vertices f g acc  = NodeMap.fold (fun k _ a -> f k a) g acc
        let fold_succs    f u g acc= AdjSet.fold f (NodeMap.find u g).out acc
        let fold_preds    f v g acc= AdjSet.fold f (NodeMap.find v g).inc acc
        (* weights outlive removed edges ([remove_edge] keeps them), so check
           the edge too *)
        let weight u v g =
            let {out;edg;_} = NodeMap.find u g in
            if AdjSet.mem v out then Weights.find_opt v edg else None
        let cardinal               = NodeMap.cardinal
        let succset u g            = (NodeMap.find u g).out
        let predset v g            = (NodeMap.find v g).inc
        let weights_of u g         = let {edg;_} = NodeMap.find u g in fun v -> Weights.find_opt v edg
    end

    module A = Algorithms (Canonical)


    (** An empty graph *)
    let empty      = NodeMap.empty

    (** Add a new node with its label -> ( ... , nodedata), this will replace
        existing entries *)
    let add nodekey nodeMap =
        NodeMap.add nodekey (Vertex.empty nodekey) nodeMap
    ;;

    (** only adds and updates if the value was not already present, otherwise
        leaves as is to avoid overwriting *)
    let ensure nodeKey nodeMap =
        NodeMap.update nodeKey (fun v -> match v with
            | None -> Some (Vertex.empty nodeKey)
            | v'   -> v'
        ) nodeMap
    ;;

    (** same as ensure but verifies a sequence of elements *)
    let ensureall nodeMap nodeseq =
        Seq.fold_left (Fun.flip ensure) nodeMap nodeseq
    ;;

    (** only adds and updates if the value was not already present, otherwise
        leaves as is but adds edge from nodeKey as a contingency *)
    let ensureof nodeFrom nodeKey nodeMap =
        NodeMap.update nodeKey (fun v -> match v with
            | None    ->
                let v' = Vertex.empty nodeKey in
                Some { v' with inc=(AdjSet.add nodeFrom v'.inc) }
            | Some v' ->
                Some { v' with inc=(AdjSet.add nodeFrom v'.inc) }
        ) (add nodeFrom nodeMap)
    ;;

    (** directly place elements into the graph - does not check if all edges
       are resolvable *)
    let emplace {inc;out;edg;_} nodekey nodeMap =
        NodeMap.add nodekey {inc;out;edg;lab=nodekey} nodeMap
    ;;

    (** directly place elements into the graph - ensures edges exist and
       adds them otherwise *)
    let emplaceadj {inc;out;edg;_} nodekey nodeMap =
        nodeMap
        |> (AdjSet.fold (fun el ac -> ensureof nodekey el ac) inc)
        |> (AdjSet.fold (fun el ac -> ensureof el nodekey ac) out)
        |> NodeMap.add nodekey {inc;out;edg;lab=nodekey}
    ;;

    (**
    Add a directed edge [(tail)] --> [(head)] such that the tails outgoing
    set points to the heads incoming set. nonexistent nodes don't resolve
    and no error is raised in that case - it is up to the user to ensure the nodes already exist in
    the graph e.g using `Graph.ensure` function

    Find the tail of the directed edge
      Update with outgoing
        Find the head of the directed edge
          Update with incoming
    *)
    let add_edge nodeFrom nodeTo nodeMap =
        (*(NodeMap.update nodeFrom (fun x -> let* (fromIncoming, fromOutgoing, label, wgts) = x in*)
        (NodeMap.update nodeFrom (fun x -> let* { out=frOutgoing; _ } as a = x in
            Some { a with out=(AdjSet.add nodeTo frOutgoing) }) nodeMap)
        |> NodeMap.update nodeTo (fun x -> let* { inc=toIncoming; _ } as b = x in
            Some { b with inc=(AdjSet.add nodeFrom toIncoming) })
    ;;

    (** Bidirectionally Find the tail of the directed edge
        Update with outgoing and incoming
        Find the head of the directed edge
        Update with incoming and outgoing*)
    let add_edge2 nodeFrom nodeTo nodeMap =
        (*(NodeMap.update nodeFrom (fun x -> let* (fromIncoming, fromOutgoing, label, wgts) = x in*)
        (NodeMap.update nodeFrom (fun x -> let* { out=frOutgoing;inc=frIncoming;_ } as a = x in
            Some { a with out=(AdjSet.add nodeTo frOutgoing);   inc=(AdjSet.add nodeTo frIncoming) }) nodeMap)
        |> NodeMap.update nodeTo (fun x -> let* { inc=toIncoming;out=toOutgoing;_ } as b = x in
            Some { b with inc=(AdjSet.add nodeFrom toIncoming); out=(AdjSet.add nodeFrom toOutgoing) })
    ;;

    (** Find the tail of the directed edge
        Update with outgoing
        Find the head of the directed edge
        Update with incoming
        Add nodeFrom nodeTo with weight values on from end  *)
    let add_weight weightValue nodeFrom nodeTo nodeMap =
        (NodeMap.update nodeFrom (fun x -> let* { out=frOutgoing; edg=wgts; _ } as a = x in
            Some { a with out=(AdjSet.add nodeTo frOutgoing); edg=(Weights.add nodeTo weightValue wgts) }) nodeMap)
        |> NodeMap.update nodeTo (fun x -> let* { inc=toIncoming; _ } as b = x in
            Some { b with inc=(AdjSet.add nodeFrom toIncoming) })
    ;;

    (** Find the tail of the directed edge
        Update with outgoing
        Find the head of the directed edge
        Update with incoming
        Add bidirectional nodeFrom nodeTo with weight values on both ends  *)
    let add_weight2 weightValue nodeFrom nodeTo nodeMap =
        (NodeMap.update nodeFrom (fun x -> let* { inc=frIncoming; out=frOutgoing; edg=wgts; _ } as a = x in
            Some { a with inc=(AdjSet.add nodeTo frIncoming); out=(AdjSet.add nodeTo frOutgoing); edg=(Weights.add nodeTo weightValue wgts) }) nodeMap)
        |> NodeMap.update nodeTo (fun x -> let* { inc=toIncoming; out=toOutgoing; edg=wgts; _ } as b = x in
            Some { b with inc=(AdjSet.add nodeFrom toIncoming); out=(AdjSet.add nodeFrom toOutgoing); edg=(Weights.add nodeFrom weightValue wgts) })
    ;;

    (** create edges from nodeFrom to all nodeTo in nodeToList *)
    let rec add_all nodeFrom nodeToList nodeMap = match nodeToList with
        | [] -> nodeMap
        | nodeTo :: rest -> add_edge nodeFrom nodeTo (add_all nodeFrom rest nodeMap)
    ;;

    (** same as add_all except it add bidirectional edges which can be
        interpreted as undirected edges too *)
    let rec add_all2 nodeFrom nodeToList nodeMap = match nodeToList with
        | [] -> nodeMap
        | nodeTo :: rest -> add_edge2 nodeFrom nodeTo (add_all2 nodeFrom rest nodeMap)
    ;;

    (** creates a complete graph without erasing existing edges *)
    let complete nodeMap =
        NodeMap.fold (fun el {out;_} ac ->
            NodeMap.fold (fun el' _ ac' ->
                if AdjSet.mem el' out then
                    ac'
                else
                    add_edge2 el el' ac'
            ) nodeMap ac
        ) nodeMap nodeMap
    ;;

    (** creates edges from nodeFrom to all nodeTo in the list with their edge
        values alongside *)
    let rec allweighted nodeFrom nodeToList nodeMap = match nodeToList with
        | [] -> nodeMap
        | (nodeTo, nodeVal) :: rest -> add_weight nodeVal nodeFrom nodeTo
            (allweighted nodeFrom rest nodeMap)
    ;;

    (** same as allweighted but for bidirectional or undirected graphs *)
    let rec allweighted2 nodeFrom nodeToList nodeMap = match nodeToList with
        | [] -> nodeMap
        | (nodeTo, nodeVal) :: rest -> add_weight2 nodeVal nodeFrom nodeTo
            (allweighted2 nodeFrom rest nodeMap)
    ;;

    (** number of nodes in the graph *)
    let cardinal = NodeMap.cardinal;;

    (** Creates a graph given a node and outgoing edge, incoming edges will be
       resolved naturally. All nodes should already be available in the map  *)
    let rec of_list adjList nodeMap = match adjList with
        | [] -> nodeMap
        | (nodeFrom, nodeJoinList) :: rest ->
            add_all nodeFrom nodeJoinList (of_list rest nodeMap)
    ;;

    (** Creates a graph given a node and outgoing edge (bidir), incoming edges will be
       resolved naturally. All nodes should already be available in the map  *)
    let rec of_list2 adjList nodeMap = match adjList with
        | [] -> nodeMap
        | (nodeFrom, nodeJoinList) :: rest ->
            add_all2 nodeFrom nodeJoinList (of_list2 rest nodeMap)
    ;;

    (** Creates a graph given a node and outgoing edge, incoming edges will be
       resolved naturally. All nodes should already be available in the map  *)
    let rec of_weights adjList nodeMap = match adjList with
        | [] -> nodeMap
        | (nodeFrom, nodeJoinList) :: rest ->
            allweighted nodeFrom nodeJoinList (of_weights rest nodeMap)
    ;;

    (** Creates an undirected graph given a node and outgoing edge, incoming edges will be
       resolved naturally. All nodes should already be available in the map  *)
    let rec of_weights2 adjList nodeMap = match adjList with
        | [] -> nodeMap
        | (nodeFrom, nodeJoinList) :: rest ->
            allweighted2 nodeFrom nodeJoinList (of_weights2 rest nodeMap)
    ;;

    (** vertex of an element *)
    let vertexof = NodeMap.find
    ;;

    (** [ incomingof identity (Graph.t) AdjSet.t]
    Incoming set of nodes *)
    let incomingof node game = let {inc;_} = NodeMap.find node game in inc

    (** incoming edges with respective weights *)
    let incweights node game = let {inc;edg;_} = NodeMap.find node game in (inc, edg)

    (** [ incomingof identity (Graph.t) AdjSet.t]
    Outgoing set of nodes *)
    let outgoingof node game = let {out;_} = NodeMap.find node game in out

    (** outgoing edges with respective weights *)
    let outweights node game = let {out;edg;_} = NodeMap.find node game in (out, edg)

    (** both incoming and outgoing edges of a graph - self edges included *)
    let neighbours node game = let {inc;out;_} = NodeMap.find node game in (AdjSet.union inc out)

    (** both incoming and outgoing edges of a graph - self edges NOT included *)
    let xorneighbors node game = let {inc;out;_} = NodeMap.find node game in
        AdjSet.remove node (AdjSet.union inc out)
    ;;

    (** items in both incoming and outgoing edges of a graph - self edges included *)
    let mutuals node game = let {inc;out;_} = NodeMap.find node game in
        (AdjSet.inter inc out)
    ;;

    (** items in both incoming and outgoing edges of a graph - self edges NOT included *)
    let xormutuals node game = let {inc;out;_} = NodeMap.find node game in
        AdjSet.remove node (AdjSet.inter inc out)
    ;;

    (** degree of incoming nodes *)
    let incdeg node nodeMap =
        AdjSet.cardinal @@ incomingof node nodeMap
    ;;

    (** degree of outgoing nodes *)
    let outdeg node nodeMap =
        AdjSet.cardinal @@ outgoingof node nodeMap
    ;;

    (** number of incoming and outgoing edges  *)
    let degree node nodeMap =
        incdeg node nodeMap + outdeg node nodeMap
    ;;

    (** incoming and outgoing degree *)
    let iodeg node nodeMap =
        (incdeg node nodeMap, outdeg node nodeMap)
    ;;

    (** eulerian circuit test for undirected graphs (all edges visited exactly
        once) *)
    let undcircuit nodeMap =
        NodeMap.for_all (fun _ {inc;out;_} ->
            (AdjSet.cardinal out + AdjSet.cardinal inc) mod 2 == 0) nodeMap
    ;;

    (** eulerian circuit test for directed graphs (all edges visited exactly once) *)
    let dircircuit nodeMap =
        NodeMap.for_all (fun _ {inc;out;_} ->
            (AdjSet.cardinal out) == (AdjSet.cardinal inc)) nodeMap
    ;;

    (** all edges as pairs in the form (from, to) for edge from -> to *)
    let allpairs nodeMap =
        NodeMap.fold (fun k {out;_} ac ->
            AdjSet.fold (fun el ac' -> (k, el) :: ac') out ac)  nodeMap []
    ;;

    (** all edges and respective weights *)
    let allweights nodeMap =
        NodeMap.fold (fun k {out;edg;_} ac ->
            AdjSet.fold (fun el ac' -> (k, el, Weights.find el edg) :: ac') out ac)  nodeMap []
    ;;

    (** Removes a node from the graph - weights aren't altered and may still be
    available from an opposite end of the edge depending oon how the graph is
    structured *)
    let remove delnode nodeMap =
        let {inc=incoming;out=outgoing;_} = (NodeMap.find delnode nodeMap) in
        NodeMap.remove delnode (AdjSet.fold (fun nodelabel updatemap ->
            NodeMap.update nodelabel (fun x ->
                let* {inc=deepinc;out=deepout;_} as a = x in
                Some {
                        a with
                        inc=AdjSet.remove delnode deepinc;
                        out=AdjSet.remove delnode deepout;
                }
            ) updatemap
        ) (AdjSet.union incoming outgoing) nodeMap)
    ;;

    (** Removes all nodes from the graph - weights aren't altered and may still be
    available from an opposite end of the edge depending oon how the graph is
    structured *)
    let removeall delnodelist nodeMap =
        List.fold_left (fun acc delnode -> remove delnode acc) delnodelist nodeMap
    ;;

    (** edge removal, call twice flipped if undirected graph *)
    let remove_edge nodeMap nodeFrom nodeTo =
        (NodeMap.update nodeFrom (fun x -> let* {out=fromOutgoing;_} as a = x in
            Some { a with out=(AdjSet.remove nodeTo fromOutgoing) }) nodeMap)
        |>
        (NodeMap.update nodeTo (fun x -> let* {inc=toIncoming;_} as b = x in
            Some { b with inc=(AdjSet.remove nodeFrom toIncoming) }))
    ;;

    (** Remove self edges from a graph - TODO: could be more efficient - perhaps *)
    let cull graph =
        graph
        |> NodeMap.to_seq
        |> Seq.filter (fun (elt, {out; _}) -> AdjSet.mem elt out)
        |> Seq.fold_left (fun g (elt, ({inc; out; _} as a)) ->
            NodeMap.update elt (fun _ ->
                Some { a with inc=(AdjSet.remove elt inc); out=(AdjSet.remove elt out); }
            ) g
        ) graph
    ;;

    (** find "dangling" nodes in the graph with no incoming or outgoing edges *)
    let allfree graph =
        graph
        |> NodeMap.to_seq
        |> Seq.filter_map (fun (elt, {out;inc;_}) ->
            if AdjSet.is_empty inc && AdjSet.is_empty out then
                Some elt
            else
                None
        )
        |> Seq.fold_left (Fun.flip AdjSet.add) AdjSet.empty
    ;;

    (** Remove "free" vertices from a graph (no inc or out) *)
    let prune graph =
        graph
        |> NodeMap.to_seq
        |> Seq.filter (fun (_, {out;inc;_}) -> AdjSet.is_empty inc && AdjSet.is_empty out)
        |> Seq.fold_left (fun g (elt, _) -> NodeMap.remove elt g) graph
    ;;

    (** Get adjacency list of a node *)
    let adj_list_of node nodeMap =
        let {inc=incoming;out=outgoing; _}= NodeMap.find node nodeMap in
        AdjSet.to_list (AdjSet.union incoming outgoing)
    ;;

    (** Get adjacency list of a node *)
    let adj_seq_of node nodeMap =
        let {inc=incoming;out=outgoing; _}= NodeMap.find node nodeMap in
        AdjSet.to_seq (AdjSet.union incoming outgoing)
    ;;

    (** collect graph into a simple [(key,  adj list), ...] *)
    let outlist nodeMap =
        NodeMap.fold (fun elt {out;_} acc ->
            (elt, out) :: acc
        ) nodeMap []
    ;;

    (** convert a graph to a 2d array and a key list defining the elt for each array index *)
    let adjmatrix nodeMap =
        let sz   = NodeMap.cardinal nodeMap in
        let keys = NodeMap.bindings nodeMap in
        (* map outgoing edges to indices, return each elt and its index along
           with the indexes of outgoing edges

            {
               "1":["2","3"]
               "2":["1"]
               "3":[]
                ....
            }

            becomes

                idx node out
            [
                ((0, "1"), [1,2]),
                ((1, "2"), [0]),
                ((2, "3"), []),
            ]

        *)
        let adjs = List.mapi (fun i (k, {out=o;_}) ->
            ((i, k), AdjSet.fold (fun elt acc ->
                (* return the index of the outgoing edge *)
                Option.get (
                    _find_index (fun (b, _) -> equal b elt) keys
                ) :: acc
            ) o [])
        ) keys in
        let b = _init_matrix sz sz (fun row col ->
            (* bool value of whether j is in the outgoing index *)
            Bool.to_int @@ List.mem col (snd @@ List.nth adjs row)
        ) in
        (* return matrix and keys showing which elt is which index *)
        (b, List.map (fst) adjs)
    ;;

    (** create a graph from 2d adjacency matrix with keys defining which elt maps to what index *)
    let of_matrix nodeMatrix keys =
        let g = List.fold_right (fun (_, e) a  -> add e a) keys empty  in
        let index = 0 in
        let adj_list = snd @@ Array.fold_left (fun (idx, acc) iarr ->
            let k = (snd (List.find (fun  (id, _el) -> id = idx) keys )) in
            let index' = 0 in
            (idx+1, (k, snd @@ (Array.fold_left (fun (idx', acc') v ->
                if v = 1 then
                    (idx'+1, (snd (List.find (fun  (id, _el) -> id = idx') keys )) :: acc')
                else
                    (idx'+1, acc')
            ) (index', []) iarr)) :: acc)
        ) (index, []) nodeMatrix in of_list adj_list g
    ;;

    (** inout degree matrix along the diagonal - can be used to construct a
       laplacian *)
    let degmatrix nodeMap =
        let sz, adjs = NodeMap.fold (fun key {inc;out;_} (idx, acc) ->
            (idx + 1), (((idx, key), (AdjSet.cardinal inc + AdjSet.cardinal out)) :: acc)
        ) nodeMap (0, []) in
        let b = _init_matrix sz sz (fun i j ->
            if i == j then
                snd @@ List.nth adjs i
            else
                0
        ) in
        (* return matrix and keys showing which elt is which index *)
        (b, List.map (fst) adjs)
    ;;

    (** create a set of all edges *)
    let edgeset nodeMap =
        NodeMap.fold (fun el {out=ou;_} a ->
            AdjSet.fold (fun nx a' -> EdgeSet.add (el, nx) a') ou a
        ) nodeMap EdgeSet.empty
    ;;

    (** like edgeset but returns the size to avoid recomputing if needed. returns
       the node count, edge count and edge set in that order *)
    let edgesetsz nodeMap =
        NodeMap.fold (fun el {out=ou;_} (g, e, a) ->
        let e', a' =  AdjSet.fold (fun nx (e', a') -> e'+1, EdgeSet.add (el, nx) a') ou (e, a) in
            g+1, e', a'
        ) nodeMap (0, 0, EdgeSet.empty)
    ;;

    (** graph -> incidence matrix, node array, elt array
       useful in spectral clustering: https://math.stackexchange.com/a/3726603 *)
    let incmatrix nodeMap =
        let r,c, edgeset = (edgesetsz nodeMap) in
        let (t,_) = NodeMap.choose nodeMap in
        let idx   = ref 0 in
        let nodes = Array.make r t in
        let edges = Array.make c (t,t) in
        let belongs i (f, t) = equal i f || equal i t in
        let _ = NodeMap.iter (fun n _ -> let _ = nodes.(!idx) <- n in incr idx) nodeMap in
        let _ = idx := 0 in
        let _ = EdgeSet.iter (fun e   -> let _ = edges.(!idx) <- e in incr idx) edgeset in
        _init_matrix r c (fun r' c' ->
            if belongs nodes.(r') edges.(c') then
                1
            else
                0
        ), nodes, edges
    ;;

    (** swap the incoming and outgoing edge direction - preserving edge weights
        use transpose2 if you do not use edge weights! *)
    let transpose (nodeMap: adj NodeMap.t) =
        NodeMap.map (fun {inc; out; lab; _} ->
            let wgts' = AdjSet.fold (fun x acc ->
                Weights.add x (Weights.find lab (Vertex.weights x nodeMap)) acc
            ) inc Weights.empty in {inc=out; out=inc; lab; edg=wgts'}
        ) nodeMap
    ;;

    (** swap the incoming and outgoing edge direction - WITHOUT preserving edge weights *)
    let transpose2 (nodeMap: adj NodeMap.t) =
        NodeMap.map (
            fun {inc; out; lab; edg=wgts} -> {inc=out; out=inc; lab; edg=wgts}
        ) nodeMap
    ;;

    (*************************************************************************
    *         Algorithms on the adjacency-set graph (see [Algorithms])       *
    **************************************************************************)

    let bfs        = A.bfs
    let dfs        = A.dfs
    let toposort   = A.toposort
    let is_acyclic = A.is_acyclic
    let has_edge   = A.has_edge
    let edgeseq    = A.edgeseq
    let edgewgtseq = A.edgewgtseq
    let degtable   = A.degtable
    let wgtmatrix  = A.wgtmatrix
    let undeulpath = A.undeulpath
    let direulpath = A.direulpath

    module Scc = struct

        include A.Scc

        type sccedge = (int list * adj NodeMap.t)
        ;;

        (** creates a Map of (ints -> ([idx...], Graph.t)) where the int is the link value.
           it computes its neighbours into the list section of the Map value.
           This makes more idiomatic to the outer graph structure which is also
           a map albeit with different values
        *)
        let induced nodeMap sccs =
            SccTbl.fold (fun {link=lowlink;_} elt acc ->
                let edges = NodeMap.find elt nodeMap in
                let {out; _} = edges in
                let keyseq = SccTbl.to_seq_keys sccs in
                let sccedg = (AdjSet.fold (fun e ac ->
                    match Seq.find (hasnode e) keyseq with
                    | Some v -> if v.link != lowlink then v.link :: ac else ac
                    | None   -> ac
                ) out []) in
                SccMap.update lowlink (fun nodeEl -> match nodeEl with
                    | Some (l, v) -> Some ((l @ sccedg), (NodeMap.add elt (edges) v))
                    | None        -> Some (sccedg,   NodeMap.singleton elt (edges))
                ) acc) sccs SccMap.empty
            |> SccMap.map (fun (v, m) -> (List.sort_uniq (Int.compare) v, m))
        ;;
    end

    module Cluster  = A.Cluster
    module Flow     = A.Flow
    module Matching = A.Matching

    (** Minimum Spanning Tree algorithms, building the tree as a graph *)
    module Span(Measure: Measurable with type edge = edge) = struct

        module S = A.Span (Measure)

        module EdgeDisj = S.EdgeDisj

        (** Total cost from summing all edges in the minimum spanning tree  *)
        let cost = S.cost

        let build connect edges =
            List.fold_left (fun acc (c, n, e) ->
                connect e c n (ensure c @@ ensure n acc)
            ) empty edges
        ;;

        (** Prims minimum spanning tree algo
           only works for undirected graphs!! *)
        let prim start graph =
            build add_weight (S.prim start graph)
        ;;

        (** kruskals minimum spanning tree using disjoint set: connect describes
            how you add edges into the new graph. assumes the graph has no
            disconnected nodes (i.e dangling solo vertices) *)
        let kruskal ?(connect=add_weight) graph =
            build connect (S.kruskal graph)
        ;;
    end

    module Path = struct

        type 'c pathelt = 'c A.Path.pathelt = { from: elt; next: elt; via: elt; value: 'c; }

        let mkpath     = A.Path.mkpath
        let hierholzer = A.Path.hierholzer
        let naivedfs   = A.Path.naivedfs
        let naivebfs   = A.Path.naivebfs

        module Compute(Measure: Measurable with type t = edge and type edge = edge) = struct

            include A.Path.Compute (Measure)

            (** allpairs shortest paths best suited for sparse weighted directed graphs
                if temp is equal to any value in the graph it will overwrite it
                so it needs to be chosen carefully - we don't check for negative
                cycles here!

                If the graph had negative weights, it will be "reweighted" to
                positive weights such that dijkstra can be applied!. This also*)
            let johnsons temp graph =
                (* temporary external source node *)
                let g', sz = NodeMap.fold (fun e _ (g, sz') ->
                    (add_weight (Measure.zero) temp e g, sz' + 1)
                ) graph (add temp graph, 0) in
                (* also includes the temp vertex *)
                let ht = Hashtbl.create sz in
                (* assume all nodes start at infinity for bellman ford relaxation except temp *)
                let _  = NodeMap.iter (fun k {edg=w;_} ->
                    let w' v = Weights.find_opt v w in
                    if equal k temp then
                        Hashtbl.add ht k (None, `Val Measure.zero, w')
                    else
                        Hashtbl.add ht k (None, `Inf, w')
                ) g' in
                (* reweighting with bellman ford *)
                let _  = belliter ht (sz-1) g' in
                (* reweight the graph *)
                let g'' = NodeMap.map (
                    fun {inc; out; lab=u; edg=wgt} ->
                    let (_, d_u, _) = Hashtbl.find ht u in
                    (* reweight each outgoing edge, building a fresh persistent map *)
                    let wgt' = AdjSet.fold (fun v acc ->
                        let (_,d_v,_) = Hashtbl.find ht v in
                        let w_uv  = wbind (Measure.add) d_u (`Val (Vertex.edge2 v wgt)) in
                        let w_uv' = wbind (Measure.sub) w_uv d_v in
                        wapply (fun w -> Vertex.update v acc w) w_uv'
                    ) out wgt in {inc; out; lab=u; edg=wgt'}
                ) g' in
                (* A way to restore weights from f -> t *)
                let restore f t edgev =
                    let (_,h_v,_) = Hashtbl.find ht t in
                    let (_,h_u,_) = Hashtbl.find ht f in
                    wapply (Measure.add edgev) (wbind (Measure.sub) h_v h_u) in
                (g'', restore)
            ;;
        end
    end

    module Serialize(Serde: SerDe with type edge := edge and type elt := elt) = struct

        (* e.g. color = red ... *)
        module StyleTbl: Hashtbl.S with type key = string = Hashtbl.Make (String)
        (* (string_of_elt elt) -> StylTbl *)
        module AttrbTbl: Hashtbl.S with type key = string = Hashtbl.Make (String)
        (* (cluster_index) -> AttrbTbl *)
        module ClstrTbl: Hashtbl.S with type key = int    = Hashtbl.Make (struct
            type t    = int
            let equal = Int.equal
            let hash  = Hashtbl.hash
        end)

        (** export to csv *)
        let to_csv graph =
            NodeMap.to_seq graph
            |> Seq.map (fun (elt, {out;edg=wgt;_}) ->
                if Weights.cardinal wgt > 0 then
                    Seq.cons (fun () ->
                        Format.sprintf ("\n%s,") (Serde.string_of_elt elt))
                        (AdjSet.to_seq out |> Seq.map (fun el ->
                            fun () -> Format.sprintf ("%s %s,")
                                (Serde.string_of_elt el) (Serde.string_of_wgt (Vertex.edge2 el wgt))
                        ))
                else
                    Seq.cons (fun () ->
                        Format.sprintf ("\n%s,") (Serde.string_of_elt elt))
                        (AdjSet.to_seq out |> Seq.map (fun el ->
                            fun () -> Format.sprintf ("%s,")
                                (Serde.string_of_elt el)
                        ))
            )
        ;;

        (* Append [s] to [buf] as a quoted, escaped dot identifier / value so
           arbitrary element and weight strings (spaces, quotes, dashes, keywords)
           produce valid dot. *)
        let escape_into buf s =
            Buffer.add_char buf '"';
            String.iter (fun c -> match c with
                | '"' | '\\' -> Buffer.add_char buf '\\'; Buffer.add_char buf c
                | '\n'       -> Buffer.add_string buf "\\n"
                | c          -> Buffer.add_char buf c
            ) s;
            Buffer.add_char buf '"'
        ;;

        (* Render an attribute list [ k1="v1", k2="v2" ] into [buf]. Style keys are
           emitted in sorted order for deterministic output; [extra] holds forced
           pairs (e.g. a computed label). Nothing is written when there is nothing
           to render (avoids empty [] brackets). *)
        let attr_list_into buf styles extra =
            let pairs =
                StyleTbl.fold (fun k v acc -> (k, v) :: acc) styles extra
                |> List.sort (fun (a, _) (b, _) -> String.compare a b)
            in
            match pairs with
            | [] -> ()
            | _  ->
                Buffer.add_string buf " [";
                List.iteri (fun i (k, v) ->
                    if i > 0 then Buffer.add_string buf ", ";
                    Buffer.add_string buf k;
                    Buffer.add_char   buf '=';
                    escape_into buf v
                ) pairs;
                Buffer.add_char buf ']'
        ;;

        let empty_style = StyleTbl.create 0

        (** export to a single graphviz dot string *)
        let to_dot_string ?(dir=false) ?(sub=false) name gattrs nattrs eattrs graph =
            let header = if sub then "subgraph" else if dir then "digraph" else "graph" in
            let edglnk = if dir then "->" else "--" in
            let buf    = Buffer.create 256 in
            Buffer.add_string buf header;
            Buffer.add_char   buf ' ';
            escape_into       buf name;
            Buffer.add_string buf " {\n";
            (* global attributes, sorted for stable output *)
            StyleTbl.fold (fun k v acc -> (k, v) :: acc) gattrs []
            |> List.sort (fun (a, _) (b, _) -> String.compare a b)
            |> List.iter (fun (k, v) ->
                Buffer.add_char   buf '\t';
                Buffer.add_string buf k;
                Buffer.add_char   buf '=';
                escape_into       buf v;
                Buffer.add_string buf ";\n");
            (* reciprocal edges are only collapsed for undirected graphs *)
            let visited = ref EdgeSet.empty in
            NodeMap.iter (fun elt {out; inc; edg=wgt; _} ->
                let eltkey   = Serde.string_of_elt elt in
                let weighted = Weights.cardinal wgt > 0 in
                (* node declaration: always emitted when the node carries
                   attributes, otherwise only for truly isolated nodes (a node
                   touched by any edge is implied by its edge statements) *)
                (match AttrbTbl.find_opt nattrs eltkey with
                 | Some attrs ->
                    Buffer.add_char   buf '\t';
                    escape_into       buf eltkey;
                    attr_list_into    buf attrs [];
                    Buffer.add_string buf ";\n"
                 | None ->
                    if AdjSet.is_empty out && AdjSet.is_empty inc then begin
                        Buffer.add_char   buf '\t';
                        escape_into       buf eltkey;
                        Buffer.add_string buf ";\n"
                    end);
                (* edges *)
                AdjSet.iter (fun x ->
                    let dedup = (not dir) && EdgeSet.mem (x, elt) !visited in
                    if not dedup then begin
                        if not dir then visited := EdgeSet.add (elt, x) !visited;
                        let xs    = Serde.string_of_elt x in
                        let extra =
                            if weighted then
                                [ ("label", Serde.string_of_wgt (Vertex.edge2 x wgt)) ]
                            else [] in
                        let eattr =
                            match AttrbTbl.find_opt eattrs (eltkey ^ "-" ^ xs) with
                            | Some a -> a
                            | None   -> empty_style in
                        Buffer.add_char   buf '\t';
                        escape_into       buf eltkey;
                        Buffer.add_char   buf ' ';
                        Buffer.add_string buf edglnk;
                        Buffer.add_char   buf ' ';
                        escape_into       buf xs;
                        attr_list_into    buf eattr extra;
                        Buffer.add_string buf ";\n"
                    end
                ) out
            ) graph;
            Buffer.add_string buf "}\n";
            Buffer.contents buf
        ;;

        (** export to dot as a (lazy, re-forceable) sequence of thunks - kept for
            backwards compatibility; each force rebuilds the string afresh *)
        let to_dot ?(dir=false) ?(sub=false) name gattrs nattrs eattrs graph =
            Seq.return (Seq.return (fun () ->
                to_dot_string ~dir ~sub name gattrs nattrs eattrs graph))
        ;;

        (** write dot straight to a channel *)
        let to_dot_channel ?(dir=false) ?(sub=false) name gattrs nattrs eattrs graph oc =
            output_string oc (to_dot_string ~dir ~sub name gattrs nattrs eattrs graph)
        ;;

        (** export a graph with subgraph clusters into dot format *)
        let to_dot_cluster ?(dir=false) name onname gattrs clattrs nattrs eattrs graphs =
            let header = if dir then "digraph" else "graph" in
            let tmpclstr = StyleTbl.create 0 in
            Seq.cons (
                Seq.cons (fun () -> Format.sprintf ("%s %s {\n") header name)
                    (* global attributes *)
                    (StyleTbl.to_seq gattrs |> Seq.map (fun (k, v) ->
                        fun () -> Format.sprintf ("\t%s=\"%s\";\n") k v)
                    )
            )  (Seq.append (Scc.SccMap.to_seq graphs
                    |> Seq.map (fun (idx, (ngbrs, cluster)) ->
                        let name = (onname idx ngbrs) in
                        match ClstrTbl.find_opt clattrs idx with
                        | Some clattr ->
                            (to_dot ~dir:dir ~sub:true name clattr nattrs eattrs cluster)
                            |> Seq.concat
                        | _ ->
                            (to_dot ~dir:dir ~sub:true name tmpclstr nattrs eattrs cluster)
                            |> Seq.concat
                    )
                ) (Seq.return (Seq.return (fun () -> "}\n"))))
        ;;

    end

    (* TODO:
        Random:
            Rodl nibble and Erdos-renyi
            Blossom
        Flow:
            Goldberg Rao (with link cut tree)
            Min Cost Flow || Min weight bipartite matching
        Matching (Unweighted + Weigted)
            Blossom algo (non bipartite)
            Hopcroft Kraft (unweighted)
            LP Network simplex
            Vertex cover and dual problems
        Planar:
            Boyer-Myrovold
            Euler formula: V - E + F = 2
        Extra:
            Ramsey and Moore graphs
            Tree linearization and LCA | RMQ
            Unordered Set and Splay Tree | Splay Maps as alternatives
            Segment trees
            Printers??
    *)

end;;
