(** What the verified algorithms read of a graph.

    An algorithm such as {!Acyclic} or {!Traverse} does not depend on how a graph is stored. It
    is a functor over a view, {!S}: a few operations that any graph has.

    {!Ordgraph} graphs have one already, so they can be given to an algorithm as
    they are:

    {[
      module Net   = Ordgraph.Make_ord (String)
      module Cycle = Acyclic.Make (Net)
    ]}

    {1 Other graphs}

    The other verified graphs lack the order and the kind. {!Of_directed} and
    {!Of_undirected} add them, from an order on the vertices such as
    [String]:

    {[
      module Arcs  = Arcgraph.Make (String)
      module Links = Ugraph.Make (Arcgraph.Make (String))

      module Arc_cycle  = Acyclic.Make (View.Of_directed (Arcs) (String))
      module Link_cycle = Acyclic.Make (View.Of_undirected (Links) (String))
    ]}

    The graph types are the same, so [Arc_cycle] takes an [Arcs.graph] as it
    is.

    For a structure of your own, write all of it. Here is a list of successors by
    vertex:

    {[
      module Table = struct
        type elt      = int
        type 'w graph = (int * int list) list
        let compare       = Int.compare
        let kind          = View.Directed
        let vertices_of g = List.map fst g
        let succs_of g u  = Option.value (List.assoc_opt u g) ~default:[]
      end
    ]}

    {1 What the proofs assume}

    OCaml checks the types, and the rest is up to the view. [Ordgraph] keeps to
    all of it:

    - [compare] is a total order, and returns [0] only for vertices that are
      equal by [=].
    - [vertices_of] lists each vertex once.
    - [succs_of] lists each successor once, and only vertices of the graph.
    - If the [kind] is [Undirected], an edge is listed from both its ends.
    - For a {!Weighted} view, [weight_of] gives a weight only to an edge, and
      if the [kind] is [Undirected], the same one both ways.

    In Rocq these are the laws of [LawfulViewSig] and
    [LawfulWeightedViewSig], in [rocq-fungi/src/theory/model/View.v], which also
    proves them for the verified graphs.
    For a view of your own, {!Check} and {!Check_weighted} test a graph
    against them, and say where it breaks one.

    This is not [Fungi_legacy.Graph.View], which is for the algorithms in [Fungi_legacy.Graph]. They are
    not verified. *)

(** Whether a graph is directed or undirected. An undirected graph lists the edge
    [a - b] from both ends, so it looks the same as a directed one with
    [a -> b] and [b -> a]. The kind tells them apart. *)
type kind =
    | Directed    (** [a -> b] and [b -> a] are two edges. *)
    | Undirected  (** They are one edge, [a - b]. *)

(** The view of a graph. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The order on vertices. The algorithms use it to keep sets of them. *)
    val compare : elt -> elt -> int

    (** A graph with edge weights of type ['w]. A type with no such parameter will
        do: [type 'w graph = t]. *)
    type 'w graph

    (** Whether the graphs are directed or undirected. *)
    val kind : kind

    (** The vertices, each once. *)
    val vertices_of : 'w graph -> elt list

    (** [succs_of g u]: the vertices that [u] has an edge to, each once. In an
        undirected graph, they are its neighbours. *)
    val succs_of : 'w graph -> elt -> elt list
end

(** {1 Weights} *)

(** A view with the weights of the edges, for the algorithms that need them,
    such as {!Span}. {!Ordgraph} graphs have it already; {!With_weights} adds
    it to a view of another graph. *)
module type Weighted = sig
    include S

    (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
        weight, or if there is no such edge. In an undirected graph, the same
        both ways. *)
    val weight_of : 'w graph -> elt -> elt -> 'w option
end

(** The view [V], with the weights of [G], a graph of the same type. Every
    verified graph has a [weight_of]:

    {[
      module Arcs     = Arcgraph.Make (String)
      module Weighted = View.With_weights (View.Of_directed (Arcs) (String)) (Arcs)
    ]} *)
module With_weights
    (V : S) (G : sig val weight_of : 'w V.graph -> V.elt -> V.elt -> 'w option end)
    : Weighted with type elt = V.elt and type 'w graph = 'w V.graph = struct
    include V
    let weight_of = G.weight_of
end

(** {1 Views of the verified graphs} *)

(** What a view reads of a directed graph. {!Adjgraph.Make} and
    {!Arcgraph.Make} graphs have it. *)
module type Directed_graph = sig
    type elt
    type 'w graph
    val vertices_of : 'w graph -> elt list
    val succs_of    : 'w graph -> elt -> elt list
end

(** What a view reads of an undirected graph. {!Ugraph.Make} graphs have
    it. *)
module type Undirected_graph = sig
    type elt
    type 'w graph
    val vertices_of   : 'w graph -> elt list
    val neighbours_of : 'w graph -> elt -> elt list
end

(** The view of the directed graph [G], with the order [O] on its
    vertices:

    {[
      module Arcs = Arcgraph.Make (String)
      module B    = Traverse.Bfs (View.Of_directed (Arcs) (String))
    ]} *)
module Of_directed (G : Directed_graph) (O : Set.OrderedType with type t = G.elt)
    : S with type elt = G.elt and type 'w graph = 'w G.graph = struct
    include G
    let compare = O.compare
    let kind    = Directed
end

(** The view of the undirected graph [U], with the order [O] on its vertices.
    The successors of a vertex are its neighbours:

    {[
      module Links = Ugraph.Make (Arcgraph.Make (String))
      module C     = Acyclic.Make (View.Of_undirected (Links) (String))
    ]} *)
module Of_undirected (U : Undirected_graph) (O : Set.OrderedType with type t = U.elt)
    : S with type elt = U.elt and type 'w graph = 'w U.graph = struct
    type elt      = U.elt
    type 'w graph = 'w U.graph
    let compare     = O.compare
    let kind        = Undirected
    let vertices_of = U.vertices_of
    let succs_of    = U.neighbours_of
end

(** {1 For the algorithms} *)

(** Sets of the vertices of [G], in its order. The algorithms keep the
    vertices that they have seen in one:

    {[
      module Seen = View.Vertices (Net)
      let s = Seen.of_list (Net.vertices_of g)
    ]} *)
module Vertices (G : S) : Set.S with type elt = G.elt =
    Set.Make (struct type t = G.elt let compare = G.compare end)

(** Maps from the vertices of [G], in its order. Maximal cliques
    ({!Clique}) keep the neighbours of each vertex in one, and Eulerian
    trails ({!Euler}) the edges not taken yet:

    {[
      module Seen = View.Vmap (Net)
      let m = Seen.add "A" 1 Seen.empty
    ]} *)
module Vmap (G : S) : Map.S with type key = G.elt =
    Map.Make (struct type t = G.elt let compare = G.compare end)

(** {1 Checking a view}

    OCaml checks only the types of a view: {!Check} tests the rest on a
    graph, for a view of your own. It is meant for tests, on small graphs:

    {[
      module Table_check = View.Check (Table)

      let () = assert (Table_check.ok [ (1, [ 2 ]); (2, []) ])
      let v  = Table_check.violations [ (1, [ 2; 2 ]) ]
      (* [Duplicate_successor (1, 2); Not_a_vertex (1, 2)]: 1 lists 2 twice,
         and 2 is not a vertex *)
    ]}

    The verified graphs never break the laws (the proofs say so), so these
    are for the views that are not proved. A view that cleans up what it
    returns (lists each vertex once, and drops repeated or missing
    successors) keeps them on every value. *)

(** A way in which a view breaks what the proofs assume, and where. *)
type 'v violation =
    | Bad_compare of 'v * 'v
        (** [compare] is not a total order whose [0] is [=]: it gives [0] for
            two different vertices, does not give [0] for a vertex and itself
            ([(v, v)]), or gives the same sign both ways. *)
    | Duplicate_vertex of 'v
        (** [vertices_of] lists the vertex more than once. *)
    | Duplicate_successor of 'v * 'v
        (** [(u, v)]: [succs_of g u] lists [v] more than once. *)
    | Not_a_vertex of 'v * 'v
        (** [(u, v)]: [succs_of g u] lists [v], which is not a vertex. *)
    | One_way of 'v * 'v
        (** [(u, v)]: the view is undirected, and [u] lists [v] as a
            neighbour, but [v] does not list [u]. *)
    | Weight_without_edge of 'v * 'v
        (** [(u, v)]: [weight_of g u v] is a weight, but [u -> v] is not an
            edge. *)
    | Weight_one_way of 'v * 'v
        (** [(u, v)]: the view is undirected, and [weight_of g u v] and
            [weight_of g v u] differ. *)

(** [violation_to_string show v]: [v] in words, with [show] for the
    vertices. *)
let violation_to_string show = function
    | Bad_compare (u, v) when u == v ->
        Printf.sprintf "compare %s %s is not 0" (show u) (show v)
    | Bad_compare (u, v) ->
        Printf.sprintf "compare is not a total order whose 0 is (=), at %s and %s" (show u) (show v)
    | Duplicate_vertex v -> Printf.sprintf "vertices_of lists %s more than once" (show v)
    | Duplicate_successor (u, v) ->
        Printf.sprintf "succs_of %s lists %s more than once" (show u) (show v)
    | Not_a_vertex (u, v) ->
        Printf.sprintf "succs_of %s lists %s, which is not a vertex" (show u) (show v)
    | One_way (u, v) ->
        Printf.sprintf "undirected, but %s lists %s and %s does not list %s" (show u) (show v) (show v) (show u)
    | Weight_without_edge (u, v) ->
        Printf.sprintf "weight_of %s %s is a weight, but there is no such edge" (show u) (show v)
    | Weight_one_way (u, v) ->
        Printf.sprintf "undirected, but the weights of %s - %s differ both ways" (show u) (show v)

(* each element once, in the order of their first occurrence *)
let uniq l = List.rev (List.fold_left (fun acc x -> if List.mem x acc then acc else x :: acc) [] l)

(** The laws of a view [G], tested on a graph. [violations g] is every way in
    which [g] breaks one, each once, and [ok g] is whether there is none. Of
    [compare], it tests that it gives [0] for each vertex and itself, and on
    the vertices and on each list of successors, once sorted, that
    neighbours are in order both ways, and that [0] means [=]: so a
    [compare] that is a total preorder but gives [0] for different vertices,
    such as one on strings that ignores case, is found; one that is not
    transitive may not be. It compares vertices with [=], as the laws do, so
    it raises for vertices that contain functions. It takes [O((V + E) log V)]
    calls of [compare]. *)
module Check (G : S) : sig
    val violations : 'w G.graph -> G.elt violation list
    val ok : 'w G.graph -> bool
end = struct
    module M = Map.Make (struct type t = G.elt let compare = G.compare end)

    (* [l] sorted by [compare]: neighbours that it does not order both ways,
       and those that are the same, as [dup] says *)
    let sorted dup l =
        let rec go acc = function
            | x :: (y :: _ as r) ->
                let c = G.compare x y and c' = G.compare y x in
                let acc =
                    if c > 0 || (c = 0) <> (c' = 0) || (c <> 0 && (c < 0) = (c' < 0)) || (c = 0 && x <> y)
                    then Bad_compare (x, y) :: acc
                    else if c = 0 then dup x :: acc
                    else acc in
                go acc r
            | _ -> List.rev acc in
        go [] (List.stable_sort G.compare l)

    let violations g =
        let vs = G.vertices_of g in
        let refl = List.filter_map (fun v -> if G.compare v v <> 0 then Some (Bad_compare (v, v)) else None) vs in
        let succs = List.fold_left (fun m u -> if M.mem u m then m else M.add u (G.succs_of g u) m) M.empty vs in
        let lists u v = List.exists (fun w -> G.compare w v = 0) (M.find u succs) in
        let around (u, ss) =
            sorted (fun v -> Duplicate_successor (u, v)) ss
            @ List.concat_map (fun v ->
                if not (M.mem v succs) then [ Not_a_vertex (u, v) ]
                else if G.kind = Undirected && not (lists v u) then [ One_way (u, v) ]
                else []) ss in
        uniq (refl @ sorted (fun v -> Duplicate_vertex v) vs @ List.concat_map around (M.bindings succs))

    let ok g = violations g = []
end

(** {!Check}, and the laws of the weights: [weight_of] gives a weight only to
    an edge, and in an undirected view the same both ways. It calls
    [weight_of] on every pair of vertices, [V * V] times, and compares
    weights with [Stdlib.compare], so it raises for weights that contain
    functions. *)
module Check_weighted (G : Weighted) : sig
    val violations : 'w G.graph -> G.elt violation list
    val ok : 'w G.graph -> bool
end = struct
    module C = Check (G)

    let violations g =
        let vs = List.sort_uniq G.compare (G.vertices_of g) in
        let weights u =
            let ss = G.succs_of g u in
            List.concat_map (fun v ->
                let w = G.weight_of g u v in
                let edge = List.exists (fun x -> G.compare x v = 0) ss in
                if Option.is_some w && not edge then [ Weight_without_edge (u, v) ]
                else if G.kind = Undirected && edge && G.compare u v < 0
                        && Stdlib.compare w (G.weight_of g v u) <> 0 then [ Weight_one_way (u, v) ]
                else []) vs in
        uniq (C.violations g @ List.concat_map weights vs)

    let ok g = violations g = []
end
