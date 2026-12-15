(******************************************************************************
 *                                                                            *
 *                                Fungi NGraph                                *
 *               Graph core following the Rocq specification                  *
 *                                                                            *
 ******************************************************************************)
open Treeset;;

(**
    {1:ngraph Fungi NGraph}

    The successor of {!Graph}, rebuilt one operation at a time against the
    Rocq specification in [src/theory/spec/Graph.v], so each piece can be
    ported and verified on its own. It holds only the operations the spec
    describes; algorithms move here as they are verified, and this module
    replaces {!Graph} once most of them are.

    {v
    Rocq (spec/Graph.v)          OCaml (Ngraph)
    -------------------          --------------
    GraphOps.vertices            View.fold_vertices    S.vertices
    GraphOps.succs               View.fold_succs       S.succs
    vertex / edge / edges                              S.has_vertex / S.has_edge / S.edges
    GraphWf.wf                                         S.wf (decides it)
    PredOps.preds                View.fold_preds       S.preds
    Weighted.weight              View.weight           S.weight
    all_weighted / wedges                              S.all_weighted / S.wedges
    GraphBuild.gb_empty                                S.empty
    GraphBuild.gb_vertex                               S.add_vertex
    GraphBuild.gb_edge                                 S.add_edge
    WeightedBuild.gb_weight                            S.add_weight
    DecEq                                              S.equal
    gequiv / wequiv                                    S.Equiv, S.equiv / S.wequiv
    v}

    Differences from {!Graph}, all to match the spec:
    - every operation is total: a missing vertex has no successors,
      predecessors or weights, instead of raising [Not_found];
    - [add_vertex] keeps the edges of a vertex already present ({!Graph.add}
      resets them);
    - [add_edge] with a missing endpoint changes nothing ({!Graph.add_edge}
      leaves a dangling successor);
    - the graph type is abstract, so the builders are the only way to make
      one and every graph is well-formed ({!S.wf}).

    The representation and the spec's operations on it are extracted from
    the Rocq model [src/theory/model/AdjGraph.v], which proves they satisfy
    the spec's laws: see {!Make}.

    {2:example Example}

    {@ocaml[
        module G = Ngraph.Make (struct
            type t      = string
            type edge   = float
            let compare = String.compare
        end)

        let g =
            G.empty
            |> G.add_vertex "A" |> G.add_vertex "B" |> G.add_vertex "C"
            |> G.add_weight 10. "A" "C"
            |> G.add_edge "B" "A"

        let _ = G.succs "A" g      (* ["C"] *)
        let _ = G.preds "A" g      (* ["B"] *)
        let _ = G.weight "A" "C" g (* Some 10. *)
    ]}
*)

(** {2:views Views}

    Algorithms read a graph through a {!View}, so they run on any
    representation (adjacency sets, a matrix, a map to lists). *)

(** The minimum a representation provides. For every well-formed graph [g]
    (the laws of [GraphLaws], [PredLaws] and [WeightedLaws] in the spec):
    - [fold_vertices] visits each vertex exactly once;
    - [fold_succs f u g] visits each successor of the vertex [u] exactly
      once, and every successor is a vertex of [g];
    - [fold_preds f v g] visits exactly the [u] with an edge [u -> v];
    - [weight u v g = Some _] only if [u -> v] is an edge. *)
module type View = sig
    type t
    type elt
    type edge

    val fold_vertices: (elt -> 'a -> 'a) -> t -> 'a -> 'a
    val fold_succs:    (elt -> 'a -> 'a) -> elt -> t -> 'a -> 'a
    val fold_preds:    (elt -> 'a -> 'a) -> elt -> t -> 'a -> 'a
    val weight:        elt -> elt -> t -> edge option
end

(** What algorithms consume: a {!View} plus the operations they call in
    inner loops. Get one from a [View] with [Derive], or implement it
    directly when the representation answers these faster. *)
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

(** The vertex (ordered) and edge-weight types *)
module type GraphElt = sig
    type edge
    include Set.OrderedType
end

(** {2:sig Graph signature} *)

module type S = sig
    type elt
    type edge

    (** Ordered vertex sets *)
    module AdjSet: TSet with type t := elt

    (** An adjacency-set graph. Abstract: only the builders below make one,
        and they keep it well-formed. *)
    type t

    (** {3 Views} *)

    (** A representation's minimal interface: see {!View} *)
    module type VIEW   = View   with type elt := elt and type edge := edge

    (** What algorithms consume: see {!Access} *)
    module type ACCESS = Access with type elt := elt and type edge := edge
                                and module AdjSet := AdjSet

    (** Complete a [VIEW] into an [ACCESS] by folding *)
    module Derive(V: VIEW): ACCESS with type t = V.t

    (** [gequiv]: graphs, possibly of different representations, with the
        same vertices and the same edges. Weights are not compared. *)
    module Equiv(A: VIEW)(B: VIEW): sig
        val equiv: A.t -> B.t -> bool

        (** [wequiv eq a b]: [equiv a b], and every edge has weights equal
            by [eq], or no weight, in both. *)
        val wequiv: (edge -> edge -> bool) -> A.t -> B.t -> bool
    end

    (** This graph is itself an [ACCESS] (so a [VIEW]): pass the module
        where a representation is expected. *)
    include ACCESS with type t := t

    (** {3 Vertex equality ([DecEq])} *)

    val equal:      elt -> elt -> bool

    (** {3 Reading ([GraphOps], [PredOps], [Weighted])} *)

    (** All vertices, ascending. *)
    val vertices:   t -> elt list

    (** Successors of a vertex, ascending; [[]] if it is not a vertex. *)
    val succs:      elt -> t -> elt list

    (** Predecessors of a vertex, ascending; [[]] if it is not a vertex. *)
    val preds:      elt -> t -> elt list

    (** [vertex g v] *)
    val has_vertex: elt -> t -> bool

    (** [edge g u v]: [u] is a vertex and [v] one of its successors. *)
    val has_edge:   elt -> elt -> t -> bool

    (** All edges, in the spec's order: by [vertices], then by [succs]. *)
    val edges:      t -> (elt * elt) list

    (** {3 Weights ([Weighted])}

        [weight u v g] (from {!View}) is the weight of [u -> v], [None] if it
        is not an edge or was added by [add_edge] without one. *)

    (** The weighted edges, in the order of [edges]; unweighted edges are
        left out. *)
    val wedges:     t -> (elt * elt * edge) list

    (** Every edge has a weight: what weighted algorithms need. *)
    val all_weighted: t -> bool

    (** {3 Building ([GraphBuild])} *)

    (** [gb_empty]: no vertices. *)
    val empty:      t

    (** [gb_vertex]: add a vertex; one already present keeps its edges. *)
    val add_vertex: elt -> t -> t

    (** [gb_edge]: add the edge [u -> v] if both are vertices; otherwise the
        graph is unchanged. An existing edge keeps its weight. *)
    val add_edge:   elt -> elt -> t -> t

    (** [gb_weight]: add the edge [u -> v] with weight [w], replacing any
        weight it had, if both are vertices; otherwise the graph is
        unchanged. *)
    val add_weight: edge -> elt -> elt -> t -> t

    (** {3 Invariant ([GraphWf])} *)

    (** [wf g]: [g] satisfies the representation invariant (the model's
        [inv]; [invb_spec] proves this decides it). Always [true], since [t]
        is abstract and the builders are proved to preserve it; it remains
        useful to test the trusted set and map. It checks that
        - every successor and predecessor is a vertex (spec: [succs_closed]);
        - [v] is a successor of [u] iff [u] is a predecessor of [v]
          ([preds_spec]);
        - only edges have weights ([weight_edge]).

        Duplicate-freedom ([vertices_nodup], [succs_nodup], [preds_nodup])
        holds by construction: vertices are map keys and neighbours are
        sets. *)
    val wf:         t -> bool

    (** [gequiv g h] for two graphs of this representation. *)
    val equiv:      t -> t -> bool

    (** [wequiv g h], comparing weights with [eq]. *)
    val wequiv:     (edge -> edge -> bool) -> t -> t -> bool
end

(** {2:make The adjacency-set graph} *)

(** Each vertex maps to its incoming and outgoing sets and the weights of
    its outgoing edges:

    {v
    "A" => { inc: ("B")      out: ("C")  edg: <"C" -> 10.> }
    "B" => { inc: ()         out: ("A")  edg: <>           }
    "C" => { inc: ("A")      out: ()     edg: <>           }
    v}

    The representation and the operations marked {e verified} below are
    extracted from the Rocq model [src/theory/model/AdjGraph.v], where they
    are proved to satisfy every law of the spec. The model is a functor over
    the vertex type, the set and the map; here it is applied to [E], fungi's
    [TreeSet] and OCaml's [Map]. These three are the trusted base: they must
    meet the model's [Key], [SetSig] and [MapSig], which holds when
    [E.compare] is a total order whose equality is [=]. *)
module Make(E: GraphElt): S with type elt = E.t and type edge = E.edge = struct

    type elt  = E.t
    type edge = E.edge

    module AdjSet  = TreeSet (E)
    module NodeMap = Map.Make (E)

    (* The model's interfaces, realised in OCaml (trusted) *)

    module Key = struct
        type t       = E.t
        let eq_dec x y = E.compare x y = 0
    end

    module KeySet = struct
        type elt     = E.t
        type t       = elt AdjSet.set
        let empty    = AdjSet.empty
        let add      = AdjSet.add
        let mem      = AdjSet.mem
        let elements = AdjSet.elements
    end

    module KeyMap = struct
        type key     = E.t
        type 'a t    = 'a NodeMap.t
        let empty    = NodeMap.empty
        let add      = NodeMap.add
        let find     = NodeMap.find_opt
        let keys m   = List.rev (NodeMap.fold (fun k _ acc -> k :: acc) m [])
    end

    (* The model *)
    module R = Fungi_extracted.Adjgraph.Make (Key) (KeySet) (KeyMap)

    type t = edge R.graph

    module type VIEW   = View   with type elt := elt and type edge := edge
    module type ACCESS = Access with type elt := elt and type edge := edge
                                and module AdjSet := AdjSet

    module Derive(V: VIEW): ACCESS with type t = V.t = struct
        include V
        let cardinal g       = V.fold_vertices (fun _ n -> n + 1) g 0
        let succset u g      = V.fold_succs AdjSet.add u g AdjSet.empty
        let predset v g      = V.fold_preds AdjSet.add v g AdjSet.empty
        let weights_of u g v = V.weight u v g
    end

    let same s s' = AdjSet.subset s s' && AdjSet.subset s' s

    module Equiv(A: VIEW)(B: VIEW) = struct
        module DA = Derive (A)
        module DB = Derive (B)

        (* [edge g u v] needs [vertex g u], so comparing the successors of
           the shared vertices compares the edges *)
        let equiv a b =
            let vs = A.fold_vertices AdjSet.add a AdjSet.empty in
            same vs (B.fold_vertices AdjSet.add b AdjSet.empty)
            && AdjSet.for_all (fun u -> same (DA.succset u a) (DB.succset u b)) vs

        let wequiv eq a b =
            equiv a b
            && A.fold_vertices (fun u ok ->
                ok && A.fold_succs (fun v ok ->
                    ok && Option.equal eq (A.weight u v a) (B.weight u v b)) u a true) a true
    end

    (* Access: direct reads of the representation; [succset]/[predset]/
       [weight] are the model's [outs]/[ins]/[wgt] *)

    let fold_vertices f g acc = NodeMap.fold (fun u _ a -> f u a) g acc
    let succset u g           = R.outs g u
    let predset v g           = R.ins g v
    let fold_succs f u g acc  = AdjSet.fold f (succset u g) acc
    let fold_preds f v g acc  = AdjSet.fold f (predset v g) acc
    let weight u v g          = R.wgt g u v
    let cardinal              = NodeMap.cardinal
    let weights_of u g        = match NodeMap.find_opt u g with
        | Some a -> fun v -> NodeMap.find_opt v a.R.edg
        | None   -> fun _ -> None

    (* DecEq *)

    let equal u v = E.compare u v = 0

    (* GraphOps, PredOps: verified *)

    let vertices g     = R.vertices_of g
    let succs u g      = R.succs_of g u
    let preds v g      = R.preds_of g v
    let has_vertex v g = R.has_vertex g v
    let has_edge u v g = R.has_edge g u v
    let edges g        = R.edges_of g

    (* Weighted: [wedges] verified *)

    let wedges g = List.map (fun ((u, v), w) -> (u, v, w)) (R.wedges_of g)

    let all_weighted g =
        NodeMap.for_all (fun _ a ->
            AdjSet.for_all (fun v -> NodeMap.mem v a.R.edg) a.R.out) g

    (* GraphBuild, WeightedBuild: verified *)

    let empty      = R.empty
    let add_vertex = R.add_vertex
    let add_edge   = R.add_edge
    let add_weight = R.add_weight

    (* GraphWf: verified ([invb_spec]) *)

    let wf = R.invb

    (* gequiv, wequiv *)

    let equiv g h =
        NodeMap.equal (fun a b -> same a.R.out b.R.out) g h

    (* weights are only on edges ([wf]), so comparing the maps compares the
       weights of the edges *)
    let wequiv eq g h =
        NodeMap.equal (fun a b -> same a.R.out b.R.out && NodeMap.equal eq a.R.edg b.R.edg) g h
end
