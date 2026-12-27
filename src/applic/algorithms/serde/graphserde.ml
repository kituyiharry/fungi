(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/serde/GraphSerde.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Writing a graph out, and reading it back.

    A graph is written as a [doc]: the statements of a DOT file, with the
    vertices as text. Printing a [doc] as text, and parsing text into one, is
    left to OCaml (Serde, src/applic/algorithms/serde): this file is about
    what is in the document.
    {v
      digraph "g" {            Node "1" []
        "1";                   Node "2" []
        "2";                   Link "1" "2" [("label", "7")]
        "1" -> "2" [label="7"];
      }
    v}
    - A vertex is written as its label: [to_label] of a [LabelSig], which
      [of_label] reads back. A weight is the [label] attribute of its edge.
      [LawfulLabelSig] asks that [of_label] read back what [to_label] wrote.
    - [FiniteLabel] makes a lawful label for a type with finitely many
      values, from a printer, such as one from QuickChick's [QCDerive Show],
      and the list of the values. Its laws can be checked by computation.
    - [Make] writes and reads a directed graph, [MakeUndirected] an
      undirected one, which writes each edge once. Attributes for display,
      such as colours, can be given to the graph, each vertex and each edge;
      reading ignores them.
    - [Laws] and [UndirectedLaws] prove that reading what was written gives
      the same graph ([of_to_doc]), for labels that read back, and that what
      is read from any document is well formed ([of_doc_inv]).
    - [to_doc_clustered] writes the same, with the vertices of each cluster,
      and the edges between them, in a subgraph: [Group]. Graphviz draws a
      box around each whose name starts with [cluster]. Reading flattens the
      groups, and gives the same graph back ([of_to_doc_clustered]).

    [encode] and [decode] work on lists of vertices and of edges with their
    weights, for any labels: both kinds of graph use them. *)

module type DirectedSig = Sigs.DirectedSig

module type UndirectedSig = Sigs.UndirectedSig

(** An attribute: a key, and its value. *)
type attr = string * string

(** A statement: a vertex, with its attributes; an edge from [src] to [dst],
    with its attributes; or a subgraph, with its name, its attributes and its
    statements. *)
type stmt =
| Node of string * attr list
| Link of string * string * attr list
| Group of string * attr list * stmt list

(** val flat1 : stmt -> stmt list **)

(** [flat1 s]: the vertices and edges of [s], out of its subgraphs. *)
let rec flat1 s = match s with
| Group (_, _, body) -> List.concat_map flat1 body
| _ -> s :: []

(** val flatten : stmt list -> stmt list **)

(** [flatten ss]: the statements [ss], out of their subgraphs, in order. *)
let flatten ss =
  List.concat_map flat1 ss

(** A document: whether the graph is directed ([OneWay], [digraph]) or not
    ([TwoWay], [graph]), its name, its attributes and its statements. *)
type doc = { doc_kind : View.kind; doc_name : string; doc_attrs : attr list;
             doc_stmts : stmt list }

(** Why a document could not be read: a vertex or a weight that [of_label]
    does not read. *)
type error =
| BadVertex of string
| BadWeight of string

(** How to write a vertex or a weight as text, and read it back. *)
module type LabelSig =
 sig
  (** The values. *)
  type t

  (** [to_label x]: [x] as text. *)
  val to_label : t -> string

  (** [of_label s]: the value that [s] is the text of, if any. *)
  val of_label : string -> t option
 end

(** val weight_key : string **)

(** The attribute that holds the weight of an edge. Graphviz shows it next to
    the edge. *)
let weight_key =
  "label"

(** val find_attr : string -> attr list -> string option **)

(** [find_attr k l]: the value of the first attribute [k] of [l]. *)
let rec find_attr k = function
| [] -> None
| a :: l0 -> let (k', v) = a in if (=) k k' then Some v else find_attr k l0

(** val other_attrs : attr list -> attr list **)

(** The attributes [l], but for the weight, which only [weight_attrs] gives. *)
let other_attrs l =
  List.filter (fun a -> Bool.not ((=) weight_key (fst a))) l

(** val in_cluster : int -> (int option * stmt) -> bool **)

(** Whether the statement [p] is in cluster [i]. *)
let in_cluster i p =
  match fst p with
  | Some j -> (=) i j
  | None -> false

(** val first_cluster : (int option * stmt) list -> int option **)

(** The first cluster of [ps]. *)
let rec first_cluster = function
| [] -> None
| p :: ps0 ->
  let (o, _) = p in
  (match o with
   | Some i -> Some i
   | None -> first_cluster ps0)

(** val gather :
    'a1 list -> (int -> string) -> (int -> attr list) -> (int option * stmt)
    list -> stmt list **)

(** [gather fuel cn ca ps]: the statements of [ps], each with its cluster,
    if any: those of each cluster [i] in a [Group] named [cn i] with the
    attributes [ca i], in the order of their first statement, and then the
    others. [fuel] is as long as [ps], or longer: each group takes one. *)
let rec gather fuel cn ca ps =
  match fuel with
  | [] -> List.map snd ps
  | _ :: fuel0 ->
    (match first_cluster ps with
     | Some i ->
       (Group ((cn i), (ca i),
         (List.map snd (List.filter (in_cluster i) ps)))) :: (gather fuel0 cn
                                                               ca
                                                               (List.filter
                                                                 (fun p ->
                                                                 Bool.not
                                                                   (in_cluster
                                                                    i p))
                                                                 ps))
     | None -> List.map snd ps)

(** val weight_attrs : ('a1 -> string) -> 'a1 option -> attr list **)

(** The weight of an edge, as an attribute: none if it has no weight. *)
let weight_attrs to_w = function
| Some w -> (weight_key, (to_w w)) :: []
| None -> []

(** val node_stmt : ('a1 -> string) -> ('a1 -> attr list) -> 'a1 -> stmt **)

(** The statement for a vertex, with the attributes [va] gives it. *)
let node_stmt to_v va v =
  Node ((to_v v), (va v))

(** val link_stmt :
    ('a1 -> string) -> ('a2 -> string) -> ('a1 -> 'a1 -> 'a2 option -> attr
    list) -> (('a1 * 'a1) * 'a2 option) -> stmt **)

(** The statement for an edge, with its weight and the attributes [ea] gives
    it. *)
let link_stmt to_v to_w ea = function
| (p, ow) ->
  let (u, v) = p in
  Link ((to_v u), (to_v v),
  (List.append (weight_attrs to_w ow) (other_attrs (ea u v ow))))

(** val encode :
    ('a1 -> string) -> ('a2 -> string) -> View.kind -> string -> attr list ->
    ('a1 -> attr list) -> ('a1 -> 'a1 -> 'a2 option -> attr list) -> 'a1 list
    -> (('a1 * 'a1) * 'a2 option) list -> doc **)

(** [encode k name ga va ea vs es]: the document of the vertices [vs] and the
    edges [es], with the attributes [ga] for the graph. *)
let encode to_v to_w k name ga va ea vs es =
  { doc_kind = k; doc_name = name; doc_attrs = ga; doc_stmts =
    (List.append (List.map (node_stmt to_v va) vs)
      (List.map (link_stmt to_v to_w ea) es)) }

(** val edge_cluster :
    ('a1 -> int option) -> (('a1 * 'a1) * 'a2 option) -> int option **)

(** The cluster of an edge: that of its ends, if they are in the same. *)
let edge_cluster cl = function
| (p, _) ->
  let (u, v) = p in
  (match cl u with
   | Some i ->
     (match cl v with
      | Some j -> if (=) i j then Some i else None
      | None -> None)
   | None -> None)

(** val encode_clustered :
    ('a1 -> string) -> ('a2 -> string) -> View.kind -> string -> attr list ->
    ('a1 -> attr list) -> ('a1 -> 'a1 -> 'a2 option -> attr list) -> ('a1 ->
    int option) -> (int -> string) -> (int -> attr list) -> 'a1 list ->
    (('a1 * 'a1) * 'a2 option) list -> doc **)

(** [encode_clustered k name ga va ea cl cn ca vs es]: the document of
    [encode k name ga va ea vs es], with the vertices [v] of each cluster
    [i], [cl v = Some i], and the edges between two of them, in a [Group]
    named [cn i] with the attributes [ca i]. *)
let encode_clustered to_v to_w k name ga va ea cl cn ca vs es =
  let ps =
    List.append (List.map (fun v -> ((cl v), (node_stmt to_v va v))) vs)
      (List.map (fun e -> ((edge_cluster cl e), (link_stmt to_v to_w ea e)))
        es)
  in
  { doc_kind = k; doc_name = name; doc_attrs = ga; doc_stmts =
  (gather ps cn ca ps) }

(** val read_vertex :
    (string -> 'a1 option) -> string -> ('a1, error) Stdlib.result **)

let read_vertex of_v s =
  match of_v s with
  | Some v -> Stdlib.Ok v
  | None -> Stdlib.Error (BadVertex s)

(** val read_weight :
    (string -> 'a1 option) -> attr list -> ('a1 option, error) Stdlib.result **)

(** The weight in the attributes, if there is one. *)
let read_weight of_w l =
  match find_attr weight_key l with
  | Some s ->
    (match of_w s with
     | Some w -> Stdlib.Ok (Some w)
     | None -> Stdlib.Error (BadWeight s))
  | None -> Stdlib.Ok None

(** val expand :
    bool -> (('a1 * 'a1) * 'a2 option) -> (('a1 * 'a1) * 'a2 option) list **)

(** An edge, and the edge back if [both]: an undirected edge in a directed
    graph. *)
let expand both = function
| (p, ow) ->
  let (u, v) = p in ((u, v), ow) :: (if both then ((v, u), ow) :: [] else [])

(** val decode :
    (string -> 'a1 option) -> (string -> 'a2 option) -> bool -> stmt list ->
    ('a1 list * (('a1 * 'a1) * 'a2 option) list, error) Stdlib.result **)

(** [decode both ss]: the vertices and the edges of the statements [ss]. The
    ends of each edge are vertices too, as in DOT. It skips subgraphs:
    [flatten] them first. *)
let rec decode of_v of_w both = function
| [] -> Stdlib.Ok ([], [])
| s0 :: ss0 ->
  (match s0 with
   | Node (s, _) ->
     (match read_vertex of_v s with
      | Stdlib.Ok v ->
        (match decode of_v of_w both ss0 with
         | Stdlib.Ok a -> let (vs, es) = a in Stdlib.Ok ((v :: vs), es)
         | Stdlib.Error e -> Stdlib.Error e)
      | Stdlib.Error e -> Stdlib.Error e)
   | Link (s, d, l) ->
     (match read_vertex of_v s with
      | Stdlib.Ok u ->
        (match read_vertex of_v d with
         | Stdlib.Ok v ->
           (match read_weight of_w l with
            | Stdlib.Ok ow ->
              (match decode of_v of_w both ss0 with
               | Stdlib.Ok a ->
                 let (vs, es) = a in
                 Stdlib.Ok ((u :: (v :: vs)),
                 (List.append (expand both ((u, v), ow)) es))
               | Stdlib.Error e -> Stdlib.Error e)
            | Stdlib.Error e -> Stdlib.Error e)
         | Stdlib.Error e -> Stdlib.Error e)
      | Stdlib.Error e -> Stdlib.Error e)
   | Group (_, _, _) -> decode of_v of_w both ss0)

(** Writing and reading the graphs of [G], with the vertices written by [VL]
    and the weights by [WL]. From OCaml, use [Serde.Make]. *)
module Make =
 functor (VL:LabelSig) ->
 functor (WL:LabelSig) ->
 functor (G:DirectedSig with type elt = VL.t) ->
 struct
  (** val entries : WL.t G.graph -> ((G.elt * G.elt) * WL.t option) list **)

  (** [entries g]: the edges of [g], with their weights. *)
  let entries g =
    List.concat_map (fun u ->
      List.map (fun v -> ((u, v), (G.weight_of g u v))) (G.succs_of g u))
      (G.vertices_of g)

  (** val to_doc :
      string -> attr list -> (G.elt -> attr list) -> (G.elt -> G.elt -> WL.t
      option -> attr list) -> WL.t G.graph -> doc **)

  (** [to_doc name ga va ea g]: the document of [g], named [name], with the
      attributes [ga] for the graph, [va v] for each vertex [v] and
      [ea u v ow] for each edge. An attribute [label] from [ea] is dropped: the
      [label] of an edge is its weight. *)
  let to_doc name ga va ea g =
    encode VL.to_label WL.to_label View.Directed name ga va ea
      (G.vertices_of g) (entries g)

  (** val to_doc_clustered :
      string -> attr list -> (G.elt -> attr list) -> (G.elt -> G.elt -> WL.t
      option -> attr list) -> (G.elt -> int option) -> (int -> string) ->
      (int -> attr list) -> WL.t G.graph -> doc **)

  (** [to_doc_clustered name ga va ea cl cn ca g]: [to_doc name ga va ea g],
      with the vertices [v] of each cluster [i], [cl v = Some i], and the
      edges between two of them, in a [Group] named [cn i] with the
      attributes [ca i]. The groups come in the order of their first vertex,
      and then the vertices in none and the other edges. *)
  let to_doc_clustered name ga va ea cl cn ca g =
    encode_clustered VL.to_label WL.to_label View.Directed name ga va ea cl
      cn ca (G.vertices_of g) (entries g)

  (** val of_doc : doc -> (WL.t G.graph, error) Stdlib.result **)

  (** [of_doc d]: the graph of [d], or why it can't be read. An undirected
      document ([TwoWay]) gives each edge both ways. The statements in
      subgraphs count as if they were outside. *)
  let of_doc d =
    let both =
      match d.doc_kind with
      | View.Directed -> false
      | View.Undirected -> true
    in
    (match decode VL.of_label WL.of_label both (flatten d.doc_stmts) with
     | Stdlib.Ok a ->
       let (vs, es) = a in
       Stdlib.Ok
       ((fun f l a -> List.fold_left  f a l) (fun r e ->
         let (p, o) = e in
         let (u, v) = p in
         (match o with
          | Some w -> G.add_weight w u v r
          | None -> G.add_edge u v r))
         es
         ((fun f l a -> List.fold_left  f a l) (fun r v -> G.add_vertex v r)
           vs G.empty))
     | Stdlib.Error e -> Stdlib.Error e)
 end

(** Writing and reading the graphs of [U]: each edge is written once. From
    OCaml, use [Serde.Make_undirected]. *)
module MakeUndirected =
 functor (VL:LabelSig) ->
 functor (WL:LabelSig) ->
 functor (U:UndirectedSig with type elt = VL.t) ->
 struct
  (** val entries : WL.t U.graph -> ((U.elt * U.elt) * WL.t option) list **)

  (** [entries g]: the edges of [g], each once, with their weights. *)
  let entries g =
    List.map (fun e -> (((fst e), (snd e)), (U.weight_of g (fst e) (snd e))))
      (U.edges_of g)

  (** val to_doc :
      string -> attr list -> (U.elt -> attr list) -> (U.elt -> U.elt -> WL.t
      option -> attr list) -> WL.t U.graph -> doc **)

  (** [to_doc name ga va ea g]: the document of [g], as in [Make]. *)
  let to_doc name ga va ea g =
    encode VL.to_label WL.to_label View.Undirected name ga va ea
      (U.vertices_of g) (entries g)

  (** val to_doc_clustered :
      string -> attr list -> (U.elt -> attr list) -> (U.elt -> U.elt -> WL.t
      option -> attr list) -> (U.elt -> int option) -> (int -> string) ->
      (int -> attr list) -> WL.t U.graph -> doc **)

  (** [to_doc_clustered name ga va ea cl cn ca g]: the document of [g] with
      clusters, as in [Make]. *)
  let to_doc_clustered name ga va ea cl cn ca g =
    encode_clustered VL.to_label WL.to_label View.Undirected name ga va ea cl
      cn ca (U.vertices_of g) (entries g)

  (** val of_doc : doc -> (WL.t U.graph, error) Stdlib.result **)

  (** [of_doc d]: the graph of [d], or why it can't be read. In a directed
      document ([OneWay]), [u -> v] and [v -> u] are the same edge. The
      statements in subgraphs count as if they were outside. *)
  let of_doc d =
    match decode VL.of_label WL.of_label false (flatten d.doc_stmts) with
    | Stdlib.Ok a ->
      let (vs, es) = a in
      Stdlib.Ok
      ((fun f l a -> List.fold_left  f a l) (fun r e ->
        let (p, o) = e in
        let (u, v) = p in
        (match o with
         | Some w -> U.add_weight w u v r
         | None -> U.add_edge u v r))
        es
        ((fun f l a -> List.fold_left  f a l) (fun r v -> U.add_vertex v r)
          vs U.empty))
    | Stdlib.Error e -> Stdlib.Error e
 end
