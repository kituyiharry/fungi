(** Writing graphs out, and reading them back.

    A graph is written in two steps. First it becomes a {!doc}: the statements
    of a DOT file, with each vertex and weight as text. Then a {!FORMAT}
    prints the document. Reading goes the other way. {!Dot} is the format
    included, for Graphviz:

    {[
      module Net = Ordgraph.Make_ord (String)
      module IO  = Serde.Make (Serde.String) (Serde.Int) (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 7 "a" "b")
      let s = IO.to_dot ~name:"net" g
      (* digraph "net" {
           "a";
           "b";
           "a" -> "b" ["label"="7"];
         } *)
      let h = IO.of_dot s    (* Ok h, the same graph as g *)
    ]}

    {1 Labels}

    A {!LABEL} writes a vertex or a weight as text, and reads it back. This
    module has them for [int], [float], [string], [bool] and [unit], and
    {!Of_string} makes one from [to_string] and [of_string]. A graph whose
    edges have no weights still has a weight type: use {!Unit}.

    The label of a vertex is its ID in the file, so two vertices must never
    have the same label. A weight is the [label] attribute of its edge, which
    Graphviz shows.

    For a type of your own, derive a label: the library [fungi.sexp] has
    [Fungi_sexp.Label], for types with [[@@deriving sexp]]:

    {[
      open Sexplib0.Sexp_conv

      type city = Paris | Rome | Oslo [@@deriving sexp]

      module City  = struct type t = city [@@deriving sexp] let compare = compare end
      module Trips = Ordgraph.Make_ord (City)
      module IO    = Serde.Make (Fungi_sexp.Label (City)) (Serde.Int) (Trips)
    ]}

    {1 Display}

    [to_dot] and [to_doc] take attributes for the graph, for each vertex and
    for each edge, for Graphviz to draw with:

    {[
      IO.to_dot g
        ~attrs:[ ("rankdir", "LR") ]
        ~vertex_attrs:(fun v -> if v = "a" then [ ("color", "red") ] else [])
    ]}

    Reading ignores them. An edge attribute [label] is dropped: that is the
    weight.

    {1:clusters Clusters}

    [clusters] puts vertices in clusters: [clusters v = Some i] puts [v] in
    cluster [i], and [None] in none. Each cluster is written as a subgraph,
    with its vertices and the edges between two of them, named
    [cluster_name i], [cluster_i] by default, with the attributes
    [cluster_attrs i]. Graphviz draws a box around each subgraph whose name
    starts with [cluster]. The strongly connected components of {!Scc} make
    clusters:

    {[
      module C = Scc.Make (Net)

      let t = C.tarjan g
      let s = IO.to_dot g ~clusters:(C.component t)
            ~cluster_attrs:(fun i -> [ ("label", Printf.sprintf "component %d" i) ])
    ]}

    The clusters come first, in the order of their first vertex, and then
    the vertices in none and the edges between clusters. Reading takes the
    vertices and edges out of the subgraphs: clusters are for display only.

    {1 Formats}

    A format is a {!FORMAT}: [write] prints a document, and [read] parses one.
    Write your own to target another format, and pass it to [write] and
    [read]:

    {[
      let s = IO.write (module My_format) g
    ]}

    {1 What is proved}

    The documents are extracted from Rocq
    ([rocq-fungi/src/theory/algo/serde/GraphSerde.v]), where it is proved, for
    labels that read back what they write ([of_label (to_label x) = Some x]),
    that reading the document of a graph gives the same graph: the same
    vertices, edges and weights. The vertices and the edges may come back in
    another order. The same is proved with clusters. It is also proved that any
    document that reads gives a well-formed graph.

    The text is not proved: {!Dot} is tested, with random documents, to read
    back what it writes. [Float] reads back exactly, but for [nan], which is
    not equal to itself. *)

(** {1 Labels} *)

(** How to write a value as text, and read it back. [of_label (to_label x)]
    should be [Some x]. *)
module type LABEL = sig
    type t
    val to_label : t -> string
    val of_label : string -> t option
end

(** Decimal: [-12]. Reads what [int_of_string] reads. *)
module Int : LABEL with type t = int

(** The shortest decimal that reads back exactly: [0.1], [1e+100], [inf]. *)
module Float : LABEL with type t = float

(** The string itself. *)
module String : LABEL with type t = string

(** [true] or [false]. *)
module Bool : LABEL with type t = bool

(** The empty string: for graphs whose edges have no weights. *)
module Unit : LABEL with type t = unit

(** A label from [to_string] and [of_string], which may raise for text it
    does not read:

    {[
      module I64 = Serde.Of_string (Int64)   (* "12" reads back; "x" does not *)
    ]} *)
module Of_string (T : sig
    type t
    val to_string : t -> string
    val of_string : string -> t
end) : LABEL with type t = T.t

(** {1 Documents} *)

(** An attribute: a key and its value. *)
type attr = string * string

(** A statement: a vertex, or an edge from the first ID to the second, each
    with its attributes; or a subgraph, with its name, its attributes and its
    statements. *)
type stmt = Graphserde.stmt =
    | Node of string * attr list
    | Link of string * string * attr list
    | Group of string * attr list * stmt list

(** A document: directed or not, its name, its attributes and its
    statements. *)
type doc = Graphserde.doc = {
    doc_kind  : View.kind;
    doc_name  : string;
    doc_attrs : attr list;
    doc_stmts : stmt list;
}

(** Why a graph could not be read: text that is not in the format, or a
    vertex or a weight that its label does not read. *)
type error =
    | Syntax of { line : int; column : int; message : string }
    | Bad_vertex of string
    | Bad_weight of string

(** [string_of_error e]: [e], to show to a person. *)
val string_of_error : error -> string

(** {1 Formats} *)

(** A text format for documents. [read (write d)] should be [Ok d]. *)
module type FORMAT = sig
    val write : doc -> string
    val read  : string -> (doc, error) result
end

(** DOT, for Graphviz: see {!module-Dot} for what it reads. *)
module Dot : FORMAT

(** {1 Graphs} *)

(** Writing and reading graphs. *)
module type S = sig
    type vertex
    type weight
    type graph

    (** [to_doc g]: the document of [g]: each vertex, then each edge with its
        weight. [name] (empty by default) names the graph, [attrs] are its
        attributes, and [vertex_attrs] and [edge_attrs] give each vertex and
        edge its own. [clusters], [cluster_name] and [cluster_attrs] put
        vertices in subgraphs: see {!section-clusters}. *)
    val to_doc :
        ?name:string -> ?attrs:attr list ->
        ?vertex_attrs:(vertex -> attr list) ->
        ?edge_attrs:(vertex -> vertex -> weight option -> attr list) ->
        ?clusters:(vertex -> int option) -> ?cluster_name:(int -> string) ->
        ?cluster_attrs:(int -> attr list) ->
        graph -> doc

    (** [of_doc d]: the graph of [d]. The ends of an edge are vertices too,
        and the statements in subgraphs count as if they were outside. *)
    val of_doc : doc -> (graph, error) result

    (** [write (module F) g]: [g] in the format [F], with the attributes of
        [to_doc]. *)
    val write :
        (module FORMAT) ->
        ?name:string -> ?attrs:attr list ->
        ?vertex_attrs:(vertex -> attr list) ->
        ?edge_attrs:(vertex -> vertex -> weight option -> attr list) ->
        ?clusters:(vertex -> int option) -> ?cluster_name:(int -> string) ->
        ?cluster_attrs:(int -> attr list) ->
        graph -> string

    (** [read (module F) s]: the graph in [s], in the format [F]. *)
    val read : (module FORMAT) -> string -> (graph, error) result

    (** [to_dot g]: [write (module Dot) g]. *)
    val to_dot :
        ?name:string -> ?attrs:attr list ->
        ?vertex_attrs:(vertex -> attr list) ->
        ?edge_attrs:(vertex -> vertex -> weight option -> attr list) ->
        ?clusters:(vertex -> int option) -> ?cluster_name:(int -> string) ->
        ?cluster_attrs:(int -> attr list) ->
        graph -> string

    (** [of_dot s]: [read (module Dot) s]. *)
    val of_dot : string -> (graph, error) result
end

(** A directed graph [G], with the vertices written by [V] and the weights by
    [W]: a [digraph]. An undirected document, a [graph], gives each of its
    edges both ways:

    {[
      module IO = Serde.Make (Serde.String) (Serde.Int) (Ordgraph.Make_ord (String))
      let s = IO.to_dot g         (* digraph { "a"; ... "a" -> "b" ["label"="3"]; } *)
      let r = IO.of_dot s         (* Ok g, or Error e *)
    ]} *)
module Make
    (V : LABEL) (W : LABEL)
    (G : Graphserde.DirectedSig with type elt = V.t) :
    S with type vertex = V.t and type weight = W.t and type graph = W.t G.graph

(** An undirected graph [U]: a [graph], with each edge once. In a directed
    document, [u -> v] and [v -> u] are the same edge:

    {[
      module IO = Serde.Make_undirected (Serde.String) (Serde.Int)
                    (Ordgraph.Make_undirected (String))
      let s = IO.to_dot r         (* graph { ... "a" -- "b" ["label"="3"]; } *)
    ]} *)
module Make_undirected
    (V : LABEL) (W : LABEL)
    (U : Graphserde.UndirectedSig with type elt = V.t) :
    S with type vertex = V.t and type weight = W.t and type graph = W.t U.graph
