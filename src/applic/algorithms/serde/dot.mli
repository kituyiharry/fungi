(** DOT text: the format of Graphviz.

    [write] prints a {!Graphserde.doc} as DOT, and [read] parses DOT into one.
    {!Serde} turns a graph into a document and back; this module only deals
    with the text. Use it through {!Serde.Dot}, or {!Serde.Make}'s [to_dot] and
    [of_dot].

    {1 Writing}

    Every ID, key and value is written between double quotes, with a
    backslash before each double quote and each backslash in it, so any
    string can be written. A document with an empty name has no ID after
    [digraph] or [graph]. A [Group] is written as a subgraph,
    [subgraph "id" { ... }], with its attributes as [k=v] statements, and
    with no ID if its name is empty.

    {1 Reading}

    [read] takes the DOT that people write by hand or that Graphviz writes,
    and keeps what a graph needs:
    - [graph] or [digraph], optionally [strict] (which is ignored), and an
      optional name;
    - vertex statements, [a [color=red]], and edge statements, which can be
      chained, [a -> b -> c], and can have a subgraph at either end,
      [a -> {b c}]: one edge for each pair;
    - defaults: [node [...]] and [edge [...]] give their attributes to the
      vertices and edges that follow, in the same subgraph or below, unless
      they set them themselves;
    - the attributes of the graph, [k=v] and [graph [...]] at the top, and
      those of each subgraph in it;
    - subgraphs, as a [Group] each, with their name, attributes and
      statements; but a subgraph at either end of an edge,
      [{a b} -> c], has its statements read as if they were outside it, and
      its attributes are dropped;
    - ports, [a:p:n], which are dropped;
    - IDs: names, numbers, quoted strings, which [+] joins, and HTML strings
      [<...>], which are read without their outer angle brackets;
    - comments: [//] and [/* */], and lines that start with [#].

    An edge [->] in an undirected graph, or [--] in a directed one, is an
    error, as in Graphviz. When a key comes twice in one list, the last value
    is kept.

    [read (write d)] is [d] for any document whose attribute lists have no key
    twice. Writing loses what reading drops: comments, defaults, ports, the
    subgraphs at the ends of edges, and the HTML of an HTML string, which is
    written back as a quoted one. *)

(** Where the text is not DOT, and why. Lines and columns count from 1. *)
type error = { line : int; column : int; message : string }

(** [write d]: [d] as DOT text. *)
val write : Graphserde.doc -> string

(** [output oc d]: writes [d] as DOT text to [oc]. *)
val output : out_channel -> Graphserde.doc -> unit

(** [read s]: the document in the DOT text [s]: one graph, and nothing after
    it but blanks and comments. *)
val read : string -> (Graphserde.doc, error) result
