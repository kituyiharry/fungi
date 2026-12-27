(* Generated in rocq-fungi by scripts/extract_docs, from the files extracted by
   src/extract/Extract.v. Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** The signatures that the modules extracted from Rocq share.

    Each is written here once, from the Rocq theory, and the modules that
    use it, such as {!Adjgraph} and {!Bronkerbosch}, name it as their own:
    [Adjgraph.SetSig] is [Sigs.SetSig]. *)
(** A directed graph. [Adjgraph.Make], [Arcgraph.Make] and
    [Ordgraph.Make_ord] all provide one. Its operations are specified by the
    laws of the spec, which those graphs are proved to satisfy. *)
module type DirectedSig =
 sig
  (** The vertices. *)
  type elt

  (** A graph with edge weights of the type it is given. *)
  type 'x graph

  (** Equality of vertices. *)
  val eq_dec : elt -> elt -> bool

  (** The graph with no vertices. *)
  val empty : 'a1 graph

  (** [add_vertex v g]: [g] with the vertex [v]. *)
  val add_vertex : elt -> 'a1 graph -> 'a1 graph

  (** [add_edge u v g]: [g] with the edge [u -> v], if both are vertices. *)
  val add_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  (** [add_weight w u v g]: [g] with the edge [u -> v] of weight [w], if both
      are vertices. *)
  val add_weight : 'a1 -> elt -> elt -> 'a1 graph -> 'a1 graph

  (** [remove_vertex v g]: [g] without [v] and its edges. *)
  val remove_vertex : elt -> 'a1 graph -> 'a1 graph

  (** [remove_edge u v g]: [g] without the edge [u -> v] and its weight. *)
  val remove_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  (** [has_vertex g v]: whether [v] is a vertex. *)
  val has_vertex : 'a1 graph -> elt -> bool

  (** [has_edge g u v]: whether [u -> v] is an edge. *)
  val has_edge : 'a1 graph -> elt -> elt -> bool

  (** The vertices, each once. *)
  val vertices_of : 'a1 graph -> elt list

  (** [succs_of g u]: the successors of [u], each once. *)
  val succs_of : 'a1 graph -> elt -> elt list

  (** [weight_of g u v]: the weight of [u -> v], if it has one. *)
  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option
 end

(** Finite sets of [elt]. *)
module type SetSig =
 sig
  (** The elements: the graph's vertices. *)
  type elt

  (** A set. *)
  type t

  (** The set with no elements. *)
  val empty : t

  (** [add x s]: [s] with [x]. *)
  val add : elt -> t -> t

  (** [remove x s]: [s] without [x]. *)
  val remove : elt -> t -> t

  (** [mem x s]: whether [x] is in [s]. *)
  val mem : elt -> t -> bool

  (** The elements, each once. Their order is the order in which the graph
      lists successors and predecessors. *)
  val elements : t -> elt list
 end

(** Finite maps from [key], polymorphic in the value type. *)
module type MapSig =
 sig
  (** The keys: the graph's vertices, or the union-find's elements. *)
  type key

  (** A map from [key] to the type it is given. *)
  type 'x t

  (** The map with no bindings. *)
  val empty : 'a1 t

  (** [add k v m]: [m] with [k] bound to [v], replacing any binding of [k]. *)
  val add : key -> 'a1 -> 'a1 t -> 'a1 t

  (** [remove k m]: [m] without the binding of [k]. *)
  val remove : key -> 'a1 t -> 'a1 t

  (** [find_opt k m]: what [k] is bound to in [m]; [None] if nothing. *)
  val find_opt : key -> 'a1 t -> 'a1 option

  (** The bindings, one for each key. Their order is the order in which the
      graph lists vertices, or the union-find its elements. *)
  val bindings : 'a1 t -> (key * 'a1) list
 end

(** A type with a boolean equality: what [ArcGraph.Make] needs of the
    vertices, and [UnionFind.Make] of the elements. *)
module type EqSig =
 sig
  (** The values: vertices, or elements. *)
  type t

  (** Whether two values are equal. *)
  val equal : t -> t -> bool
 end

(** A view with the weights of the edges. From OCaml, use [View.Weighted]. *)
module type WeightedViewSig =
 sig
  (** The vertices. *)
  type elt

  (** A graph with edge weights of the type it is given. *)
  type 'x graph

  (** Whether the graphs are directed or undirected. *)
  val kind : View.kind

  (** The vertices, each once. *)
  val vertices_of : 'a1 graph -> elt list

  (** [succs_of g u]: the vertices that [u] has an edge to, each once, and each
      a vertex of [g]. In an undirected graph, they are the neighbours of
      [u]. *)
  val succs_of : 'a1 graph -> elt -> elt list

  (** [weight_of g u v]: the weight of the edge [u -> v]; [None] if it has no
      weight, or if there is no such edge. *)
  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option
 end

(** Weights that can be added and compared: what a minimum spanning tree needs
    of the weights of the edges (algo/span). A monoid, for the cost of a tree,
    the sum of its weights, with [leb] (less or equal), to pick the lightest
    edges. From OCaml's [compare], [leb x y] is [compare x y <= 0]. *)
module type WeightSig =
 sig
  (** The values. *)
  type t

  (** The identity of [add]: the sum of nothing. *)
  val zero : t

  (** [add x y]: [x] and [y] combined. *)
  val add : t -> t -> t

  (** [leb x y]: whether [x] is less than or equal to [y]. *)
  val leb : t -> t -> bool
 end

module type PathGroupSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool

  val sub : t -> t -> t
 end

(** What an algorithm reads of a graph. From OCaml, use [View.S], which also
    has an order on the vertices. *)
module type ViewSig =
 sig
  (** The vertices. *)
  type elt

  (** A graph with edge weights of the type it is given. *)
  type 'x graph

  (** Whether the graphs are directed or undirected. *)
  val kind : View.kind

  (** The vertices, each once. *)
  val vertices_of : 'a1 graph -> elt list

  (** [succs_of g u]: the vertices that [u] has an edge to, each once, and each
      a vertex of [g]. In an undirected graph, they are the neighbours of
      [u]. *)
  val succs_of : 'a1 graph -> elt -> elt list
 end

(** An undirected graph: the operations, and laws that determine what each one
    reads. They hold of every [graph]: there is no invariant to ask for, as the
    type has no graph that breaks it. *)
module type UndirectedSig =
 sig
  type elt

  type 'x graph

  val empty : 'a1 graph

  val add_vertex : elt -> 'a1 graph -> 'a1 graph

  val add_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  val add_weight : 'a1 -> elt -> elt -> 'a1 graph -> 'a1 graph

  val remove_vertex : elt -> 'a1 graph -> 'a1 graph

  val remove_edge : elt -> elt -> 'a1 graph -> 'a1 graph

  val has_vertex : 'a1 graph -> elt -> bool

  val has_edge : 'a1 graph -> elt -> elt -> bool

  val weight_of : 'a1 graph -> elt -> elt -> 'a1 option

  val vertices_of : 'a1 graph -> elt list

  val neighbours_of : 'a1 graph -> elt -> elt list

  val edges_of : 'a1 graph -> (elt * elt) list

  val wedges_of : 'a1 graph -> ((elt * elt) * 'a1) list
 end

(** Persistent arrays: [set] and [push] give a new array, and leave the old
    one as it was. The indexes are [0] to [length a - 1]. [get] takes the
    value to give outside them, so that it needs no [option]. *)
module type PArraySig =
 sig
  (** An array of values of the type it is given. *)
  type 'x t

  (** The array of length 0. *)
  val empty : 'a1 t

  (** The number of values. *)
  val length : 'a1 t -> int

  (** [get a i d]: the value at [i]; [d] if [i] is not an index of [a]. *)
  val get : 'a1 t -> int -> 'a1 -> 'a1

  (** [set a i v]: [a] with [v] at [i]; [a] if [i] is not an index of it. *)
  val set : 'a1 t -> int -> 'a1 -> 'a1 t

  (** [push a v]: [a] with [v] added at the end, at index [length a]. *)
  val push : 'a1 t -> 'a1 -> 'a1 t
 end

(** A vector: what [Make] needs to store a matrix. OCaml's [Array] provides it
    as it is. It is never changed in place. *)
module type VecSig =
 sig
  (** A vector of elements of the type it is given. *)
  type 'x t

  (** The number of elements. *)
  val length : 'a1 t -> int

  (** [get v i]: the element at [i], which must be in range. *)
  val get : 'a1 t -> int -> 'a1

  (** [init n f]: the vector [f 0], ..., [f (n - 1)]. *)
  val init : int -> (int -> 'a1) -> 'a1 t

  (** The vector of the elements of a list, in order. *)
  val of_list : 'a1 list -> 'a1 t

  (** The elements, in order. *)
  val to_list : 'a1 t -> 'a1 list
 end

module type FrontierSig =
 sig
  (** A frontier of items of type [A]. *)
  type 'x t

  (** [empty ()]: a new frontier, with no items. It takes [()] so that a mutable
      frontier is made anew each time. *)
  val empty : unit -> 'a1 t

  (** [push x f]: [f], with [x] in it too. *)
  val push : 'a1 -> 'a1 t -> 'a1 t

  (** [pop f]: an item of [f], and [f] without it; [None] if [f] has no items,
      and then [f] is left as it is. *)
  val pop : 'a1 t -> ('a1 * 'a1 t) option
 end
