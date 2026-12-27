(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/transform/GraphMatrix.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Between a graph and its matrix.

    - [Conversions] has the two functions: [to_matrix], the matrix of a graph,
      and [of_matrix], the graph of a matrix. They work for any directed graph,
      so for adjacency sets and for arc lists alike.
    - [Laws] proves that both keep the vertices, edges and weights, and that
      converting there and back gives the same graph.
    - [AdjArcMatrix] puts the three formats together: whichever way round you
      convert between adjacency sets, arc lists and matrices, you get the same
      graph.

    UndirectedMatrix.v does the same for undirected graphs.

    Each theorem has its diagram above it, drawn as in AdjArc.v: an arrow is a
    function, a dot is the graph that it gives, and [==] marks where two ways
    round meet. *)

module type DirectedSig = Sigs.DirectedSig

module type UndirectedSig = Sigs.UndirectedSig

(** A cell of the matrix: no edge, or an edge with the weight that it has, if
    it has one. *)
type 'w cell =
| NoEdge
| Edge of 'w option

module type VecSig = Sigs.VecSig

(** A matrix: what an algorithm needs of one. *)
module type MatSig =
 sig
  (** A matrix over vertices of the first type, with edge weights of the
      second. *)
  type ('x0, 'x) t

  (** The number of vertices: indexes go from [0] to [size m - 1]. *)
  val size : ('a1, 'a2) t -> int

  (** The vertices, in the order of their indexes. *)
  val vertices_of : ('a1, 'a2) t -> 'a1 list

  (** [get m i j]: the edge from the [i]th vertex to the [j]th; [NoEdge] if an
      index is too large. *)
  val get : ('a1, 'a2) t -> int -> int -> 'a2 cell

  (** [make vs f]: the matrix over the vertices [vs], with the cell [f u v] from
      [u] to [v]. *)
  val make : 'a1 list -> ('a1 -> 'a1 -> 'a2 cell) -> ('a1, 'a2) t

  (** [mapi f m]: the matrix over the same vertices, with [f i j c] in place of
      each cell [c]. The weights may change type. *)
  val mapi :
    (int -> int -> 'a2 cell -> 'a3 cell) -> ('a1, 'a2) t -> ('a1, 'a3) t
 end

(** The matrix as a vector of rows. From OCaml, use [Matrix], which is this over
    [Array] with its representation hidden. *)
module Make :
 functor (Vec:VecSig) ->
 sig
  (** The vertices by index, and the rows. *)
  type ('v, 'w) matrix = { verts : 'v Vec.t; rows : 'w cell Vec.t Vec.t }

  (** The vertices. *)
  val verts : ('a1, 'a2) matrix -> 'a1 Vec.t

  (** The cells, by source and then target. *)
  val rows : ('a1, 'a2) matrix -> 'a2 cell Vec.t Vec.t

  (** A matrix over vertices [V], with edge weights [W]. *)
  type ('x0, 'x) t = ('x0, 'x) matrix

  (** The number of vertices. *)
  val size : ('a1, 'a2) t -> int

  (** The vertices, in the order of their indexes. *)
  val vertices_of : ('a1, 'a2) t -> 'a1 list

  (** [get m i j]: the cell at [i], [j]; [NoEdge] if an index is too large. *)
  val get : ('a1, 'a2) t -> int -> int -> 'a2 cell

  (** [make vs f]: the matrix over [vs], with the cell [f u v] from [u] to
      [v]. *)
  val make : 'a1 list -> ('a1 -> 'a1 -> 'a2 cell) -> ('a1, 'a2) t

  (** [mapi f m]: [m] with [f i j c] in place of each cell [c]. *)
  val mapi :
    (int -> int -> 'a2 cell -> 'a3 cell) -> ('a1, 'a2) t -> ('a1, 'a3) t
 end

(** [index_from i vs]: each vertex of [vs] with its index, counting from [i]. *)
val index_from : int -> 'a1 list -> (int * 'a1) list

(** [entries vs get]: the edges of the matrix with the vertices [vs] and the
    cells [get i j], with their weights, row by row. *)
val entries :
  'a1 list -> (int -> int -> 'a2 cell) -> (('a1 * 'a1) * 'a2 option) list

(** The conversions between the graph [G] and the matrix [Mat]. From OCaml, use
    [Convert.Make_matrix], which is this with [Matrix] for [Mat]. *)
module Conversions :
 functor (Mat:MatSig) ->
 functor (G:DirectedSig) ->
 sig
  (** [to_matrix g]: the matrix of [g]. Index [i] is the [i]th vertex of
      [G.vertices_of g]. It looks up every pair of vertices in [g], so it is fast
      when lookups in [g] are, as with adjacency sets. *)
  val to_matrix : 'a1 G.graph -> (G.elt, 'a1) Mat.t

  (** [of_matrix m]: the graph with the vertices, edges and weights of [m]. [m]
      must not have a vertex twice; the matrix of a graph never does. *)
  val of_matrix : (G.elt, 'a1) Mat.t -> 'a1 G.graph
 end

(** [cell_equal equal c d]: whether two cells are the same, with [equal] to
    compare weights. *)
val cell_equal : ('a1 -> 'a1 -> bool) -> 'a1 cell -> 'a1 cell -> bool

(** [is_symmetric equal vs get]: whether the matrix with the vertices [vs] and
    the cells [get i j] has the same cell at [i], [j] as at [j], [i]. *)
val is_symmetric :
  ('a2 -> 'a2 -> bool) -> 'a1 list -> (int -> int -> 'a2 cell) -> bool

(** The conversions between the undirected graph [U] and the matrix [Mat]. From
    OCaml, use [Convert.Make_matrix_undirected], which is this with [Matrix]
    for [Mat]. *)
module UndirectedConversions :
 functor (Mat:MatSig) ->
 functor (U:UndirectedSig) ->
 sig
  (** [to_matrix g]: the matrix of [g], which has every edge both ways. Index
      [i] is the [i]th vertex of [U.vertices_of g]. It looks up every pair of
      vertices in [g]. *)
  val to_matrix : 'a1 U.graph -> (U.elt, 'a1) Mat.t

  (** [add_vertices vs g]: [g] with the vertices [vs]. *)
  val add_vertices : U.elt list -> 'a1 U.graph -> 'a1 U.graph

  (** [add_entries es g]: [g] with the edges [es], and their weights. *)
  val add_entries :
    ((U.elt * U.elt) * 'a1 option) list -> 'a1 U.graph -> 'a1 U.graph

  (** [of_matrix equal m]: the graph with the vertices, edges and weights of
      [m]. It is [None] if [m] is not symmetric, with [equal] to compare
      weights, or has a vertex twice: no undirected graph has that matrix. *)
  val of_matrix :
    ('a1 -> 'a1 -> bool) -> (U.elt, 'a1) Mat.t -> 'a1 U.graph option
 end
