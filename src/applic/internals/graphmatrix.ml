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
module Make =
 functor (Vec:VecSig) ->
 struct
  (** The vertices by index, and the rows. *)
  type ('v, 'w) matrix = { verts : 'v Vec.t; rows : 'w cell Vec.t Vec.t }

  (** val verts : ('a1, 'a2) matrix -> 'a1 Vec.t **)

  (** The vertices. *)
  let verts m =
    m.verts

  (** val rows : ('a1, 'a2) matrix -> 'a2 cell Vec.t Vec.t **)

  (** The cells, by source and then target. *)
  let rows m =
    m.rows

  (** A matrix over vertices [V], with edge weights [W]. *)
  type ('x0, 'x) t = ('x0, 'x) matrix

  (** val size : ('a1, 'a2) t -> int **)

  (** The number of vertices. *)
  let size m =
    Vec.length m.verts

  (** val vertices_of : ('a1, 'a2) t -> 'a1 list **)

  (** The vertices, in the order of their indexes. *)
  let vertices_of m =
    Vec.to_list m.verts

  (** val get : ('a1, 'a2) t -> int -> int -> 'a2 cell **)

  (** [get m i j]: the cell at [i], [j]; [NoEdge] if an index is too large. *)
  let get m i j =
    if (<) i (size m)
    then if (<) j (size m)
         then if (<) i (Vec.length m.rows)
              then let row = Vec.get m.rows i in
                   if (<) j (Vec.length row) then Vec.get row j else NoEdge
              else NoEdge
         else NoEdge
    else NoEdge

  (** val make : 'a1 list -> ('a1 -> 'a1 -> 'a2 cell) -> ('a1, 'a2) t **)

  (** [make vs f]: the matrix over [vs], with the cell [f u v] from [u] to
      [v]. *)
  let make vs f =
    { verts = (Vec.of_list vs); rows =
      (Vec.of_list (List.map (fun u -> Vec.of_list (List.map (f u) vs)) vs)) }

  (** val mapi :
      (int -> int -> 'a2 cell -> 'a3 cell) -> ('a1, 'a2) t -> ('a1, 'a3) t **)

  (** [mapi f m]: [m] with [f i j c] in place of each cell [c]. *)
  let mapi f m =
    { verts = m.verts; rows =
      (Vec.init (size m) (fun i ->
        Vec.init (size m) (fun j -> f i j (get m i j)))) }
 end

(** val index_from : int -> 'a1 list -> (int * 'a1) list **)

(** [index_from i vs]: each vertex of [vs] with its index, counting from [i]. *)
let rec index_from i = function
| [] -> []
| v :: vs0 -> (i, v) :: (index_from (Stdlib.Int.succ i) vs0)

(** val entries :
    'a1 list -> (int -> int -> 'a2 cell) -> (('a1 * 'a1) * 'a2 option) list **)

(** [entries vs get]: the edges of the matrix with the vertices [vs] and the
    cells [get i j], with their weights, row by row. *)
let entries vs get0 =
  let ivs = index_from 0 vs in
  List.concat_map (fun iu ->
    List.concat_map (fun jv ->
      match get0 (fst iu) (fst jv) with
      | NoEdge -> []
      | Edge ow -> (((snd iu), (snd jv)), ow) :: []) ivs)
    ivs

(** The conversions between the graph [G] and the matrix [Mat]. From OCaml, use
    [Convert.Make_matrix], which is this with [Matrix] for [Mat]. *)
module Conversions =
 functor (Mat:MatSig) ->
 functor (G:DirectedSig) ->
 struct
  (** val to_matrix : 'a1 G.graph -> (G.elt, 'a1) Mat.t **)

  (** [to_matrix g]: the matrix of [g]. Index [i] is the [i]th vertex of
      [G.vertices_of g]. It looks up every pair of vertices in [g], so it is fast
      when lookups in [g] are, as with adjacency sets. *)
  let to_matrix g =
    Mat.make (G.vertices_of g) (fun u v ->
      if G.has_edge g u v then Edge (G.weight_of g u v) else NoEdge)

  (** val of_matrix : (G.elt, 'a1) Mat.t -> 'a1 G.graph **)

  (** [of_matrix m]: the graph with the vertices, edges and weights of [m]. [m]
      must not have a vertex twice; the matrix of a graph never does. *)
  let of_matrix m =
    (fun f l a -> List.fold_left  f a l) (fun r e ->
      let (p, o) = e in
      let (u, v) = p in
      (match o with
       | Some w -> G.add_weight w u v r
       | None -> G.add_edge u v r))
      (entries (Mat.vertices_of m) (Mat.get m))
      ((fun f l a -> List.fold_left  f a l) (fun r v -> G.add_vertex v r)
        (Mat.vertices_of m) G.empty)
 end

(** val cell_equal : ('a1 -> 'a1 -> bool) -> 'a1 cell -> 'a1 cell -> bool **)

(** [cell_equal equal c d]: whether two cells are the same, with [equal] to
    compare weights. *)
let cell_equal equal c d =
  match c with
  | NoEdge -> (match d with
               | NoEdge -> true
               | Edge _ -> false)
  | Edge w ->
    (match w with
     | Some x ->
       (match d with
        | NoEdge -> false
        | Edge w0 -> (match w0 with
                      | Some y -> equal x y
                      | None -> false))
     | None ->
       (match d with
        | NoEdge -> false
        | Edge w0 -> (match w0 with
                      | Some _ -> false
                      | None -> true)))

(** val is_symmetric :
    ('a2 -> 'a2 -> bool) -> 'a1 list -> (int -> int -> 'a2 cell) -> bool **)

(** [is_symmetric equal vs get]: whether the matrix with the vertices [vs] and
    the cells [get i j] has the same cell at [i], [j] as at [j], [i]. *)
let is_symmetric equal vs get0 =
  let ivs = index_from 0 vs in
  List.for_all (fun iu ->
    List.for_all (fun jv ->
      cell_equal equal (get0 (fst iu) (fst jv)) (get0 (fst jv) (fst iu))) ivs)
    ivs

(** The conversions between the undirected graph [U] and the matrix [Mat]. From
    OCaml, use [Convert.Make_matrix_undirected], which is this with [Matrix]
    for [Mat]. *)
module UndirectedConversions =
 functor (Mat:MatSig) ->
 functor (U:UndirectedSig) ->
 struct
  (** val to_matrix : 'a1 U.graph -> (U.elt, 'a1) Mat.t **)

  (** [to_matrix g]: the matrix of [g], which has every edge both ways. Index
      [i] is the [i]th vertex of [U.vertices_of g]. It looks up every pair of
      vertices in [g]. *)
  let to_matrix g =
    Mat.make (U.vertices_of g) (fun u v ->
      if U.has_edge g u v then Edge (U.weight_of g u v) else NoEdge)

  (** val add_vertices : U.elt list -> 'a1 U.graph -> 'a1 U.graph **)

  (** [add_vertices vs g]: [g] with the vertices [vs]. *)
  let add_vertices vs g =
    (fun f l a -> List.fold_left  f a l) (fun g0 v -> U.add_vertex v g0) vs g

  (** val add_entries :
      ((U.elt * U.elt) * 'a1 option) list -> 'a1 U.graph -> 'a1 U.graph **)

  (** [add_entries es g]: [g] with the edges [es], and their weights. *)
  let add_entries es g =
    (fun f l a -> List.fold_left  f a l) (fun g0 e ->
      match snd e with
      | Some w -> U.add_weight w (fst (fst e)) (snd (fst e)) g0
      | None -> U.add_edge (fst (fst e)) (snd (fst e)) g0) es g

  (** val of_matrix :
      ('a1 -> 'a1 -> bool) -> (U.elt, 'a1) Mat.t -> 'a1 U.graph option **)

  (** [of_matrix equal m]: the graph with the vertices, edges and weights of
      [m]. It is [None] if [m] is not symmetric, with [equal] to compare
      weights, or has a vertex twice: no undirected graph has that matrix. *)
  let of_matrix equal m =
    let vs = Mat.vertices_of m in
    if is_symmetric equal vs (Mat.get m)
    then let g = add_vertices vs U.empty in
         if (<) (List.length (U.vertices_of g)) (Mat.size m)
         then None
         else Some (add_entries (entries vs (Mat.get m)) g)
    else None
 end
