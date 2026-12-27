(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/laplacian/GraphLaplacian.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** The Laplacian of a graph.

    The Laplacian of a graph is the square matrix [L = D - A]. [A] is its
    adjacency matrix, with the number for the edge from the [i]th vertex to
    the [j]th at [i], [j], and [D] has the degree of each vertex on its
    diagonal: the sum of the numbers in its row of [A]. With weight 7 on
    [1 -> 2], and no weight on the other edges:
    {v
       1 --7--> 2             L       1    2    3    4
       |        |                1    8   -7   -1    0     7 + 1 leave 1
       v        v                2    0    1    0   -1
       3 -----> 4                3    0    0    1   -1
                                 4    0    0    0    0     none leave 4
    v}
    - An edge counts as its weight, or as [one] if it has none; no edge counts
      as [zero].
    - The degree of a vertex adds up the edges that leave it: in a directed
      graph, its out-degree. For the Laplacian of the in-degrees, take that of
      the transposed matrix.
    - An edge from a vertex to itself adds to its degree, and is subtracted
      again: it does not change the Laplacian.
    - The matrix of an undirected graph is symmetric, so its Laplacian is too:
      it is the usual Laplacian of the graph.

    - [Make] computes it from any matrix ([MatSig], Matrix.v), with numbers of
      any [NumSig] (Sigs.v), such as OCaml's [Int] or [Float], as a vector of
      rows ([VecSig]), such as OCaml's [Array].
    - [Laws] proves, for numbers with the laws of [LawfulNumSig]:
      [laplacian_get], what each entry of the result is; [entry_row_sum], that
      each row sums to zero; [entry_sym] and [entry_col_sum], that the
      Laplacian of a symmetric matrix is symmetric, and that its columns sum to
      zero; and [entry_graph], that each entry is [laplacian_of] the graph:
      the degree of a vertex adds up the edges to its successors
      ([out_degree]), whatever the order of the vertices.
      [laplacian_of_wequiv]: the same graph in two representations has the
      same Laplacian.
    - [DirectedLaws] and [UndirectedLaws] state these for the matrix that
      [to_matrix] makes of a graph (GraphMatrix.v, UndirectedMatrix.v). *)

(** Numbers that can be added and subtracted: what the Laplacian needs of the
    weights. A monoid, with [one] and [sub]. *)
module type NumSig =
 sig
  (** The values. *)
  type t

  (** The identity of [add]: the sum of nothing. *)
  val zero : t

  (** [add x y]: [x] and [y] combined. *)
  val add : t -> t -> t

  (** [1]. *)
  val one : t

  (** [sub x y]: [x - y]. *)
  val sub : t -> t -> t
 end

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
  val get : ('a1, 'a2) t -> int -> int -> 'a2 Matrix.cell

  (** [make vs f]: the matrix over the vertices [vs], with the cell [f u v] from
      [u] to [v]. *)
  val make : 'a1 list -> ('a1 -> 'a1 -> 'a2 Matrix.cell) -> ('a1, 'a2) t

  (** [mapi f m]: the matrix over the same vertices, with [f i j c] in place of
      each cell [c]. The weights may change type. *)
  val mapi :
    (int -> int -> 'a2 Matrix.cell -> 'a3 Matrix.cell) -> ('a1, 'a2) t ->
    ('a1, 'a3) t
 end

(** val msum_from :
    ('a1 -> 'a1 -> 'a1) -> (int -> 'a1) -> 'a1 -> int -> int -> 'a1 **)

let rec msum_from add0 f acc i k =
  (fun fO fS n -> if n=0 then fO () else fS (n-1))
    (fun _ -> acc)
    (fun k0 -> msum_from add0 f (add0 acc (f i)) (Stdlib.Int.succ i) k0)
    k

(** val msum : 'a1 -> ('a1 -> 'a1 -> 'a1) -> int -> (int -> 'a1) -> 'a1 **)

(** [msum zero add n f]: [f 0 + ... + f (n - 1)], added from the left in a
    loop; [zero] if [n = 0]. *)
let msum zero0 add0 n f =
  msum_from add0 f zero0 0 n

(** The Laplacian of a matrix [Mat] with numbers [N], into vectors [Vec]. From
    OCaml, use [Laplacian.Make], which is this with [Array] and [Matrix]. *)
module Make =
 functor (Vec:VecSig) ->
 functor (Mat:MatSig) ->
 functor (N:NumSig) ->
 struct
  (** val value : N.t Matrix.cell -> N.t **)

  (** [value c]: the number for a cell: [zero] for no edge, [one] for an edge
      that has no weight, and the weight of one that has. *)
  let value = function
  | Matrix.NoEdge -> N.zero
  | Matrix.Edge w0 -> (match w0 with
                       | Some w -> w
                       | None -> N.one)

  (** val degree : ('a1, N.t) Mat.t -> int -> N.t **)

  (** [degree m i]: the degree of the [i]th vertex: the sum of the numbers in
      its row ([msum], Algebra.v). *)
  let degree m i =
    msum N.zero N.add (Mat.size m) (fun j -> value (Mat.get m i j))

  (** val entry_of : N.t -> int -> int -> N.t -> N.t **)

  let entry_of d i j a =
    if (=) i j then N.sub d a else N.sub N.zero a

  (** val entry : ('a1, N.t) Mat.t -> int -> int -> N.t **)

  (** [entry m i j]: the entry of the Laplacian at [i], [j]: on the diagonal,
      the degree of [i] minus the number at [i], [i]; elsewhere, minus the
      number at [i], [j]. It adds up row [i] for the degree: for every entry,
      use [laplacian], which adds up each row once. *)
  let entry m i j =
    entry_of (degree m i) i j (value (Mat.get m i j))

  (** val laplacian : ('a1, N.t) Mat.t -> N.t Vec.t Vec.t **)

  (** [laplacian m]: the Laplacian of [m], as its rows: the [j]th number of
      the [i]th row is [entry m i j]. It takes time in the square of the
      number of vertices. *)
  let laplacian m =
    let n = Mat.size m in
    Vec.init n (fun i ->
      let d = degree m i in
      Vec.init n (fun j -> entry_of d i j (value (Mat.get m i j))))
 end
