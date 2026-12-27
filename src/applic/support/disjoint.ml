(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/support/UnionFind.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** A union-find.

    A persistent union-find, after the one in src/legacy/unionfind.ml:
    each element has an index, [0] to [n - 1], in the order it was added, and
    the node at its index in a persistent array is a root of a class, or a
    link to the index of its parent. Following the links from an element leads
    to the root of its class, its representative:
    {v
      a -> b -> d       c -> d       d (root)       e (root)
    v}
    - [add x] gives [x] the next index, and a root of its own there.
    - [find x] follows the links from [x] to its root.
    - [union x y] links the root of one class to the root of the other: union
      by rank. Each node has a rank, a bound on the height of its tree; the
      root of lower rank goes under the other, and when the ranks are equal,
      the rank of the root that stays goes up by one. The trees stay at most
      logarithmic in height.
    - Path compression: [union x y] links every element on the way from [x]
      to its root, and from [y] to its, straight to the root, so that finding
      them is faster from then on. [compress x] does the same for [x] alone.
      [find] and [same] cannot, as they give back no union-find for the
      caller to keep.
    - [union x y] stops early, giving back the union-find it was given,
      unchanged, when [x] and [y] are already in the same class, or when
      either is missing.

    The array is [A] ([PArraySig], model/Sigs.v); in OCaml, the library's
    [Parray], whose [get] and [set] take constant time on the newest version.
    The map [M] from the elements to their indexes is used once for each
    element an operation is given, not for each link it follows.

    The ranks keep the links from going round in circles: the rank goes up
    along every link. So following the links from an element meets each index
    at most once, and [find] follows them at most as many times as there are
    elements, the length of the array.

    [Laws] proves the laws of spec/UnionFind.v: each operation does to "in the
    same class" what the model does (model/UnionFind.v), for any map and array
    that keep the laws of [MapSig] and [PArraySig]. The time bounds are not
    proved.

    - [Core] is the code: the nodes and every function on them.
    - [Make] is [Core] sealed with the spec's [UnionFindOf], extracted to
      OCaml as [Disjoint.Make], over OCaml's maps and the library's
      persistent arrays: [Disjoint.Make (String) (Map.Make (String)) (Parray)].
      Its type [t] is abstract, so code outside can only build union-finds
      with the operations, which keep the invariant.
    - [Laws] proves the laws of [Core] ([LawfulUnionFindOf]), with the
      invariant [inv]: every link goes to an index of the array, of a higher
      rank, and the map and the array of elements are inverses. [invb]
      decides it, and [depth] counts the steps of [find], for tests.

    Usage, from OCaml:
    {[
      module Uf = Disjoint.Make (String) (Map.Make (String)) (Parray)

      let u = List.fold_left (fun u x -> Uf.add x u) Uf.empty
                ["a"; "b"; "c"; "d"]
      let u = Uf.union "a" "b" (Uf.union "c" "d" u)
      let _ = Uf.same "a" "b" u      (* true *)
      let _ = Uf.same "a" "c" u      (* false *)
      let _ = Uf.count u             (* 2 *)
      let _ = Uf.union "a" "b" u == u  (* true: already together *)
    ]} *)

(** val seq : int -> int -> int list **)

let rec seq start len =
  (fun fO fS n -> if n=0 then fO () else fS (n-1))
    (fun _ -> [])
    (fun len0 -> start :: (seq (Stdlib.Int.succ start) len0))
    len

module type EqSig = Sigs.EqSig

module type MapSig = Sigs.MapSig

module type PArraySig = Sigs.PArraySig

(** A union-find of elements [E], over maps [M] from them and persistent
    arrays [A]: [Core], with its type abstract. *)
module Make =
 functor (E:EqSig) ->
 functor (M:MapSig with type key = E.t) ->
 functor (A:PArraySig) ->
 struct
  (** A node: a root of a class, or a link to the index of its parent. Each
      has a rank; that of a link is the rank it had as a root, which no
      longer changes. *)
  type node =
  | Root of int
  | Link of int * int

  (** val rank_of : node -> int **)

  (** The rank of a node. *)
  let rank_of = function
  | Root r -> r
  | Link (_, r) -> r

  (** A union-find: the index of each element, the element at each index, and
      the node at each index. *)
  type uf = { index : int M.t; elts : E.t A.t; nodes : node A.t }

  (** val index : uf -> int M.t **)

  let index u =
    u.index

  (** val elts : uf -> E.t A.t **)

  let elts u =
    u.elts

  (** val nodes : uf -> node A.t **)

  let nodes u =
    u.nodes

  (** A union-find. *)
  type t = uf

  (** val empty : t **)

  (** No elements. *)
  let empty =
    { index = M.empty; elts = A.empty; nodes = A.empty }

  (** val mem : E.t -> t -> bool **)

  (** [mem x u]: whether [u] holds [x]. *)
  let mem x u =
    match M.find_opt x u.index with
    | Some _ -> true
    | None -> false

  (** val add : E.t -> t -> t **)

  (** [add x u]: [u], with [x] at the next index, a root of rank 0, if it is
      new. *)
  let add x u =
    match M.find_opt x u.index with
    | Some _ -> u
    | None ->
      { index = (M.add x (A.length u.nodes) u.index); elts =
        (A.push u.elts x); nodes = (A.push u.nodes (Root 0)) }

  (** val node_at : node A.t -> int -> node **)

  (** The node at index [i]. *)
  let node_at ns i =
    A.get ns i (Root 0)

  (** val walk : int -> node A.t -> int -> int * int **)

  (** [walk fuel ns i]: the index of the root that the links from [i] lead
      to, and its rank, following at most [fuel] of them. The proofs show
      that the fuel does not run out. *)
  let rec walk fuel ns i =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> (i, 0))
      (fun f ->
      match node_at ns i with
      | Root r -> (i, r)
      | Link (p, _) -> walk f ns p)
      fuel

  (** val root_of : node A.t -> int -> int * int **)

  (** The root of index [i], and its rank: the links from [i] are fewer than
      the indexes. *)
  let root_of ns i =
    walk (Stdlib.Int.succ (A.length ns)) ns i

  (** val find : E.t -> t -> E.t option **)

  (** [find x u]: the representative of the class of [x], its root; [None]
      if [u] has no [x]. *)
  let find x u =
    match M.find_opt x u.index with
    | Some i -> Some (A.get u.elts (fst (root_of u.nodes i)) x)
    | None -> None

  (** val same : E.t -> E.t -> t -> bool **)

  (** [same x y u]: whether [x] and [y] are both in [u], in the same class. *)
  let same x y u =
    match M.find_opt x u.index with
    | Some i ->
      (match M.find_opt y u.index with
       | Some j -> (=) (fst (root_of u.nodes i)) (fst (root_of u.nodes j))
       | None -> false)
    | None -> false

  (** val relink : int -> node A.t -> int -> int -> node A.t **)

  (** [relink fuel ns i r]: [ns], with each index on the way from [i] to its
      root [r] linked to [r] straight; those already are, and their ranks,
      stay as they are. *)
  let rec relink fuel ns i r =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> ns)
      (fun f ->
      match node_at ns i with
      | Root _ -> ns
      | Link (p, k) ->
        if (=) p r then ns else relink f (A.set ns i (Link (r, k))) p r)
      fuel

  (** val compress_from : node A.t -> int -> int -> node A.t **)

  (** Path compression: every index from [i] to its root [r], linked to it. *)
  let compress_from ns i r =
    relink (Stdlib.Int.succ (A.length ns)) ns i r

  (** val compress : E.t -> t -> t **)

  (** [compress x u]: [u], with every element on the way from [x] to its
      root linked to it straight. The classes and representatives stay the
      same. *)
  let compress x u =
    match M.find_opt x u.index with
    | Some i ->
      { index = u.index; elts = u.elts; nodes =
        (compress_from u.nodes i (fst (root_of u.nodes i))) }
    | None -> u

  (** val union : E.t -> E.t -> t -> t **)

  (** [union x y u]: [u], with the classes of [x] and [y] joined. The paths
      from [x] and [y] are compressed, then the root of lower rank is linked
      to the other, and if the ranks are equal, the root of [y] goes under
      that of [x], whose rank goes up. [u] itself if either is missing, or if
      they are in the same class already. *)
  let union x y u =
    match M.find_opt x u.index with
    | Some i ->
      (match M.find_opt y u.index with
       | Some j ->
         let ns = u.nodes in
         let (rx, kx) = root_of ns i in
         let (ry, ky) = root_of ns j in
         if (=) rx ry
         then u
         else let ns0 = compress_from (compress_from ns i rx) j ry in
              if (<=) ky kx
              then if (=) kx ky
                   then { index = u.index; elts = u.elts; nodes =
                          (A.set (A.set ns0 ry (Link (rx, ky))) rx (Root
                            (Stdlib.Int.succ kx))) }
                   else { index = u.index; elts = u.elts; nodes =
                          (A.set ns0 ry (Link (rx, ky))) }
              else { index = u.index; elts = u.elts; nodes =
                     (A.set ns0 rx (Link (ry, kx))) }
       | None -> u)
    | None -> u

  (** val elements : t -> E.t list **)

  (** The elements, each once, in the order of the map's bindings. *)
  let elements u =
    List.map fst (M.bindings u.index)

  (** val is_root_node : node -> bool **)

  (** Whether a node is a root. *)
  let is_root_node = function
  | Root _ -> true
  | Link (_, _) -> false

  (** val count : t -> int **)

  (** [count u]: the number of classes, which is the number of roots, in time
      linear in the number of elements. *)
  let count u =
    List.length
      (List.filter (fun b -> is_root_node (node_at u.nodes (snd b)))
        (M.bindings u.index))

  (** val steps : int -> node A.t -> int -> int **)

  (** [steps fuel ns i]: the number of links from [i] to its root, counting
      at most [fuel] of them. *)
  let rec steps fuel ns i =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> 0)
      (fun f ->
      match node_at ns i with
      | Root _ -> 0
      | Link (p, _) -> Stdlib.Int.succ (steps f ns p))
      fuel

  (** val depth : E.t -> t -> int **)

  (** [depth x u]: the number of links from [x] to its root; [0] if [u] has
      no [x]. *)
  let depth x u =
    match M.find_opt x u.index with
    | Some i -> steps (Stdlib.Int.succ (A.length u.nodes)) u.nodes i
    | None -> 0

  (** val invb : t -> bool **)

  (** Whether [u] keeps the invariant: the map and the array of elements are
      inverses, with as many elements as nodes, and every link goes to an
      index, of a higher rank. *)
  let invb u =
    let n = A.length u.nodes in
    (&&)
      ((&&)
        ((&&) ((=) (A.length u.elts) n)
          ((=) (List.length (M.bindings u.index)) n))
        (List.for_all (fun b ->
          (&&) ((<) (snd b) n)
            (E.equal (A.get u.elts (snd b) (fst b)) (fst b)))
          (M.bindings u.index)))
      (List.for_all (fun i ->
        match node_at u.nodes i with
        | Root _ -> true
        | Link (p, k) -> (&&) ((<) p n) ((<) k (rank_of (node_at u.nodes p))))
        (seq 0 n))
 end
