(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/span/Edges.v, Kruskal.v, Prim.v, DynForest.v, LinkCut.v and
   OnlineSpanning.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Prim's algorithm: a minimum spanning tree.

    Prim's algorithm grows one tree from a start vertex. At each step it adds
    the lightest edge from the tree to a vertex not in it yet, until no edge
    leaves the tree. A heap holds the edges from the tree, and a set the
    vertices in it. An edge in the heap whose end has come into the tree
    since it went in is passed over when it comes out.

    - [Prim] is the algorithm, extracted to OCaml. It is a functor over the
      weights ([LawfulWeightSig], model/Sigs.v), an equality on the vertices,
      a set of them ([SetSig]), the edges ordered by weight ([EdgeOrderSig],
      Edges.v) and a heap of them ([LawfulPQueueOf], spec/FibHeap.v), and the
      view of a graph with its weights ([WeightedViewSig], View.v). So the set
      and the heap can be any that keep their laws.
    - [PrimLaws] proves it, for every undirected graph [g] that keeps the
      laws of its view, and every vertex [s] of [g] ([prim_msf]): [prim g s]
      is a minimum spanning forest of the edges of [g] that [s] can reach
      ([component], Forest.v): when every edge has a weight, those that
      leave a vertex [reachable] from [s] ([component_reachable]). It is a
      tree: it joins [s] to every vertex that
      the edges of [g] join it to, and to no other ([prim_conn]). If [g] is
      connected, it is a minimum spanning tree of [g]
      ([prim_msf_connected]). [prim_missing]: from a vertex that [g] does
      not have, it is empty.

    The graph must be undirected: [G.kind = TwoWay]. Prim's algorithm only
    follows the edges out of its tree, and on a directed graph, an edge into
    the tree may be lighter: then what it finds may not be minimum, nor join
    all that the edges do. Kruskal's algorithm (Kruskal.v) has no such
    limit.

    How it is proved: each edge that Prim's algorithm adds is the lightest
    across the cut around its tree, so the cut property ([cut_property],
    Forest.v) allows it. In an undirected graph, every edge across the cut
    is there both ways, and the way out of the tree is in the heap. When no
    edge leaves the tree, the tree holds every vertex that [s] can reach.

    The number of steps is at most the number of vertices, as each adds one
    to the tree: [fuel] is their list, and is never used up. *)

(** val pred : int -> int **)

let pred = fun n -> Stdlib.max 0 (n-1)

(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
 end

module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type PArraySig = Sigs.PArraySig

module type WeightSig = Sigs.WeightSig

(** [WeightSig] with the laws of a commutative monoid and of the order. OCaml's
    [Int] keeps them as long as no sum overflows: past [max_int], a sum wraps
    around, and is no longer more than its parts. *)
module type LawfulWeightSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool
 end

module type UndirectedSig = Sigs.UndirectedSig

module type WeightedViewSig = Sigs.WeightedViewSig

(** Edges ordered by their weights, lightest first, as the elements of a heap
    (spec/FibHeap.v). Two edges are equal when their ends and weights are.
    The heap that Kruskal's and Prim's algorithms take is made from it, such
    as [support.FibHeap.Laws (EdgeOrder NatWeight NatEq)] in ListImpl.v. *)
module EdgeOrder =
 functor (W:LawfulWeightSig) ->
 functor (V:EqSig) ->
 struct
  type t = (V.t * V.t) * W.t

  (** val leb : t -> t -> bool **)

  let leb x y =
    W.leb (snd x) (snd y)

  (** val equal : t -> t -> bool **)

  let equal x y =
    (&&)
      ((&&) (V.equal (fst (fst x)) (fst (fst y)))
        (V.equal (snd (fst x)) (snd (fst y))))
      ((&&) (W.leb (snd x) (snd y)) (W.leb (snd y) (snd x)))
 end

(** Kruskal's algorithm over the graphs of [G], with weights [W], vertices
    [V], the union-find [U] and a heap [H] of the edges ordered by [E]. For
    example, as ListImpl.v does:
    {v
    Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
    Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
    Module NatKruskal  := Kruskal.KruskalLaws NatWeight NatEq NatUnionFind
                            NatEdge NatEdgeHeap NatView.
    v}
    [KruskalLaws] takes the same arguments, with their laws, and has the
    proofs too; [Kruskal] has the code only. *)
module Kruskal =
 functor (W:LawfulWeightSig) ->
 functor (V:EqSig) ->
 functor (U:sig
  type t

  val empty : t

  val add : V.t -> t -> t

  val mem : V.t -> t -> bool

  val find : V.t -> t -> V.t option

  val union : V.t -> V.t -> t -> t

  val same : V.t -> V.t -> t -> bool

  val compress : V.t -> t -> t

  val elements : t -> V.t list

  val count : t -> int

  val depth : V.t -> t -> int

  val invb : t -> bool
 end) ->
 functor (E:sig
  type t = (V.t * V.t) * W.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : E.t -> t -> t

  val find_min : t -> E.t option

  val delete_min : t -> (E.t * t) option

  val elements : t -> E.t list
 end) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 struct
  (** An edge [(u, v, w)], from [u] to [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** val wedges_of : W.t G.graph -> edge list **)

  (** The weighted edges of [g]: each edge [(u, v, w)] that has a weight [w].
      An undirected graph has each edge both ways, [(u, v, w)] and
      [(v, u, w)]. *)
  let wedges_of g =
    List.concat_map (fun u ->
      List.concat_map (fun v ->
        match G.weight_of g u v with
        | Some w -> ((u, v), w) :: []
        | None -> []) (G.succs_of g u))
      (G.vertices_of g)

  (** val cost : edge list -> W.t **)

  (** The cost of a list of edges: the sum of their weights. *)
  let cost es =
    (fun f a l -> List.fold_right f l a) (fun e acc -> W.add (snd e) acc)
      W.zero es

  (** val singletons : V.t list -> U.t **)

  (** [singletons vs]: a union-find with each of [vs] in a class of its own:
      the forest with no edges. *)
  let singletons vs =
    (fun f l a -> List.fold_left  f a l) (fun u v -> U.add v u) vs U.empty

  (** val choose : int -> H.t -> U.t -> edge list -> edge list **)

  (** [choose n h u acc]: go on with the edges of [h], lightest first. [u]
      has the trees of the forest so far, whose edges are [acc], the last one
      first. An edge between two trees is added, and joins them; one inside a
      tree is passed over. [n] is the number of edges in [h]. *)
  let rec choose n h u acc =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> acc)
      (fun n0 ->
      match H.delete_min h with
      | Some p ->
        let (e, h0) = p in
        if U.same (fst (fst e)) (snd (fst e)) u
        then choose n0 h0 u acc
        else choose n0 h0 (U.union (fst (fst e)) (snd (fst e)) u) (e :: acc)
      | None -> acc)
      n

  (** val kruskal_edges : V.t list -> edge list -> edge list **)

  (** [kruskal_edges vs es]: a minimum spanning forest of the edges [es],
      whose ends are among the vertices [vs], in the order in which they were
      chosen, the lightest first. [kruskal] runs it on the edges of a graph,
      and the online forest (OnlineSpanning.v) when it rebuilds. *)
  let kruskal_edges vs es =
    List.rev
      (choose (List.length es)
        ((fun f l a -> List.fold_left  f a l) (fun h e -> H.insert e h) es
          H.empty)
        (singletons vs) [])

  (** val kruskal : W.t G.graph -> edge list **)

  (** [kruskal g]: a minimum spanning forest of [g], as its edges [(u, v, w)],
      in the order in which they were chosen, the lightest first. Each is an
      edge [u -> v] of [g] of weight [w]. *)
  let kruskal g =
    kruskal_edges (G.vertices_of g) (wedges_of g)
 end

(** Prim's algorithm over the graphs of [G], with weights [W], vertices [V],
    a set [S] of them, and a heap [H] of the edges ordered by [E]. For
    example, as ListImpl.v does, over an undirected view:
    {v
    Module NatEdge     := Edges.EdgeOrder NatWeight NatEq.
    Module NatEdgeHeap := support.FibHeap.Laws NatEdge.
    Module NatPrim     := Prim.PrimLaws NatWeight NatEq NatSet
                            NatEdge NatEdgeHeap NatUndirectedView.
    v}
    [PrimLaws] takes the same arguments, with their laws, and has the proofs
    too; [Prim] has the code only. *)
module Prim =
 functor (W:LawfulWeightSig) ->
 functor (V:EqSig) ->
 functor (S:SetSig with type elt = V.t) ->
 functor (E:sig
  type t = (V.t * V.t) * W.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : E.t -> t -> t

  val find_min : t -> E.t option

  val delete_min : t -> (E.t * t) option

  val elements : t -> E.t list
 end) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 struct
  (** An edge [(u, v, w)], from [u] to [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** val wedges_of : W.t G.graph -> edge list **)

  (** The weighted edges of [g]: each edge [(u, v, w)] that has a weight [w].
      An undirected graph has each edge both ways, [(u, v, w)] and
      [(v, u, w)]. *)
  let wedges_of g =
    List.concat_map (fun u ->
      List.concat_map (fun v ->
        match G.weight_of g u v with
        | Some w -> ((u, v), w) :: []
        | None -> []) (G.succs_of g u))
      (G.vertices_of g)

  (** val cost : edge list -> W.t **)

  (** The cost of a list of edges: the sum of their weights. *)
  let cost es =
    (fun f a l -> List.fold_right f l a) (fun e acc -> W.add (snd e) acc)
      W.zero es

  (** val push : W.t G.graph -> V.t -> S.t -> H.t -> int -> H.t * int **)

  (** [push g v seen h n]: [h], with each edge of [g] from [v] to a vertex
      that is not in [seen], and has a weight. [n] is the number of edges in
      [h], and the second result is the number in the new heap. *)
  let push g v seen h n =
    (fun f l a -> List.fold_left  f a l) (fun hn x ->
      if S.mem x seen
      then hn
      else (match G.weight_of g v x with
            | Some w ->
              ((H.insert ((v, x), w) (fst hn)), (Stdlib.Int.succ (snd hn)))
            | None -> hn))
      (G.succs_of g v) (h, n)

  (** val next : int -> H.t -> S.t -> ((edge * H.t) * int) option **)

  (** [next n h seen]: the lightest edge of [h] to a vertex not in [seen], if
      there is one, and what is left of [h]. The lighter ones, to vertices in
      [seen], are dropped. [n] is the number of edges in [h], and the last
      result is the number left. *)
  let rec next n h seen =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> None)
      (fun n0 ->
      match H.delete_min h with
      | Some p ->
        let (e, h0) = p in
        if S.mem (snd (fst e)) seen
        then next n0 h0 seen
        else Some ((e, h0), n0)
      | None -> None)
      n

  (** val grow :
      W.t G.graph -> V.t list -> H.t -> int -> S.t -> edge list -> edge list **)

  (** [grow g fuel h n seen acc]: go on growing the tree whose vertices are
      [seen], and whose edges are [acc], the last one first. [h] has the
      edges from the tree, [n] of them. [fuel] is a list at least as long as
      the number of vertices still to be added: its elements are not used,
      only its length, to show that it ends. *)
  let rec grow g fuel h n seen acc =
    match fuel with
    | [] -> acc
    | _ :: fuel0 ->
      (match next n h seen with
       | Some p ->
         let (p0, n0) = p in
         let (e, h0) = p0 in
         let v = snd (fst e) in
         let seen0 = S.add v seen in
         let hn = push g v seen0 h0 n0 in
         grow g fuel0 (fst hn) (snd hn) seen0 (e :: acc)
       | None -> acc)

  (** val prim : W.t G.graph -> V.t -> edge list **)

  (** [prim g s]: a minimum spanning tree of the part of [g] around [s], as
      its edges [(u, v, w)], in the order in which they were added. Each is an
      edge [u -> v] of [g] of weight [w], [u] being in the tree before it, and
      [v] the vertex it adds. Empty if [s] is not a vertex of [g]. [g] must be
      undirected. *)
  let prim g s =
    if List.exists (V.equal s) (G.vertices_of g)
    then let seen = S.add s S.empty in
         let hn = push g s seen H.empty 0 in
         List.rev (grow g (G.vertices_of g) (fst hn) (snd hn) seen [])
    else []
 end

module AdjForest =
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 struct
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** For each vertex [x], the edges at it, each with its other end; the
      number of edges; and the edges. *)
  type forest_adj = { adj : (V.t * edge) list M.t; size : int;
                      elist : edge list }

  (** val adj : forest_adj -> (V.t * edge) list M.t **)

  let adj f =
    f.adj

  (** val size : forest_adj -> int **)

  let size f =
    f.size

  (** val elist : forest_adj -> edge list **)

  let elist f =
    f.elist

  type t = forest_adj

  (** val empty : t **)

  let empty =
    { adj = M.empty; size = 0; elist = [] }

  (** val adj_of : (V.t * edge) list M.t -> V.t -> (V.t * edge) list **)

  let adj_of m x =
    match M.find_opt x m with
    | Some l -> l
    | None -> []

  (** val link : edge -> t -> t **)

  (** [link e f]: [e] at both of its ends. *)
  let link e f =
    let a = fst (fst e) in
    let b = snd (fst e) in
    let m1 = M.add a ((b, e) :: (adj_of f.adj a)) f.adj in
    { adj = (M.add b ((a, e) :: (adj_of m1 b)) m1); size = (Stdlib.Int.succ
    f.size); elist = (e :: f.elist) }

  (** val same : edge -> edge -> bool **)

  let same e e' =
    (&&)
      ((&&)
        ((&&) (V.equal (fst (fst e)) (fst (fst e')))
          (V.equal (snd (fst e)) (snd (fst e'))))
        (W.leb (snd e) (snd e')))
      (W.leb (snd e') (snd e))

  (** val drop : edge -> (V.t * edge) list -> (V.t * edge) list **)

  let drop e l =
    List.filter (fun ze -> Bool.not (same (snd ze) e)) l

  (** val cut : edge -> t -> t **)

  (** [cut e f]: [e] taken out at both of its ends. *)
  let cut e f =
    let a = fst (fst e) in
    let b = snd (fst e) in
    let m1 = M.add a (drop e (adj_of f.adj a)) f.adj in
    { adj = (M.add b (drop e (adj_of m1 b)) m1); size = (pred f.size);
    elist = (List.filter (fun x -> Bool.not (same x e)) f.elist) }

  (** val seen_in : unit M.t -> V.t -> bool **)

  let seen_in s x =
    match M.find_opt x s with
    | Some _ -> true
    | None -> false

  (** val first : ('a1 -> 'a2 option) -> 'a1 list -> 'a2 option **)

  let rec first h = function
  | [] -> None
  | a :: l' -> (match h a with
                | Some b -> Some b
                | None -> first h l')

  (** val search : t -> int -> unit M.t -> V.t -> V.t -> edge list option **)

  (** [search f fuel s x y]: a path from [x] to [y], through none of the
      vertices [s]: depth first, from each edge at [x] to a vertex not in
      [s], with [x] added to [s]. *)
  let rec search f fuel s x y =
    if V.equal x y
    then Some []
    else ((fun fO fS n -> if n=0 then fO () else fS (n-1))
            (fun _ -> None)
            (fun k ->
            let s' = M.add x () s in
            first (fun ze ->
              if seen_in s' (fst ze)
              then None
              else (match search f k s' (fst ze) y with
                    | Some p -> Some ((snd ze) :: p)
                    | None -> None))
              (adj_of f.adj x))
            fuel)

  (** val heaviest : edge list -> edge option **)

  (** The heaviest edge of a list. *)
  let rec heaviest = function
  | [] -> None
  | e :: p' ->
    (match heaviest p' with
     | Some m -> if W.leb (snd e) (snd m) then Some m else Some e
     | None -> Some e)

  (** val path_max : V.t -> V.t -> t -> edge option * t **)

  (** [path_max u v f]: the heaviest edge on the path that [search] finds,
      with one more step than there are edges. *)
  let path_max u v f =
    ((match search f (Stdlib.Int.succ f.size) M.empty u v with
      | Some p -> heaviest p
      | None -> None), f)

  (** val edges : t -> edge list **)

  let edges f =
    f.elist

  (** val touches : V.t -> t -> bool **)

  let touches v f =
    match adj_of f.adj v with
    | [] -> false
    | _ :: _ -> true

  (** val joins : V.t -> V.t -> t -> bool **)

  let joins u v f =
    List.exists (fun ze -> V.equal (fst ze) v) (adj_of f.adj u)
 end

module LinkCut =
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 functor (A:PArraySig) ->
 struct
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** A node: its parent in its splay tree, or the parent of its path if it
      is the root of one; its children; whether its subtree is to be turned
      round; its edge, for the node of an edge; and the heaviest edge of its
      subtree. *)
  type node = { par : int option; lc : int option; rc : int option;
                rev : bool; key : edge option; agg : edge option }

  (** val par : node -> int option **)

  let par n =
    n.par

  (** val lc : node -> int option **)

  let lc n =
    n.lc

  (** val rc : node -> int option **)

  let rc n =
    n.rc

  (** val rev : node -> bool **)

  let rev n =
    n.rev

  (** val key : node -> edge option **)

  let key n =
    n.key

  (** val agg : node -> edge option **)

  let agg n =
    n.agg

  (** val blank : node **)

  let blank =
    { par = None; lc = None; rc = None; rev = false; key = None; agg = None }

  (** The nodes, in a persistent array; the index of the node of each
      vertex; of each edge, by its ends, both ways; and the indexes of
      the nodes of edges that were cut, to use again. *)
  type lct = { nodes : node A.t; verts : int M.t; eidx : int M.t M.t;
               free : int list }

  (** val nodes : lct -> node A.t **)

  let nodes l =
    l.nodes

  (** val verts : lct -> int M.t **)

  let verts l =
    l.verts

  (** val eidx : lct -> int M.t M.t **)

  let eidx l =
    l.eidx

  (** val free : lct -> int list **)

  let free l =
    l.free

  type t = lct

  (** val empty : t **)

  let empty =
    { nodes = A.empty; verts = M.empty; eidx = M.empty; free = [] }

  (** val rd : node A.t -> int -> node **)

  let rd a i =
    A.get a i blank

  (** val set_par : node -> int option -> node **)

  let set_par n p =
    { par = p; lc = n.lc; rc = n.rc; rev = n.rev; key = n.key; agg = n.agg }

  (** val set_lc : node -> int option -> node **)

  let set_lc n c =
    { par = n.par; lc = c; rc = n.rc; rev = n.rev; key = n.key; agg = n.agg }

  (** val set_rc : node -> int option -> node **)

  let set_rc n c =
    { par = n.par; lc = n.lc; rc = c; rev = n.rev; key = n.key; agg = n.agg }

  (** val set_rev : node -> bool -> node **)

  let set_rev n b =
    { par = n.par; lc = n.lc; rc = n.rc; rev = b; key = n.key; agg = n.agg }

  (** val set_agg : node -> edge option -> node **)

  let set_agg n g =
    { par = n.par; lc = n.lc; rc = n.rc; rev = n.rev; key = n.key; agg = g }

  (** val child : node -> bool -> int option **)

  let child n = function
  | true -> n.rc
  | false -> n.lc

  (** val set_child : node -> bool -> int option -> node **)

  let set_child n d c =
    if d then set_rc n c else set_lc n c

  (** val heavier : edge option -> edge option -> edge option **)

  (** The heavier of two edges, if any. *)
  let heavier o1 o2 =
    match o1 with
    | Some e1 ->
      (match o2 with
       | Some e2 -> if W.leb (snd e1) (snd e2) then o2 else o1
       | None -> o1)
    | None -> o2

  (** val agg_at : node A.t -> int option -> edge option **)

  let agg_at a = function
  | Some c0 -> (rd a c0).agg
  | None -> None

  (** val pull : node A.t -> int -> node A.t **)

  (** [pull a x]: the heaviest edge of the subtree of [x], again. *)
  let pull a x =
    let n = rd a x in
    A.set a x
      (set_agg n (heavier (agg_at a n.lc) (heavier n.key (agg_at a n.rc))))

  (** val flip : node A.t -> int option -> node A.t **)

  (** [flip a c]: the subtree of [c] to be turned round, or not any more. *)
  let flip a = function
  | Some c0 -> let n = rd a c0 in A.set a c0 (set_rev n (Bool.not n.rev))
  | None -> a

  (** val push : node A.t -> int -> node A.t **)

  (** [push a x]: if the subtree of [x] is to be turned round, its children
      change sides, and their subtrees are to be turned round. *)
  let push a x =
    let n = rd a x in
    if n.rev
    then flip
           (flip
             (A.set a x { par = n.par; lc = n.rc; rc = n.lc; rev = false;
               key = n.key; agg = n.agg })
             n.lc)
           n.rc
    else a

  (** val is_child : int option -> int -> bool **)

  let is_child c x =
    match c with
    | Some y -> (=) y x
    | None -> false

  (** val is_root : node A.t -> int -> bool **)

  (** [is_root a x]: whether [x] is the root of its splay tree: no parent,
      or one of which it is not a child, the parent of its path. *)
  let is_root a x =
    match (rd a x).par with
    | Some y ->
      let m = rd a y in Bool.not ((||) (is_child m.lc x) (is_child m.rc x))
    | None -> true

  (** val rotate : node A.t -> int -> node A.t **)

  (** [rotate a x]: [x] in the place of its parent [y], which becomes its
      child, on the other side: the nodes stay in the same order. [x] and
      [y] are not to be turned round. *)
  let rotate a x =
    match (rd a x).par with
    | Some y ->
      let ny = rd a y in
      let d = is_child ny.rc x in
      let z = ny.par in
      let b = child (rd a x) (Bool.not d) in
      let a0 = A.set a y (set_child (set_par ny (Some x)) d b) in
      let a1 =
        match b with
        | Some b0 -> A.set a0 b0 (set_par (rd a0 b0) (Some y))
        | None -> a0
      in
      let a2 =
        A.set a1 x (set_child (set_par (rd a1 x) z) (Bool.not d) (Some y))
      in
      let a3 =
        match z with
        | Some z0 ->
          let nz = rd a2 z0 in
          if is_child nz.lc y
          then A.set a2 z0 (set_lc nz (Some x))
          else if is_child nz.rc y
               then A.set a2 z0 (set_rc nz (Some x))
               else a2
        | None -> a2
      in
      pull (pull a3 y) x
    | None -> a

  (** val splay_loop : node A.t -> int -> int -> node A.t **)

  (** [splay_loop a x fuel]: [x] up to the root of its splay tree, two
      levels at a time: if [x] and its parent are on the same side, the
      parent goes up first (zig-zig); else [x] goes up twice (zig-zag). *)
  let rec splay_loop a x fuel =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> a)
      (fun k ->
      if is_root a x
      then a
      else (match (rd a x).par with
            | Some y ->
              if is_root a y
              then splay_loop (rotate (push (push a y) x) x) x k
              else (match (rd a y).par with
                    | Some z ->
                      let a0 = push (push (push a z) y) x in
                      let same0 =
                        eqb (is_child (rd a0 y).rc x)
                          (is_child (rd a0 z).rc y)
                      in
                      splay_loop
                        (if same0
                         then rotate (rotate a0 y) x
                         else rotate (rotate a0 x) x)
                        x k
                    | None -> a)
            | None -> a))
      fuel

  (** val splay : node A.t -> int -> node A.t **)

  (** [splay a x]: [x] at the root of its splay tree, not to be turned
      round. *)
  let splay a x =
    push (splay_loop a x (A.length a)) x

  (** val access_loop : node A.t -> int -> int option -> int -> node A.t **)

  let rec access_loop a x last fuel =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> a)
      (fun k ->
      let a0 = splay a x in
      let a1 = pull (A.set a0 x (set_rc (rd a0 x) last)) x in
      (match (rd a1 x).par with
       | Some w -> access_loop a1 w (Some x) k
       | None -> a1))
      fuel

  (** val access : node A.t -> int -> node A.t **)

  (** [access a v]: the path from the root of the tree of [v] to [v], in
      one splay tree, with [v] at its root. *)
  let access a v =
    splay (access_loop a v None (A.length a)) v

  (** val evert : node A.t -> int -> node A.t **)

  (** [evert a v]: [v] the root of its tree: the path to it turned round. *)
  let evert a v =
    flip (access a v) (Some v)

  (** val leftmost : node A.t -> int -> int -> int * node A.t **)

  let rec leftmost a x fuel =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> (x, a))
      (fun k ->
      let a0 = push a x in
      (match (rd a0 x).lc with
       | Some c -> leftmost a0 c k
       | None -> (x, a0)))
      fuel

  (** val find_root : node A.t -> int -> int * node A.t **)

  (** [find_root a v]: the root of the tree of [v], at the root of its
      splay tree. *)
  let find_root a v =
    let a0 = access a v in
    let r = leftmost a0 v (A.length a0) in ((fst r), (splay (snd r) (fst r)))

  (** val hang : node A.t -> int -> int -> node A.t **)

  (** [hang a x y]: the tree of [x] hung from [y], in another tree. *)
  let hang a x y =
    let a0 = evert a x in A.set a0 x (set_par (rd a0 x) (Some y))

  (** val unhang : node A.t -> int -> int -> node A.t **)

  (** [unhang a u v]: the link between [u] and [v] taken out. *)
  let unhang a u v =
    let a0 = access (evert a u) v in
    let n = rd a0 v in
    let a1 = pull (A.set a0 v (set_lc n None)) v in
    (match n.lc with
     | Some c -> A.set a1 c (set_par (rd a1 c) None)
     | None -> a1)

  (** val vertex : V.t -> t -> int * t **)

  (** [vertex x f]: the node of [x], a new one if [x] has none. *)
  let vertex x f =
    match M.find_opt x f.verts with
    | Some i -> (i, f)
    | None ->
      let i = A.length f.nodes in
      (i, { nodes = (A.push f.nodes blank); verts = (M.add x i f.verts);
      eidx = f.eidx; free = f.free })

  (** val edge_node : edge -> t -> int * t **)

  (** [edge_node e f]: a node for [e], one that was freed if any. *)
  let edge_node e f =
    let n = { par = None; lc = None; rc = None; rev = false; key = (Some e);
      agg = (Some e) }
    in
    (match f.free with
     | [] ->
       ((A.length f.nodes), { nodes = (A.push f.nodes n); verts = f.verts;
         eidx = f.eidx; free = [] })
     | i :: fr ->
       (i, { nodes = (A.set f.nodes i n); verts = f.verts; eidx = f.eidx;
         free = fr }))

  (** val inner : int M.t M.t -> V.t -> int M.t **)

  let inner m x =
    match M.find_opt x m with
    | Some m' -> m'
    | None -> M.empty

  (** val put : V.t -> V.t -> int -> int M.t M.t -> int M.t M.t **)

  let put x y i m =
    M.add x (M.add y i (inner m x)) m

  (** val unput : V.t -> V.t -> int M.t M.t -> int M.t M.t **)

  let unput x y m =
    M.add x (M.remove y (inner m x)) m

  (** val link : edge -> t -> t **)

  (** [link e f]: [f] with the edge [e], whose ends it does not join: a
      node for [e], hung from one end, and the tree of the other end hung
      from it. *)
  let link e f =
    let a = fst (fst e) in
    let b = snd (fst e) in
    let (ia, f0) = vertex a f in
    let (ib, f1) = vertex b f0 in
    let (ix, f2) = edge_node e f1 in
    let arr = hang (hang f2.nodes ix ib) ia ix in
    { nodes = arr; verts = f2.verts; eidx =
    (put a b ix (put b a ix f2.eidx)); free = f2.free }

  (** val cut : edge -> t -> t **)

  (** [cut e f]: [f] without its edge [e]: the node of [e] taken out of
      its tree, and freed. *)
  let cut e f =
    let a = fst (fst e) in
    let b = snd (fst e) in
    (match M.find_opt a f.verts with
     | Some ia ->
       (match M.find_opt b f.verts with
        | Some ib ->
          (match M.find_opt b (inner f.eidx a) with
           | Some ix ->
             let arr = A.set (unhang (unhang f.nodes ia ix) ix ib) ix blank in
             { nodes = arr; verts = f.verts; eidx =
             (unput a b (unput b a f.eidx)); free = (ix :: f.free) }
           | None -> f)
        | None -> f)
     | None -> f)

  (** val path_max : V.t -> V.t -> t -> edge option * t **)

  (** [path_max u v f]: [u] made the root of its tree; if it is the root of
      the tree of [v], the path from [u] to [v] is in one splay tree, whose
      root knows its heaviest edge. *)
  let path_max u v f =
    if V.equal u v
    then (None, f)
    else (match M.find_opt u f.verts with
          | Some iu ->
            (match M.find_opt v f.verts with
             | Some iv ->
               let a = evert f.nodes iu in
               let r = find_root a iv in
               ((if (=) (fst r) iu then (rd (snd r) iu).agg else None),
               { nodes = (snd r); verts = f.verts; eidx = f.eidx; free =
               f.free })
             | None -> (None, f))
          | None -> (None, f))

  (** val collect : node A.t -> int -> edge list -> edge list **)

  let rec collect a i acc =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> acc)
      (fun k ->
      collect a k (match (rd a k).key with
                   | Some e -> e :: acc
                   | None -> acc))
      i

  (** val edges : t -> edge list **)

  (** The edges: those of the nodes. *)
  let edges f =
    collect f.nodes (A.length f.nodes) []

  (** val touches : V.t -> t -> bool **)

  let touches v f =
    match M.bindings (inner f.eidx v) with
    | [] -> false
    | _ :: _ -> true

  (** val joins : V.t -> V.t -> t -> bool **)

  let joins u v f =
    match M.find_opt v (inner f.eidx u) with
    | Some _ -> true
    | None -> false
 end

module OnlineSpanning =
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (U:UndirectedSig with type elt = V.t) ->
 functor (K:sig
  val kruskal_edges :
    V.t list -> ((V.t * V.t) * W.t) list -> ((V.t * V.t) * W.t) list
 end) ->
 functor (F:sig
  type t

  val empty : t

  val link : ((V.t * V.t) * W.t) -> t -> t

  val cut : ((V.t * V.t) * W.t) -> t -> t

  val path_max : V.t -> V.t -> t -> ((V.t * V.t) * W.t) option * t

  val edges : t -> ((V.t * V.t) * W.t) list

  val touches : V.t -> t -> bool

  val joins : V.t -> V.t -> t -> bool
 end) ->
 struct
  (** An edge [(u, v, w)], between [u] and [v], of weight [w]. *)
  type edge = (V.t * V.t) * W.t

  (** val wedges : W.t U.graph -> edge list **)

  (** The edges of [g] that have a weight, each both ways: those that
      Kruskal's algorithm takes ([Edges.wedges_of] of the view). *)
  let wedges g =
    List.concat_map (fun u ->
      List.concat_map (fun v ->
        match U.weight_of g u v with
        | Some w -> ((u, v), w) :: []
        | None -> []) (U.neighbours_of g u))
      (U.vertices_of g)

  (** A graph, and a minimum spanning forest of it, as [F] holds it. *)
  type t = { graph : W.t U.graph; dyn : F.t }

  (** val graph : t -> W.t U.graph **)

  let graph t0 =
    t0.graph

  (** val dyn : t -> F.t **)

  let dyn t0 =
    t0.dyn

  (** val forest : t -> edge list **)

  (** The edges of the forest. *)
  let forest n =
    F.edges n.dyn

  (** val of_edges : edge list -> F.t **)

  (** [of_edges T]: the forest [T], as [F] holds it. *)
  let of_edges t0 =
    (fun f a l -> List.fold_right f l a) F.link F.empty t0

  (** val rebuild : W.t U.graph -> t **)

  (** [rebuild g]: [g], with the forest that Kruskal's algorithm gives, in
      [O(m log m)] for [m] edges. *)
  let rebuild g =
    { graph = g; dyn =
      (of_edges (K.kruskal_edges (U.vertices_of g) (wedges g))) }

  (** val empty : t **)

  (** The graph with no vertices. *)
  let empty =
    rebuild U.empty

  (** val of_graph : W.t U.graph -> t **)

  (** [of_graph g]: [g], with a minimum spanning forest. *)
  let of_graph =
    rebuild

  (** val insert : V.t -> V.t -> W.t -> F.t -> F.t **)

  (** [insert u v w d]: a minimum spanning forest of the forest [d] and the
      edge [u - v] of weight [w], both ways. If [d] does not join [u] and
      [v], the new edge joins their trees. Else, if the heaviest edge [e] on
      the path from [u] to [v] in [d] ([F.path_max]) is heavier than [w],
      the new edge takes its place; else [d] stays. *)
  let insert u v w d =
    if V.equal u v
    then d
    else let r = F.path_max u v d in
         (match fst r with
          | Some e ->
            if W.leb (snd e) w
            then snd r
            else F.link ((u, v), w) (F.cut e (snd r))
          | None -> F.link ((u, v), w) (snd r))

  (** val grow : W.t U.graph -> V.t -> V.t -> W.t -> t -> t **)

  (** [grow g' u v w n]: the graph [g'], with the forest of [n] grown by the
      edge [u - v] of weight [w] ([insert]). *)
  let grow g' u v w n =
    { graph = g'; dyn = (insert u v w n.dyn) }

  (** val add_vertex : V.t -> t -> t **)

  (** [add_vertex v n]: [n] with the vertex [v]; the forest stays. *)
  let add_vertex v n =
    { graph = (U.add_vertex v n.graph); dyn = n.dyn }

  (** val add_edge : V.t -> V.t -> t -> t **)

  (** [add_edge u v n]: [n] with the edge [u - v], with no weight: Kruskal's
      algorithm leaves it out, so the forest stays. *)
  let add_edge u v n =
    { graph = (U.add_edge u v n.graph); dyn = n.dyn }

  (** val add_weight : W.t -> V.t -> V.t -> t -> t **)

  (** [add_weight w u v n]: [n] with the weight [w] on the edge [u - v].
      If the edge is new, or lighter than it was, the forest is grown with
      it ([grow]). If it weighs the same, the forest stays; if it is
      heavier, the forest is rebuilt. If [u] or [v] is not a vertex, the
      graph does not change. *)
  let add_weight w u v n =
    let g' = U.add_weight w u v n.graph in
    if (&&) (U.has_vertex n.graph u) (U.has_vertex n.graph v)
    then (match U.weight_of n.graph u v with
          | Some w0 ->
            if W.leb w0 w
            then if W.leb w w0
                 then { graph = g'; dyn = n.dyn }
                 else rebuild g'
            else grow g' u v w n
          | None -> grow g' u v w n)
    else { graph = g'; dyn = n.dyn }

  (** val remove_vertex : V.t -> t -> t **)

  (** [remove_vertex v n]: [n] without [v] and its edges. If an edge of the
      forest has the end [v] ([F.touches]), the forest is rebuilt; else it
      stays. *)
  let remove_vertex v n =
    let g' = U.remove_vertex v n.graph in
    if F.touches v n.dyn then rebuild g' else { graph = g'; dyn = n.dyn }

  (** val remove_edge : V.t -> V.t -> t -> t **)

  (** [remove_edge u v n]: [n] without the edge [u - v]. If it is an edge
      of the forest ([F.joins]), the forest is rebuilt; else it stays. *)
  let remove_edge u v n =
    let g' = U.remove_edge u v n.graph in
    if F.joins u v n.dyn then rebuild g' else { graph = g'; dyn = n.dyn }

  (** val cost : t -> W.t **)

  (** [cost n]: the sum of the weights of the forest. *)
  let cost n =
    (fun f a l -> List.fold_right f l a) (fun e acc -> W.add (snd e) acc)
      W.zero (forest n)
 end
