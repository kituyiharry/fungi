(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/path/Walks.v, Relax.v, Dijkstra.v, BellmanFord.v, Floyd.v,
   Johnson.v, All.v and OnlinePaths.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Shortest paths between every two vertices, over a view of a graph.

    Floyd-Warshall (Floyd.v) and Johnson's algorithm (Johnson.v), over the
    weighted view of a graph (model/View.v), giving the same [table]: for
    each vertex, the tree of its shortest paths, as the single-source
    algorithms give (Single.v). [path tb s t] reads from it a shortest walk
    from [s] to [t], and [distance tb s t] its cost. An edge with no weight
    is not used. A vertex that [s] does not reach has no [path] from [s].

    Both fail the same way: with a closed walk of negative cost anywhere in
    the graph, as with one the shortest walks are not all defined.

    - [AllPairs] is the code, extracted to OCaml.
    - [AllPairsLaws] proves it, for every graph [g] of the view, with [wt]
      its weights ([G.weight_of g]):
      - [fw_path], [johnson_path]: a [path] is a shortest walk;
      - [fw_reach], [johnson_reach]: there is a [path] from [s] to [t]
        exactly when a walk from [s] reaches [t];
      - [fw_distance], [johnson_distance]: [distance] is the cost of the
        [path];
      - [fw_cycle], [fw_neg_iff], [johnson_cycle], [johnson_neg_iff]: each
        fails exactly when some closed walk costs less than [zero], and
        then gives one, unless the list is empty (see BellmanFord.v);
      - [agree]: where both give a table, the distances are the same;
      - [agree_single]: and the same as Bellman-Ford's from each vertex
        (Single.v). *)

(** val last : 'a1 list -> 'a1 -> 'a1 **)

let rec last l d =
  match l with
  | [] -> d
  | a :: l' -> (match l' with
                | [] -> a
                | _ :: _ -> last l' d)



module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type WeightSig = Sigs.WeightSig

module type DirectedSig = Sigs.DirectedSig

module type WeightedViewSig = Sigs.WeightedViewSig

(** val lexleb :
    ('a1 -> 'a1 -> bool) -> ('a1 * int) -> ('a1 * int) -> bool **)

(** [lexleb leb a b]: [a] comes before or with [b], comparing the weights by
    [leb], then the numbers of edges. *)
let lexleb leb0 a b =
  if leb0 (fst a) (fst b)
  then if leb0 (fst b) (fst a) then (<=) (snd a) (snd b) else true
  else false

(** val dplus : ('a1 -> 'a1 -> 'a1) -> ('a1 * int) -> 'a1 -> 'a1 * int **)

(** [dplus add a w]: the distance [a], one edge of weight [w] further. *)
let dplus add0 a w =
  ((add0 (fst a) w), (Stdlib.Int.succ (snd a)))

(** val psum :
    ('a1 -> 'a1 -> 'a1) -> ('a1 * int) -> ('a1 * int) -> 'a1 * int **)

(** [psum add a b]: the distances [a] and [b], one after the other: the sum
    of their weights, and of their numbers of edges. *)
let psum add0 a b =
  ((add0 (fst a) (fst b)), ((+) (snd a) (snd b)))

module Dijkstra = Singlesource.Dijkstra

module BellmanFord = Singlesource.BellmanFord

module Floyd =
 functor (W:WeightSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 struct
  (** A distance: a weight, and a number of edges. *)
  type dist = W.t * int

  (** For each vertex reached, its distance, and its predecessor. *)
  type tree = (dist * V.t) M.t

  (** val init : V.t -> tree **)

  (** Only [s] reached, at distance [zero], with no edges. *)
  let init s =
    M.add s ((W.zero, 0), s) M.empty

  (** val relax : V.t -> dist -> V.t -> W.t -> tree -> tree option **)

  (** [relax u du v w d]: the edge [u -> v], of weight [w], from [u] at
      distance [du]. If it leads to [v] more cheaply than [d] has, the new
      state, where [u] is [v]'s predecessor; [None] if it does not. *)
  let relax u du v w d =
    let y = dplus W.add du w in
    (match M.find_opt v d with
     | Some p ->
       let (x, _) = p in
       if lexleb W.leb x y then None else Some (M.add v (y, u) d)
     | None -> Some (M.add v (y, u) d))

  (** val back : V.t -> tree -> int -> V.t -> V.t list -> V.t list option **)

  (** [back s d fuel v acc]: the walk from [s] to [v] along the predecessors,
      in front of [acc], in at most [fuel] steps. *)
  let rec back s d fuel v acc =
    if V.equal v s
    then Some (v :: acc)
    else ((fun fO fS n -> if n=0 then fO () else fS (n-1))
            (fun _ -> None)
            (fun f ->
            match M.find_opt v d with
            | Some p0 -> let (_, p) = p0 in back s d f p (v :: acc)
            | None -> None)
            fuel)

  (** val path : V.t -> tree -> V.t -> (V.t list * W.t) option **)

  (** [path s d t]: the walk from [s] to [t] along the predecessors, and its
      cost; [None] if [t] is not reached. It has as many steps as [t]'s
      distance has edges. *)
  let path s d t0 =
    match M.find_opt t0 d with
    | Some p ->
      let (x, _) = p in
      (match back s d (snd x) t0 [] with
       | Some p0 -> Some (p0, (fst x))
       | None -> None)
    | None -> None

  (** val distance : tree -> V.t -> W.t option **)

  (** [t]'s distance from [s], if it is reached. *)
  let distance d t0 =
    match M.find_opt t0 d with
    | Some p -> let (x, _) = p in Some (fst x)
    | None -> None

  (** val back_n : tree -> int -> V.t -> V.t **)

  (** [k] steps back along the predecessors from [x]. *)
  let rec back_n d k x =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> x)
      (fun k0 ->
      match M.find_opt x d with
      | Some p0 -> let (_, p) = p0 in back_n d k0 p
      | None -> x)
      k

  (** val collect :
      tree -> V.t -> int -> V.t -> V.t list -> V.t list option **)

  (** [collect d y fuel cur acc]: back along the predecessors from [cur],
      putting each in front of [acc], until [y] comes back. *)
  let rec collect d y fuel cur acc =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> None)
      (fun f ->
      match M.find_opt cur d with
      | Some p0 ->
        let (_, p) = p0 in
        if V.equal p y then Some (y :: acc) else collect d y f p (p :: acc)
      | None -> None)
      fuel

  (** val weight : (V.t -> (V.t * W.t) list) -> V.t -> V.t -> W.t option **)

  (** The weight of the edge [u -> v], from [adj]. *)
  let weight adj0 u v =
    match List.find_opt (fun vw -> V.equal (fst vw) v) (adj0 u) with
    | Some vw -> Some (snd vw)
    | None -> None

  (** val wcost :
      (V.t -> (V.t * W.t) list) -> V.t -> W.t -> V.t list -> W.t option **)

  (** The cost of the walk from [x] along [l], added to [acc]. *)
  let rec wcost adj0 x acc = function
  | [] -> Some acc
  | y :: l0 ->
    (match weight adj0 x y with
     | Some w -> wcost adj0 y (W.add acc w) l0
     | None -> None)

  (** val negative : (V.t -> (V.t * W.t) list) -> tree -> V.t list -> bool **)

  (** Whether [c] is a closed walk of negative cost, from a vertex that [d]
      has reached. *)
  let negative adj0 d = function
  | [] -> false
  | x :: l ->
    (&&)
      ((&&) (V.equal (last l x) x)
        (match M.find_opt x d with
         | Some _ -> true
         | None -> false))
      (match wcost adj0 x W.zero l with
       | Some a -> Bool.not (W.leb W.zero a)
       | None -> false)

  (** val cycle_of : int -> tree -> V.t -> V.t list option **)

  (** A closed walk along the predecessors: [n] steps back from [x], then
      on until that vertex comes back. *)
  let cycle_of n d x =
    let y = back_n d n x in collect d y n y (y :: [])

  (** val checked_cycle :
      int -> (V.t -> (V.t * W.t) list) -> tree -> V.t -> V.t list **)

  (** [cycle_of n d x], if it is a closed walk of negative cost from a
      vertex that [d] has reached; [[]] if not. *)
  let checked_cycle n adj0 d x =
    match cycle_of n d x with
    | Some c -> if negative adj0 d c then c else []
    | None -> []

  (** For each vertex, the shortest-path tree from it. *)
  type table = tree M.t

  (** val row : table -> V.t -> tree **)

  (** The tree from [i]; if [i] is not in the table, only [i], at [zero]. *)
  let row tb i =
    match M.find_opt i tb with
    | Some r -> r
    | None -> init i

  (** val edge_step : V.t -> tree -> (V.t * W.t) -> tree **)

  (** The edge from [i] to [v], of weight [w], from where [i] is now. *)
  let edge_step i d vw =
    match M.find_opt i d with
    | Some p ->
      let (di, _) = p in
      (match relax i di (fst vw) (snd vw) d with
       | Some d' -> d'
       | None -> d)
    | None -> d

  (** val first : (V.t -> (V.t * W.t) list) -> V.t -> tree **)

  (** Row [i] at first: the edges from [i]. *)
  let first adj0 i =
    (fun f l a -> List.fold_left  f a l) (edge_step i) (adj0 i) (init i)

  (** val start : V.t list -> (V.t -> (V.t * W.t) list) -> table **)

  (** The table at first. *)
  let start vs adj0 =
    (fun f l a -> List.fold_left  f a l) (fun tb i ->
      M.add i (first adj0 i) tb) vs M.empty

  (** val improve : V.t -> dist -> V.t -> tree -> tree **)

  (** [j] at distance [v], with the predecessor [p], if that is less than
      what [d] has. *)
  let improve j v p d =
    match M.find_opt j d with
    | Some p0 ->
      let (c, _) = p0 in if lexleb W.leb c v then d else M.add j (v, p) d
    | None -> M.add j (v, p) d

  (** val through : V.t -> dist -> tree -> (V.t * (dist * V.t)) -> tree **)

  (** From [x], at distance [a], to the vertex of [jb], as row [x] has it;
      but not to [x]. *)
  let through x a d jb =
    if V.equal (fst jb) x
    then d
    else improve (fst jb) (psum W.add a (fst (snd jb))) (snd (snd jb)) d

  (** val pivot : V.t -> tree -> tree -> tree **)

  (** Row [ri], through the pivot [x], whose row is [rx]. *)
  let pivot x rx ri =
    match M.find_opt x ri with
    | Some p ->
      let (a, _) = p in
      (fun f l a -> List.fold_left  f a l) (through x a) (M.bindings rx) ri
    | None -> ri

  (** val step : V.t list -> V.t -> table -> table **)

  (** Every row of [vs], through the pivot [x], from the rows as they were
      before. *)
  let step vs x tb =
    (fun f l a -> List.fold_left  f a l) (fun acc i ->
      M.add i (pivot x (row tb x) (row tb i)) acc) vs tb

  (** val negdiag : table -> V.t -> bool **)

  (** Whether [x] reaches itself at less than [zero]. *)
  let negdiag tb x =
    match M.find_opt x (row tb x) with
    | Some p -> let (e, _) = p in Bool.not (W.leb W.zero (fst e))
    | None -> false

  (** val rounds :
      V.t list -> V.t list -> table -> (table, table * V.t) Either.t **)

  (** The pivots [ps] in turn, checking before each, and at the end, that no
      vertex of [vs] reaches itself at less than [zero]; if one does, the
      table then, and that vertex. *)
  let rec rounds vs ps tb =
    match List.find_opt (negdiag tb) vs with
    | Some y -> Either.Right (tb, y)
    | None ->
      (match ps with
       | [] -> Either.Left tb
       | x :: ps0 -> rounds vs ps0 (step vs x tb))

  (** val floyd_warshall :
      V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t **)

  (** [floyd_warshall vs adj]: the shortest paths from every vertex; or a
      closed walk of negative cost, if there is one. In time [O(n^3)], [n]
      being the number of vertices, with a map whose operations take
      [O(log n)] more. *)
  let floyd_warshall vs adj0 =
    match rounds vs vs (start vs adj0) with
    | Either.Left tb -> Either.Left tb
    | Either.Right p ->
      let (tb, y) = p in
      Either.Right (checked_cycle (List.length vs) adj0 (row tb y) y)
 end

module type PathGroupSig = Sigs.PathGroupSig

(** The vertices, and [None]. *)
module OptEq =
 functor (V:EqSig) ->
 struct
  type t = V.t option

  (** val equal : t -> t -> bool **)

  let equal a b =
    match a with
    | Some x -> (match b with
                 | Some y -> V.equal x y
                 | None -> false)
    | None -> (match b with
               | Some _ -> false
               | None -> true)
 end

(** Maps from the vertices and [None]: what [None] is bound to, and a map
    for the others. *)
module OptMap =
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 struct
  type key = V.t option

  type 'a t = 'a option * 'a M.t

  (** val empty : 'a1 t **)

  let empty =
    (None, M.empty)

  (** val add : key -> 'a1 -> 'a1 t -> 'a1 t **)

  let add k v m =
    match k with
    | Some k0 -> ((fst m), (M.add k0 v (snd m)))
    | None -> ((Some v), (snd m))

  (** val remove : key -> 'a1 t -> 'a1 t **)

  let remove k m =
    match k with
    | Some k0 -> ((fst m), (M.remove k0 (snd m)))
    | None -> (None, (snd m))

  (** val find_opt : key -> 'a1 t -> 'a1 option **)

  let find_opt k m =
    match k with
    | Some k0 -> M.find_opt k0 (snd m)
    | None -> fst m

  (** val bindings : 'a1 t -> (key * 'a1) list **)

  let bindings m =
    List.append (match fst m with
                 | Some v -> (None, v) :: []
                 | None -> [])
      (List.map (fun kv -> ((Some (fst kv)), (snd kv))) (M.bindings (snd m)))
 end

module Johnson =
 functor (W:PathGroupSig) ->
 functor (V:EqSig) ->
 functor (S:SetSig with type elt = V.t) ->
 functor (M:MapSig with type key = V.t) ->
 functor (Q:sig
  type t = (W.t * int) * V.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : Q.t -> t -> t

  val find_min : t -> Q.t option

  val delete_min : t -> (Q.t * t) option

  val elements : t -> Q.t list
 end) ->
 struct
  module OV = OptEq(V)

  module OM = OptMap(V)(M)

  module B = BellmanFord(W)(OV)(OM)

  module D = Dijkstra(W)(V)(S)(M)(Q)(H)

  (** val oadj :
      V.t list -> (V.t -> (V.t * W.t) list) -> V.t option -> (V.t
      option * W.t) list **)

  (** The edges, with [None], which has an edge of weight [zero] to every
      vertex. *)
  let oadj vs adj0 = function
  | Some u0 -> List.map (fun vw -> ((Some (fst vw)), (snd vw))) (adj0 u0)
  | None -> List.map (fun v -> ((Some v), W.zero)) vs

  (** val somes : V.t option list -> V.t list **)

  (** The vertices, without [None]. *)
  let rec somes = function
  | [] -> []
  | o :: l0 -> (match o with
                | Some v -> v :: (somes l0)
                | None -> somes l0)

  (** val closed_neg : (V.t -> (V.t * W.t) list) -> V.t list -> bool **)

  (** Whether [c] is a closed walk of negative cost. *)
  let closed_neg adj0 = function
  | [] -> false
  | x :: l ->
    (&&) (V.equal (last l x) x)
      (match D.wcost adj0 x W.zero l with
       | Some a -> Bool.not (W.leb W.zero a)
       | None -> false)

  (** val bf_potential :
      V.t list -> (V.t -> (V.t * W.t) list) -> (V.t -> W.t, V.t list) Either.t **)

  (** The potential: the distances from [None]; or, if Bellman-Ford finds a
      closed walk of negative cost, that walk, if the check passes, else
      [[]]. *)
  let bf_potential vs adj0 =
    match B.bellman_ford (None :: (List.map (fun x -> Some x) vs))
            (oadj vs adj0) None with
    | Either.Left d ->
      Either.Left (fun v ->
        match OM.find_opt (Some v) d with
        | Some p -> let (x, _) = p in fst x
        | None -> W.zero)
    | Either.Right c ->
      Either.Right (if closed_neg adj0 (somes c) then somes c else [])

  (** val reweight :
      (V.t -> W.t) -> (V.t -> (V.t * W.t) list) -> V.t -> (V.t * W.t) list **)

  (** The edges from [u], each [u -> v] of weight [w] now of weight
      [w + h u - h v]. *)
  let reweight h adj0 u =
    List.map (fun vw -> ((fst vw),
      (W.add (snd vw) (W.sub (h u) (h (fst vw)))))) (adj0 u)

  (** val shift : W.t -> D.dist -> D.dist **)

  (** [k] more. *)
  let shift k x =
    ((W.add (fst x) k), (snd x))

  (** val back_weight : (V.t -> W.t) -> V.t -> D.tree -> D.tree **)

  (** The distances of [d], from [s], with the weights as they were: each
      [t], [h t - h s] more. *)
  let back_weight h s d =
    (fun f l a -> List.fold_left  f a l) (fun acc te ->
      M.add (fst te) ((shift (W.sub (h (fst te)) (h s)) (fst (snd te))),
        (snd (snd te))) acc)
      (M.bindings d) M.empty

  (** val tree_of :
      V.t list -> (V.t -> (V.t * W.t) list) -> (V.t -> W.t) -> V.t -> D.tree **)

  (** The tree from [s], by Dijkstra's algorithm with the new weights. It
      always finds one, as they are at least [zero]. *)
  let tree_of vs adj0 h s =
    match D.dijkstra vs (reweight h adj0) s with
    | Either.Left d -> back_weight h s d
    | Either.Right _ -> D.init s

  (** For each vertex, the shortest-path tree from it. *)
  type table = D.tree M.t

  (** val row : table -> V.t -> D.tree **)

  (** The tree from [i]; if [i] is not in the table, only [i], at [zero]. *)
  let row tb i =
    match M.find_opt i tb with
    | Some r -> r
    | None -> D.init i

  (** val johnson :
      V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t **)

  (** [johnson vs adj]: the shortest paths from every vertex; or a closed
      walk of negative cost, if there is one. In time [O(n m log m)], [n]
      being the number of vertices and [m] of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]. *)
  let johnson vs adj0 =
    match bf_potential vs adj0 with
    | Either.Left h ->
      Either.Left
        ((fun f l a -> List.fold_left  f a l) (fun tb s ->
          M.add s (tree_of vs adj0 h s) tb) vs M.empty)
    | Either.Right c -> Either.Right c
 end

(** The shortest paths between every two vertices of the graphs of [G], with
    weights [W] (which can be subtracted), vertices [V], a set [S] and a map
    [M] of them, and for Johnson's algorithm a heap [H] of the pairs
    [(distance, vertex)] ordered by [Q]. For example, as ListImpl.v does:
    {v
    Module ZAllPaths := All.AllPairsLaws ZWeight NatEq NatSet NatMap
                          ZDist ZDistHeap NatView.
    v}
    [AllPairsLaws] takes the same arguments, with their laws, and has the
    proofs too; [AllPairs] has the code only. *)
module AllPairs =
 functor (W:PathGroupSig) ->
 functor (V:EqSig) ->
 functor (S:SetSig with type elt = V.t) ->
 functor (M:MapSig with type key = V.t) ->
 functor (Q:sig
  type t = (W.t * int) * V.t

  val leb : t -> t -> bool

  val equal : t -> t -> bool
 end) ->
 functor (H:sig
  type t

  val empty : t

  val insert : Q.t -> t -> t

  val find_min : t -> Q.t option

  val delete_min : t -> (Q.t * t) option

  val elements : t -> Q.t list
 end) ->
 functor (G:WeightedViewSig with type elt = V.t) ->
 struct
  module F = Floyd(W)(V)(M)

  module J = Johnson(W)(V)(S)(M)(Q)(H)

  (** val adj : W.t G.graph -> V.t -> (V.t * W.t) list **)

  (** The edges from [u] that have a weight, as pairs [(v, w)]. *)
  let adj g u =
    (fun f a l -> List.fold_right f l a) (fun v acc ->
      match G.weight_of g u v with
      | Some w -> (v, w) :: acc
      | None -> acc) [] (G.succs_of g u)

  (** For each vertex, its distance from each vertex it reaches, as a
      weight and a number of edges, and its predecessor. *)
  type table = F.table

  (** val floyd_warshall : W.t G.graph -> (table, V.t list) Either.t **)

  (** [floyd_warshall g]: the shortest paths between every two vertices; or a
      closed walk of negative cost, if there is one, as its vertices, the
      first one again at the end. In time [O(n^3)], [n] being the number of
      vertices, with a map whose operations take [O(log n)] more. *)
  let floyd_warshall g =
    F.floyd_warshall (G.vertices_of g) (adj g)

  (** val johnson : W.t G.graph -> (table, V.t list) Either.t **)

  (** [johnson g]: the same, by Johnson's algorithm. In time
      [O(n m log m)], [m] being the number of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]: faster than
      [floyd_warshall] when there are few edges. *)
  let johnson g =
    J.johnson (G.vertices_of g) (adj g)

  (** val path : table -> V.t -> V.t -> (V.t list * W.t) option **)

  (** [path tb s t]: a shortest walk from [s] to [t], as its vertices, [s]
      first, and its cost; [None] if no walk from [s] reaches [t]. *)
  let path tb s t0 =
    F.path s (F.row tb s) t0

  (** val distance : table -> V.t -> V.t -> W.t option **)

  (** [distance tb s t]: the cost of a shortest walk from [s] to [t]; [None]
      if no walk from [s] reaches [t]. *)
  let distance tb s t0 =
    F.distance (F.row tb s) t0
 end

module OnlinePaths =
 functor (W:PathGroupSig) ->
 functor (V:EqSig) ->
 functor (M:MapSig with type key = V.t) ->
 functor (G:DirectedSig with type elt = V.t) ->
 functor (F:sig
  type dist = W.t * int

  type tree = (dist * V.t) M.t

  type table = tree M.t

  val row : table -> V.t -> tree

  val improve : V.t -> dist -> V.t -> tree -> tree

  val pivot : V.t -> tree -> tree -> tree

  val path : V.t -> tree -> V.t -> (V.t list * W.t) option

  val distance : tree -> V.t -> W.t option

  val floyd_warshall :
    V.t list -> (V.t -> (V.t * W.t) list) -> (table, V.t list) Either.t
 end) ->
 struct
  (** val adj : W.t G.graph -> V.t -> (V.t * W.t) list **)

  (** The edges from [u] that have a weight, as pairs [(v, w)]: what
      Floyd-Warshall takes, as [All.AllPairs.adj]. *)
  let adj g u =
    (fun f a l -> List.fold_right f l a) (fun v acc ->
      match G.weight_of g u v with
      | Some w -> (v, w) :: acc
      | None -> acc) [] (G.succs_of g u)

  (** A graph, and its table of shortest paths; or a closed walk of
      negative cost in it. *)
  type t = { graph : W.t G.graph; state : (F.table, V.t list) Either.t }

  (** val graph : t -> W.t G.graph **)

  let graph t0 =
    t0.graph

  (** val state : t -> (F.table, V.t list) Either.t **)

  let state t0 =
    t0.state

  (** val rebuild : W.t G.graph -> t **)

  (** [rebuild g]: [g], with Floyd-Warshall's table, in [O(n^3)]. *)
  let rebuild g =
    { graph = g; state = (F.floyd_warshall (G.vertices_of g) (adj g)) }

  (** val empty : t **)

  (** The graph with no vertices. *)
  let empty =
    rebuild G.empty

  (** val through_edge : V.t -> V.t -> W.t -> F.tree -> F.tree -> F.tree **)

  (** Row [ri], with the edge [u -> v] of weight [w], [rv] being row [v]
      before it: [v] through [u], then every vertex through [v]. Nothing
      changes in a row that does not reach [u]. *)
  let through_edge u v w rv ri =
    match M.find_opt u ri with
    | Some p ->
      let (du, _) = p in F.pivot v rv (F.improve v (dplus W.add du w) u ri)
    | None -> ri

  (** val rows_through :
      V.t list -> V.t -> V.t -> W.t -> F.table -> F.table **)

  (** Every row of [vs], with the edge [u -> v] of weight [w]. *)
  let rows_through vs u v w tb =
    let rv = F.row tb v in
    (fun f l a -> List.fold_left  f a l) (fun acc i ->
      M.add i (through_edge u v w rv (F.row tb i)) acc) vs tb

  (** val insert :
      V.t list -> V.t -> V.t -> W.t -> F.table -> (F.table, V.t list) Either.t **)

  (** [insert vs u v w tb]: the table [tb], of a graph with the vertices
      [vs], with the edge [u -> v] of weight [w]; or, if that edge closes a
      walk of negative cost, that walk: from [v] to [u], then back to [v]. *)
  let insert vs u v w tb =
    let rv = F.row tb v in
    (match M.find_opt u rv with
     | Some p ->
       let (dvu, _) = p in
       if W.leb W.zero (W.add (fst dvu) w)
       then Either.Left (rows_through vs u v w tb)
       else Either.Right
              (match F.path v rv u with
               | Some p0 -> let (q, _) = p0 in List.append q (v :: [])
               | None -> [])
     | None -> Either.Left (rows_through vs u v w tb))

  (** val of_graph : W.t G.graph -> t **)

  (** [of_graph g]: [g], with its shortest paths. *)
  let of_graph =
    rebuild

  (** val add_vertex : V.t -> t -> t **)

  (** [add_vertex v n]: [n] with the vertex [v], which no walk reaches yet:
      no distance changes. *)
  let add_vertex v n =
    { graph = (G.add_vertex v n.graph); state = n.state }

  (** val add_edge : V.t -> V.t -> t -> t **)

  (** [add_edge u v n]: [n] with the edge [u -> v], with no weight: the
      shortest paths only use edges that have one, so none changes. *)
  let add_edge u v n =
    { graph = (G.add_edge u v n.graph); state = n.state }

  (** val add_weight : W.t -> V.t -> V.t -> t -> t **)

  (** [add_weight w u v n]: [n] with the edge [u -> v] of weight [w]. A new
      edge, or a weight that goes down, updates the table in [O(n^2)]; a
      weight that goes up builds it again. *)
  let add_weight w u v n =
    let g = n.graph in
    let g' = G.add_weight w u v g in
    let grow = { graph = g'; state =
      (match n.state with
       | Either.Left tb -> insert (G.vertices_of g') u v w tb
       | Either.Right c -> Either.Right c) }
    in
    if (&&) (G.has_vertex g u) (G.has_vertex g v)
    then (match G.weight_of g u v with
          | Some w0 -> if W.leb w w0 then grow else rebuild g'
          | None -> grow)
    else { graph = g'; state = n.state }

  (** val remove_vertex : V.t -> t -> t **)

  (** [remove_vertex v n]: [n] without [v] and its edges, its table built
      again. *)
  let remove_vertex v n =
    rebuild (G.remove_vertex v n.graph)

  (** val remove_edge : V.t -> V.t -> t -> t **)

  (** [remove_edge u v n]: [n] without the edge [u -> v], its table built
      again. *)
  let remove_edge u v n =
    rebuild (G.remove_edge u v n.graph)

  (** val path : t -> V.t -> V.t -> (V.t list * W.t) option **)

  (** [path n s t]: a shortest walk from [s] to [t], and its cost; [None]
      if no walk reaches [t], or if some closed walk costs less than
      [zero]. *)
  let path n s t0 =
    match n.state with
    | Either.Left tb -> F.path s (F.row tb s) t0
    | Either.Right _ -> None

  (** val distance : t -> V.t -> V.t -> W.t option **)

  (** [distance n s t]: the cost of a shortest walk from [s] to [t]. *)
  let distance n s t0 =
    match n.state with
    | Either.Left tb -> F.distance (F.row tb s) t0
    | Either.Right _ -> None

  (** val negative_cycle : t -> V.t list option **)

  (** A closed walk of negative cost, if there is one: then there are no
      shortest walks. *)
  let negative_cycle n =
    match n.state with
    | Either.Left _ -> None
    | Either.Right c -> Some c
 end
