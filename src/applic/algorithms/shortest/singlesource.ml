(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/path/Walks.v, Relax.v, Dijkstra.v, BellmanFord.v and
   Single.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Single-source shortest paths, over a view of a graph.

    Dijkstra's algorithm (Dijkstra.v) and Bellman-Ford (BellmanFord.v),
    over the weighted view of a graph (model/View.v), giving the same
    [tree]: the start, and for each vertex reached, its distance and its
    predecessor. [path] reads from it a shortest walk, and [distance] its
    cost. An edge with no weight is not used. A vertex that is not reached
    has no [path]: its distance is infinite, as none is given.

    Each fails in its own way: [dijkstra] gives an edge of weight below
    [zero] if there is one, and [bellman_ford] a closed walk of negative cost
    that the start reaches, if there is one, as with such a walk the shortest
    walks are not defined.

    - [SingleSource] is the code, extracted to OCaml.
    - [SingleSourceLaws] proves it, for every graph [g] of the view, with
      [wt] its weights ([G.weight_of g]):
      - [dijkstra_path], [bellman_ford_path]: a [path] is a shortest walk;
      - [dijkstra_reach], [bellman_ford_reach]: a vertex has a [path]
        exactly when a walk from the start reaches it; when every edge has a
        weight, exactly when it is [reachable] from the start
        ([dijkstra_reachable], [bellman_ford_reachable]);
      - [dijkstra_distance], [bellman_ford_distance]: [distance] is the
        cost of the [path];
      - [dijkstra_negative], [dijkstra_nonneg]: [dijkstra] fails exactly when
        an edge weighs less than [zero], and then gives one;
      - [bellman_ford_cycle], [bellman_ford_neg_iff]: [bellman_ford] fails
        exactly when the start reaches a closed walk of negative cost, and
        then gives one, unless the list is empty (see BellmanFord.v);
      - [agree]: where both give a tree, the distances are the same. *)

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

module type WeightedViewSig = Sigs.WeightedViewSig

(** The weights of the shortest-path algorithms: [LawfulWeightSig] with
    [CancelLaws]. *)
module type LawfulPathWeightSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool
 end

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

module Walks =
 functor (W:LawfulPathWeightSig) ->
 struct
  (** val ltb : W.t -> W.t -> bool **)

  (** [x < y]. *)
  let ltb x y =
    Bool.not (W.leb y x)

  (** val cost_from :
      ('a1 -> 'a1 -> W.t option) -> 'a1 -> W.t -> 'a1 list -> W.t option **)

  (** The cost of the walk from [x] along [l], added to [acc]. *)
  let rec cost_from wt x acc = function
  | [] -> Some acc
  | y :: l0 ->
    (match wt x y with
     | Some w -> cost_from wt y (W.add acc w) l0
     | None -> None)

  (** val cost : ('a1 -> 'a1 -> W.t option) -> 'a1 list -> W.t option **)

  (** The cost of a walk: the sum of the weights of its edges; [None] if it
      is not a walk. *)
  let cost wt = function
  | [] -> None
  | x :: l -> cost_from wt x W.zero l
 end

(** Pairs of a distance and a vertex, nearest first. Two pairs are equal
    when their distances and vertices are. *)
module QOrder =
 functor (W:LawfulPathWeightSig) ->
 functor (V:EqSig) ->
 struct
  module WK = Walks(W)

  type t = (W.t * int) * V.t

  (** val leb : t -> t -> bool **)

  let leb x y =
    lexleb W.leb (fst x) (fst y)

  (** val equal : t -> t -> bool **)

  let equal x y =
    (&&) ((&&) (lexleb W.leb (fst x) (fst y)) (lexleb W.leb (fst y) (fst x)))
      (V.equal (snd x) (snd y))
 end

module Dijkstra =
 functor (W:WeightSig) ->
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

  (** val negative_edge :
      (V.t -> (V.t * W.t) list) -> V.t list -> (V.t * V.t) option **)

  (** An edge [u -> v] of weight below [zero], [u] in [vs], if there is
      one. *)
  let rec negative_edge adj0 = function
  | [] -> None
  | u :: vs0 ->
    (match List.find_opt (fun vw -> Bool.not (W.leb W.zero (snd vw))) (adj0 u) with
     | Some vw -> Some (u, (fst vw))
     | None -> negative_edge adj0 vs0)

  (** val visit :
      S.t -> V.t -> dist -> (tree * H.t) -> (V.t * W.t) -> tree * H.t **)

  (** Relax the edge from [u], at distance [du], to [fst vw], of weight
      [snd vw], unless that is settled; if it leads there more cheaply, put
      the new distance in the heap. *)
  let visit settled u du dh vw =
    if S.mem (fst vw) settled
    then dh
    else (match relax u du (fst vw) (snd vw) (fst dh) with
          | Some d' ->
            (d', (H.insert ((dplus W.add du (snd vw)), (fst vw)) (snd dh)))
          | None -> dh)

  (** val scan :
      S.t -> V.t -> dist -> (V.t * W.t) list -> (tree * H.t) -> tree * H.t **)

  (** Every edge of [l], from [u]. *)
  let scan settled u du l dh =
    (fun f l a -> List.fold_left  f a l) (visit settled u du) l dh

  (** val loop :
      (V.t -> (V.t * W.t) list) -> int -> S.t -> tree -> H.t -> tree **)

  (** [loop adj fuel settled d h]: take the nearest pair out of [h]; if its
      vertex is not yet settled, settle it and relax the edges from it. Until
      [h] is empty, in at most [fuel] steps. *)
  let rec loop adj0 fuel settled d h =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> d)
      (fun f ->
      match H.delete_min h with
      | Some p ->
        let (x, h') = p in
        let u = snd x in
        if S.mem u settled
        then loop adj0 f settled d h'
        else (match M.find_opt u d with
              | Some p0 ->
                let (du, _) = p0 in
                let settled' = S.add u settled in
                let dh = scan settled' u du (adj0 u) (d, h') in
                loop adj0 f settled' (fst dh) (snd dh)
              | None -> loop adj0 f settled d h')
      | None -> d)
      fuel

  (** val dijkstra :
      V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t * V.t)
      Either.t **)

  (** [dijkstra vs adj s]: the shortest-path tree from [s]; or an edge
      [(u, v)] of weight below [zero], if there is one. *)
  let dijkstra vs adj0 s =
    match negative_edge adj0 vs with
    | Some e -> Either.Right e
    | None ->
      Either.Left
        (loop adj0 (Stdlib.Int.succ (List.length (List.concat_map adj0 vs)))
          S.empty (init s) (H.insert ((W.zero, 0), s) H.empty))
 end

module BellmanFord =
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

  (** val edges :
      V.t list -> (V.t -> (V.t * W.t) list) -> ((V.t * V.t) * W.t) list **)

  (** The edges [(u, v, w)], from the edges [adj u] of each vertex [u]. *)
  let edges vs adj0 =
    List.concat_map (fun u ->
      List.map (fun vw -> ((u, (fst vw)), (snd vw))) (adj0 u)) vs

  (** val step :
      (tree * V.t option) -> ((V.t * V.t) * W.t) -> tree * V.t option **)

  (** Relax one edge from a vertex reached; the second result is the last
      vertex changed. *)
  let step dc = function
  | (p, w) ->
    let (u, v) = p in
    (match M.find_opt u (fst dc) with
     | Some p0 ->
       let (du, _) = p0 in
       (match relax u du v w (fst dc) with
        | Some d' -> (d', (Some v))
        | None -> dc)
     | None -> dc)

  (** val round : ((V.t * V.t) * W.t) list -> tree -> tree * V.t option **)

  (** A round: every edge, once. [None] if it changed nothing. *)
  let round es d =
    (fun f l a -> List.fold_left  f a l) step es (d, None)

  (** val rounds :
      ((V.t * V.t) * W.t) list -> int -> tree -> (tree, tree * V.t) Either.t **)

  (** [rounds es k d]: rounds until one changes nothing, the tree then; if
      [k + 1] rounds all change something, the last tree, and the last
      vertex changed. *)
  let rec rounds es k d =
    let (d', o) = round es d in
    (match o with
     | Some x ->
       ((fun fO fS n -> if n=0 then fO () else fS (n-1))
          (fun _ -> Either.Right (d', x))
          (fun k0 -> rounds es k0 d')
          k)
     | None -> Either.Left d')

  (** val bellman_ford :
      V.t list -> (V.t -> (V.t * W.t) list) -> V.t -> (tree, V.t list)
      Either.t **)

  (** [bellman_ford vs adj s]: the shortest-path tree from [s]; or a closed
      walk of negative cost that can be reached from [s], if there is one. *)
  let bellman_ford vs adj0 s =
    match rounds (edges vs adj0)
            ((fun n -> Stdlib.max 0 (n - 1)) (List.length vs)) (init s) with
    | Either.Left d -> Either.Left d
    | Either.Right p ->
      let (d, x) = p in Either.Right (checked_cycle (List.length vs) adj0 d x)
 end

(** The shortest paths over the graphs of [G], with weights [W], vertices
    [V], a set [S] and a map [M] of them, and for Dijkstra's algorithm a heap
    [H] of the pairs [(distance, vertex)] ordered by [Q]. For example, as
    ListImpl.v does:
    {v
    Module ZQ     := Relax.QOrder ZWeight NatEq.
    Module ZHeap  := support.FibHeap.Laws ZQ.
    Module ZPaths := Single.SingleSourceLaws ZWeight NatEq NatSet NatMap
                       ZQ ZHeap NatDirectedView.
    v}
    [SingleSourceLaws] takes the same arguments, with their laws, and has the
    proofs too; [SingleSource] has the code only. *)
module SingleSource =
 functor (W:WeightSig) ->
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
  module D = Dijkstra(W)(V)(S)(M)(Q)(H)

  module B = BellmanFord(W)(V)(M)

  (** val adj : W.t G.graph -> V.t -> (V.t * W.t) list **)

  (** The edges from [u] that have a weight, as pairs [(v, w)]. *)
  let adj g u =
    (fun f a l -> List.fold_right f l a) (fun v acc ->
      match G.weight_of g u v with
      | Some w -> (v, w) :: acc
      | None -> acc) [] (G.succs_of g u)

  (** The start, and for each vertex reached, its distance (a weight and a
      number of edges) and its predecessor. *)
  type tree = V.t * D.tree

  (** val source : tree -> V.t **)

  (** The start. *)
  let source =
    fst

  (** val dijkstra : W.t G.graph -> V.t -> (tree, V.t * V.t) Either.t **)

  (** [dijkstra g s]: the shortest paths from [s]; or an edge [(u, v)] of [g]
      of weight below [zero], if there is one. In time [O((n + m) log m)],
      [n] being the number of vertices and [m] of edges, with a heap whose
      [insert] and [delete_min] take [O(log m)]. *)
  let dijkstra g s =
    match D.dijkstra (G.vertices_of g) (adj g) s with
    | Either.Left d -> Either.Left (s, d)
    | Either.Right e -> Either.Right e

  (** val bellman_ford : W.t G.graph -> V.t -> (tree, V.t list) Either.t **)

  (** [bellman_ford g s]: the shortest paths from [s]; or a closed walk of
      negative cost that [s] reaches, if there is one, as its vertices, the
      first one again at the end. In time [O(n m)], with a map whose
      operations take [O(log n)] more. *)
  let bellman_ford g s =
    match B.bellman_ford (G.vertices_of g) (adj g) s with
    | Either.Left d -> Either.Left (s, d)
    | Either.Right c -> Either.Right c

  (** val path : tree -> V.t -> (V.t list * W.t) option **)

  (** [path r t]: a shortest walk from the start to [t], as its vertices, the
      start first, and its cost; [None] if no walk from the start reaches
      [t]. *)
  let path r t0 =
    D.path (fst r) (snd r) t0

  (** val distance : tree -> V.t -> W.t option **)

  (** [distance r t]: the cost of a shortest walk from the start to [t];
      [None] if no walk from the start reaches [t]. *)
  let distance r t0 =
    D.distance (snd r) t0
 end
