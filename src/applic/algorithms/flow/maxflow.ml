(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/flow/Augmenting.v, Flow.v, FlowMatching.v, OnlineFlow.v and
   OnlineMatching.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Maximum matchings, by maximum flows.

    HallFlow.v reads a matching off any flow of the unit network
    ([flow_matching]), and a maximum one off a maximum flow
    ([max_flow_matching]). This runs it: [max_matching vs succs ls] builds
    the unit network, finds a maximum flow by Dinitz's algorithm
    (Dinitz.v), with as many phases as are proved enough, and gives the
    pairs [(l, r)] with a unit of flow along [Lft l -> Rgt r].

    - [max_matching_spec]: what it gives is a matching of [g], its pairs
      from [ls], and no other matching with its pairs from [ls] has more.
    - [max_matching_hall]: so it has [length ls] pairs exactly when Hall's
      condition holds on [ls] (Bipartite.v), and saturates [ls] then
      ([max_matching_saturates]).

    The network's nodes are [node V] (HallFlow.v): [NodeSet] and [NodeMap]
    are the sets and maps of them, from those of [V]. Its capacities are
    [one] on the pairs of the network, in weights [W] that the code takes
    ([UnitGroupSig]); the proofs take the integers ([ZUnit]), as
    HallFlow.v does.

    Augment.v finds a matching that saturates [ls], if any, by augmenting
    paths in [g] itself; this finds a maximum one, saturating or not. *)

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type DirectedSig = Sigs.DirectedSig

module type UndirectedSig = Sigs.UndirectedSig

module type WeightedViewSig = Sigs.WeightedViewSig

module type FrontierSig = Sigs.FrontierSig

(** A list, newest item first. *)
module Lifo = Traversal.Lifo

(** What a fold's function says after each visit: go on, or stop here. Both
    carry what the fold has so far. *)
type 'a step = 'a Traversal.step =
| Continue of 'a
| Stop of 'a

(** The traversal, with sets [S] of vertices and the frontier [F]. *)
module Search = Traversal.Search

module type PathGroupSig = Sigs.PathGroupSig

(** What augmenting found: a path from the source to the sink, as its
    vertices; or the vertices it reached, which make a cut. *)
type 'v found =
| Path of 'v list
| Cut of 'v list

(** What [max_flow] gives. *)
type ('f, 'v) outcome =
| Maximum of 'f * 'v list
| Stopped of 'f
| Rejected

(** [Reach.visits vs r s t]: what [Search.visits vs r [s]] visits
    (Traversal.v), up to [t]: it stops once it has visited [t]. *)
module Reach =
 functor (S:SetSig) ->
 functor (F:FrontierSig) ->
 struct
  module T = Search(S)(F)

  (** val visits :
      S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> T.item list **)

  let visits vs r s t0 =
    List.rev
      (T.fold_until vs r (fun p v l ->
        if S.mem v (S.add t0 S.empty)
        then Stop ((p, v) :: l)
        else Continue ((p, v) :: l)) (s :: []) [])
 end

module Augmenting =
 functor (W:PathGroupSig) ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** What a traversal visits, in order, each with its parent, from the
      start vertices, along the successors given (Traversal.v). *)
  type item = S.elt option * S.elt

  (** val same : S.elt -> S.elt -> bool **)

  (** [same x y]: [x = y], decided by the set. *)
  let same x y =
    S.mem x (S.add y S.empty)

  (** val pos : W.t -> bool **)

  (** [zero < x] *)
  let pos x =
    Bool.not (W.leb x W.zero)

  (** val eqw : W.t -> W.t -> bool **)

  let eqw x y =
    (&&) (W.leb x y) (W.leb y x)

  (** val wmin : W.t -> W.t -> W.t **)

  let wmin x y =
    if W.leb x y then x else y

  (** val sumw : S.elt list -> (S.elt -> W.t) -> W.t **)

  (** [sumw l h]: the sum of [h x] over [l]. *)
  let sumw l h =
    (fun f a l -> List.fold_right f l a) (fun x acc -> W.add (h x) acc)
      W.zero l

  (** val cap : (S.elt -> S.elt -> W.t option) -> S.elt -> S.elt -> W.t **)

  (** [cap wt u v]: the capacity of [u -> v], its weight; [zero] if it has
      none, or one below [zero]. *)
  let cap wt u v =
    match wt u v with
    | Some w -> if W.leb W.zero w then w else W.zero
    | None -> W.zero

  type flow = W.t M.t M.t

  (** val fget : flow -> S.elt -> S.elt -> W.t **)

  (** [fget f u v]: the flow of [u -> v]. *)
  let fget f u v =
    match M.find_opt u f with
    | Some m -> (match M.find_opt v m with
                 | Some x -> x
                 | None -> W.zero)
    | None -> W.zero

  (** val fset : flow -> S.elt -> S.elt -> W.t -> flow **)

  (** [fset f u v x]: [f], with [x] for the flow of [u -> v]. *)
  let fset f u v x =
    let m = match M.find_opt u f with
            | Some m -> m
            | None -> M.empty in
    M.add u (M.add v x m) f

  (** val residual :
      (S.elt -> S.elt -> W.t option) -> flow -> S.elt -> S.elt -> W.t **)

  (** How much more can go from [u] to [v]. *)
  let residual wt f u v =
    W.add (W.sub (cap wt u v) (fget f u v)) (fget f v u)

  (** val push : flow -> (S.elt * S.elt) -> W.t -> flow **)

  (** [push f (u, v) d]: send [d] from [u] to [v]: back along [v -> u] as
      far as it goes, the rest along [u -> v]. *)
  let push f e d =
    let (u, v) = e in
    let b = fget f v u in
    if W.leb d b
    then fset f v u (W.sub b d)
    else fset (fset f v u W.zero) u v (W.add (fget f u v) (W.sub d b))

  (** val pairs : S.elt list -> (S.elt * S.elt) list **)

  (** [pairs p]: the edges of the path [p], one vertex to the next. *)
  let rec pairs = function
  | [] -> []
  | x :: p' -> (match p' with
                | [] -> []
                | y :: _ -> (x, y) :: (pairs p'))

  (** val augment : flow -> (S.elt * S.elt) list -> W.t -> flow **)

  (** [augment f es d]: push [d] along each of [es]. *)
  let augment f es d =
    (fun f l a -> List.fold_left  f a l) (fun f0 e -> push f0 e d) es f

  (** val bottleneck :
      (S.elt -> S.elt -> W.t option) -> flow -> (S.elt * S.elt) list -> W.t **)

  (** [bottleneck wt f es]: the least residual capacity along [es]. *)
  let bottleneck wt f = function
  | [] -> W.zero
  | p :: es0 ->
    let (u, v) = p in
    (fun f l a -> List.fold_left  f a l) (fun d e ->
      wmin d (residual wt f (fst e) (snd e))) es0 (residual wt f u v)

  (** val list_at : S.elt list M.t -> S.elt -> S.elt list **)

  let list_at m v =
    match M.find_opt v m with
    | Some l -> l
    | None -> []

  (** val set_of : S.elt list -> S.t **)

  let set_of l =
    (fun f l a -> List.fold_left  f a l) (fun s x -> S.add x s) l S.empty

  (** val transpose :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t **)

  (** [transpose vs succs]: for each vertex, those with an edge to it. *)
  let transpose vs succs =
    (fun f l a -> List.fold_left  f a l) (fun m u ->
      (fun f l a -> List.fold_left  f a l) (fun m0 v ->
        M.add v (u :: (list_at m0 v)) m0) (succs u) m)
      vs M.empty

  (** val neighbours :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t -> S.elt list M.t **)

  (** [neighbours vs succs pm]: for each vertex, those it has an edge to or
      from, each once: its successors, then its predecessors ([pm]) that are
      not successors too. *)
  let neighbours vs succs pm =
    (fun f l a -> List.fold_left  f a l) (fun m u ->
      let su = set_of (succs u) in
      M.add u
        (List.append (succs u)
          (List.filter (fun v -> Bool.not (S.mem v su)) (list_at pm u)))
        m)
      vs M.empty

  (** val rsuccs :
      (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> flow -> S.elt ->
      S.elt list **)

  (** The successors of [u] in the residual graph. *)
  let rsuccs wt nb f u =
    List.filter (fun v -> pos (residual wt f u v)) (list_at nb u)

  (** val trail : item list -> S.elt -> S.elt list -> S.elt list **)

  (** [trail vr cur acc]: the path to [cur], from the visits [vr], newest
      first: the parent of [cur] was visited before it, so it comes after
      it in [vr]. [acc] is the path from [cur] on. *)
  let rec trail vr cur acc =
    match vr with
    | [] -> acc
    | i :: vr0 ->
      let (p, v) = i in
      if same v cur
      then (match p with
            | Some u -> trail vr0 u (u :: acc)
            | None -> acc)
      else trail vr0 cur acc

  (** val search :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> flow
      -> S.elt -> S.elt -> S.elt found **)

  (** [search visits vs wt nb f s t]: traverse the residual graph from [s];
      the path to [t], if it is reached, or else the vertices reached. *)
  let search visits0 vs wt nb f s t0 =
    let vis = visits0 vs (rsuccs wt nb f) s t0 in
    if List.exists (fun x -> same (snd x) t0) vis
    then Path (trail (List.rev vis) t0 (t0 :: []))
    else Cut (List.map snd vis)

  (** val rounds :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> S.elt
      -> S.elt -> int -> flow -> (flow, S.elt) outcome **)

  (** [rounds visits vs wt nb s t fuel f]: augment [f] until no path is
      left, at most [fuel] times. *)
  let rec rounds visits0 vs wt nb s t0 fuel f =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> Stopped f)
      (fun n ->
      match search visits0 vs wt nb f s t0 with
      | Path p ->
        let es = pairs p in
        rounds visits0 vs wt nb s t0 n (augment f es (bottleneck wt f es))
      | Cut c -> Maximum (f, c))
      fuel

  (** val level_step : int M.t -> item -> int M.t **)

  (** [level_step lv (p, v)]: [lv], with the level of [v]: [0] if it has
      no parent, one more than its parent's if it has one. *)
  let level_step lv = function
  | (p, v) ->
    (match p with
     | Some u ->
       (match M.find_opt u lv with
        | Some l -> M.add v (Stdlib.Int.succ l) lv
        | None -> lv)
     | None -> M.add v 0 lv)

  (** val levels : item list -> int M.t **)

  (** [levels vis]: the level of each vertex visited, from the visits of
      a breadth-first search, each after its parent. *)
  let levels vis =
    (fun f l a -> List.fold_left  f a l) level_step vis M.empty

  (** val next_level : int M.t -> S.elt -> S.elt -> bool **)

  (** [v] is on the level after [u]'s. *)
  let next_level lv u v =
    match M.find_opt u lv with
    | Some a ->
      (match M.find_opt v lv with
       | Some b -> (=) b (Stdlib.Int.succ a)
       | None -> false)
    | None -> false

  (** val usable :
      int M.t -> (S.elt -> S.elt -> W.t option) -> flow -> S.elt -> S.elt ->
      bool **)

  (** [u -> v] is an edge of the level graph, if [v] is a neighbour of
      [u]. *)
  let usable lv wt f u v =
    (&&) (next_level lv u v) (pos (residual wt f u v))

  (** val current :
      S.elt list M.t -> S.elt list M.t -> S.elt -> S.elt list **)

  (** The neighbours of [u] that may still lead to the sink: all of them
      at first, fewer as the search finds that some do not. *)
  let current rest nb u =
    match M.find_opt u rest with
    | Some cs -> cs
    | None -> list_at nb u

  (** val scan :
      (S.elt -> S.elt list M.t -> S.elt list M.t * S.elt list option) ->
      (S.elt -> bool) -> S.elt -> S.elt list -> S.elt list M.t -> S.elt list
      M.t * S.elt list option **)

  (** [scan go ok u cs rest]: try the neighbours [cs] of [u], in turn, that
      [ok] allows, with [go], which searches on from each. The first to find
      a path stays first in what [rest] keeps for [u], so that the next
      search tries it again; those before it are dropped, and all of them
      if none finds one. *)
  let rec scan go0 ok u cs rest =
    match cs with
    | [] -> ((M.add u [] rest), None)
    | v :: cs' ->
      if ok v
      then let (rest', o) = go0 v rest in
           (match o with
            | Some p -> ((M.add u cs rest'), (Some (u :: p)))
            | None -> scan go0 ok u cs' rest')
      else scan go0 ok u cs' rest

  (** val dfs :
      (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int M.t -> flow ->
      S.elt -> int -> S.elt -> S.elt list M.t -> S.elt list M.t * S.elt list
      option **)

  (** [dfs wt nb lv f t fuel u rest]: a path from [u] to [t] in the level
      graph, depth first, at most [fuel] edges long, and what [rest] keeps
      then. *)
  let rec dfs wt nb lv f t0 fuel u rest =
    if same u t0
    then (rest, (Some (t0 :: [])))
    else ((fun fO fS n -> if n=0 then fO () else fS (n-1))
            (fun _ -> (rest, None))
            (fun n ->
            scan (dfs wt nb lv f t0 n) (usable lv wt f u) u
              (current rest nb u) rest)
            fuel)

  (** val block :
      (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int M.t -> int ->
      S.elt -> S.elt -> int -> flow -> S.elt list M.t -> flow * bool **)

  (** [block wt nb lv depth s t fuel f rest]: augment [f] along the paths of
      the level graph, at most [fuel] of them, until there is none: then
      [(f', true)]; [(f', false)] if [fuel] runs out first. *)
  let rec block wt nb lv depth s t0 fuel f rest =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> (f, false))
      (fun n ->
      let (rest', o) = dfs wt nb lv f t0 depth s rest in
      (match o with
       | Some p ->
         let es = pairs p in
         block wt nb lv depth s t0 n (augment f es (bottleneck wt f es)) rest'
       | None -> (f, true)))
      fuel

  (** val phases :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt -> W.t option) -> S.elt list M.t -> int
      -> S.elt -> S.elt -> int -> flow -> (flow, S.elt) outcome **)

  (** [phases visits vs wt nb na s t fuel f]: at most [fuel] phases of
      Dinitz's algorithm, each of at most [na + 1] paths. *)
  let rec phases visits0 vs wt nb na s t0 fuel f =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> Stopped f)
      (fun n ->
      let vis = visits0 vs (rsuccs wt nb f) s t0 in
      if List.exists (fun x -> same (snd x) t0) vis
      then let (f', b) =
             block wt nb (levels vis) (List.length vs) s t0 (Stdlib.Int.succ
               na) f M.empty
           in
           if b then phases visits0 vs wt nb na s t0 n f' else Stopped f'
      else Maximum (f, (List.map snd vis)))
      fuel

  (** val feasibleb :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t -> (S.elt ->
      S.elt -> W.t option) -> S.elt -> S.elt -> flow -> bool **)

  (** Every flow in [f] is at least [zero] and at most its capacity, and at
      every vertex but [s] and [t] what comes in goes out. *)
  let feasibleb vs succs pm wt s t0 f =
    (&&)
      (List.for_all (fun um ->
        List.for_all (fun vx ->
          (&&) (W.leb W.zero (snd vx))
            (W.leb (snd vx) (cap wt (fst um) (fst vx))))
          (M.bindings (snd um)))
        (M.bindings f))
      (List.for_all (fun v ->
        (||) ((||) (same v s) (same v t0))
          (eqw (sumw (succs v) (fget f v))
            (sumw (list_at pm v) (fun u -> fget f u v))))
        vs)

  (** val value :
      (S.elt -> S.elt list) -> S.elt list M.t -> flow -> S.elt -> W.t **)

  (** [value succs pm f s]: what leaves [s], less what comes back. *)
  let value succs pm f s =
    W.sub (sumw (succs s) (fget f s))
      (sumw (list_at pm s) (fun u -> fget f u s))

  (** val max_flow :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt list) -> (S.elt -> S.elt -> W.t option)
      -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome **)

  (** [max_flow visits vs succs wt s t f fuel]: a maximum flow from [s] to
      [t], from the flow [f], by at most [fuel] augmenting paths that
      [visits] finds. *)
  let max_flow visits0 vs succs wt s t0 f fuel =
    let pm = transpose vs succs in
    let vset = set_of vs in
    if (||)
         ((||) ((||) (same s t0) (Bool.not (S.mem s vset)))
           (Bool.not (S.mem t0 vset)))
         (Bool.not (feasibleb vs succs pm wt s t0 f))
    then Rejected
    else rounds visits0 vs wt (neighbours vs succs pm) s t0 fuel f

  (** val dinitz :
      (S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list) ->
      S.elt list -> (S.elt -> S.elt list) -> (S.elt -> S.elt -> W.t option)
      -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome **)

  (** [dinitz visits vs succs wt s t f fuel]: the same, by Dinitz's
      algorithm, at most [fuel] phases, with [visits] a breadth-first
      search. *)
  let dinitz visits0 vs succs wt s t0 f fuel =
    let pm = transpose vs succs in
    let vset = set_of vs in
    let nb = neighbours vs succs pm in
    if (||)
         ((||) ((||) (same s t0) (Bool.not (S.mem s vset)))
           (Bool.not (S.mem t0 vset)))
         (Bool.not (feasibleb vs succs pm wt s t0 f))
    then Rejected
    else phases visits0 vs wt nb
           (List.length (List.concat_map (list_at nb) vs)) s t0 fuel f
 end

module Layers =
 functor (S:SetSig) ->
 struct
  type item = S.elt option * S.elt

  (** val discover :
      S.elt -> (S.t * item list) -> S.elt -> S.t * item list **)

  let discover u st v =
    let (seen, nxt) = st in
    if S.mem v seen then st else ((S.add v seen), (((Some u), v) :: nxt))

  (** val explore :
      (S.elt -> S.elt list) -> S.elt -> (S.t * item list) -> S.elt ->
      S.t * item list **)

  let explore r t0 st u =
    if S.mem t0 (fst st)
    then st
    else (fun f l a -> List.fold_left  f a l) (discover u) (r u) st

  (** val grow :
      (S.elt -> S.elt list) -> S.elt -> int -> S.elt list -> S.t -> item list
      -> item list **)

  let rec grow r t0 fuel fr seen acc =
    (fun fO fS n -> if n=0 then fO () else fS (n-1))
      (fun _ -> acc)
      (fun fuel0 ->
      let (seen', nxt) =
        (fun f l a -> List.fold_left  f a l) (explore r t0) fr (seen, [])
      in
      (match nxt with
       | [] -> acc
       | _ :: _ ->
         if S.mem t0 seen'
         then List.append nxt acc
         else grow r t0 fuel0 (List.rev (List.map snd nxt)) seen'
                (List.append nxt acc)))
      fuel

  (** val visits :
      S.elt list -> (S.elt -> S.elt list) -> S.elt -> S.elt -> item list **)

  let visits vs r s t0 =
    List.rev
      (grow r t0 (List.length vs) (s :: []) (S.add s S.empty) ((None,
        s) :: []))
 end

(** Maximum flows in the graphs of [G], with weights [W] (which can be
    subtracted), and sets [S] and maps [M] of the vertices. For example, as
    ListImpl.v does:
    {v
    Module ZFlow := Flow.FlowLaws ZWeight NatSet NatMap NatView.
    v}
    [FlowLaws] takes the same arguments, with their laws, and has the
    proofs too; [Flow] has the code only. *)
module Flow =
 functor (W:PathGroupSig) ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:WeightedViewSig with type elt = S.elt) ->
 struct
  module A = Augmenting(W)(S)(M)

  module Bfs = Layers(S)

  module Dfs = Reach(S)(Lifo)

  (** A flow: for each [u], the flow of each [u -> v]. *)
  type flow = A.flow

  (** val no_flow : flow **)

  (** No flow anywhere. *)
  let no_flow =
    M.empty

  (** val flow_of : flow -> S.elt -> S.elt -> W.t **)

  (** [flow_of f u v]: the flow of [u -> v]; [zero] if [f] has none. *)
  let flow_of =
    A.fget

  (** val set_flow : flow -> S.elt -> S.elt -> W.t -> flow **)

  (** [set_flow f u v x]: [f], with [x] for the flow of [u -> v]. *)
  let set_flow =
    A.fset

  (** val edmonds_karp :
      W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome **)

  (** [edmonds_karp g s t f fuel]: a maximum flow from [s] to [t], from
      [f], by at most [fuel] shortest augmenting paths. Each takes
      [O(V + E)], with maps and sets whose operations take [O(log V)]
      more. *)
  let edmonds_karp g s t0 f fuel =
    A.max_flow Bfs.visits (G.vertices_of g) (G.succs_of g) (G.weight_of g) s
      t0 f fuel

  (** val ford_fulkerson :
      W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome **)

  (** [ford_fulkerson g s t f fuel]: the same, the paths found depth
      first. *)
  let ford_fulkerson g s t0 f fuel =
    A.max_flow Dfs.visits (G.vertices_of g) (G.succs_of g) (G.weight_of g) s
      t0 f fuel

  (** val dinitz :
      W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome **)

  (** [dinitz g s t f fuel]: a maximum flow from [s] to [t], from [f], by
      Dinitz's algorithm, in at most [fuel] phases. Each takes [O(V E)],
      with maps and sets whose operations take [O(log V)] more; [V] are
      always enough. *)
  let dinitz g s t0 f fuel =
    A.dinitz Bfs.visits (G.vertices_of g) (G.succs_of g) (G.weight_of g) s t0
      f fuel

  (** val value : W.t G.graph -> flow -> S.elt -> W.t **)

  (** [value g f s]: what leaves [s] in [f], less what comes back to it. *)
  let value g f s =
    A.value (G.succs_of g) (A.transpose (G.vertices_of g) (G.succs_of g)) f s

  (** val is_flow : W.t G.graph -> S.elt -> S.elt -> flow -> bool **)

  (** [is_flow g s t f]: whether [f] is a flow from [s] to [t]: within the
      capacities, and kept at every vertex but [s] and [t]. *)
  let is_flow g s t0 f =
    A.feasibleb (G.vertices_of g) (G.succs_of g)
      (A.transpose (G.vertices_of g) (G.succs_of g)) (G.weight_of g) s t0 f
 end

(** The nodes of the unit network: the source, the sink, and a left and a
    right copy of each vertex. *)
type 'v node =
| Src
| Snk
| Lft of 'v
| Rgt of 'v

(** The capacities of the unit network: weights that can be subtracted
    ([PathGroupSig]), with [one], the capacity of each of its pairs. *)
module type UnitGroupSig =
 sig
  type t

  val zero : t

  val add : t -> t -> t

  val leb : t -> t -> bool

  val sub : t -> t -> t

  val one : t
 end

(** A set of nodes: whether it has the source, the sink, and the sets of
    vertices whose left and right copies it has. *)
module NodeSet =
 functor (S:SetSig) ->
 struct
  type elt = S.elt node

  type nodes_set = { has_src : bool; has_snk : bool; lfts : S.t; rgts : S.t }

  (** val has_src : nodes_set -> bool **)

  let has_src n =
    n.has_src

  (** val has_snk : nodes_set -> bool **)

  let has_snk n =
    n.has_snk

  (** val lfts : nodes_set -> S.t **)

  let lfts n =
    n.lfts

  (** val rgts : nodes_set -> S.t **)

  let rgts n =
    n.rgts

  type t = nodes_set

  (** val empty : t **)

  let empty =
    { has_src = false; has_snk = false; lfts = S.empty; rgts = S.empty }

  (** val add : elt -> t -> t **)

  let add x s =
    match x with
    | Src ->
      { has_src = true; has_snk = s.has_snk; lfts = s.lfts; rgts = s.rgts }
    | Snk ->
      { has_src = s.has_src; has_snk = true; lfts = s.lfts; rgts = s.rgts }
    | Lft v ->
      { has_src = s.has_src; has_snk = s.has_snk; lfts = (S.add v s.lfts);
        rgts = s.rgts }
    | Rgt v ->
      { has_src = s.has_src; has_snk = s.has_snk; lfts = s.lfts; rgts =
        (S.add v s.rgts) }

  (** val remove : elt -> t -> t **)

  let remove x s =
    match x with
    | Src ->
      { has_src = false; has_snk = s.has_snk; lfts = s.lfts; rgts = s.rgts }
    | Snk ->
      { has_src = s.has_src; has_snk = false; lfts = s.lfts; rgts = s.rgts }
    | Lft v ->
      { has_src = s.has_src; has_snk = s.has_snk; lfts = (S.remove v s.lfts);
        rgts = s.rgts }
    | Rgt v ->
      { has_src = s.has_src; has_snk = s.has_snk; lfts = s.lfts; rgts =
        (S.remove v s.rgts) }

  (** val mem : elt -> t -> bool **)

  let mem x s =
    match x with
    | Src -> s.has_src
    | Snk -> s.has_snk
    | Lft v -> S.mem v s.lfts
    | Rgt v -> S.mem v s.rgts

  (** val elements : t -> elt list **)

  let elements s =
    List.append (if s.has_src then Src :: [] else [])
      (List.append (if s.has_snk then Snk :: [] else [])
        (List.append (List.map (fun x -> Lft x) (S.elements s.lfts))
          (List.map (fun x -> Rgt x) (S.elements s.rgts))))
 end

(** A map from nodes: what the source and the sink are bound to, and the
    maps from the vertices for their left and right copies. *)
module NodeMap =
 functor (M:MapSig) ->
 struct
  type key = M.key node

  type 'a nodes_map = { at_src : 'a option; at_snk : 'a option;
                        at_lft : 'a M.t; at_rgt : 'a M.t }

  (** val at_src : 'a1 nodes_map -> 'a1 option **)

  let at_src n =
    n.at_src

  (** val at_snk : 'a1 nodes_map -> 'a1 option **)

  let at_snk n =
    n.at_snk

  (** val at_lft : 'a1 nodes_map -> 'a1 M.t **)

  let at_lft n =
    n.at_lft

  (** val at_rgt : 'a1 nodes_map -> 'a1 M.t **)

  let at_rgt n =
    n.at_rgt

  type 'x t = 'x nodes_map

  (** val empty : 'a1 t **)

  let empty =
    { at_src = None; at_snk = None; at_lft = M.empty; at_rgt = M.empty }

  (** val add : key -> 'a1 -> 'a1 t -> 'a1 t **)

  let add k v m =
    match k with
    | Src ->
      { at_src = (Some v); at_snk = m.at_snk; at_lft = m.at_lft; at_rgt =
        m.at_rgt }
    | Snk ->
      { at_src = m.at_src; at_snk = (Some v); at_lft = m.at_lft; at_rgt =
        m.at_rgt }
    | Lft x ->
      { at_src = m.at_src; at_snk = m.at_snk; at_lft = (M.add x v m.at_lft);
        at_rgt = m.at_rgt }
    | Rgt x ->
      { at_src = m.at_src; at_snk = m.at_snk; at_lft = m.at_lft; at_rgt =
        (M.add x v m.at_rgt) }

  (** val remove : key -> 'a1 t -> 'a1 t **)

  let remove k m =
    match k with
    | Src ->
      { at_src = None; at_snk = m.at_snk; at_lft = m.at_lft; at_rgt =
        m.at_rgt }
    | Snk ->
      { at_src = m.at_src; at_snk = None; at_lft = m.at_lft; at_rgt =
        m.at_rgt }
    | Lft x ->
      { at_src = m.at_src; at_snk = m.at_snk; at_lft = (M.remove x m.at_lft);
        at_rgt = m.at_rgt }
    | Rgt x ->
      { at_src = m.at_src; at_snk = m.at_snk; at_lft = m.at_lft; at_rgt =
        (M.remove x m.at_rgt) }

  (** val find_opt : key -> 'a1 t -> 'a1 option **)

  let find_opt k m =
    match k with
    | Src -> m.at_src
    | Snk -> m.at_snk
    | Lft x -> M.find_opt x m.at_lft
    | Rgt x -> M.find_opt x m.at_rgt

  (** val binding : key -> 'a1 option -> (key * 'a1) list **)

  let binding k = function
  | Some v -> (k, v) :: []
  | None -> []

  (** val bindings : 'a1 t -> (key * 'a1) list **)

  let bindings m =
    List.append (binding Src m.at_src)
      (List.append (binding Snk m.at_snk)
        (List.append
          (List.map (fun p -> ((Lft (fst p)), (snd p))) (M.bindings m.at_lft))
          (List.map (fun p -> ((Rgt (fst p)), (snd p))) (M.bindings m.at_rgt))))
 end

(** [max_matching vs succs ls], for the graph with vertices [vs] and
    successors [succs], from sets [S] and maps [M] of its vertices. For
    example, as ListImpl.v does:
    {v
    Module NatFlowMatching := FlowMatching.FlowMatchingLaws NatSet NatMap.
    v}
    [FlowMatchingLaws] takes the integers for [W], with [1] for [one]. *)
module FlowMatching =
 functor (W:UnitGroupSig) ->
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  module NS = NodeSet(S)

  module NM = NodeMap(M)

  module A = Augmenting(W)(NS)(NM)

  module Bfs = Layers(NS)

  (** val set_of : S.elt list -> S.t **)

  let set_of l =
    (fun f l a -> List.fold_left  f a l) (fun s x -> S.add x s) l S.empty

  (** val adjacency : S.elt list -> (S.elt -> S.elt list) -> S.t M.t **)

  (** For each vertex, the set of its successors. *)
  let adjacency vs succs =
    (fun f l a -> List.fold_left  f a l) (fun m u ->
      M.add u (set_of (succs u)) m) vs M.empty

  (** val unit_nodes : S.elt list -> S.elt node list **)

  (** The unit network (HallFlow.v): its nodes, its pairs, and their
      capacities, [one] each. *)
  let unit_nodes vs =
    Src :: (Snk :: (List.append (List.map (fun x -> Lft x) vs)
                     (List.map (fun x -> Rgt x) vs)))

  (** val unit_succs :
      (S.elt -> S.elt list) -> S.elt list -> S.elt node -> S.elt node list **)

  let unit_succs succs ls = function
  | Src -> List.map (fun x -> Lft x) ls
  | Snk -> []
  | Lft l -> List.map (fun x -> Rgt x) (succs l)
  | Rgt _ -> Snk :: []

  (** val unit_weight :
      S.t -> S.t -> S.t M.t -> S.elt node -> S.elt node -> W.t option **)

  let unit_weight vset lset adj u v =
    match u with
    | Src ->
      (match v with
       | Lft l -> if S.mem l lset then Some W.one else None
       | _ -> None)
    | Snk -> None
    | Lft l ->
      (match v with
       | Rgt r ->
         (match M.find_opt l adj with
          | Some rs -> if S.mem r rs then Some W.one else None
          | None -> None)
       | _ -> None)
    | Rgt r ->
      (match v with
       | Snk -> if S.mem r vset then Some W.one else None
       | _ -> None)

  (** val matched :
      (S.elt -> S.elt list) -> S.elt list -> A.flow -> (S.elt * S.elt) list **)

  (** The pairs [(l, r)] with a flow of [one] along [Lft l -> Rgt r]. *)
  let matched succs ls f =
    List.concat_map (fun l ->
      List.map (fun r -> (l, r))
        (List.filter (fun r -> A.eqw (A.fget f (Lft l) (Rgt r)) W.one)
          (succs l)))
      ls

  (** A flow of the unit network. *)
  type flow = A.flow

  (** val no_flow : flow **)

  (** No flow. *)
  let no_flow =
    NM.empty

  (** val max_flow_from :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list -> flow -> (flow,
      S.elt node) outcome **)

  (** [max_flow_from vs succs ls f]: Dinitz's algorithm on the unit
      network, from the flow [f], with as many phases as are proved
      enough. Algorithms that keep a matching up to date as the graph
      changes (OnlineMatching.v) start it from the flow they
      had. *)
  let max_flow_from vs succs ls f =
    let nodes = unit_nodes vs in
    A.dinitz Bfs.visits nodes (unit_succs succs ls)
      (unit_weight (set_of vs) (set_of ls) (adjacency vs succs)) Src Snk f
      (List.length nodes)

  (** val max_matching :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list -> (S.elt * S.elt)
      list **)

  (** [max_matching vs succs ls]: a matching with as many pairs from [ls]
      as any, read off a maximum flow of the unit network. [ls] should be
      vertices, each once. It takes [V] phases of Dinitz's algorithm at
      most, with [O(log V)] more for the sets and maps. *)
  let max_matching vs succs ls =
    match max_flow_from vs succs ls no_flow with
    | Maximum (f, _) -> matched succs ls f
    | _ -> []
 end

module OnlineFlow =
 functor (W:PathGroupSig) ->
 functor (S:SetSig) ->
 functor (G:DirectedSig with type elt = S.elt) ->
 functor (F:sig
  type flow

  val no_flow : flow

  val dinitz :
    W.t G.graph -> S.elt -> S.elt -> flow -> int -> (flow, S.elt) outcome
 end) ->
 struct
  (** A network: a graph, whose weights are the capacities, a source, a
      sink, and what Dinitz's algorithm gave for them. *)
  type t = { graph : W.t G.graph; source : S.elt; sink : S.elt;
             result : (F.flow, S.elt) outcome }

  (** val graph : t -> W.t G.graph **)

  let graph t0 =
    t0.graph

  (** val source : t -> S.elt **)

  let source t0 =
    t0.source

  (** val sink : t -> S.elt **)

  let sink t0 =
    t0.sink

  (** val result : t -> (F.flow, S.elt) outcome **)

  let result t0 =
    t0.result

  (** val current : (F.flow, S.elt) outcome -> F.flow **)

  (** The flow of a result; [no_flow] if it has none. *)
  let current = function
  | Maximum (f, _) -> f
  | Stopped f -> f
  | Rejected -> F.no_flow

  (** val phases : W.t G.graph -> int **)

  (** As many phases as Dinitz's algorithm needs: [V] ([dinitz_total],
      Flow.v). *)
  let phases g =
    List.length (G.vertices_of g)

  (** val solve :
      W.t G.graph -> S.elt -> S.elt -> F.flow -> (F.flow, S.elt) outcome **)

  (** Dinitz's algorithm on [g] from the flow [f]; from nothing if [f] is
      not a flow of [g]. *)
  let solve g s t0 f =
    match F.dinitz g s t0 f (phases g) with
    | Rejected -> F.dinitz g s t0 F.no_flow (phases g)
    | x -> x

  (** val create : W.t G.graph -> S.elt -> S.elt -> t **)

  (** [create g src snk]: the network [g] from [src] to [snk], with a
      maximum flow. *)
  let create g src snk =
    { graph = g; source = src; sink = snk; result =
      (solve g src snk F.no_flow) }

  (** val update : W.t G.graph -> t -> t **)

  (** [update g n]: the network [n], with the graph [g] instead, and a
      maximum flow found from the one [n] had. *)
  let update g n =
    { graph = g; source = n.source; sink = n.sink; result =
      (solve g n.source n.sink (current n.result)) }

  (** val add_vertex : S.elt -> t -> t **)

  (** [add_vertex v n]: [n] with the vertex [v]. *)
  let add_vertex v n =
    update (G.add_vertex v n.graph) n

  (** val add_edge : S.elt -> S.elt -> t -> t **)

  (** [add_edge u v n]: [n] with the edge [u -> v], with no capacity until it
      has a weight. *)
  let add_edge u v n =
    update (G.add_edge u v n.graph) n

  (** val add_weight : W.t -> S.elt -> S.elt -> t -> t **)

  (** [add_weight w u v n]: [n] with the capacity [w] on [u -> v]. More than
      it had, the flow goes on from where it was; less, it may start again. *)
  let add_weight w u v n =
    update (G.add_weight w u v n.graph) n

  (** val remove_vertex : S.elt -> t -> t **)

  (** [remove_vertex v n]: [n] without [v] and its edges. *)
  let remove_vertex v n =
    update (G.remove_vertex v n.graph) n

  (** val remove_edge : S.elt -> S.elt -> t -> t **)

  (** [remove_edge u v n]: [n] without the edge [u -> v]. *)
  let remove_edge u v n =
    update (G.remove_edge u v n.graph) n
 end

module OnlineMatching =
 functor (S:SetSig) ->
 functor (U:UndirectedSig with type elt = S.elt) ->
 functor (FM:sig
  type flow

  val no_flow : flow

  val max_flow_from :
    S.elt list -> (S.elt -> S.elt list) -> S.elt list -> flow -> (flow, S.elt
    node) outcome

  val matched :
    (S.elt -> S.elt list) -> S.elt list -> flow -> (S.elt * S.elt) list
 end) ->
 struct
  (** A graph, the side to match, as a set, and the flow of its unit
      network that the matching is read from. *)
  type 'w t = { graph : 'w U.graph; side : S.t; current : FM.flow }

  (** val graph : 'a1 t -> 'a1 U.graph **)

  let graph t0 =
    t0.graph

  (** val side : 'a1 t -> S.t **)

  let side t0 =
    t0.side

  (** val current : 'a1 t -> FM.flow **)

  let current t0 =
    t0.current

  (** val lefts : 'a1 U.graph -> S.t -> S.elt list **)

  (** The vertices of the side that are vertices of [g], each once. *)
  let lefts g sd =
    List.filter (fun l -> U.has_vertex g l) (S.elements sd)

  (** val solve : 'a1 U.graph -> S.t -> FM.flow -> FM.flow **)

  (** A maximum flow of the unit network of [g] and [sd], from [f]; from
      nothing if [f] is not a flow of it. *)
  let solve g sd f =
    let vs = U.vertices_of g in
    let ls = lefts g sd in
    (match FM.max_flow_from vs (U.neighbours_of g) ls f with
     | Maximum (f', _) -> f'
     | _ ->
       (match FM.max_flow_from vs (U.neighbours_of g) ls FM.no_flow with
        | Maximum (f', _) -> f'
        | _ -> FM.no_flow))

  (** val set_of : S.elt list -> S.t **)

  let set_of l =
    (fun f l a -> List.fold_left  f a l) (fun s x -> S.add x s) l S.empty

  (** val create : 'a1 U.graph -> S.elt list -> 'a1 t **)

  (** [create g ls]: the graph [g], to match the vertices of [ls]. *)
  let create g ls =
    let sd = set_of ls in
    { graph = g; side = sd; current = (solve g sd FM.no_flow) }

  (** val update : 'a1 U.graph -> S.t -> 'a1 t -> 'a1 t **)

  (** [update g sd n]: [n], with the graph [g] and the side [sd] instead,
      and a maximum matching found from the one [n] had. *)
  let update g sd n =
    { graph = g; side = sd; current = (solve g sd n.current) }

  (** val add_vertex : S.elt -> 'a1 t -> 'a1 t **)

  (** [add_vertex v n]: [n] with the vertex [v]. *)
  let add_vertex v n =
    update (U.add_vertex v n.graph) n.side n

  (** val add_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t **)

  (** [add_edge u v n]: [n] with the edge [u - v]. *)
  let add_edge u v n =
    update (U.add_edge u v n.graph) n.side n

  (** val add_left : S.elt -> 'a1 t -> 'a1 t **)

  (** [add_left l n]: [n], with [l] on the side to match. *)
  let add_left l n =
    update n.graph (S.add l n.side) n

  (** val remove_vertex : S.elt -> 'a1 t -> 'a1 t **)

  (** [remove_vertex v n]: [n] without [v] and its edges. *)
  let remove_vertex v n =
    update (U.remove_vertex v n.graph) n.side n

  (** val remove_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t **)

  (** [remove_edge u v n]: [n] without the edge [u - v]. *)
  let remove_edge u v n =
    update (U.remove_edge u v n.graph) n.side n

  (** val remove_left : S.elt -> 'a1 t -> 'a1 t **)

  (** [remove_left l n]: [n], with [l] no longer on the side to match. *)
  let remove_left l n =
    update n.graph (S.remove l n.side) n

  (** val matching : 'a1 t -> (S.elt * S.elt) list **)

  (** The matching: the pairs [(l, r)], [l] on the side, [r] a neighbour of
      it, no vertex twice on the left nor twice on the right, and as many as
      can be. *)
  let matching n =
    FM.matched (U.neighbours_of n.graph) (lefts n.graph n.side) n.current
 end
