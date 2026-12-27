(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/scc/Scc.v and OnlineConnectivity.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Strongly connected components, over a view of a graph.

    Tarjan's algorithm (Tarjan.v) and Kosaraju's (Kosaraju.v), over the view
    of a graph (model/View.v), giving the same thing: the strongly connected
    components, each as the list of its vertices, in a topological order:
    an edge goes from a component to the same one or to one after it.

    With them:
    - [index cs]: for each vertex, the position of its component in [cs],
      from 0;
    - [condense g cs]: the edges between components, as pairs of positions
      [(i, j)]: the graph of the components, which has no cycle. A pair
      comes once for each edge of [g] between the two, so it may come more
      than once.

    - [Components] is the code, extracted to OCaml.
    - [ComponentsLaws] proves it, for every graph [g] that keeps the laws of
      the view:
      - [tarjan_spec], [kosaraju_spec]: each gives the [components] of [g]
        (Strong.v): two vertices are in the same list exactly when each
        reaches the other ([components_spec]);
      - [agree]: they give the same components, each with the same vertices,
        maybe in another order;
      - [index_spec]: [index] gives the position of the component of a
        vertex;
      - [condense_spec], [condense_forward]: [condense] has the pair [(i, j)]
        exactly when an edge goes from component [i] to another, [j]; and
        then [i < j].

    An undirected graph holds each edge as two arcs, one each way: its
    components are its connected components. *)

module type EqSig = Sigs.EqSig

module type SetSig = Sigs.SetSig

module type MapSig = Sigs.MapSig

module type UndirectedSig = Sigs.UndirectedSig

module type ViewSig = Sigs.ViewSig

(** With sets [S] of vertices, and maps [M] from them. *)
module Kosaraju =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** val scan :
      (S.elt -> S.t -> S.elt list -> S.t * S.elt list) -> S.elt list -> S.t
      -> S.elt list -> S.t * S.elt list **)

  (** [scan next ws seen acc]: search from each vertex of [ws] that is not
      in [seen], with [next]. [acc] lists the vertices done. *)
  let rec scan next ws seen acc =
    match ws with
    | [] -> (seen, acc)
    | w :: ws0 ->
      if S.mem w seen
      then scan next ws0 seen acc
      else let (seen0, acc0) = next w seen acc in scan next ws0 seen0 acc0

  (** val visit :
      (S.elt -> S.elt list) -> S.elt list -> S.elt -> S.t -> S.elt list ->
      S.t * S.elt list **)

  (** [visit succs fuel v seen acc]: search from [v], then list [v] in front
      of what is done. [fuel] is a list as long as the search can still go
      deep: only its length is used, to show that the search ends. *)
  let rec visit succs fuel v seen acc =
    match fuel with
    | [] -> (seen, acc)
    | _ :: fuel0 ->
      let (seen0, acc0) =
        scan (visit succs fuel0) (succs v) (S.add v seen) acc
      in
      (seen0, (v :: acc0))

  (** val finish_order : S.elt list -> (S.elt -> S.elt list) -> S.elt list **)

  (** [finish_order vs succs]: the vertices [vs], each listed when the search
      is done with it, the last one first. *)
  let finish_order vs succs =
    snd (scan (visit succs vs) vs S.empty [])

  (** val preds_in : S.elt list M.t -> S.elt -> S.elt list **)

  (** The vertices [t] has an edge from to [v]. *)
  let preds_in t0 v =
    match M.find_opt v t0 with
    | Some l -> l
    | None -> []

  (** val add_arc : S.elt -> S.elt list M.t -> S.elt -> S.elt list M.t **)

  (** [t], with the edge [u -> v] the other way. *)
  let add_arc u t0 v =
    M.add v (u :: (preds_in t0 v)) t0

  (** val transpose :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list M.t **)

  (** [transpose vs succs]: for each vertex, those with an edge to it. *)
  let transpose vs succs =
    (fun f l a -> List.fold_left  f a l) (fun t0 u ->
      (fun f l a -> List.fold_left  f a l) (add_arc u) (succs u) t0) vs
      M.empty

  (** val skip : S.t -> S.elt list -> (S.elt * S.elt list) option **)

  (** [skip seen todo]: the first vertex of [todo] not in [seen], and what
      comes after it. *)
  let rec skip seen = function
  | [] -> None
  | x :: todo0 -> if S.mem x seen then skip seen todo0 else Some (x, todo0)

  (** val grab :
      (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t -> S.elt list
      -> S.t * S.elt list **)

  (** [grab preds fuel todo seen acc]: the vertices not in [seen] that reach
      one of [todo] without going through [seen], in front of [acc], and
      [seen] with them. [fuel] is as long as the number of vertices that can
      still be found. *)
  let rec grab preds fuel todo seen acc =
    match fuel with
    | [] -> (seen, acc)
    | _ :: fuel0 ->
      (match skip seen todo with
       | Some p ->
         let (x, todo0) = p in
         grab preds fuel0 (List.append (preds x) todo0) (S.add x seen)
           (x :: acc)
       | None -> (seen, acc))

  (** val assign :
      (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t -> S.elt list
      list -> S.elt list list **)

  (** [assign preds vs order seen out]: through [order], each vertex not in
      [seen] starts a component, in front of [out]. *)
  let rec assign preds vs order seen out =
    match order with
    | [] -> out
    | u :: order0 ->
      if S.mem u seen
      then assign preds vs order0 seen out
      else let (seen0, c) = grab preds vs (u :: []) seen [] in
           assign preds vs order0 seen0 (c :: out)

  (** val kosaraju :
      S.elt list -> (S.elt -> S.elt list) -> S.elt list list **)

  (** [kosaraju vs succs]: the strongly connected components of the graph
      with the vertices [vs] and the successors [succs], in a topological
      order. *)
  let kosaraju vs succs =
    List.rev
      (assign (preds_in (transpose vs succs)) vs (finish_order vs succs)
        S.empty [])
 end

(** With sets [S] of vertices, and maps [M] from them. *)
module Tarjan =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 struct
  (** The state of the search: the number of each vertex reached, the stack
      with the number of each vertex on it, the last on top, the vertices in
      a component, the components, the last out first, and the next
      number. *)
  type env = (((int M.t * (S.elt * int) list) * S.t) * S.elt list list) * int

  (** val mkEnv :
      int M.t -> (S.elt * int) list -> S.t -> S.elt list list -> int -> env **)

  let mkEnv ix st pl cs n =
    ((((ix, st), pl), cs), n)

  (** val index : env -> int M.t **)

  let index e =
    fst (fst (fst (fst e)))

  (** val stack : env -> (S.elt * int) list **)

  let stack e =
    snd (fst (fst (fst e)))

  (** val placed : env -> S.t **)

  let placed e =
    snd (fst (fst e))

  (** val comps : env -> S.elt list list **)

  let comps e =
    snd (fst e)

  (** val count : env -> int **)

  let count =
    snd

  (** val pop :
      int -> (S.elt * int) list -> S.elt list -> S.t -> (S.elt
      list * (S.elt * int) list) * S.t **)

  (** [pop k st c pl]: the vertices on top of [st] numbered [k] or more, in
      front of [c], the rest of [st], and [pl] with those vertices. *)
  let rec pop k st c pl =
    match st with
    | [] -> ((c, []), pl)
    | p :: st' ->
      let (x, i) = p in
      if (<=) k i then pop k st' (x :: c) (S.add x pl) else ((c, st), pl)

  (** val scan :
      (S.elt -> env -> int * env) -> S.elt list -> int -> env -> int * env **)

  (** [scan next ws m e]: follow the edges to each of [ws]. [next] searches
      from a vertex not reached yet. [m] is the least number found so far. *)
  let rec scan next ws m e =
    match ws with
    | [] -> (m, e)
    | w :: ws0 ->
      (match M.find_opt w (index e) with
       | Some i ->
         if S.mem w (placed e)
         then scan next ws0 m e
         else scan next ws0 (Stdlib.min m i) e
       | None -> let (m', e') = next w e in scan next ws0 (Stdlib.min m m') e')

  (** val visit :
      (S.elt -> S.elt list) -> S.elt list -> S.elt -> env -> int * env **)

  (** [visit succs fuel v e]: number [v], put it on the stack, search from
      it, and give [low]. If [low] is the number of [v], the vertices on the
      stack from [v] up are a component. [fuel] is a list as long as the
      search can still go deep: only its length is used, to show that the
      search ends. *)
  let rec visit succs fuel v e =
    match fuel with
    | [] -> ((count e), e)
    | _ :: fuel0 ->
      let k = count e in
      let e1 =
        mkEnv (M.add v k (index e)) ((v, k) :: (stack e)) (placed e)
          (comps e) (Stdlib.Int.succ k)
      in
      let (m, e2) = scan (visit succs fuel0) (succs v) k e1 in
      if (<) m k
      then (m, e2)
      else let (p, pl) = pop k (stack e2) [] (placed e2) in
           let (c, st) = p in
           (k, (mkEnv (index e2) st pl (c :: (comps e2)) (count e2)))

  (** val start : env **)

  (** Nothing reached yet. *)
  let start =
    mkEnv M.empty [] S.empty [] 0

  (** val tarjan : S.elt list -> (S.elt -> S.elt list) -> S.elt list list **)

  (** [tarjan vs succs]: the strongly connected components of the graph with
      the vertices [vs] and the successors [succs], in a topological order. *)
  let tarjan vs succs =
    comps (snd (scan (visit succs vs) vs 0 start))
 end

(** The components of the graphs of [G], with sets [S] and maps [M] of its
    vertices. From OCaml, use [Scc.Make]. *)
module Components =
 functor (S:SetSig) ->
 functor (M:MapSig with type key = S.elt) ->
 functor (G:ViewSig with type elt = S.elt) ->
 struct
  module K = Kosaraju(S)(M)

  module T = Tarjan(S)(M)

  (** val tarjan : 'a1 G.graph -> S.elt list list **)

  (** [tarjan g]: the strongly connected components of [g], in a
      topological order, by Tarjan's algorithm. *)
  let tarjan g =
    T.tarjan (G.vertices_of g) (G.succs_of g)

  (** val kosaraju : 'a1 G.graph -> S.elt list list **)

  (** [kosaraju g]: the same, by Kosaraju's algorithm. *)
  let kosaraju g =
    K.kosaraju (G.vertices_of g) (G.succs_of g)

  (** val add_all : int -> int M.t -> S.elt list -> int M.t **)

  (** [m] with each vertex of [c] at [i]. *)
  let add_all i m c =
    (fun f l a -> List.fold_left  f a l) (fun m0 x -> M.add x i m0) c m

  (** val index : S.elt list list -> int M.t **)

  (** [index cs]: each vertex at the position of its list in [cs], from 0. *)
  let index cs =
    fst
      ((fun f l a -> List.fold_left  f a l) (fun acc c ->
        ((add_all (snd acc) (fst acc) c), (Stdlib.Int.succ (snd acc)))) cs
        (M.empty, 0))

  (** val out_pairs : int M.t -> int -> S.elt list -> (int * int) list **)

  (** The pairs [(i, j)] for the edges from [x], at [i], to a vertex in
      another list, at [j]. *)
  let out_pairs ix i ys =
    (fun f a l -> List.fold_right f l a) (fun y acc ->
      match M.find_opt y ix with
      | Some j -> if (=) i j then acc else (i, j) :: acc
      | None -> acc) [] ys

  (** val condense : 'a1 G.graph -> int M.t -> (int * int) list **)

  (** [condense g cs]: a pair [(i, j)] for each edge of [g] from a vertex at
      [i] to one at another position [j], with [ix = index cs]. *)
  let condense g ix =
    List.concat_map (fun x ->
      match M.find_opt x ix with
      | Some i -> out_pairs ix i (G.succs_of g x)
      | None -> []) (G.vertices_of g)
 end

(** Connectivity in the graphs of [U], with the union-find [UF] of their
    vertices, whose equality is [E]. *)
module Connectivity =
 functor (U:UndirectedSig) ->
 functor (E:EqSig with type t = U.elt) ->
 functor (UF:sig
  type t

  val empty : t

  val add : E.t -> t -> t

  val mem : E.t -> t -> bool

  val find : E.t -> t -> E.t option

  val union : E.t -> E.t -> t -> t

  val same : E.t -> E.t -> t -> bool

  val compress : E.t -> t -> t

  val elements : t -> E.t list

  val count : t -> int

  val depth : E.t -> t -> int

  val invb : t -> bool
 end) ->
 struct
  (** A graph, and the union-find of its connected parts. *)
  type 'w t = { graph : 'w U.graph; classes : UF.t }

  (** val graph : 'a1 t -> 'a1 U.graph **)

  let graph t0 =
    t0.graph

  (** val classes : 'a1 t -> UF.t **)

  let classes t0 =
    t0.classes

  (** val empty : 'a1 t **)

  (** No vertices. *)
  let empty =
    { graph = U.empty; classes = UF.empty }

  (** val add_vertex : U.elt -> 'a1 t -> 'a1 t **)

  (** [add_vertex v c]: [c] with the vertex [v], in a part of its own if it
      is new. *)
  let add_vertex v c =
    { graph = (U.add_vertex v c.graph); classes = (UF.add v c.classes) }

  (** val add_edge : U.elt -> U.elt -> 'a1 t -> 'a1 t **)

  (** [add_edge u v c]: [c] with the edge [u - v], which joins the parts of
      [u] and [v]; [c] if either is not a vertex. *)
  let add_edge u v c =
    { graph = (U.add_edge u v c.graph); classes = (UF.union u v c.classes) }

  (** val add_weight : 'a1 -> U.elt -> U.elt -> 'a1 t -> 'a1 t **)

  (** [add_weight w u v c]: the same, with the weight [w] on the edge. *)
  let add_weight w u v c =
    { graph = (U.add_weight w u v c.graph); classes =
      (UF.union u v c.classes) }

  (** val classes_of : 'a1 U.graph -> UF.t **)

  (** The union-find of the parts of [g]: each vertex, then each edge. *)
  let classes_of g =
    (fun f l a -> List.fold_left  f a l) (fun uf e ->
      UF.union (fst e) (snd e) uf) (U.edges_of g)
      ((fun f l a -> List.fold_left  f a l) (fun uf v -> UF.add v uf)
        (U.vertices_of g) UF.empty)

  (** val of_graph : 'a1 U.graph -> 'a1 t **)

  (** [of_graph g]: [g], with its parts, in time [O(V + E)] unions. *)
  let of_graph g =
    { graph = g; classes = (classes_of g) }

  (** val remove_vertex : U.elt -> 'a1 t -> 'a1 t **)

  (** [remove_vertex v c]: [c] without [v] and its edges. The parts are
      found again, as [of_graph] does. *)
  let remove_vertex v c =
    of_graph (U.remove_vertex v c.graph)

  (** val remove_edge : U.elt -> U.elt -> 'a1 t -> 'a1 t **)

  (** [remove_edge u v c]: [c] without the edge [u - v]. The parts are found
      again, as [of_graph] does. *)
  let remove_edge u v c =
    of_graph (U.remove_edge u v c.graph)

  (** val connected : 'a1 t -> U.elt -> U.elt -> bool **)

  (** [connected c x y]: whether [x] is a vertex and a walk joins it to
      [y]. *)
  let connected c x y =
    UF.same x y c.classes

  (** val representative : 'a1 t -> U.elt -> U.elt option **)

  (** [representative c x]: a vertex of the part of [x], the same for the
      whole part; [None] if [x] is not a vertex. *)
  let representative c x =
    UF.find x c.classes

  (** val count : 'a1 t -> int **)

  (** The number of parts. *)
  let count c =
    UF.count c.classes
 end
