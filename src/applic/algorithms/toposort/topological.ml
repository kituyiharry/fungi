(* Generated in rocq-fungi by src/extract/Extract.v, from
   src/theory/algo/toposort/TopoSort.v and OnlineTopoSort.v.
   Do not edit: change the Rocq model there and rebuild. *)
[@@@warning "-a"]

(** Topological sort.

    A topological order of a directed graph lists each of its vertices once,
    with every edge going forward: if there is an edge [u -> v], [u] comes
    before [v]. A graph has one exactly when it has no cycle, when it is a
    DAG.

    - [topo_order g l]: [l] is a topological order of [g], with [forward]
      from Cycle.v.
    - [Order] is the sort. It is the search of FindCycle.v, which lists each
      vertex when everything after it is listed, the order of
      [Graph.toposort]. If the search finds a cycle, that cycle shows that
      there is no order.
    - [TopoSort] runs it on any graph that has the view of View.v. Its
      [toposort] gives an order, or a cycle.

    What is proved, for every well-formed graph of any lawful representation,
    with [cycle] and [acyclic] from Cycle.v:
    - [topo_order_acyclic]: a graph with a topological order is a DAG;
    - [forward_reaches]: in a topological order, every vertex that can be
      reached from [x] comes after [x];
    - [toposort_sorted] and [toposort_cycle]: the sort gives a topological
      order, or a cycle;
    - [order_sound], [order_none] and [order_spec]: the same, for [order],
      which gives the order alone;
    - [dag_iff_order]: so a graph is a DAG exactly when it has a topological
      order.

    [TopoSortLaws] states these for the extracted functions.

    The order follows the arcs of the view. An undirected graph holds each
    edge as two arcs, one each way, so one with an edge has no order: its
    [toposort] gives a cycle of two vertices, the two ends of an edge. *)

module type SetSig = Sigs.SetSig

module type DirectedSig = Sigs.DirectedSig

module type ViewSig = Sigs.ViewSig

(** What a search gives: a cycle, or the set of vertices that are done with
    the list of them, each listed when everything after it is: the last one
    done first. *)
type ('v, 't) outcome =
| Found of 'v list
| Clear of 't * 'v list

(** The search, with sets [S] of vertices. *)
module Search =
 functor (S:SetSig) ->
 struct
  (** val upto : S.t -> S.elt list -> S.elt list -> S.elt list **)

  (** [upto s path acc]: the vertices of [path] up to the first one in [s],
      reversed, in front of [acc]. *)
  let rec upto s path acc =
    match path with
    | [] -> acc
    | x :: path0 -> if S.mem x s then x :: acc else upto s path0 (x :: acc)

  (** val scan :
      (S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome) -> S.elt list ->
      S.t -> S.t -> S.elt list -> S.t -> S.elt list -> (S.elt, S.t) outcome **)

  (** [scan next path on up ws done acc]: follow the edges from the first
      vertex of [path] to each of [ws]. [next] searches from a vertex not seen
      yet. The set [on] has the vertices of [path]. The set [up] has the vertex
      to pass over, if there is one. [done] has the vertices that are done,
      and [acc] lists them. *)
  let rec scan next path on up ws done0 acc =
    match ws with
    | [] -> Clear (done0, acc)
    | w :: ws0 ->
      if (||) (S.mem w up) (S.mem w done0)
      then scan next path on up ws0 done0 acc
      else if S.mem w on
           then Found (upto (S.add w S.empty) path [])
           else (match next w done0 acc with
                 | Found c -> Found c
                 | Clear (done1, acc0) -> scan next path on up ws0 done1 acc0)

  (** val visit :
      View.kind -> (S.elt -> S.elt list) -> S.elt list -> S.elt list -> S.t
      -> S.t -> S.elt -> S.t -> S.elt list -> (S.elt, S.t) outcome **)

  (** [visit k succs fuel path on up v done acc]: search from [v], which was
      reached along [path], nearest vertex first, then list [v] in front of
      what is done. [fuel] is a list at least as long as the path can still
      get: its elements are not used, only its length, to show that the search
      ends. *)
  let rec visit k succs fuel path on up v done0 acc =
    match fuel with
    | [] -> Clear (done0, acc)
    | _ :: fuel0 ->
      let path0 = v :: path in
      let on0 = S.add v on in
      let back =
        match k with
        | View.Directed -> S.empty
        | View.Undirected -> S.add v S.empty
      in
      (match scan (visit k succs fuel0 path0 on0 back) path0 on0 up (succs v)
               done0 acc with
       | Found c -> Found c
       | Clear (done1, acc0) -> Clear ((S.add v done1), (v :: acc0)))

  (** val run :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> (S.elt, S.t) outcome **)

  (** [run k vs succs]: search the graph with the vertices [vs] and the
      successors [succs]. If it has no cycle, every vertex is listed, and in a
      directed graph every edge goes forward in the list: it is a topological
      order (TopoSort.v). *)
  let run k vs succs =
    scan (visit k succs vs [] S.empty S.empty) [] S.empty S.empty vs S.empty
      []

  (** val search :
      View.kind -> S.elt list -> (S.elt -> S.elt list) -> S.elt list option **)

  (** [search k vs succs]: a cycle of the graph with the vertices [vs] and the
      successors [succs], if it has one. *)
  let search k vs succs =
    match run k vs succs with
    | Found c -> Some c
    | Clear (_, _) -> None
 end

(** What the sort gives: a topological order, or a cycle, which shows that
    there is none. *)
type 'v sorting =
| Sorted of 'v list
| Cyclic of 'v list

(** The sort, with sets [S] of vertices. *)
module Order =
 functor (S:SetSig) ->
 struct
  module Run = Search(S)

  (** val sort : S.elt list -> (S.elt -> S.elt list) -> S.elt sorting **)

  (** [sort vs succs]: a topological order of the graph with the vertices
      [vs] and the successors [succs], or a cycle of it. *)
  let sort vs succs =
    match Run.run View.Directed vs succs with
    | Found c -> Cyclic c
    | Clear (_, l) -> Sorted l
 end

(** Sorting the graph [G], with sets [S] of its vertices. From OCaml, use
    [Toposort.Make], which makes the sets from the order in the view. *)
module TopoSort =
 functor (S:SetSig) ->
 functor (G:ViewSig with type elt = S.elt) ->
 struct
  module Run = Order(S)

  (** val toposort : 'a1 G.graph -> S.elt sorting **)

  (** [toposort g]: [Sorted l], with [l] the vertices of [g], each once, with
      every edge going from a vertex to one after it; or [Cyclic c], with [c]
      the vertices of a cycle of [g], following its arcs, in order, each once.
      The order is that of a depth-first search, through the vertices of [g]
      in the order of the view, each listed when all its successors are. An
      undirected graph with an edge has the cycle [[u; v]], one edge both
      ways. *)
  let toposort g =
    Run.sort (G.vertices_of g) (G.succs_of g)

  (** val order : 'a1 G.graph -> S.elt list option **)

  (** [order g]: the order of [toposort g]; [None] if [g] has a cycle. *)
  let order g =
    match toposort g with
    | Sorted l -> Some l
    | Cyclic _ -> None

  (** val is_dag : 'a1 G.graph -> bool **)

  (** [is_dag g]: whether [g] has no cycle, following its arcs. *)
  let is_dag g =
    match toposort g with
    | Sorted _ -> true
    | Cyclic _ -> false
 end

module OnlineTopoSort =
 functor (S:SetSig) ->
 functor (G:DirectedSig with type elt = S.elt) ->
 functor (T:sig
  val toposort : 'a1 G.graph -> S.elt sorting
 end) ->
 struct
  (** A graph, and a topological order of it, or a cycle. *)
  type 'w t = { graph : 'w G.graph; order : S.elt sorting }

  (** val graph : 'a1 t -> 'a1 G.graph **)

  let graph t0 =
    t0.graph

  (** val order : 'a1 t -> S.elt sorting **)

  let order t0 =
    t0.order

  (** val rebuild : 'a1 G.graph -> 'a1 t **)

  (** [rebuild g]: [g], with what the sort gives, in [O(n + m)]. *)
  let rebuild g =
    { graph = g; order = (T.toposort g) }

  (** val empty : 'a1 t **)

  (** The graph with no vertices, and its order, which lists none. A
      value, so that OCaml keeps it polymorphic. *)
  let empty =
    { graph = G.empty; order = (Sorted []) }

  (** val of_graph : 'a1 G.graph -> 'a1 t **)

  (** [of_graph g]: [g], with a topological order, or a cycle. *)
  let of_graph =
    rebuild

  (** val split : S.elt -> S.elt list -> (S.elt list * S.elt list) option **)

  (** [split x l]: [Some (a, b)] if [l] is [a ++ x :: b], [x] not in [a]. *)
  let rec split x = function
  | [] -> None
  | y :: l0 ->
    if G.eq_dec y x
    then Some ([], l0)
    else (match split x l0 with
          | Some p -> let (a, b) = p in Some ((y :: a), b)
          | None -> None)

  (** val add_all : S.elt list -> S.t -> S.t **)

  (** [add_all ys s]: [s] with [ys]. *)
  let add_all ys s =
    (fun f l a -> List.fold_left  f a l) (fun s0 y -> S.add y s0) ys s

  (** val step : 'a1 G.graph -> S.t -> S.elt -> S.t **)

  (** One step of [mark]: if [x] is marked, so are its successors. *)
  let step g s x =
    if S.mem x s then add_all (G.succs_of g x) s else s

  (** val mark : 'a1 G.graph -> S.elt list -> S.t -> S.t **)

  (** [mark g r s]: [s] with the vertices of [r] that its vertices reach in
      [g], through [r]. In an order of [g], an edge goes forward, so going
      through [r] once, in order, is enough. *)
  let mark g r s =
    (fun f l a -> List.fold_left  f a l) (step g) r s

  (** val link : S.elt -> S.elt -> 'a1 G.graph -> 'a1 t -> 'a1 t **)

  (** [link u v g' n]: [n], whose graph is now [g'], which has one more
      edge, [u -> v], if both are vertices. *)
  let link u v g' n =
    let g = n.graph in
    if (&&) (G.has_vertex g u) (G.has_vertex g v)
    then (match n.order with
          | Sorted l ->
            (match split v l with
             | Some p ->
               let (a, b) = p in
               (match split u b with
                | Some p0 ->
                  let (b1, b2) = p0 in
                  let r = v :: (List.append b1 (u :: [])) in
                  let f = mark g r (S.add v S.empty) in
                  if S.mem u f
                  then rebuild g'
                  else { graph = g'; order = (Sorted
                         (List.append a
                           (List.append
                             (List.filter (fun x -> Bool.not (S.mem x f)) r)
                             (List.append
                               (List.filter (fun x -> S.mem x f) r) b2)))) }
                | None ->
                  if G.eq_dec u v
                  then rebuild g'
                  else { graph = g'; order = (Sorted l) })
             | None -> rebuild g')
          | Cyclic c -> { graph = g'; order = (Cyclic c) })
    else { graph = g'; order = n.order }

  (** val add_vertex : S.elt -> 'a1 t -> 'a1 t **)

  (** [add_vertex v n]: [n] with the vertex [v], first in the order if it
      is new. *)
  let add_vertex v n =
    let g' = G.add_vertex v n.graph in
    if G.has_vertex n.graph v
    then { graph = g'; order = n.order }
    else (match n.order with
          | Sorted l -> { graph = g'; order = (Sorted (v :: l)) }
          | Cyclic c -> { graph = g'; order = (Cyclic c) })

  (** val add_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t **)

  (** [add_edge u v n]: [n] with the edge [u -> v], if both are vertices.
      If [u] comes after [v], the vertices from [v] to [u] are reordered; if
      the edge closes a cycle, the sort runs again, and gives one. *)
  let add_edge u v n =
    link u v (G.add_edge u v n.graph) n

  (** val add_weight : 'a1 -> S.elt -> S.elt -> 'a1 t -> 'a1 t **)

  (** [add_weight w u v n]: the same, the edge with the weight [w]. *)
  let add_weight w u v n =
    link u v (G.add_weight w u v n.graph) n

  (** val remove_vertex : S.elt -> 'a1 t -> 'a1 t **)

  (** [remove_vertex v n]: [n] without [v] and its edges. The order stays,
      without [v]; a cycle may be gone, so the sort runs again. *)
  let remove_vertex v n =
    let g' = G.remove_vertex v n.graph in
    (match n.order with
     | Sorted l ->
       { graph = g'; order = (Sorted
         (List.filter (fun x -> if G.eq_dec x v then false else true) l)) }
     | Cyclic _ -> rebuild g')

  (** val remove_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t **)

  (** [remove_edge u v n]: [n] without the edge [u -> v]. The order stays;
      a cycle may be gone, so the sort runs again. *)
  let remove_edge u v n =
    let g' = G.remove_edge u v n.graph in
    (match n.order with
     | Sorted l -> { graph = g'; order = (Sorted l) }
     | Cyclic _ -> rebuild g')

  (** val try_add_edge : S.elt -> S.elt -> 'a1 t -> 'a1 t option **)

  (** [try_add_edge u v n]: [add_edge u v n], unless the edge would close a
      cycle, or [n] has one already: then [None]. *)
  let try_add_edge u v n =
    let n' = add_edge u v n in
    (match n'.order with
     | Sorted _ -> Some n'
     | Cyclic _ -> None)

  (** val is_dag : 'a1 t -> bool **)

  (** [is_dag n]: whether the graph has no cycle. *)
  let is_dag n =
    match n.order with
    | Sorted _ -> true
    | Cyclic _ -> false
 end
