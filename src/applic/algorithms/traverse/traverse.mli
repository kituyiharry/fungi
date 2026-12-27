(** Traversing a graph: breadth-first, depth-first, or in any other order.

    A traversal visits each vertex that can be reached from its start vertices,
    once, and tells which vertex it came from. {!Bfs} goes breadth-first, and
    {!Dfs} depth-first. They have the same signature, {!S}, so one can be put in
    place of the other:

    {[
      module Net = Ordgraph.Make_ord (String)
      module B   = Traverse.Bfs (Net)
      module D   = Traverse.Dfs (Net)

      (* a -> b, a -> c, b -> d, c -> d *)
      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_vertex "c"
                   |> add_vertex "d" |> add_weight 1 "a" "b" |> add_weight 1 "a" "c"
                   |> add_weight 1 "b" "d" |> add_weight 1 "c" "d")

      let b = B.order g ["a"]   (* ["a"; "b"; "c"; "d"] *)
      let d = D.order g ["a"]   (* ["a"; "c"; "d"; "b"] *)
    ]}

    {1 Frontiers}

    Both are the same code. A traversal keeps the vertices that it has seen an
    edge to, but not visited yet, in a {!Frontier}, and visits them in the order
    in which they come out of it. A queue makes it breadth-first, and a stack
    depth-first. {!Make} takes the frontier as an argument, so any will do:

    - {!Fifo} and {!Lifo}: a queue and a stack made of lists. They are verified,
      and {!Bfs} and {!Dfs} use them.
    - {!Queue} and {!Stack}: OCaml's own, which are mutable.
    - One of your own, such as this stack, which is all a {!Frontier} needs:

    {[
      module My_stack = struct
        type 'a t = 'a list
        let empty () = []
        let push x s = x :: s
        let pop = function [] -> None | x :: s -> Some (x, s)
      end

      module Q = Traverse.Make (Traverse.Queue) (Net)   (* = B *)
      module S = Traverse.Make (My_stack) (Net)         (* = D *)
    ]}

    A frontier is polymorphic: it holds items without looking at them. So it can
    order them by when they came in, but not by what they are.

    {1 Folds}

    The functions in {!S} start from a list of vertices. Once the traversal has
    visited all it can reach from one, it goes on from the next one it has not
    visited, so from [Net.vertices_of g] it visits every vertex of [g].

    [fold] calls a function on each vertex visited, with the vertex it came from,
    [None] for a start vertex. [fold_until] can stop early:

    {[
      let n = B.fold (fun _ _ n -> n + 1) g ["a"] 0   (* 4 *)

      (* how many vertices come before "c" *)
      let k = B.fold_until
                (fun _ v n -> if v = "c" then Traverse.Stop n else Traverse.Continue (n + 1))
                g ["a"] 0                             (* 2 *)
    ]}

    {1 What is proved}

    The traversal and the two list frontiers are extracted from Rocq
    ([rocq-fungi/src/theory/algo/traverse/]). The proofs hold for every frontier
    that keeps the laws of one, whatever its order: an item that goes in comes
    out once, and nothing else does. They hold for every graph whose
    {!module-View} keeps its laws:

    - {b No vertex is visited twice.}
    - {b Each vertex comes from a vertex visited before it}, which has an edge
      to it, or it is a start vertex.
    - {b The vertices visited are those that can be reached} from the start
      vertices, if these are vertices of the graph.
    - {b A fold sees the visits in that order}, up to where it stops.

    The list frontiers are also proved to give their items back oldest first
    ({!Fifo}) and newest first ({!Lifo}). Nothing is proved yet about what
    makes a traversal breadth-first or depth-first, such as the distances that
    a breadth-first one finds: the tests check those.

    {!Queue} and {!Stack} are not verified: they are a few lines over OCaml's
    modules. A mutable frontier is right because the traversal uses each
    frontier once: after [push x f] or [pop f], it uses only what they return.

    {1 Compared with [Graph.bfs] and [Graph.dfs]}

    [Fungi_legacy.Graph] has a traversal of each kind, fixed to OCaml's [Queue] and [Stack].
    Their callbacks get the queue or stack itself and the set of visited
    vertices, and can change it. These get the vertex, where it came from, and
    the fold's value, and no more. So a traversal here cannot be thrown off by
    its callback, and the proofs hold whatever the callback does.

    Those also take a second callback, which they call after the traversal, in
    the reverse order of the visits. It is not the order in which a depth-first
    search finishes with each vertex, which some algorithms need. There is no
    such callback here.

    {1 Cost}

    Each edge from a vertex visited puts one item in the frontier, so a vertex
    can be in it more than once: the first to come out is the one that counts.
    Keeping track of the vertices visited takes time logarithmic in their
    number, at each step. The traversal is a loop: it takes no more stack on a
    deep graph than on a shallow one. *)

(** {1 Frontiers} *)

(** Where a traversal keeps what it is still to visit. *)
module type Frontier = sig
    (** A frontier of items of type ['a]. *)
    type 'a t

    (** [empty ()]: a new frontier, with no items. *)
    val empty : unit -> 'a t

    (** [push x f]: [f], with [x] in it too. A mutable frontier can change [f],
        and return it. *)
    val push : 'a -> 'a t -> 'a t

    (** [pop f]: an item of [f], and [f] without it; [None] if it has none. *)
    val pop : 'a t -> ('a * 'a t) option
end

(** A queue made of two lists, oldest item first: breadth-first. Verified. *)
module Fifo : Frontier

(** A stack made of a list, newest item first: depth-first. Verified. *)
module Lifo : Frontier

(** OCaml's [Queue]: breadth-first. *)
module Queue : Frontier with type 'a t = 'a Stdlib.Queue.t

(** OCaml's [Stack]: depth-first. *)
module Stack : Frontier with type 'a t = 'a Stdlib.Stack.t

(** {1 Traversals} *)

(** What the function of [fold_until] says after each visit: go on, or stop
    here, with the fold's value. *)
type 'a step = 'a Traversal.step =
    | Continue of 'a
    | Stop of 'a

(** A traversal, in the order of a frontier. *)
module type S = sig
    (** The vertices. *)
    type elt

    (** The graphs. *)
    type 'w graph

    (** [fold_until visit g starts acc]: visit each vertex of [g] that can be
        reached from [starts], once. [visit p v a] is called on each, with [p]
        the vertex it came from, [None] for a start vertex, and [a] what [visit]
        returned last, [acc] at first. If it returns [Stop a], the traversal
        stops there, with [a]. *)
    val fold_until : (elt option -> elt -> 'a -> 'a step) -> 'w graph -> elt list -> 'a -> 'a

    (** [fold visit g starts acc]: [fold_until], to the end. *)
    val fold : (elt option -> elt -> 'a -> 'a) -> 'w graph -> elt list -> 'a -> 'a

    (** [visits g starts]: each vertex visited, in order, with the one it came
        from. *)
    val visits : 'w graph -> elt list -> (elt option * elt) list

    (** [order g starts]: the vertices visited, in order. *)
    val order : 'w graph -> elt list -> elt list
end

(** A traversal of the graph [G], in the order of the frontier [F]:

    {[
      module T = Traverse.Make (Traverse.Queue) (Net)   (* breadth-first *)
      let o = T.order g ["a"]
    ]} *)
module Make (F : Frontier) (G : View.S) : S with type elt = G.elt and type 'w graph = 'w G.graph

(** Breadth-first: [Make (Fifo)]. From each start vertex, it visits the vertices
    one edge away, then those two edges away, and so on:

    {[
      module B = Traverse.Bfs (Net)
      let o = B.order g ["a"]       (* nearest first *)
    ]} *)
module Bfs (G : View.S) : S with type elt = G.elt and type 'w graph = 'w G.graph

(** Depth-first: [Make (Lifo)]. From each vertex, it goes as far as it can
    before it comes back. It follows the edges of a vertex from the last in
    [succs_of] to the first:

    {[
      module D = Traverse.Dfs (Net)
      let v = D.visits g ["a"]      (* [(None, "a"); (Some "a", ...); ...] *)
    ]} *)
module Dfs (G : View.S) : S with type elt = G.elt and type 'w graph = 'w G.graph
