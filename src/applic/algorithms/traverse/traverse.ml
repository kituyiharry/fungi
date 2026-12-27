(* See traverse.mli. The traversal and the frontiers Fifo and Lifo are extracted
   from rocq-fungi/src/theory/algo/traverse; this builds the set of vertices
   from the order in the view, and gives OCaml's Queue and Stack the frontier's
   operations. *)

module type Frontier = sig
    type 'a t
    val empty : unit -> 'a t
    val push : 'a -> 'a t -> 'a t
    val pop : 'a t -> ('a * 'a t) option
end

module Fifo = Traversal.Fifo
module Lifo = Traversal.Lifo

(* Each returns the frontier it was given, changed: right since the traversal
   uses each frontier once *)
module Queue = struct
    type 'a t = 'a Stdlib.Queue.t
    let empty () = Stdlib.Queue.create ()
    let push x q = Stdlib.Queue.add x q; q
    let pop q = Option.map (fun x -> (x, q)) (Stdlib.Queue.take_opt q)
end

module Stack = struct
    type 'a t = 'a Stdlib.Stack.t
    let empty () = Stdlib.Stack.create ()
    let push x s = Stdlib.Stack.push x s; s
    let pop s = Option.map (fun x -> (x, s)) (Stdlib.Stack.pop_opt s)
end

type 'a step = 'a Traversal.step =
    | Continue of 'a
    | Stop of 'a

module type S = sig
    type elt
    type 'w graph
    val fold_until : (elt option -> elt -> 'a -> 'a step) -> 'w graph -> elt list -> 'a -> 'a
    val fold : (elt option -> elt -> 'a -> 'a) -> 'w graph -> elt list -> 'a -> 'a
    val visits : 'w graph -> elt list -> (elt option * elt) list
    val order : 'w graph -> elt list -> elt list
end

(** A traversal of the graph [G], in the order of the frontier [F]:

    {[
      module Net = Ordgraph.Make_ord (String)
      module T   = Traverse.Make (Traverse.Queue) (Net)   (* breadth-first *)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let o = T.order g ["a"]   (* ["a"; "b"] *)
    ]} *)
module Make (F : Frontier) (G : View.S) = struct
    type elt      = G.elt
    type 'w graph = 'w G.graph

    module Vertices = View.Vertices (G)
    module T = Traversal.Traverse (Vertices) (F) (G)

    let fold_until = T.fold_until
    let fold       = T.fold
    let visits     = T.visits
    let order      = T.order
end

(** Breadth-first: [Make (Fifo)]. Nearest vertices first:

    {[
      module B = Traverse.Bfs (Ordgraph.Make_ord (String))
      let o = B.order g ["a"]
    ]} *)
module Bfs (G : View.S) = Make (Fifo) (G) (* use Queue if needed *)

(** Depth-first: [Make (Lifo)]. As far as it can go, then back:

    {[
      module D = Traverse.Dfs (Ordgraph.Make_ord (String))
      let v = D.visits g ["a"]   (* [(None, "a"); (Some "a", "b")] *)
    ]} *)
module Dfs (G : View.S) = Make (Lifo) (G) (* use Stack if needed *)
