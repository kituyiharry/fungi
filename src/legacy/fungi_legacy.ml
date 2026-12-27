(** The older modules of fungi, which are not verified, kept for the code that
    uses them. Each raises the alert [legacy] where it is used, which names the
    verified module to use instead; silence it with [-alert -legacy]. *)

(** The adjacency-list graph and its algorithms. *)
module Graph = Graph
[@@alert legacy "Fungi_legacy.Graph is not verified. Use Fungi.Ordgraph and the verified algorithms in Fungi: see the README."]

(** An ordered set, over [Stdlib.Set]. *)
module Treeset = Treeset
[@@alert legacy "Fungi_legacy.Treeset is a thin adapter over Stdlib.Set: use Set directly."]

(** A Fibonacci heap. *)
module Heap = Heap
[@@alert legacy "Fungi_legacy.Heap is not verified. Use Fungi.Fibheap, the verified Fibonacci heap."]

(** A union-find, imperative. *)
module Unionfind = Unionfind
[@@alert legacy "Fungi_legacy.Unionfind is not verified. Use Fungi.Disjoint, the verified union-find."]

(** The infinities of the shortest paths of {!Graph}. *)
module Axiom = Axiom
[@@alert legacy "Fungi_legacy.Axiom is the infinities of Fungi_legacy.Graph: the verified algorithms do not need it."]
