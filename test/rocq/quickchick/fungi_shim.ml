(* First-order views of the fungi library for the Rocq properties in
   ../theory/GraphProps.v. Rocq's [nat] extracts to [int] (ExtrOcamlNatInt,
   via QuickChick), and [nat * nat * nat] to [(int * int) * int].

   The extracted model (Fungi.Adjgraph.Make) is applied to OCaml's Set and
   Map over int: these realise its Key, SetSig and MapSig interfaces. *)

open Fungi

module IntSet = Set.Make (Int)
module IntMap = Map.Make (Int)

module G = Adjgraph.Make
    (struct
      type t = int
      let eq_dec = Int.equal
    end)
    (struct
      type elt = int
      type t = IntSet.t
      let empty = IntSet.empty
      let add = IntSet.add
      let remove = IntSet.remove
      let mem = IntSet.mem
      let elements = IntSet.elements
    end)
    (struct
      type key = int
      type 'a t = 'a IntMap.t
      let empty = IntMap.empty
      let add = IntMap.add
      let remove = IntMap.remove
      let find = IntMap.find_opt
      let keys m = List.map fst (IntMap.bindings m)
    end)

let vertices n = Seq.fold_left (Fun.flip G.add_vertex) G.empty (Seq.init n Fun.id)

let edges n arcs =
  G.edges_of (List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs)

let wedges n arcs =
  G.wedges_of (List.fold_left (fun g ((u, v), w) -> G.add_weight w u v g) (vertices n) arcs)

let remove n arcs rs =
  let g = List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs in
  let g = List.fold_left (fun g v -> G.remove_vertex v g) g rs in
  ((G.invb g, G.vertices_of g), G.edges_of g)
