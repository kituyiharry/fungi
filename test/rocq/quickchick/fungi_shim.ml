(* First-order views of the fungi library for the Rocq properties in
   ../theory/GraphProps.v. Rocq's [nat] extracts to [int] (ExtrOcamlNatInt,
   via QuickChick), and [nat * nat * nat] to [(int * int) * int]. *)

open Fungi

module G = Ngraph.Make (struct
    type t      = int
    type edge   = int
    let compare = Int.compare
end)

let vertices n = Seq.fold_left (Fun.flip G.add_vertex) G.empty (Seq.init n Fun.id)

let edges n arcs =
  G.edges (List.fold_left (fun g (u, v) -> G.add_edge u v g) (vertices n) arcs)

let wedges n arcs =
  List.fold_left (fun g ((u, v), w) -> G.add_weight w u v g) (vertices n) arcs
  |> G.wedges
  |> List.map (fun (u, v, w) -> ((u, v), w))
