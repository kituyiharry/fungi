(* A summary of how to use a matrix is above [Over_array]. The full documentation
   is in matrix.mli. *)

(** A graph as a matrix, stored in OCaml arrays. Usage:

    {[
      module Net  = Ordgraph.Make_ord (String)
      module Conv = Convert.Make_matrix (Net)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let m = Conv.to_matrix g
      let c = Matrix.get m 0 1         (* Edge (Some 3): from "a" to "b" *)
      let d = Matrix.mapi (fun i j c -> if i = j then Matrix.Edge (Some 0) else c) m
    ]} *)
module Over_array = Graphmatrix.Make (Array)

type 'w cell = 'w Graphmatrix.cell =
    | NoEdge
    | Edge of 'w option

type ('v, 'w) t = ('v, 'w) Over_array.t

let size        = Over_array.size
let vertices_of = Over_array.vertices_of
let get         = Over_array.get
let make        = Over_array.make
let mapi        = Over_array.mapi
