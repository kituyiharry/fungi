(* See laplacian.mli. The Laplacian is extracted from
   rocq-fungi/src/theory/algo/laplacian/GraphLaplacian.v; this applies it to
   OCaml's arrays and to Matrix. *)

module type Number = sig
    type t
    val zero : t
    val one  : t
    val add  : t -> t -> t
    val sub  : t -> t -> t
end

(** The Laplacian of a matrix with numbers [N]:

    {[
      module Net = Ordgraph.Make_ord (String)
      module Conv = Convert.Make_matrix (Net)
      module L = Laplacian.Make (Int)

      let g = Net.(empty |> add_vertex "a" |> add_vertex "b" |> add_weight 3 "a" "b")
      let l = L.laplacian (Conv.to_matrix g)   (* [| [| 3; -3 |]; [| 0; 0 |] |] *)
    ]}

    For an undirected graph, use [Convert.Make_matrix_undirected]. *)
module Make (N : Number) = Graphlaplacian.Make (Array) (Matrix) (N)
