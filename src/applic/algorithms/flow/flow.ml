(* See flow.mli. The algorithms are extracted from src/theory/algo/flow; this
   only builds their sets of vertices and maps from them, from the order in
   the view, the order of the weights from their [compare], and gives the
   results as OCaml's. *)

module type Weight = Shortest.All.Weight

module type S = sig
    type elt
    type weight
    type 'w graph
    type flow
    val empty : flow
    val of_list : (elt * elt * weight) list -> flow
    val to_list : flow -> (elt * elt * weight) list
    val flow_on : flow -> elt -> elt -> weight
    val is_flow : weight graph -> source:elt -> sink:elt -> flow -> bool
    val value : weight graph -> flow -> elt -> weight
    type maximum = { flow : flow; value : weight; cut : elt list }
    type error =
        | Same_vertex
        | Not_a_vertex of elt
        | Not_a_flow
        | Out_of_rounds of flow
    val edmonds_karp :
        ?initial:flow -> ?max_rounds:int -> weight graph -> source:elt -> sink:elt -> (maximum, error) result
    val ford_fulkerson :
        ?initial:flow -> ?max_rounds:int -> weight graph -> source:elt -> sink:elt -> (maximum, error) result
    val dinitz :
        ?initial:flow -> ?max_rounds:int -> weight graph -> source:elt -> sink:elt -> (maximum, error) result
end

module Make (G : View.Weighted) (W : Weight) = struct
    type elt = G.elt
    type weight = W.t
    type 'w graph = 'w G.graph

    module Wt = struct
        type t = W.t
        let zero = W.zero
        let add = W.add
        let leb x y = W.compare x y <= 0
        let sub = W.sub
    end

    module Vmap = View.Vmap (G)
    module F = Maxflow.Flow (Wt) (View.Vertices (G)) (Vmap) (G)

    type flow = F.flow

    let empty = F.no_flow

    let of_list l = List.fold_left (fun f (u, v, x) -> F.set_flow f u v x) empty l

    let to_list f =
        Vmap.fold (fun u m acc ->
            Vmap.fold (fun v x acc -> if W.compare x W.zero = 0 then acc else (u, v, x) :: acc) m acc)
          f []
        |> List.rev

    let flow_on = F.flow_of

    let is_flow g ~source ~sink f = F.is_flow g source sink f

    let value g f s = F.value g f s

    type maximum = { flow : flow; value : weight; cut : elt list }

    type error =
        | Same_vertex
        | Not_a_vertex of elt
        | Not_a_flow
        | Out_of_rounds of flow

    (* Why the algorithm rejected its arguments: it checks the same, in this
       order. *)
    let rejected g source sink =
        let mem v = List.exists (fun u -> G.compare u v = 0) (G.vertices_of g) in
        if G.compare source sink = 0 then Same_vertex
        else if not (mem source) then Not_a_vertex source
        else if not (mem sink) then Not_a_vertex sink
        else Not_a_flow

    let run algo default g source sink initial max_rounds =
        let initial = Option.value initial ~default:empty in
        let fuel = match max_rounds with Some n -> max 0 n | None -> default g in
        match algo g source sink initial fuel with
        | Maxflow.Maximum (f, cut) -> Ok { flow = f; value = F.value g f source; cut }
        | Maxflow.Stopped f        -> Error (Out_of_rounds f)
        | Maxflow.Rejected         -> Error (rejected g source sink)

    (* As many rounds as Edmonds-Karp needs: [V * (2E + 1)], the bound of
       [edmonds_karp_total] (src/theory/algo/flow/Flow.v), [E] being the
       number of successors of all the vertices. *)
    let bound g =
        let vs = G.vertices_of g in
        let e = List.fold_left (fun n u -> n + List.length (G.succs_of g u)) 0 vs in
        List.length vs * (2 * e + 1)

    let edmonds_karp ?initial ?max_rounds g ~source ~sink =
        run F.edmonds_karp bound g source sink initial max_rounds

    let ford_fulkerson ?initial ?max_rounds g ~source ~sink =
        run F.ford_fulkerson (fun _ -> max_int) g source sink initial max_rounds

    (* As many phases as Dinitz's algorithm needs: [V], the bound of
       [dinitz_total] (src/theory/algo/flow/Flow.v). *)
    let dinitz ?initial ?max_rounds g ~source ~sink =
        run F.dinitz (fun g -> List.length (G.vertices_of g)) g source sink initial max_rounds
end
