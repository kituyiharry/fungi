(* Ngraph against the laws of src/theory/spec/Graph.v, on random sequences of
   builder calls. Vertices are drawn from 0..9 and only some are added, so
   edges with a missing endpoint are exercised too. *)

open Fungi

module G = Ngraph.Make (struct
    type t      = int
    type edge   = float
    let compare = Int.compare
end)

type op =
    | AddV of int
    | AddE of int * int
    | AddW of float * int * int

let apply g = function
    | AddV v        -> G.add_vertex v g
    | AddE (u, v)   -> G.add_edge u v g
    | AddW (w, u, v)-> G.add_weight w u v g

let build ops = List.fold_left apply G.empty ops

(* A second, naive implementation of the same builders, read as a View *)
module Model = struct
    type t = { vs: int list; es: (int * int) list; ws: ((int * int) * float) list }

    let empty = { vs = []; es = []; ws = [] }

    let apply m = function
        | AddV v -> if List.mem v m.vs then m else { m with vs = v :: m.vs }
        | AddE (u, v) ->
            if List.mem u m.vs && List.mem v m.vs then { m with es = (u, v) :: m.es } else m
        | AddW (w, u, v) ->
            if List.mem u m.vs && List.mem v m.vs
            then { m with es = (u, v) :: m.es; ws = ((u, v), w) :: m.ws } else m

    let build ops = List.fold_left apply empty ops

    let fold_vertices f m acc = List.fold_right f m.vs acc
    let fold_succs f u m acc  =
        List.fold_right f (List.sort_uniq compare (List.filter_map (fun (x, y) -> if x = u then Some y else None) m.es)) acc
    let fold_preds f v m acc  =
        List.fold_right f (List.sort_uniq compare (List.filter_map (fun (x, y) -> if y = v then Some x else None) m.es)) acc
    let weight u v m          = List.assoc_opt (u, v) m.ws
end

module Eq = G.Equiv (G) (Model)
module DM = G.Derive (Model)

let range = List.init 10 Fun.id

let pairs = List.concat_map (fun u -> List.map (fun v -> (u, v)) range) range

let sorted l = List.sort_uniq compare l

let arb_ops =
    let open QCheck.Gen in
    let v  = int_range 0 9 in
    let op = oneof_weighted [
        (2, map (fun x -> AddV x) v);
        (3, map2 (fun x y -> AddE (x, y)) v v);
        (1, map3 (fun w x y -> AddW (float_of_int w, x, y)) (int_range 1 9) v v);
    ] in
    let print = function
        | AddV v         -> Printf.sprintf "V %d" v
        | AddE (u, v)    -> Printf.sprintf "E %d->%d" u v
        | AddW (w, u, v) -> Printf.sprintf "W %d->%d:%g" u v w in
    QCheck.make ~print:(QCheck.Print.list print) (list_size (int_range 0 40) op)

let prop name f = QCheck.Test.make ~count:500 ~name arb_ops f

(* GraphBuildLaws and WeightedBuildLaws, checked at every step of the build *)
let step_laws g g' = function
    | AddV x ->
        G.vertices g' = sorted (x :: G.vertices g)                (* vertex_gb_vertex *)
        && G.edges g' = G.edges g                                 (* edge_gb_vertex *)
        && List.for_all (fun (x, y) -> G.weight x y g' = G.weight x y g) pairs
                                                                  (* weight_gb_vertex *)
    | AddE (u, v) | AddW (_, u, v) as o ->
        let added = G.has_vertex u g && G.has_vertex v g in
        G.vertices g' = G.vertices g                              (* vertex_gb_edge/weight *)
        && sorted (G.edges g') = sorted ((if added then [ (u, v) ] else []) @ G.edges g)
                                                                  (* edge_gb_edge/weight *)
        (* weight_gb_weight, weight_gb_weight_other, weight_gb_edge *)
        && List.for_all (fun (x, y) ->
            let expected = match o with
                | AddW (w, _, _) when added && x = u && y = v -> Some w
                | _ -> G.weight x y g in
            G.weight x y g' = expected) pairs

let tests = [
    QCheck.Test.make ~count:1 ~name:"vertex_gb_empty / wf_gb_empty / weight_gb_empty" QCheck.unit (fun () ->
        G.vertices G.empty = [] && G.wf G.empty
        && List.for_all (fun (u, v) -> G.weight u v G.empty = None) pairs);

    prop "wf after every builder call (wf_gb_*)" (fun ops ->
        snd (List.fold_left (fun (g, ok) o -> let g = apply g o in (g, ok && G.wf g)) (G.empty, true) ops));

    prop "builder laws at every step (GraphBuildLaws)" (fun ops ->
        snd (List.fold_left (fun (g, ok) o -> let g' = apply g o in (g', ok && step_laws g g' o)) (G.empty, true) ops));

    prop "vertices/succs: sorted, no duplicates, closed (GraphLaws)" (fun ops ->
        let g = build ops in
        let vs = G.vertices g in
        vs = sorted vs
        && List.for_all (fun u ->
            let ss = G.succs u g in
            ss = sorted ss && List.for_all (fun v -> G.has_vertex v g) ss) vs);

    prop "edges lists exactly has_edge (in_edges)" (fun ops ->
        let g = build ops in
        List.for_all (fun (u, v) -> List.mem (u, v) (G.edges g) = G.has_edge u v g) pairs);

    prop "preds mirrors succs (PredLaws)" (fun ops ->
        let g = build ops in
        List.for_all (fun v ->
            let ps = G.preds v g in
            ps = sorted ps
            && List.for_all (fun u -> List.mem u ps = G.has_edge u v g) range) range);

    prop "weights only on edges (WeightedLaws)" (fun ops ->
        let g = build ops in
        List.for_all (fun (u, v) -> G.weight u v g = None || G.has_edge u v g) pairs);

    prop "wedges lists exactly the weighted edges (in_wedges)" (fun ops ->
        let g = build ops in
        let ws = G.wedges g in
        List.map (fun (u, v, _) -> (u, v)) ws
            = List.filter (fun (u, v) -> G.weight u v g <> None) (G.edges g)
        && List.for_all (fun (u, v, w) -> G.has_edge u v g && G.weight u v g = Some w) ws);

    prop "all_weighted: every edge has a weight" (fun ops ->
        let g = build ops in
        G.all_weighted g = List.for_all (fun (u, v) -> G.weight u v g <> None) (G.edges g));

    prop "missing vertices: no neighbours, no weights" (fun ops ->
        let g = build ops in
        List.for_all (fun v ->
            G.has_vertex v g || (G.succs v g = [] && G.preds v g = []
                                 && List.for_all (fun u -> G.weight v u g = None) range)) range);

    prop "agrees with a naive model (Equiv, Derive)" (fun ops ->
        let g = build ops and m = Model.build ops in
        Eq.equiv g m
        && Eq.wequiv Float.equal g m
        && DM.cardinal m = G.cardinal g
        && List.for_all (fun v -> G.AdjSet.elements (DM.predset v m) = G.preds v g) range
        && List.for_all (fun (u, v) -> G.weight u v g = Model.weight u v m) pairs);

    prop "equiv: reflexive, and sees a new edge" (fun ops ->
        let g = build ops in
        G.equiv g g
        && List.for_all (fun (u, v) ->
            G.has_edge u v g || not (G.has_vertex u g && G.has_vertex v g)
            || not (G.equiv g (G.add_edge u v g))) pairs);

    prop "wequiv: reflexive, and sees a changed weight" (fun ops ->
        let g = build ops in
        G.wequiv Float.equal g g
        && List.for_all (fun (u, v, w) ->
            let g' = G.add_weight (w +. 1.) u v g in
            G.equiv g g' && not (G.wequiv Float.equal g g')) (G.wedges g));
]

let () =
    Alcotest.run "Ngraph" [
        ("spec laws", List.map QCheck_alcotest.to_alcotest tests);
    ]
