(* The algorithms on a second representation, an adjacency matrix, must agree
   with the adjacency-set graph on the same random graphs. *)

open Fungi

module G = Graph.MakeGraph (struct
    type t      = int
    type edge   = float
    let compare = Int.compare
end)

(* m.(u).(v) = Some w: an edge u -> v of weight w; vertices are 0 .. n-1 *)
module Matrix = struct
    type t = float option array array

    let fold_range f n acc =
        let r = ref acc in
        for i = 0 to n - 1 do r := f i !r done;
        !r

    let fold_vertices f m acc = fold_range f (Array.length m) acc

    let fold_succs f u m acc =
        fold_range (fun v a -> if Option.is_some m.(u).(v) then f v a else a) (Array.length m) acc

    let fold_preds f v m acc =
        fold_range (fun u a -> if Option.is_some m.(u).(v) then f u a else a) (Array.length m) acc

    let weight u v m = m.(u).(v)
end

module M  = G.Algorithms (G.Derive (Matrix))
module F  = Graph.Adapt (Float)

module GP = G.Path.Compute (F)
module MP = M.Path.Compute (F)
module GF = G.Flow (F)
module MF = M.Flow (F)
module GS = G.Span (F)
module MS = M.Span (F)

let to_graph m =
    let n = Array.length m in
    let g = G.ensureall G.empty (Seq.init n Fun.id) in
    Matrix.fold_vertices (fun u g ->
        Matrix.fold_succs (fun v g ->
            G.add_weight (Option.get m.(u).(v)) u v g
        ) u m g
    ) m g

(* random graphs of 1..8 vertices, weights 1..9, self loops allowed *)
let arb_matrix =
    let open QCheck.Gen in
    let cell = oneof_weighted [ (3, return None); (1, map (fun w -> Some (float_of_int w)) (int_range 1 9)) ] in
    let gen  = int_range 1 8 >>= fun n -> array_size (return n) (array_size (return n) cell) in
    let print m =
        Array.to_list m
        |> List.map (fun row ->
            Array.to_list row
            |> List.map (function None -> "." | Some w -> string_of_int (int_of_float w))
            |> String.concat " ")
        |> String.concat "\n"
    in
    QCheck.make ~print:(fun m -> "\n" ^ print m) gen

(* (link, vertex) pairs of a solution, in a canonical order *)
let gsccs (s: G.Scc.solution) =
    G.Scc.SccTbl.fold (fun k v acc -> (k.G.Scc.link, v) :: acc) s.sccs [] |> List.sort compare

let msccs (s: M.Scc.solution) =
    M.Scc.SccTbl.fold (fun k v acc -> (k.M.Scc.link, v) :: acc) s.sccs [] |> List.sort compare

let cliques cs = List.sort compare (List.map G.AdjSet.to_list cs)

(* a result, or the exception raised: the representations must agree on
   both. dijkstra and bellmanford raise on some graphs whose target is
   unreachable, the same way for every representation. *)
let outcome f = match f () with
    | v                 -> Ok v
    | exception Failure e -> Error e
    | exception Not_found -> Error "Not_found"

let agree name f =
    QCheck.Test.make ~count:500 ~name arb_matrix (fun m -> f m (to_graph m))

let tests = [
    agree "edges" (fun m g ->
        List.of_seq (M.edgewgtseq m) = List.of_seq (G.edgewgtseq g));
    agree "toposort" (fun m g -> M.toposort m = G.toposort g);
    agree "is_acyclic" (fun m g -> M.is_acyclic m = G.is_acyclic g);
    agree "direulpath" (fun m g -> M.direulpath m = G.direulpath g);
    agree "tarjan" (fun m g ->
        msccs (M.Scc.tarjan m) = gsccs (G.Scc.tarjan g));
    agree "kosaraju" (fun m g ->
        msccs (M.Scc.kosaraju m) = gsccs (G.Scc.kosaraju g));
    agree "bronkerbosch" (fun m g ->
        cliques (M.Cluster.bronkerbosch m) = cliques (G.Cluster.bronkerbosch g));
    agree "dijkstra" (fun m g ->
        let t = Array.length m - 1 in
        outcome (fun () -> MP.dijkstra 0 t m) = outcome (fun () -> GP.dijkstra 0 t g));
    agree "bellmanford" (fun m g ->
        let t = Array.length m - 1 in
        let run bf g = outcome (fun () -> let (p, c) = bf 0 t g in (p, G.EdgeSet.to_list c)) in
        run MP.bellmanford m = run GP.bellmanford g);
    agree "floydwarshall" (fun m g ->
        let (d, n, k) = MP.floydwarshall m and (d', n', k') = GP.floydwarshall g in
        d = d' && n = n' && k = k');
    agree "naivedfs" (fun m g ->
        let strip = List.map (fun (p: _ G.Path.pathelt) -> (p.from, p.next, p.value)) in
        let strip' = List.map (fun (p: _ M.Path.pathelt) -> (p.from, p.next, p.value)) in
        strip' (M.Path.naivedfs m (Fun.const false) 0) = strip (G.Path.naivedfs g (Fun.const false) 0));
    agree "edmondskarp" (fun m g ->
        let t = Array.length m - 1 in
        t = 0 ||
        outcome (fun () -> MF.edmondskarp (MF.Flowtbl.create 16) 0 t m)
        = outcome (fun () -> GF.edmondskarp (GF.Flowtbl.create 16) 0 t g));
    agree "kruskal" (fun m g ->
        List.sort compare (MS.kruskal m) = List.sort compare (G.allweights (GS.kruskal g)));
]

let () =
    Alcotest.run "View" [
        ("matrix = adjacency sets", List.map QCheck_alcotest.to_alcotest tests);
    ]
