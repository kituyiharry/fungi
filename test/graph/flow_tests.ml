(* Maximum flows. These tests check the verified Flow, and the legacy
   Graph.Flow, against the definitions, by brute force: the value of a
   maximum flow is the least capacity of a cut (the max-flow min-cut
   theorem), and the flow each gives must be one: within the capacities, and
   kept at every vertex but the source and the sink. They check the two
   against each other, Dinitz against Edmonds-Karp on larger networks, in
   Zarith integers and rationals too, and a maximum flow of the unit network
   of a bipartite graph against Hall's condition, as Matching decides it. *)

open Fungi
open Fungi_legacy
open Alcotest

module Old = Graph.MakeGraph (struct type t = int type edge = int let compare = Int.compare end)
module Fl  = Old.Flow (Graph.Adapt (Int))

(* ** Networks, and their cuts by brute force *)

(* n vertices 0 .. n - 1, and edges (u, v, capacity), at most one each way *)
type network = { n : int; es : (int * int * int) list; s : int; t : int }

let print_network nw =
    Printf.sprintf "n = %d, s = %d, t = %d, edges = [%s]" nw.n nw.s nw.t
        (String.concat "; " (List.map (fun (u, v, c) -> Printf.sprintf "%d->%d:%d" u v c) nw.es))

let capacity nw u v =
    match List.find_opt (fun (a, b, _) -> a = u && b = v) nw.es with Some (_, _, c) -> c | None -> 0

(* the least capacity of a cut: the vertices of a set with s but not t,
   and the edges out of it *)
let min_cut nw =
    if nw.s = nw.t then 0
    else begin
        let best = ref max_int in
        for mask = 0 to (1 lsl nw.n) - 1 do
            let inside v = mask land (1 lsl v) <> 0 in
            if inside nw.s && not (inside nw.t) then
                best := min !best (List.fold_left (fun a (u, v, c) ->
                    if inside u && not (inside v) then a + c else a) 0 nw.es)
        done;
        !best
    end

let old_graph nw =
    let g = List.fold_left (fun g v -> Old.add v g) Old.empty (List.init nw.n Fun.id) in
    List.fold_left (fun g (u, v, c) -> Old.add_weight c u v g) g nw.es

(* the net flow from u to v in the table *)
let net tbl u v = match Fl.Flowtbl.find_opt tbl (u, v) with Some s -> s.Fl.flow | None -> 0

(* the table holds a flow of [nw] of value [x] *)
let is_flow nw tbl x =
    let vs = List.init nw.n Fun.id in
    let pairs = List.concat_map (fun u -> List.map (fun v -> (u, v)) vs) vs in
    List.for_all (fun (u, v) -> net tbl u v = - net tbl v u && net tbl u v <= capacity nw u v) pairs
    && List.for_all (fun u ->
           u = nw.s || u = nw.t || List.fold_left (fun a v -> a + net tbl u v) 0 vs = 0) vs
    && (nw.s = nw.t || List.fold_left (fun a v -> a + net tbl nw.s v) 0 vs = x)

let value = function `Val x -> x | _ -> fail "not a value"

(* ** Examples *)

(* s = 0, a = 1, b = 2, t = 3 *)
let diamond = { n = 4; s = 0; t = 3; es = [ (0, 1, 1); (0, 2, 1); (1, 2, 1); (1, 3, 1); (2, 3, 1) ] }

let examples () =
    List.iter (fun (name, f) ->
        let tbl = Fl.Flowtbl.create 16 in
        let x = value (f tbl 0 3 (old_graph diamond)) in
        check int (name ^ ": the diamond") 2 x;
        check bool (name ^ ": its flow") true (is_flow diamond tbl x))
        [ ("edmondskarp", fun c -> Fl.edmondskarp c); ("fordfulkerson", fun c -> Fl.fordfulkerson c) ]

(* Edmonds-Karp takes the shortest path, and all it can along it: one round,
   whatever the capacities, and whichever way the vertices are numbered *)
let one_round () =
    List.iter (fun es ->
        let nw = { n = 4; s = 0; t = 3; es } in
        let x = value (Fl.edmondskarp ~maxit:1 (Fl.Flowtbl.create 16) 0 3 (old_graph nw)) in
        check int "one round of 1000" 1000 x)
        [ [ (0, 1, 1); (0, 2, 1000); (2, 3, 1000) ]; [ (0, 2, 1); (0, 1, 1000); (1, 3, 1000) ] ]

let source_is_sink () =
    let g = old_graph { n = 2; s = 0; t = 0; es = [ (0, 1, 5); (1, 0, 5) ] } in
    check int "edmondskarp" 0 (value (Fl.edmondskarp (Fl.Flowtbl.create 16) 0 0 g));
    check int "fordfulkerson" 0 (value (Fl.fordfulkerson ~maxit:5 (Fl.Flowtbl.create 16) 0 0 g))

(* a flow to start from: the value counts it, and the flow can be sent back *)
let given_flow () =
    let start entries =
        let tbl = Fl.Flowtbl.create 16 in
        List.iter (fun (k, f) -> Fl.Flowtbl.replace tbl k { Fl.flow = f }) entries;
        tbl in
    let along = [ ((0, 1), 1); ((1, 2), 1); ((2, 3), 1) ] in
    List.iter (fun (name, f) ->
        let tbl = start along in
        let x = value (f tbl 0 3 (old_graph diamond)) in
        check int (name ^ ": one way given") 2 x;
        check bool (name ^ ": a flow") true (is_flow diamond tbl x);
        let back = List.map (fun ((u, v), f) -> ((v, u), - f)) along in
        check int (name ^ ": the other way given") 2 (value (f (start back) 0 3 (old_graph diamond)));
        check int (name ^ ": both ways given") 2 (value (f (start (along @ back)) 0 3 (old_graph diamond)));
        let invalid what entries =
            match f (start entries) 0 3 (old_graph diamond) with
            | exception Invalid_argument _ -> ()
            | _ -> fail (name ^ ": " ^ what ^ " is accepted") in
        invalid "above capacity" [ ((0, 1), 5); ((1, 3), 5) ];
        invalid "not kept" [ ((0, 1), 1) ];
        invalid "not opposite" [ ((0, 1), 1); ((1, 0), 1); ((1, 3), 1) ];
        invalid "on no edge" [ ((0, 3), 1) ])
        [ ("edmondskarp", fun c -> Fl.edmondskarp c); ("fordfulkerson", fun c -> Fl.fordfulkerson c) ]

(* an edge with no weight has no capacity *)
let no_weight () =
    let g = Old.add_weight 4 1 2 (Old.add_edge 0 1 (Old.add 2 (Old.add 1 (Old.add 0 Old.empty)))) in
    check int "edmondskarp" 0 (value (Fl.edmondskarp (Fl.Flowtbl.create 16) 0 2 g));
    check int "fordfulkerson" 0 (value (Fl.fordfulkerson (Fl.Flowtbl.create 16) 0 2 g))

(* past [maxit], Not_found, with the flow so far in the table *)
let stops () =
    let nw = { n = 4; s = 0; t = 3; es = [ (0, 1, 1); (0, 2, 1); (1, 3, 1); (2, 3, 1) ] } in
    List.iter (fun (name, f) ->
        let tbl = Fl.Flowtbl.create 16 in
        (match f ~maxit:1 tbl 0 3 (old_graph nw) with
         | exception Not_found -> ()
         | _ -> fail (name ^ ": two paths in one round"));
        check bool (name ^ ": the flow so far") true (is_flow nw tbl 1))
        [ ("edmondskarp", fun ~maxit c -> Fl.edmondskarp ~maxit c);
          ("fordfulkerson", fun ~maxit c -> Fl.fordfulkerson ~maxit c) ]

(* ** Properties *)

let network =
    let open QCheck.Gen in
    let gen =
        int_range 1 7 >>= fun n ->
        list_size (int_bound 14) (triple (int_bound (n - 1)) (int_bound (n - 1)) (int_range 1 9)) >>= fun raw ->
        int_bound (n - 1) >>= fun s ->
        oneof_weighted [ (9, return (n - 1)); (1, int_bound (n - 1)) ] >>= fun t ->
        let es = List.fold_left (fun acc (u, v, c) ->
            if u = v || List.exists (fun (a, b, _) -> a = u && b = v) acc then acc else acc @ [ (u, v, c) ])
            [] raw in
        return { n; es; s; t } in
    QCheck.make ~print:print_network gen

let prop ?(count = 1000) name f = QCheck_alcotest.to_alcotest (QCheck.Test.make ~count ~name network f)

let legacy_max f nw =
    let tbl = Fl.Flowtbl.create 16 in
    let x = value (f tbl nw.s nw.t (old_graph nw)) in
    x = min_cut nw && is_flow nw tbl x

(* stop after [k] rounds, start again from that flow given one way only: the
   same maximum *)
let legacy_resume nw =
    let tbl = Fl.Flowtbl.create 16 in
    let g = old_graph nw in
    (try ignore (Fl.fordfulkerson ~maxit:1 tbl nw.s nw.t g) with Not_found -> ());
    let given = Fl.Flowtbl.create 16 in
    Fl.Flowtbl.iter (fun (u, v) st -> if st.Fl.flow > 0 then Fl.Flowtbl.replace given (u, v) { Fl.flow = st.Fl.flow }) tbl;
    let x = value (Fl.edmondskarp given nw.s nw.t g) in
    x = min_cut nw && is_flow nw given x


(* ** The verified flows *)

module D  = Ordgraph.Make_ord (Int)
module F  = Flow.Make (D) (Int)
module U  = Ordgraph.Make_undirected (Int)
module FU = Flow.Make (U) (Int)
module B  = Matching.Bipartite (D)
module FZ = Flow.Make (D) (Z)   (* Zarith: exact integers, which do not overflow *)
module FQ = Flow.Make (D) (Q)   (* Zarith: exact rationals *)

let graph nw =
    let g = List.fold_left (fun g v -> D.add_vertex v g) D.empty (List.init nw.n Fun.id) in
    List.fold_left (fun g (u, v, c) -> D.add_weight c u v g) g nw.es

(* the capacity of the edges out of [cut] *)
let cut_capacity nw cut =
    List.fold_left (fun a (u, v, c) -> if List.mem u cut && not (List.mem v cut) then a + c else a) 0 nw.es

let algos = [ ("edmonds_karp", fun ?initial ?max_rounds g ~source ~sink ->
                  F.edmonds_karp ?initial ?max_rounds g ~source ~sink);
              ("ford_fulkerson", fun ?initial ?max_rounds g ~source ~sink ->
                  F.ford_fulkerson ?initial ?max_rounds g ~source ~sink);
              ("dinitz", fun ?initial ?max_rounds g ~source ~sink ->
                  F.dinitz ?initial ?max_rounds g ~source ~sink) ]

let ok name = function Ok r -> r | Error _ -> fail (name ^ ": an error")

let verified_examples () =
    List.iter (fun (name, run) ->
        let g = graph diamond in
        let r = ok name (run ?initial:None ?max_rounds:None g ~source:0 ~sink:3) in
        check int (name ^ ": the diamond") 2 r.F.value;
        check bool (name ^ ": its flow") true (F.is_flow g ~source:0 ~sink:3 r.F.flow);
        check int (name ^ ": its cut") 2 (cut_capacity diamond r.F.cut);
        check int (name ^ ": the value of its flow") 2 (F.value g r.F.flow 0))
        algos;
    (* the example in flow.mli *)
    let module Net = Ordgraph.Make_ord (String) in
    let module FS = Flow.Make (Net) (Int) in
    let g = Net.(empty |> add_vertex "s" |> add_vertex "a" |> add_vertex "b" |> add_vertex "t"
                 |> add_weight 3 "s" "a" |> add_weight 2 "a" "t"
                 |> add_weight 2 "s" "b" |> add_weight 3 "b" "t") in
    begin match FS.dinitz g ~source:"s" ~sink:"t" with
    | Ok r ->
        check int "flow.mli: the value" 4 r.FS.value;
        check (list string) "flow.mli: the cut" [ "s"; "a" ] r.FS.cut;
        check (list (triple string string int)) "flow.mli: the flow"
            [ ("a", "t", 2); ("b", "t", 2); ("s", "a", 2); ("s", "b", 2) ] (FS.to_list r.FS.flow)
    | Error _ -> fail "flow.mli: an error"
    end;
    begin match FS.edmonds_karp g ~source:"s" ~sink:"t" with
    | Ok r ->
        check int "flow.mli, edmonds_karp: the value" 4 r.FS.value;
        check (list string) "flow.mli, edmonds_karp: the cut" [ "s"; "a" ] r.FS.cut
    | Error _ -> fail "flow.mli, edmonds_karp: an error"
    end

(* the example in README.md *)
let readme () =
    let module Net = Ordgraph.Make_ord (String) in
    let module Net_flow = Flow.Make (Net) (Int) in
    let n = Net.(empty |> add_vertex "S" |> add_vertex "T"
                 |> add_weight 3 "S" "T" |> add_vertex "M"
                 |> add_weight 2 "S" "M" |> add_weight 1 "M" "T") in
    match Net_flow.dinitz n ~source:"S" ~sink:"T" with
    | Ok r -> check (pair int (list string)) "README" (4, [ "S"; "M" ]) (r.Net_flow.value, r.Net_flow.cut)
    | Error _ -> fail "README: an error"

let verified_errors () =
    let g = graph diamond in
    List.iter (fun (name, run) ->
        let err what expected r = match r, expected with
            | Error F.Same_vertex, `Same | Error F.Not_a_flow, `Not_flow -> ()
            | Error (F.Not_a_vertex v), `Vertex v' when v = v' -> ()
            | Error (F.Out_of_rounds f), `Rounds x -> check int (name ^ ": " ^ what) x (F.value g f 0)
            | _ -> fail (name ^ ": " ^ what) in
        err "the source is the sink" `Same (run ?initial:None ?max_rounds:None g ~source:1 ~sink:1);
        err "no such source" (`Vertex 7) (run ?initial:None ?max_rounds:None g ~source:7 ~sink:3);
        err "no such sink" (`Vertex 8) (run ?initial:None ?max_rounds:None g ~source:0 ~sink:8);
        err "above capacity" `Not_flow
            (run ?initial:(Some (F.of_list [ (0, 1, 2); (1, 3, 2) ])) ?max_rounds:None g ~source:0 ~sink:3);
        err "not kept" `Not_flow (run ?initial:(Some (F.of_list [ (0, 1, 1) ])) ?max_rounds:None g ~source:0 ~sink:3);
        err "on no edge" `Not_flow (run ?initial:(Some (F.of_list [ (0, 3, 1) ])) ?max_rounds:None g ~source:0 ~sink:3);
        (* Dinitz counts phases: see [dinitz_phases] *)
        if name <> "dinitz" then begin
        err "no rounds" (`Rounds 0) (run ?initial:None ?max_rounds:(Some 0) g ~source:0 ~sink:3);
        err "one round" (`Rounds 1) (run ?initial:None ?max_rounds:(Some 1) g ~source:0 ~sink:3);
        (* the round that finds no path counts too *)
        err "two rounds" (`Rounds 2) (run ?initial:None ?max_rounds:(Some 2) g ~source:0 ~sink:3);
        check int (name ^ ": three rounds") 2 (ok name (run ?initial:None ?max_rounds:(Some 3) g ~source:0 ~sink:3)).F.value
        end)
        algos

(* Dinitz's [?max_rounds] counts phases: in the diamond, the first finds
   both paths, the second that there is none left; a path longer than the
   shortest takes a phase of its own *)
let dinitz_phases () =
    let rounds what x r = match r with
        | Ok r -> check int what x r.F.value
        | Error _ -> fail what in
    let stopped what g x r = match r with
        | Error (F.Out_of_rounds f) -> check int what x (F.value g f 0)
        | _ -> fail what in
    let g = graph diamond in
    stopped "the diamond, no phases" g 0 (F.dinitz ~max_rounds:0 g ~source:0 ~sink:3);
    stopped "the diamond, one phase" g 2 (F.dinitz ~max_rounds:1 g ~source:0 ~sink:3);
    rounds "the diamond, two phases" 2 (F.dinitz ~max_rounds:2 g ~source:0 ~sink:3);
    (* s = 0, a = 1, b = 2, c = 3, t = 4: s - a - t, then s - b - c - t *)
    let nw = { n = 5; s = 0; t = 4; es = [ (0, 1, 1); (1, 4, 1); (0, 2, 1); (2, 3, 1); (3, 4, 1) ] } in
    let g = graph nw in
    stopped "a longer path, one phase" g 1 (F.dinitz ~max_rounds:1 g ~source:0 ~sink:4);
    stopped "a longer path, two phases" g 2 (F.dinitz ~max_rounds:2 g ~source:0 ~sink:4);
    rounds "a longer path, three phases" 2 (F.dinitz ~max_rounds:3 g ~source:0 ~sink:4);
    rounds "a longer path, by default" 2 (F.dinitz g ~source:0 ~sink:4)

(* a flow to start from, given one way and sent back: Edmonds-Karp then
   takes back what goes along 1 -> 2 *)
let verified_initial () =
    let g = graph diamond in
    let initial = F.of_list [ (0, 1, 1); (1, 2, 1); (2, 3, 1) ] in
    check bool "a flow" true (F.is_flow g ~source:0 ~sink:3 initial);
    check int "worth 1" 1 (F.value g initial 0);
    List.iter (fun (name, run) ->
        let r = ok name (run ?initial:(Some initial) ?max_rounds:None g ~source:0 ~sink:3) in
        check int (name ^ ": the maximum") 2 r.F.value;
        check int (name ^ ": 1 -> 2 sent back") 0 (F.flow_on r.F.flow 1 2))
        algos

(* an undirected edge carries flow either way, up to its weight *)
let verified_undirected () =
    let g = U.(empty |> add_vertex 0 |> add_vertex 1 |> add_vertex 2 |> add_vertex 3
               |> add_weight 2 0 1 |> add_weight 2 2 1 |> add_weight 1 0 2 |> add_weight 3 2 3) in
    (match FU.edmonds_karp g ~source:0 ~sink:3 with
     | Ok r -> check int "0 to 3" 3 r.FU.value
     | Error _ -> fail "an error");
    (match FU.ford_fulkerson g ~source:3 ~sink:0 with
     | Ok r -> check int "3 to 0" 3 r.FU.value
     | Error _ -> fail "an error");
    match FU.dinitz g ~source:3 ~sink:0 with
    | Ok r -> check int "dinitz: 3 to 0" 3 r.FU.value
    | Error _ -> fail "an error"

let verified_max nw =
    let g = graph nw in
    List.for_all (fun (_, run) ->
        match run ?initial:None ?max_rounds:None g ~source:nw.s ~sink:nw.t with
        | Error F.Same_vertex -> nw.s = nw.t
        | Error _ -> false
        | Ok r ->
            r.F.value = min_cut nw
            && F.is_flow g ~source:nw.s ~sink:nw.t r.F.flow
            && F.value g r.F.flow nw.s = r.F.value
            && List.mem nw.s r.F.cut && not (List.mem nw.t r.F.cut)
            && cut_capacity nw r.F.cut = r.F.value
            && List.for_all (fun (u, v, x) -> x > 0 && x <= capacity nw u v) (F.to_list r.F.flow))
        algos

(* the same value as the legacy algorithms *)
let verified_legacy nw =
    nw.s = nw.t
    || (match F.edmonds_karp (graph nw) ~source:nw.s ~sink:nw.t with
        | Ok r -> r.F.value = value (Fl.edmondskarp (Fl.Flowtbl.create 16) nw.s nw.t (old_graph nw))
        | Error _ -> false)

(* stop after a round, then start again from that flow *)
let verified_resume nw =
    nw.s = nw.t
    || begin
        let g = graph nw in
        let f, x = match F.ford_fulkerson ~max_rounds:1 g ~source:nw.s ~sink:nw.t with
            | Ok r -> r.F.flow, r.F.value
            | Error (F.Out_of_rounds f) -> f, F.value g f nw.s
            | Error _ -> fail "an error" in
        List.for_all (fun (_, run) ->
            match run ?initial:(Some f) ?max_rounds:None g ~source:nw.s ~sink:nw.t with
            | Ok r -> r.F.value = min_cut nw && r.F.value >= x
            | Error _ -> false)
            algos
    end

(* larger networks, a few hundred edges: Dinitz gives a maximum flow worth
   as much as Edmonds-Karp's, and a cut as large *)
let big_network =
    let open QCheck.Gen in
    let gen =
        int_range 2 40 >>= fun n ->
        list_size (int_bound (6 * n)) (triple (int_bound (n - 1)) (int_bound (n - 1)) (int_range 1 20)) >>= fun raw ->
        let tbl = Hashtbl.create 64 in
        let es = List.filter (fun (u, v, _) ->
            u <> v && not (Hashtbl.mem tbl (u, v)) && (Hashtbl.add tbl (u, v) (); true)) raw in
        return { n; es; s = 0; t = n - 1 } in
    QCheck.make ~print:print_network gen

let dinitz_big nw =
    let g = graph nw in
    match F.dinitz g ~source:nw.s ~sink:nw.t, F.edmonds_karp g ~source:nw.s ~sink:nw.t with
    | Ok d, Ok e ->
        d.F.value = e.F.value
        && F.is_flow g ~source:nw.s ~sink:nw.t d.F.flow
        && cut_capacity nw d.F.cut = d.F.value
    | _ -> false

(* Ford-Fulkerson ends, with integer capacities, within the capacity out of
   the source, less the value it starts from, plus one rounds
   ([ford_fulkerson_total]): from nothing, and from the flow after a
   round *)
let ford_fulkerson_bound nw =
    nw.s = nw.t
    || begin
        let g = graph nw in
        let c = List.fold_left (fun a (u, _, x) -> if u = nw.s then a + x else a) 0 nw.es in
        let max_from initial v =
            match F.ford_fulkerson ?initial ~max_rounds:(c - v + 1) g ~source:nw.s ~sink:nw.t with
            | Ok r -> r.F.value = min_cut nw
            | Error _ -> false in
        max_from None 0
        && (match F.ford_fulkerson ~max_rounds:1 g ~source:nw.s ~sink:nw.t with
            | Error (F.Out_of_rounds f) -> max_from (Some f) (F.value g f nw.s)
            | Ok _ -> true
            | Error _ -> false)
    end

(* Zarith weights. Amounts too large for an int: two routes of 3 * 10^18
   each, 6 * 10^18 in all, past max_int (about 4.6 * 10^18), which Int
   would wrap; and fractions, exact. *)
let zarith () =
    let big = Z.of_string "3000000000000000000" in
    let g = D.(empty |> add_vertex 0 |> add_vertex 1 |> add_vertex 2 |> add_vertex 3
               |> add_weight big 0 1 |> add_weight big 1 3 |> add_weight big 0 2 |> add_weight big 2 3) in
    (match FZ.dinitz g ~source:0 ~sink:3 with
     | Ok r ->
         check string "6 * 10^18" "6000000000000000000" (Z.to_string r.FZ.value);
         check bool "a flow" true (FZ.is_flow g ~source:0 ~sink:3 r.FZ.flow)
     | Error _ -> fail "Z: an error");
    let q a b = Q.make (Z.of_int a) (Z.of_int b) in
    let g = D.(empty |> add_vertex 0 |> add_vertex 1 |> add_vertex 2
               |> add_weight (q 1 3) 0 1 |> add_weight (q 1 2) 1 2 |> add_weight (q 1 7) 0 2) in
    match FQ.dinitz g ~source:0 ~sink:2 with
    | Ok r ->
        check string "1/3 + 1/7" "10/21" (Q.to_string r.FQ.value);
        check (list int) "the cut" [ 0 ] r.FQ.cut
    | Error _ -> fail "Q: an error"

(* in Zarith integers, the same value as the least cut; with every
   capacity over 7, a seventh of it, exactly *)
let zarith_max nw =
    let edges f = List.fold_left (fun g (u, v, c) -> D.add_weight (f c) u v g)
                    (List.fold_left (fun g v -> D.add_vertex v g) D.empty (List.init nw.n Fun.id)) nw.es in
    nw.s = nw.t
    || begin
        let gz = edges Z.of_int and gq = edges (fun c -> Q.make (Z.of_int c) (Z.of_int 7)) in
        match FZ.dinitz gz ~source:nw.s ~sink:nw.t, FQ.dinitz gq ~source:nw.s ~sink:nw.t with
        | Ok z, Ok q ->
            Z.equal z.FZ.value (Z.of_int (min_cut nw))
            && Q.equal q.FQ.value (Q.make (Z.of_int (min_cut nw)) (Z.of_int 7))
            && FQ.is_flow gq ~source:nw.s ~sink:nw.t q.FQ.flow
        | _ -> false
    end

(* ** Matchings as flows *)

(* the left side 0 .. k - 1, the right side k .. 2k - 1, edges from left to
   right; the unit network adds a source 2k and a sink 2k + 1 *)
let bipartite =
    let open QCheck.Gen in
    let gen =
        int_range 1 6 >>= fun k ->
        list_size (int_bound (2 * k * k / 3 + 1)) (pair (int_bound (k - 1)) (int_bound (k - 1))) >>= fun raw ->
        return (k, List.sort_uniq compare (List.map (fun (l, r) -> (l, k + r)) raw)) in
    QCheck.make ~print:(fun (k, es) ->
        Printf.sprintf "k = %d, edges = [%s]" k
            (String.concat "; " (List.map (fun (l, r) -> Printf.sprintf "%d-%d" l r) es))) gen

let unit_network k es =
    let src = 2 * k and snk = 2 * k + 1 in
    let g = List.fold_left (fun g v -> D.add_vertex v g) D.empty (List.init (2 * k + 2) Fun.id) in
    let g = List.fold_left (fun g l -> D.add_weight 1 src l g) g (List.init k Fun.id) in
    let g = List.fold_left (fun g r -> D.add_weight 1 (k + r) snk g) g (List.init k Fun.id) in
    List.fold_left (fun g (l, r) -> D.add_weight 1 l r g) g es, src, snk

(* a flow worth k exactly when Hall's condition holds on the left side, and
   the edges it uses are a matching as large as the flow *)
let flow_hall (k, es) =
    let net, src, snk = unit_network k es in
    let g = List.fold_left (fun g (l, r) -> D.add_edge l r g)
              (List.fold_left (fun g v -> D.add_vertex v g) D.empty (List.init (2 * k) Fun.id)) es in
    match F.edmonds_karp net ~source:src ~sink:snk with
    | Error _ -> false
    | Ok r ->
        (match F.dinitz net ~source:src ~sink:snk with Ok d -> d.F.value = r.F.value | Error _ -> false) &&
        let pairs = List.filter (fun (u, v, _) -> u < k && v >= k && v < 2 * k) (F.to_list r.F.flow) in
        let ls = List.map (fun (u, _, _) -> u) pairs and rs = List.map (fun (_, v, _) -> v) pairs in
        (r.F.value = k) = B.hall g (List.init k Fun.id)
        && List.length pairs = r.F.value
        && List.length (List.sort_uniq compare ls) = r.F.value
        && List.length (List.sort_uniq compare rs) = r.F.value

let () =
    run "Flow" [
        "legacy", [
            test_case "the diamond" `Quick examples;
            test_case "Edmonds-Karp: all it can along a path" `Quick one_round;
            test_case "the source is the sink" `Quick source_is_sink;
            test_case "a flow to start from" `Quick given_flow;
            test_case "an edge with no weight" `Quick no_weight;
            test_case "maxit" `Quick stops;
        ];
        "verified", [
            test_case "the diamond, and flow.mli" `Quick verified_examples;
            test_case "README" `Quick readme;
            test_case "errors" `Quick verified_errors;
            test_case "a flow to start from" `Quick verified_initial;
            test_case "an undirected graph" `Quick verified_undirected;
            test_case "Dinitz: its phases" `Quick dinitz_phases;
            test_case "Zarith: past max_int, and fractions" `Quick zarith;
        ];
        "verified properties", [
            prop "a maximum flow and a minimum cut" verified_max;
            prop "the same value as the legacy" verified_legacy;
            prop "from a flow, after a round" verified_resume;
            prop "Ford-Fulkerson: within its proved rounds" ford_fulkerson_bound;
            prop ~count:300 "Zarith: integers, and sevenths" zarith_max;
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:200 ~name:"Dinitz: as Edmonds-Karp, on larger networks" big_network dinitz_big);
            QCheck_alcotest.to_alcotest
              (QCheck.Test.make ~count:1000 ~name:"matchings: Hall's condition" bipartite flow_hall);
        ];
        "legacy properties", [
            prop "edmondskarp: a minimum cut" (legacy_max (fun c -> Fl.edmondskarp c));
            prop "fordfulkerson: a minimum cut" (legacy_max (fun c -> Fl.fordfulkerson c));
            prop "from a flow given one way" legacy_resume;
        ];
    ]
