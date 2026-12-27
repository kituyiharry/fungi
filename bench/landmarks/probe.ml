(* Records the calls of the library while a workload runs, with landmarks, and
   writes what it recorded to DIR:

     NAME.txt          the call tree, as text
     NAME.json         the same, for landmarks' own viewer
     NAME.time.folded  time spent in each function, by call path
     NAME.alloc.folded bytes allocated in each function, by call path

   A .folded file has one line per call path, "root;caller;...;callee value",
   where the value is what was spent in the callee itself. scripts/flamegraph.py
   draws it, and other tools read it too (speedscope, inferno, flamegraph.pl).

   Recursion is folded: a function that calls itself counts as one frame, with
   all of its time. Each recorded call costs a little, so functions that are
   small and called very often look slower than they are. *)

module G = Landmark.Graph

let kind = "landmarks"

let start () =
    Landmark.start_profiling
        ~profiling_options:{ Landmark.default_options with allocated_bytes = true; output = Silent }
        ()

(* The workload's name, as a file name *)
let file_name name = String.map (function '/' | ' ' -> '-' | c -> c) name

(* Folded stacks: each node's own share of [measure], by its path from the
   root. Frames may not contain ';', which separates them. *)
let folded g ~root_name ~measure oc =
    let frame n = if n.G.kind = G.Root then root_name
                  else String.map (function ';' -> ',' | '\n' -> ' ' | c -> c) (G.label g n) in
    let rec walk path n =
        let path = frame n :: path in
        let kids = List.filter (fun k -> k.G.kind = G.Normal) (G.children g n) in
        let own = measure n -. List.fold_left (fun s k -> s +. measure k) 0. kids in
        if own > 0. then
            Printf.fprintf oc "%s %.0f\n" (String.concat ";" (List.rev path)) own;
        List.iter (walk path) kids
    in
    walk [] (G.root g)

let with_file path f =
    let oc = open_out path in
    Fun.protect ~finally:(fun () -> close_out oc) (fun () -> f oc)

let stop ~out ~name =
    Landmark.stop_profiling ();
    let g = Landmark.export ~label:name () in
    if not (Sys.file_exists out) then Sys.mkdir out 0o755;
    let base = Filename.concat out (file_name name) in
    with_file (base ^ ".txt") (fun oc -> G.output ~threshold:0.5 oc g);
    with_file (base ^ ".json") (fun oc -> G.output_json oc g);
    with_file (base ^ ".time.folded")
        (folded g ~root_name:name ~measure:(fun n -> n.G.time));
    with_file (base ^ ".alloc.folded")
        (folded g ~root_name:name ~measure:(fun n -> float n.G.allocated_bytes));
    Printf.printf "Wrote %s.{txt,json,time.folded,alloc.folded}\n" base
