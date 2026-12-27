(* A timeline of a workload, for Perfetto: each run of the workload, and what
   the runtime did meanwhile, from OCaml's own runtime events.

   [start] turns the recording on, [run] marks one run of the workload, and
   [stop] writes the trace in the Chrome trace format, which
   https://ui.perfetto.dev opens (in the browser: the file stays local), and
   prints a summary.

   In the trace:
   - each run is a slice named "run"; click it for its numbers: how long it
     took, the time in the GC, the minor GCs and major slices in it, and the
     memory it allocated and promoted;
   - the collector's phases are slices nested where they happened, with plain
     names ("GC pause", "minor GC", "major GC", "major slice", "mark", ...);
     the runtime's own name for each is in its details;
   - four counter tracks: the memory allocated in the minor heap and the memory
     promoted, both as running totals (their slope is the rate), and the size
     of the major heap and of what is live in it. The runtime's other counters,
     which only matter to work on the runtime itself, are left out.

   Reading the events between runs allocates too (about 3 MB a run for
   traverse/bfs): the counter tracks include it, the numbers of each run don't,
   but the collections it brings about can fall within a run.

   The runtime keeps its events in a file, PID.events, in the current directory
   or in $OCAML_RUNTIME_EVENTS_DIR (read when the program starts), and removes
   it when the program ends. Its ring buffer holds a limited number of events:
   they are read after each run, and any that were overwritten before then are
   counted and reported. *)

module RE = Runtime_events

type RE.User.tag += Run

let run_event = RE.User.register "fungi.run" Run RE.Type.span

let word = float (Sys.word_size / 8)
let mb bytes = bytes /. 1e6
let ms ns = ns /. 1e6

(* The phases, in plain words. A minor GC stops the world, so it runs inside a
   "GC pause" (stw_leader: with one domain, this one leads every pause). *)
let label (p : RE.runtime_phase) =
    match p with
    | RE.EV_STW_LEADER -> "GC pause"
    | RE.EV_MINOR -> "minor GC"
    | RE.EV_MINOR_CLEAR -> "minor: clear"
    | RE.EV_MINOR_LOCAL_ROOTS -> "minor: local roots"
    | RE.EV_MINOR_GLOBAL_ROOTS -> "minor: global roots"
    | RE.EV_MINOR_REMEMBERED_SET -> "minor: remembered set"
    | RE.EV_MINOR_FINALIZED -> "minor: finalisers"
    | RE.EV_MAJOR -> "major GC"
    | RE.EV_MAJOR_SLICE -> "major slice"
    | RE.EV_MAJOR_MARK -> "mark"
    | RE.EV_MAJOR_MARK_ROOTS -> "mark roots"
    | RE.EV_MAJOR_SWEEP -> "sweep"
    | RE.EV_MAJOR_GC_PHASE_CHANGE -> "major: next phase"
    | RE.EV_MAJOR_GC_STW -> "major: stop the world"
    | RE.EV_MAJOR_GC_CYCLE_DOMAINS -> "major: next cycle"
    | RE.EV_MAJOR_FINISH_MARKING -> "major: end of marking"
    | RE.EV_MAJOR_FINISH_SWEEPING -> "major: end of sweeping"
    | RE.EV_MAJOR_FINISH_CYCLE -> "major: end of cycle"
    | RE.EV_COMPACT -> "compaction"
    | p -> String.map (function '_' -> ' ' | c -> c) (RE.runtime_phase_name p)

(* one run, as it is recorded *)
type run = {
    time : float;          (* ns *)
    gc : float;            (* ns in the outermost phases of the collector *)
    minors : int;
    slices : int;
    allocated : float;     (* bytes *)
    promoted : float;      (* bytes *)
}

type t = {
    cursor : RE.cursor;
    callbacks : RE.Callbacks.t;
    out : Buffer.t;
    mutable t0 : int64 option;     (* the first timestamp: the trace starts at 0 *)
    mutable lost : int;
    stacks : (int, (RE.runtime_phase * int64) list) Hashtbl.t; (* open phases, by domain *)
    pauses : (RE.runtime_phase, float list) Hashtbl.t;  (* each outermost phase, ns *)
    (* the runs *)
    mutable first_run : int64 option;
    mutable last_run : int64 option;
    mutable runs : run list;
    mutable current : int64 option;   (* when the run going on began *)
    mutable run_gc : float;
    mutable run_minors : int;
    mutable run_slices : int;
    mutable memory : float * float;   (* what the run allocated and promoted, from Gc *)
    (* the counters *)
    mutable total_allocated : float;  (* bytes, since the recording began *)
    mutable total_promoted : float;
    mutable pool_live : float;        (* words *)
    mutable large : float;
}

let state : t option ref = ref None

(* microseconds since the first event, as Chrome's format counts *)
let ts st t =
    let t = RE.Timestamp.to_int64 t in
    let t0 = match st.t0 with Some t0 -> t0 | None -> st.t0 <- Some t; t in
    (t, Int64.to_float (Int64.sub t t0) /. 1000.)

let event st fields =
    if Buffer.length st.out > 0 then Buffer.add_string st.out ",\n";
    Buffer.add_char st.out '{';
    Buffer.add_string st.out (String.concat "," fields);
    Buffer.add_char st.out '}'

let str k v = Printf.sprintf "%S:%S" k v
let num k v = Printf.sprintf "%S:%.3f" k v
let int k v = Printf.sprintf "%S:%d" k v
let args l = Printf.sprintf "\"args\":{%s}" (String.concat "," l)

(* A phase that ends without having begun, in the trace, began before the
   recording did: it is left out, so that each slice has both ends. *)
let phase st ph d t p =
    let raw, us = ts st t in
    let emit extra =
        event st ([ str "name" (label p); str "cat" "gc"; str "ph" ph;
                    num "ts" us; int "pid" 1; int "tid" d ] @ extra) in
    let stack = Option.value (Hashtbl.find_opt st.stacks d) ~default:[] in
    if ph = "B" then begin
        emit [ args [ str "runtime" (RE.runtime_phase_name p) ] ];
        Hashtbl.replace st.stacks d ((p, raw) :: stack)
    end
    else match stack with
        | (p', start) :: rest when p' = p ->
            emit [];
            Hashtbl.replace st.stacks d rest;
            let time = Int64.to_float (Int64.sub raw start) in
            if st.current <> None then begin
                if p = RE.EV_MINOR then st.run_minors <- st.run_minors + 1;
                if p = RE.EV_MAJOR_SLICE then st.run_slices <- st.run_slices + 1;
                if rest = [] then st.run_gc <- st.run_gc +. time
            end;
            if rest = [] then
                Hashtbl.replace st.pauses p
                    (time :: Option.value (Hashtbl.find_opt st.pauses p) ~default:[])
        | _ -> ()

let counter st d t (c : RE.runtime_counter) v =
    let track name value =
        let _, us = ts st t in
        event st [ str "name" name; str "ph" "C"; num "ts" us; int "pid" 1; int "tid" d;
                   args [ num "value" value ] ] in
    let v = float v in
    match c with
    | RE.EV_C_MINOR_ALLOCATED ->   (* bytes, since the last minor GC *)
        st.total_allocated <- st.total_allocated +. v;
        track "allocated, minor heap (MB)" (mb st.total_allocated)
    | RE.EV_C_MINOR_PROMOTED ->
        (* in this minor GC. Its documentation says words, but in OCaml 5.3 it
           counts bytes: in words, eight times more would be promoted than
           allocated, and than Gc counts. *)
        st.total_promoted <- st.total_promoted +. v;
        track "promoted (MB)" (mb st.total_promoted)
    | RE.EV_C_MAJOR_HEAP_WORDS -> track "major heap (MB)" (mb (v *. word))
    | RE.EV_C_MAJOR_HEAP_POOL_LIVE_WORDS | RE.EV_C_MAJOR_HEAP_LARGE_WORDS ->
        if c = RE.EV_C_MAJOR_HEAP_LARGE_WORDS then st.large <- v else st.pool_live <- v;
        track "major heap, live (MB)" (mb ((st.pool_live +. st.large) *. word))
    | _ -> ()

let user st d t ev (span : RE.Type.span) =
    match RE.User.tag ev, span with
    | Run, Begin ->
        let raw, us = ts st t in
        if st.first_run = None then st.first_run <- Some raw;
        st.current <- Some raw;
        st.run_gc <- 0.; st.run_minors <- 0; st.run_slices <- 0;
        event st [ str "name" "run"; str "cat" "workload"; str "ph" "B";
                   num "ts" us; int "pid" 1; int "tid" d ]
    | Run, End ->
        let raw, us = ts st t in
        st.last_run <- Some raw;
        let start = Option.value st.current ~default:raw in
        st.current <- None;
        let allocated, promoted = st.memory in
        let r = { time = Int64.to_float (Int64.sub raw start); gc = st.run_gc;
                  minors = st.run_minors; slices = st.run_slices; allocated; promoted } in
        let index = List.length st.runs in
        st.runs <- r :: st.runs;
        (* Perfetto adds the arguments of the end to the slice *)
        event st [ str "name" "run"; str "cat" "workload"; str "ph" "E";
                   num "ts" us; int "pid" 1; int "tid" d;
                   args [ int "run" index; num "ms" (ms r.time); num "gc_ms" (ms r.gc);
                          int "minor_gcs" r.minors; int "major_slices" r.slices;
                          num "allocated_mb" (mb r.allocated);
                          num "promoted_mb" (mb r.promoted) ] ]
    | _ -> ()

let start () =
    RE.start ();
    let rec st = lazy {
        cursor = RE.create_cursor None;
        callbacks =
            RE.Callbacks.create
                ~runtime_begin:(fun d t p -> phase (Lazy.force st) "B" d t p)
                ~runtime_end:(fun d t p -> phase (Lazy.force st) "E" d t p)
                ~runtime_counter:(fun d t c v -> counter (Lazy.force st) d t c v)
                ~lost_events:(fun _ n -> (Lazy.force st).lost <- (Lazy.force st).lost + n)
                ()
            |> RE.Callbacks.add_user_event RE.Type.span (fun d t ev v -> user (Lazy.force st) d t ev v);
        out = Buffer.create (1 lsl 20);
        t0 = None; lost = 0;
        stacks = Hashtbl.create 4; pauses = Hashtbl.create 16;
        first_run = None; last_run = None; runs = []; current = None;
        run_gc = 0.; run_minors = 0; run_slices = 0; memory = (0., 0.);
        total_allocated = 0.; total_promoted = 0.; pool_live = 0.; large = 0.;
    } in
    state := Some (Lazy.force st)

let poll st = ignore (RE.read_poll st.cursor st.callbacks None)

(* words allocated (in either heap) and promoted, from the GC's own counts *)
let memory () =
    let s = Gc.quick_stat () in
    (Gc.minor_words () +. s.major_words -. s.promoted_words, s.promoted_words)

(* [run f] runs [f] as one run of the workload, marked on the timeline *)
let run f =
    match !state with
    | None -> f ()
    | Some st ->
        let a0, p0 = memory () in
        RE.User.write run_event Begin;
        f ();
        RE.User.write run_event End;
        let a1, p1 = memory () in
        st.memory <- ((a1 -. a0) *. word, (p1 -. p0) *. word);
        poll st

(* ---- the summary ---- *)

let sorted l = let a = Array.of_list l in Array.sort compare a; a
let pct a p = a.(min (Array.length a - 1) (truncate (p *. float (Array.length a))))
let mean f l = List.fold_left (fun s x -> s +. f x) 0. l /. float (List.length l)

let summary st name =
    match st.first_run, st.last_run, st.runs with
    | Some a, Some b, (_ :: _ as runs) when b > a ->
        let wall = Int64.to_float (Int64.sub b a) in
        let times = sorted (List.map (fun r -> r.time) runs) in
        Printf.printf "%s: %d runs, %.0f ms from the first to the last\n"
            name (List.length runs) (ms wall);
        Printf.printf "  run time    fastest %.2f ms, median %.2f, 95%% %.2f, slowest %.2f\n"
            (ms times.(0)) (ms (pct times 0.5)) (ms (pct times 0.95))
            (ms times.(Array.length times - 1));
        Printf.printf "  each run    %.2f ms in the GC (%.0f%%), %.1f minor GCs, %.1f major slices,\n\
                      \              %.1f MB allocated, %.1f MB promoted\n"
            (ms (mean (fun r -> r.gc) runs))
            (100. *. mean (fun r -> r.gc) runs /. mean (fun r -> r.time) runs)
            (mean (fun r -> float r.minors) runs) (mean (fun r -> float r.slices) runs)
            (mb (mean (fun r -> r.allocated) runs)) (mb (mean (fun r -> r.promoted) runs));
        let rows = Hashtbl.fold (fun p l acc -> (p, sorted l) :: acc) st.pauses [] in
        let total a = Array.fold_left (+.) 0. a in
        let rows = List.sort (fun (_, a) (_, b) -> compare (total b) (total a)) rows in
        Printf.printf "  in the GC   %% of the time   times     each: median      99%%  longest\n";
        List.iter (fun (p, a) ->
            Printf.printf "    %-12s %8.1f%% %9d  %12.3f ms %7.3f %8.3f\n"
                (label p) (100. *. total a /. wall) (Array.length a)
                (ms (pct a 0.5)) (ms (pct a 0.99)) (ms a.(Array.length a - 1))) rows
    | _ -> ()

let stop ~path ~name =
    match !state with
    | None -> ()
    | Some st ->
        poll st;
        RE.pause ();
        let oc = open_out path in
        Printf.fprintf oc
            "{\"displayTimeUnit\":\"ms\",\"traceEvents\":[\n\
             {\"name\":\"process_name\",\"ph\":\"M\",\"pid\":1,\"args\":{\"name\":%S}},\n\
             {\"name\":\"thread_name\",\"ph\":\"M\",\"pid\":1,\"tid\":0,\"args\":{\"name\":\"domain 0\"}}%s"
            name (if Buffer.length st.out > 0 then ",\n" else "");
        Buffer.output_buffer oc st.out;
        output_string oc "\n]}\n";
        close_out oc;
        summary st name;
        if st.lost > 0 then
            Printf.printf "%d events were overwritten before they were read: the trace misses them.\n" st.lost;
        Printf.printf "Wrote %s: open it at https://ui.perfetto.dev\n" path
