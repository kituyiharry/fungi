(* Runs one workload over and over, for a profiler to watch.

     profile.exe WORKLOAD [-size N] [-seconds S] [-out DIR] [-trace FILE]
     profile.exe -list

   Here it is plain code, for a sampling profiler such as Instruments or perf.
   Built in landmarks/, against a copy of the library that records every call,
   it also writes the call tree that it recorded to DIR (see probe.ml there).
   With -trace, it writes a timeline of the runs and of the garbage collector,
   for Perfetto, to FILE (see tracer.ml).

   scripts/profile.py runs it either way, and draws the flame graphs. *)

let () =
    let name = ref None and size = ref None and seconds = ref 5.0 and out = ref "_profile" in
    let list = ref false and trace = ref None in
    Arg.parse [
        "-size", Arg.Int (fun n -> size := Some n), "N  the size of the input (default: the workload's)";
        "-seconds", Arg.Set_float seconds, "S  run for about S seconds of CPU time (default 5)";
        "-out", Arg.Set_string out, "DIR  where to write what is recorded (default _profile)";
        "-trace", Arg.String (fun f -> trace := Some f), "FILE  write a Perfetto trace of the runs and the GC";
        "-list", Arg.Set list, " list the workloads";
    ] (fun s -> name := Some s) "profile.exe WORKLOAD [options]";
    if !list then Workloads.print_list ()
    else
        match Option.bind !name Workloads.find with
        | None -> prerr_endline "Which workload? -list shows them."; exit 2
        | Some w ->
            let n = Option.value !size ~default:w.profile in
            let run = w.prepare n in
            (* what was built before this is not recorded *)
            Probe.start ();
            if !trace <> None then Tracer.start ();
            let t0 = Sys.time () in
            let runs = ref 0 in
            while Sys.time () -. t0 < !seconds do Tracer.run run; incr runs done;
            let t = Sys.time () -. t0 in
            Probe.stop ~out:!out ~name:w.name;
            Option.iter (fun path -> Tracer.stop ~path ~name:w.name) !trace;
            Printf.printf "%s, size %d: %d runs in %.2fs, %.3f ms each (%s)\n" w.name n !runs t
                (1000. *. t /. float !runs) Probe.kind
