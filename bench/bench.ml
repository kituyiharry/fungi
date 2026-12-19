(* Benchmarks of the extracted code, with core_bench: each workload of
   workloads.ml at each of its sizes.

     dune exec bench/bench.exe -- -list
     dune exec bench/bench.exe -- -only traverse -quota 2s
     dune exec bench/bench.exe -- -only adj/build -sizes 1000,10000,100000
     dune exec bench/bench.exe -- -csv > results.csv

   Every core_bench flag works too: -help lists them. *)

open Core
open Core_bench

let test (w : Workloads.t) sizes =
    Bench.Test.create_indexed ~name:w.name ~args:sizes (fun n ->
        let run = w.prepare n in
        Staged.stage run)

let tests only sizes =
    let wanted (w : Workloads.t) =
        List.is_empty only || List.exists only ~f:(fun s -> String.is_substring w.name ~substring:s)
    in
    List.filter_map Workloads.all ~f:(fun w ->
        if wanted w then Some (test w (Option.value sizes ~default:w.sizes)) else None)

let param =
    let open Command.Param in
    map
        (both
            (both
                (flag "-only" (listed string)
                    ~doc:"NAME run the workloads whose name contains NAME (repeatable)")
                (flag "-sizes" (optional (Arg_type.comma_separated int))
                    ~doc:"N,M,... the sizes to run, in place of each workload's own"))
            (flag "-list" no_arg ~doc:" list the workloads, and stop"))
        ~f:(fun ((only, sizes), list) (analysis_configs, display_config, mode) ->
            if list then Workloads.print_list ()
            else
                match tests only sizes, mode with
                | [], _ -> prerr_endline "No workload matches: -list shows them."
                | tests, `Run (save_to_file, run_config) ->
                    Bench.bench ~run_config ~analysis_configs ~display_config ?save_to_file tests
                | _, `From_file _ ->
                    prerr_endline "-load is not supported here: run the benchmarks again.")

let () =
    Command_unix.run
        (Bench.make_command_ext ~summary:"Benchmarks of the code extracted from the Rocq theory" param)
