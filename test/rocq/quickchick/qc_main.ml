(* Runs the extracted QuickChick suite (Runner.v); exits non-zero on failure. *)

let to_string cs = String.of_seq (List.to_seq cs)

let () =
  let failed =
    List.fold_left
      (fun failed (name, run) ->
        let r = run () in
        let ok = Qc_props.passed r in
        Printf.printf "[%s] %s\n%s\n%!"
          (if ok then "PASS" else "FAIL")
          (to_string name)
          (to_string (Qc_props.report r));
        if ok then failed else failed + 1)
      0 Qc_props.tests
  in
  if failed > 0 then exit 1
