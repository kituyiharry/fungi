(* Nothing to record in the plain build: a sampling profiler watches from
   outside. landmarks/probe.ml is the version that records the calls. *)

let kind = "plain"
let start () = ()
let stop ~out:_ ~name:_ = ()
