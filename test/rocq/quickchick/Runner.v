(** * Extraction of the QuickChick suite to OCaml

    Produces qc_props.ml, linked by qc_main.ml into a dune test. The
    [Extract Constant] lines bind each [Parameter] from
    ../theory/GraphProps.v to its OCaml implementation in fungi_shim.ml. *)

(* dune collects the output from this directory *)
Set Warnings "-extraction-default-directory".

From Stdlib Require Import List.
Import ListNotations.
From QuickChick Require Import QuickChick.
From FungiTest Require Import GraphProps.

Extract Constant fungi_edges  => "Fungi_shim.edges".
Extract Constant fungi_wedges => "Fungi_shim.wedges".
Extract Constant fungi_remove => "Fungi_shim.remove".
Extract Constant fungi_remove_edges => "Fungi_shim.remove_edges".
Extract Constant fungi_find_cycle => "Fungi_shim.find_cycle".
Extract Constant fungi_traverse => "Fungi_shim.traverse".

(** Named tests. Each is a thunk, so extraction doesn't run it at module
    load time. *)
Definition tests : list (string * (unit -> Result)) :=
  [ ("Adjgraph edges = spec edges"%string,   fun _ => quickCheck check_edges_agree);
    ("Adjgraph wedges = spec wedges"%string, fun _ => quickCheck check_wedges_agree);
    ("Adjgraph remove_vertex = spec removal"%string, fun _ => quickCheck check_remove_agree);
    ("Adjgraph remove_edge = spec edge removal"%string, fun _ => quickCheck check_remove_edges_agree);
    ("Acyclic, directed = spec cycles"%string, fun _ => quickCheck (check_cycle_right true));
    ("Acyclic, undirected = spec cycles"%string, fun _ => quickCheck (check_cycle_right false));
    ("Traverse, breadth-first = spec reachability"%string, fun _ => quickCheck (check_traverse_right true));
    ("Traverse, depth-first = spec reachability"%string, fun _ => quickCheck (check_traverse_right false)) ].

Definition passed (r : Result) : bool :=
  match r with Success _ _ _ _ => true | _ => false end.

Definition report (r : Result) : string := show r.

Extraction "qc_props.ml" tests passed report.
