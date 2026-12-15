(** * Extraction of verified code from the [Fungi] theory to OCaml

    Everything extracted here lands in [adjgraph.ml]/[adjgraph.mli];
    src/applic/dune copies them into the main library as [Fungi.Adjgraph],
    so the modules in src/applic can use them directly.

    - [AdjGraph.Make]: the adjacency-set graph, as a functor over the vertex
      type, set and map (module types [Key], [SetSig], [MapSig]). OCaml code
      applies it to an OCaml set and map, e.g. [Set.Make] / [Map.Make] (see
      test/rocq/quickchick/fungi_shim.ml).

    To extract more code: [Require] it below and add its name to the
    [Extraction] command. If you instead extract several files (e.g. with
    [Separate Extraction]), list every generated module in [extracted_modules]
    in ./dune and copy each one in src/applic/dune. *)

(* dune collects the output from this directory *)
Set Warnings "-extraction-default-directory".

From Stdlib Require Extraction.
From Stdlib Require Import ExtrOcamlBasic.
From Fungi.model Require AdjGraph.

Extraction "adjgraph.ml" AdjGraph.Make.
