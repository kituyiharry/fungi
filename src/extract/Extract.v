(** * Extraction of verified code from the [Fungi] theory to OCaml

    Everything extracted here lands in [adjgraph.ml]/[adjgraph.mli], exposed
    to OCaml as [Fungi_extracted.Adjgraph] (findlib: [fungi.extracted]) and
    used by the main library (src/applic/ngraph.ml).

    - [AdjGraph.Make]: the adjacency-set graph, as a functor over the vertex
      type, set and map (module types [Key], [SetSig], [MapSig]). [Ngraph]
      applies it to fungi's [TreeSet] and OCaml's [Map].

    To extract more code: [Require] it below and add its name to the
    [Extraction] command. If you instead extract several files (e.g. with
    [Separate Extraction]), list every generated module in [extracted_modules]
    in ./dune. *)

(* dune collects the output from this directory *)
Set Warnings "-extraction-default-directory".

From Stdlib Require Extraction.
From Stdlib Require Import ExtrOcamlBasic.
From Fungi.model Require AdjGraph.

Extraction "adjgraph.ml" AdjGraph.Make.
