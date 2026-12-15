(** * Extraction of verified code from the [Fungi] theory to OCaml

    Everything extracted here lands in [adjgraph.ml]/[adjgraph.mli];
    src/applic/dune copies them into the main library as [Fungi.Adjgraph],
    so the modules in src/applic can use them directly.

    - [AdjGraph.Make]: the adjacency-set graph, as a functor over a set and
      a map (module types [SetSig], [MapSig]). These extract to subsets of
      OCaml's [Set.S] and [Map.S], so OCaml code applies it to them as they
      are: [Adjgraph.Make (Set.Make (String)) (Map.Make (String))].

    To extract more code: [Require] it below and add its name to the
    [Extraction] command. If you instead extract several files (e.g. with
    [Separate Extraction]), list every generated module in [extracted_modules]
    in ./dune and copy each one in src/applic/dune. *)

(* dune collects the output from this directory *)
Set Warnings "-extraction-default-directory".

From Stdlib Require Extraction.
From Stdlib Require Import ExtrOcamlBasic List.
From Fungi.model Require AdjGraph.

(** ** Rocq's list functions as OCaml's [List]

    Without these, extraction copies each list function it needs into the
    output. Each line is trusted, like [ExtrOcamlBasic]: the OCaml function
    must compute the same result as the Rocq one. 

    WARN: Argument orders differ for the folds, hence the wrappers. 
          [flat_map] is [List.concat_map] (not [List.flatten], which takes no function). 
          Unused lines cost nothing. 
 *)

Extract Inlined Constant app        => "List.append".
Extract Inlined Constant rev        => "List.rev".
Extract Inlined Constant map        => "List.map".
Extract Inlined Constant flat_map   => "List.concat_map".
Extract Inlined Constant filter     => "List.filter".
Extract Inlined Constant find       => "List.find_opt".
Extract Inlined Constant forallb    => "List.for_all".
Extract Inlined Constant existsb    => "List.exists".
(* Rocq: fold_left f l a, fold_right f a l; OCaml: fold_left f a l, fold_right f l a *)
Extract Inlined Constant fold_left  => "(fun f l a -> List.fold_left  f a l)".
Extract Inlined Constant fold_right => "(fun f a l -> List.fold_right f l a)".

Extraction "adjgraph.ml" AdjGraph.Make.
