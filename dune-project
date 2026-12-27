(lang dune 3.21)

(name fungi)
(version 0.2.0)

; fungi.opam is generated from the package stanza below: edit it here, not there.
(generate_opam_files true)

; Set the minimum OCaml version required
;(using mdx 0.4)  ; If you plan to have documentation tests

; The Rocq theory that the verified modules are extracted from is a repository
; of its own, rocq-fungi. It writes the extracted files into this one, where
; they are committed: building fungi needs no Rocq.

; Package definition
(source (github kituyiharry/fungi))
(homepage "https://harryk.dev/articles/fungi")
(license MIT)
(authors "Harry K <harryk@harryk.dev>")
(maintainers "Harry K <kituyiharry@github.com>")

(package
 (name fungi)
 (synopsis "Functional graphs, with algorithms proved correct in Rocq")
 (description "Persistent graphs (adjacency sets, arc lists, undirected graphs and matrices)
and their algorithms: traversals, cycles, topological sorting, maximal cliques,
Eulerian trails, strongly connected components, minimum spanning trees,
shortest paths, matchings and maximum flows. Each is extracted from a Rocq
model in which it is proved correct, as are the Fibonacci heap and the
union-find they use; the model and the proofs are in rocq-fungi. The older
Graph module, which is not verified, is in the library fungi.legacy.")

 (depends
  ; The library compiles with OCaml 4.14. bench/ needs OCaml 5 (runtime_events),
  ; and is built only if its libraries are installed.
  (ocaml (>= 4.14))
  ; dune itself, >= 3.21 (from the lang line above)
  (alcotest        :with-test)
  (qcheck-core     :with-test)
  (qcheck-alcotest :with-test)
  (core_bench      :with-test)
  ; bench/landmarks (scripts/profile.py) and scripts/coverage.sh
  (landmarks       :with-dev-setup)
  (landmarks-ppx   :with-dev-setup)
  (bisect_ppx      :with-dev-setup)
  ; test/graph/flow_tests.ml and bench/: Z and Q weights
  (zarith          :with-test)
  ; test/graph/serde_tests.ml, through fungi.sexp
  (sexplib0        :with-test)
  (parsexp         :with-test)
  (ppx_sexp_conv   :with-test)
  (odoc            :with-doc))

 ; fungi.sexp (src/sexp) is built only if both are installed
 (depopts sexplib0 parsexp)

 ; Tags help people find your package
 (tags
  ("graph" "persistent" "functional" "networks" "verified" "rocq")))

; Package formatting preferences
(formatting
 (enabled_for ocaml))

; If you use cppo or other preprocessors
;(preprocessor_deps
 ;(file1.txt as file1)
 ;(file2.txt as file2))

; Use the newest OCaml features
;(using menhir 2.1)  ; If you need parser generation
;(using ctypes 0.3)  ; If you have C bindings
