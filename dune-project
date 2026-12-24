(lang dune 3.21)

(name fungi)
(version 0.2.0)

; fungi.opam is generated from the package stanza below: edit it here, not there.
(generate_opam_files true)

; Set the minimum OCaml version required
;(using mdx 0.4)  ; If you plan to have documentation tests
(using directory-targets 0.1)  ; If you need to generate files

; Rocq theories (src/theory), extraction to OCaml (src/extract) and
; QuickChick tests (test/rocq/theory, test/rocq/quickchick). rocq 0.11 needs
; dune >= 3.21.
(using rocq 0.11)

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
union-find they use. The older Graph module, which is not verified, is in the
library fungi.legacy.")

 (depends
  ; The library compiles with OCaml 4.14. bench/ needs OCaml 5 (runtime_events),
  ; and is built only if its libraries are installed.
  (ocaml (>= 4.14))
  ; dune itself, >= 3.21 (from the lang line above), which rocq 0.11 needs
  ; the theory (src/theory), extracted to OCaml at each build (src/extract)
  (rocq-core       (and (>= 9.1.1) (< 9.2)))
  (rocq-stdlib     (and (>= 9.0.0) (< 9.1)))
  (alcotest        :with-test)
  (qcheck-core     :with-test)
  (qcheck-alcotest :with-test)
  (core_bench      :with-test)
  ; bench/landmarks (scripts/profile.py) and scripts/coverage.sh
  (landmarks       :with-dev-setup)
  (landmarks-ppx   :with-dev-setup)
  (bisect_ppx      :with-dev-setup)
  ; QuickChick properties, extracted and run as OCaml tests
  (coq-quickchick  (and :with-test (>= 2.2.0)))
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
