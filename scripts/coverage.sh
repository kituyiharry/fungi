#!/bin/sh
# Which lines of the OCaml library (src/applic) the tests run, with bisect_ppx.
#
#   scripts/coverage.sh            run every test, then report
#
# It runs `dune test` with the library instrumented, writes an HTML report to
# _coverage/index.html (each file, its lines marked run or not), and prints
# the coverage of each file. Run it from anywhere; dune must be on the PATH
# (opam exec -- if needed).
#
# The tests run again in full (--force), the QuickChick properties included,
# so that each counts. The instrumented build replaces the usual one in _build,
# and the next plain `dune build` rebuilds the library.
set -eu
cd "$(dirname "$0")/.."

# counts from an earlier run would add up with this one
find _build/default -name 'bisect*.coverage' -delete 2>/dev/null || true
rm -rf _coverage

dune build @runtest --instrument-with bisect_ppx --force

bisect-ppx-report html --coverage-path _build/default -o _coverage
bisect-ppx-report summary --coverage-path _build/default --per-file
echo "HTML report: _coverage/index.html"
