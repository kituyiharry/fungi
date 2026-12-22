#!/bin/sh
# Removes the OCaml files that stepping through src/extract/Extract.v in an
# editor leaves in src/extract. Its Extraction commands write there when run
# outside dune. Nothing reads them: git and dune ignore them, and the build
# extracts its own into _build. They go stale as soon as the theory changes.
#
#   scripts/clean_extract.sh        remove them
#   scripts/clean_extract.sh -n     only list them
#   dune build @clean-extract       remove them, through dune
#
# Only the modules that src/extract/dune lists in extracted_modules are
# removed, and only if git does not track them.

set -eu

# under dune, the action runs in _build: DUNE_SOURCEROOT is the source tree
root=${DUNE_SOURCEROOT:-$(cd "$(dirname "$0")/.." && pwd)}
dir=$root/src/extract

dry=false
case "${1:-}" in
  -n) dry=true ;;
  "") ;;
  *) echo "usage: $0 [-n]" >&2; exit 2 ;;
esac

# the names in (extracted_modules ...), which may span lines
modules=$(sed -n '/(extracted_modules/,/)/p' "$dir/dune" | tr -d '()' | sed 's/extracted_modules//')

count=0
for m in $modules; do
  for f in "$m.ml" "$m.mli"; do
    [ -e "$dir/$f" ] || continue
    if command -v git >/dev/null 2>&1 &&
       git -C "$root" ls-files --error-unmatch "src/extract/$f" >/dev/null 2>&1; then
      echo "kept src/extract/$f: git tracks it"
      continue
    fi
    if $dry; then echo "would remove src/extract/$f"; else rm -f "$dir/$f"; fi
    count=$((count + 1))
  done
done

if [ "$count" -eq 0 ]; then
  echo "src/extract: nothing to remove"
elif $dry; then
  echo "src/extract: $count files would be removed"
else
  echo "src/extract: removed $count files"
fi
