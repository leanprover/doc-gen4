#!/usr/bin/env bash
#
# Regression test for the `sorryAx` dependency marker. It verifies that:
#   * a declaration that directly uses `sorry` keeps the existing `sorried`
#     marker (wavy underline, "declaration uses 'sorry'" tooltip);
#   * a declaration that only transitively depends on `sorryAx` gets the
#     `sorry_dep` marker (dashed underline, "declaration depends on 'sorry'"
#     tooltip);
#   * a declaration independent of `sorryAx` gets neither marker.
#
# Usage: run from the doc-gen4 repo root (or pass it as $1).
#   ./test/test-sorry-dep-docs.sh
#   ./test/test-sorry-dep-docs.sh /path/to/doc-gen4

set -euo pipefail

DOCGEN4_DIR="$(cd "${1:-$(dirname "$0")/..}" && pwd)"
TEST_DIR="$(mktemp -d)"

cleanup() { rm -rf "$TEST_DIR"; }
trap cleanup EXIT

echo "doc-gen4: $DOCGEN4_DIR"
echo "test project: $TEST_DIR"

# --- Setup ---

cp "$DOCGEN4_DIR/lean-toolchain" "$TEST_DIR/"

cat > "$TEST_DIR/lakefile.lean" << EOF
import Lake
open Lake DSL

package test

require «doc-gen4» from "$DOCGEN4_DIR"

lean_lib SorryDep
EOF

cat > "$TEST_DIR/SorryDep.lean" << 'EOF'
/-- Uses `sorry` directly. -/
theorem directSorry (p : Prop) : p → ¬ p := by
  intro h
  sorry

/-- Does not use `sorry` itself, but depends on `directSorry`. -/
theorem dependsOnSorry : False :=
  directSorry True trivial trivial

/-- Independent of `sorryAx`. -/
theorem sorryFree : True := trivial
EOF

export LEAN_ABORT_ON_PANIC=1
export DOCGEN_SRC=file
DOC_DIR="$TEST_DIR/.lake/build/doc"

# --- Build the docs ---

echo "=== Building SorryDep:docs ==="
(cd "$TEST_DIR" && lake build SorryDep:docs)

if [ ! -f "$DOC_DIR/SorryDep.html" ]; then
  echo "FAIL: SorryDep.html was not generated"
  find "$DOC_DIR" -name '*.html' | sort || true
  exit 1
fi
echo "OK: SorryDep.html exists"

# --- Check the markers ---

# The declaration blocks look like:
#   <div class="decl [sorried|sorry_dep]" id="directSorry"> ...
# Extract the class attribute of each declaration's outer div.
class_of() {
  grep -o "<div class=\"decl[^\"]*\" id=\"$1\">" "$DOC_DIR/SorryDep.html" | head -1
}

DIRECT="$(class_of directSorry)"
DEPENDS="$(class_of dependsOnSorry)"
CLEAN="$(class_of sorryFree)"

echo "directSorry:     $DIRECT"
echo "dependsOnSorry:  $DEPENDS"
echo "sorryFree:       $CLEAN"

fail=0

case "$DIRECT" in
  *"decl sorried"*) echo "OK: direct sorry use is marked 'sorried'" ;;
  *) echo "FAIL: directSorry should carry the 'sorried' class"; fail=1 ;;
esac

case "$DEPENDS" in
  *sorry_dep*) echo "OK: transitive sorryAx dependence is marked 'sorry_dep'" ;;
  *) echo "FAIL: dependsOnSorry should carry the 'sorry_dep' class"; fail=1 ;;
esac

case "$DEPENDS" in
  *sorried*) echo "FAIL: dependsOnSorry must not be marked 'sorried' (it does not use sorry directly)"; fail=1 ;;
  *) echo "OK: dependsOnSorry is not marked 'sorried'" ;;
esac

case "$CLEAN" in
  *sorried*|*sorry_dep*) echo "FAIL: sorryFree should carry neither marker"; fail=1 ;;
  *) echo "OK: sorryFree is unmarked" ;;
esac

if grep -qF "title=\"declaration depends on 'sorry'\"" "$DOC_DIR/SorryDep.html"; then
  echo "OK: tooltip for the dependency marker is present"
else
  echo "FAIL: missing 'declaration depends on sorry' tooltip"
  fail=1
fi

if [ "$fail" -eq 1 ]; then
  exit 1
fi
echo "=== All sorry-dependency marker checks passed ==="
