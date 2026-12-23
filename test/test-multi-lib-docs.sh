#!/usr/bin/env bash
#
# Regression test for the `docs` facet. It verifies that:
#   * one `lake build` of several libraries produces HTML for all of them;
#   * protected declarations keep their modifier in HTML and search headers;
#   * an incremental build of a third library keeps the pages of the first two;
#   * a change in a module reaches the HTML, whether the module is a library
#     root or an import of one;
#   * a removed declaration and a changed docstring reach the HTML;
#   * a rebuild with no change leaves the build up to date;
#   * a change in one library leaves the docs of the other libraries up to date;
#   * building the docInfo facet again for unchanged modules leaves the HTML
#     up to date.
#
# Usage: run from the doc-gen4 repo root (or pass it as $1).
#   ./test/test-multi-lib-docs.sh
#   ./test/test-multi-lib-docs.sh /path/to/doc-gen4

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

lean_lib LibA
lean_lib LibB
lean_lib LibC
EOF

mkdir -p "$TEST_DIR/LibA"
cat > "$TEST_DIR/LibA.lean" << 'EOF'
import LibA.Basic

/-- A greeting from LibA -/
def libAGreeting := "hello from A"
EOF

cat > "$TEST_DIR/LibA/Basic.lean" << 'EOF'
/-- A greeting from LibA.Basic -/
def libABasicGreeting := "hello from A.Basic"
EOF

cat > "$TEST_DIR/LibB.lean" << 'EOF'
/-- A greeting from LibB -/
def libBGreeting := "hello from B"

namespace LibB
protected theorem needsNamespace : True := trivial
theorem plainName : True := trivial
protected abbrev answer := 42
protected unsafe def rawValue := 12

structure Record where
  protected mk ::
  protected field : Nat

inductive Choice where
  | protected special
  | regular
end LibB
EOF

cat > "$TEST_DIR/LibC.lean" << 'EOF'
/-- A greeting from LibC -/
def libCGreeting := "hello from C"
EOF

export LEAN_ABORT_ON_PANIC=1
export DOCGEN_SRC=file
DOC_DIR="$TEST_DIR/.lake/build/doc"
DOC_DATA_DIR="$TEST_DIR/.lake/build/doc-data"

check_html() {
  local fail=0
  for mod in "$@"; do
    if [ ! -f "$DOC_DIR/$mod.html" ]; then
      echo "FAIL: $mod.html was not generated"
      fail=1
    else
      echo "OK: $mod.html exists"
    fi
  done
  if [ "$fail" -eq 1 ]; then
    echo "Listing $DOC_DIR/:"
    find "$DOC_DIR" -name '*.html' | sort
    exit 1
  fi
}

check_up_to_date() {
  for lib in "$@"; do
    if (cd "$TEST_DIR" && lake build "$lib:docs" --no-build); then
      echo "OK: $lib:docs is up to date"
    else
      echo "FAIL: $lib:docs is out of date"
      exit 1
    fi
  done
}

# --- Phase 1: build LibA and LibB concurrently ---

echo "=== Building LibA:docs and LibB:docs ==="
(cd "$TEST_DIR" && lake build LibA:docs LibB:docs)
check_html LibA LibB

# Check the displayed modifier while keeping the search filter's kind unchanged.
python3 - "$DOC_DIR/LibB.html" "$DOC_DATA_DIR/declaration-data-LibB.bmp" <<'PY'
import json
from pathlib import Path
import sys

page = Path(sys.argv[1]).read_text(encoding="utf-8")
data = json.loads(Path(sys.argv[2]).read_text(encoding="utf-8"))
decls = {d["info"]["name"]: d for d in data["declarations"]}
for name, kind, description in [
    ("LibB.needsNamespace", "theorem", "protected theorem"),
    ("LibB.plainName", "theorem", "theorem"),
    ("LibB.answer", "def", "protected abbrev"),
    ("LibB.rawValue", "def", "protected unsafe def"),
]:
    decl = decls[name]
    assert decl["info"]["kind"] == kind, name
    assert f'<span class="decl_kind">{description}</span>' in decl["header"], name
    assert decl["header"] in page, name

# Nested members have their own search headers and appear inline on the page.
for name, label in [
    ("LibB.Record.mk", "protected mk ::"),
    ("LibB.Record.field", "protected field"),
    ("LibB.Choice.special", "protected special"),
]:
    assert 'class="decl_kind">protected ' in decls[name]["header"], name
    member = page.split(f'id="{name}"', 1)[1].split("</li>", 1)[0]
    assert label in " ".join(member.split()), name
PY

# --- Phase 2: add LibC incrementally, verify A and B survive ---

echo "=== Building LibC:docs incrementally ==="
(cd "$TEST_DIR" && lake build LibC:docs)
check_html LibA LibB LibC

# --- Phase 3: modify LibA, ensure that the change shows up in the HTML ---

echo "=== Adding a declaration to LibA and building LibA:docs again ==="
cat >> "$TEST_DIR/LibA.lean" << 'EOF'

/-- A second greeting from LibA -/
def libAGreetingAgain := "hello again from A"
EOF
(cd "$TEST_DIR" && lake build LibA:docs)
if grep -q 'libAGreetingAgain' "$DOC_DIR/LibA.html"; then
  echo "OK: the page of LibA shows the new declaration"
else
  echo "FAIL: the page of LibA does not show libAGreetingAgain"
  exit 1
fi

# --- Phase 4: ensure that all three libraries are up to date now that LibA:docs is rebuilt ---

echo "=== Checking that no library needs a rebuild ==="
check_up_to_date LibA LibB LibC

# --- Phase 5: ensure that changes in non-root modules are reflected in HTML ---

echo "=== Adding a declaration to LibA/Basic.lean and building LibA:docs again ==="
cat >> "$TEST_DIR/LibA/Basic.lean" << 'EOF'

/-- A second greeting from LibA.Basic -/
def libABasicGreetingAgain := "hello again from A.Basic"
EOF
(cd "$TEST_DIR" && lake build LibA:docs)
if grep -q 'libABasicGreetingAgain' "$DOC_DIR/LibA/Basic.html"; then
  echo "OK: the page of LibA.Basic shows the new declaration"
else
  echo "FAIL: the page of LibA.Basic does not show libABasicGreetingAgain"
  exit 1
fi
check_html LibA LibB LibC

# --- Phase 6: remove a declaration and change a docstring, ensure that the HTML is updated ---

echo "=== Removing a declaration from LibA, changing a docstring, and building LibA:docs again ==="
cat > "$TEST_DIR/LibA.lean" << 'EOF'
import LibA.Basic

/-- A revised greeting from LibA -/
def libAGreeting := "hello from A"
EOF
(cd "$TEST_DIR" && lake build LibA:docs)
if grep -q 'libAGreetingAgain' "$DOC_DIR/LibA.html"; then
  echo "FAIL: the page of LibA still shows the removed libAGreetingAgain"
  exit 1
else
  echo "OK: the page of LibA omits the removed declaration"
fi
if grep -q 'A revised greeting from LibA' "$DOC_DIR/LibA.html"; then
  echo "OK: the page of LibA shows the new docstring"
else
  echo "FAIL: the page of LibA does not show the new docstring"
  exit 1
fi
if grep -q 'A greeting from LibA' "$DOC_DIR/LibA.html"; then
  echo "FAIL: the page of LibA still shows the old docstring"
  exit 1
else
  echo "OK: the page of LibA omits the old docstring"
fi

# --- Phase 7: build the docInfo facet again for unchanged modules, ensure that the HTML stays up to date ---

echo "=== Removing the docInfo markers of LibA and building LibA:docInfo again ==="
rm "$DOC_DATA_DIR/LibA.doc" "$DOC_DATA_DIR/LibA.Basic.doc"
(cd "$TEST_DIR" && lake build LibA:docInfo)
for marker in LibA.doc LibA.Basic.doc; do
  if [ ! -f "$DOC_DATA_DIR/$marker" ]; then
    echo "FAIL: $marker was not written again"
    exit 1
  fi
done
check_up_to_date LibA

echo "SUCCESS: All three libraries have HTML documentation"
