#!/usr/bin/env bash
#
# Regression test for the hover signatures of declaration links (DOCGEN_LINK_HOVERS):
#   * `fetch` (the default) adds no titles and includes link-hovers.js;
#   * `inline` puts the target's signature in a `title` on links in signatures and on Verso
#     docstring references, for documented declarations and for external ones alike;
#   * `table` lists each page's signatures once in a JSON table, gives links a `data-sig` index into
#     it, and includes signatures.js, for documented and external declarations alike;
#   * `inline` and `table` also give variables in signatures their type as a title;
#   * `none` adds neither.
#
# Usage: run from the doc-gen4 repo root (or pass it as $1).
#   ./test/test-link-hovers.sh
#   ./test/test-link-hovers.sh /path/to/doc-gen4

set -euo pipefail

DOCGEN4_DIR="$(cd "${1:-$(dirname "$0")/..}" && pwd)"
TEST_DIR="$(mktemp -d)"

# Set KEEP_TEST_DIR=1 to keep the test project for inspection.
cleanup() { if [ "${KEEP_TEST_DIR:-0}" != 1 ]; then rm -rf "$TEST_DIR"; fi; }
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

lean_lib Dep
lean_lib Proj
EOF

cat > "$TEST_DIR/Dep.lean" << 'EOF'
/-- A constant of the dependency. -/
def depConst (n : Nat) : Nat := n
EOF

cat > "$TEST_DIR/Proj.lean" << 'EOF'
import Dep

/-- A helper constant. -/
def helper : Nat := 1

set_option doc.verso true

/-- Relates {name}`helper` to {name}`depConst`. -/
theorem usesBoth (n : Nat) (h : n = helper) : depConst n = n := rfl
EOF

export LEAN_ABORT_ON_PANIC=1
export DOCGEN_SRC=file
export DOCGEN_VERSO_RENDER=native

FAIL=0

# Checks that file $1 contains each of the given strings.
check_contains() {
  local file="$1"
  shift
  for needle in "$@"; do
    if grep -qF -- "$needle" "$file"; then
      echo "OK: $(basename "$file") contains: $needle"
    else
      echo "FAIL: $(basename "$file") does not contain: $needle"
      FAIL=1
    fi
  done
}

# Checks that file $1 contains none of the given strings.
check_absent() {
  local file="$1"
  shift
  for needle in "$@"; do
    if grep -qF -- "$needle" "$file"; then
      echo "FAIL: $(basename "$file") unexpectedly contains: $needle"
      FAIL=1
    else
      echo "OK: $(basename "$file") does not contain: $needle"
    fi
  done
}

# Checks that in file $1, the link with href $2 has the signature $3 in the page's signature table.
check_table() {
  local file="$1" href="$2" sig="$3"
  if python3 - "$file" "$href" "$sig" <<'PY'
import json, re, sys
page, href, sig = open(sys.argv[1]).read(), sys.argv[2], sys.argv[3]
table = json.loads(re.search(r'<script type="application/json" id="signature-table">(.*?)</script>', page).group(1))
assert len(table) == len(set(table)), "a signature appears twice in the table"
indices = re.findall(r'<a href="' + re.escape(href) + r'" data-sig="(\d+)"', page)
assert indices, "no link to " + href + " has a data-sig"
for i in indices:
    assert table[int(i)] == sig, table[int(i)]
PY
  then
    echo "OK: $(basename "$file") links $href to the signature: $sig"
  else
    echo "FAIL: $(basename "$file") does not link $href to the signature: $sig"
    FAIL=1
  fi
}

# Builds the docs of Proj with the given DOCGEN_LINK_HOVERS (empty: unset), in directory $2, and
# copies the page to $3.
build_docs() {
  local mode="$1" dir="$2" out="$3"
  shift 3
  if [ -z "$mode" ]; then
    (cd "$dir" && env -u DOCGEN_LINK_HOVERS "$@" lake build Proj:docs)
  else
    (cd "$dir" && env DOCGEN_LINK_HOVERS="$mode" "$@" lake build Proj:docs)
  fi
  cp "$dir/.lake/build/doc/Proj.html" "$out"
}

SCRIPT_TAG='link-hovers.js"></script>'
HELPER_SIG='title="helper : Nat"'
DEP_SIG='title="depConst (n : Nat) : Nat"'
TABLE_SCRIPT_TAG='signatures.js"></script>'
VAR_TITLE='<span class="fn" title="Nat">n</span>'

# --- fetch (the default) ---

echo "=== fetch ==="
FETCH="$TEST_DIR/fetch.html"
build_docs "" "$TEST_DIR" "$FETCH"
check_contains "$FETCH" \
  "$SCRIPT_TAG" \
  '<a href="./Proj.html#helper">helper</a>' \
  '<code><a href="./Proj.html#helper">helper</a></code>'
check_absent "$FETCH" "$HELPER_SIG" "$DEP_SIG" "$TABLE_SCRIPT_TAG" "$VAR_TITLE" 'data-sig='
if [ -f "$TEST_DIR/.lake/build/doc/link-hovers.js" ]; then
  echo "OK: link-hovers.js is written"
else
  echo "FAIL: link-hovers.js is not written"
  FAIL=1
fi

# --- inline ---

echo "=== inline ==="
INLINE="$TEST_DIR/inline.html"
build_docs inline "$TEST_DIR" "$INLINE"
check_contains "$INLINE" \
  "<a href=\"./Proj.html#helper\" $HELPER_SIG>helper</a>" \
  "<a href=\"./Dep.html#depConst\" $DEP_SIG>depConst</a>" \
  "<code><a href=\"./Proj.html#helper\" $HELPER_SIG>helper</a></code>"
check_contains "$INLINE" "$VAR_TITLE"
check_absent "$INLINE" "$SCRIPT_TAG" "$TABLE_SCRIPT_TAG" 'data-sig='

# --- table ---

echo "=== table ==="
TABLE="$TEST_DIR/table.html"
build_docs table "$TEST_DIR" "$TABLE"
check_contains "$TABLE" "$TABLE_SCRIPT_TAG" "$VAR_TITLE" '<code><a href="./Proj.html#helper" data-sig="'
check_absent "$TABLE" "$SCRIPT_TAG" "$HELPER_SIG" "$DEP_SIG"
check_table "$TABLE" ./Proj.html#helper "helper : Nat"
check_table "$TABLE" ./Dep.html#depConst "depConst (n : Nat) : Nat"
if [ -f "$TEST_DIR/.lake/build/doc/signatures.js" ]; then
  echo "OK: signatures.js is written"
else
  echo "FAIL: signatures.js is not written"
  FAIL=1
fi

# --- none ---

echo "=== none ==="
NONE="$TEST_DIR/none.html"
build_docs none "$TEST_DIR" "$NONE"
check_contains "$NONE" '<a href="./Proj.html#helper">helper</a>'
check_absent "$NONE" "$SCRIPT_TAG" "$TABLE_SCRIPT_TAG" "$HELPER_SIG" "$DEP_SIG" "$VAR_TITLE" 'data-sig='

# --- inline, documenting the project without its dependencies ---

echo "=== inline, with external dependencies ==="
LOCAL_DIR="$TEST_DIR/local-only"
mkdir -p "$LOCAL_DIR"
cp "$TEST_DIR/lean-toolchain" "$TEST_DIR"/*.lean "$LOCAL_DIR/"
LOCAL="$TEST_DIR/local-inline.html"
build_docs inline "$LOCAL_DIR" "$LOCAL" \
  DOCGEN_LOCAL_MODULE_ROOTS=Proj DOCGEN_DEPS_DOCS_URL=https://deps.example/
# External declarations get their signature from `ppSignature`, when the externals are recorded.
check_contains "$LOCAL" \
  "<a href=\"https://deps.example/find/?pattern=depConst#doc\" $DEP_SIG>depConst</a>" \
  'title="Eq.{u_1} {α : Sort u_1} : α → α → Prop"'

# Table hovers cover external declarations the same way.
LOCAL_TABLE="$TEST_DIR/local-table.html"
build_docs table "$LOCAL_DIR" "$LOCAL_TABLE" \
  DOCGEN_LOCAL_MODULE_ROOTS=Proj DOCGEN_DEPS_DOCS_URL=https://deps.example/
check_table "$LOCAL_TABLE" "https://deps.example/find/?pattern=depConst#doc" "depConst (n : Nat) : Nat"

# Switching the mode rebuilds the HTML, and recording the externals again drops their signatures.
LOCAL_FETCH="$TEST_DIR/local-fetch.html"
build_docs "" "$LOCAL_DIR" "$LOCAL_FETCH" \
  DOCGEN_LOCAL_MODULE_ROOTS=Proj DOCGEN_DEPS_DOCS_URL=https://deps.example/
check_contains "$LOCAL_FETCH" "$SCRIPT_TAG"
check_absent "$LOCAL_FETCH" "$DEP_SIG"

if [ "$FAIL" -eq 1 ]; then
  exit 1
fi

echo "SUCCESS: declaration links show hover signatures in each DOCGEN_LINK_HOVERS mode"
