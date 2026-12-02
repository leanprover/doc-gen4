#!/usr/bin/env bash
#
# Regression test for issue #184: auto-generated structure projections.
#
# The parent projection of a `class ... extends ...` (e.g. `CommMonoid.toMonoid`)
# is a registered instance. It must not be rendered as a separate declaration
# (it does not exist in the source code), but it has to show up in computed
# instance data — in particular in the `instances` search-index map, so that the
# parent class's "instances" list includes it. Plain (non-class) parent
# projections such as `B.toA` are not instances and must keep their previous
# treatment.
#
# Usage: run from the doc-gen4 repo root (or pass it as $1).
#   bash test/test-projection-instances.sh
#   bash test/test-projection-instances.sh /path/to/doc-gen4

set -euo pipefail

DOCGEN4_DIR="$(cd "${1:-$(dirname "$0")/..}" && pwd)"
TEST_DIR="$(mktemp -d)"

cleanup() { rm -rf "$TEST_DIR"; }
trap cleanup EXIT

echo "doc-gen4: $DOCGEN4_DIR"
echo "test project: $TEST_DIR"

cp "$DOCGEN4_DIR/lean-toolchain" "$TEST_DIR/"

cat > "$TEST_DIR/lakefile.lean" << EOF
import Lake
open Lake DSL

package test

require «doc-gen4» from "$DOCGEN4_DIR"

lean_lib Test
EOF

cat > "$TEST_DIR/Test.lean" << 'EOF'
structure A where
  x : Nat

structure B extends A where
  y : Nat

class Monoid (M : Type) where
  one : M

class CommMonoid (M : Type) extends Monoid M where
  comm : ∀ a b : M, a = b

instance : Monoid Nat where one := 1
EOF

export LEAN_ABORT_ON_PANIC=1
export DOCGEN_SRC=file

DOC_DIR="$TEST_DIR/.lake/build/doc"

echo "=== Building Test:docs ==="
(cd "$TEST_DIR" && lake build Test:docs)

fail=0

check() { # check <description> <jq assertion on the search index>
  local desc="$1" assertion="$2"
  if jq -e "$assertion" "$DOC_DIR/declarations/declaration-data.bmp" > /dev/null; then
    echo "OK: $desc"
  else
    echo "FAIL: $desc"
    fail=1
  fi
}

check \
  "class parent projection CommMonoid.toMonoid is in the search index" \
  '.declarations["CommMonoid.toMonoid"] != null'

check \
  "class parent projection CommMonoid.toMonoid is recorded as an instance of Monoid" \
  '.declarations["CommMonoid.toMonoid"].kind == "instance"
   and (.instances["Monoid"] | index("CommMonoid.toMonoid") != null)'

check \
  "class parent projection CommMonoid.toMonoid links into the declaring module" \
  '.declarations["CommMonoid.toMonoid"].docLink | test("Test\\.html#CommMonoid\\.toMonoid$")'

check \
  "plain instance instMonoidNat is still recorded as an instance of Monoid" \
  '.instances["Monoid"] | index("instMonoidNat") != null'

check \
  "non-instance parent projection B.toA stays a plain (unrendered) def" \
  '.declarations["B.toA"] != null and .declarations["B.toA"].kind == "def"'

check \
  "non-instance parent projection B.toA is not listed as an instance anywhere" \
  '[.instances[][]] | index("B.toA") == null'

# The projection must not be rendered as a separate declaration block: its only
# anchor is the one inside the `extends` clause of the child structure.
if grep -q '<div class="decl" id="CommMonoid.toMonoid">' "$DOC_DIR/Test.html"; then
  echo "FAIL: CommMonoid.toMonoid is rendered as a separate declaration"
  fail=1
else
  echo "OK: CommMonoid.toMonoid is not rendered as a separate declaration"
fi

if grep -q '<span id="CommMonoid.toMonoid">' "$DOC_DIR/Test.html"; then
  echo "OK: CommMonoid.toMonoid anchor exists in the extends clause"
else
  echo "FAIL: CommMonoid.toMonoid anchor missing from the extends clause"
  fail=1
fi

if [ "$fail" -ne 0 ]; then
  echo "projection-instances test FAILED"
  exit 1
fi
echo "projection-instances test passed"
