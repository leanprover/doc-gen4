#!/usr/bin/env bash
#
# Regression test for native rendering of Verso declaration and module docstrings
# (DOCGEN_VERSO_RENDER=native), including forward references resolved from their deferred checks,
# and for the default Markdown rendering of the same docstrings.
#
# Usage: run from the doc-gen4 repo root (or pass it as $1).
#   ./test/test-verso-docstrings.sh
#   ./test/test-verso-docstrings.sh /path/to/doc-gen4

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

lean_lib VersoDoc
EOF

# A user-defined role that records the same deferred name check as `{name (scope := ...)}`, so
# deferred references are resolved by their check, whatever role recorded them.
mkdir -p "$TEST_DIR/VersoDoc"
cat > "$TEST_DIR/VersoDoc/Role.lean" << 'EOF'
module

public meta import Lean.Elab.DocString
public meta import Lean.Elab.DocString.Builtin
public section
open Lean Elab Doc

/-- A reference to a declaration in the current module that may be declared later in the file. -/
@[doc_role]
meta def forward (xs : TSyntaxArray ``Lean.Doc.Parser.inline) : DocM (Inline ElabInline) := do
  Lean.Doc.name none (.import #[← getMainModule]) xs
EOF

cat > "$TEST_DIR/VersoDoc.lean" << 'EOF'
import VersoDoc.Role

/-- A helper constant. -/
def helper : Nat := 1

set_option doc.verso true

/-!
# Module overview

This module mentions {name}`Nat.succ`, maths $`x^2`, {lit}`documented`, which is declared later,
and the same declaration as a forward reference {name (scope := "VersoDoc")}`documented`.

## Module details

Details text.
-/

/--
A paragraph with _emphasized_ and *bold* text, maths $`x^2` and $$`\sum_i i`, and a code span `helper`.

A forward reference {name (scope := "VersoDoc")}`later`, a reference to {name}`helper`, one with a different spelling {name (full := Nat.succ)}`succ`, a term
{lean}`helper + 1`, a tactic {tactic}`simp`, a module {module}`VersoDoc` and a
[link](https://example.com/docs).

* first item
* second item

3. third
4. fourth

```lean
example : helper = 1 := rfl
```

# Using `helper` here

Section text.

## A subsection

Subsection text.
-/
def documented : Nat := helper + 1

/-!
### Later details

This snippet continues the section opened above and refers to {name}`documented`, and through a
custom role to {forward}`later` and the misspelled {forward}`laterr`.
-/

/-- A declaration after the docstrings that refer to it. -/
def later : Nat := 2
EOF

export LEAN_ABORT_ON_PANIC=1
export DOCGEN_SRC=file
DOC_DIR="$TEST_DIR/.lake/build/doc"
HTML="$DOC_DIR/VersoDoc.html"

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

# --- Native rendering ---

(cd "$TEST_DIR" && DOCGEN_VERSO_RENDER=native lake build VersoDoc:docs)
cp "$HTML" "$TEST_DIR/native.html"
NATIVE="$TEST_DIR/native.html"

check_contains "$NATIVE" \
  '<p>A paragraph with <em>emphasized</em> and <strong>bold</strong> text, maths $x^2$ and $$\sum_i i$$, and a code span <code><a href="./VersoDoc.html#helper">helper</a></code>.</p>' \
  '<code><a href="./VersoDoc.html#helper" title="helper : Nat">helper</a></code>' \
  '<code><a href="./Init/Prelude.html#Nat.succ" title="Nat.succ (n : Nat) : Nat">succ</a></code>' \
  '<code><a href="./VersoDoc.html#helper" title="helper : Nat">helper</a> + <span title="Nat">1</span></code>' \
  '<code><a href="./tactics.html#Lean.Parser.Tactic.simp">simp</a></code>' \
  '<code><a href="./VersoDoc.html">VersoDoc</a></code>' \
  '<a href="https://example.com/docs">link</a>' \
  '<ul><li><p>first item</p></li><li><p>second item</p></li></ul>' \
  '<ol start="3"><li><p>third</p></li>' \
  '<pre><code>example : <a href="./VersoDoc.html#helper" title="helper : Nat">helper</a> = <span title="Nat">1</span> := <a href="./Init/Prelude.html#rfl" title="rfl.{u} {α : Sort u} {a : α} : a = a">rfl</a>' \
  '<h1 id="Using-helper-here" class="markdown-heading">Using <code><a href="./VersoDoc.html#helper">helper</a></code> here <a class="hover-link" href="#Using-helper-here">#</a></h1>' \
  '<h2 id="A-subsection" class="markdown-heading">A subsection <a class="hover-link" href="#A-subsection">#</a></h2>' \
  '<p>Subsection text.</p>'

# Verso module docstrings, including forward references resolved from their deferred checks.
check_contains "$NATIVE" \
  '<div class="mod_doc"><h1 id="Module-overview" class="markdown-heading">Module overview <a class="hover-link" href="#Module-overview">#</a></h1>' \
  'This module mentions <code><a href="./Init/Prelude.html#Nat.succ" title="Nat.succ (n : Nat) : Nat">Nat.succ</a></code>, maths $x^2$, <code><a href="./VersoDoc.html#documented">documented</a></code>, which is declared later,' \
  'and the same declaration as a forward reference <code><a href="./VersoDoc.html#documented" title="documented : Nat">documented</a></code>.</p>' \
  '<h2 id="Module-details" class="markdown-heading">Module details <a class="hover-link" href="#Module-details">#</a></h2><p>Details text.</p></div>' \
  '<div class="mod_doc"><h3 id="Later-details" class="markdown-heading">Later details <a class="hover-link" href="#Later-details">#</a></h3>' \
  'refers to <code><a href="./VersoDoc.html#documented" title="documented : Nat">documented</a></code>, and through a' \
  'custom role to <code><a href="./VersoDoc.html#later" title="later : Nat">later</a></code> and the misspelled <code>laterr</code>.' \
  'A forward reference <code><a href="./VersoDoc.html#later" title="later : Nat">later</a></code>, a reference to'

# --- Markdown rendering (the default) ---

(cd "$TEST_DIR" && env -u DOCGEN_VERSO_RENDER lake build VersoDoc:docs)
cp "$HTML" "$TEST_DIR/markdown.html"
MARKDOWN="$TEST_DIR/markdown.html"

check_contains "$MARKDOWN" \
  '<em>emphasized</em>' \
  '<div class="mod_doc"><h1 id="Module-overview" class="markdown-heading">' \
  '<h3 id="Later-details" class="markdown-heading">' \
  '<h1 id="Using-helper-here" class="markdown-heading">' \
  '<h2 id="A-subsection" class="markdown-heading">'
# Exact links and hover titles only come from native rendering.
check_absent "$MARKDOWN" \
  'title="helper : Nat"' \
  'tactics.html#Lean.Parser.Tactic.simp'

if [ "$FAIL" -eq 1 ]; then
  echo "--- native HTML for the module docstrings and documented ---"
  sed -n '/<div class="mod_doc">/,/<\/main>/p' "$NATIVE" | head -c 12000 || true
  echo
  exit 1
fi

echo "SUCCESS: Verso declaration and module docstrings are rendered natively and as Markdown"
