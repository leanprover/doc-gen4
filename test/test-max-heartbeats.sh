#!/usr/bin/env bash
#
# Regression test for issue #335: the heartbeat limit of the documentation
# analysis is parameterizable via the `--maxHeartbeats` flag of the `single`
# and `genCore` subcommands, and via the `DOCGEN_MAX_HEARTBEATS` environment
# variable (which also works through `lake build <lib>:docs`).
#
# Usage: run from the doc-gen4 repo root (or pass it as $1).
#   bash test/test-max-heartbeats.sh
#   bash test/test-max-heartbeats.sh /path/to/doc-gen4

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
/-- A trivial declaration. -/
def greeting := "hello"
EOF

# Reuse doc-gen4's already-materialized dependencies when available: the pins
# are identical (the test requires doc-gen4 from a local path), and this keeps
# the test independent of flaky network fetches.
if [ -d "$DOCGEN4_DIR/.lake/packages" ]; then
  mkdir -p "$TEST_DIR/.lake"
  cp -r "$DOCGEN4_DIR/.lake/packages" "$TEST_DIR/.lake/packages"
fi

cd "$TEST_DIR"

# The `docInfo` facet computes a source URI; use local file links so the test
# project needs no git remote.
export DOCGEN_SRC=file

# Build the module and populate the database once with the default limit; this
# also builds the doc-gen4 executable used below.
lake build Test
lake build Test:docInfo
[ -f .lake/build/api-docs.db ] || { echo "FAIL: api-docs.db was not created"; exit 1; }
echo "OK: default run populated the database"

# 1. A non-numeric flag value is rejected before any analysis happens.
set +e
out="$(lake env doc-gen4 single --build .lake/build --maxHeartbeats bogus Test api-docs.db https://example.invalid/Test.lean 2>&1)"
code=$?
set -e
if [ "$code" -eq 0 ]; then
  echo "FAIL: --maxHeartbeats bogus was accepted"
  exit 1
fi
case "$out" in
  *"invalid maxHeartbeats value 'bogus'"*) echo "OK: non-numeric flag rejected" ;;
  *) echo "FAIL: unexpected error output for --maxHeartbeats bogus:"; echo "$out"; exit 1 ;;
esac

# 2. A tiny limit reaches the analysis configuration: analyzing core Init with
#    a 1-heartbeat limit times out (reported as warnings for the individual
#    declarations) and the error message names the configured limit.
set +e
out="$(lake env doc-gen4 genCore --build .lake/build --maxHeartbeats 1 Init api-docs.db 2>&1)"
code=$?
set -e
case "$out" in
  *"maximum number of heartbeats (1) has been reached"*) echo "OK: --maxHeartbeats 1 reached the analysis config" ;;
  *) echo "FAIL: expected a heartbeat error mentioning the limit 1:"; echo "$out"; exit 1 ;;
esac

# 3. An explicit, generously sized limit succeeds.
if ! out="$(lake env doc-gen4 single --build .lake/build --maxHeartbeats 100000 Test api-docs.db https://example.invalid/Test.lean 2>&1)"; then
  echo "FAIL: --maxHeartbeats 100000 failed:"; echo "$out"; exit 1
fi
echo "OK: explicit limit succeeds"

# 4. The environment variable is honored when no flag is given.
set +e
out="$(DOCGEN_MAX_HEARTBEATS=1 lake env doc-gen4 genCore --build .lake/build Init api-docs.db 2>&1)"
code=$?
set -e
case "$out" in
  *"maximum number of heartbeats (1) has been reached"*) echo "OK: DOCGEN_MAX_HEARTBEATS=1 reached the analysis config" ;;
  *) echo "FAIL: expected a heartbeat error mentioning the limit 1:"; echo "$out"; exit 1 ;;
esac

# 5. The flag takes precedence over the environment variable.
if ! out="$(DOCGEN_MAX_HEARTBEATS=1 lake env doc-gen4 single --build .lake/build --maxHeartbeats 100000 Test api-docs.db https://example.invalid/Test.lean 2>&1)"; then
  echo "FAIL: flag did not take precedence over DOCGEN_MAX_HEARTBEATS:"; echo "$out"; exit 1
fi
echo "OK: flag takes precedence over the environment variable"

# 6. The environment variable also flows through the Lake facet: an invalid
#    value makes `lake build` fail with the validation error.
rm -rf .lake/build/doc-data
set +e
out="$(DOCGEN_MAX_HEARTBEATS=bogus lake build Test:docInfo 2>&1)"
code=$?
set -e
if [ "$code" -eq 0 ]; then
  echo "FAIL: DOCGEN_MAX_HEARTBEATS=bogus lake build Test:docInfo succeeded"
  exit 1
fi
case "$out" in
  *"invalid maxHeartbeats value 'bogus'"*) echo "OK: DOCGEN_MAX_HEARTBEATS flows through the Lake facet" ;;
  *) echo "FAIL: unexpected lake build output:"; echo "$out"; exit 1 ;;
esac

echo "SUCCESS: maxHeartbeats is parameterizable via flag and environment"
