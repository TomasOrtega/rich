#!/usr/bin/env bash
# Run the parity tests of one area interpreted (no linking needed):
#   scripts/run_parity.sh Core [name-prefix ...]
# The area module tests/Parity/<Area>.lean must define `Tests.Parity.<Area>.cases : Array Tests.Case`.
set -euo pipefail
area="$1"; shift || true
cd "$(dirname "$0")/.."
if ! command -v lake >/dev/null; then
  tc="$(cat lean-toolchain)"; tc="${tc//\//--}"; tc="${tc//:/---}"
  export PATH="$HOME/.elan/toolchains/$tc/bin:$PATH"
fi
export LEAN_NUM_THREADS="${LEAN_NUM_THREADS:-1}"
nice lake build "tests.Parity.${area}" >/dev/null
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
filters=""
for f in "$@"; do filters="$filters, \"$f\""; done
filters="[${filters#, }]"
cat > "$tmp/Run.lean" <<LEAN
import tests.Parity.${area}
def main : IO UInt32 := do
  let n ← Tests.runCases Tests.Parity.${area}.cases ${filters} (verbose := false)
  return if n == 0 then 0 else 1
LEAN
nice lake env lean --run "$tmp/Run.lean"
