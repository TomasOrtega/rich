#!/bin/bash
# Benchmark Lean rich against Python rich on one dedicated core.
# Submit from the repo root:  sbatch bench/run_slurm.sh
# Env: PYTHON (default: .venv/bin/python, synced from uv.lock), REPEAT (default 7).
#SBATCH --job-name=rich-bench
#SBATCH --account=cses
#SBATCH --partition=cpu
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem=4G
#SBATCH --time=00:45:00
#SBATCH --output=bench/results/slurm-%j.out
set -euo pipefail
cd "${SLURM_SUBMIT_DIR:-$(dirname "$0")/..}"
# Python: the uv project's environment (pyproject.toml / uv.lock), unless PYTHON is set.
# The interpreter is called directly so uv's own startup is not timed.
if [ -z "${PYTHON:-}" ]; then
  uv sync --frozen --quiet
  PYTHON=.venv/bin/python
fi
REPEAT=${REPEAT:-7}
TOOLCHAIN=$(sed 's|leanprover/lean4:|leanprover--lean4---|' lean-toolchain)
command -v lake >/dev/null || export PATH=$HOME/.elan/toolchains/$TOOLCHAIN/bin:$PATH
export LEAN_NUM_THREADS=1
OUT=bench/results
TAG=${SLURM_JOB_ID:-local}
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

echo "host: $(hostname)  cpu: $(grep -m1 'model name' /proc/cpuinfo | cut -d: -f2)"
echo "python: $($PYTHON -V)  rich: $($PYTHON -I -c 'import importlib.metadata as m; print(m.version("rich"))')"
echo "lean: $(lean --version)"

lake build rich-bench rich-hello
BENCH=.lake/build/bin/rich-bench
HELLO=.lake/build/bin/rich-hello

# 1. Same output: every workload Lean implements must render byte-identical output.
$PYTHON -I bench/bench.py --dump "$TMP/py"
$BENCH --dump "$TMP/lean"
$PYTHON -I - "$TMP/py" "$TMP/lean" <<'PY'
import os, re, sys
py, lean = sys.argv[1], sys.argv[2]
norm = lambda s: re.sub(r"id=\d+;", "id=X;", s)
bad = 0
for f in sorted(os.listdir(lean)):
    same = norm(open(os.path.join(py, f)).read()) == norm(open(os.path.join(lean, f)).read())
    bad += not same
    print(f"output {f[:-4]:14s} {'identical' if same else 'DIFFERENT'}")
sys.exit(1 if bad else 0)
PY

# 2. Throughput (median seconds per op).
$PYTHON -I bench/bench.py --repeat "$REPEAT" --json "$OUT/python-$TAG.json"
$BENCH --repeat "$REPEAT" --json "$OUT/lean-$TAG.json"

# 3. Startup + one print, and peak memory (best of 10 wall times).
startup() {
  local best=999 t
  for _ in $(seq 10); do
    t=$( { /usr/bin/time -f '%e %M' "$@" >/dev/null; } 2>&1 | tail -1)
    best=$(echo "$t $best" | awk '{print ($1 < $3) ? $1 : $3}')
    rss=$(echo "$t" | awk '{print $2}')
  done
  echo "$best $rss"
}
read -r py_t py_rss < <(startup env TERM=xterm-256color "$PYTHON" -I -c \
  "from rich import print; print('[bold magenta]Hello[/] :wave: world 42')")
read -r lean_t lean_rss < <(startup env TERM=xterm-256color $HELLO)
{
  echo "| startup + one print | Python rich | Lean rich |"
  echo "|---|---:|---:|"
  echo "| wall time (best of 10) | ${py_t} s | ${lean_t} s |"
  echo "| peak RSS | $((py_rss / 1024)) MiB | $((lean_rss / 1024)) MiB |"
} > "$OUT/startup-$TAG.txt"

$PYTHON -I bench/compare.py "$OUT/python-$TAG.json" "$OUT/lean-$TAG.json" "$OUT/startup-$TAG.txt" \
  | tee "$OUT/report-$TAG.md"
