#!/bin/bash
# Full check on one dedicated core: build everything, run every test suite, then the
# benchmarks (bench/run_slurm.sh). Submit from the repo root:  sbatch scripts/slurm_all.sh
#SBATCH --job-name=rich-all
#SBATCH --account=cses
#SBATCH --partition=cpu
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem=8G
#SBATCH --time=01:30:00
#SBATCH --output=bench/results/all-%j.out
set -uo pipefail
cd "${SLURM_SUBMIT_DIR:-$(dirname "$0")/..}"
# Python: the uv project's environment (pyproject.toml / uv.lock), unless PYTHON is set.
# The interpreter is called directly so uv's own startup is not timed.
if [ -z "${PYTHON:-}" ]; then
  uv sync --frozen --quiet
  PYTHON=.venv/bin/python
fi
export PYTHON
TOOLCHAIN=$(sed 's|leanprover/lean4:|leanprover--lean4---|' lean-toolchain)
command -v lake >/dev/null || export PATH=$HOME/.elan/toolchains/$TOOLCHAIN/bin:$PATH
export LEAN_NUM_THREADS=1
status=0
step() { echo; echo "=== $* ==="; }

step build
SECONDS=0
lake build Rich rich-tests rich-bench rich-hello rich-demo rich-tour || exit 1
echo "build took ${SECONDS}s"

step "parity tests (lake test)"
SECONDS=0
lake test || status=1
echo "parity tests took ${SECONDS}s"

step "unit tests"
tests/unit/run.sh || status=1

step "markdown-it corpus"
$PYTHON -I tests/markdown/gen_cases.py >/dev/null && lake env lean --run tests/markdown/MdTest.lean | tail -3 || status=1

step benchmarks
bash bench/run_slurm.sh || status=1

echo; echo "overall status: $status"
exit $status
