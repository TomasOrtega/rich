#!/usr/bin/env bash
# Build the documentation site into docs/_build/html:
#   1. render the gallery screenshots with the console's own SVG export,
#   2. build the API reference with doc-gen4 (docbuild/), unless SKIP_API=1,
#   3. build the Sphinx site (uv's `docs` group) and copy the API reference in as api/.
# Run from anywhere: scripts/build_docs.sh
set -euo pipefail
cd "$(dirname "$0")/.."
lake build rich-docs-screens
lake exe rich-docs-screens docs/_static/screens
if [ "${SKIP_API:-0}" != 1 ]; then
  # doc-gen4 runs one process per module, as many at once as there are cores, and a full
  # rebuild can exhaust a CI runner's memory. Lake keeps what finished, so retry the rest one
  # at a time.
  (cd docbuild && { lake build Rich:docs || LEAN_NUM_THREADS=1 lake build Rich:docs; })
fi
uv run --frozen --group docs sphinx-build -W --keep-going -b html docs docs/_build/html
if [ "${SKIP_API:-0}" != 1 ]; then
  rm -rf docs/_build/html/api
  cp -r docbuild/.lake/build/doc docs/_build/html/api
fi
echo "site: docs/_build/html/index.html"
