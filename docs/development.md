# Development

## Commands

```bash
lake build                          # build the library
lake test                           # every parity case (run from the repo root)
scripts/run_parity.sh Table         # one area, interpreted, with diffs on failure
tests/unit/run.sh                   # regex, float, repr and strftime suites
(cd tests/gen && uv run python table.py)  # regenerate one area's goldens
sbatch scripts/slurm_all.sh         # build, all tests and the benchmarks on one Slurm core
sbatch bench/run_slurm.sh           # benchmarks only
```

## Python tooling

The golden files, data tables, benchmarks and docs site come from Python. That tooling is a uv
project (`pyproject.toml` and `uv.lock`), pinned to rich 15.0.0, Pygments 2.21.0 and
markdown-it-py 4.3.0:

```bash
uv sync --all-groups                # create .venv with the reference packages, ruff and Sphinx
uv run ruff check .                 # lint
uv run ruff format .                # format
```

The Slurm scripts use `.venv/bin/python` unless `PYTHON` is set. Their `#SBATCH` lines name the
account and partition of Princeton's Della cluster; change them for other clusters.

## Documentation site

`scripts/build_docs.sh` builds the site into `docs/_build/html`. It renders the gallery
screenshots with `lake exe rich-docs-screens`, builds the API reference with doc-gen4 in
`docbuild/`, and runs Sphinx with the Read the Docs theme. `SKIP_API=1` skips the API
reference, which is the slow part. On every push to `main`, the `Docs` workflow builds the
site and deploys it to GitHub Pages.

## Layout

| path | contents |
|---|---|
| `Rich/` | the library: one module per rich module (`Rich.Table` for `rich.table`, …) |
| `Rich/Regex.lean` | the regex engine, compatible with CPython's `re` |
| `Rich/Pygments/` | the Pygments-compatible lexer layer |
| `Rich/MarkdownIt/` | the markdown-it-py port that `Rich.Markdown` parses with |
| `Rich/Data/` | generated tables; do not edit |
| `c/` | the C shim that reads the terminal size |
| `examples/` | `rich-demo`, `rich-tour` and the gallery examples (`examples/docs/`) |
| `tests/gen/`, `tests/golden/`, `tests/Parity/` | parity cases (see [fidelity](fidelity.md)) |
| `tests/unit/`, `tests/regex/`, `tests/markdown/` | unit suites |
| `bench/` | benchmarks (see [performance](performance.md)) |
| `docs/`, `docbuild/` | the documentation site and the doc-gen4 build |

## Generated data

The tables in `Rich/Data/` come from the Python packages, so they match exactly:

* `scripts/gen_data.py`: cell widths, colors and palettes, emoji, default styles, spinners,
  terminal themes and export templates, from rich; printable ranges, from CPython.
* `scripts/gen_pygments.py`: lexer rule tables, styles and the lexer mapping, from Pygments.
* `scripts/gen_markdown_data.py`: HTML entities and Unicode tables for the Markdown parser.
* `scripts/gen_test_main.py`: `tests/Main.lean`, which lists every parity area.

## Porting notes

[PORTING.md](PORTING.md) explains how the port is organised: the core API with its Python
equivalents, how to write a renderable, console methods defined outside the core, render
hooks, Lean pitfalls and how to add parity tests.
