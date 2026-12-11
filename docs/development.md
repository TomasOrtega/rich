# Development

## Commands

```bash
lake build                          # build the library
lake test                           # every parity case (run from the repo root)
scripts/run_parity.sh Table         # one area, interpreted, with diffs on failure
tests/unit/run.sh                   # regex, float, repr and strftime suites
(cd tests/gen && python table.py)   # regenerate one area's goldens (needs Python rich 15.0.0)
sbatch scripts/slurm_all.sh         # build, all tests and the benchmarks on one Slurm core
sbatch bench/run_slurm.sh           # benchmarks only
```

The Python scripts need rich 15.0.0, Pygments 2.21.0 and markdown-it-py 4.3.0. Set `PYTHON` to
choose the interpreter for the Slurm scripts. Their `#SBATCH` lines name the account and
partition of Princeton's Della cluster; change them for other clusters.

## Layout

| path | contents |
|---|---|
| `Rich/` | the library: one module per rich module (`Rich.Table` for `rich.table`, …) |
| `Rich/Regex.lean` | the regex engine, compatible with CPython's `re` |
| `Rich/Pygments/` | the Pygments-compatible lexer layer |
| `Rich/MarkdownIt/` | the markdown-it-py port that `Rich.Markdown` parses with |
| `Rich/Data/` | generated tables; do not edit |
| `c/` | the C shim that reads the terminal size |
| `examples/` | `rich-demo` and `rich-tour` |
| `tests/gen/`, `tests/golden/`, `tests/Parity/` | parity cases (see [fidelity](fidelity.md)) |
| `tests/unit/`, `tests/regex/`, `tests/markdown/` | unit suites |
| `bench/` | benchmarks (see [performance](performance.md)) |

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
