# rich for Lean 4

Rich text and beautiful formatting in the terminal, for Lean 4. This is a port of
Python's [rich](https://github.com/Textualize/rich) 15.0.0. For the same input and console
settings it writes the same bytes, escape codes included, and it runs several times faster.

```lean
import Rich

def main : IO Unit :=
  Rich.print "Hello, [bold magenta]World[/bold magenta]! :vampire: 42 'highlighted' https://lean-lang.org"
```

All of rich's features are ported:

* **Text:** markup, styles and colors, emoji, highlighting.
* **Layout:** tables, panels, rules, trees, columns, layouts, padding and alignment.
* **Content:** syntax highlighting (a Pygments-compatible lexer layer with 496 lexers and all
  50 styles), Markdown, pretty printing and JSON.
* **Live output:** progress bars, live displays, spinners and status.
* **Other:** prompts, logging, tracebacks, and HTML/SVG/text export.

The regex engine and the Markdown parser that rich relies on are ported to Lean too. There is
no Python dependency, and the only C code is a small shim that reads the terminal size.

## Install

Requires Lean `v4.33.0-rc2` (see `lean-toolchain`).

```lean
-- lakefile.lean
require rich from git "https://github.com/TomasOrtega/rich" @ "main"
```

```toml
# lakefile.toml
[[require]]
name = "rich"
git = "https://github.com/TomasOrtega/rich"
rev = "main"
```

Try it with `lake exe rich-demo` (the `python -m rich` feature card) or `lake exe rich-tour`
(the example below).

## Tour

The API mirrors rich. Python keyword arguments become named arguments. Methods that mutate in
Python, such as `table.add_row`, return the updated value instead.

```lean
import Rich
import Rich.ReprDerive   -- for `deriving ToPretty`
open Rich

structure Planet where
  name : String
  moons : List String
  massKg : Float
  habitable : Bool := false
deriving ToPretty

def main : IO Unit := do
  let console ← Console.new
  console.print "Hello, [bold magenta]World[/bold magenta]! :vampire:"
  console.rule "[bold red]Tables"

  let mut table := Table.new (title := "Star Wars Movies")
  table := table.addColumn "Released" (style := "cyan") (noWrap := true)
  table := table.addColumn "Title" (style := "magenta")
  table := table.addColumn "Box Office" (justify := .right) (style := "green")
  table := table.addRowOf ["Dec 20, 2019", "Star Wars: The Rise of Skywalker", "$952,110,690"]
  table := table.addRowOf ["May 25, 2018", "Solo: A Star Wars Story", "$393,151,347"]
  console.print table

  console.print (Panel.fit "[bold yellow]Hi, I'm a Panel" (borderStyle := "red"))
  console.print <| (Tree.new "[bold]Rich")
    |>.add "Renderables" (build := fun t => t.add "Table" |>.add "Panel" |>.add "Tree")
    |>.add "Live displays" (build := (·.add "Progress" |>.add "Status"))
  console.print (Columns.new ((List.range 12).map fun i => s!"item {i}"))

  console.print (Syntax.new "def hello(name: str) -> str:\n    return f\"Hello {name}\"" "python"
    (lineNumbers := true))
  console.print (Markdown.new "# Markdown\n\n*Rich* renders **Markdown**.\n\n- lists\n- tables")
  console.print (Pretty.new [Planet.mk "Earth" ["Moon"] 5.972e24 true])
  console.printJson (some "{\"name\": \"rich\", \"lean\": true}")

  for _ in track (List.range 20) (description := "Processing...") do
    IO.sleep 20
```

Other APIs:

* **Live displays:** `(← Live.new (some r)).withLive fun live => live.update r'`, and
  `console.withStatus "Working…" fun status => …`. Progress bars use `Progress.new columns`
  with `addTask`, `advance` and `update`, plus `withProgress` and `wrapFile`/`openFile`.
* **Logging and tracebacks:** `Console.log`; `RichHandler` with a small `Logger`
  (`Rich.Logging`); and `Traceback` (`Rich.Traceback`), with `Traceback.ofError` for a Lean
  `IO.Error`.
* **Export:** create the console with `(record := true)`, then call `exportHtml`, `exportSvg`,
  `exportText`, `saveHtml` or `saveSvg`.
* **Input:** `Prompt.ask`, `IntPrompt`, `FloatPrompt` and `Confirm`.

## Fidelity

The port follows rich's algorithms line for line. That includes integer division, Python's
round-half-to-even, stable sort order and the order in which segments are emitted.

**Parity tests** compare the Lean output byte for byte with golden files that Python rich
15.0.0 produces for the same input. `tests/gen/*.py` generate the goldens and
`tests/Parity/*.lean` mirror each case. 679 cases cover every module and option,
plus randomized tables and layouts. The `python -m rich` demo card matches too.

**Unit suites** check the Python behaviour rich depends on:

* the regex engine against CPython `re` (5,713 cases, plus fuzzing);
* Pygments token streams for all 496 lexers;
* the Markdown parser against markdown-it-py (every CommonMark spec example, plus fuzzing);
* float `repr` and `format`, string `repr`, and `strftime`. The fast float paths are also
  checked against the exact big-integer algorithms on random inputs.

Some Python features have no Lean counterpart. For these the port provides the closest analog,
documented in the module docstrings:

* **Python objects:** `Pretty` and `inspect` work on a `PyValue` model. Lean values convert
  to it through `ToPretty` or `deriving ToPretty`.
* **Tracebacks:** Lean has no runtime stack frames, so `Traceback` renders an explicit `Trace`
  value.
* **Threads:** Live displays refresh from a dedicated task, but stdout redirection only covers
  the current thread.
* **Not ported:** Jupyter support and the legacy Windows console renderer.

## Benchmarks

`bench/` times the same 12 workloads in both languages: `bench/bench.py` for Python and
`bench/Bench.lean` (`lake exe rich-bench`) for Lean. Each operation renders to a fresh
in-memory console. `bench/run_slurm.sh` first checks that both sides produce identical output,
then times them on one dedicated core. The table shows the median time per operation.

Results from one dedicated core of a Della CPU node (Slurm job 19429912), comparing Lean
4.33.0-rc2 with CPython 3.14.6 and rich 15.0.0:

| workload | Python rich | Lean rich | speedup |
|---|---:|---:|---:|
| markup | 28.510 ms | 11.390 ms | 2.5× |
| wrap_justify | 2.789 ms | 822.0 µs | 3.4× |
| highlight | 37.016 ms | 11.450 ms | 3.2× |
| table | 15.429 ms | 1.934 ms | 8.0× |
| panel | 886.4 µs | 403.0 µs | 2.2× |
| tree | 3.533 ms | 508.0 µs | 7.0× |
| columns | 6.697 ms | 1.829 ms | 3.7× |
| syntax | 20.990 ms | 5.312 ms | 4.0× |
| markdown | 10.499 ms | 2.238 ms | 4.7× |
| pretty_json | 9.719 ms | 3.501 ms | 2.8× |
| progress | 2.264 ms | 353.0 µs | 6.4× |
| export_html | 16.191 ms | 2.040 ms | 7.9× |

| startup + one print | Python rich | Lean rich |
|---|---:|---:|
| wall time (best of 10) | 0.07 s | 0.01 s |
| peak RSS | 16 MiB | 14 MiB |

The Lean port is 2.2× to 8× faster on every workload. A program that starts, prints one
styled line and exits takes about 10 ms, against about 70 ms for Python. The raw numbers
are in `bench/results/`.

Rerun with `sbatch scripts/slurm_all.sh` (build, all tests, then the benchmarks) or
`sbatch bench/run_slurm.sh` (benchmarks only).

## Development

```bash
lake build                       # build the library
lake test                        # every parity case (run from the repo root)
scripts/run_parity.sh Table      # one area, interpreted
tests/unit/run.sh                # regex, float, repr and strftime suites
python tests/gen/table.py        # regenerate goldens (needs Python rich 15.0.0)
sbatch bench/run_slurm.sh        # benchmarks on Slurm (or run its steps by hand)
```

`scripts/gen_data.py` and `scripts/gen_pygments.py` regenerate the data tables (emoji, colors,
cell widths, Pygments lexers and styles) from the Python packages. `docs/PORTING.md` describes
how the port is organised.

## License

MIT; see [LICENSE](LICENSE). This is a derivative work of rich (MIT, Copyright (c) 2020 Will
McGugan). It also includes code and data derived from Pygments (BSD-2-Clause), markdown-it-py
and mdurl (MIT), and wcwidth (MIT).
