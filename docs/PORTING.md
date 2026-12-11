# Porting guide: rich (Python) → rich (Lean)

This package is a faithful port of [Python rich](https://github.com/Textualize/rich)
15.0.0. The goal is identical terminal output: the same bytes, escape codes included,
for the same inputs and console settings. Parity tests check this against Python
rich (see *Testing* below).

## Environment (Princeton Della, shared nodes)

```bash
export PATH=$HOME/.elan/toolchains/leanprover--lean4---v4.33.0-rc2/bin:$PATH
export LEAN_NUM_THREADS=1      # always single-threaded on shared nodes
cd /scratch/gpfs/CSES/to1717/rich
nice lake build Rich.Panel     # build only your own modules
```

* Python reference: `/scratch/gpfs/CSES/to1717/.venvs/rich-bench/bin/python` (3.14, rich 15.0.0,
  pygments, markdown-it-py). Sources:
  `/scratch/gpfs/CSES/to1717/.venvs/rich-bench/lib/python3.14/site-packages/rich/`.
* Run builds and tests with `nice` and single-threaded. Keep each run short. Don't run
  `lake build` with no target, and don't build other agents' modules.
* **Do not edit** core modules, `lakefile.lean`, `Rich.lean`, or anything outside the files you
  are assigned. Several agents work at the same time, and Lake has no build lock, so changing
  a shared module causes concurrent rebuild races. If you need a core change, work around it in
  your module and describe it in your final report.

## Core API (already written)

| Python | Lean | Notes |
|---|---|---|
| `cells.cell_len`, `set_cell_size`, `chop_cells` | `Rich.cellLen`, `Rich.setCellSize`, `Rich.chopCells` | `Rich.Cells` |
| `Color`, `ColorTriplet`, `ColorSystem`, `blend_rgb` | `Rich.Color` (`Color.parse?`, `Color.parse!`, `downgrade`, `getTruecolor`), `ColorTriplet`, `ColorSystem`, `blendRgb` | `Rich.Color`. Also `TerminalTheme.DEFAULT/MONOKAI/DIMMED_MONOKAI/NIGHT_OWLISH/SVG_EXPORT`, `STANDARD_PALETTE` etc. |
| `Style` | `Rich.Style` (`Style.parse?`, `Style.parse!`, `Style.new (bold := some true) …`, `s.has .bold`, `s.get .bold`, `a ++ b`, `Style.null`, `isNull`, `render`, `getHtmlStyle`, `toString`) | `Rich.Style` |
| `StyleType = str \| Style` | `StyleLike` (`.style s` / `.name "bold red"`), coerces from `String` and `Style`; `.none` = `""` | resolved by `console.getStyle` |
| `Segment` | `Rich.Segment` (`text`, `style : Option Style`, `control`) + all classmethods: `applyStyle`, `splitLines`, `splitAndCropLines`, `adjustLineLength`, `getLineLength`, `getShape`, `setShape`, `alignTop/Middle/Bottom`, `simplify`, `divide`, `splitCells`, `stripStyles`, `removeColor` | `Rich.Segment` |
| `Control`, `ControlType` | `Rich.Control` (`Control.moveTo`, `.home`, `.showCursor` …), `ControlCode` | `Rich.Segment` |
| `Text`, `Span`, `Lines` | `Rich.Text` (`Text.new`, `styled`, `assemble`, `fromMarkup`, `appendStr`, `appendText`, `stylize`, `divide`, `split`, `join`, `wrap`, `truncate`, `pad*`, `align`, `expandTabs`, `withIndentGuides`, `highlightWords`, `measure`, `cellLen`, `markup` …), `Span`, `Lines` | **immutable**: methods return a new `Text` |
| `TextType = str \| Text` | `TextType` (`.str` / `.text`); `toTextMarkup` (`Text.from_markup` if str), `render c t style` (`console.render_str` if str) | `Rich.ConsoleBase` |
| `JustifyMethod`, `OverflowMethod`, `AlignMethod`, `VerticalAlignMethod` | same names, constructors `.left` `.center` `.right` `.full` `.default`, `.fold` `.crop` `.ellipsis` `.ignore`, `.top` `.middle` `.bottom` | |
| `markup.render`, `markup.escape` | `Markup.render?` (Except), `Markup.render`, `Markup.escape` | |
| `Measurement` | `Rich.Measurement` (`normalize`, `withMaximum`, `withMinimum`, `clamp`, `span`) | `Measurement.get(console, options, r)` is `console.measure r (some options)` |
| `ConsoleOptions` | `Rich.ConsoleOptions` (`updateWidth`, `updateHeight`, `resetHeight`, `updateDimensions`, `update (width := some w) (height := some none) …`, `asciiOnly`) | in `update`, `Option (Option _)` args: `none` = no change |
| `Console` | `Rich.Console` (`getStyle`, `render`, `renderChild`, `renderLines`, `measure`, `measureRenderables`, `renderStr`, `options`, `width`, `height`, `print`, `printAll`, `capture`, `exportText`, `recordBuffer`, `pushTheme` …) | pure render functions see a size/theme snapshot |
| `RenderableType`, `__rich_console__`, `__rich_measure__` | `Rich.Renderable` = `.str s` / `.text t` / `.custom ⟨render, measure?⟩`; `Renderable.ofFn render (some measure)`; class `ToRenderable α` | |
| `Group`, `Renderables`, `NewLine`, `Styled`, `Constrain`, `Align`, `VerticalCenter`, `Segments`, `SegmentLines` | same names in `Rich.Containers` | |
| `Box` + `box.ROUNDED` etc. | `Rich.Box`, `Box.ROUNDED`, `Box.HEAVY_HEAD`, …, `getTop`, `getRow (level := .head)`, `getBottom`, `substitute`, `getPlainHeadedBox` | `Rich.Box` |
| `Theme`, `DEFAULT_STYLES` | `Rich.Theme` (`Theme.new [("name", "bold")]`) | |
| `Emoji` | `Emoji.get?`, `Emoji.replace` | |
| `_ratio.ratio_resolve/reduce/distribute`, `_loop.loop_last/first/first_last`, `_pick.pick_bool` | `ratioResolve` (with `Edge`), `ratioReduce`, `ratioDistribute`, `loopLast`, `loopFirst`, `loopFirstLast`, `pickBool` | `Rich.Util` |
| str helpers | `slice s a b` (char offsets), `sliceL`, `rstrip`, `strip`, `splitWhitespace`, `splitLines`, `strRepeat`, `isPySpace`, `pyRound`, `hexPad` | `Rich.Util` |
| `Highlighter`, `ReprHighlighter`, `JSONHighlighter`, `ISO8601Highlighter`, `NullHighlighter`, `RegexHighlighter` | `Rich.Highlighter` (`h.applyStr s`, `h.apply t`, `RegexHighlighter.new "prefix." [patterns]`, `Text.highlightRegex`) | |
| `re` | `Rich.Regex` (`Regex.compile! pat`, `compile pat {ignoreCase := true, multiline := true, dotAll := true, verbose := true}` → `Except`, `r.search s pos`, `r.match_ s pos`, `r.fullmatch s`, `r.finditer s`, `r.findall`, `r.split`, `r.sub s (fun m => …)`, `Regex.escape`; `…Chars` variants take `Array Char` (fastest, use `Regex.toChars` once); `Match` has char offsets `start`/`stop`, `m.group i : Option (Nat × Nat)`, `m.groupStr cs i`, `r.groupIndex? "name"`) | CPython-exact semantics incl. lookarounds, `\b`, Unicode `\w`; compile patterns once (`Thunk` or top-level `def`) |
| `repr(float)`, `format(x, '.2f')`, `'g'`, `'e'`, `'{:,}'` | `Rich.PyFloat.pyRepr` (= `Float.pyRepr`), `PyFloat.formatF x 2 (grouping := true)`, `formatG x 6`, `formatE x 4`, `groupThousands "1234567"` | exact CPython rounding |
| `repr(str)`, `str.isprintable`, `repr(bool)` | `Rich.PyRepr.pyStrRepr`, `PyRepr.isPrintable`, `pyBoolRepr` | CPython 3.14 exact |
| `Padding`, `PaddingDimensions` | `Rich.Padding` (`Padding.new r 1`, `Padding.new r ((1, 2) : Nat × Nat)`, `Padding.indent r 4`), `PaddingDimensions` (coerces from `Nat`, pairs, 4-tuples) | |

### Writing a renderable

Mirror the Python class as a structure. Turn constructor kwargs into fields with the same
defaults, in camelCase. Add a `toRenderable`, plus `ToRenderable` and `Coe … Renderable`
instances:

```lean
structure Panel where
  renderable : Renderable
  box : Box := Box.ROUNDED
  title : Option TextType := none
  ...
namespace Panel
def fit (r : Renderable) ... : Panel := ...          -- classmethods become functions
def render (p : Panel) (c : Console) (o : ConsoleOptions) : Array Segment := ...
def measure (p : Panel) (c : Console) (o : ConsoleOptions) : Measurement := ...
def toRenderable (p : Panel) : Renderable := .custom { render := p.render, measure := some p.measure }
instance : ToRenderable Panel := ⟨toRenderable⟩
instance : Coe Panel Renderable := ⟨toRenderable⟩
end Panel
```

* A Python `yield renderable` from `__rich_console__` becomes `c.renderChild r o`, which resets
  the height as rich does. Concatenate the segment arrays.
* `console.render(r, options)` maps to `c.render r (some options)`, and `console.render_lines`
  to `c.renderLines`. `console.get_style(x)` maps to `c.getStyle x`.
* Python's mutating API (`table.add_row`, `tree.add`) becomes functional: return the updated
  value. For example, `t.addRow ["a", "b"]` returns a new `Table`.
* Copy rich's algorithm exactly, including odd details: integer division, `round()`
  (use `pyRound`/`roundDiv`, which round half to even), `max(0, …)` clamps, and the exact
  order segments are emitted in. Exact output parity is the goal.
* Where Python has I/O or threads (Live, Progress), use `IO`, `IO.asTask` (with
  `prio := .dedicated` for long-running refresh threads) and `IO.Ref`.
* Python-only features (Jupyter, Windows legacy console, introspecting Python objects) have no
  Lean equivalent. Provide the closest sensible analog and document it in the module docstring.

### Console methods defined outside the core

Python `Console` methods that belong to a feature module (`console.rule`, `console.status`,
`console.print_json`, `console.export_html`, `console.log`, `console.screen`, `console.pager` …)
are defined in that feature's module inside `namespace Rich.Console`, so `c.rule "Title"`
works once the module is imported:

```lean
namespace Rich.Console
def rule (c : Console) (title : TextType := .str "") (characters := "─") ... : IO Unit :=
  c.print (Rule.mk ...)
end Rich.Console
```

Context managers (`with console.status(...)`, `with Live(...)`) become `withXxx` functions
that take an `IO α` action and clean up with `try … finally`, plus explicit `start`/`stop`.

Render hooks (`console.push_render_hook`, used by `Live`) have the type
`RenderHook := ConsoleOptions → Array (Array Segment) → IO (Array (Array Segment))`. A hook
receives each printed renderable already rendered with the print's options and returns the
groups to output; the print's `style` is applied per group afterwards. (`Renderable` contains
`Console`, so a hook over renderables would make the types circular.)

### Lean v4.33 pitfalls

* `meta`, `show`, `end`, `from`, `at`, `fun`, `open` are keywords. Use `metaData`, `visible`,
  `end_`, etc.
* `String.drop`, `dropEnd`, `trimAscii` etc. return `String.Slice`; call `.toString`.
  `String.get` is deprecated; use `String.Pos.Raw.get s p`. For char-offset slicing use
  `Rich.slice`.
* `Nat` subtraction truncates at 0. Use `Int` where rich relies on negative intermediate values.
* `Array.qsort` is not stable. Add an index tiebreaker when rich relies on Python's stable sort.
* Avoid quadratic string building in hot loops (benchmarks compare against Python rich).

## Testing (required)

Parity tests compare Lean output with golden files produced by Python rich:

1. `tests/gen/<area>.py` registers cases with the harness:
   ```python
   from harness import case, main
   @case("panel_basic", width=40)          # console kwargs: width, height, highlight, emoji,
   def _(console):                         # markup, color_system, record, soft_wrap, tab_size,
       console.print(Panel("Hello"))       # legacy_windows, safe_box, force_terminal
   if __name__ == "__main__":
       main()
   ```
   Generate with: `cd tests/gen && /scratch/gpfs/CSES/to1717/.venvs/rich-bench/bin/python <area>.py`.
   The goldens are `tests/golden/<name>.txt`. Prefix case names with your area.
   The harness console uses `color_system="truecolor"`, `force_terminal=True`,
   `highlight=False` (default), `_environ={}`, a fixed `get_datetime`
   (2026-01-02 03:04:05) and `get_time` (1000.0).
2. `tests/Parity/<Area>.lean` mirrors each case:
   ```lean
   import tests.Harness
   import Rich.Panel
   namespace Tests.Parity.Panel
   open Rich
   def cases : Array Case := #[
     { name := "panel_basic", width := 40, run := fun c => c.print (Panel.new "Hello") } ]
   end Tests.Parity.Panel
   ```
3. Run: `scripts/run_parity.sh <Area> [name-prefix…]`. The runner builds your test module and
   runs it interpreted, so no linking is needed. It prints diffs with escape codes made visible.

Cover the features of each class you port: every constructor option, edge cases such as
narrow widths, empty content and wide characters, and the main styles. Aim for every case
passing; document any case you cannot match.
