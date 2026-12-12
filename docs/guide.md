# Guide

## Install

Requires Lean `v4.36.0` (see `lean-toolchain`). Add the package to your Lake file.

With `lakefile.lean`:

```lean
require rich from git "https://github.com/TomasOrtega/rich" @ "v0.1.0"
```

With `lakefile.toml`:

```toml
[[require]]
name = "rich"
git = "https://github.com/TomasOrtega/rich"
rev = "v0.1.0"
```

Then `import Rich`. Two programs show the package at work: `lake exe rich-demo` prints the
feature card from `python -m rich`, and `lake exe rich-tour` runs the tour below.

## Conventions

The API mirrors rich, so rich's documentation applies with a few mechanical changes:

* Names are camelCase: `add_row` becomes `addRow`, `no_wrap` becomes `noWrap`.
* Python keyword arguments become named arguments with the same defaults:
  `Table.new (title := "Movies")`.
* Methods that mutate in Python return the updated value instead:
  `table := table.addRowOf ["a", "b"]`.
* Context managers become `withXxx` functions that take the body as an `IO` action, such as
  `console.withStatus "Working…" fun status => …`. There are explicit `start` and `stop` too.
* Anything printable converts to `Renderable`, so strings, `Text`, tables and panels can be
  passed to `console.print` directly.

## Tour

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

## More APIs

* **Live displays:** `(← Live.new (some r)).withLive fun live => live.update r'`, and
  `console.withStatus "Working…" fun status => …`.
* **Progress bars:** `track` for a simple loop. For more control, build `Progress.new columns`
  and use `addTask`, `advance` and `update`, plus `withProgress` and `wrapFile`/`openFile`.
* **Logging:** `console.log` prints with the time and source location. `Rich.Logging` has
  `RichHandler` and a small `Logger`.
* **Tracebacks:** `Rich.Traceback` renders a `Trace`, and `Traceback.ofError` renders a Lean
  `IO.Error`.
* **Pretty printing:** `Pretty.new` and `pprint` work on any type with a `ToPretty` instance
  (`deriving ToPretty`). `inspect` describes an `InspectObject`; build one with
  `InspectObject.ofValue x`.
* **Export:** create the console with `(record := true)`, then call `exportHtml`, `exportSvg`,
  `exportText`, `saveHtml` or `saveSvg`.
* **Input:** `Prompt.ask`, `IntPrompt`, `FloatPrompt` and `Confirm`.
* **Screens and paging:** `console.withScreen` and `console.withPager`.

The [gallery](gallery.md) shows each feature with its output, and the
[API reference](reference.md) lists every declaration.
