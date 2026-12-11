# Gallery

Each example is a compiled Lean file in `examples/docs/`. The picture under it is that
code's output, rendered by `lake exe rich-docs-screens` with the console's SVG export.

## Text and markup

Console markup sets styles inline, `:name:` codes insert emoji, and the default highlighter colors numbers, strings and URLs. Text wraps to the terminal width and can be justified.

```{literalinclude} ../examples/docs/Text.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/text.svg
```

## Tables

Tables size their columns to fit the content and the terminal. Columns take styles, justification and wrapping options, and cells can hold any renderable.

```{literalinclude} ../examples/docs/Tables.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/tables.svg
```

## Panels

A panel draws a border around any renderable, with an optional title and subtitle. `Panel.fit` shrinks the panel to its content.

```{literalinclude} ../examples/docs/Panels.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/panels.svg
```

## Trees

Trees show hierarchical data with guide lines. Each label can be markup or any renderable.

```{literalinclude} ../examples/docs/Trees.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/trees.svg
```

## Columns

Columns lay renderables out side by side, as many as fit across the terminal.

```{literalinclude} ../examples/docs/Columns.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/columns.svg
```

## Syntax highlighting

`Syntax` highlights source code with a port of Pygments: 496 lexers, Lean 4 included, and all 50 Pygments themes.

```{literalinclude} ../examples/docs/Syntax.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/syntax.svg
```

## Markdown

`Markdown` renders CommonMark, with a port of markdown-it-py as the parser. Code blocks are syntax highlighted.

```{literalinclude} ../examples/docs/Markdown.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/markdown.svg
```

## Pretty printing and JSON

`Pretty` formats nested data to fit the width, with highlighting. `deriving ToPretty` makes any structure printable, and `printJson` formats JSON.

```{literalinclude} ../examples/docs/Pretty.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/pretty.svg
```

## Progress bars

Progress displays are built from columns: spinners, descriptions, bars, percentages, time estimates, transfer speeds and more. In a program they redraw live.

```{literalinclude} ../examples/docs/Progress.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/progress.svg
```

## Logging

`console.log` adds the time and the source location, and pretty prints data. `Rich.Logging` provides `RichHandler` and a small `Logger`.

```{literalinclude} ../examples/docs/Logging.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/logging.svg
```

## Layout

`Layout` divides the screen into rows and columns, with fixed sizes or ratios, for full-screen applications.

```{literalinclude} ../examples/docs/Layout.lean
:language: lean
:start-after: -- docs:start
:end-before: -- docs:end
```

```{raw} html
:file: _static/screens/layout.svg
```
