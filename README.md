# rich

Rich text and beautiful formatting in the terminal for Lean 4, modeled on
Python's [rich](https://github.com/Textualize/rich).

```lean
import Rich

def main : IO Unit :=
  Rich.println "Hello, [bold magenta]World[/bold magenta]! [#ff8800 on black]truecolor[/]"
```

## Usage

```toml
# lakefile.toml
[[require]]
name = "rich"
git = "https://github.com/<owner>/rich"
rev = "main"
```

Run the demo: `lake exe rich-demo`.

## Status

| Python rich            | Lean module     | Status |
|------------------------|-----------------|--------|
| `rich.color`           | `Rich.Color`    | standard, 256-color, `#rrggbb` |
| `rich.style`           | `Rich.Style`    | attributes, `on`, `not`, combine |
| `rich.text`            | `Rich.Text`     | spans, render (no wrapping/justify yet) |
| `rich.markup`          | `Rich.Markup`   | nested tags, `[/]`, `\[` escapes |
| `rich.print`           | `Rich.Console`  | basic |
| Console (width, color system detection, `NO_COLOR`) | — | todo |
| Panel, Table, Rule, Padding, Align | — | todo |
| Tree, Columns, Progress, Spinner, Live | — | todo |
| Syntax, Markdown, Traceback, Emoji | — | todo |
