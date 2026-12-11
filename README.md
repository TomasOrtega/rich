# rich for Lean 4

[![CI](https://github.com/TomasOrtega/rich/actions/workflows/ci.yml/badge.svg)](https://github.com/TomasOrtega/rich/actions/workflows/ci.yml)
[![Docs](https://github.com/TomasOrtega/rich/actions/workflows/docs.yml/badge.svg)](https://tomasortega.net/rich/)
[![Lean v4.33.0-rc2](https://img.shields.io/badge/Lean-v4.33.0--rc2-0f4c81)](lean-toolchain)
[![License](https://img.shields.io/github/license/TomasOrtega/rich)](LICENSE)

Rich text and beautiful formatting in the terminal, for Lean 4. A port of Python's
[rich](https://github.com/Textualize/rich) that writes the same bytes and runs several times
faster.

```lean
import Rich

def main : IO Unit :=
  Rich.print "Hello, [bold magenta]World[/bold magenta]! :vampire: 42 'highlighted' https://lean-lang.org"
```

## Highlights

* **All of rich:** markup, styles, tables, panels, trees, columns, layouts, syntax
  highlighting, Markdown, pretty printing, JSON, progress bars, live displays, logging,
  tracebacks, prompts and HTML/SVG export.
* **Identical output:** 679 parity tests compare every byte with Python rich 15.0.0.
* **Fast:** 2.2× to 8× faster than Python rich across 12 workloads, and about 10 ms to start
  and print, against 70 ms.
* **Pure Lean:** no Python and no dependencies. Ports of Python's `re`, 496 Pygments lexers
  and markdown-it-py are included, and the only C code reads the terminal size.

## Install

```lean
-- lakefile.lean
require rich from git "https://github.com/TomasOrtega/rich" @ "main"
```

Then try `lake exe rich-demo`.

## Documentation

The documentation is at **[tomasortega.net/rich](https://tomasortega.net/rich/)**,
with a gallery of examples and the API reference. Its sources are in `docs/`:

* [Guide](docs/guide.md): install, API conventions, a tour and the main APIs.
* [Fidelity](docs/fidelity.md): how output is tested against Python rich, and the differences.
* [Performance](docs/performance.md): benchmarks and what makes the port fast.
* [Development](docs/development.md): building, testing and regenerating data.
* [Porting notes](docs/PORTING.md): how the port is organised.

## License

MIT; see [LICENSE](LICENSE). A derivative of rich by Will McGugan, with code and data derived
from Pygments, markdown-it-py, mdurl and wcwidth.
