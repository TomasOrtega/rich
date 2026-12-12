# rich for Lean 4

Rich text and beautiful formatting in the terminal, for Lean 4. This is a port of Python's
[rich](https://github.com/Textualize/rich): the same features and the same API, with output
checked byte for byte against Python rich 15.0.0, running 2.7× to 8.6× faster.
The source code and issue tracker are on
[GitHub](https://github.com/TomasOrtega/rich).

```{raw} html
:file: _static/screens/demo.svg
```

## Install

Add the package to your `lakefile.lean` (Lean `v4.36.0`):

```lean
require rich from git "https://github.com/TomasOrtega/rich" @ "v0.1.0"
```

Then print something:

```lean
import Rich

def main : IO Unit :=
  Rich.print "Hello, [bold magenta]World[/bold magenta]! :vampire: 42 'highlighted' https://lean-lang.org"
```

`lake exe rich-demo` prints the feature card above. Every picture in these docs is the real
output of the code next to it, exported to SVG by the console itself.

```{toctree}
:maxdepth: 2
:caption: Documentation

guide
gallery
reference
```

```{toctree}
:maxdepth: 2
:caption: About the port

fidelity
performance
development
PORTING
```

```{toctree}
:caption: Project

GitHub repository <https://github.com/TomasOrtega/rich>
```
