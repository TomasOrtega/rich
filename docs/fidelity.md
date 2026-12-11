# Fidelity

For the same input and console settings, the Lean port writes the same bytes as Python rich
15.0.0, escape codes included. It follows rich's algorithms line for line: integer division,
Python's round-half-to-even, stable sort order and the order in which segments are emitted
all carry over.

## Parity tests

Parity tests compare the Lean output byte for byte with golden files that Python rich produces
for the same input:

* `tests/gen/*.py` run Python rich and write the goldens to `tests/golden/`.
* `tests/Parity/*.lean` mirror each case in Lean.
* `lake test` runs all of them.

There are 679 cases. They cover every module and every constructor option, edge cases such
as narrow widths, empty content and wide characters, and randomized tables and layouts. The
`python -m rich` demo card matches too.

The harness pins the console to truecolor, a forced terminal, a fixed clock (`get_time` =
1000.0, `get_datetime` = 2026-01-02 03:04:05) and an empty environment, so goldens don't
depend on the machine.

## Unit suites

rich relies on Python behaviour that Lean doesn't have, so the port reimplements it and tests
it against CPython:

* **Regular expressions:** `Rich.Regex` reimplements CPython's `re`. It is checked on 5,713
  cases, plus fuzzing.
* **Syntax highlighting:** the token streams of all 496 ported lexers matched Pygments 2.21.0
  on over 14,000 lexer/sample pairs, and 142 parity cases cover `Syntax` itself.
* **Markdown:** the parser is checked against markdown-it-py on every CommonMark spec example
  and markdown-it-py's own fixtures (3,665 cases), plus fuzzing.
* **Floats:** `repr` and `format` are checked on 1,045 values in 8 formats. The fast float paths
  are also checked against the exact big-integer algorithms on random inputs
  (`tests/unit/FastFloatTest.lean`).
* **Strings and dates:** string `repr` is checked on 13,465 strings, and `strftime` on 2,459
  cases.

`tests/unit/run.sh` runs the float, string, date and regex suites.

## Differences from Python rich

Some Python features have no Lean counterpart. For these the port provides the closest analog,
documented in the module docstrings:

* **Python objects:** `Pretty` and `inspect` work on a `PyValue` model of Python values. Lean
  values convert to it through `ToPretty` or `deriving ToPretty`.
* **Stack frames:** Lean has no runtime stack frames. `Traceback` renders an explicit `Trace`
  value, and `console.log` takes the file name and line number as arguments.
* **Threads:** live displays refresh from a dedicated task, but stdout redirection only covers
  the current thread.
* **Upstream bug fixes:** a live display previously used as a nested child can be restarted as
  the root display. Automatic progress tracking preserves its initial completed count and
  other advances to the task, including its final update.
* **Syntax highlighting:** 496 of Pygments' 602 lexers and all 50 styles are ported. The other
  106 lexers (Ruby and reST, for example) fall back to plain text.
* **Dates:** `strftime`'s `%s` treats a datetime without a time zone as UTC.
* **Not ported:** Jupyter support and the legacy Windows console renderer.
