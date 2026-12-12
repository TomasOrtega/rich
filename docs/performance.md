# Performance

## Benchmarks

`bench/` times the same 12 workloads in both languages: `bench/bench.py` for Python and
`bench/Bench.lean` (`lake exe rich-bench`) for Lean. Each operation renders to a fresh
in-memory console (100 columns, truecolor, forced terminal), so terminal I/O is excluded.

| workload | what it prints |
|---|---|
| markup | 100 lines of nested markup tags, colors, an emoji and a link |
| wrap_justify | a 2 KB paragraph, wrapped and fully justified |
| highlight | 100 lines of Python-like data run through the repr highlighter |
| table | a 30-row, 5-column table with markup in its cells |
| panel | three nested panels around a 600-character paragraph |
| tree | a 4-level tree with 41 nodes |
| columns | 60 items laid out in columns |
| syntax | a 145-line Python file, highlighted with line numbers and the Monokai theme |
| markdown | a 102-line Markdown document with headings, lists, a table, block quotes and code |
| pretty_json | a 2.7 KB JSON document, pretty-printed and highlighted |
| progress | a progress display with 5 tasks and 5 columns |
| export_html | the table above, then `export_html` |

`bench/run_slurm.sh` first checks that both sides produce identical output, then times them
on one dedicated core. Each workload repeats until a sample takes at least 0.2 s, and the
table shows the median over 7 samples.

Results from one core of a Della CPU node (Slurm job 19451529, AMD EPYC 9654), comparing
Lean 4.36.0 with CPython 3.14.8 and rich 15.0.0:

| workload | Python rich | Lean rich | speedup |
|---|---:|---:|---:|
| markup | 17.091 ms | 5.963 ms | 2.9× |
| wrap_justify | 2.063 ms | 465.0 µs | 4.4× |
| highlight | 23.363 ms | 6.212 ms | 3.8× |
| table | 9.313 ms | 1.091 ms | 8.5× |
| panel | 605.2 µs | 225.0 µs | 2.7× |
| tree | 2.016 ms | 277.0 µs | 7.3× |
| columns | 4.232 ms | 1.039 ms | 4.1× |
| syntax | 15.536 ms | 2.981 ms | 5.2× |
| markdown | 7.033 ms | 1.292 ms | 5.4× |
| pretty_json | 7.575 ms | 1.927 ms | 3.9× |
| progress | 1.440 ms | 197.0 µs | 7.3× |
| export_html | 9.957 ms | 1.162 ms | 8.6× |

| startup + one print | Python rich | Lean rich |
|---|---:|---:|
| wall time (best of 10) | 0.04 s | 0.01 s |
| peak RSS | 17 MiB | 13 MiB |

The raw numbers are in `bench/results/`. To rerun, submit `sbatch scripts/slurm_all.sh`
(build, all tests, then the benchmarks) or `sbatch bench/run_slurm.sh` (benchmarks only).

## Why the port is faster

The port runs rich's algorithms step for step, because its output has to match byte for
byte. So the speedup doesn't come from doing less work. It comes from how that work runs,
plus a few changes found by profiling the benchmarks with `perf`.

### Compiled code

Lean compiles to C and then to native code. Every attribute lookup, method call and integer
operation that CPython interprets becomes a field access, a direct call or a machine
instruction. `Segment`,
`Style` and `Span` are plain structures, and naturals below 2^63 are unboxed. Lean counts
references and updates an array or string in place when nothing else holds it, so building
a line of segments appends to one array instead of copying it.

This accounts for most of the gap. It shows most where rich's work is bookkeeping rather than
regex matching: tables, trees, progress displays and HTML export are 7× to 9× faster.

### Startup

Each Python run imports rich and its dependencies. A Lean program is one native executable
with the Lean runtime linked in, so starting it and printing one styled line takes about 10 ms
against 70 ms.

Large data tables, such as emoji names, cell widths, color palettes, themes, spinners and the
rule tables of 496 Pygments lexers, are stored in the binary in compact form. Each is built
into its lookup structure on first use, through a `Thunk`. A program that never
highlights Python code never parses the Python lexer.

### A regex engine built for rich's patterns

rich's highlighters and the Pygments lexers run many regular expressions. CPython runs them in
C, so a slow engine would cancel out the gains elsewhere. `Rich.Regex` compiles each pattern
once into a program for a backtracking virtual machine, and it avoids most of the work at
positions that cannot match:

* **First-character prefilter.** `search` and `finditer` compute the set of characters a match
  can start with, and skip every other position.
* **Guarded alternatives.** Each branch of an alternation carries its own first-character set,
  so a 13-way alternation only tries the branches that can start at the current character.
* **Single-character repeats** such as `x*`, `[a-z]{1,50}` and `.*?` use one dedicated
  instruction, like CPython's `REPEAT_ONE`. It also skips positions where the literal that
  follows cannot match.
* **ASCII bitmaps.** Character classes precompute their answer for the first 128 code points.
* **Constant-time indexing.** Subjects are arrays of characters, so positions are plain indices.

rich's own patterns are compiled once, in top-level `Thunk`s, not on each call.

### Span events in `Text.render`

`Text.render` turns each style span into an enter event and a leave event, orders them by
offset, and emits a segment between consecutive offsets. Python sorts the events with
`list.sort`, whose Timsort is nearly linear here because the events arrive in long ordered
runs.

The port packs each event into one natural number, `offset·2^33 + leaving·2^32 + index`, so
comparing two events is one integer comparison that also keeps Python's stable order. The
enter and leave events are each checked for order and sorted only if needed, then merged in
one linear pass. The style for each distinct set of active spans is combined once and cached.
Before this change, the sort took 10% of the `pretty_json` profile.

### Staying off big integers

Lean's `Nat` is arbitrary-precision. Small values are unboxed scalars, but some runtime
operations fall back to GMP. In the `pretty_json` profile, GMP arithmetic and the allocations
behind it took about a quarter of the time. That came from two sources:

* **`Nat.shiftLeft` is called out of line, and in the profile it allocated GMP integers even
  for small results.** `Style` used `1 <<< bit` for its attribute flags, and `Text.render` used
  shifts to pack events. The port now uses a lookup table for the flags and multiplication by
  constants for the packing.
* **Exact float conversions.** JSON output goes through Python's float `repr`, and parsing
  goes through `float()`. CPython does both in C. The port did both with exact big-integer
  arithmetic. For `repr` it expanded the double to its full decimal value, then tried 1 to 17
  digits, and for parsing it divided big integers. That is always correct but slow. Two exact
  fast paths now cover the common cases:
  * **Parsing (Clinger's fast path).** When the digits fit in 53 bits and the decimal exponent
    is within ±22, both the digits and the power of ten are exact doubles. One multiplication
    or division then rounds once, which gives the correctly rounded result.
  * **Shortest repr.** For magnitudes from 1e-7 to 1e16 whose shortest form has at most 15
    digits, at most one decimal of each length can round-trip, because decimals of up to 15
    digits are spaced more than one unit in the last place apart. The port scales the value
    by a power of ten in floating point and rounds it. The answer is that integer or one of
    its neighbours, and the Clinger path checks each candidate exactly. Anything outside these
    bounds uses the exact algorithm.

  `tests/unit/FastFloatTest.lean` checks both paths against the exact algorithms on random
  short decimals, their neighbouring doubles, powers of ten and random bit patterns.

Together with the span-event change, these took `pretty_json` from 6.6 ms to 3.5 ms when
they were made (from 1.3× to 2.8× faster than Python on that machine).

### Fast paths for plain text

* **Cell widths.** `cellLen` first checks whether every character is in rich's single-cell
  ranges, as rich does, and then returns the length directly. Only other strings go through
  the binary search over the Unicode width table.
* **ASCII text.** `Text` keeps its character count, and a Lean string stores its UTF-8 size,
  so one comparison tells whether the text is ASCII. `Text.render` and `Syntax` then slice by
  byte offsets directly. Otherwise they convert character offsets to byte offsets in a single
  forward pass.
* **Caches.** As in rich, results that repeat are cached: combined styles per span set in
  `Text.render`, and the CSS for each style in HTML export.

## Where the gap is smallest

The smallest gains are on `panel` (2.7×) and `markup` (2.9×). In the Lean profile of `markup`,
the top entry is the regex VM, at 17%: `Console.print` runs the repr highlighter on every
string by default. In `panel`, the top entries are the single-cell check in `cellLen` (13%)
and line splitting (7%), both on short strings. Those are the places to look for further
gains.
