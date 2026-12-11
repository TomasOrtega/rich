# Benchmark workloads

Each workload is implemented twice — `bench/bench.py` (Python rich) and
`bench/Bench.lean` (Lean rich) — rendering the same content to an in-memory
console (`width=100`, truecolor, forced terminal) so terminal I/O is excluded.
Each reports the median time per operation over several repeats.

| name | what one operation does |
|---|---|
| `startup` | start a process, import/initialize rich, print one markup line (measured externally) |
| `markup` | print 100 lines of console markup with nested tags |
| `wrap_justify` | print a 2 KB paragraph with full justification |
| `highlight` | print 100 repr-like lines with the default ReprHighlighter |
| `table` | print a 30×5 table with a title, styled header and rounded box |
| `panel` | print 3 nested panels containing wrapped text |
| `tree` | print a 3-level tree with 40 nodes |
| `columns` | print 60 items in columns |
| `syntax` | print a 150-line Python file with line numbers (monokai) |
| `markdown` | print a 120-line Markdown document |
| `pretty_json` | print a nested JSON document (~3 KB) |
| `progress` | render one frame of a 5-task progress display |
| `export_html` | record and export the `table` output as HTML |
