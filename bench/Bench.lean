import Rich
import Rich.Table
import Rich.Columns
import Rich.Tree
import Rich.Panel
import Rich.Export
import Rich.Json
import Rich.Syntax
import Rich.Progress
import Rich.Markdown

/-!
# Benchmarks (Lean side)

Mirrors `bench/bench.py`: each workload renders to a fresh in-memory console
(width 100, height 40, truecolor, forced terminal, highlighting on, empty environment),
created inside the timed region exactly as on the Python side.

Usage: `rich-bench [--repeat N] [--json FILE] [--dump DIR] [workload ...]`
prints `name iterations median_seconds_per_op`; `--dump` writes each workload's output
to `DIR/<name>.txt` instead, for comparison with the Python output.
-/

open Rich

namespace Bench

def dataDir : System.FilePath := "bench" / "data"

def readData (name : String) : IO String := IO.FS.readFile (dataDir / name)

/-- Python's `repr(i * 1.25)`. -/
def quarterRepr (i : Nat) : String :=
  let q := i * 5
  let frac := match q % 4 with | 0 => ".0" | 1 => ".25" | 2 => ".5" | _ => ".75"
  s!"{q / 4}{frac}"

def markupLines : Array String := (List.range 100).toArray.map fun i =>
  s!"[bold]Line {i}[/bold]: [italic green]some [underline]nested[/underline] text[/] " ++
  s!"and [#ff8800 on grey11]colors[/] :smile: [link=https://example.com/{i}]link[/link]"

def highlightLines : Array String := (List.range 100).toArray.map fun i =>
  "{" ++ s!"'id': {i}, 'name': 'item-{i}', 'price': {quarterRepr i}, 'tags': ['a', 'b'], " ++
  s!"'ok': True, 'url': 'https://example.com/{i}', 'none': None" ++ "}"

def makeTable : Table := Id.run do
  let mut t := Table.new (title := "Benchmark table") (box := Box.ROUNDED) (headerStyle := "bold magenta")
  for name in ["ID", "Name", "Description", "Price", "Status"] do
    t := t.addColumn name (justify := if name == "ID" || name == "Price" then .right else .left)
  for i in [0:30] do
    t := t.addRow [toString i, s!"Item {i}", s!"A [italic]longer[/italic] description for item {i}",
      PyFloat.formatF (i.toFloat * 3.5) 2, if i % 3 != 0 then "[green]ok[/green]" else "[red]fail[/red]"]
  return t

def makeTree : Tree := Id.run do
  let mut tree := Tree.new "[bold]root"
  for i in [0:4] do
    tree := tree.add s!"branch {i}" (build := fun a => Id.run do
      let mut a := a
      for j in [0:3] do
        a := a.add s!"[green]leaf {i}.{j}" (build := fun b => Id.run do
          let mut b := b
          for k in [0:2] do
            b := b.add s!"[dim]item {i}.{j}.{k}"
          return b)
      return a)
  return tree

def columnItems : List String := (List.range 60).map fun i => s!"item number {i}"

structure Data where
  paragraph : String
  samplePy : String
  sampleMd : String
  sampleJson : String

structure Workload where
  name : String
  record : Bool := false
  /-- Render into the console; may return extra output (e.g. exported HTML). -/
  run : Data → Console → IO (Option String)

def workloads : Array Workload := #[
  { name := "markup", run := fun _ c => do
      for l in markupLines do c.print l
      return none },
  { name := "wrap_justify", run := fun d c => do
      c.print d.paragraph (justify := some .full) (highlight := some false)
      return none },
  { name := "highlight", run := fun _ c => do
      for l in highlightLines do c.print l (markup := some false)
      return none },
  { name := "table", run := fun _ c => do
      c.print makeTable
      return none },
  { name := "tree", run := fun _ c => do
      c.print makeTree
      return none },
  { name := "panel", run := fun d c => do
      let para := String.ofList (d.paragraph.toList.take 600)
      c.print (Panel.new (Panel.new (Panel.new para (title := some (.str "inner")))
        (title := some (.str "middle")) (subtitle := some (.str "sub"))) (title := some (.str "outer")))
      return none },
  { name := "columns", run := fun _ c => do
      c.print (Columns.new columnItems)
      return none },
  { name := "syntax", run := fun d c => do
      c.print (Syntax.new d.samplePy "python" (lineNumbers := true) (theme := "monokai"))
      return none },
  { name := "markdown", run := fun d c => do
      c.print (Markdown.new d.sampleMd)
      return none },
  { name := "pretty_json", run := fun d c => do
      c.print (JSON.new! d.sampleJson)
      return none },
  { name := "progress", run := fun _ c => do
      let p ← Progress.new #[SpinnerColumn.new, TextColumn.new "[progress.description]{task.description}",
          BarColumn.new, TaskProgressColumn.new, TimeRemainingColumn.new]
        (console := some c) (autoRefresh := false) (getTime := some (pure 1000.0))
      for i in [0:5] do
        let _ ← p.addTask s!"task {i}" (total := some 100) (completed := .int (i * 20 + 7))
      c.print (← p.getRenderable)
      return none },
  { name := "export_html", record := true, run := fun _ c => do
      c.print makeTable
      return some (← c.exportHtml) }
]

def mkConsole (record : Bool) : IO (Console × IO.Ref IO.FS.Stream.Buffer) :=
  Console.newBuffer 100 40 (some "truecolor") (record := record) (highlight := true)

def runOnce (d : Data) (w : Workload) : IO (Option String × IO.Ref IO.FS.Stream.Buffer) := do
  let (c, buf) ← mkConsole w.record
  let extra ← w.run d c
  return (extra, buf)

def timeIt (act : IO Unit) (n : Nat) : IO Float := do
  let t0 ← IO.monoNanosNow
  for _ in [0:n] do act
  let t1 ← IO.monoNanosNow
  return (t1 - t0).toFloat / 1.0e9

/-- Same procedure as `bench()` in bench.py: warm up, double the iteration count until one
sample takes `minTime`, then take the median of `repeat_` samples. -/
def bench (act : IO Unit) (repeat_ : Nat) (minTime : Float := 0.2) : IO (Nat × Float) := do
  act
  let mut n := 1
  repeat
    let dt ← timeIt act n
    if dt ≥ minTime || n ≥ 1 <<< 20 then break
    n := n * 2
  let mut samples : Array Float := #[]
  for _ in [0:repeat_] do
    samples := samples.push ((← timeIt act n) / n.toFloat)
  let sorted := samples.qsort (· < ·)
  -- statistics.median
  let k := sorted.size
  let med := if k % 2 == 1 then sorted[k / 2]! else (sorted[k / 2 - 1]! + sorted[k / 2]!) / 2
  return (n, med)

def padRight (s : String) (w : Nat) : String := s ++ "".pushn ' ' (w - s.length)
def padLeft (s : String) (w : Nat) : String := "".pushn ' ' (w - s.length) ++ s

end Bench

open Bench in
def main (args : List String) : IO Unit := do
  let mut repeat_ := 7
  let mut dumpDir : Option System.FilePath := none
  let mut jsonOut : Option System.FilePath := none
  let mut names : Array String := #[]
  let mut rest := args
  repeat
    match rest with
    | "--repeat" :: n :: tl => repeat_ := n.toNat!; rest := tl
    | "--dump" :: d :: tl => dumpDir := some d; rest := tl
    | "--json" :: f :: tl => jsonOut := some f; rest := tl
    | a :: tl => names := names.push a; rest := tl
    | [] => break
  let d : Data := {
    paragraph := ← readData "paragraph.txt", samplePy := ← readData "sample.py",
    sampleMd := ← readData "sample.md", sampleJson := ← readData "sample.json" }
  for n in names do
    unless workloads.any (·.name == n) do
      throw <| IO.userError s!"unknown workload {n}"
  let selected := workloads.filter fun w => names.isEmpty || names.contains w.name
  if let some dir := dumpDir then
    IO.FS.createDirAll dir
    for w in selected do
      let (extra, buf) ← runOnce d w
      let out ← match extra with
        | some e => pure e
        | none => Console.getBufferOutput buf
      IO.FS.writeFile (dir / s!"{w.name}.txt") out
    return
  let mut results : Array (String × Float) := #[]
  for w in selected do
    let (n, med) ← bench (discard <| runOnce d w) repeat_
    results := results.push (w.name, med)
    IO.println s!"{padRight w.name 14} {padLeft (toString n) 8} {med}"
    (← IO.getStdout).flush
  if let some f := jsonOut then
    let body := ",\n".intercalate (results.toList.map fun (k, v) => s!"    \"{k}\": {v}")
    IO.FS.writeFile f s!"\{\n  \"impl\": \"lean\",\n  \"results\": \{\n{body}\n  }\n}\n"
