import tests.Harness
import Rich.Progress

namespace Tests.Parity.Progress
open Rich

/-- A settable clock (mirrors `Clock` in progress.py). -/
structure Clock where
  ref : IO.Ref Float

def Clock.new (t : Float := 1000.0) : IO Clock := return ⟨← IO.mkRef t⟩
def Clock.get (c : Clock) : IO Float := c.ref.get
def Clock.tick (c : Clock) (dt : Float) : IO Unit := c.ref.modify (· + dt)

/-- A clock advancing by `step` at every call (mirrors `Ticking`). -/
def ticking (t : Float := 1000.0) (step : Float := 0.25) : IO (IO Float) := do
  let r ← IO.mkRef t
  return r.modifyGet fun t => (t, t + step)

/-- A sequence without a length hint (a Python generator). -/
structure Gen where
  xs : List Nat

instance [Monad m] : ForIn m Gen Nat where
  forIn g init f := forIn g.xs init f

def display (c : Console) (p : Progress) : IO Unit := do c.print (← p.getRenderable)

def pyBool (b : Bool) : String := if b then "True" else "False"
def pyList (xs : Array Nat) : String := "[" ++ ", ".intercalate (xs.toList.map toString) ++ "]"

def newP (c : Console) (clock : Clock) (columns : Array ProgressColumn := #[]) (transient := false)
    (expand := false) (disable := false) (speedEstimatePeriod : Float := 30.0) : IO Progress :=
  Progress.new columns (console := some c) (autoRefresh := false) (getTime := some clock.get)
    (transient := transient) (expand := expand) (disable := disable) (speedEstimatePeriod := speedEstimatePeriod)

def fileData : ByteArray := Id.run do
  let mut s := ""
  for i in [0:250] do
    let n := toString i
    s := s ++ "line " ++ "".pushn '0' (4 - n.length) ++ n ++ " " ++ "".pushn 'x' 80 ++ "\n"
  return s.toUTF8

def streamOf (data : ByteArray) : IO IO.FS.Stream := do
  return IO.FS.Stream.ofBuffer (← IO.mkRef { data })

def withTempFile (act : System.FilePath → IO α) : IO α := do
  let (h, path) ← IO.FS.createTempFile
  h.write fileData
  h.flush
  try act path finally IO.FS.removeFile path

def fmtValues : Array FieldValue := #[.int 0, .int 7, .int (-42), .int 1234567, .int 255, .int (10 ^ 20),
  .float 0.0, .float (-0.0), .float 1.5, .float 2.5, .float (-3.75), .float 1234.5678, .float 1e-7, .float 1e16,
  .float 123456789.123, .float 0.1, .float 100.0, .float (1.0 / 0.0), .float (-1.0 / 0.0), .float (0.0 / 0.0),
  .bool true, .bool false, .none, .str "abc", .str "", .str "βeta"]

def fmtSpecs : Array String := #["", ">8", "<8", "^9", "*^9", "=+9", "+", " ", "-", "08", "08.2f", ",", "_",
  ",.2f", ".0f", ".3f", "f", "F", "e", ".2e", "E", "g", ".3g", "G", "%", ".1%", ".3", ".0", "#x", "x", "X", "o",
  "b", "#b", "c", "n", "d", "s", ".2", "z.1f", "010,.1f", ">+10.3e", "#.0f", "#.0e", ".2%", "_x", "#o",
  "x<+#012_d", "^", "0>5", "07", ".1g", ",d", "_b", "+.1f", " .2e", "12", ".1", "z", "z.0f"]

def formatStrings : Array String := #["{task.description:>10}", "{", "}", "{{}}", "{task", "{task.nope}", "{0}",
  "{}", "{x}", "{task.fields[nope]}", "{task.fields[name]!x}", "{task.description!a}",
  "{task.fields[n]:{task.fields[n]}}", "{task.fields[n]:{task.fields[name]}}",
  "{task.completed:{task.fields[n]}.{task.fields[n]}f}", "{task.description[1]}",
  "{task.fields[name][0]}", "{task.description.x}", "{task.fields[n]!s:^7}", "a}}b{{c",
  "{task.percentage:.{task.fields[n]}}", "{task[0]}", "{task.fields[n]!r}", "{task.id!s:>3}",
  "{task.fields[f]:.2f}{task.fields[name]:>{task.fields[n]}}", "{task.description:{{}}}"]

def cases : Array Case := #[
  { name := "progress_benchmark", width := 100, run := fun c => do
      let p ← Progress.new #[SpinnerColumn.new, TextColumn.new "[progress.description]{task.description}",
          BarColumn.new, TaskProgressColumn.new, TimeRemainingColumn.new]
        (console := some c) (autoRefresh := false) (getTime := some (pure 1000.0))
      for i in [0:5] do
        let _ ← p.addTask s!"task {i}" (total := some 100) (completed := .int (i * 20 + 7))
      c.print (← p.getRenderable) },
  { name := "progress_default_columns", width := 80, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock
      let a ← p.addTask "Downloading" (total := some 1000) (completed := 250)
      let _ ← p.addTask "[bold]Processing" (total := none)
      let d ← p.addTask "Done" (total := some 50)
      let _ ← p.addTask "Not started" (start := false)
      let f ← p.addTask "Float" (total := some 100.0) (completed := 33.3)
      display c p
      for _ in [0:4] do
        clock.tick 2.0
        p.advance a 50
        p.advance f 1.5
      p.update d (completed := some 50)
      display c p
      c.printAll #[.str (pyBool (← p.finished)), .str (pyList (← p.taskIds)), .str (toString (← p.tasks).size)]
        (markup := some false) },
  { name := "progress_default_no_console_time", width := 80, run := fun c => do
      let c := { c with getTime := pure 1000.0 }
      let p ← Progress.new (console := some c) (autoRefresh := false)
      let _ ← p.addTask "one" (total := some 10) (completed := 3)
      let _ ← p.addTask "two" (total := none)
      display c p },
  { name := "progress_spinner", width := 60, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[SpinnerColumn.new, SpinnerColumn.new "line" (style := some "red") (speed := 2.0),
        SpinnerColumn.new "arc" (finishedText := "[green]done"), SpinnerColumn.new (style := none),
        TextColumn.new "{task.description}"]
      let _ ← p.addTask "running" (total := some 10)
      let _ ← p.addTask "finished" (total := some 10)
      p.update 1 (completed := some 10)
      for _ in [0:5] do
        display c p
        clock.tick 0.13
      p.setSpinner 1 "dots2" (spinnerStyle := some "blue") (speed := 0.5)
      clock.tick 0.4
      display c p
      clock.tick 0.3
      display c p },
  { name := "progress_text_column", width := 80, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[
        TextColumn.new "{task.description}" (style := "bold blue"),
        TextColumn.new "[red]{task.completed}[/red]/{task.total}" (justify := .right)
          (tableColumn := some { width := some 12 }),
        TextColumn.new "[not markup] {task.fields[name]}" (markup := false),
        TextColumn.new "{task.fields[name]} {task.completed} 0x1f" (highlighter := some ReprHighlighter),
        TextColumn.new "{task.description}" (justify := .center) (tableColumn := some { width := some 14, noWrap := true })]
      let _ ← p.addTask "alpha" (total := some 10) (completed := 3) (fields := [("name", "first")])
      let _ ← p.addTask "beta beta beta beta" (total := some 12.5) (completed := 2.25) (fields := [("name", "second")])
      let _ ← p.addTask "[italic]gamma" (total := none) (fields := [("name", .none)])
      display c p },
  { name := "progress_format_specs", width := 160, run := fun c => do
      let clock ← Clock.new
      let fmts := #[
        "{task.completed:>8.2f}|",
        "{task.total}|",
        "{task.id:03d}|",
        "{task.description!r}|",
        "{task.description:*^12}|",
        "{task.fields[size]:,}|",
        "{task.percentage:.1f}%|",
        "{task.fields[name]!s:>6}|",
        "{{lit}}|",
        "{task.remaining}|",
        "{task.finished}|{task.started}|{task.visible}|",
        "{task.time_remaining}|",
        "{task.completed:+08.3f}|",
        "{task.fields[size]:_x}|{task.fields[size]:#o}|",
        "{task.percentage:e}|{task.percentage:.3g}|{task.percentage:.3}|",
        "{task.fields[ratio]:.1%}|{task.fields[flag]}|{task.fields[flag]:>3}|",
        "{task.description[0]}|{task.fields[name]:.2}|"]
      let p ← newP c clock (fmts.map fun f => TextColumn.new f (markup := false))
      let _ ← p.addTask "alpha" (total := some 10) (completed := 3)
        (fields := [("size", 1234567), ("name", "ab"), ("ratio", 0.4567), ("flag", true)])
      let _ ← p.addTask "βeta" (total := some 7.5) (completed := 7.5)
        (fields := [("size", .int (-42)), ("name", "longname"), ("ratio", .float (-0.5)), ("flag", false)])
      p.update 1 (completed := some 7.5)
      let _ ← p.addTask "gamma" (total := none) (completed := 0)
        (fields := [("size", 0), ("name", ""), ("ratio", 1e-7), ("flag", 1)])
      clock.tick 3
      p.advance 0 2
      display c p
      let p2 ← newP c clock #["{task.fields}", "{task.speed}", "{task.elapsed}", "{task.start_time}|{task.stop_time}",
        "{task.finished_time}|{task.finished_speed}"]
      let t ← p2.addTask "x" (total := some 4) (fields := [("a", 1), ("b", "two"), ("c", 3.5), ("d", .none)])
      clock.tick 1.5
      p2.advance t 2
      clock.tick 0.5
      p2.advance t 2
      display c p2 },
  { name := "progress_barcol", width := 90, run := fun c => do
      let clock ← Clock.new 1000.3
      let p ← newP c clock #[TextColumn.new "{task.description}", BarColumn.new (barWidth := none),
        BarColumn.new (barWidth := some 10) (style := "blue") (completeStyle := "yellow") (finishedStyle := "green")
          (pulseStyle := "magenta"),
        BarColumn.new (barWidth := some 0)]
      let _ ← p.addTask "half" (total := some 10) (completed := 5)
      let _ ← p.addTask "odd" (total := some 7) (completed := 3)
      let _ ← p.addTask "done" (total := some 10) (completed := 10)
      p.update 2 (completed := some 10)
      let _ ← p.addTask "not started" (total := some 10) (start := false)
      let _ ← p.addTask "indeterminate" (total := none)
      let _ ← p.addTask "over" (total := some 10) (completed := 25)
      let _ ← p.addTask "negative" (total := some 10) (completed := -3)
      let _ ← p.addTask "zero total" (total := some 0)
      display c p
      clock.tick 0.7
      display c p },
  { name := "progress_expand", width := 70, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock (expand := true)
      let _ ← p.addTask "expanding" (total := some 10) (completed := 4)
      let _ ← p.addTask "other task" (total := some 3) (completed := 1)
      display c p
      let p2 ← newP c clock #[TextColumn.new "{task.description}",
        BarColumn.new (barWidth := none) (tableColumn := some { ratio := some 2 }),
        TextColumn.new "end" (tableColumn := some { ratio := some 1 })] (expand := true)
      let _ ← p2.addTask "ratio" (total := some 10) (completed := 7)
      display c p2 },
  { name := "progress_task_progress_column", width := 80, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", TaskProgressColumn.new,
        TaskProgressColumn.new (showSpeed := true),
        TaskProgressColumn.new (textFormat := "{task.percentage:.2f}") (textFormatNoPercentage := "n/a")
          (justify := .right) (style := "cyan"),
        TaskProgressColumn.new (textFormat := "[bold]{task.completed}") (markup := false)]
      let slow ← p.addTask "slow" (total := none)
      let fast ← p.addTask "fast" (total := none)
      let faster ← p.addTask "faster" (total := none)
      let huge ← p.addTask "huge" (total := none)
      let _ ← p.addTask "pct" (total := some 200) (completed := 33)
      let fin ← p.addTask "fin" (total := some 4)
      display c p
      for _ in [0:3] do
        clock.tick 0.5
        p.advance slow 1
        p.advance fast 1500
        p.advance faster 2500000
        p.advance huge 7.5e12
        p.advance fin 2
      display c p },
  { name := "progress_time_columns", width := 100, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", TimeElapsedColumn.new, TimeRemainingColumn.new,
        TimeRemainingColumn.new (compact := true), TimeRemainingColumn.new (elapsedWhenFinished := true),
        TimeRemainingColumn.new (compact := true) (elapsedWhenFinished := true)]
      let _ ← p.addTask "not started" (total := some 100) (start := false)
      let running ← p.addTask "running" (total := some 100)
      let stopped ← p.addTask "stopped" (total := some 100)
      let done ← p.addTask "done" (total := some 10)
      let slow ← p.addTask "slow" (total := some 100000)
      let nototal ← p.addTask "no total" (total := none)
      display c p
      clock.tick 30.0
      p.advance running 10
      p.advance slow 1
      p.advance nototal 5
      clock.tick 45.5
      p.advance running 20
      p.advance slow 1
      p.advance done 10
      p.stopTask stopped
      clock.tick 90000.0
      display c p },
  { name := "progress_filesize_columns", width := 110, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", FileSizeColumn.new, TotalFileSizeColumn.new,
        DownloadColumn.new, DownloadColumn.new (binaryUnits := true), TransferSpeedColumn.new]
      let sizes : Array (Nat × Nat) := #[(0, 0), (1, 1), (999, 1000), (1000, 1500), (1500, 2048), (123456, 1234567),
        (5000000000, 7340032000), (2 ^ 40, 2 ^ 41), (3 * 10 ^ 24, 10 ^ 25)]
      let mut ids := #[]
      for (completed, total) in sizes do
        ids := ids.push (← p.addTask s!"{completed}/{total}" (total := some (.int total)) (completed := .int completed))
      let _ ← p.addTask "no total" (total := none) (completed := 4096)
      display c p
      for i in [0:sizes.size] do
        let (completed, total) := sizes[i]!
        clock.tick 0.25
        p.update ids[i]! (advance := some (.int ((total - completed) / 3 + 1)))
      p.update ids[1]! (completed := some 1)
      display c p },
  { name := "progress_mofn", width := 60, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", MofNCompleteColumn.new,
        MofNCompleteColumn.new (separator := " of ")]
      let _ ← p.addTask "a" (total := some 10) (completed := 3)
      let _ ← p.addTask "b" (total := some 1000) (completed := 7)
      let _ ← p.addTask "c" (total := none) (completed := 12)
      let _ ← p.addTask "d" (total := some 5.9) (completed := 2.7)
      let _ ← p.addTask "e" (total := some 100) (completed := -5)
      display c p },
  { name := "progress_speed", width := 100, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", TextColumn.new "{task.speed!r}",
        TransferSpeedColumn.new, TimeRemainingColumn.new, TaskProgressColumn.new (showSpeed := true)]
        (speedEstimatePeriod := 2.0)
      let a ← p.addTask "ints" (total := some 100)
      let b ← p.addTask "floats" (total := some 10.0)
      let d ← p.addTask "update" (total := some 1000)
      let e ← p.addTask "finish" (total := some 6)
      for i in [0:8] do
        clock.tick 0.5
        p.advance a (.int (i + 1))
        p.advance b (.float (0.1 * (i + 1).toFloat))
        p.update d (completed := some (.int ((i + 1) ^ 3)))
        if i < 3 then p.advance e 2
        if i % 3 == 0 then display c p
      p.update a (total := some 200)
      display c p },
  { name := "progress_live", width := 60, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock
      p.start
      let t1 ← p.addTask "first" (total := some 10)
      p.refresh
      clock.tick 1.0
      p.advance t1 3
      p.refresh
      p.print "a message above"
      let t2 ← p.addTask "second" (total := none)
      clock.tick 1.0
      p.update t1 (advance := some 7) (refresh := true)
      c.print "[bold]console print[/bold]"
      p.update t2 (total := some 4) (completed := some 4) (refresh := true)
      p.stop
      c.print "after" },
  { name := "progress_live_context", width := 50, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", BarColumn.new (barWidth := some 20)]
      p.withProgress fun p => do
        let t ← p.addTask "ctx" (total := some 4)
        for _ in [0:4] do
          clock.tick 0.5
          p.advance t
          p.refresh
        p.removeTask t
        p.refresh
        let _ ← p.addTask "new" (total := some 2) (completed := 1) },
  { name := "progress_transient", width := 60, run := fun c => do
      let clock ← Clock.new
      c.print "before"
      (← newP c clock (transient := true)).withProgress fun p => do
        let t ← p.addTask "transient" (total := some 3)
        let _ ← p.addTask "second line" (total := some 3)
        for _ in [0:3] do
          clock.tick 1.0
          p.advance t
          p.refresh
      c.print "after" },
  { name := "progress_not_interactive", width := 60, run := fun c => do
      let c := { c with isInteractive := false }
      let clock ← Clock.new
      (← newP c clock).withProgress fun p => do
        let t ← p.addTask "quiet" (total := some 2)
        p.advance t
        p.refresh
        p.print "printed"
        p.advance t
      c.print "end" },
  { name := "progress_disable", width := 60, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock (disable := true)
      p.withProgress fun p => do
        let t ← p.addTask "hidden" (total := some 2)
        p.advance t
        p.refresh
      c.printAll #["disabled progress printed nothing", .str (pyBool (← p.finished))]
      display c p },
  { name := "progress_track", width := 70, run := fun c => do
      let clock ← Clock.new
      let total ← (← newP c clock).withProgress fun p => do
        let mut total := 0
        for x in p.track #[1, 2, 3, 4, 5] (description := "Tracking") do
          clock.tick 0.5
          total := total + x
        let t ← p.addTask "reused" (total := some 10)
        for _ in p.track [0:3] (taskId := some t) (completed := 4) (total := some 6) do
          clock.tick 0.25
        for _ in p.track [5, 6, 7] (description := "iter") do
          clock.tick 0.5
        for _ in p.track (Gen.mk [7, 8]) (description := "no len") do
          clock.tick 1.0
        return total
      c.printAll #["sum", .str (toString total)] },
  { name := "progress_track_module", width := 70, run := fun c => do
      let clock ← Clock.new
      let mut acc : Array Nat := #[]
      for x in track [0:4] (description := "Working") (console := some c) (autoRefresh := false)
          (getTime := some clock.get) do
        clock.tick 1.0
        acc := acc.push x
      for _ in track #[1, 2, 3] (description := "") (console := some c) (autoRefresh := false)
          (getTime := some clock.get) (showSpeed := false) (transient := true) do
        clock.tick 0.5
      for _ in track (Gen.mk [0, 1, 2]) (description := "gen") (console := some c) (autoRefresh := false)
          (getTime := some clock.get) (completeStyle := "blue") (style := "white") do
        clock.tick 2.0
      for x in track [0:5] (description := "break") (total := some 10) (console := some c) (autoRefresh := false)
          (getTime := some clock.get) do
        clock.tick 1.0
        if x == 2 then break
      c.print (pyList acc) (markup := some false) },
  { name := "progress_wrap_file", width := 80, run := fun c => do
      let clock ← Clock.new
      let data := fileData
      wrapFile (← streamOf data) data.size (console := some c) (autoRefresh := false) (getTime := some clock.get)
        fun f => do
          clock.tick 1.0
          let _ ← f.readBytes (some 5000)
          clock.tick 1.0
          let _ ← f.readLineBytes
          let _ ← f.readBytes
      let p ← newP c clock #[TextColumn.new "{task.description}", DownloadColumn.new, TransferSpeedColumn.new]
      p.withProgress fun p => do
        let r ← p.wrapFile (← streamOf data) (total := some data.size) (description := "wrapped")
        let mut i := 0
        for _ in r do
          clock.tick 0.01
          if i % 60 == 0 then p.refresh
          i := i + 1
        let t ← p.addTask "by id" (total := some 1000)
        let r2 ← p.wrapFile (← streamOf (data.extract 0 1000)) (taskId := some t)
        let _ ← r2.readBytes (some 10)
        let _ ← r2.readLines (some 300)
        p.refresh },
  { name := "progress_open_text", width := 80, run := fun c => withTempFile fun path => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", BarColumn.new, DownloadColumn.new,
        TransferSpeedColumn.new]
      p.withProgress fun p => do
        let f ← p.openFile path (description := "text")
        let mut i := 0
        for _ in f do
          clock.tick 0.01
          if i % 50 == 0 then p.refresh
          i := i + 1
        f.close
        p.refresh
        let f ← p.openFile path "rt" (description := "read(n)")
        clock.tick 0.1
        let _ ← f.read (some 100)
        p.refresh
        let _ ← f.read (some 10000)
        p.refresh
        let _ ← f.readLine
        let _ ← f.read
        p.refresh
        f.close
      let n ← openFile path (console := some c) (autoRefresh := false) (getTime := some clock.get) fun f => do
        clock.tick 1.0
        return (← f.read).length
      c.printAll #["chars", .str (toString n)] },
  { name := "progress_open_binary", width := 80, run := fun c => withTempFile fun path => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", DownloadColumn.new (binaryUnits := true),
        TimeRemainingColumn.new]
      p.withProgress fun p => do
        let f ← p.openFile path "rb" (description := "binary")
        clock.tick 0.5
        let _ ← f.readBytes (some 1000)
        p.refresh
        clock.tick 0.5
        let _ ← f.readLineBytes
        let lines ← f.readLines (some 400)
        p.refresh
        clock.tick 0.5
        let mut i := 0
        for _ in f do
          if i == 100 then break
          i := i + 1
        p.refresh
        let _ ← f.readBytes
        p.refresh
        f.close
        c.print (toString lines.size)
      openFile path (mode := "rb") (description := "") (console := some c) (autoRefresh := false)
          (getTime := some clock.get) (transient := true) fun f => do
        let _ ← f.readBytes (some 3000) },
  { name := "progress_update_reset", width := 90, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #[TextColumn.new "{task.description}", TextColumn.new "{task.fields}",
        BarColumn.new (barWidth := some 10), TaskProgressColumn.new, TimeElapsedColumn.new]
      let a ← p.addTask "a" (total := some 10) (fields := [("x", 1)])
      let b ← p.addTask "b" (total := some 10)
      clock.tick 5.0
      p.update a (completed := some 5) (description := some "a renamed") (fields := [("x", 2), ("y", "new")])
      p.update b (total := some 20) (advance := some 4) (visible := some true)
      display c p
      p.update b (visible := some false)
      p.reset a (start := false) (total := some 30) (completed := 2) (description := some "a reset")
        (fields := [("z", 0)])
      display c p
      clock.tick 2.0
      p.startTask a
      p.stopTask b
      p.update b (visible := some true)
      clock.tick 2.0
      p.reset b
      display c p
      p.removeTask a
      c.printAll #[.str (pyList (← p.taskIds)), .str (pyBool (← p.finished))] (markup := some false)
      p.update b (completed := some 10) (total := some 10)
      c.print (pyBool (← p.finished))
      display c p },
  { name := "progress_str_columns", width := 80, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock #["[bold]{task.description}", "{task.completed}/{task.total}",
        BarColumn.new (barWidth := some 12), "[magenta]{task.percentage:>5.1f}%"]
      let _ ← p.addTask "str columns" (total := some 8) (completed := 3)
      let _ ← p.addTask "[red]markup[/red] desc" (total := some 8.0) (completed := 8)
      display c p },
  { name := "progress_custom_columns", width := 90, run := fun c => do
      let clock ← Clock.new
      let clockColumn := ProgressColumn.custom (maxRefresh := some 1.0) fun t => do
        return .text (Text.new s!"t={PyFloat.formatF (← t.getTime) 2}" (style := "yellow"))
      let pctColumn := ProgressColumn.ofFn fun t => .str s!"[b]{PyFloat.formatF t.percentage 0}[/b]"
      let p ← newP c clock #[RenderableColumn.new (.text (Text.new "fixed" (style := "green"))), RenderableColumn.new,
        RenderableColumn.new "[italic]markup str", clockColumn, pctColumn, TimeRemainingColumn.new,
        TextColumn.new "{task.description}" (tableColumn := some { justify := .right, width := some 12 })]
      let a ← p.addTask "zero" (total := some 100)
      let b ← p.addTask "moving" (total := some 100) (completed := 1)
      display c p
      clock.tick 0.4
      p.update a (total := some 0)
      p.advance b 1
      display c p
      clock.tick 0.7
      display c p
      clock.tick 0.4
      display c p },
  { name := "progress_get_renderables", width := 60, run := fun c => do
      let clock ← Clock.new
      let p ← Progress.new (console := some c) (autoRefresh := false) (getTime := some clock.get)
        (getRenderables := some fun core => do
          return #[.text (Text.new "== header ==" (style := "bold")),
                   (← core.makeTasksTable (← core.tasks)).toRenderable, .str "footer [dim]text[/dim]"])
      let _ ← p.addTask "custom layout" (total := some 4) (completed := 1)
      display c p
      p.start
      p.advance 0
      p.refresh
      p.stop
      c.print (← p.makeTasksTable (← p.tasks)) },
  { name := "progress_ticking_clock", width := 100, run := fun c => do
      let clk ← ticking
      let p ← Progress.new #[SpinnerColumn.new, TextColumn.new "{task.description} {task.elapsed:.2f}", BarColumn.new,
          TaskProgressColumn.new, TimeElapsedColumn.new, TimeRemainingColumn.new]
        (console := some c) (autoRefresh := false) (getTime := some clk)
      let _ ← p.addTask "one" (total := some 10)
      let _ ← p.addTask "two" (total := none)
      p.withProgress fun p => do
        for _ in [0:3] do
          p.advance 0 2
          p.update 1 (advance := some 1)
          p.refresh
      display c p },
  { name := "progress_narrow_wide", width := 40, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock
      let _ ← p.addTask "中文字符的标签很宽" (total := some 10) (completed := 6)
      let _ ← p.addTask "a rather long description that will not fit" (total := some 10) (completed := 2)
      display c p
      let p2 ← newP c clock #[SpinnerColumn.new, TextColumn.new "{task.description}", BarColumn.new]
      let _ ← p2.addTask "😀 emoji :smiley:" (total := some 10) (completed := 5)
      display c p2 },
  { name := "progress_color_systems", width := 60, colorSystem := some "standard", run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock
      let _ ← p.addTask "standard" (total := some 10) (completed := 4)
      let _ ← p.addTask "pulse" (total := none)
      display c p },
  { name := "progress_pyformat", width := 120, run := fun c => do
      let mut lines : Array String := #[]
      for v in fmtValues do
        for s in fmtSpecs do
          let r := match PyFormat.formatValue v s with
            | .ok r => r
            | .error _ => "ERR"
          lines := lines.push s!"{v.pyRepr} {PyRepr.pyStrRepr s} {PyRepr.pyStrRepr r}"
      let clock ← Clock.new
      let p ← newP c clock
      let _ ← p.addTask "désc" (total := some 10) (completed := 4)
        (fields := [("name", "N"), ("n", 5), ("f", 2.345)])
      let task ← p.getTask 0
      for f in formatStrings do
        let r ← match PyFormat.compile f with
          | .error _ => pure "ERR"
          | .ok pieces => try task.format pieces catch _ => pure "ERR"
        lines := lines.push s!"{PyRepr.pyStrRepr f} {PyRepr.pyStrRepr r}"
      c.print ("\n".intercalate lines.toList) (markup := some false) (softWrap := some true) },
  { name := "progress_no_color", width := 60, colorSystem := none, run := fun c => do
      let clock ← Clock.new
      let p ← newP c clock
      let _ ← p.addTask "none" (total := some 10) (completed := 4)
      let _ ← p.addTask "pulse" (total := none)
      display c p }
]

end Tests.Parity.Progress
