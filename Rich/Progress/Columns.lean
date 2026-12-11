import Std.Data.HashMap
import Rich.Progress.Format
import Rich.Table
import Rich.Spinner
import Rich.ProgressBar
import Rich.DateTime
import Rich.FileSize

/-!
# Progress tasks and columns (rich `progress.py`, part 1)

`Task` (with all of rich's properties), the samples used for speed estimates, and every
progress column: `RenderableColumn`, `SpinnerColumn`, `TextColumn`, `BarColumn`,
`TaskProgressColumn`, `TimeElapsedColumn`, `TimeRemainingColumn`, `FileSizeColumn`,
`TotalFileSizeColumn`, `MofNCompleteColumn`, `DownloadColumn` and `TransferSpeedColumn`.

Each `XxxColumn.new …` returns a `ProgressColumn`; the `XxxColumn` structures hold the options
and coerce to `ProgressColumn` too. A format string coerces to a column (rich accepts `str`
columns), and `ProgressColumn.custom` makes a column from a render function (rich: subclass
`ProgressColumn`).

The per-column state of rich (the `max_refresh` render cache and the spinner's start time) is
kept by the `Progress` that uses the column (`ColumnSlot`), not by the column value.
-/

namespace Rich

/-- A task id (rich `TaskID`). -/
abbrev TaskID := Nat

/-- A sample of progress for the speed estimate (rich `ProgressSample`). -/
structure ProgressSample where
  timestamp : Float
  completed : PyNum
  deriving Inhabited

/-- rich's `deque(maxlen=1000)` of samples, oldest first. -/
structure SampleDeque where
  items : Array ProgressSample := #[]
  head : Nat := 0
  deriving Inhabited

namespace SampleDeque
def size (d : SampleDeque) : Nat := d.items.size - d.head
def isEmpty (d : SampleDeque) : Bool := d.head ≥ d.items.size
def front? (d : SampleDeque) : Option ProgressSample := d.items[d.head]?
def back? (d : SampleDeque) : Option ProgressSample := if d.isEmpty then none else d.items.back?
/-- Remove the oldest sample (`popleft`). -/
def popFront (d : SampleDeque) : SampleDeque :=
  if d.isEmpty then d else
  let head := d.head + 1
  if head ≥ 1024 && head * 2 ≥ d.items.size then { items := d.items.extract head d.items.size, head := 0 }
  else { d with head }
/-- Append a sample, dropping the oldest when there are already `maxlen`. -/
def push (d : SampleDeque) (s : ProgressSample) (maxlen := 1000) : SampleDeque :=
  let d := if d.size ≥ maxlen then d.popFront else d
  { d with items := d.items.push s }
/-- The samples, oldest first. -/
def toArray (d : SampleDeque) : Array ProgressSample := d.items.extract d.head d.items.size
end SampleDeque

/-- Information about a task (rich `Task`). `Progress.tasks` returns snapshots of these. -/
structure Task where
  id : TaskID
  description : String
  /-- Total steps, or `none` for an indeterminate task. -/
  total : Option PyNum
  completed : PyNum
  /-- The clock of the progress display (rich `_get_time`). -/
  getTime : IO Float
  /-- Elapsed time when the task finished. -/
  finishedTime : Option Float := none
  visible : Bool := true
  /-- Extra fields passed to `Progress.addTask` / `update` (rich `fields`). -/
  fields : Array (String × FieldValue) := #[]
  startTime : Option Float := none
  stopTime : Option Float := none
  /-- The speed when the task finished. -/
  finishedSpeed : Option Float := none
  /-- Recent progress samples (rich `_progress`). -/
  samples : SampleDeque := {}

instance : Inhabited Task := ⟨{ id := 0, description := "", total := none, completed := 0, getTime := pure 0 }⟩

namespace Task

/-- Has the task started? -/
def started (t : Task) : Bool := t.startTime.isSome

/-- Steps remaining, if the total is known. -/
def remaining (t : Task) : Option PyNum := t.total.map (· - t.completed)

/-- Time elapsed since the task started (reads the clock unless the task was stopped). -/
def elapsed (t : Task) : IO (Option Float) := do
  match t.startTime with
  | none => return none
  | some s => match t.stopTime with
    | some e => return some (e - s)
    | none => return some ((← t.getTime) - s)

/-- Has the task finished? -/
def finished (t : Task) : Bool := t.finishedTime.isSome

/-- Percentage complete, 0–100. -/
def percentage (t : Task) : Float :=
  match t.total with
  | none => 0.0
  | some tot =>
    if tot.isZero then 0.0
    else pyMinF 100.0 (pyMaxF 0.0 (PyNum.div t.completed tot * 100.0))

/-- Estimated steps per second, from the samples of the last `speed_estimate_period`. -/
def speed (t : Task) : Option Float :=
  if t.startTime.isNone then none else
  match t.samples.front?, t.samples.back? with
  | some first, some last =>
    let totalTime := last.timestamp - first.timestamp
    if totalTime == 0 then none
    else
      let completed := t.samples.items.extract t.samples.head t.samples.items.size |>.map (·.completed)
      some ((pySum completed 1).toFloat / totalTime)
  | _, _ => none

/-- Estimated seconds remaining: `0.0` once finished, otherwise an int (rich's `ceil`). -/
def timeRemaining (t : Task) : Option PyNum :=
  if t.finished then some (.float 0.0) else
  match t.speed with
  | none => none
  | some sp =>
    if sp == 0.0 then none else
    match t.remaining with
    | none => none
    | some r => some (.int (pyCeil (r.toFloat / sp)))

/-- Forget samples and finished state (rich `_reset`). -/
def resetSamples (t : Task) : Task := { t with samples := {}, finishedTime := none, finishedSpeed := none }

/-- A field value, if set. -/
def field? (t : Task) (name : String) : Option FieldValue := (t.fields.find? (·.1 == name)).map (·.2)

/-- Add or replace fields, keeping the order of existing keys (Python `dict.update`). -/
def updateFields (fs : Array (String × FieldValue)) (new : List (String × FieldValue)) :
    Array (String × FieldValue) := Id.run do
  let mut fs := fs
  for (k, v) in new do
    match fs.findIdx? (·.1 == k) with
    | some i => fs := fs.set! i (k, v)
    | none => fs := fs.push (k, v)
  return fs

/-- The value of `task.<name>` in a format string. -/
def attr (t : Task) (name : String) : IO FieldValue := do
  match name with
  | "id" => return .int t.id
  | "description" => return .str t.description
  | "total" => return .ofOptNum t.total
  | "completed" => return .ofNum t.completed
  | "finished_time" => return .ofOptFloat t.finishedTime
  | "visible" => return .bool t.visible
  | "fields" => return .dict t.fields
  | "start_time" => return .ofOptFloat t.startTime
  | "stop_time" => return .ofOptFloat t.stopTime
  | "finished_speed" => return .ofOptFloat t.finishedSpeed
  | "started" => return .bool t.started
  | "remaining" => return .ofOptNum t.remaining
  | "elapsed" => return .ofOptFloat (← t.elapsed)
  | "finished" => return .bool t.finished
  | "percentage" => return .float t.percentage
  | "speed" => return .ofOptFloat t.speed
  | "time_remaining" => return .ofOptNum t.timeRemaining
  | _ => throw (IO.userError s!"AttributeError: 'Task' object has no attribute {PyRepr.pyStrRepr name}")

private def access (v : FieldValue) (a : PyFormat.FieldAccess) : IO FieldValue := do
  match v, a with
  | .dict es, .index k | .dict es, .attr k =>
    -- `fields.name` is an extension: Python raises AttributeError there
    match es.find? (·.1 == k) with
    | some (_, x) => return x
    | none => throw (IO.userError s!"KeyError: {PyRepr.pyStrRepr k}")
  | .str s, .index k =>
    match k.toNat? with
    | some i => match s.toList[i]? with
      | some c => return .str c.toString
      | none => throw (IO.userError "IndexError: string index out of range")
    | none => throw (IO.userError "TypeError: string indices must be integers, not 'str'")
  | v, .attr k => throw (IO.userError s!"AttributeError: '{v.typeName}' object has no attribute {PyRepr.pyStrRepr k}")
  | v, .index _ => throw (IO.userError s!"TypeError: '{v.typeName}' object is not subscriptable")

/-- Look up a replacement field of `text_format.format(task=task)`. -/
def lookupField (t : Task) (arg : String) (path : Array PyFormat.FieldAccess) : IO FieldValue := do
  if arg != "task" then
    if arg.isEmpty || arg.all Char.isDigit then
      throw (IO.userError s!"IndexError: Replacement index {if arg.isEmpty then "0" else arg} out of range for positional args tuple")
    throw (IO.userError s!"KeyError: {PyRepr.pyStrRepr arg}")
  match (path[0]? : Option PyFormat.FieldAccess) with
  | none => throw (IO.userError "str(task) is not supported in progress format strings")
  | some (.index _) => throw (IO.userError "TypeError: 'Task' object is not subscriptable")
  | some (.attr a) =>
    let mut v ← t.attr a
    for i in [1:path.size] do
      v ← access v path[i]!
    return v

/-- `fmt.format(task=task)` for a compiled format string. -/
def format (t : Task) (pieces : Array PyFormat.Piece) : IO String :=
  PyFormat.render pieces (t.lookupField) IO.userError

end Task

/-! `rich.filesize` helpers are in `Rich.FileSize`. -/

/-! ### Columns -/

/-- A column showing a fixed renderable (rich `RenderableColumn`). -/
structure RenderableColumn where
  renderable : Renderable := .str ""
  tableColumn : Option Column := none

/-- A spinner, or `finishedText` once the task is finished (rich `SpinnerColumn`). -/
structure SpinnerColumn where
  spinnerName : String := "dots"
  style : Option StyleLike := some "progress.spinner"
  speed : Float := 1.0
  finishedText : TextType := " "
  tableColumn : Option Column := none

/-- Text from a format string such as `"{task.description}"` (rich `TextColumn`). -/
structure TextColumn where
  textFormat : String
  style : StyleLike := "none"
  justify : JustifyMethod := .left
  markup : Bool := true
  highlighter : Option Highlighter := none
  tableColumn : Option Column := none

/-- A progress bar (rich `BarColumn`). -/
structure BarColumn where
  /-- Width of the bar, or `none` for the full width. -/
  barWidth : Option Nat := some 40
  style : StyleLike := "bar.back"
  completeStyle : StyleLike := "bar.complete"
  finishedStyle : StyleLike := "bar.finished"
  pulseStyle : StyleLike := "bar.pulse"
  tableColumn : Option Column := none

/-- The percentage (or, without a total and with `showSpeed`, the speed) (rich
`TaskProgressColumn`). -/
structure TaskProgressColumn where
  textFormat : String := "[progress.percentage]{task.percentage:>3.0f}%"
  textFormatNoPercentage : String := ""
  style : StyleLike := "none"
  justify : JustifyMethod := .left
  markup : Bool := true
  highlighter : Option Highlighter := none
  tableColumn : Option Column := none
  showSpeed : Bool := false

/-- Time elapsed (rich `TimeElapsedColumn`). -/
structure TimeElapsedColumn where
  tableColumn : Option Column := none

/-- Estimated time remaining (rich `TimeRemainingColumn`). -/
structure TimeRemainingColumn where
  /-- `MM:SS` when under an hour. -/
  compact : Bool := false
  /-- Show the elapsed time once the task is finished. -/
  elapsedWhenFinished : Bool := false
  tableColumn : Option Column := none

/-- Completed size in bytes, e.g. `1.5 MB` (rich `FileSizeColumn`). -/
structure FileSizeColumn where
  tableColumn : Option Column := none

/-- Total size in bytes (rich `TotalFileSizeColumn`). -/
structure TotalFileSizeColumn where
  tableColumn : Option Column := none

/-- `completed/total`, e.g. `  3/100` (rich `MofNCompleteColumn`). -/
structure MofNCompleteColumn where
  separator : String := "/"
  tableColumn : Option Column := none

/-- `completed/total unit`, e.g. `0.5/2.3 MB` (rich `DownloadColumn`). -/
structure DownloadColumn where
  /-- Use 1024-based units (`KiB`, `MiB`, …). -/
  binaryUnits : Bool := false
  tableColumn : Option Column := none

/-- Transfer speed, e.g. `1.2 MB/s` (rich `TransferSpeedColumn`). -/
structure TransferSpeedColumn where
  tableColumn : Option Column := none

/-- What a column shows. -/
inductive ColumnKind where
  | renderable (c : RenderableColumn)
  | spinner (c : SpinnerColumn)
  | text (c : TextColumn)
  | bar (c : BarColumn)
  | taskProgress (c : TaskProgressColumn)
  | timeElapsed (c : TimeElapsedColumn)
  | timeRemaining (c : TimeRemainingColumn)
  | fileSize (c : FileSizeColumn)
  | totalFileSize (c : TotalFileSizeColumn)
  | mOfN (c : MofNCompleteColumn)
  | download (c : DownloadColumn)
  | transferSpeed (c : TransferSpeedColumn)
  /-- A plain format string (rich accepts `str` columns): the formatted string is a table cell,
  rendered with the console's markup settings. -/
  | format (fmt : String)
  /-- A user-defined column (rich: a `ProgressColumn` subclass implementing `render`). -/
  | custom (render : Task → IO Renderable)

instance : Inhabited ColumnKind := ⟨.format ""⟩

/-- A column of a progress display (rich `ProgressColumn`). -/
structure ProgressColumn where
  kind : ColumnKind
  /-- The table column used for layout (rich `table_column`; `none` = `Column()`). -/
  tableColumn : Option Column := none
  /-- Re-render at most this often while the task has no progress (rich `max_refresh`). -/
  maxRefresh : Option Float := none
  deriving Inhabited

namespace ProgressColumn
/-- The table column (rich `get_table_column`). -/
def getTableColumn (c : ProgressColumn) : Column :=
  match c.kind with
  | .format _ => { noWrap := true }
  | _ => c.tableColumn.getD {}
/-- A column from a render function (rich: subclass `ProgressColumn`). -/
def custom (render : Task → IO Renderable) (tableColumn : Option Column := none)
    (maxRefresh : Option Float := none) : ProgressColumn :=
  { kind := .custom render, tableColumn, maxRefresh }
/-- A column from a pure render function. -/
def ofFn (render : Task → Renderable) (tableColumn : Option Column := none)
    (maxRefresh : Option Float := none) : ProgressColumn :=
  custom (fun t => pure (render t)) tableColumn maxRefresh
instance : Coe String ProgressColumn := ⟨fun s => { kind := .format s }⟩
end ProgressColumn

namespace RenderableColumn
def toProgressColumn (c : RenderableColumn) : ProgressColumn := { kind := .renderable c, tableColumn := c.tableColumn }
instance : Coe RenderableColumn ProgressColumn := ⟨toProgressColumn⟩
def new (renderable : Renderable := .str "") (tableColumn : Option Column := none) : ProgressColumn :=
  toProgressColumn { renderable, tableColumn }
end RenderableColumn

namespace SpinnerColumn
def toProgressColumn (c : SpinnerColumn) : ProgressColumn := { kind := .spinner c, tableColumn := c.tableColumn }
instance : Coe SpinnerColumn ProgressColumn := ⟨toProgressColumn⟩
def new (spinnerName := "dots") (style : Option StyleLike := some "progress.spinner") (speed : Float := 1.0)
    (finishedText : TextType := " ") (tableColumn : Option Column := none) : ProgressColumn :=
  toProgressColumn { spinnerName, style, speed, finishedText, tableColumn }
/-- The finished text as `Text` (markup is rendered for strings). -/
def finishedTextOf (c : SpinnerColumn) : Text := c.finishedText.toTextMarkup
end SpinnerColumn

namespace TextColumn
def toProgressColumn (c : TextColumn) : ProgressColumn :=
  { kind := .text c, tableColumn := some (c.tableColumn.getD { noWrap := true }) }
instance : Coe TextColumn ProgressColumn := ⟨toProgressColumn⟩
def new (textFormat : String) (style : StyleLike := "none") (justify : JustifyMethod := .left)
    (markup := true) (highlighter : Option Highlighter := none) (tableColumn : Option Column := none) :
    ProgressColumn :=
  toProgressColumn { textFormat, style, justify, markup, highlighter, tableColumn }
end TextColumn

namespace BarColumn
def toProgressColumn (c : BarColumn) : ProgressColumn := { kind := .bar c, tableColumn := c.tableColumn }
instance : Coe BarColumn ProgressColumn := ⟨toProgressColumn⟩
def new (barWidth : Option Nat := some 40) (style : StyleLike := "bar.back")
    (completeStyle : StyleLike := "bar.complete") (finishedStyle : StyleLike := "bar.finished")
    (pulseStyle : StyleLike := "bar.pulse") (tableColumn : Option Column := none) : ProgressColumn :=
  toProgressColumn { barWidth, style, completeStyle, finishedStyle, pulseStyle, tableColumn }
end BarColumn

namespace TaskProgressColumn
def toProgressColumn (c : TaskProgressColumn) : ProgressColumn :=
  { kind := .taskProgress c, tableColumn := some (c.tableColumn.getD { noWrap := true }) }
instance : Coe TaskProgressColumn ProgressColumn := ⟨toProgressColumn⟩
def new (textFormat := "[progress.percentage]{task.percentage:>3.0f}%") (textFormatNoPercentage := "")
    (style : StyleLike := "none") (justify : JustifyMethod := .left) (markup := true)
    (highlighter : Option Highlighter := none) (tableColumn : Option Column := none) (showSpeed := false) :
    ProgressColumn :=
  toProgressColumn { textFormat, textFormatNoPercentage, style, justify, markup, highlighter, tableColumn, showSpeed }

/-- The speed as text, e.g. `12.3×10³ it/s` (rich `TaskProgressColumn.render_speed`). -/
def renderSpeed (speed : Option Float) : Text :=
  match speed with
  | none => Text.new "" (style := "progress.percentage")
  | some sp =>
    let (unit, suffix) := FileSize.pickUnitAndSuffix (pyIntOfFloat sp) ["", "×10³", "×10⁶", "×10⁹", "×10¹²"] 1000
    let dataSpeed := sp / intToFloat unit
    Text.new s!"{PyFloat.formatF dataSpeed 1}{suffix} it/s" (style := "progress.percentage")
end TaskProgressColumn

namespace TimeElapsedColumn
def toProgressColumn (c : TimeElapsedColumn) : ProgressColumn := { kind := .timeElapsed c, tableColumn := c.tableColumn }
instance : Coe TimeElapsedColumn ProgressColumn := ⟨toProgressColumn⟩
def new (tableColumn : Option Column := none) : ProgressColumn := toProgressColumn { tableColumn }
end TimeElapsedColumn

namespace TimeRemainingColumn
def toProgressColumn (c : TimeRemainingColumn) : ProgressColumn :=
  { kind := .timeRemaining c, tableColumn := c.tableColumn, maxRefresh := some 0.5 }
instance : Coe TimeRemainingColumn ProgressColumn := ⟨toProgressColumn⟩
def new (compact := false) (elapsedWhenFinished := false) (tableColumn : Option Column := none) : ProgressColumn :=
  toProgressColumn { compact, elapsedWhenFinished, tableColumn }
end TimeRemainingColumn

namespace FileSizeColumn
def toProgressColumn (c : FileSizeColumn) : ProgressColumn := { kind := .fileSize c, tableColumn := c.tableColumn }
instance : Coe FileSizeColumn ProgressColumn := ⟨toProgressColumn⟩
def new (tableColumn : Option Column := none) : ProgressColumn := toProgressColumn { tableColumn }
end FileSizeColumn

namespace TotalFileSizeColumn
def toProgressColumn (c : TotalFileSizeColumn) : ProgressColumn := { kind := .totalFileSize c, tableColumn := c.tableColumn }
instance : Coe TotalFileSizeColumn ProgressColumn := ⟨toProgressColumn⟩
def new (tableColumn : Option Column := none) : ProgressColumn := toProgressColumn { tableColumn }
end TotalFileSizeColumn

namespace MofNCompleteColumn
def toProgressColumn (c : MofNCompleteColumn) : ProgressColumn := { kind := .mOfN c, tableColumn := c.tableColumn }
instance : Coe MofNCompleteColumn ProgressColumn := ⟨toProgressColumn⟩
def new (separator := "/") (tableColumn : Option Column := none) : ProgressColumn :=
  toProgressColumn { separator, tableColumn }
end MofNCompleteColumn

namespace DownloadColumn
def toProgressColumn (c : DownloadColumn) : ProgressColumn := { kind := .download c, tableColumn := c.tableColumn }
instance : Coe DownloadColumn ProgressColumn := ⟨toProgressColumn⟩
def new (binaryUnits := false) (tableColumn : Option Column := none) : ProgressColumn :=
  toProgressColumn { binaryUnits, tableColumn }
end DownloadColumn

namespace TransferSpeedColumn
def toProgressColumn (c : TransferSpeedColumn) : ProgressColumn := { kind := .transferSpeed c, tableColumn := c.tableColumn }
instance : Coe TransferSpeedColumn ProgressColumn := ⟨toProgressColumn⟩
def new (tableColumn : Option Column := none) : ProgressColumn := toProgressColumn { tableColumn }
end TransferSpeedColumn

/-! ### Rendering columns -/

/-- Python `f"{n:02d}"`. -/
private def pad2 (n : Int) : String :=
  if 0 ≤ n && n < 10 then "0" ++ toString n else toString n

/-- A column plus the state rich keeps on the column object: the compiled format strings,
the render cache used with `max_refresh`, and the spinner. -/
structure ColumnSlot where
  column : ProgressColumn
  /-- Compiled `text_format` (text, task-progress and format-string columns). -/
  format : Except String (Array PyFormat.Piece) := .ok #[]
  /-- Compiled `text_format_no_percentage`. -/
  formatNoPercentage : Except String (Array PyFormat.Piece) := .ok #[]
  /-- rich `_renderable_cache`: task id ↦ (time, renderable). -/
  cache : Std.HashMap TaskID (Float × Renderable) := {}
  spinner : Option Spinner := none

instance : Inhabited ColumnSlot := ⟨{ column := default }⟩

namespace ColumnSlot

/-- Prepare a column for rendering (compiles its format strings, creates its spinner). -/
def new (c : ProgressColumn) : Except String ColumnSlot := do
  match c.kind with
  | .text t => return { column := c, format := PyFormat.compile t.textFormat }
  | .taskProgress t =>
    return { column := c, format := PyFormat.compile t.textFormat,
             formatNoPercentage := PyFormat.compile t.textFormatNoPercentage }
  | .format s => return { column := c, format := PyFormat.compile s }
  | .spinner s => return { column := c, spinner := some (← Spinner.new? s.spinnerName "" s.style s.speed) }
  | _ => return { column := c }

/-- Replace the spinner of a spinner column (rich `SpinnerColumn.set_spinner`). -/
def setSpinner (slot : ColumnSlot) (spinnerName : String) (spinnerStyle : Option StyleLike := some "progress.spinner")
    (speed : Float := 1.0) : Except String ColumnSlot := do
  let sp ← Spinner.new? spinnerName "" spinnerStyle speed
  return { slot with spinner := some sp }

private def liftE (e : Except String α) : IO α :=
  match e with
  | .ok a => pure a
  | .error msg => throw (IO.userError s!"ValueError: {msg}")

/-- `text_format.format(task=task)` turned into `Text` (rich `TextColumn.render`). -/
private def textOf (task : Task) (fmt : Except String (Array PyFormat.Piece)) (style : StyleLike)
    (justify : JustifyMethod) (markup : Bool) (highlighter : Option Highlighter) : IO Text := do
  let s ← task.format (← liftE fmt)
  let t := if markup then Text.fromMarkup s (style := style) (justify := some justify)
    else Text.new s (style := style) (justify := some justify)
  return match highlighter with
    | some h => h.apply t
    | none => t

/-- Render a cell (rich `ProgressColumn.render`), returning the updated slot. -/
def render (slot : ColumnSlot) (task : Task) : IO (Renderable × ColumnSlot) := do
  match slot.column.kind with
  | .renderable c => return (c.renderable, slot)
  | .spinner c =>
    if task.finished then return (.text c.finishedTextOf, slot)
    let time ← task.getTime
    let sp ← match slot.spinner with
      | some sp => pure sp
      | none => liftE (Spinner.new? c.spinnerName "" c.style c.speed)
    let (r, sp) := sp.render time
    return (r, { slot with spinner := some sp })
  | .text c => return (.text (← textOf task slot.format c.style c.justify c.markup c.highlighter), slot)
  | .bar c =>
    let total := task.total.map (·.max0.toFloat)
    let completed := task.completed.max0.toFloat
    let width := c.barWidth.map (max 1)
    let pulse := !task.started
    let time ← task.getTime
    let bar : ProgressBar := { total, completed, width, pulse, animationTime := some time, style := c.style,
                               completeStyle := c.completeStyle, finishedStyle := c.finishedStyle,
                               pulseStyle := c.pulseStyle }
    return (bar.toRenderable, slot)
  | .taskProgress c =>
    if task.total.isNone && c.showSpeed then
      let sp := match task.finishedSpeed with
        | some s => if s == 0.0 then task.speed else some s
        | none => task.speed
      return (.text (TaskProgressColumn.renderSpeed sp), slot)
    let fmt := if task.total.isNone then slot.formatNoPercentage else slot.format
    return (.text (← textOf task fmt c.style c.justify c.markup c.highlighter), slot)
  | .timeElapsed _ =>
    let elapsed ← if task.finished then pure task.finishedTime else task.elapsed
    match elapsed with
    | none => return (.text (Text.new "-:--:--" (style := "progress.elapsed")), slot)
    | some e =>
      let secs := max 0 (pyIntOfFloat e)
      return (.text (Text.new (formatTimedelta secs) (style := "progress.elapsed")), slot)
  | .timeRemaining c =>
    let (taskTime, style) :=
      if c.elapsedWhenFinished && task.finished then (task.finishedTime.map PyNum.float, "progress.elapsed")
      else (task.timeRemaining, "progress.remaining")
    if task.total.isNone then return (.text (Text.new "" (style := style)), slot)
    match taskTime with
    | none => return (.text (Text.new (if c.compact then "--:--" else "-:--:--") (style := style)), slot)
    | some tt =>
      let t := tt.toInt
      let minutes := t / 60
      let seconds := t % 60
      let hours := minutes / 60
      let minutes := minutes % 60
      let formatted := if c.compact && hours == 0 then s!"{pad2 minutes}:{pad2 seconds}"
        else s!"{hours}:{pad2 minutes}:{pad2 seconds}"
      return (.text (Text.new formatted (style := style)), slot)
  | .fileSize _ =>
    return (.text (Text.new (FileSize.decimal task.completed.toInt) (style := "progress.filesize")), slot)
  | .totalFileSize _ =>
    let s := match task.total with
      | some t => FileSize.decimal t.toInt
      | none => ""
    return (.text (Text.new s (style := "progress.filesize.total")), slot)
  | .mOfN c =>
    let completed := task.completed.toInt
    let totalStr := match task.total with
      | some t => toString t.toInt
      | none => "?"
    let cs := toString completed
    let cs := "".pushn ' ' (totalStr.length - cs.length) ++ cs
    return (.text (Text.new s!"{cs}{c.separator}{totalStr}" (style := "progress.download")), slot)
  | .download c =>
    let completed := task.completed.toInt
    let base := match task.total with
      | some t => t.toInt
      | none => completed
    let (unit, suffix) := if c.binaryUnits then
        FileSize.pickUnitAndSuffix base ["bytes", "KiB", "MiB", "GiB", "TiB", "PiB", "EiB", "ZiB", "YiB"] 1024
      else FileSize.pickUnitAndSuffix base ["bytes", "kB", "MB", "GB", "TB", "PB", "EB", "ZB", "YB"] 1000
    let precision := if unit == 1 then 0 else 1
    let ratio (n : Int) := ratToFloat (n < 0) n.natAbs unit
    let completedStr := PyFloat.formatF (ratio completed) precision (grouping := true)
    let totalStr := match task.total with
      | some t => PyFloat.formatF (ratio t.toInt) precision (grouping := true)
      | none => "?"
    return (.text (Text.new s!"{completedStr}/{totalStr} {suffix}" (style := "progress.download")), slot)
  | .transferSpeed _ =>
    let sp := match task.finishedSpeed with
      | some s => if s == 0.0 then task.speed else some s
      | none => task.speed
    match sp with
    | none => return (.text (Text.new "?" (style := "progress.data.speed")), slot)
    | some s =>
      return (.text (Text.new s!"{FileSize.decimal (pyIntOfFloat s)}/s" (style := "progress.data.speed")), slot)
  | .format _ => return (.str (← task.format (← liftE slot.format)), slot)
  | .custom f => return (← f task, slot)

/-- Render a cell with rich's `max_refresh` cache (rich `ProgressColumn.__call__`): while the
task has no progress, a cached render younger than `max_refresh` seconds is reused. -/
def call (slot : ColumnSlot) (task : Task) : IO (Renderable × ColumnSlot) := do
  let currentTime ← task.getTime
  match slot.column.maxRefresh with
  | none => slot.render task
  | some maxRefresh =>
    if task.completed.isZero then
      if let some (timestamp, r) := slot.cache.get? task.id then
        if timestamp + maxRefresh > currentTime then return (r, slot)
    let (r, slot) ← slot.render task
    return (r, { slot with cache := slot.cache.insert task.id (currentTime, r) })

end ColumnSlot

namespace ProgressColumn
/-- Render a cell for a task, without the `max_refresh` cache (rich `column.render(task)`);
a spinner starts from its first frame. -/
def render (c : ProgressColumn) (task : Task) : IO Renderable := do
  match ColumnSlot.new c with
  | .ok slot => return (← slot.render task).1
  | .error e => throw (IO.userError e)
end ProgressColumn

end Rich
