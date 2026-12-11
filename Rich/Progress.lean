import Std.Sync.RecursiveMutex
import Rich.Progress.Columns
import Rich.Live

/-!
# Progress

Progress bars and task tracking (rich `progress.py`): `Progress`, `Task`, all the progress
columns (see `Rich.Progress.Columns`), `track`, `wrapFile` and `openFile`.

```lean
-- iterate with a progress bar (rich `for x in track(xs): …`)
for x in track #[1, 2, 3] (description := "Working...") do
  IO.sleep 100

-- several tasks
let progress ← Progress.new
progress.withProgress fun p => do
  let t1 ← p.addTask "[red]Downloading..." (total := some 1000)
  let t2 ← p.addTask "[green]Processing..." (total := some 1000)
  while !(← p.finished) do
    p.advance t1 0.5
    p.advance t2 0.3
    IO.sleep 20

-- a static render with explicit columns (no live display)
let p ← Progress.new #[SpinnerColumn.new, TextColumn.new "[progress.description]{task.description}",
    BarColumn.new, TaskProgressColumn.new, TimeRemainingColumn.new]
    (console := some console) (autoRefresh := false) (getTime := some (pure 1000.0))
let _ ← p.addTask "task" (total := some 100) (completed := 7)
console.print (← p.getRenderable)
```

Columns that take Python format strings (`TextColumn`, `TaskProgressColumn`, plain string
columns) evaluate them like `text_format.format(task=task)`: `{task.description}`,
`{task.percentage:>3.0f}`, `{task.fields[name]}`, `{task.completed:,}` … (see
`Rich.Progress.Format`). Extra task fields are passed as `(fields := [("name", "value")])`.

## Differences from Python

* **Numbers**: `total`, `completed` and `advance` are `PyNum`s (a Python `int` or `float`) so
  that `{task.total}` prints `100` or `100.0` exactly as rich does: literals coerce
  (`(total := some 100)` is an int, the default `some 100.0` a float).
* **Tasks** are snapshots: `Progress.tasks` / `getTask` return copies, and properties that
  read the clock (`Task.elapsed`) are `IO`.
* **Column state** (the `max_refresh` cache and the spinner) lives in the `Progress`, not in
  the column value; `SpinnerColumn.set_spinner` is `Progress.setSpinner i …` and assigning
  `progress.columns` is `Progress.setColumns`.
* **Subclassing**: override `get_renderables` with `(getRenderables := some f)` in
  `Progress.new`; a custom column is `ProgressColumn.custom (fun task => …)`.
* **Context managers** become `withProgress`, `track` (a `for`-loop target), and
  `wrapFile`/`openFile` taking a continuation. `Progress.open` is `Progress.openFile` (`open`
  is a Lean keyword).
* **Files**: a `Reader` wraps an `IO.FS.Stream`. Text mode (`"r"`/`"rt"`) reads the file in
  8192-byte chunks like Python's `TextIOWrapper`, so the progress advances by the same
  amounts; universal newlines are translated when `newline` is `none`. Only UTF-8 text is
  supported, and there is no `seek`/`tell` (Lean streams cannot seek).
* `Progress.log` is not provided (the core console has no `log`). Jupyter is not supported.
-/

namespace Rich

/-- Mutable state of a progress display. -/
structure ProgressState where
  /-- Tasks in insertion order (ids are increasing). -/
  tasks : Array Task := #[]
  /-- The next task id (rich `_task_index`). -/
  taskIndex : Nat := 0

/-- Everything of a `Progress` except its live display (what rendering needs). -/
structure ProgressCore where
  columnsRef : IO.Ref (Array ColumnSlot)
  speedEstimatePeriod : Float
  disable : Bool
  expand : Bool
  stateRef : IO.Ref ProgressState
  /-- The clock (rich `get_time`). -/
  getTime : IO Float
  lock : Std.BaseRecursiveMutex

namespace ProgressCore

/-- Run with the progress lock held (rich `with self._lock`). -/
def withLock (p : ProgressCore) (act : IO α) : IO α := do
  p.lock.lock
  try act finally p.lock.unlock

/-- Index of a task (ids are increasing, so binary search). -/
def findIndex? (tasks : Array Task) (id : TaskID) : Option Nat := Id.run do
  let mut lo := 0
  let mut hi := tasks.size
  while lo < hi do
    let mid := (lo + hi) / 2
    let mid_id := tasks[mid]!.id
    if mid_id == id then return some mid
    if mid_id < id then lo := mid + 1 else hi := mid
  return none

private def keyError (id : TaskID) : IO.Error := IO.userError s!"KeyError: {id}"

/-- Apply `f` to a task, holding the lock. -/
def modifyTask (p : ProgressCore) (id : TaskID) (f : Task → IO Task) : IO Unit := p.withLock do
  let st ← p.stateRef.get
  match findIndex? st.tasks id with
  | none => throw (keyError id)
  | some i =>
    let t ← f st.tasks[i]!
    p.stateRef.modify fun st => { st with tasks := st.tasks.set! i t }

/-- A snapshot of a task (rich `progress._tasks[task_id]`). -/
def getTask (p : ProgressCore) (id : TaskID) : IO Task := p.withLock do
  let st ← p.stateRef.get
  match findIndex? st.tasks id with
  | some i => return st.tasks[i]!
  | none => throw (keyError id)

/-- All tasks, in the order they were added (rich `tasks`). -/
def tasks (p : ProgressCore) : IO (Array Task) := p.withLock do return (← p.stateRef.get).tasks

/-- All task ids (rich `task_ids`). -/
def taskIds (p : ProgressCore) : IO (Array TaskID) := return (← p.tasks).map (·.id)

/-- Are all tasks finished? True when there are no tasks (rich `finished`). -/
def finished (p : ProgressCore) : IO Bool := return (← p.tasks).all (·.finished)

/-- The columns (rich `columns`). -/
def columns (p : ProgressCore) : IO (Array ProgressColumn) := return (← p.columnsRef.get).map (·.column)

/-- Start a task: from now on its elapsed time is counted (rich `start_task`). -/
def startTask (p : ProgressCore) (taskId : TaskID) : IO Unit :=
  p.modifyTask taskId fun t => do
    if t.startTime.isNone then return { t with startTime := some (← p.getTime) } else return t

/-- Stop a task: its elapsed time no longer increases (rich `stop_task`). -/
def stopTask (p : ProgressCore) (taskId : TaskID) : IO Unit :=
  p.modifyTask taskId fun t => do
    let currentTime ← p.getTime
    let t := if t.startTime.isNone then { t with startTime := some currentTime } else t
    return { t with stopTime := some currentTime }

/-- Remove a task (rich `remove_task`). -/
def removeTask (p : ProgressCore) (taskId : TaskID) : IO Unit := p.withLock do
  let st ← p.stateRef.get
  match findIndex? st.tasks taskId with
  | some i => p.stateRef.set { st with tasks := st.tasks.eraseIdx! i }
  | none => throw (keyError taskId)

/-- The table showing the tasks: one row per visible task, one column per progress column
(rich `make_tasks_table`). Renders the columns, updating their state. -/
def makeTasksTable (p : ProgressCore) (tasks : Array Task) : IO Table := p.withLock do
  -- the updated column states are stored only once all cells rendered (an exception leaves
  -- the previous states in place)
  let mut slots ← p.columnsRef.get
  let headers : List TableHeader := slots.toList.map fun s => .column s.column.getTableColumn.copy
  let mut table := Table.grid headers (padding := ((0, 1) : Nat × Nat)) (expand := p.expand)
  for task in tasks do
    if task.visible then
      let mut cells : Array (Option Cell) := Array.mkEmpty slots.size
      for i in [0:slots.size] do
        let slot := slots[i]!
        match slot.column.kind with
        | .format _ =>
          let (r, _) ← slot.render task
          cells := cells.push (some ⟨r, none⟩)
        | _ =>
          let (r, slot) ← slot.call task
          slots := slots.set! i slot
          cells := cells.push (some ⟨r, none⟩)
      table := table.addRow cells.toList
  p.columnsRef.set slots
  return table

/-- The renderables shown by the display: the tasks table (rich `get_renderables`). -/
def getRenderables (p : ProgressCore) : IO (Array Renderable) := do
  return #[(← p.makeTasksTable (← p.tasks)).toRenderable]

end ProgressCore

/-- A progress display: tasks shown as rows of columns, in a live display (rich `Progress`).
Create with `Progress.new`. -/
structure Progress extends ProgressCore where
  /-- The live display (rich `live`). -/
  live : Live
  /-- Override of `get_renderables` (rich: subclass `Progress`). -/
  renderablesFn : Option (ProgressCore → IO (Array Renderable)) := none

namespace Progress

/-- The default columns: description, bar, percentage, time remaining
(rich `get_default_columns`). -/
def getDefaultColumns : Array ProgressColumn :=
  #[TextColumn.new "[progress.description]{task.description}", BarColumn.new, TaskProgressColumn.new,
    TimeRemainingColumn.new]

private def slotsOf (columns : Array ProgressColumn) : IO (Array ColumnSlot) :=
  columns.mapM fun c => match ColumnSlot.new c with
    | .ok s => pure s
    | .error e => throw (IO.userError s!"KeyError: {e}")

private def renderableOf (core : ProgressCore) (fn : Option (ProgressCore → IO (Array Renderable))) :
    IO Renderable := core.withLock do
  let rs ← match fn with
    | some f => f core
    | none => core.getRenderables
  return Group.toRenderable ⟨rs, true⟩

/-- Create a progress display (rich `Progress(*columns, …)`); no columns means
`getDefaultColumns`.

* `getTime`: the clock (default: the console's `getTime`).
* `autoRefresh`/`refreshPerSecond`: redraw from a background thread.
* `speedEstimatePeriod`: seconds of samples used to estimate speeds.
* `transient`: erase the display when stopped.
* `disable`: show nothing.
* `expand`: use the full width. -/
def new (columns : Array ProgressColumn := #[]) (console : Option Console := none) (autoRefresh := true)
    (refreshPerSecond : Float := 10) (speedEstimatePeriod : Float := 30.0) (transient := false)
    (redirectStdout := true) (redirectStderr := true) (getTime : Option (IO Float) := none)
    (disable := false) (expand := false)
    (getRenderables : Option (ProgressCore → IO (Array Renderable)) := none) : IO Progress := do
  if !(refreshPerSecond > 0) then throw (IO.userError "AssertionError: refresh_per_second must be > 0")
  let columns := if columns.isEmpty then getDefaultColumns else columns
  let slots ← slotsOf columns
  let console ← match console with
    | some c => pure c
    | none => getConsole
  let core : ProgressCore := {
    columnsRef := ← IO.mkRef slots, speedEstimatePeriod, disable, expand, stateRef := ← IO.mkRef {},
    getTime := getTime.getD console.getTime, lock := ← Std.BaseRecursiveMutex.new }
  let live ← Live.new none (console := some console) (autoRefresh := autoRefresh)
    (refreshPerSecond := refreshPerSecond) (transient := transient) (redirectStdout := redirectStdout)
    (redirectStderr := redirectStderr) (getRenderable := some (renderableOf core getRenderables))
  return { core with live, renderablesFn := getRenderables }

/-- The console (rich `console`). -/
def console (p : Progress) : Console := p.live.console

/-- What the display shows: a `Group` of `getRenderables` (rich `get_renderable` /
`__rich__`). Rendering the columns updates their state (spinners, caches). -/
def getRenderable (p : Progress) : IO Renderable := renderableOf p.toProgressCore p.renderablesFn

/-- The renderables shown (rich `get_renderables`), honoring the `getRenderables` override. -/
def getRenderables (p : Progress) : IO (Array Renderable) :=
  match p.renderablesFn with
  | some f => f p.toProgressCore
  | none => p.toProgressCore.getRenderables

/-- Redraw the display if started (rich `refresh`). -/
def refresh (p : Progress) : IO Unit := do
  if !p.disable && (← p.live.isStarted) then p.live.refresh

/-- Start the display (rich `start`). -/
def start (p : Progress) : IO Unit := do
  if !p.disable then p.live.start (refresh := true)

/-- Stop the display (rich `stop`); on a non-interactive console a newline is printed. -/
def stop (p : Progress) : IO Unit := do
  if !p.disable then
    p.live.stop
    if !p.console.isInteractive && !p.console.isJupyter then p.console.printAll #[]

/-- Run an action with the display started, always stopping it (rich `with progress:`). -/
def withProgress (p : Progress) (act : Progress → IO α) : IO α := do
  p.start
  try act p finally p.stop

/-- Replace the columns (rich `progress.columns = …`). -/
def setColumns (p : Progress) (columns : Array ProgressColumn) : IO Unit := do
  let slots ← slotsOf columns
  p.withLock (p.columnsRef.set slots)

/-- Change the spinner of the spinner column at `columnIndex` (rich `SpinnerColumn.set_spinner`). -/
def setSpinner (p : Progress) (columnIndex : Nat) (spinnerName : String)
    (spinnerStyle : Option StyleLike := some "progress.spinner") (speed : Float := 1.0) : IO Unit :=
  p.withLock do
    let slots ← p.columnsRef.get
    match slots[columnIndex]? with
    | none => throw (IO.userError s!"IndexError: no column {columnIndex}")
    | some slot =>
      match slot.setSpinner spinnerName spinnerStyle speed with
      | .ok s => p.columnsRef.set (slots.set! columnIndex s)
      | .error e => throw (IO.userError s!"KeyError: {e}")

/-- Add a task (rich `add_task`); returns its id. `start := false` leaves it unstarted (a
pulsing bar) until `startTask`. -/
def addTask (p : Progress) (description : String) (start := true) (total : Option PyNum := some 100.0)
    (completed : PyNum := 0) (visible := true) (fields : List (String × FieldValue) := []) : IO TaskID := do
  let id ← p.withLock do
    let st ← p.stateRef.get
    let id := st.taskIndex
    let task : Task := { id, description, total, completed, visible, getTime := p.getTime,
                         fields := Task.updateFields #[] fields }
    p.stateRef.set { st with tasks := st.tasks.push task }
    if start then p.startTask id
    p.stateRef.modify fun st => { st with taskIndex := id + 1 }
    return id
  p.refresh
  return id

/-- Drop samples older than the speed estimate period. -/
private def trimSamples (p : Progress) (samples : SampleDeque) (currentTime : Float) : SampleDeque := Id.run do
  let oldSampleTime := currentTime - p.speedEstimatePeriod
  let mut samples := samples
  while (match samples.front? with | some s => decide (s.timestamp < oldSampleTime) | none => false) do
    samples := samples.popFront
  return samples

/-- Update a task (rich `update`): set the total, completed steps, description, visibility or
fields, or advance it. A new total resets the speed samples. -/
def update (p : Progress) (taskId : TaskID) (total : Option PyNum := none) (completed : Option PyNum := none)
    (advance : Option PyNum := none) (description : Option String := none) (visible : Option Bool := none)
    (refresh := false) (fields : List (String × FieldValue) := []) : IO Unit := do
  p.modifyTask taskId fun task => do
    let mut task := task
    let completedStart := task.completed
    if let some tot := total then
      let differs := match task.total with
        | some t => !(t == tot)
        | none => true
      if differs then task := { task with total := some tot }.resetSamples
    if let some a := advance then task := { task with completed := task.completed + a }
    if let some c := completed then task := { task with completed := c }
    if let some d := description then task := { task with description := d }
    if let some v := visible then task := { task with visible := v }
    if !fields.isEmpty then task := { task with fields := Task.updateFields task.fields fields }
    let updateCompleted := task.completed - completedStart
    let currentTime ← p.getTime
    let samples := task.samples
    task := { task with samples := {} }
    let mut samples := p.trimSamples samples currentTime
    if (PyNum.int 0).lt updateCompleted then samples := samples.push ⟨currentTime, updateCompleted⟩
    task := { task with samples }
    if let some tot := task.total then
      if tot.le task.completed && task.finishedTime.isNone then
        task := { task with finishedTime := ← task.elapsed }
    return task
  if refresh then p.refresh

/-- Reset a task: no progress, restarted unless `start := false` (rich `reset`). -/
def reset (p : Progress) (taskId : TaskID) (start := true) (total : Option PyNum := none)
    (completed : PyNum := 0) (visible : Option Bool := none) (description : Option String := none)
    (fields : List (String × FieldValue) := []) : IO Unit := do
  let currentTime ← p.getTime
  p.modifyTask taskId fun task => do
    let mut task := task.resetSamples
    task := { task with startTime := if start then some currentTime else none }
    if let some t := total then task := { task with total := some t }
    task := { task with completed }
    if let some v := visible then task := { task with visible := v }
    if !fields.isEmpty then task := { task with fields := Task.updateFields #[] fields }
    if let some d := description then task := { task with description := d }
    return { task with finishedTime := none }
  p.refresh

/-- Advance a task by some steps (rich `advance`). -/
def advance (p : Progress) (taskId : TaskID) (advance : PyNum := 1) : IO Unit := do
  let currentTime ← p.getTime
  p.modifyTask taskId fun task => do
    let completedStart := task.completed
    let mut task := { task with completed := task.completed + advance }
    let updateCompleted := task.completed - completedStart
    let samples := task.samples
    task := { task with samples := {} }
    let mut samples := p.trimSamples samples currentTime
    while samples.size > 1000 do samples := samples.popFront
    samples := samples.push ⟨currentTime, updateCompleted⟩
    task := { task with samples }
    if let some tot := task.total then
      if tot.le task.completed && task.finishedTime.isNone then
        task := { task with finishedTime := ← task.elapsed }
        task := { task with finishedSpeed := task.speed }
    return task

/-- Print above the display (rich `progress.print`, i.e. `console.print`). -/
def print [ToRenderable α] (p : Progress) (obj : α) (sep := " ") (end_ := "\n")
    (style : Option StyleLike := none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none)
    (emoji : Option Bool := none) (markup : Option Bool := none) (highlight : Option Bool := none)
    (width : Option Nat := none) (crop := true) : IO Unit :=
  p.console.print obj sep end_ style justify overflow noWrap emoji markup highlight width (crop := crop)

/-- Print several renderables above the display (rich `progress.print(*objects)`). -/
def printAll (p : Progress) (objects : Array Renderable) (sep := " ") (end_ := "\n")
    (style : Option StyleLike := none) (justify : Option JustifyMethod := none) : IO Unit :=
  p.console.printAll objects sep end_ style justify

end Progress

/-! ### Tracking sequences -/

/-- Python's `operator.length_hint`: the size of a sequence if known. Defaults to unknown. -/
class LengthHint (ρ : Type u) where
  lengthHint : ρ → Option Nat

instance (priority := low) {ρ : Type u} : LengthHint ρ := ⟨fun _ => none⟩
instance : LengthHint (Array α) := ⟨fun a => some a.size⟩
instance : LengthHint (List α) := ⟨fun l => some l.length⟩
instance : LengthHint (Subarray α) := ⟨fun s => some s.size⟩
instance : LengthHint Std.Legacy.Range := ⟨fun r => some r.size⟩

/-- The background thread advancing a tracked task when auto refresh is on (rich `_TrackThread`).
The final update advances only the remaining steps, preserving initial completion and any
other advances to the task rather than copying upstream's absolute-count overwrite. -/
structure TrackThread where
  done : IO.Ref Bool
  completed : IO.Ref Nat
  thread : _root_.Task (Except IO.Error Unit)

namespace TrackThread

/-- Wait up to `seconds` for the flag (rich `Event.wait(timeout)`); returns the flag. -/
private def waitFlag (flag : IO.Ref Bool) (seconds : Float) : IO Bool := do
  let ns : Nat := (seconds * 1.0e9).toUInt64.toNat
  let deadline := (← IO.monoNanosNow) + ns
  while !(← flag.get) do
    let now ← IO.monoNanosNow
    if now ≥ deadline then break
    IO.sleep (UInt32.ofNat (max 1 (min 10 ((deadline - now) / 1000000))))
  flag.get

def start (p : Progress) (taskId : TaskID) (updatePeriod : Float) : IO TrackThread := do
  let done ← IO.mkRef false
  let completed ← IO.mkRef (0 : Nat)
  let thread ← IO.asTask (prio := .dedicated) do
    let mut last := 0
    repeat
      if ← waitFlag done updatePeriod then break
      if !(← p.live.isStarted) then break
      let c ← completed.get
      if last != c then
        p.advance taskId (.int ((c : Int) - last))
        last := c
    let c ← completed.get
    p.update taskId (advance := some (.int ((c : Int) - last))) (refresh := true)
  return { done, completed, thread }

/-- Stop the thread and wait for its final update. -/
def stop (t : TrackThread) : IO Unit := do
  t.done.set true
  match ← IO.wait t.thread with
  | .ok _ => pure ()
  | .error e => throw e

end TrackThread

/-- A sequence tracked by a progress display: `for x in progress.track xs do …`
(rich `Progress.track`). -/
structure ProgressTrack (ρ : Type u) where
  progress : Progress
  sequence : ρ
  total : Option PyNum := none
  completed : PyNum := 0
  taskId : Option TaskID := none
  description : String := "Working..."
  updatePeriod : Float := 0.1

namespace Progress
/-- Track progress over a sequence (rich `Progress.track`): iterate the result with `for`.
Adds a task (or updates `taskId`), advancing it after each item; the total defaults to the
size of the sequence. -/
def track (p : Progress) (sequence : ρ) (total : Option PyNum := none) (completed : PyNum := 0)
    (taskId : Option TaskID := none) (description := "Working...") (updatePeriod : Float := 0.1) :
    ProgressTrack ρ :=
  { progress := p, sequence, total, completed, taskId, description, updatePeriod }
end Progress

instance {ρ : Type u} [Monad m] [MonadLiftT IO m] [MonadFinally m] [ForIn m ρ α] [LengthHint ρ] :
    ForIn m (ProgressTrack ρ) α where
  forIn t init f := do
    let p := t.progress
    let total : Option PyNum := match t.total with
      | some x => some x
      | none => match LengthHint.lengthHint t.sequence with
        | some n => if n == 0 then none else some (PyNum.float n.toFloat)
        | none => none
    let taskId ← match t.taskId with
      | none => (p.addTask t.description (total := total) (completed := t.completed) : IO TaskID)
      | some id => do
        (p.update id (total := total) (completed := some t.completed) : IO Unit)
        pure id
    if p.live.autoRefresh then
      let th ← (TrackThread.start p taskId t.updatePeriod : IO TrackThread)
      try
        forIn t.sequence init fun x b => do
          let r ← f x b
          match r with
          | .yield _ => (th.completed.modify (· + 1) : IO Unit)
          | .done _ => pure ()
          return r
      finally
        (th.stop : IO Unit)
    else
      forIn t.sequence init fun x b => do
        let r ← f x b
        match r with
        | .yield b =>
          (p.advance taskId 1 : IO Unit)
          (p.refresh : IO Unit)
          return .yield b
        | .done b => return .done b

/-- A sequence to iterate with a progress display (rich `rich.progress.track`); see `track`. -/
structure Track (ρ : Type u) where
  sequence : ρ
  description : String := "Working..."
  total : Option PyNum := none
  completed : PyNum := 0
  autoRefresh : Bool := true
  console : Option Console := none
  transient : Bool := false
  getTime : Option (IO Float) := none
  refreshPerSecond : Float := 10
  style : StyleLike := "bar.back"
  completeStyle : StyleLike := "bar.complete"
  finishedStyle : StyleLike := "bar.finished"
  pulseStyle : StyleLike := "bar.pulse"
  updatePeriod : Float := 0.1
  disable : Bool := false
  showSpeed : Bool := true

/-- Iterate over a sequence with a progress bar (rich `rich.progress.track`):
`for x in track xs (description := "Working...") do …`. The display (description, bar,
percentage or speed, time remaining) is shown for the duration of the loop. -/
def track (sequence : ρ) (description := "Working...") (total : Option PyNum := none) (completed : PyNum := 0)
    (autoRefresh := true) (console : Option Console := none) (transient := false)
    (getTime : Option (IO Float) := none) (refreshPerSecond : Float := 10)
    (style : StyleLike := "bar.back") (completeStyle : StyleLike := "bar.complete")
    (finishedStyle : StyleLike := "bar.finished") (pulseStyle : StyleLike := "bar.pulse")
    (updatePeriod : Float := 0.1) (disable := false) (showSpeed := true) : Track ρ :=
  { sequence, description, total, completed, autoRefresh, console, transient, getTime, refreshPerSecond,
    style, completeStyle, finishedStyle, pulseStyle, updatePeriod, disable, showSpeed }

instance {ρ : Type u} [Monad m] [MonadLiftT IO m] [MonadFinally m] [ForIn m ρ α] [LengthHint ρ] :
    ForIn m (Track ρ) α where
  forIn t init f := do
    let columns : Array ProgressColumn :=
      (if t.description.isEmpty then #[] else #[TextColumn.new "[progress.description]{task.description}"]) ++
      #[BarColumn.new (style := t.style) (completeStyle := t.completeStyle) (finishedStyle := t.finishedStyle)
          (pulseStyle := t.pulseStyle),
        TaskProgressColumn.new (showSpeed := t.showSpeed), TimeRemainingColumn.new (elapsedWhenFinished := true)]
    let p ← (Progress.new columns (console := t.console) (autoRefresh := t.autoRefresh) (transient := t.transient)
      (getTime := t.getTime) (refreshPerSecond := if t.refreshPerSecond == 0 then 10 else t.refreshPerSecond)
      (disable := t.disable) : IO Progress)
    (p.start : IO Unit)
    try
      forIn (p.track t.sequence t.total t.completed none t.description t.updatePeriod) init f
    finally
      (p.stop : IO Unit)

/-! ### Reading files with progress -/

/-- Internal state of a `Reader`. -/
structure ReaderState where
  /-- Binary mode: bytes read from the stream but not yet returned. -/
  buf : ByteArray := .empty
  pos : Nat := 0
  /-- Text mode: decoded characters not yet returned. -/
  decoded : Array Char := #[]
  dpos : Nat := 0
  /-- Text mode: an incomplete UTF-8 sequence at the end of the last chunk. -/
  pendingBytes : ByteArray := .empty
  /-- Text mode: a `\r` held back until the next chunk (universal newlines). -/
  pendingCR : Bool := false
  /-- Text mode: bytes per character of the last chunk (CPython `b2cratio`). -/
  ratio : Float := 0.0
  closed : Bool := false

/-- A file being read with progress (rich `_Reader`, and the `TextIOWrapper` around it in text
mode). Reads advance the task by the number of bytes consumed. -/
structure Reader where
  stream : IO.FS.Stream
  progress : Progress
  task : TaskID
  closeHandle : Bool
  /-- Text mode (`"r"`/`"rt"`): the file is read in chunks of 8192 bytes, as Python does. -/
  textMode : Bool
  /-- Translate `\r\n` and `\r` to `\n` (text mode with `newline=None`). -/
  translateNewlines : Bool := true
  /-- Mode string, e.g. `"rb"`. -/
  mode : String := "rb"
  /-- File name, if opened from a path. -/
  name : String := ""
  state : IO.Ref ReaderState

namespace Reader

private def checkOpen (r : Reader) : IO Unit := do
  if (← r.state.get).closed then throw (IO.userError "ValueError: I/O operation on closed file.")

/-- Read up to `n` bytes from the stream, looping until `n` bytes or end of file. -/
private def readRaw (s : IO.FS.Stream) (n : Nat) : IO ByteArray := do
  let mut out := ByteArray.empty
  while out.size < n do
    let chunk ← s.read (n - out.size).toUSize
    if chunk.isEmpty then break
    out := out ++ chunk
  return out

/-- Read everything left in the stream. -/
private partial def readAllRaw (s : IO.FS.Stream) : IO ByteArray := do
  let mut out := ByteArray.empty
  repeat
    let chunk ← s.read 65536
    if chunk.isEmpty then break
    out := out ++ chunk
  return out

private def advance (r : Reader) (n : Nat) : IO Unit := r.progress.advance r.task (.int n)

/-! #### Binary mode -/

/-- Bytes from the internal buffer and the stream (binary mode), without advancing. -/
private def takeBytes (r : Reader) (size : Option Nat) : IO ByteArray := do
  let st ← r.state.get
  let buffered := st.buf.extract st.pos st.buf.size
  r.state.set { st with buf := .empty, pos := 0 }
  match size with
  | none => return buffered ++ (← readAllRaw r.stream)
  | some n =>
    if buffered.size ≥ n then
      r.state.modify fun st => { st with buf := buffered, pos := n }
      return buffered.extract 0 n
    return buffered ++ (← readRaw r.stream (n - buffered.size))

/-- The next line in binary mode (including `\n`), without advancing; empty at end of file. -/
private def lineBytes (r : Reader) : IO ByteArray := do
  let mut st ← r.state.get
  let mut buf := st.buf.extract st.pos st.buf.size
  let mut searchFrom := 0
  repeat
    match buf.findIdx? (· == 10) searchFrom with
    | some i =>
      r.state.set { st with buf := buf, pos := i + 1 }
      return buf.extract 0 (i + 1)
    | none =>
      searchFrom := buf.size
      let chunk ← r.stream.read 8192
      if chunk.isEmpty then
        r.state.set { st with buf := .empty, pos := 0 }
        return buf
      buf := buf ++ chunk
  return .empty

/-! #### Text mode -/

/-- Length of the longest prefix of `b` not ending inside a UTF-8 sequence. -/
private def utf8CompleteLen (b : ByteArray) : Nat := Id.run do
  let n := b.size
  let mut i := n
  let mut k := 0
  while i > 0 && k < 4 do
    let c := b[i - 1]!
    if c &&& 0xC0 == 0x80 then
      i := i - 1
      k := k + 1
    else
      let need := if c < 0x80 then 1 else if c &&& 0xE0 == 0xC0 then 2
        else if c &&& 0xF0 == 0xE0 then 3 else if c &&& 0xF8 == 0xF0 then 4 else 1
      return if n - (i - 1) < need then i - 1 else n
  return n

/-- Read one chunk in text mode (CPython `textiowrapper_read_chunk`): advances the task by the
bytes read, decodes them, and returns false at end of file with nothing decoded. -/
private def readChunk (r : Reader) (sizeHint : Nat := 0) : IO Bool := do
  let st ← r.state.get
  let hint : Nat := if sizeHint > 0 then (pyMaxF st.ratio 1.0 * sizeHint.toFloat).toUInt64.toNat else 0
  let chunk ← readRaw r.stream (max 8192 hint)
  r.advance chunk.size
  let eof := chunk.isEmpty
  let st ← r.state.get
  let bytes := st.pendingBytes ++ chunk
  let cut := if eof then bytes.size else utf8CompleteLen bytes
  let text ← match String.fromUTF8? (bytes.extract 0 cut) with
    | some s => pure s
    | none => throw (IO.userError "UnicodeDecodeError: 'utf-8' codec can't decode the file")
  let mut chars := text.toList.toArray
  let mut pendingCR := st.pendingCR
  if r.translateNewlines then
    if pendingCR && (!chars.isEmpty || eof) then
      chars := #['\r'] ++ chars
      pendingCR := false
    if !eof && chars.back? == some '\r' then
      chars := chars.pop
      pendingCR := true
    -- translate \r\n and \r to \n
    let mut out : Array Char := Array.mkEmpty chars.size
    let mut i := 0
    while i < chars.size do
      let c := chars[i]!
      if c == '\r' then
        out := out.push '\n'
        if i + 1 < chars.size && chars[i + 1]! == '\n' then i := i + 1
      else out := out.push c
      i := i + 1
    chars := out
  let nchars := chars.size
  let ratio := if nchars > 0 then chunk.size.toFloat / nchars.toFloat else 0.0
  -- the decoded characters replace the (exhausted) previous ones
  r.state.set { st with decoded := chars, dpos := 0, pendingBytes := bytes.extract cut bytes.size,
                        pendingCR, ratio }
  return nchars > 0 || !eof

/-- Take up to `n` decoded characters (all with `none`). -/
private def takeDecoded (r : Reader) (n : Option Nat) : IO String := do
  let st ← r.state.get
  let avail := st.decoded.size - st.dpos
  let k := match n with
    | some n => min n avail
    | none => avail
  let s := String.ofList (st.decoded.extract st.dpos (st.dpos + k)).toList
  r.state.set { st with dpos := st.dpos + k }
  return s

/-- A line in text mode (CPython `_textiowrapper_readline`). -/
private def textLine (r : Reader) : IO String := do
  let mut acc := ""
  repeat
    let st ← r.state.get
    if st.dpos ≥ st.decoded.size then
      if !(← r.readChunk) then return acc
    else
      let st ← r.state.get
      let mut nl : Option Nat := none
      for i in [st.dpos:st.decoded.size] do
        if st.decoded[i]! == '\n' then
          nl := some i
          break
      match nl with
      | some i =>
        let line := String.ofList (st.decoded.extract st.dpos (i + 1)).toList
        r.state.set { st with dpos := i + 1 }
        return acc ++ line
      | none =>
        acc := acc ++ (← r.takeDecoded none)
  return acc

/-! #### Public API -/

/-- Read up to `size` bytes, or everything with `none` (rich `_Reader.read`). In text mode,
`size` counts characters and the UTF-8 bytes of the text are returned. -/
def readBytes (r : Reader) (size : Option Nat := none) : IO ByteArray := do
  r.checkOpen
  if r.textMode then
    match size with
    | none =>
      let rest ← r.takeDecoded none
      let raw ← readAllRaw r.stream
      r.advance raw.size
      let st ← r.state.get
      let tail ← match String.fromUTF8? (st.pendingBytes ++ raw) with
        | some s => pure s
        | none => throw (IO.userError "UnicodeDecodeError: 'utf-8' codec can't decode the file")
      let tail := if st.pendingCR then "\r" ++ tail else tail
      let tail := if r.translateNewlines then (tail.replace "\r\n" "\n").replace "\r" "\n" else tail
      r.state.modify fun st => { st with pendingBytes := .empty, pendingCR := false }
      return (rest ++ tail).toUTF8
    | some n =>
      let mut result ← r.takeDecoded (some n)
      let mut remaining := n - result.length
      while remaining > 0 do
        if !(← r.readChunk remaining) then break
        let s ← r.takeDecoded (some remaining)
        result := result ++ s
        remaining := remaining - s.length
      return result.toUTF8
  else
    let block ← r.takeBytes size
    r.advance block.size
    return block

/-- Read text: up to `size` characters (text mode) or bytes (binary mode), everything with
`none`. -/
def read (r : Reader) (size : Option Nat := none) : IO String := do
  let b ← r.readBytes size
  match String.fromUTF8? b with
  | some s => return s
  | none => throw (IO.userError "UnicodeDecodeError: 'utf-8' codec can't decode the data")

/-- Read a line as bytes, including the line ending; empty at end of file (rich
`_Reader.readline`). -/
def readLineBytes (r : Reader) : IO ByteArray := do
  r.checkOpen
  if r.textMode then return (← r.textLine).toUTF8
  let line ← r.lineBytes
  r.advance line.size
  return line

/-- Read a line, including the line ending; empty at end of file. -/
def readLine (r : Reader) : IO String := do
  if r.textMode then
    r.checkOpen
    return ← r.textLine
  let b ← r.readLineBytes
  match String.fromUTF8? b with
  | some s => return s
  | none => throw (IO.userError "UnicodeDecodeError: 'utf-8' codec can't decode the line")

/-- Read lines until their total size reaches `hint` (all lines with `none`) (rich
`_Reader.readlines`). String results require valid UTF-8 even in binary mode; invalid data
raises a decoding error. Use `readBytes` or `readLineBytes` for arbitrary binary data. -/
def readLines (r : Reader) (hint : Option Nat := none) : IO (Array String) := do
  r.checkOpen
  let mut lines : Array String := #[]
  let mut total := 0
  if r.textMode then
    repeat
      let line ← r.textLine
      if line.isEmpty then break
      lines := lines.push line
      total := total + line.length
      if let some h := hint then
        if h > 0 && total ≥ h then break
    return lines
  let mut bytes := 0
  repeat
    let line ← r.lineBytes
    if line.isEmpty then break
    bytes := bytes + line.size
    let text ← match String.fromUTF8? line with
      | some s => pure s
      | none =>
        -- The failed line and any valid prefix have already been consumed.
        r.advance bytes
        throw (IO.userError "UnicodeDecodeError: 'utf-8' codec can't decode the line")
    lines := lines.push text
    total := total + line.size
    if let some h := hint then
      if h > 0 && total ≥ h then break
  r.advance bytes
  return lines

/-- Close the reader, and the underlying handle if the reader owns it (rich `_Reader.close`).
Lean streams have no explicit close: the handle is released when no longer referenced. -/
def close (r : Reader) : IO Unit := r.state.modify fun st => { st with closed := true }

/-- Is the reader closed? -/
def closed (r : Reader) : IO Bool := return (← r.state.get).closed

/-- Iterate over lines (rich `for line in reader`): each line advances the task. -/
instance [Monad m] [MonadLiftT IO m] : ForIn m Reader String where
  forIn r init f := do
    let mut b := init
    repeat
      let line ← (do
        if r.textMode then
          r.checkOpen
          r.textLine
        else
          r.checkOpen
          let l ← r.lineBytes
          if !l.isEmpty then r.advance l.size
          match String.fromUTF8? l with
          | some s => pure s
          | none => throw (IO.userError "UnicodeDecodeError: 'utf-8' codec can't decode the line") : IO String)
      if line.isEmpty then break
      match ← f line b with
      | .done b' => return b'
      | .yield b' => b := b'
    return b

/-- The reader as a stream (reads advance the progress; writing fails). -/
def toStream (r : Reader) : IO.FS.Stream where
  flush := pure ()
  read := fun n => r.readBytes (some n.toNat)
  write := fun _ => throw (IO.userError "UnsupportedOperation: write")
  getLine := r.readLine
  putStr := fun _ => throw (IO.userError "UnsupportedOperation: write")
  isTty := r.stream.isTty

end Reader

namespace Progress

/-- Track reading from a stream (rich `Progress.wrap_file`): returns a binary-mode `Reader`
advancing a task (new, or `taskId`) by the bytes read. `total` defaults to the total of
`taskId`. -/
def wrapFile (p : Progress) (file : IO.FS.Stream) (total : Option Nat := none) (taskId : Option TaskID := none)
    (description := "Reading...") : IO Reader := do
  let totalBytes : Option PyNum ← match total with
    | some t => pure (some (.int t))
    | none => match taskId with
      | some id => pure (← p.getTask id).total
      | none => pure none
  let some totalBytes := totalBytes
    | throw (IO.userError "ValueError: unable to get the total number of bytes, please specify 'total'")
  let taskId ← match taskId with
    | none => p.addTask description (total := some totalBytes)
    | some id => do
      p.update id (total := some totalBytes)
      pure id
  return { stream := file, progress := p, task := taskId, closeHandle := false, textMode := false,
           state := ← IO.mkRef {} }

/-- Open a file for reading with progress (rich `Progress.open`). `mode` is `"r"`/`"rt"`
(text) or `"rb"` (binary); `total` defaults to the file size. Only UTF-8 text is supported;
`newline := none` translates universal newlines, any other value reads lines as they are. -/
def openFile (p : Progress) (file : System.FilePath) (mode := "r") (buffering : Int := -1)
    (encoding : Option String := none) (errors : Option String := none) (newline : Option String := none)
    (total : Option Nat := none) (taskId : Option TaskID := none) (description := "Reading...") : IO Reader := do
  let _ := errors
  let sorted := String.ofList (mode.toList.mergeSort (· ≤ ·))
  if !(sorted == "br" || sorted == "rt" || sorted == "r") then
    throw (IO.userError s!"ValueError: invalid mode {PyRepr.pyStrRepr mode}")
  if (sorted == "rt" || sorted == "r") && buffering == 0 then
    throw (IO.userError "ValueError: can't have unbuffered text I/O")
  if let some enc := encoding then
    let e := (enc.toLower.replace "-" "").replace "_" ""
    if !(e == "utf8" || e == "u8" || e == "utf" || e == "cp65001") then
      throw (IO.userError s!"LookupError: unsupported encoding {enc} (only UTF-8 is supported)")
  let total ← match total with
    | some t => pure t
    | none => pure (← file.metadata).byteSize.toNat
  let taskId ← match taskId with
    | none => p.addTask description (total := some (.int total))
    | some id => do
      p.update id (total := some (.int total))
      pure id
  let h ← IO.FS.Handle.mk file .read
  return { stream := IO.FS.Stream.ofHandle h, progress := p, task := taskId, closeHandle := true,
           textMode := mode == "r" || mode == "rt", translateNewlines := newline.isNone, mode,
           name := file.toString, state := ← IO.mkRef {} }

end Progress

/-- The columns used by `wrapFile` and `openFile`. -/
private def readingColumns (description : String) (style completeStyle finishedStyle pulseStyle : StyleLike) :
    Array ProgressColumn :=
  (if description.isEmpty then #[] else #[TextColumn.new "[progress.description]{task.description}"]) ++
  #[BarColumn.new (style := style) (completeStyle := completeStyle) (finishedStyle := finishedStyle)
      (pulseStyle := pulseStyle),
    DownloadColumn.new, TimeRemainingColumn.new]

/-- Read from a stream with a progress display (rich `rich.progress.wrap_file`): `act` gets a
binary `Reader`; the display is shown while it runs. -/
def wrapFile (file : IO.FS.Stream) (total : Nat) (act : Reader → IO α) (description := "Reading...")
    (autoRefresh := true) (console : Option Console := none) (transient := false)
    (getTime : Option (IO Float) := none) (refreshPerSecond : Float := 10)
    (style : StyleLike := "bar.back") (completeStyle : StyleLike := "bar.complete")
    (finishedStyle : StyleLike := "bar.finished") (pulseStyle : StyleLike := "bar.pulse")
    (disable := false) : IO α := do
  let progress ← Progress.new (readingColumns description style completeStyle finishedStyle pulseStyle)
    (console := console) (autoRefresh := autoRefresh) (transient := transient) (getTime := getTime)
    (refreshPerSecond := if refreshPerSecond == 0 then 10 else refreshPerSecond) (disable := disable)
  let reader ← progress.wrapFile file (some total) (description := description)
  progress.start
  try act reader finally
    progress.stop
    reader.close

/-- Read a file with a progress display (rich `rich.progress.open`): `act` gets a `Reader` (text
mode for `"r"`/`"rt"`, binary for `"rb"`); the display is shown while it runs. -/
def openFile (file : System.FilePath) (act : Reader → IO α) (mode := "r") (buffering : Int := -1)
    (encoding : Option String := none) (errors : Option String := none) (newline : Option String := none)
    (total : Option Nat := none) (description := "Reading...") (autoRefresh := true)
    (console : Option Console := none) (transient := false) (getTime : Option (IO Float) := none)
    (refreshPerSecond : Float := 10) (style : StyleLike := "bar.back")
    (completeStyle : StyleLike := "bar.complete") (finishedStyle : StyleLike := "bar.finished")
    (pulseStyle : StyleLike := "bar.pulse") (disable := false) : IO α := do
  let progress ← Progress.new (readingColumns description style completeStyle finishedStyle pulseStyle)
    (console := console) (autoRefresh := autoRefresh) (transient := transient) (getTime := getTime)
    (refreshPerSecond := if refreshPerSecond == 0 then 10 else refreshPerSecond) (disable := disable)
  let reader ← progress.openFile file mode buffering encoding errors newline total (description := description)
  progress.start
  try act reader finally
    progress.stop
    reader.close

end Rich
