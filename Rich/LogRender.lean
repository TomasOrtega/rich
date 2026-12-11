import Rich.Table
import Rich.Containers
import Rich.DateTime

/-!
# Log rendering (rich `_log_render.py`)

`LogRender` lays out a log line as rich's `Console.log` and `RichHandler` do: a grid of
time, level, message and path columns.

```lean
let lr : LogRender := { showLevel := true }
let (table, lr) := lr.renderAt console #["Server started"] (logTime := dt) (level := "INFO")
  (path := some "main.lean") (lineNo := some 12)
console.print table
```

Differences from Python:

* rich's `LogRender` is a callable object that remembers the last time shown (to omit
  repeated times). Here the state is functional: `renderAt`/`call` return the updated
  `LogRender` along with the table.
* The time is passed explicitly: `renderAt` takes a `DateTime`; `call` takes an
  `Option DateTime` and uses the local time (`DateTime.now`) for `none` (rich uses
  `console.get_datetime()`).
-/

namespace Rich

/-- How to show the log time (rich `Union[str, FormatTimeCallable]`): a `strftime` format or a
function. -/
inductive LogTimeFormat where
  | format (fmt : String)
  | callable (f : DateTime → Text)

instance : Coe String LogTimeFormat := ⟨.format⟩
instance : Inhabited LogTimeFormat := ⟨.format "[%x %X]"⟩

namespace LogTimeFormat
/-- Python truthiness: an empty format string is falsy. -/
def isEmpty : LogTimeFormat → Bool
  | .format s => s.isEmpty
  | .callable _ => false
end LogTimeFormat

/-- Renders log lines (rich `LogRender`). -/
structure LogRender where
  showTime : Bool := true
  showLevel : Bool := false
  showPath : Bool := true
  timeFormat : LogTimeFormat := .format "[%x %X]"
  omitRepeatedTimes : Bool := true
  levelWidth : Option Nat := some 8
  /-- The last time shown (rich `_last_time`). -/
  lastTime : Option Text := none
  deriving Inhabited

namespace LogRender

/-- rich `Text.__eq__`: same plain text and spans. -/
private def textEq (a b : Text) : Bool := a.plain == b.plain && a.spans == b.spans

/-- Lay out a log line (rich `LogRender.__call__`) at a given time. Returns the table and the
updated renderer (which remembers the time shown). -/
def renderAt (lr : LogRender) (c : Console) (renderables : Array Renderable) (logTime : DateTime)
    (timeFormat : Option LogTimeFormat := none) (level : TextType := "") (path : Option String := none)
    (lineNo : Option Nat := none) (linkPath : Option String := none) : Table × LogRender := Id.run do
  let _ := c
  let mut output := { Table.grid (padding := ((0, 1) : Nat × Nat)) with expand := true }
  if lr.showTime then output := output.addColumn (style := "log.time")
  if lr.showLevel then output := output.addColumn (style := "log.level") (width := lr.levelWidth)
  output := output.addColumn (ratio := some 1) (style := "log.message") (overflow := .fold)
  let path := path.filter (!·.isEmpty)
  if lr.showPath && path.isSome then output := output.addColumn (style := "log.path")
  let mut row : Array Renderable := #[]
  let mut lr := lr
  if lr.showTime then
    let fmt := match timeFormat with
      | some f => if f.isEmpty then lr.timeFormat else f
      | none => lr.timeFormat
    let display := match fmt with
      | .callable f => f logTime
      | .format s => Text.new (logTime.strftime s)
    let same := match lr.lastTime with
      | some t => textEq display t
      | none => false
    if same && lr.omitRepeatedTimes then
      row := row.push (.text (Text.new ("".pushn ' ' display.length)))
    else
      row := row.push (.text display)
      lr := { lr with lastTime := some display }
  if lr.showLevel then
    row := row.push (match level with | .str s => .str s | .text t => .text t)
  row := row.push (Renderables.toRenderable ⟨renderables⟩)
  if lr.showPath then
    if let some p := path then
      let link := linkPath.filter (!·.isEmpty)
      let mut pathText := Text.new ""
      pathText := pathText.appendStr p (match link with | some l => .name s!"link file://{l}" | none => .none)
      if let some n := lineNo then
        if n != 0 then
          pathText := pathText.appendStr ":"
          pathText := pathText.appendStr (toString n)
            (match link with | some l => .name s!"link file://{l}#{n}" | none => .none)
      row := row.push (.text pathText)
  output := output.addRow (row.toList.map fun r => some (Cell.mk r none))
  return (output, lr)

/-- rich `LogRender.__call__`: `renderAt` with the local time if `logTime` is `none`. -/
def call (lr : LogRender) (c : Console) (renderables : Array Renderable) (logTime : Option DateTime := none)
    (timeFormat : Option LogTimeFormat := none) (level : TextType := "") (path : Option String := none)
    (lineNo : Option Nat := none) (linkPath : Option String := none) : IO (Table × LogRender) := do
  let t ← match logTime with
    | some t => pure t
    | none => c.getDatetime
  return lr.renderAt c renderables t timeFormat level path lineNo linkPath

end LogRender
end Rich
