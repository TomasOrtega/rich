import Rich.LogRender
import Rich.Scope

/-!
# `Console.log`

rich's `Console.log`: print with a time column (`console.get_datetime`, omitting repeated
times) and the caller's file and line on the right.

Lean has no caller frames, so the location is passed explicitly with `file` (a path; the
column shows its last component and links to its absolute path, as rich does) and `lineNo`,
and `logLocals` takes the variables to show instead of reading the caller's locals.
-/

namespace Rich.Console

/-- rich `Console.log(*objects, …)`. -/
def logAll (c : Console) (objects : Array Renderable) (sep := " ") (end_ := "\n")
    (style : Option StyleLike := none) (justify : Option JustifyMethod := none)
    (emoji markup highlight : Option Bool := none)
    (logLocals : Option (Array (String × PyValue)) := none)
    (file : Option String := none) (lineNo : Option Nat := none) : IO Unit := do
  let c ← c.refresh
  let objects := if objects.isEmpty then #[NewLine.toRenderable {}] else objects
  let mut renderables ← match c.collectRenderables objects sep end_ justify emoji markup highlight with
    | .ok r => pure r
    | .error e => throw (IO.userError s!"MarkupError: {e}")
  if let some st := style then
    renderables := renderables.map fun r => Styled.toRenderable ⟨r, st⟩
  if let some locals := logLocals then
    renderables := renderables.push
      (renderScope (locals.filter fun (k, _) => !k.startsWith "__") (title := some (.str "[i]locals")))
  let cwd ← IO.currentDir
  let (path, linkPath) : Option String × Option String := match file with
    | none => (none, none)
    | some f =>
      let name := (f.splitOn "/").getLast!
      if f.startsWith "<" then (some name, none)
      else (some name, some (if f.startsWith "/" then f else (cwd / f).toString))
  let lastTime := (← c.state.get).logLastTime
  let lr : LogRender := {}
  let lr := { lr with showTime := c.logTime }
  let lr := { lr with showPath := c.logPath }
  let lr := { lr with timeFormat := LogTimeFormat.format c.logTimeFormat }
  let lr := { lr with lastTime := lastTime }
  let (table, lr) := lr.renderAt c renderables (← c.getDatetime) (path := path) (lineNo := lineNo)
    (linkPath := linkPath)
  c.state.modify fun s => { s with logLastTime := lr.lastTime }
  let o := c.options
  let mut groups := #[c.render table (some o)]
  for hook in (← c.state.get).renderHooks do
    groups ← hook o groups
  c.writeSegments (Segment.splitAndCropLines groups.flatten c.width (pad := false)).flatten

/-- rich `Console.log` with one object. -/
def log [ToRenderable α] (c : Console) (obj : α) (style : Option StyleLike := none)
    (justify : Option JustifyMethod := none) (emoji markup highlight : Option Bool := none)
    (logLocals : Option (Array (String × PyValue)) := none)
    (file : Option String := none) (lineNo : Option Nat := none) : IO Unit :=
  c.logAll #[ToRenderable.toRenderable obj] (style := style) (justify := justify) (emoji := emoji)
    (markup := markup) (highlight := highlight) (logLocals := logLocals) (file := file) (lineNo := lineNo)

end Rich.Console
