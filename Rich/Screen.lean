import Rich.Console

/-!
# Screen

A renderable that fills the whole terminal, for use with the alternate screen
(rich `screen.py`), plus `Console.screen` / `Console.withScreen` (rich `Console.screen`,
`ScreenContext`).

```lean
console.withScreen fun screen => do
  screen.update [.str "[bold]Hello[/bold] from the alternate screen"]
  IO.sleep 1000
```
-/

namespace Rich

/-- Fills the terminal with renderables (rich `Screen`). -/
structure Screen where
  renderable : Renderable := Group.toRenderable ⟨#[], true⟩
  style : Option StyleLike := none
  /-- Use `\n\r` line endings (for terminals in application mode). -/
  applicationMode : Bool := false
  deriving Inhabited

namespace Screen

/-- A screen showing renderables one after another (rich `Screen(*renderables, …)`). -/
def new (renderables : List Renderable := []) (style : Option StyleLike := none) (applicationMode := false) : Screen :=
  { renderable := Group.toRenderable (Group.new renderables), style, applicationMode }

def render (s : Screen) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let width := o.size.width
  let height := o.size.height
  let style : Option Style := match s.style with
    | some st => if st.isEmpty then none else some (c.getStyle st)
    | none => none
  let renderOptions := o.update (width := some width) (height := some (some height))
  let lines := c.renderLines s.renderable (some renderOptions) (style := style) (pad := true)
  let lines := Segment.setShape lines width (some height) (style := style)
  let newLine := if s.applicationMode then Segment.plain "\n\r" else Segment.line
  let mut out : Array Segment := #[]
  for (last, line) in loopLast lines do
    out := out ++ line
    if !last then out := out.push newLine
  return out

def toRenderable (s : Screen) : Renderable := .custom { render := s.render }
instance : ToRenderable Screen := ⟨toRenderable⟩
instance : Coe Screen Renderable := ⟨toRenderable⟩

end Screen

/-- Enables the alternate screen while in use (rich `ScreenContext`). Create it with
`Console.screen`; `enter`/`exit` switch the alternate screen on and off. -/
structure ScreenContext where
  console : Console
  hideCursor : Bool
  screen : IO.Ref Screen
  changed : IO.Ref Bool

namespace ScreenContext

/-- Replace the screen contents and/or style, then redraw (rich `ScreenContext.update`). -/
def update (sc : ScreenContext) (renderables : List Renderable := []) (style : Option StyleLike := none) : IO Unit := do
  match renderables with
  | [] => pure ()
  | [r] => sc.screen.modify ({ · with renderable := r })
  | rs => sc.screen.modify ({ · with renderable := Group.toRenderable (Group.new rs) })
  if let some st := style then sc.screen.modify ({ · with style := some st })
  sc.console.print (← sc.screen.get) (end_ := "")

/-- Enable the alternate screen, hiding the cursor if requested (rich `__enter__`). -/
def enter (sc : ScreenContext) : IO Unit := do
  let changed ← sc.console.setAltScreen true
  sc.changed.set changed
  if changed && sc.hideCursor then
    let _ ← sc.console.showCursor false

/-- Leave the alternate screen (rich `__exit__`). -/
def exit (sc : ScreenContext) : IO Unit := do
  if ← sc.changed.get then
    let _ ← sc.console.setAltScreen false
    if sc.hideCursor then
      let _ ← sc.console.showCursor true

end ScreenContext

namespace Console

/-- A context for the alternate screen (rich `Console.screen`); call `enter`/`exit`, or use
`withScreen`. -/
def screen (c : Console) (hideCursor := true) (style : Option StyleLike := none) : IO ScreenContext := do
  let st : StyleLike := style.getD ""
  return { console := c, hideCursor, screen := ← IO.mkRef (Screen.new (style := some st)),
           changed := ← IO.mkRef false }

/-- Run an action on the alternate screen (rich `with console.screen(...) as screen:`). -/
def withScreen (c : Console) (act : ScreenContext → IO α) (hideCursor := true) (style : Option StyleLike := none) :
    IO α := do
  let sc ← c.screen hideCursor style
  sc.enter
  try act sc finally sc.exit

end Console
end Rich
