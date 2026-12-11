import Rich.Spinner
import Rich.Live

/-!
# Status

A spinner with a status message, shown in a transient live display (rich `status.py`), plus
`Console.status` and `Console.withStatus`.

```lean
console.withStatus "Working..." fun status => do
  IO.sleep 1000
  status.update (status := some "Almost done...") (spinner := some "arc")
  IO.sleep 1000
```

The spinner is rendered at the console's clock (`Console.getTime`) each time the display is
drawn, as in rich. `autoRefresh := false` (a Lean extension, equivalent to setting
`status._live.auto_refresh = False` in Python) disables the refresh thread so the display is
only redrawn by explicit `refresh` calls, which makes output deterministic for tests.
-/

namespace Rich

/-- A status display (rich `Status`). -/
structure Status where
  statusRef : IO.Ref Renderable
  spinnerStyleRef : IO.Ref StyleLike
  speedRef : IO.Ref Float
  spinnerRef : IO.Ref Spinner
  /-- The live display (rich `_live`). -/
  live : Live

namespace Status

private def liftExcept (e : Except String α) : IO α :=
  match e with
  | .ok a => pure a
  | .error msg => throw (IO.userError msg)

/-- Content that renders the spinner at the console time, recording its state. -/
private def spinnerContent (c : Console) (spinner : IO.Ref Spinner) : LiveContent :=
  .dynamic do
    let t ← c.getTime
    spinner.modifyGet fun s => s.render t

/-- Create a status display, not yet started (rich `Status(...)`). Fails for an unknown
spinner name. -/
def new (status : Renderable) (console : Option Console := none) (spinner := "dots")
    (spinnerStyle : StyleLike := "status.spinner") (speed : Float := 1.0) (refreshPerSecond : Float := 12.5)
    (autoRefresh := true) : IO Status := do
  let sp ← liftExcept (Spinner.new? spinner status (some spinnerStyle) speed)
  let spinnerRef ← IO.mkRef sp
  let c ← match console with
    | some c => pure c
    | none => getConsole
  let live ← Live.new (some (spinnerContent c spinnerRef)) (console := some c)
    (refreshPerSecond := refreshPerSecond) (transient := true) (autoRefresh := autoRefresh)
  return { statusRef := ← IO.mkRef status, spinnerStyleRef := ← IO.mkRef spinnerStyle,
           speedRef := ← IO.mkRef speed, spinnerRef, live }

/-- The current spinner (rich `Status.renderable`). -/
def renderable (s : Status) : IO Spinner := s.spinnerRef.get

/-- The console (rich `Status.console`). -/
def console (s : Status) : Console := s.live.console

/-- Change the status text, spinner, spinner style or speed (rich `Status.update`). A new
spinner name replaces the spinner and refreshes the display. -/
def update (s : Status) (status : Option Renderable := none) (spinner : Option String := none)
    (spinnerStyle : Option StyleLike := none) (speed : Option Float := none) : IO Unit := do
  if let some st := status then s.statusRef.set st
  if let some st := spinnerStyle then s.spinnerStyleRef.set st
  if let some sp := speed then s.speedRef.set sp
  match spinner with
  | some name =>
    let sp ← liftExcept (Spinner.new? name (← s.statusRef.get) (some (← s.spinnerStyleRef.get)) (← s.speedRef.get))
    s.spinnerRef.set sp
    s.live.update (spinnerContent s.live.console s.spinnerRef) (refresh := true)
  | none =>
    let text ← s.statusRef.get
    let style ← s.spinnerStyleRef.get
    let speed ← s.speedRef.get
    s.spinnerRef.modify (·.update (text := text) (style := some style) (speed := some speed))

/-- Redraw the display now. -/
def refresh (s : Status) : IO Unit := s.live.refresh

/-- Start showing the status (rich `Status.start`). -/
def start (s : Status) : IO Unit := s.live.start

/-- Stop and erase the status (rich `Status.stop`). -/
def stop (s : Status) : IO Unit := s.live.stop

/-- Run an action with the status shown (rich `with Status(...) as status:`). -/
def withStatus (s : Status) (act : Status → IO α) : IO α := do
  s.start
  try act s finally s.stop

/-- The spinner rendered at the console time, recording its state, as printing a status does
in rich (`console.print(status)` renders `Status.__rich__()`, the spinner). -/
def toRenderable (s : Status) : IO Renderable := do
  let t ← s.console.getTime
  s.spinnerRef.modifyGet fun sp => sp.render t

end Status

namespace Console

/-- A status display on this console, not yet started (rich `Console.status`). -/
def status (c : Console) (status : Renderable) (spinner := "dots") (spinnerStyle : StyleLike := "status.spinner")
    (speed : Float := 1.0) (refreshPerSecond : Float := 12.5) : IO Status :=
  Status.new status (some c) spinner spinnerStyle speed refreshPerSecond

/-- Run an action while showing a status and spinner (rich `with console.status(...):`). -/
def withStatus (c : Console) (status : Renderable) (act : Status → IO α) (spinner := "dots")
    (spinnerStyle : StyleLike := "status.spinner") (speed : Float := 1.0) (refreshPerSecond : Float := 12.5) :
    IO α := do
  (← c.status status spinner spinnerStyle speed refreshPerSecond).withStatus act

end Console
end Rich
