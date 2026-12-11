import Std.Sync.RecursiveMutex
import Rich.LiveRender
import Rich.Screen
import Rich.FileProxy

/-!
# Live

A display that updates in place: the renderable is redrawn at the bottom of the terminal, and
anything printed meanwhile appears above it (rich `live.py`).

```lean
def main : IO Unit := do
  let console ← Rich.Console.new
  let live ← Live.new (some "Starting…") (console := some console)
  live.withLive fun live => do
    for i in [0:10] do
      IO.sleep 200
      live.update s!"Step {i}"          -- the refresh thread redraws 4×/second
      if i == 5 then console.print "printed above the live display"
      IO.println "stdout is redirected above the display too"
```

With `autoRefresh := false`, call `live.refresh` (or `live.update r (refresh := true)`)
yourself. `Live.withLive` starts the display (refreshing at once if a renderable was given) and
always stops it.

## Differences from Python

* **Mutable state**: a `Live` holds `IO.Ref`s; `Live.new` returns it in `IO`.
* **Content** is a `LiveContent` (a `Renderable` coerces to it). `LiveContent.dynamic act`
  runs `act` at every render, which is how a `Spinner` (see `Status`) advances with the clock:
  Python renderables can change state when rendered, Lean renderables are pure.
  `getRenderable` (rich `get_renderable`) is called at each refresh, as in rich.
* **Refresh thread**: a dedicated task (`IO.asTask (prio := .dedicated)`) sleeping in short
  slices and checking a cancel flag; `stop` sets the flag (like rich, it does not join). A
  recursive mutex plays the role of rich's `RLock`.
* **Nested lives**: rich keeps a per-console stack of `Live` objects; the core console only has
  a counter (`Console.setLive`), so this module keeps the stack in a global registry keyed by
  the console's state reference (and still updates the core counter). Nesting is recomputed
  on every start, so a display previously used as a child can later be reused as the root.
* **Render hook**: the core hook receives rendered segments rather than renderables, so the
  live display is rendered with the console's default options rather than the options of the
  `print` call that triggered it (only differs for prints with `width`, `justify`, … set).
* **stdout/stderr redirection** uses `IO.setStdout`/`IO.setStderr` with a `FileProxy`; these
  are per-thread in Lean, so only output from the thread that called `start` is redirected.
* Jupyter is not supported (`Console.isJupyter` is always false).
-/

namespace Rich

/-- A live display (rich `Live`). Create with `Live.new`. -/
structure Live where
  id : Nat
  console : Console
  screen : Bool
  autoRefresh : Bool
  refreshPerSecond : Float
  transient : Bool
  redirectStdout : Bool
  redirectStderr : Bool
  getRenderableFn : Option (IO Renderable)
  renderableRef : IO.Ref (Option LiveContent)
  verticalOverflowRef : IO.Ref VerticalOverflowMethod
  liveRenderRef : IO.Ref LiveRender
  startedRef : IO.Ref Bool
  nestedRef : IO.Ref Bool
  altScreenRef : IO.Ref Bool
  restoreStdoutRef : IO.Ref (Option IO.FS.Stream)
  restoreStderrRef : IO.Ref (Option IO.FS.Stream)
  /-- Cancel flag of the running refresh thread, if any. -/
  refreshCancelRef : IO.Ref (Option (IO.Ref Bool))
  lock : Std.BaseRecursiveMutex

namespace Live

/-! ### Per-console stack of live displays (rich `Console._live_stack`) -/

private unsafe def consoleKeyImpl (c : Console) : USize := ptrAddrUnsafe c.state
/-- Identity of a console (its state reference), shared by all copies of the `Console` value. -/
@[implemented_by consoleKeyImpl] private opaque consoleKey (c : Console) : USize

initialize liveStackRegistry : IO.Ref (Array (USize × Live)) ← IO.mkRef #[]
initialize liveIdCounter : IO.Ref Nat ← IO.mkRef 0

/-- The live displays active on a console, oldest first (rich `console._live_stack`). -/
def liveStack (c : Console) : IO (Array Live) := do
  let k := consoleKey c
  return (← liveStackRegistry.get).filterMap fun (k', l) => if k' == k then some l else none

/-- Register a live display; true if it is the only one on its console (rich `set_live`). -/
def setLive (l : Live) : IO Bool := do
  liveStackRegistry.modify (·.push (consoleKey l.console, l))
  let _ ← l.console.setLive
  return (← liveStack l.console).size == 1

/-- Remove the most recent live display of a console (rich `clear_live`). -/
def clearLive (c : Console) : IO Unit := do
  let k := consoleKey c
  liveStackRegistry.modify fun st => Id.run do
    let mut idx : Option Nat := none
    for h : i in [0:st.size] do
      if st[i].1 == k then idx := some i
    match idx with
    | some i => st.eraseIdx! i
    | none => st
  c.clearLive

/-! ### Construction and state -/

private def withLock (l : Live) (act : IO α) : IO α := do
  l.lock.lock
  try act finally l.lock.unlock

/-- The content to show (rich `get_renderable`): `getRenderable` if given, else the current
renderable, else `""`. -/
def getRenderable (l : Live) : IO LiveContent := do
  match l.getRenderableFn with
  | some f => return .static (LiveContent.orEmptyRenderable (← f))
  | none => match ← l.renderableRef.get with
    | some c => return c.orEmpty
    | none => return .static (.str "")

/-- Create a live display (rich `Live(...)`). `console` defaults to the global console. -/
def new (renderable : Option LiveContent := none) (console : Option Console := none) (screen := false)
    (autoRefresh := true) (refreshPerSecond : Float := 4) (transient := false) (redirectStdout := true)
    (redirectStderr := true) (verticalOverflow : VerticalOverflowMethod := .ellipsis)
    (getRenderable : Option (IO Renderable) := none) : IO Live := do
  if !(refreshPerSecond > 0) then throw (IO.userError "refresh_per_second must be > 0")
  let console ← match console with
    | some c => pure c
    | none => getConsole
  let id ← liveIdCounter.modifyGet fun n => (n, n + 1)
  let l : Live := {
    id, console, screen, autoRefresh, refreshPerSecond, transient := if screen then true else transient,
    redirectStdout, redirectStderr, getRenderableFn := getRenderable,
    renderableRef := ← IO.mkRef renderable, verticalOverflowRef := ← IO.mkRef verticalOverflow,
    liveRenderRef := ← IO.mkRef (LiveRender.new (.static (.str "")) (verticalOverflow := verticalOverflow)),
    startedRef := ← IO.mkRef false, nestedRef := ← IO.mkRef false, altScreenRef := ← IO.mkRef false,
    restoreStdoutRef := ← IO.mkRef none, restoreStderrRef := ← IO.mkRef none,
    refreshCancelRef := ← IO.mkRef none, lock := ← Std.BaseRecursiveMutex.new }
  let content ← l.getRenderable
  l.liveRenderRef.modify (·.setRenderable content)
  return l

def isStarted (l : Live) : IO Bool := l.startedRef.get

/-- The vertical overflow method (rich `vertical_overflow`). -/
def verticalOverflow (l : Live) : IO VerticalOverflowMethod := l.verticalOverflowRef.get
def setVerticalOverflow (l : Live) (v : VerticalOverflowMethod) : IO Unit := l.verticalOverflowRef.set v

/-- The current `LiveRender` (rich `_live_render`). -/
def liveRender (l : Live) : IO LiveRender := l.liveRenderRef.get

/-- What the display shows (rich `Live.renderable`): for the outermost live display of a
console, the contents of all its nested displays one after another; wrapped in a `Screen` on
the alternate screen. -/
def renderable (l : Live) : IO LiveContent := do
  let stack ← liveStack l.console
  let content ← match stack[0]? with
    | some root =>
      if root.id == l.id then pure (LiveContent.group (← stack.mapM (·.getRenderable)))
      else l.getRenderable
    | none => l.getRenderable
  if ← l.altScreenRef.get then
    return content.map fun r => Screen.toRenderable (Screen.new [r])
  return content

/-! ### Rendering -/

private def controlSegments (ctl : Control) : Array Segment :=
  if ctl.segment.text.isEmpty then #[] else #[ctl.segment]

/-- The render hook (rich `process_renderables`): moves the cursor back over the previous
display before the printed output, and draws the display after it, rendered with the
print's options (so a print's `style`/`justify` also apply to the display, as in rich). -/
def processRenderables (l : Live) (o : ConsoleOptions) (groups : Array (Array Segment)) :
    IO (Array (Array Segment)) := do
  let vo ← l.verticalOverflowRef.get
  l.liveRenderRef.modify ({ · with verticalOverflow := vo })
  let c ← l.console.refresh
  if c.isInteractive then
    l.withLock do
      let lr ← l.liveRenderRef.get
      let reset := if ← l.altScreenRef.get then Control.home else lr.positionCursor
      let (liveSegs, lr) ← lr.render c o
      l.liveRenderRef.set lr
      return #[controlSegments reset] ++ groups ++ #[liveSegs]
  else if !(← l.startedRef.get) && !l.transient then
    let (liveSegs, lr) ← (← l.liveRenderRef.get).render c o
    l.liveRenderRef.set lr
    return groups ++ #[liveSegs]
  else return groups

/-- Redraw the display (rich `Live.refresh`). A nested display refreshes the outermost one. -/
partial def refresh (l : Live) : IO Unit := l.withLock do
  let content ← l.renderable
  l.liveRenderRef.modify (·.setRenderable content)
  if ← l.nestedRef.get then
    if let some root := (← liveStack l.console)[0]? then root.refresh
    return
  let c := l.console
  if c.isTerminal && !c.isDumbTerminal then
    c.withBuffer (c.print (Control.new #[]))
  else if !(← l.startedRef.get) && !l.transient then
    c.withBuffer (c.print (Control.new #[]))

/-- Replace the renderable (rich `Live.update`). Strings are converted with the console's
markup settings now, as rich does. -/
def update (l : Live) (renderable : LiveContent) (refresh := false) : IO Unit := do
  let r : LiveContent := match renderable with
    | .static (.str s) => .static (.text (l.console.renderStr s))
    | other => other
  l.withLock do
    l.renderableRef.set (some r)
    if refresh then l.refresh

/-- Show content produced by `get` at every render (see `LiveContent.dynamic`). -/
def updateDynamic (l : Live) (get : IO Renderable) (refresh := false) : IO Unit :=
  l.update (.dynamic get) refresh

/-! ### stdout / stderr redirection -/

initialize stdoutProxyActive : IO.Ref Bool ← IO.mkRef false
initialize stderrProxyActive : IO.Ref Bool ← IO.mkRef false

private def enableRedirectIO (l : Live) : IO Unit := do
  if l.console.isTerminal || l.console.isJupyter then
    if l.redirectStdout && !(← stdoutProxyActive.get) then
      let old ← IO.getStdout
      let proxy ← FileProxy.new l.console old
      let _ ← IO.setStdout proxy.toStream
      l.restoreStdoutRef.set (some old)
      stdoutProxyActive.set true
    if l.redirectStderr && !(← stderrProxyActive.get) then
      let old ← IO.getStderr
      let proxy ← FileProxy.new l.console old
      let _ ← IO.setStderr proxy.toStream
      l.restoreStderrRef.set (some old)
      stderrProxyActive.set true

private def disableRedirectIO (l : Live) : IO Unit := do
  if let some old := ← l.restoreStdoutRef.get then
    let _ ← IO.setStdout old
    l.restoreStdoutRef.set none
    stdoutProxyActive.set false
  if let some old := ← l.restoreStderrRef.get then
    let _ ← IO.setStderr old
    l.restoreStderrRef.set none
    stderrProxyActive.set false

/-! ### Start / stop -/

private def startRefreshThread (l : Live) : IO Unit := do
  let cancel ← IO.mkRef false
  l.refreshCancelRef.set (some cancel)
  let intervalNs : Nat := (1.0e9 / l.refreshPerSecond).toUInt64.toNat
  let _ ← IO.asTask (prio := .dedicated) do
    let mut done := false
    while !done do
      -- wait one interval, checking the cancel flag every 10ms (rich `Event.wait(timeout)`)
      let deadline := (← IO.monoNanosNow) + intervalNs
      while !(← cancel.get) && (← IO.monoNanosNow) < deadline do
        let remainingMs := (deadline - (← IO.monoNanosNow)) / 1000000
        IO.sleep (UInt32.ofNat (max 1 (min 10 remainingMs)))
      if ← cancel.get then
        done := true
      else
        l.withLock do
          if !(← cancel.get) then
            try l.refresh catch _ => cancel.set true
  return

/-- Stop the display (rich `Live.stop`): a final refresh, then the cursor is shown again and a
transient display is erased. Does nothing if not started. -/
def stop (l : Live) : IO Unit := l.withLock do
  if !(← l.startedRef.get) then return
  l.startedRef.set false
  clearLive l.console
  let c := l.console
  if ← l.nestedRef.get then
    if !l.transient then c.print (← (← l.renderable).resolve)
    return
  if l.autoRefresh then
    if let some cancel := ← l.refreshCancelRef.get then
      cancel.set true
      l.refreshCancelRef.set none
  l.verticalOverflowRef.set .visible
  c.withBuffer do
    let altScreen ← l.altScreenRef.get
    try
      if !altScreen && !c.isJupyter then l.refresh
    finally
      disableRedirectIO l
      c.popRenderHook
      if !altScreen && c.isTerminal && (← l.liveRenderRef.get).lastRenderHeight > 0 then c.line
      let _ ← c.showCursor true
      if altScreen then
        let _ ← c.setAltScreen false
      if l.transient && !altScreen then c.control [(← l.liveRenderRef.get).restoreCursor]

/-- Start the display (rich `Live.start`), optionally refreshing at once. Does nothing if
already started. A display started while another is active on the same console is nested: it
is shown below the outer one. -/
def start (l : Live) (refresh := false) : IO Unit := l.withLock do
  if ← l.startedRef.get then return
  l.startedRef.set true
  let isRoot ← l.setLive
  l.nestedRef.set (!isRoot)
  if !isRoot then return
  if l.screen then l.altScreenRef.set (← l.console.setAltScreen true)
  let _ ← l.console.showCursor false
  enableRedirectIO l
  l.console.pushRenderHook l.processRenderables
  if refresh then
    try l.refresh catch e =>
      l.stop
      throw e
  if l.autoRefresh then startRefreshThread l

/-- Run an action with the display started (rich `with Live(...) as live:`); refreshes at once
if a renderable was given, and always stops the display. -/
def withLive (l : Live) (act : Live → IO α) : IO α := do
  l.start (refresh := (← l.renderableRef.get).isSome)
  try act l finally l.stop

end Live
end Rich
