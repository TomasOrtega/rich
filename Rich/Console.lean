import Rich.Containers
import Rich.Terminal

/-!
# Console

Creating a console, printing, buffering, recording and capturing output
(rich `console.py`).

```lean
def main : IO Unit := do
  let console ← Rich.Console.new
  console.print "Hello, [bold magenta]World[/bold magenta]!"
```
-/

namespace Rich
namespace Console

/-- Look up an environment variable, honoring the console's `environ` override. -/
def getEnv (c : Console) (name : String) : IO (Option String) :=
  match c.environ with
  | some env => return (env.find? (·.1 == name)).map (·.2)
  | none => IO.getEnv name

private def envLookup (environ : Option (List (String × String))) (name : String) : IO (Option String) :=
  match environ with
  | some env => return (env.find? (·.1 == name)).map (·.2)
  | none => IO.getEnv name

private def digits? (s : Option String) : Option Nat :=
  match s with
  | some v => if !v.isEmpty && v.all Char.isDigit then v.toNat? else none
  | none => none

/-- The current size of the console (rich `Console.size`). -/
def getSize (c : Console) : IO ConsoleDimensions := do
  let legacy := if c.legacyWindows then 1 else 0
  if let (some w, some h) := (c.widthOverride, c.heightOverride) then
    return ⟨w - legacy, h⟩
  if c.isDumbTerminal then return ⟨80, 25⟩
  let mut width : Option Nat := none
  let mut height : Option Nat := none
  for fd in [0, 1, 2] do
    if let some (w, h) ← Terminal.size? fd.toUInt32 then
      width := some w
      height := some h
      break
  if let some w := digits? (← c.getEnv "COLUMNS") then width := some w
  if let some h := digits? (← c.getEnv "LINES") then height := some h
  let w := match width with | some 0 | none => 80 | some w => w
  let h := match height with | some 0 | none => 25 | some h => h
  return ⟨c.widthOverride.getD (w - legacy), c.heightOverride.getD h⟩

/-- Refresh the size and theme snapshots (done automatically by `print`). -/
def refresh (c : Console) : IO Console := do
  let size ← c.getSize
  let st ← c.state.get
  return { c with size, styles := st.themeStack.current }

/-- Create a console (rich `Console(...)`).

* `colorSystem`: `"auto"` (default), `"standard"`, `"256"`, `"truecolor"`, `"windows"`, or `none` for no color.
* `file`: output stream (default stdout, or stderr with `stderr := true`).
* `width`/`height`: fixed size instead of the terminal size.
* `record`: keep output for `exportText`/`exportHtml`/`exportSvg`.
* `environ`: environment override (rich `_environ`), mainly for testing. -/
def new (colorSystem : Option String := some "auto") (forceTerminal : Option Bool := none)
    (forceInteractive : Option Bool := none) (softWrap := false) (theme : Option Theme := none)
    (stderr := false) (file : Option IO.FS.Stream := none) (quiet := false)
    (width : Option Nat := none) (height : Option Nat := none) (style : Option StyleLike := none)
    (noColor : Option Bool := none) (tabSize := 8) (record := false) (markup := true) (emoji := true)
    (emojiVariant : Option EmojiVariant := none) (highlight := true) (logTime := true) (logPath := true)
    (logTimeFormat := "[%X]") (highlighter : Option Highlighter := some ReprHighlighter)
    (legacyWindows : Option Bool := none) (safeBox := true)
    (getTime : Option (IO Float) := none) (getDatetime : Option (IO DateTime) := none)
    (environ : Option (List (String × String)) := none) : IO Console := do
  let env := envLookup environ
  let legacyWindows := legacyWindows.getD false
  let legacy := if legacyWindows then 1 else 0
  let width ← match width with
    | some w => pure (some w)
    | none => pure ((digits? (← env "COLUMNS")).map (· - legacy))
  let height ← match height with
    | some h => pure (some h)
    | none => pure (digits? (← env "LINES"))
  let out ← match file with
    | some f => pure f
    | none => if stderr then IO.getStderr else IO.getStdout
  -- is_terminal
  let isTerminal ← match forceTerminal with
    | some b => pure b
    | none => do
      match ← env "TTY_COMPATIBLE" with
      | some "0" => pure false
      | some "1" => pure true
      | _ =>
        match ← env "FORCE_COLOR" with
        | some v => pure (v != "")
        | none => out.isTty
  let term := ((← env "TERM").getD "").toLower
  let isDumb := isTerminal && (term == "dumb" || term == "unknown")
  let cs : Option ColorSystem ← match colorSystem with
    | none => pure none
    | some "auto" =>
      if !isTerminal || isDumb then pure none
      else do
        let colorTerm := (strip ((← env "COLORTERM").getD "")).toLower
        if colorTerm == "truecolor" || colorTerm == "24bit" then pure (some .truecolor)
        else
          let t := strip term
          let colors := match (t.splitOn "-").getLast? with | some x => x | none => t
          pure (some (if colors == "kitty" || colors == "256color" then .eightBit else .standard))
    | some name => match ColorSystem.ofName? name with
      | some s => pure (some s)
      | none => throw (IO.userError s!"invalid color system '{name}'")
  let noColor ← match noColor with
    | some b => pure b
    | none => pure (((← env "NO_COLOR").getD "") != "")
  let isInteractive ← match forceInteractive with
    | some b => pure b
    | none => do
      match ← env "TTY_INTERACTIVE" with
      | some "0" => pure false
      | some "1" => pure true
      | _ => pure (isTerminal && !isDumb)
  let th := theme.getD Theme.default
  let state ← IO.mkRef ({ themeStack := ThemeStack.new th, quiet } : ConsoleState)
  let c : Console := {
    file := out, colorSystem := cs, isTerminal, isDumbTerminal := isDumb, isInteractive,
    legacyWindows, size := ⟨80, 25⟩, widthOverride := width, heightOverride := height, softWrap,
    tabSize, record, markup, emoji, emojiVariant, highlight,
    highlighter := highlighter.getD NullHighlighter, safeBox, style, noColor, stderr,
    logTime, logPath, logTimeFormat, environ, styles := th.styles, state }
  let c := match getTime with | some f => { c with getTime := f } | none => c
  let c := match getDatetime with | some f => { c with getDatetime := f } | none => c
  let size ← c.getSize
  return { c with size }

/-- A console that writes into a string buffer; read it with `Console.getBufferOutput`.
Handy for tests: defaults to a forced terminal with truecolor at width 80. -/
def newBuffer (width := 80) (height := 25) (colorSystem : Option String := some "truecolor")
    (forceTerminal := true) (record := false) (markup := true) (emoji := true) (highlight := false)
    (softWrap := false) (theme : Option Theme := none) (tabSize := 8) (legacyWindows := false) (safeBox := true) :
    IO (Console × IO.Ref IO.FS.Stream.Buffer) := do
  let buf ← IO.mkRef ({} : IO.FS.Stream.Buffer)
  let c ← Console.new (colorSystem := colorSystem) (forceTerminal := some forceTerminal)
    (file := some (IO.FS.Stream.ofBuffer buf)) (width := some width) (height := some height)
    (record := record) (markup := markup) (emoji := emoji) (highlight := highlight) (softWrap := softWrap)
    (theme := theme) (tabSize := tabSize) (legacyWindows := some legacyWindows) (safeBox := safeBox)
    (environ := some [])
  return (c, buf)

/-- Read everything written so far to a buffer console's stream. -/
def getBufferOutput (buf : IO.Ref IO.FS.Stream.Buffer) : IO String := do
  return String.fromUTF8! (← buf.get).data

/-- The color system name (rich `Console.color_system`). -/
def colorSystemName (c : Console) : Option String := c.colorSystem.map ColorSystem.name

/-- Render segments to a string with escape codes (rich `_render_buffer`). -/
def renderBuffer (c : Console) (buffer : Array Segment) : String := Id.run do
  let buffer := if c.noColor && c.colorSystem.isSome then Segment.removeColor buffer else buffer
  let notTerminal := !c.isTerminal
  let mut out := ""
  let mut lastStyle : Option Style := none
  let mut lastCodes := ""
  match c.colorSystem with
  | none =>
    for seg in buffer do
      if !(notTerminal && seg.isControl) then out := out ++ seg.text
  | some cs =>
    for seg in buffer do
      match seg.style with
      | some st =>
        if st.isNull then
          if !(notTerminal && seg.isControl) then out := out ++ seg.text
        else if seg.text.isEmpty then pure ()
        else
          let codes := if lastStyle == some st then lastCodes else st.ansiCodes cs
          lastStyle := some st
          lastCodes := codes
          let rendered := if codes.isEmpty then seg.text else "\x1b[" ++ codes ++ "m" ++ seg.text ++ "\x1b[0m"
          match st.link with
          | some l =>
            if !l.isEmpty && !c.legacyWindows then
              out := out ++ "\x1b]8;id=" ++ st.linkId ++ ";" ++ l ++ "\x1b\\" ++ rendered ++ "\x1b]8;;\x1b\\"
            else out := out ++ rendered
          | none => out := out ++ rendered
      | none =>
        if !(notTerminal && seg.isControl) then out := out ++ seg.text
  return out

private def threadBuffer (s : ConsoleState) (tid : UInt64) : ConsoleBufferState :=
  s.threadBuffers.getD tid {}

/-- Drop idle entries so consoles do not retain state for finished threads. -/
private def setThreadBuffer (s : ConsoleState) (tid : UInt64) (buffer : ConsoleBufferState) : ConsoleState :=
  { s with threadBuffers :=
    if buffer.buffer.isEmpty && buffer.bufferIndex == 0 then s.threadBuffers.erase tid
    else s.threadBuffers.insert tid buffer }

/-- Take the current thread's buffered segments, leaving its buffer context depth unchanged. -/
def takeBuffer (c : Console) : IO (Array Segment) := do
  let tid ← IO.getTID
  c.state.modifyGet fun s =>
    let b := threadBuffer s tid
    (b.buffer, setThreadBuffer s tid { b with buffer := #[] })

/-- Render segments to the console's file and flush it. -/
private def writeOut (c : Console) (buffer : Array Segment) : IO Unit := do
  let text := c.renderBuffer buffer
  if !text.isEmpty then
    c.file.putStr text
  c.file.flush

/-- Write this thread's buffered segments if not inside a buffer context (rich `_check_buffer`). -/
def checkBuffer (c : Console) : IO Unit := do
  let tid ← IO.getTID
  -- Detach only this thread's buffer; recording is shared and updated atomically.
  let taken ← c.state.modifyGet fun s =>
    let b := threadBuffer s tid
    if s.quiet then (none, setThreadBuffer s tid { b with buffer := #[] })
    else if b.bufferIndex == 0 then
      (some b.buffer,
        { setThreadBuffer s tid { b with buffer := #[] } with
          recordBuffer := if c.record then s.recordBuffer ++ b.buffer else s.recordBuffer })
    else (none, s)
  if let some buffer := taken then c.writeOut buffer

def enterBuffer (c : Console) : IO Unit := do
  let tid ← IO.getTID
  c.state.modify fun s =>
    let b := threadBuffer s tid
    setThreadBuffer s tid { b with bufferIndex := b.bufferIndex + 1 }
def exitBuffer (c : Console) : IO Unit := do
  let tid ← IO.getTID
  c.state.modify fun s =>
    let b := threadBuffer s tid
    setThreadBuffer s tid { b with bufferIndex := b.bufferIndex - 1 }
  c.checkBuffer

/-- Run an action with this thread's output buffered, writing it all at the end
(rich `with console:`). Other threads keep their own buffer contexts. -/
def withBuffer (c : Console) (act : IO α) : IO α := do
  c.enterBuffer
  try act finally c.exitBuffer

/-- Append segments to this thread's output buffer and flush if not buffering. -/
def writeSegments (c : Console) (segs : Array Segment) : IO Unit := do
  -- Only a thread adds or removes its own entry, so an empty table means this thread is not
  -- buffering: the usual unbuffered print then needs no thread id (a system call) and no
  -- table update.
  let (buffered, out) ← c.state.modifyGet fun s =>
    if !s.threadBuffers.isEmpty then ((true, none), s)
    else if s.quiet then ((false, none), s)
    else ((false, some segs),
      if c.record then { s with recordBuffer := s.recordBuffer ++ segs } else s)
  if let some segs := out then c.writeOut segs
  if !buffered then return
  let tid ← IO.getTID
  -- `HashMap.modify` keeps the entry unshared, so `++` appends in place and a long capture
  -- stays linear (a `getD` copy would duplicate the whole buffer on every write).
  c.state.modify fun s =>
    { s with threadBuffers :=
      if s.threadBuffers.contains tid then
        s.threadBuffers.modify tid fun b => { b with buffer := b.buffer ++ segs }
      else s.threadBuffers.insert tid { buffer := segs } }
  c.checkBuffer

/-- Gather print arguments into renderables (rich `_collect_renderables`). -/
def collectRenderables (c : Console) (objects : Array Renderable) (sep end_ : String)
    (justify : Option JustifyMethod := none) (emoji markup highlight : Option Bool := none) :
    Except String (Array Renderable) := do
  let mut renderables : Array Renderable := #[]
  let mut texts : Array Text := #[]
  let alignWrap : Renderable → Renderable := fun r => match justify with
    | some .left => Align.toRenderable { renderable := r, align := .left }
    | some .center => Align.toRenderable { renderable := r, align := .center }
    | some .right => Align.toRenderable { renderable := r, align := .right }
    | _ => r
  let hl : Highlighter :=
    if highlight == some true || (highlight.isNone && c.highlight) then c.highlighter else NullHighlighter
  for obj in objects do
    match obj with
    | .str s =>
      texts := texts.push (← c.renderStr? s (emoji := emoji) (markup := markup) (highlight := highlight) (highlighter := some hl))
    | .text t => texts := texts.push t
    | .custom _ =>
      if !texts.isEmpty then
        renderables := renderables.push (alignWrap (.text ((Text.new sep (justify := justify) (end_ := end_)).join texts)))
        texts := #[]
      renderables := renderables.push (alignWrap obj)
  if !texts.isEmpty then
    renderables := renderables.push (alignWrap (.text ((Text.new sep (justify := justify) (end_ := end_)).join texts)))
  if let some st := c.style then
    let s := c.getStyle st
    renderables := renderables.map fun r => Styled.toRenderable ⟨r, .style s⟩
  return renderables

/-- Print renderables (rich `Console.print`). Strings are processed for markup, emoji and
highlighting; renderables are rendered at the console width. -/
def printAll (c : Console) (objects : Array Renderable) (sep := " ") (end_ := "\n")
    (style : Option StyleLike := none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none)
    (emoji : Option Bool := none) (markup : Option Bool := none) (highlight : Option Bool := none)
    (width : Option Nat := none) (height : Option Nat := none) (crop := true)
    (softWrap : Option Bool := none) (newLineStart := false) : IO Unit := do
  let c ← c.refresh
  let objects : Array Renderable :=
    if objects.isEmpty then (if end_ == "\n" then #[NewLine.toRenderable {}] else #[.str ""]) else objects
  let softWrap := softWrap.getD c.softWrap
  let (noWrap, overflow, crop) :=
    if softWrap then (noWrap <|> some true, overflow <|> some .ignore, false) else (noWrap, overflow, crop)
  let renderables ← match c.collectRenderables objects sep end_ justify emoji markup highlight with
    | .ok r => pure r
    | .error e => throw (IO.userError s!"MarkupError: {e}")
  let mut o := c.options
  o := { o with justify, overflow, noWrap, markup, highlight }
  if let some w := width then o := o.updateWidth (min w c.width)
  o := o.update (height := some height)
  let mut groups : Array (Array Segment) := renderables.map (c.render · (some o))
  for hook in (← c.state.get).renderHooks do
    groups ← hook o groups
  let mut segs : Array Segment := #[]
  match style with
  | none => for g in groups do segs := segs ++ g
  | some st =>
    let rs := c.getStyle st
    for g in groups do
      for (line, nl) in Segment.splitLinesTerminator g do
        segs := segs ++ Segment.applyStyle line (some rs)
        if nl then segs := segs.push Segment.line
  if newLineStart then
    let joined := String.join (segs.toList.map (·.text))
    if (splitLines joined).length > 1 then segs := #[Segment.line] ++ segs
  if crop then
    let lines := Segment.splitAndCropLines segs c.width (pad := false)
    c.writeSegments lines.flatten
  else c.writeSegments segs

/-- Print one renderable (rich `Console.print`). -/
def print [ToRenderable α] (c : Console) (obj : α) (sep := " ") (end_ := "\n")
    (style : Option StyleLike := none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none)
    (emoji : Option Bool := none) (markup : Option Bool := none) (highlight : Option Bool := none)
    (width : Option Nat := none) (height : Option Nat := none) (crop := true)
    (softWrap : Option Bool := none) (newLineStart := false) : IO Unit :=
  c.printAll #[ToRenderable.toRenderable obj] sep end_ style justify overflow noWrap emoji markup highlight
    width height crop softWrap newLineStart

/-- Print a blank line, or `count` blank lines (rich `Console.line`). -/
def line (c : Console) (count := 1) : IO Unit := c.print (NewLine.toRenderable ⟨count⟩)

/-- Output text without markup, emoji, wrapping or cropping (rich `Console.out`). -/
def out (c : Console) (objects : List String) (sep := " ") (end_ := "\n")
    (style : Option StyleLike := none) (highlight : Option Bool := none) : IO Unit :=
  c.printAll #[.str (sep.intercalate objects)] (end_ := end_) (style := style) (highlight := highlight)
    (emoji := some false) (markup := some false) (noWrap := some true) (overflow := some .ignore) (crop := false)

/-- Write control codes (rich `Console.control`). -/
def control (c : Console) (controls : List Control) : IO Unit := do
  if !c.isDumbTerminal then c.writeSegments (controls.toArray.map (·.segment))

def bell (c : Console) : IO Unit := c.control [Control.bell]

/-- Clear the screen (rich `Console.clear`). -/
def clear (c : Console) (home := true) : IO Unit :=
  c.control (if home then [Control.clear, Control.home] else [Control.clear])

/-- Show or hide the cursor; returns false if not a terminal. -/
def showCursor (c : Console) (visible := true) : IO Bool := do
  if c.isTerminal then c.control [Control.showCursor visible]; return true
  return false

/-- Enable or disable the alternate screen; returns true if it changed. -/
def setAltScreen (c : Console) (enable := true) : IO Bool := do
  if c.isTerminal && !c.legacyWindows then
    c.control [Control.altScreen enable]
    c.state.modify fun s => { s with isAltScreen := enable }
    return true
  return false

def isAltScreen (c : Console) : IO Bool := return (← c.state.get).isAltScreen

/-- Set the terminal window title; returns false if not a terminal. -/
def setWindowTitle (c : Console) (title : String) : IO Bool := do
  if c.isTerminal then c.control [Control.title title]; return true
  return false

/-- Push a theme (rich `push_theme`). -/
def pushTheme (c : Console) (theme : Theme) (inherit := true) : IO Unit :=
  c.state.modify fun s => { s with themeStack := s.themeStack.push theme inherit }

/-- Pop the last pushed theme (rich `pop_theme`). -/
def popTheme (c : Console) : IO Unit := do
  match (← c.state.get).themeStack.pop with
  | .ok ts => c.state.modify fun s => { s with themeStack := ts }
  | .error e => throw (IO.userError e)

/-- Run an action with a theme pushed (rich `use_theme`). -/
def useTheme (c : Console) (theme : Theme) (act : IO α) (inherit := true) : IO α := do
  c.pushTheme theme inherit
  try act finally c.popTheme

/-- Capture this thread's output as a string instead of writing it (rich `Console.capture`). -/
def capture (c : Console) (act : IO Unit) : IO String := do
  c.enterBuffer
  try
    act
    return c.renderBuffer (← c.takeBuffer)
  catch e =>
    discard c.takeBuffer
    throw e
  finally c.exitBuffer

def pushRenderHook (c : Console) (hook : RenderHook) : IO Unit :=
  c.state.modify fun s => { s with renderHooks := s.renderHooks.push hook }
def popRenderHook (c : Console) : IO Unit :=
  c.state.modify fun s => { s with renderHooks := s.renderHooks.pop }

/-- Register a live display; returns true if it is the only one (rich `set_live`). -/
def setLive (c : Console) : IO Bool := do
  c.state.modify fun s => { s with liveCount := s.liveCount + 1 }
  return (← c.state.get).liveCount == 1
def clearLive (c : Console) : IO Unit := c.state.modify fun s => { s with liveCount := s.liveCount - 1 }

/-- Recorded output as plain text, or with escape codes if `styles` (rich `export_text`). -/
def exportText (c : Console) (clear := true) (styles := false) : IO String := do
  if !c.record then throw (IO.userError "To export console contents set record := true")
  let st ← c.state.get
  let text :=
    if styles then String.join (st.recordBuffer.toList.map fun s => match s.style with
      | some style => if style.isNull then s.text else style.render s.text
      | none => s.text)
    else String.join ((st.recordBuffer.filter (!·.isControl)).toList.map (·.text))
  if clear then c.state.modify fun s => { s with recordBuffer := #[] }
  return text

/-- Save recorded output as text (rich `save_text`). -/
def saveText (c : Console) (path : System.FilePath) (clear := true) (styles := false) : IO Unit := do
  IO.FS.writeFile path (← c.exportText clear styles)

/-- The recorded segments (for exporters). -/
def recordBuffer (c : Console) (clear := false) : IO (Array Segment) := do
  let st ← c.state.get
  if clear then c.state.modify fun s => { s with recordBuffer := #[] }
  return st.recordBuffer

/-- Print a prompt and read a line of input (rich `Console.input`). With `password` the
input is not echoed (uses `stty`). End of input raises an error; an empty line returns `""`. -/
def input (c : Console) (prompt : String := "") (markup := true) (emoji := true) (password := false) : IO String := do
  if !prompt.isEmpty then c.print prompt (markup := some markup) (emoji := some emoji) (end_ := "")
  let stdin ← IO.getStdin
  let echoOff ← if password then
      try
        let r ← IO.Process.output { cmd := "stty", args := #["-echo"], stdin := .inherit }
        pure (r.exitCode == 0)
      catch _ => pure false
    else pure false
  let line ← try stdin.getLine finally
    if echoOff then
      try
        let _ ← IO.Process.output { cmd := "stty", args := #["echo"], stdin := .inherit }
        (← IO.getStdout).putStrLn ""
      catch _ => pure ()
  if line.isEmpty then throw (IO.userError "EOFError: EOF when reading a line")
  let line := if line.endsWith "\n" then (line.dropEnd 1).toString else line
  let line := if line.endsWith "\r" then (line.dropEnd 1).toString else line
  return line

/-- Update part of the alternate screen with lines (rich `update_screen_lines`). -/
def updateScreenLines (c : Console) (lines : Array (Array Segment)) (x := 0) (y := 0) : IO Unit := do
  if !(← c.isAltScreen) then throw (IO.userError "Alt screen must be enabled to call update_screen")
  let mut segs : Array Segment := #[]
  for i in [0:lines.size] do
    segs := segs.push (Control.moveTo x (y + i)).segment ++ lines[i]!
  c.writeSegments segs

/-- Render a renderable onto the alternate screen (rich `update_screen`). -/
def updateScreen (c : Console) (r : Renderable) (region : Option (Nat × Nat × Nat × Nat) := none)
    (options : Option ConsoleOptions := none) : IO Unit := do
  let c ← c.refresh
  let o := options.getD c.options
  let (x, y, o) := match region with
    | none => (0, 0, o.updateDimensions o.maxWidth (o.height.getD c.height))
    | some (x, y, w, h) => (x, y, o.updateDimensions w h)
  c.updateScreenLines (c.renderLines r (some o)) x y

/-- Show output in a pager (rich `Console.pager`): output produced by `act` is captured and
piped to `$PAGER` (or `less -r`). Styles are stripped unless `styles`. -/
def withPager (c : Console) (act : IO Unit) (styles := false) (links := false) : IO Unit := do
  c.enterBuffer
  try act catch e =>
    discard c.takeBuffer
    c.exitBuffer
    throw e
  let buffer ← c.takeBuffer
  let segs := if !styles then Segment.stripStyles buffer else if !links then Segment.stripLinks buffer else buffer
  let content := c.renderBuffer segs
  c.exitBuffer
  let pager := (← IO.getEnv "PAGER").getD "less -r"
  let parts := (pager.splitOn " ").filter (!·.isEmpty)
  match parts with
  | [] => c.file.putStr content
  | cmd :: args =>
    try
      let child ← IO.Process.spawn { cmd, args := args.toArray, stdin := .piped, stdout := .inherit, stderr := .inherit }
      let (stdin, child) ← child.takeStdin
      stdin.putStr content
      stdin.flush
      let _ ← child.wait
    catch _ => c.file.putStr content

end Console

/-- The global console used by `Rich.print` (rich `get_console`). -/
initialize globalConsoleRef : IO.Ref (Option Console) ← IO.mkRef none

/-- Get (creating on first use) the global console. -/
def getConsole : IO Console := do
  match ← globalConsoleRef.get with
  | some c => return c
  | none =>
    let c ← Console.new
    globalConsoleRef.set (some c)
    return c

/-- Replace the global console with one configured by `mk` (rich `reconfigure`). -/
def reconfigure (mk : IO Console) : IO Unit := do
  globalConsoleRef.set (some (← mk))

/-- Print with the global console (rich `rich.print`). Markup is processed. -/
def print [ToRenderable α] (obj : α) (sep := " ") (end_ := "\n") : IO Unit := do
  (← getConsole).print obj sep end_

/-- Print several objects with the global console. -/
def printAll (objects : Array Renderable) (sep := " ") (end_ := "\n") : IO Unit := do
  (← getConsole).printAll objects sep end_

end Rich
