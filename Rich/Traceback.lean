import Std.Data.HashMap
import Std.Data.HashSet
import Rich.Syntax
import Rich.Panel
import Rich.Columns
import Rich.Scope
import Rich.Pretty
import Rich.Containers
import Rich.Highlighter

/-!
# Tracebacks (rich `traceback.py`)

Lean has no Python runtime objects or stack frames, so a traceback is an explicit value:
`Traceback.Trace` (a chain of `Stack`s, newest first, each with its `Frame`s) mirrors rich's
`Trace`/`Stack`/`Frame`/`_SyntaxError` dataclasses. `Traceback` renders it exactly like rich:
panels with source snippets (read from disk and highlighted with `Syntax`), locals
(`renderScope`), chained exceptions (cause/context), syntax errors, exception groups, notes,
frame suppression and `max_frames` elision.

```lean
open Rich Traceback in
def demo (c : Console) : IO Unit := do
  let trace : Trace := { stacks := #[{
    excType := "ValueError", excValue := "bad value",
    frames := #[{ filename := "app.py", lineno := 21, name := "main",
                  locals := some #[("x", toPretty 1)] }] }] }
  c.print (← Traceback.new trace (showLocals := true))
  -- a Lean error as a traceback (no frames)
  c.printException (IO.userError "config file is invalid")

def main : IO UInt32 := Traceback.wrapMain do   -- uncaught errors are printed as tracebacks
  ...
```

Differences from Python, by necessity:

* There is no `Traceback.extract`/`from_exception`: build the `Trace` yourself, or use
  `Traceback.ofError` / `Trace.ofError` for a Lean error (`IO.Error`, or anything with
  `ToString`), which gives a stack with `excType`/`excValue` and no frames.
* `Frame.locals` holds the frame's raw variables as `PyValue`s. What rich's `extract` does to
  them is done when rendering, with the same options: only shown with `showLocals`, names
  hidden by `localsHideDunder`/`localsHideSunder`, values truncated by
  `localsMaxLength`/`localsMaxString`/`localsMaxDepth`. (rich also drops functions and
  classes; leave them out of `locals`.) `_rich_traceback_omit`/`_rich_traceback_guard` have no
  equivalent: leave such frames out of the trace.
* Source files are read when the traceback is created (`Traceback.new`, or `Traceback.load`
  for a traceback built as a structure), like `linecache`: UTF-8 (a BOM is skipped), universal
  newlines, a final newline added. Relative names are resolved against the current directory
  only (`linecache` also searches `sys.path`); `# coding:` cookies are not honoured.
* `suppress` takes paths (rich also accepts modules); they are made absolute with the current
  directory when the traceback is created.
* rich pushes a `traceback_theme` while *building* its renderables, which has no effect on the
  output (it is popped before rendering), so it is not ported.
* `install()` (a `sys.excepthook`) becomes `Traceback.wrapMain`, which runs `main` and prints
  uncaught errors as a traceback on stderr.
* `Trace.formatPlain` (used by `RichHandler` without rich tracebacks) follows Python's
  `traceback.format_exception`, but shows only the first source line of a frame and no
  `^~~~` carets under the failing expression (Python 3.13+ derives them from the AST).
-/

namespace Rich
namespace Traceback

/-- rich `LOCALS_MAX_LENGTH`. -/
def LOCALS_MAX_LENGTH : Nat := 10
/-- rich `LOCALS_MAX_STRING`. -/
def LOCALS_MAX_STRING : Nat := 80

/-- A stack frame (rich `Frame`). -/
structure Frame where
  filename : String
  lineno : Nat
  name : String
  line : String := ""
  /-- The frame's variables (in definition order); see the module docs. -/
  locals : Option (Array (String × PyValue)) := none
  /-- `((start line, start column), (end line, end column))` of the failing expression
  (Python 3.11+ `co_positions`); highlighted with `traceback.error_range`. -/
  lastInstruction : Option ((Nat × Nat) × (Nat × Nat)) := none
  deriving Inhabited

/-- Details of a syntax error (rich `_SyntaxError`). -/
structure SyntaxErrorInfo where
  offset : Int
  filename : String
  line : String
  lineno : Nat
  msg : String
  notes : Array String := #[]
  deriving Inhabited

mutual
/-- One exception of a chain (rich `Stack`). -/
structure Stack where
  excType : String
  excValue : String
  syntaxError : Option SyntaxErrorInfo := none
  /-- This exception is the `__cause__` (rather than the `__context__`) of the previous one. -/
  isCause : Bool := false
  frames : Array Frame := #[]
  notes : Array String := #[]
  /-- An exception group; its sub-exceptions are in `exceptions`. -/
  isGroup : Bool := false
  exceptions : Array Trace := #[]
  deriving Inhabited

/-- A chain of exceptions, newest first (rich `Trace`). -/
structure Trace where
  stacks : Array Stack
  deriving Inhabited
end

/-! ## Reading source files (`linecache`) -/

/-- Source lines (each ending in `\n`) and existence of the files a traceback refers to. -/
structure LineCache where
  lines : Std.HashMap String (Array String) := {}
  existing : Std.HashSet String := {}
  deriving Inhabited

/-- Split text into lines keeping the `\n` (Python `readlines()` after universal newlines). -/
private def readLinesOf (s : String) : Array String := Id.run do
  let mut out : Array String := #[]
  let mut cur := ""
  let mut cs := s.toList
  while true do
    match cs with
    | [] => break
    | '\r' :: '\n' :: rest => out := out.push (cur.push '\n'); cur := ""; cs := rest
    | '\r' :: rest => out := out.push (cur.push '\n'); cur := ""; cs := rest
    | '\n' :: rest => out := out.push (cur.push '\n'); cur := ""; cs := rest
    | c :: rest => cur := cur.push c; cs := rest
  if !cur.isEmpty then out := out.push (cur.push '\n')
  return out

/-- `linecache.getlines(filename)`: the lines of a source file, or `#[]`. -/
def getLines (filename : String) : IO (Array String) := do
  if filename.isEmpty || (filename.startsWith "<" && filename.endsWith ">") then return #[]
  let bytes ← try IO.FS.readBinFile filename catch _ => return #[]
  -- skip a UTF-8 BOM (`utf-8-sig`)
  let bytes := if bytes.size ≥ 3 && bytes[0]! == 0xEF && bytes[1]! == 0xBB && bytes[2]! == 0xBF then
    bytes.extract 3 bytes.size else bytes
  match String.fromUTF8? bytes with
  | none => return #[]
  | some s =>
    let lines := readLinesOf s
    return if lines.isEmpty then #["\n"] else lines

namespace LineCache
/-- Read a file into the cache (and record whether it exists, `os.path.exists`). -/
def add (lc : LineCache) (filename : String) : IO LineCache := do
  if lc.lines.contains filename then return lc
  let ex ← if filename.isEmpty then pure false else (System.FilePath.mk filename).pathExists
  let lines ← getLines filename
  return { lines := lc.lines.insert filename lines,
           existing := if ex then lc.existing.insert filename else lc.existing }

def exists_ (lc : LineCache) (filename : String) : Bool := lc.existing.contains filename
def get (lc : LineCache) (filename : String) : Array String := lc.lines.getD filename #[]
end LineCache

/-- Every file name mentioned by a trace (frames and syntax errors, including sub-exceptions). -/
partial def Trace.filenames (t : Trace) : Array String :=
  t.stacks.foldl (init := #[]) fun acc st =>
    let acc := acc ++ st.frames.map (·.filename)
    let acc := match st.syntaxError with
      | some se => acc.push se.filename
      | none => acc
    st.exceptions.foldl (fun acc sub => acc ++ sub.filenames) acc

/-- Load the source files of a trace into a cache. -/
def Trace.loadSources (t : Trace) (cache : LineCache := {}) : IO LineCache :=
  t.filenames.foldlM (fun lc f => lc.add f) cache

/-! ## Paths -/

/-- `os.path.normpath` (POSIX). -/
def normpath (path : String) : String := Id.run do
  if path.isEmpty then return "."
  let mut initial := if path.startsWith "/" then 1 else 0
  if initial == 1 && path.startsWith "//" && !path.startsWith "///" then initial := 2
  let mut comps : Array String := #[]
  for comp in path.splitOn "/" do
    if comp.isEmpty || comp == "." then continue
    if comp != ".." || (initial == 0 && comps.isEmpty) || (!comps.isEmpty && comps.back! == "..") then
      comps := comps.push comp
    else if !comps.isEmpty then
      comps := comps.pop
  let p := "".pushn '/' initial ++ "/".intercalate comps.toList
  return if p.isEmpty then "." else p

/-- `os.path.abspath` (POSIX). -/
def abspath (path : String) : IO String := do
  if path.startsWith "/" then return normpath path
  let cwd := (← IO.currentDir).toString
  let joined := if cwd.endsWith "/" then cwd ++ path else cwd ++ "/" ++ path
  return normpath joined

/-! ## Errors as traces -/

/-- The name shown for an `IO.Error`: its constructor, e.g. `IO.Error.noFileOrDirectory`. -/
def ioErrorTypeName : IO.Error → String
  | .alreadyExists .. => "IO.Error.alreadyExists"
  | .otherError .. => "IO.Error.otherError"
  | .resourceBusy .. => "IO.Error.resourceBusy"
  | .resourceVanished .. => "IO.Error.resourceVanished"
  | .unsupportedOperation .. => "IO.Error.unsupportedOperation"
  | .hardwareFault .. => "IO.Error.hardwareFault"
  | .unsatisfiedConstraints .. => "IO.Error.unsatisfiedConstraints"
  | .illegalOperation .. => "IO.Error.illegalOperation"
  | .protocolError .. => "IO.Error.protocolError"
  | .timeExpired .. => "IO.Error.timeExpired"
  | .interrupted .. => "IO.Error.interrupted"
  | .noFileOrDirectory .. => "IO.Error.noFileOrDirectory"
  | .invalidArgument .. => "IO.Error.invalidArgument"
  | .permissionDenied .. => "IO.Error.permissionDenied"
  | .resourceExhausted .. => "IO.Error.resourceExhausted"
  | .inappropriateType .. => "IO.Error.inappropriateType"
  | .noSuchThing .. => "IO.Error.noSuchThing"
  | .unexpectedEof => "IO.Error.unexpectedEof"
  | .userError .. => "IO.Error.userError"

/-- A trace of one exception with no frames (rich's view of an exception without traceback). -/
def Trace.ofError [ToString ε] (e : ε) (excType : String := "Error") (notes : Array String := #[]) : Trace :=
  { stacks := #[{ excType, excValue := toString e, notes }] }

/-- A trace for an `IO.Error`; the exception type is the error's constructor. -/
def Trace.ofIOError (e : IO.Error) (notes : Array String := #[]) : Trace :=
  Trace.ofError e (ioErrorTypeName e) notes

/-- Values that can be shown as a traceback: a `Trace`, an `IO.Error`, or (as a stack of type
`Error`) anything with `ToString`. -/
class ToTrace (ε : Type) where
  toTrace : ε → Trace

instance : ToTrace Trace := ⟨id⟩
instance : ToTrace IO.Error := ⟨fun e => Trace.ofIOError e⟩
instance (priority := low) [ToString ε] : ToTrace ε := ⟨fun e => Trace.ofError e⟩

end Traceback

open Traceback in
/-- A renderable traceback (rich `Traceback`). Build it with `Traceback.new` (which reads the
source files), or as a structure followed by `Traceback.load`. -/
structure Traceback where
  trace : Trace
  width : Option Nat := some 100
  codeWidth : Option Nat := some 88
  extraLines : Nat := 3
  theme : SyntaxTheme := Syntax.getTheme "ansi_dark"
  wordWrap : Bool := false
  showLocals : Bool := false
  localsMaxLength : Option Nat := some LOCALS_MAX_LENGTH
  localsMaxString : Option Nat := some LOCALS_MAX_STRING
  localsMaxDepth : Option Nat := none
  localsHideDunder : Bool := true
  localsHideSunder : Bool := false
  localsOverflow : Option OverflowMethod := none
  indentGuides : Bool := true
  /-- Absolute, normalized path prefixes of frames whose code is not shown. -/
  suppress : Array String := #[]
  /-- 0 for no limit, otherwise at least 4. -/
  maxFrames : Nat := 100
  /-- Source files of the frames (see `Traceback.load`). -/
  cache : LineCache := {}
  deriving Inhabited

namespace Traceback

/-- rich `Traceback.LEXERS`. -/
def LEXERS : List (String × String) :=
  [("", "text"), (".py", "python"), (".pxd", "cython"), (".pyx", "cython"), (".pxi", "pyrex")]

/-- Read the source files of the trace (`linecache`). -/
def load (tb : Traceback) : IO Traceback := do
  return { tb with cache := ← tb.trace.loadSources tb.cache }

/-- Create a traceback renderable (rich `Traceback(trace, …)`), reading the frames' source files.
`theme` is a syntax theme name or theme (default `"ansi_dark"`); `suppress` paths are made
absolute; `maxFrames` is raised to at least 4 (0 = no limit). -/
def new (trace : Trace) (width : Option Nat := some 100) (codeWidth : Option Nat := some 88)
    (extraLines : Nat := 3) (theme : Option SyntaxThemeSpec := none) (wordWrap := false)
    (showLocals := false) (localsMaxLength : Option Nat := some LOCALS_MAX_LENGTH)
    (localsMaxString : Option Nat := some LOCALS_MAX_STRING) (localsMaxDepth : Option Nat := none)
    (localsHideDunder := true) (localsHideSunder := false) (localsOverflow : Option OverflowMethod := none)
    (indentGuides := true) (suppress : List String := []) (maxFrames : Nat := 100) : IO Traceback := do
  let theme := Syntax.getTheme (theme.getD (.name "ansi_dark"))
  let suppress ← suppress.toArray.mapM abspath
  let maxFrames := if maxFrames > 0 then max 4 maxFrames else 0
  load { trace, width, codeWidth, extraLines, theme, wordWrap, showLocals, localsMaxLength,
         localsMaxString, localsMaxDepth, localsHideDunder, localsHideSunder, localsOverflow,
         indentGuides, suppress, maxFrames }

/-- A traceback for a Lean error (`IO.Error`, a `Trace`, or anything with `ToString`). -/
def ofError [ToTrace ε] (e : ε) (width : Option Nat := some 100) (codeWidth : Option Nat := some 88)
    (extraLines : Nat := 3) (theme : Option SyntaxThemeSpec := none) (wordWrap := false)
    (showLocals := false) (localsMaxLength : Option Nat := some LOCALS_MAX_LENGTH)
    (localsMaxString : Option Nat := some LOCALS_MAX_STRING) (localsMaxDepth : Option Nat := none)
    (localsHideDunder := true) (localsHideSunder := false) (localsOverflow : Option OverflowMethod := none)
    (indentGuides := true) (suppress : List String := []) (maxFrames : Nat := 100) : IO Traceback :=
  new (ToTrace.toTrace e) width codeWidth extraLines theme wordWrap showLocals localsMaxLength
    localsMaxString localsMaxDepth localsHideDunder localsHideSunder localsOverflow indentGuides suppress
    maxFrames

/-- rich `PathHighlighter`. -/
private def pathHighlighter : Thunk RegexHighlighter :=
  Thunk.mk fun _ => RegexHighlighter.new "" ["(?P<dim>.*/)(?P<bold>.+)"]

private def containsStr (s sub : String) : Bool := (s.splitOn sub).length > 1

/-- rich `Traceback._guess_lexer`: the lexer name for a file. -/
def guessLexer (filename code : String) : String := Id.run do
  let ext := Pygments.splitext filename
  if ext.isEmpty then
    let firstLine := (code.splitOn "\n").headD code
    if firstLine.startsWith "#!" && containsStr firstLine.toLower "python" then return "python"
  match LEXERS.lookup ext with
  | some l => return l
  | none =>
    match Pygments.guessLexerForFilename filename code with
    | some info => return info.name
    | none => return "text"

/-- rich `_iter_syntax_lines`: `(line, start column, end column)` per line of a range
(`-1` = to the end of the line). -/
def iterSyntaxLines (start stop : Nat × Nat) : Array (Nat × Nat × Int) :=
  let (line1, column1) := start
  let (line2, column2) := stop
  if line1 == line2 then #[(line1, column1, (column2 : Int))]
  else
    let lines := (List.range (line2 + 1 - line1)).toArray.map (· + line1)
    (loopFirstLast lines).map fun (first, last, lineNo) =>
      if first then (lineNo, column1, -1)
      else if last then (lineNo, 0, (column2 : Int))
      else (lineNo, 0, -1)

/-- Python `lst[i]` (negative indices count from the end). -/
private def pyIndex (xs : Array α) (i : Int) : Option α :=
  if i < 0 then (if (xs.size : Int) + i < 0 then none else xs[((xs.size : Int) + i).toNat]?)
  else xs[i.toNat]?

/-- The locals of a frame as rich's `extract` would have collected them. -/
def frameLocals (tb : Traceback) (f : Frame) : Option (Array (String × PyValue)) :=
  if !tb.showLocals then none else
  match f.locals with
  | none => none
  | some ls =>
    let ls := ls.filter fun (k, _) =>
      !(tb.localsHideDunder && k.startsWith "__") && !(tb.localsHideSunder && k.startsWith "_")
    if ls.isEmpty then none else some ls

private def renderLocals (tb : Traceback) (ls : Array (String × PyValue)) : Renderable :=
  renderScope ls (title := some "locals") (indentGuides := tb.indentGuides) (maxLength := tb.localsMaxLength)
    (maxString := tb.localsMaxString) (maxDepth := tb.localsMaxDepth) (overflow := tb.localsOverflow)

/-- The source snippet of a frame (rich `_render_stack`, inside the `try`). -/
private def frameSyntax (tb : Traceback) (frame : Frame) (codeLines : Array String) : Syntax := Id.run do
  let code := String.join codeLines.toList
  let lexerName := guessLexer frame.filename code
  let start : Int := (frame.lineno : Int) - tb.extraLines
  let mut snippet := Syntax.new code (.name lexerName) (theme := .theme tb.theme) (lineNumbers := true)
    (lineRange := some (some start.toNat, some (frame.lineno + tb.extraLines)))
    (highlightLines := [frame.lineno]) (wordWrap := tb.wordWrap) (codeWidth := tb.codeWidth)
    (indentGuides := tb.indentGuides) (dedent := false)
  if let some (start, stop) := frame.lastInstruction then
    for (line1, column1, column2) in iterSyntaxLines start stop do
      let some line := pyIndex codeLines ((line1 : Int) - 1) | continue
      let column1 := if column1 == 0 then line.length - (Rich.lstrip line).length else column1
      let column2 : Nat := if column2 == -1 then line.length else column2.toNat
      snippet := snippet.stylizeRange "traceback.error_range" (line1, column1) (line1, column2)
  return snippet

/-- The contents of a stack's panel (rich `_render_stack`). -/
def renderFrames (tb : Traceback) (stack : Stack) : Array Renderable := Id.run do
  let pathHl := pathHighlighter.get
  let n := stack.frames.size
  let half := tb.maxFrames / 2
  let hidden := tb.maxFrames != 0 && n > 2 * half
  let mut out : Array Renderable := #[]
  let mut excluded := false
  for h : i in [0:n] do
    let frame := stack.frames[i]
    if hidden && half ≤ i && i < n - half then
      excluded := true
      continue
    if excluded then
      out := out.push (.text (Text.new s!"\n... {n - 2 * half} frames hidden ..." (style := "traceback.error")
        (justify := some .center)))
      excluded := false
    let first := i == 0
    let suppressed := tb.suppress.any (frame.filename.startsWith ·)
    let text :=
      if tb.cache.exists_ frame.filename then
        Text.assemble [.text (pathHl.highlight (Text.new frame.filename (style := "pygments.string"))),
          .styled ":" "pygments.text", .styled (toString frame.lineno) "pygments.number", .str " in ",
          .styled frame.name "pygments.function"] (style := "pygments.text")
      else
        Text.assemble [.str "in ", .styled frame.name "pygments.function", .styled ":" "pygments.text",
          .styled (toString frame.lineno) "pygments.number"] (style := "pygments.text")
    if !frame.filename.startsWith "<" && !first then out := out.push (.str "")
    out := out.push (.text text)
    let locals := tb.frameLocals frame
    if frame.filename.startsWith "<" then
      if let some ls := locals then out := out.push (tb.renderLocals ls)
      continue
    if !suppressed then
      let codeLines := tb.cache.get frame.filename
      if codeLines.isEmpty then continue
      let snippet := tb.frameSyntax frame codeLines
      out := out.push (.str "")
      out := out.push <| match locals with
        | some ls => (Columns.new [snippet.toRenderable, tb.renderLocals ls] (padding := 1)).toRenderable
        | none => snippet.toRenderable
  return out

/-- The contents of a syntax error's panel (rich `_render_syntax_error`). -/
def renderSyntaxError (tb : Traceback) (se : SyntaxErrorInfo) : Renderable := Id.run do
  let mut out : Array Renderable := #[]
  if se.filename != "<stdin>" then
    if tb.cache.exists_ se.filename then
      let text := Text.assemble [.styled s!" {se.filename}" "pygments.string", .styled ":" "pygments.text",
        .styled (toString se.lineno) "pygments.number"] (style := "pygments.text")
      out := out.push (.text (pathHighlighter.get.highlight text))
  let mut t := ReprHighlighter.applyStr (Rich.rstrip se.line)
  t := { t with noWrap := some true }
  let offset : Int := min (se.offset - 1) t.length
  t := t.stylize "bold underline" offset (some offset)
  t := t.appendText (Text.fromMarkup ("\n" ++ "".pushn ' ' offset.toNat ++ "[traceback.offset]▲[/]")
    (style := "pygments.text"))
  out := out.push (.text t)
  return (Group.new out.toList).toRenderable

/-- One exception of the chain (rich's nested `render_stack`). -/
partial def renderStack (tb : Traceback) (stack : Stack) (last : Bool) : Renderable := Id.run do
  let bg : StyleLike := .style tb.theme.getBackgroundStyle
  let hl := ReprHighlighter
  let mut out : Array Renderable := #[]
  if !stack.frames.isEmpty then
    let panel := Panel.new (Group.new (tb.renderFrames stack).toList)
      (title := some "[traceback.title]Traceback [dim](most recent call last)") (style := bg)
      (borderStyle := "traceback.border") (expand := true) (padding := ((0, 1) : Nat × Nat))
    out := out.push (Constrain.toRenderable ⟨panel.toRenderable, tb.width⟩)
  match stack.syntaxError with
  | some se =>
    let panel := Panel.new (tb.renderSyntaxError se) (style := bg) (borderStyle := "traceback.border.syntax_error")
      (expand := true) (padding := ((0, 1) : Nat × Nat)) (width := tb.width)
    out := out.push (Constrain.toRenderable ⟨panel.toRenderable, tb.width⟩)
    out := out.push (.text (Text.assemble [.styled s!"{stack.excType}: " "traceback.exc_type", .text (hl.applyStr se.msg)]))
  | none =>
    if !stack.excValue.isEmpty then
      out := out.push (.text (Text.assemble [.styled s!"{stack.excType}: " "traceback.exc_type",
        .text (hl.applyStr stack.excValue)]))
    else
      out := out.push (.text (Text.assemble [.styled stack.excType "traceback.exc_type"]))
  for note in stack.notes do
    out := out.push (.text (Text.assemble [.styled "[NOTE] " "traceback.note", .text (hl.applyStr note)]))
  if stack.isGroup then
    for h : k in [0:stack.exceptions.size] do
      let groupException := stack.exceptions[k]
      let grouped := (loopLast groupException.stacks).map fun (groupLast, groupStack) =>
        tb.renderStack groupStack groupLast
      out := out.push (.str "")
      let panel := Panel.new (Group.new grouped.toList) (title := some (.str s!"Sub-exception #{k + 1}"))
        (borderStyle := "traceback.group.border")
      out := out.push (Constrain.toRenderable ⟨panel.toRenderable, tb.width⟩)
  if !last then
    out := out.push (.text (Text.fromMarkup (if stack.isCause then
      "\n[i]The above exception was the direct cause of the following exception:\n"
      else "\n[i]During handling of the above exception, another exception occurred:\n")))
  return (Group.new out.toList).toRenderable

/-- rich `Traceback.__rich_console__`. -/
def render (tb : Traceback) (c : Console) (o : ConsoleOptions) : Array Segment :=
  (loopLast tb.trace.stacks.reverse).foldl (init := #[]) fun acc (last, stack) =>
    acc ++ c.renderChild (tb.renderStack stack last) o

def toRenderable (tb : Traceback) : Renderable := .custom { render := tb.render }
instance : ToRenderable Traceback := ⟨toRenderable⟩
instance : Coe Traceback Renderable := ⟨toRenderable⟩

/-! ## Plain-text tracebacks (Python's `traceback.format_exception`) -/

private structure FmtCtx where
  depth : Nat := 0
  needClose : Bool := false
  out : String := ""

private abbrev FmtM := StateM FmtCtx

private def fmtIndent : FmtM String := do return "".pushn ' ' (2 * (← get).depth)

/-- `_ExceptionPrintContext.emit`: every line gets the group margin. -/
private def emit (text : String) (marginChar : Char := '|') : FmtM Unit := do
  let ctx ← get
  let mut pre := "".pushn ' ' (2 * ctx.depth)
  if ctx.depth > 0 then pre := pre.push marginChar |>.push ' '
  if pre.isEmpty then
    set { ctx with out := ctx.out ++ text }
  else
    let parts := text.splitOn "\n"
    let mut s := ""
    let mut i := 0
    for p in parts do
      i := i + 1
      if i < parts.length then s := s ++ pre ++ p ++ "\n"
      else if !p.isEmpty then s := s ++ pre ++ p
    set { ctx with out := ctx.out ++ s }

private def emitRaw (text : String) : FmtM Unit := modify fun c => { c with out := c.out ++ text }

/-- `StackSummary.format` (first line of each frame, no carets; recursion collapsed). -/
private def formatFrames (cache : LineCache) (frames : Array Frame) : String := Id.run do
  let cutoff := 3
  let mut out := ""
  let mut last : Option (String × Nat × String) := none
  let mut count := 0
  let repeated (count : Nat) : String :=
    let k := count - cutoff
    s!"  [Previous line repeated {k} more time{if k > 1 then "s" else ""}]\n"
  for f in frames do
    let key := (f.filename, f.lineno, f.name)
    if last != some key then
      if count > cutoff then out := out ++ repeated count
      last := some key
      count := 0
    count := count + 1
    if count > cutoff then continue
    out := out ++ s!"  File \"{f.filename}\", line {f.lineno}, in {f.name}\n"
    let src := match pyIndex (cache.get f.filename) ((f.lineno : Int) - 1) with
      | some l => l
      | none => f.line
    let src := Rich.strip src
    if !src.isEmpty then out := out ++ s!"    {src}\n"
  if count > cutoff then out := out ++ repeated count
  return out

/-- `TracebackException.format_exception_only` (with `_format_syntax_error`). -/
private def formatExceptionOnly (st : Stack) : String := Id.run do
  let mut out := ""
  match st.syntaxError with
  | some se =>
    out := out ++ s!"  File \"{if se.filename.isEmpty then "<string>" else se.filename}\", line {se.lineno}\n"
    let rtext := String.ofList (se.line.toList.reverse.dropWhile (· == '\n')).reverse
    let ltext := String.ofList (rtext.toList.dropWhile (fun c => c == ' ' || c == '\n' || c == '\x0c'))
    let spaces := rtext.length - ltext.length
    let mut offset : Int := se.offset
    if !se.line.isEmpty && offset > se.line.length then offset := rtext.length + 1
    let endOffset : Int := offset + 1
    let colno : Int := offset - 1 - spaces
    if colno ≥ 0 then
      let caretspace := String.ofList ((ltext.toList.take colno.toNat).map fun c => if isPySpace c then c else ' ')
      out := out ++ s!"    {ltext}\n" ++ s!"    {caretspace}{"".pushn '^' (endOffset - offset).toNat}\n"
    else out := out ++ s!"    {ltext}\n"
    let msg := if se.msg.isEmpty then "<no detail available>" else se.msg
    out := out ++ s!"{st.excType}: {msg}\n"
  | none =>
    out := out ++ (if st.excValue.isEmpty then s!"{st.excType}\n" else s!"{st.excType}: {st.excValue}\n")
  for note in st.notes do
    for l in note.splitOn "\n" do out := out ++ l ++ "\n"
  return out

private partial def formatChain (cache : LineCache) (stacks : Array Stack) : FmtM Unit := do
  let n := stacks.size
  for j' in [0:n] do
    let j := n - 1 - j'
    let st := stacks[j]!
    if j + 1 < n then
      emit (if stacks[j + 1]!.isCause then
        "\nThe above exception was the direct cause of the following exception:\n\n"
        else "\nDuring handling of the above exception, another exception occurred:\n\n")
    if !st.isGroup then
      if !st.frames.isEmpty then
        emit "Traceback (most recent call last):\n"
        emit (formatFrames cache st.frames)
      emit (formatExceptionOnly st)
    else if (← get).depth > 10 then
      emit "... (max_group_depth is 10)\n"
    else
      let isToplevel := (← get).depth == 0
      if isToplevel then modify fun c => { c with depth := c.depth + 1 }
      if !st.frames.isEmpty then
        emit "Exception Group Traceback (most recent call last):\n" (if isToplevel then '+' else '|')
        emit (formatFrames cache st.frames)
      emit (formatExceptionOnly st)
      let numExcs := st.exceptions.size
      let count := if numExcs ≤ 15 then numExcs else 16
      modify fun c => { c with needClose := false }
      for i in [0:count] do
        let lastExc := i + 1 == count
        if lastExc then modify fun c => { c with needClose := true }
        let truncated := i ≥ 15
        let title := if truncated then "..." else toString (i + 1)
        emitRaw ((← fmtIndent) ++ (if i == 0 then "+-" else "  ") ++ s!"+---------------- {title} ----------------\n")
        modify fun c => { c with depth := c.depth + 1 }
        if !truncated then formatChain cache st.exceptions[i]!.stacks
        else
          let remaining := numExcs - 15
          emit s!"and {remaining} more exception{if remaining > 1 then "s" else ""}\n"
        if lastExc && (← get).needClose then
          emitRaw ((← fmtIndent) ++ "+------------------------------------\n")
          modify fun c => { c with needClose := false }
        modify fun c => { c with depth := c.depth - 1 }
      if isToplevel then modify fun c => { c with depth := 0 }

/-- The trace as Python's `"".join(traceback.format_exception(...))` would print it. -/
def Trace.formatPlainWith (t : Trace) (cache : LineCache) : String :=
  ((formatChain cache t.stacks).run {}).2.out

/-- `Trace.formatPlainWith`, reading the source files. -/
def Trace.formatPlain (t : Trace) : IO String := do
  return t.formatPlainWith (← t.loadSources)

/-! ## Printing -/

/-- Run `main`, printing an uncaught error as a rich traceback (on stderr, or `console`) and
returning exit code 1 (the Lean analog of rich's `traceback.install()`). -/
def wrapMain (main : IO UInt32) (console : Option Console := none) (width : Option Nat := some 100)
    (codeWidth : Option Nat := some 88) (extraLines : Nat := 3) (theme : Option SyntaxThemeSpec := none)
    (wordWrap := false) (suppress : List String := []) (maxFrames : Nat := 100) : IO UInt32 := do
  try main
  catch e =>
    let c ← match console with
      | some c => pure c
      | none => Console.new (stderr := true)
    let tb ← Traceback.new (Trace.ofIOError e) width codeWidth extraLines theme wordWrap
      (suppress := suppress) (maxFrames := maxFrames)
    c.print tb
    return 1

/-- `wrapMain` for a `main : IO Unit` (exit code 0 on success). -/
def wrapMainUnit (main : IO Unit) (console : Option Console := none) (width : Option Nat := some 100)
    (codeWidth : Option Nat := some 88) (extraLines : Nat := 3) (theme : Option SyntaxThemeSpec := none)
    (wordWrap := false) (suppress : List String := []) (maxFrames : Nat := 100) : IO UInt32 :=
  wrapMain (do main; return 0) console width codeWidth extraLines theme wordWrap suppress maxFrames

end Traceback

namespace Console
open Traceback in
/-- Print an error as a traceback (rich `Console.print_exception`). Python prints the exception
being handled; in Lean pass it: a `Traceback.Trace`, an `IO.Error`, or anything with `ToString`. -/
def printException [ToTrace ε] (c : Console) (e : ε) (width : Option Nat := some 100)
    (extraLines : Nat := 3) (theme : Option SyntaxThemeSpec := none) (wordWrap := false)
    (showLocals := false) (suppress : List String := []) (maxFrames : Nat := 100) : IO Unit := do
  c.print (← Traceback.new (ToTrace.toTrace e) width (extraLines := extraLines) (theme := theme)
    (wordWrap := wordWrap) (showLocals := showLocals) (suppress := suppress) (maxFrames := maxFrames))
end Console

end Rich
