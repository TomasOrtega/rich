import Std.Data.HashMap
import Std.Time
import Rich.LogRender
import Rich.Traceback
import Rich.Repr

/-!
# Logging (rich `logging.py`, plus a small Python-`logging`-like logger)

`RichHandler` formats log records like rich's handler: time, level, message (highlighted, with
HTTP-verb keywords emphasized) and path columns, optionally followed by a rich traceback.
`Logger` is a small model of Python's `logging`: named loggers in a dotted hierarchy, levels,
handlers, `%`-style message arguments and `Formatter`s.

```lean
open Rich Logging in
def main : IO Unit := do
  let handler ← RichHandler.new (richTracebacks := true)
  basicConfig (level := DEBUG) (handlers := [handler.toHandler])
  let log ← getLogger "app"
  log.info "Server listening on port %d" #[.int 8080]
  log.warning "GET /index.html took [bold]%sms[/]" #[.float 2.5] (markup := some true)
  try
    discard <| IO.FS.readFile "missing.txt"
  catch e =>
    log.exception "Could not read the config" e
```

Differences from Python, by necessity:

* There are no stack frames: the source location of a record (`pathname`, `lineno`,
  `funcName`) is passed explicitly (it is empty by default), and so is the exception of
  `exception(...)`/`excInfo` (a `Traceback.Trace`, an `IO.Error` or anything with `ToString`).
* `LogRecord.created` is a `DateTime` (local time; `Logging.setTimeSource` replaces the clock,
  like Python's `setLogRecordFactory`). `DateTime.fromTimestamp` converts a POSIX timestamp to
  local time with the system time zone (`Std.Time`).
* Record `extra` attributes are limited to the two rich reads: `markup` and `highlighter`.
* `%`-formatting supports `%s %r %a %d %i %u %f %F %e %E %g %G %x %X %o %c %%` with flags, width
  and precision, positional arguments only (no `%(key)s` mapping for message arguments).
  A `Formatter` supports `%(name)s`-style fields of the record (not `created`, `thread`,
  `process`).
* Without rich tracebacks, the exception text is `Traceback.Trace.formatPlain` (see
  `Rich.Traceback` for its limits).
* Filters, `logging.config`, `LoggerAdapter` and thread locks are not modelled. Logging errors
  (a failing handler) are reported on stderr like Python's `handleError`.
-/

namespace Rich

/-! ## Local time from a timestamp -/

namespace DateTime

/-- The civil date of a day count since 1970-01-01 (Howard Hinnant's `civil_from_days`). -/
def civilFromDays (z : Int) : Int × Nat × Nat :=
  let z := z + 719468
  let era := z / 146097
  let doe := z % 146097
  let yoe := (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let doy := doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp := (5 * doy + 2) / 153
  let d := doy - (153 * mp + 2) / 5 + 1
  let m := if mp < 10 then mp + 3 else mp - 9
  let y := yoe + era * 400
  (if m ≤ 2 then y + 1 else y, m.toNat, d.toNat)

/-- Round half to even (Python `round` on a float). -/
private def roundHalfEven (x : Float) : Float :=
  let f := x.floor
  let d := x - f
  if d > 0.5 then f + 1 else if d < 0.5 then f
  else if (f / 2).floor * 2 == f then f else f + 1

/-- Split a timestamp into whole seconds and microseconds as CPython does (round half even). -/
def splitTimestamp (ts : Float) : Int × Nat :=
  let ip := if ts < 0 then -((-ts).floor) else ts.floor
  let fp := roundHalfEven ((ts - ip) * 1.0e6)
  let (ip, fp) := if fp ≥ 1.0e6 then (ip + 1, fp - 1.0e6) else if fp < 0 then (ip - 1, fp + 1.0e6) else (ip, fp)
  let secs : Int := if ip < 0 then -((-ip).toUInt64.toNat : Int) else (ip.toUInt64.toNat : Int)
  (secs, fp.toUInt64.toNat)

/-- The naive datetime of a timestamp at a fixed UTC offset in seconds (`0` = UTC). -/
def fromTimestampOffset (ts : Float) (offset : Int := 0) : DateTime :=
  let (secs, us) := splitTimestamp ts
  let local_ := secs + offset
  let days := local_ / 86400
  let rem := (local_ % 86400).toNat
  let (y, m, d) := civilFromDays days
  { year := y, month := m, day := d, hour := rem / 3600, minute := rem % 3600 / 60, second := rem % 60,
    microsecond := us }

/-- UTC offset (seconds) of the system's local time zone at a timestamp; 0 if the zone can't be
read. -/
def localOffsetAt (secs : Int) : IO Int := do
  try
    let rules ← Std.Time.Database.defaultGetLocalZoneRules
    let tm := Std.Time.Timestamp.ofSecondsSinceUnixEpoch (Std.Time.Internal.UnitVal.ofInt secs)
    let ltt := rules.findLocalTimeTypeForTimestamp tm
    return (ltt.gmtOffset.second : Std.Time.Internal.UnitVal 1).val
  catch _ => return 0

/-- Python `datetime.fromtimestamp(ts)`: the naive local datetime of a POSIX timestamp. -/
def fromTimestamp (ts : Float) : IO DateTime := do
  let (secs, _) := splitTimestamp ts
  return fromTimestampOffset ts (← localOffsetAt secs)

end DateTime

namespace Logging

/-! ## Levels -/

def CRITICAL : Nat := 50
def FATAL : Nat := CRITICAL
def ERROR : Nat := 40
def WARNING : Nat := 30
def WARN : Nat := WARNING
def INFO : Nat := 20
def DEBUG : Nat := 10
def NOTSET : Nat := 0

initialize levelNamesRef : IO.Ref (Array (Nat × String)) ←
  IO.mkRef #[(CRITICAL, "CRITICAL"), (ERROR, "ERROR"), (WARNING, "WARNING"), (INFO, "INFO"),
    (DEBUG, "DEBUG"), (NOTSET, "NOTSET")]

/-- `logging.addLevelName`. -/
def addLevelName (level : Nat) (name : String) : IO Unit :=
  levelNamesRef.modify fun ns => (ns.filter (·.1 != level)).push (level, name)

/-- `logging.getLevelName(level)`: the name of a level, or `"Level N"`. -/
def getLevelName (level : Nat) : IO String := do
  return ((← levelNamesRef.get).find? (·.1 == level)).map (·.2) |>.getD s!"Level {level}"

/-- The level for a name (`"INFO"` …, or a number); Python accepts level names in `setLevel`. -/
def levelOf? (name : String) : IO (Option Nat) := do
  if let some n := name.toNat? then return some n
  return ((← levelNamesRef.get).find? (·.2 == name)).map (·.1)

/-! ## `%` formatting -/

/-- Python `str(value)`. -/
def pyStr : PyValue → String
  | .str s => s
  | v => v.repr

private def toIntValue : PyValue → Option Int
  | .int i => some i
  | .bool b => some (if b then 1 else 0)
  | .float f =>
    if f.isNaN || f.isInf then none
    else some (if f < 0 then -((-f).floor.toUInt64.toNat : Int) else (f.floor.toUInt64.toNat : Int))
  | _ => none

private def toFloatValue : PyValue → Option Float
  | .float f => some f
  | .int i => some (Float.ofInt i)
  | .bool b => some (if b then 1.0 else 0.0)
  | _ => none

private def natToDigits (base : Nat) (n : Nat) (upper : Bool) : String :=
  let ds := Nat.toDigits base n
  String.ofList (if upper then ds.map Char.toUpper else ds)

private structure Spec where
  key : Option String := none
  alt : Bool := false
  zero : Bool := false
  left : Bool := false
  space : Bool := false
  plus : Bool := false
  width : Option Nat := none
  prec : Option Nat := none
  conv : Char := 's'

/-- Format one value for a conversion spec (Python's `%` operator); `none` if the value has the
wrong type. -/
private def formatOne (sp : Spec) (v : PyValue) : Option String := do
  let signedWith (zero neg : Bool) (body : String) : String :=
    let sign := if neg then "-" else if sp.plus then "+" else if sp.space then " " else ""
    match sp.width with
    | some w =>
      if sp.left then (sign ++ body).pushn ' ' (w - (sign ++ body).length)
      else if zero then sign ++ "".pushn '0' (w - sign.length - body.length) ++ body
      else "".pushn ' ' (w - (sign ++ body).length) ++ sign ++ body
    | none => sign ++ body
  let signed (neg : Bool) (body : String) : String := signedWith sp.zero neg body
  let padStr (s : String) : String :=
    match sp.width with
    | some w => if sp.left then s.pushn ' ' (w - s.length) else "".pushn ' ' (w - s.length) ++ s
    | none => s
  match sp.conv with
  | 's' | 'r' | 'a' =>
    let s := if sp.conv == 's' then pyStr v else v.repr
    let s := match sp.prec with | some p => Rich.slice s 0 p | none => s
    return padStr s
  | 'd' | 'i' | 'u' =>
    let n ← toIntValue v
    let body := toString n.natAbs
    let body := match sp.prec with | some p => "".pushn '0' (p - body.length) ++ body | none => body
    return signed (n < 0) body
  | 'x' | 'X' | 'o' =>
    let n ← match v with | .int i => some i | .bool b => some (if b then 1 else 0) | _ => none
    let base := if sp.conv == 'o' then 8 else 16
    let body := natToDigits base n.natAbs (sp.conv == 'X')
    let body := match sp.prec with | some p => "".pushn '0' (p - body.length) ++ body | none => body
    let pre := if sp.alt then (if sp.conv == 'o' then "0o" else if sp.conv == 'x' then "0x" else "0X") else ""
    return signed (n < 0) (pre ++ body)
  | 'f' | 'F' | 'e' | 'E' | 'g' | 'G' =>
    let f ← toFloatValue v
    let p := sp.prec.getD 6
    let s := match sp.conv with
      | 'f' | 'F' => PyFloat.formatF f p
      | 'e' | 'E' => PyFloat.formatE f p
      | _ => PyFloat.formatG f p
    let s := if sp.conv.isUpper then s.toUpper else s
    let (neg, body) := if s.startsWith "-" then (true, (s.drop 1).toString) else (false, s)
    let finite := !(body == "inf" || body == "nan" || body == "INF" || body == "NAN")
    return signedWith (sp.zero && finite) neg body
  | 'c' =>
    match v with
    | .int i => return padStr (Char.ofNat i.toNat).toString
    | .str s => if s.length == 1 then return padStr s else none
    | _ => none
  | _ => none

/-- Python's `fmt % args` (positional arguments) or `fmt % mapping` (`named`). Specs that can't
be formatted are kept literally. -/
def percentFormat (fmt : String) (args : Array PyValue) (named : String → Option PyValue := fun _ => none) : String := Id.run do
  let cs := fmt.toList.toArray
  let n := cs.size
  let mut out := ""
  let mut i := 0
  let mut argi := 0
  while i < n do
    let c := cs[i]!
    if c != '%' then
      out := out.push c
      i := i + 1
      continue
    let start := i
    let mut j := i + 1
    let mut sp : Spec := {}
    if j < n && cs[j]! == '(' then
      let mut k := j + 1
      let mut depth := 1
      while k < n && depth > 0 do
        if cs[k]! == '(' then depth := depth + 1
        else if cs[k]! == ')' then depth := depth - 1
        if depth > 0 then k := k + 1
      sp := { sp with key := some (String.ofList (cs.extract (j + 1) k).toList) }
      j := k + 1
    while j < n && "#0- +".any (· == cs[j]!) do
      match cs[j]! with
      | '#' => sp := { sp with alt := true }
      | '0' => sp := { sp with zero := true }
      | '-' => sp := { sp with left := true }
      | ' ' => sp := { sp with space := true }
      | _ => sp := { sp with plus := true }
      j := j + 1
    if j < n && cs[j]! == '*' then
      if let some w := args[argi]? >>= toIntValue then
        sp := if w < 0 then { sp with width := some w.natAbs, left := true } else { sp with width := some w.toNat }
      argi := argi + 1
      j := j + 1
    else
      let mut w := 0
      let mut any := false
      while j < n && cs[j]!.isDigit do
        w := w * 10 + (cs[j]!.toNat - '0'.toNat); any := true; j := j + 1
      if any then sp := { sp with width := some w }
    if j < n && cs[j]! == '.' then
      j := j + 1
      let mut p := 0
      while j < n && cs[j]!.isDigit do
        p := p * 10 + (cs[j]!.toNat - '0'.toNat); j := j + 1
      sp := { sp with prec := some p }
    while j < n && "hlL".any (· == cs[j]!) do j := j + 1
    if j ≥ n then
      out := out ++ String.ofList (cs.extract start n).toList
      break
    sp := { sp with conv := cs[j]! }
    j := j + 1
    if sp.conv == '%' then
      out := out.push '%'
      i := j
      continue
    let value : Option PyValue := match sp.key with
      | some k => named k
      | none => args[argi]?
    if sp.key.isNone then argi := argi + 1
    match value.bind (formatOne sp) with
    | some s => out := out ++ s
    | none => out := out ++ String.ofList (cs.extract start j).toList
    i := j
  return out

/-! ## Records and formatters -/

/-- A logged event (Python `logging.LogRecord`). -/
structure LogRecord where
  /-- Name of the logger. -/
  name : String := "root"
  levelno : Nat := INFO
  levelname : String := "INFO"
  msg : String
  /-- `%`-style arguments of `msg`. -/
  args : Array PyValue := #[]
  pathname : String := ""
  lineno : Nat := 0
  funcName : String := ""
  created : DateTime
  /-- The exception being logged (`exc_info`). -/
  excInfo : Option Traceback.Trace := none
  /-- `stack_info`, already formatted. -/
  stackInfo : Option String := none
  /-- `extra={"markup": …}` (rich reads it in `RichHandler.render_message`). -/
  markup : Option Bool := none
  /-- `extra={"highlighter": …}`; `some none` disables highlighting. -/
  highlighter : Option (Option Highlighter) := none
  deriving Inhabited

namespace LogRecord

/-- `os.path.basename(pathname)`. -/
def filename (r : LogRecord) : String := ((r.pathname.splitOn "/").getLast?).getD r.pathname

/-- `os.path.splitext(filename)[0]`. -/
def module (r : LogRecord) : String :=
  let f := r.filename
  let ext := Pygments.splitext f
  (f.dropEnd ext.length).toString

/-- Python `LogRecord.getMessage`: `msg % args` if there are arguments. -/
def getMessage (r : LogRecord) : String :=
  if r.args.isEmpty then r.msg else percentFormat r.msg r.args

end LogRecord

/-- A log record formatter (Python `logging.Formatter` with `%`-style `fmt`). -/
structure Formatter where
  fmt : String := "%(message)s"
  /-- `strftime` format of `%(asctime)s`; also the time format of `RichHandler`. -/
  datefmt : Option String := none
  deriving Inhabited

namespace Formatter

/-- `Formatter.usesTime`. -/
def usesTime (f : Formatter) : Bool := (f.fmt.splitOn "%(asctime)").length > 1

/-- `Formatter.formatTime`: `datefmt`, or `2026-01-02 03:04:05,123`. -/
def formatTime (r : LogRecord) (datefmt : Option String := none) : String :=
  match datefmt with
  | some d => r.created.strftime d
  | none => r.created.strftime "%Y-%m-%d %H:%M:%S" ++ "," ++ DateTime.pad (r.created.microsecond / 1000) 3

/-- `Formatter.formatMessage`: `fmt % record.__dict__` (with `message` and `asctime`). -/
def formatMessage (f : Formatter) (r : LogRecord) : String :=
  let asctime := formatTime r f.datefmt
  percentFormat f.fmt #[] fun
    | "name" => some (.str r.name)
    | "msg" => some (.str r.msg)
    | "levelname" => some (.str r.levelname)
    | "levelno" => some (.int r.levelno)
    | "pathname" => some (.str r.pathname)
    | "filename" => some (.str r.filename)
    | "module" => some (.str r.module)
    | "lineno" => some (.int r.lineno)
    | "funcName" => some (.str r.funcName)
    | "message" => some (.str r.getMessage)
    | "asctime" => some (.str asctime)
    | "msecs" => some (.float (Float.ofNat r.created.microsecond / 1000.0).floor)
    | "taskName" => some .none
    | _ => none

/-- `Formatter.formatException`: the plain traceback without its final newline. -/
def formatException (t : Traceback.Trace) : IO String := do
  let s ← t.formatPlain
  return if s.endsWith "\n" then (s.dropEnd 1).toString else s

/-- `Formatter.format`: the message, then the exception and stack info. -/
def format (f : Formatter) (r : LogRecord) : IO String := do
  let mut s := f.formatMessage r
  if let some t := r.excInfo then
    let excText ← formatException t
    if !excText.isEmpty then
      if !s.endsWith "\n" then s := s ++ "\n"
      s := s ++ excText
  if let some si := r.stackInfo then
    if !s.endsWith "\n" then s := s ++ "\n"
    s := s ++ si
  return s

end Formatter

/-- A log handler (Python `logging.Handler`): a level and an `emit` action. -/
structure Handler where
  name : String := ""
  level : Nat := NOTSET
  emit : LogRecord → IO Unit

namespace Handler
/-- `Handler.handle` (emit; errors are reported on stderr like `handleError`). -/
def handle (h : Handler) (r : LogRecord) : IO Unit := do
  try h.emit r
  catch e =>
    IO.eprintln s!"--- Logging error ---\n{e}\nMessage: {PyRepr.pyStrRepr r.msg}"
end Handler

/-- A plain handler writing `formatter.format(record)` lines to stderr (or a stream), like
Python's `StreamHandler`. -/
def streamHandler (stream : Option IO.FS.Stream := none) (level : Nat := NOTSET)
    (formatter : Formatter := {}) : Handler :=
  { level, name := "stream", emit := fun r => do
      let s ← match stream with
        | some s => pure s
        | none => IO.getStderr
      s.putStr ((← formatter.format r) ++ "\n")
      s.flush }

/-! ## The rich handler -/

/-- A log handler that renders records with rich (rich `RichHandler`). Create it with
`RichHandler.new`; use `toHandler` to add it to a logger. -/
structure RichHandler where
  level : Nat := NOTSET
  console : Console
  highlighter : Highlighter := ReprHighlighter
  /-- The log renderer; its state (the last time shown) changes with every record. -/
  logRender : IO.Ref LogRender
  enableLinkPath : Bool := true
  markup : Bool := false
  richTracebacks : Bool := false
  tracebacksWidth : Option Nat := none
  tracebacksCodeWidth : Option Nat := some 88
  tracebacksExtraLines : Nat := 3
  tracebacksTheme : Option String := none
  tracebacksWordWrap : Bool := true
  tracebacksShowLocals : Bool := false
  tracebacksSuppress : List String := []
  tracebacksMaxFrames : Nat := 100
  localsMaxLength : Nat := 10
  localsMaxString : Nat := 80
  /-- Words emphasized with `logging.keyword`; `none` = `KEYWORDS`. -/
  keywords : Option (List String) := none
  formatter : Option Formatter := none

namespace RichHandler

/-- rich `RichHandler.KEYWORDS`. -/
def KEYWORDS : List String := ["GET", "POST", "HEAD", "PUT", "DELETE", "OPTIONS", "TRACE", "PATCH"]

/-- Create a handler (rich `RichHandler(level, console, …)`); the console defaults to the
global console. -/
def new (level : Nat := NOTSET) (console : Option Console := none) (showTime := true)
    (omitRepeatedTimes := true) (showLevel := true) (showPath := true) (enableLinkPath := true)
    (highlighter : Option Highlighter := none) (markup := false) (richTracebacks := false)
    (tracebacksWidth : Option Nat := none) (tracebacksCodeWidth : Option Nat := some 88)
    (tracebacksExtraLines : Nat := 3) (tracebacksTheme : Option String := none) (tracebacksWordWrap := true)
    (tracebacksShowLocals := false) (tracebacksSuppress : List String := []) (tracebacksMaxFrames : Nat := 100)
    (localsMaxLength : Nat := 10) (localsMaxString : Nat := 80)
    (logTimeFormat : LogTimeFormat := .format "[%x %X]") (keywords : Option (List String) := none)
    (formatter : Option Formatter := none) : IO RichHandler := do
  let console ← match console with
    | some c => pure c
    | none => getConsole
  let lr : LogRender :=
    { showTime, showLevel, showPath, timeFormat := logTimeFormat, omitRepeatedTimes, levelWidth := none }
  let logRender ← IO.mkRef lr
  return {
    level, console, highlighter := highlighter.getD ReprHighlighter, logRender, enableLinkPath, markup,
    richTracebacks, tracebacksWidth, tracebacksCodeWidth, tracebacksExtraLines, tracebacksTheme, tracebacksWordWrap,
    tracebacksShowLocals, tracebacksSuppress, tracebacksMaxFrames, localsMaxLength, localsMaxString, keywords,
    formatter }

/-- rich `get_level_text`: the level name padded to 8, styled `logging.level.<name>`. -/
def getLevelText (r : LogRecord) : Text :=
  let name := r.levelname
  Text.styled (name.pushn ' ' (8 - name.length)) (.name s!"logging.level.{name.toLower}")

/-- rich `render_message`: markup (if enabled), highlighting and keywords. -/
def renderMessage (h : RichHandler) (r : LogRecord) (message : String) : Text := Id.run do
  let useMarkup := r.markup.getD h.markup
  let mut text := if useMarkup then Text.fromMarkup message else Text.new message
  match r.highlighter.getD (some h.highlighter) with
  | some hl => text := hl.apply text
  | none => pure ()
  let keywords := h.keywords.getD KEYWORDS
  if !keywords.isEmpty then text := (text.highlightWords keywords "logging.keyword").1
  return text

/-- rich `RichHandler.render`: the log line (updates the renderer's last time). -/
def render (h : RichHandler) (r : LogRecord) (traceback : Option Traceback) (message : Renderable) :
    IO Renderable := do
  let path := r.filename
  let level := getLevelText r
  let timeFormat : Option LogTimeFormat := (h.formatter.bind (·.datefmt)).map LogTimeFormat.format
  let renderables : Array Renderable := match traceback with
    | some tb => #[message, tb.toRenderable]
    | none => #[message]
  let lr ← h.logRender.get
  let (table, lr) := lr.renderAt h.console renderables r.created timeFormat (.text level) (some path)
    (some r.lineno) (if h.enableLinkPath then some r.pathname else none)
  h.logRender.set lr
  return table.toRenderable

/-- rich `RichHandler.emit`. -/
def emit (h : RichHandler) (r : LogRecord) : IO Unit := do
  let formatter := h.formatter.getD {}
  let mut message ← formatter.format r
  let mut traceback : Option Traceback := none
  if h.richTracebacks then
    if let some trace := r.excInfo then
      traceback := some (← Traceback.new trace (width := h.tracebacksWidth) (codeWidth := h.tracebacksCodeWidth)
        (extraLines := h.tracebacksExtraLines) (theme := h.tracebacksTheme.map SyntaxThemeSpec.name)
        (wordWrap := h.tracebacksWordWrap) (showLocals := h.tracebacksShowLocals)
        (localsMaxLength := some h.localsMaxLength) (localsMaxString := some h.localsMaxString)
        (suppress := h.tracebacksSuppress) (maxFrames := h.tracebacksMaxFrames))
      message := r.getMessage
      if let some f := h.formatter then message := f.formatMessage r
  let messageRenderable := h.renderMessage r message
  let renderable ← h.render r traceback messageRenderable
  h.console.print renderable

/-- The handler as a `Handler` for `Logger.addHandler`. -/
def toHandler (h : RichHandler) : Handler := { name := "rich", level := h.level, emit := h.emit }

end RichHandler

/-! ## Loggers -/

/-- A named logger (Python `logging.Logger`). Loggers are shared: `getLogger name` always
returns the same logger, and levels and handlers are mutable. -/
structure Logger where
  name : String
  levelRef : IO.Ref Nat
  handlersRef : IO.Ref (Array Handler)
  propagateRef : IO.Ref Bool
  disabledRef : IO.Ref Bool

private def mkLogger (name : String) (level : Nat) : IO Logger := do
  return {
    name, levelRef := ← IO.mkRef level, handlersRef := ← IO.mkRef #[], propagateRef := ← IO.mkRef true,
    disabledRef := ← IO.mkRef false }

initialize rootLoggerRef : IO.Ref (Option Logger) ← IO.mkRef none
initialize loggersRef : IO.Ref (Std.HashMap String Logger) ← IO.mkRef {}
initialize timeSourceRef : IO.Ref (Option (IO DateTime)) ← IO.mkRef none

/-- Replace the clock used for `LogRecord.created` (`none` = local time); handy for tests. -/
def setTimeSource (src : Option (IO DateTime)) : IO Unit := timeSourceRef.set src

/-- The root logger (level `WARNING`). -/
def getRootLogger : IO Logger := do
  match ← rootLoggerRef.get with
  | some l => return l
  | none =>
    let l ← mkLogger "root" WARNING
    rootLoggerRef.set (some l)
    return l

/-- `logging.getLogger(name)`: the logger of that name (the root logger for `""`/`"root"`). -/
def getLogger (name : String := "") : IO Logger := do
  if name.isEmpty || name == "root" then return ← getRootLogger
  match (← loggersRef.get).get? name with
  | some l => return l
  | none =>
    let l ← mkLogger name NOTSET
    loggersRef.modify (·.insert name l)
    return l

namespace Logger

def setLevel (l : Logger) (level : Nat) : IO Unit := l.levelRef.set level
def level (l : Logger) : IO Nat := l.levelRef.get
def addHandler (l : Logger) (h : Handler) : IO Unit := l.handlersRef.modify (·.push h)
/-- Remove the handlers with this name. -/
def removeHandler (l : Logger) (name : String) : IO Unit := l.handlersRef.modify (·.filter (·.name != name))
def clearHandlers (l : Logger) : IO Unit := l.handlersRef.set #[]
def handlers (l : Logger) : IO (Array Handler) := l.handlersRef.get
def setPropagate (l : Logger) (b : Bool) : IO Unit := l.propagateRef.set b
def setDisabled (l : Logger) (b : Bool) : IO Unit := l.disabledRef.set b

/-- The parent logger: the nearest existing dotted ancestor, else the root. -/
def parent (l : Logger) : IO (Option Logger) := do
  if l.name == "root" then return none
  let parts := (l.name.splitOn ".").toArray
  let loggers ← loggersRef.get
  let mut k := parts.size - 1
  while k > 0 do
    let anc := ".".intercalate (parts.extract 0 k).toList
    if let some p := loggers.get? anc then return some p
    k := k - 1
  return some (← getRootLogger)

/-- `Logger.getEffectiveLevel`: the first level set on the logger or its ancestors. -/
partial def getEffectiveLevel (l : Logger) : IO Nat := do
  let lv ← l.levelRef.get
  if lv != NOTSET then return lv
  match ← l.parent with
  | some p => p.getEffectiveLevel
  | none => return NOTSET

/-- `Logger.isEnabledFor`. -/
def isEnabledFor (l : Logger) (level : Nat) : IO Bool := do
  if ← l.disabledRef.get then return false
  return level ≥ (← l.getEffectiveLevel)

/-- `Logger.callHandlers`: pass the record to the handlers of the logger and its ancestors
(while they propagate); with no handlers at all, `WARNING` and above go to stderr. -/
partial def callHandlers (l : Logger) (r : LogRecord) : IO Unit := do
  let mut cur : Option Logger := some l
  let mut found := 0
  while true do
    let some c := cur | break
    for h in ← c.handlersRef.get do
      found := found + 1
      if r.levelno ≥ h.level then h.handle r
    if !(← c.propagateRef.get) then break
    cur ← c.parent
  if found == 0 && r.levelno ≥ WARNING then
    (streamHandler).handle r

/-- Create a record (`Logger.makeRecord`). -/
def makeRecord (l : Logger) (level : Nat) (msg : String) (args : Array PyValue := #[])
    (excInfo : Option Traceback.Trace := none) (pathname : String := "") (lineno : Nat := 0)
    (funcName : String := "") (stackInfo : Option String := none) (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO LogRecord := do
  let created ← match ← timeSourceRef.get with
    | some src => src
    | none => DateTime.now
  let levelname ← getLevelName level
  return {
    name := l.name, levelno := level, levelname, msg, args, pathname, lineno, funcName, created, excInfo,
    stackInfo, markup, highlighter }

/-- `Logger.log`: log `msg % args` at `level` if enabled. -/
def log (l : Logger) (level : Nat) (msg : String) (args : Array PyValue := #[])
    (excInfo : Option Traceback.Trace := none) (pathname : String := "") (lineno : Nat := 0)
    (funcName : String := "") (stackInfo : Option String := none) (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit := do
  if !(← l.isEnabledFor level) then return
  let r ← l.makeRecord level msg args excInfo pathname lineno funcName stackInfo markup highlighter
  l.callHandlers r

def debug (l : Logger) (msg : String) (args : Array PyValue := #[]) (excInfo : Option Traceback.Trace := none)
    (pathname : String := "") (lineno : Nat := 0) (funcName : String := "") (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit :=
  l.log DEBUG msg args excInfo pathname lineno funcName none markup highlighter

def info (l : Logger) (msg : String) (args : Array PyValue := #[]) (excInfo : Option Traceback.Trace := none)
    (pathname : String := "") (lineno : Nat := 0) (funcName : String := "") (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit :=
  l.log INFO msg args excInfo pathname lineno funcName none markup highlighter

def warning (l : Logger) (msg : String) (args : Array PyValue := #[]) (excInfo : Option Traceback.Trace := none)
    (pathname : String := "") (lineno : Nat := 0) (funcName : String := "") (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit :=
  l.log WARNING msg args excInfo pathname lineno funcName none markup highlighter

def error (l : Logger) (msg : String) (args : Array PyValue := #[]) (excInfo : Option Traceback.Trace := none)
    (pathname : String := "") (lineno : Nat := 0) (funcName : String := "") (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit :=
  l.log ERROR msg args excInfo pathname lineno funcName none markup highlighter

def critical (l : Logger) (msg : String) (args : Array PyValue := #[]) (excInfo : Option Traceback.Trace := none)
    (pathname : String := "") (lineno : Nat := 0) (funcName : String := "") (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit :=
  l.log CRITICAL msg args excInfo pathname lineno funcName none markup highlighter

/-- `Logger.exception`: log at `ERROR` with an exception (a `Trace`, an `IO.Error`, or anything
with `ToString`). -/
def exception [Traceback.ToTrace ε] (l : Logger) (msg : String) (exc : ε) (args : Array PyValue := #[])
    (pathname : String := "") (lineno : Nat := 0) (funcName : String := "") (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO Unit :=
  l.log ERROR msg args (some (Traceback.ToTrace.toTrace exc)) pathname lineno funcName none markup highlighter

end Logger

/-- `logging.basicConfig`: set the root logger's level and add handlers (a `StreamHandler` to
stderr if none are given). Does nothing if the root logger already has handlers, unless
`force`. -/
def basicConfig (level : Option Nat := none) (handlers : List Handler := []) (format : Option String := none)
    (datefmt : Option String := none) (force := false) : IO Unit := do
  let root ← getRootLogger
  if force then root.clearHandlers
  if (← root.handlers).isEmpty then
    let hs := if handlers.isEmpty then
      [streamHandler (formatter := { fmt := format.getD "%(levelname)s:%(name)s:%(message)s", datefmt })]
      else handlers
    for h in hs do root.addHandler h
  if let some lv := level then root.setLevel lv

/-- Log on the root logger (`logging.info` …). -/
def info (msg : String) (args : Array PyValue := #[]) : IO Unit := do (← getRootLogger).info msg args
def debug (msg : String) (args : Array PyValue := #[]) : IO Unit := do (← getRootLogger).debug msg args
def warning (msg : String) (args : Array PyValue := #[]) : IO Unit := do (← getRootLogger).warning msg args
def error (msg : String) (args : Array PyValue := #[]) : IO Unit := do (← getRootLogger).error msg args
def critical (msg : String) (args : Array PyValue := #[]) : IO Unit := do (← getRootLogger).critical msg args

end Logging
end Rich
