import tests.Harness
import Rich.Logging

/-! Parity cases for `Rich.LogRender` and `Rich.Logging` (Python: tests/gen/logging_cases.py). -/

namespace Tests.Parity.Logging
open Rich Rich.Logging Rich.Traceback

def APP : String := "tests/traceback_samples/app.py"
def DT : DateTime := { year := 2026, month := 1, day := 2, hour := 3, minute := 4, second := 5 }
def DT2 : DateTime := { DT with second := 6 }

def stk (t v : String) (frames : Array Frame := #[]) (notes : Array String := #[]) (isCause := false)
    (isGroup := false) (exceptions : Array Trace := #[]) : Stack :=
  { excType := t, excValue := v, frames, notes, isCause, isGroup, exceptions }

def tr (stacks : List Stack) : Trace := ⟨stacks.toArray⟩

def record (msg : String) (level : Nat := INFO) (args : Array PyValue := #[]) (name := "app")
    (pathname := "/srv/app/main.py") (lineno : Nat := 42) (excInfo : Option Trace := none) (created := DT)
    (stackInfo : Option String := none) (markup : Option Bool := none)
    (highlighter : Option (Option Highlighter) := none) : IO LogRecord := do
  let levelname ← getLevelName level
  return {
    name, levelno := level, levelname, msg, args, pathname, lineno, created, excInfo, stackInfo, markup,
    highlighter }

def TRACE : Trace := tr [stk "ValueError" "result too large: 4.0" #[
  { filename := APP, lineno := 37, name := "<module>" },
  { filename := APP, lineno := 21, name := "main",
    locals := some #[("argv", .list #[.str "app"]), ("result", .float 4.0), ("_x", .int 1)],
    lastInstruction := some ((21, 8), (21, 58)) }]]

def handle (h : RichHandler) (r : IO LogRecord) : IO Unit := do h.emit (← r)

def txt (s : String) : Renderable := .text (Text.new s)

def cases : Array Case := #[
  { name := "log_render_basic", width := 80, run := fun c => do
      let lr : LogRender := {}
      let (t, lr) := lr.renderAt c #[txt "Server starting"] DT (path := some "main.py") (lineNo := some 10)
        (linkPath := some "/srv/main.py")
      c.print t
      let (t, lr) := lr.renderAt c #[txt "Same second"] DT (path := some "main.py") (lineNo := some 11)
        (linkPath := some "/srv/main.py")
      c.print t
      let (t, _) := lr.renderAt c #[txt "Next second", txt "second renderable"] DT2 (path := some "main.py")
        (lineNo := some 12)
      c.print t },
  { name := "log_render_options", width := 60, run := fun c => do
      let lr : LogRender := { showLevel := true, omitRepeatedTimes := false, levelWidth := some 6 }
      let (t, lr) := lr.renderAt c #[txt "level as str"] DT (level := .str "[bold]INFO") (path := some "a.py")
      c.print t
      let (t, lr) := lr.renderAt c #[txt "level as Text"] DT (level := .text (Text.new "WARN" (style := "yellow")))
        (path := some "a.py") (lineNo := some 0)
      c.print t
      let (t, _) := lr.renderAt c #[txt (strRepeat "time format override " 3)] DT (timeFormat := some "%H:%M")
        (path := some "")
      c.print t
      let lr2 : LogRender := { showTime := false, showLevel := false, showPath := false }
      let (t, _) := lr2.renderAt c #[.str "[i]markup string[/i]"] DT (path := some "ignored.py") (lineNo := some 3)
      c.print t
      let lr3 : LogRender := { timeFormat := .callable fun dt => Text.new (dt.strftime "%Y/%m/%d") (style := "bold magenta"),
                               levelWidth := none, showLevel := true }
      let (t, lr3) := lr3.renderAt c #[txt "callable time"] DT (level := "DEBUG")
      c.print t
      let (t, lr3) := lr3.renderAt c #[txt "callable time again"] DT2 (level := "DEBUG")
      c.print t
      let (t, _) := lr3.renderAt c #[txt "empty format falls back"] DT2 (timeFormat := some "") (level := "X")
      c.print t },
  { name := "logging_handler_levels", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c)
      for lvl in [DEBUG, INFO, WARNING, ERROR, CRITICAL, 5] do
        handle h (record s!"message at level {lvl}" (level := lvl))
      handle h (record "a later message" (created := DT2) (lineno := 0)) },
  { name := "logging_handler_highlight", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c)
      handle h (record "GET /index.html 200 in 3.5ms from 192.168.0.1 {'ok': True, 'n': None}")
      handle h (record "POST and DELETE and get, PATCH/PUT HEAD OPTIONS TRACE")
      handle h (record "no highlight here: 42 'str'" (highlighter := some none))
      handle h (record "null highlighter 42 GET" (highlighter := some (some NullHighlighter)))
      let h2 ← RichHandler.new (console := some c) (keywords := some ["foo", "bar"]) (highlighter := some NullHighlighter)
      handle h2 (record "foo bar GET baz 42")
      let h3 ← RichHandler.new (console := some c) (keywords := some [])
      handle h3 (record "GET nothing emphasized") },
  { name := "logging_handler_markup", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c) (markup := true)
      handle h (record "[bold red]Alert![/] value=[green]42[/]")
      handle h (record "[bold]not markup here[/bold]" (markup := some false))
      let h2 ← RichHandler.new (console := some c)
      handle h2 (record "[bold]plain by default[/bold]")
      handle h2 (record "[italic]markup per record[/italic] GET" (markup := some true)) },
  { name := "logging_handler_options", width := 100, run := fun c => do
      handle (← RichHandler.new (console := some c) (showTime := false)) (record "no time")
      handle (← RichHandler.new (console := some c) (showLevel := false)) (record "no level")
      handle (← RichHandler.new (console := some c) (showPath := false)) (record "no path")
      handle (← RichHandler.new (console := some c) (enableLinkPath := false)) (record "no link")
      let h ← RichHandler.new (console := some c) (omitRepeatedTimes := false) (logTimeFormat := "%H:%M:%S")
      handle h (record "time format one")
      handle h (record "time format two")
      let h2 ← RichHandler.new (console := some c)
        (logTimeFormat := .callable fun dt => Text.new (dt.strftime "%d %b %Y") (style := "green"))
      handle h2 (record "callable time format")
      handle h2 (record "repeated callable time") },
  { name := "logging_handler_args", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c)
      handle h (record "%s has %d items (%.2f%%)" (args := #[.str "cart", .int 3, .float 12.5]))
      handle h (record "repr %r, padded [%5s] [%-5s] [%05d] [%+d] %x %X %#o %e %g %c" (args := #[
        .str "q", .str "ab", .str "cd", .int 42, .int 7, .int 255, .int 255, .int 8, .float 12345.678,
        .float 0.0001, .int 65]))
      handle h (record "no args keeps %d literally") },
  { name := "logging_handler_formatter", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c) (formatter := some
        { fmt := "%(name)s | %(levelname)-8s | %(module)s:%(lineno)d | %(message)s", datefmt := some "[%X]" })
      handle h (record "with a formatter" (name := "svc.db") (pathname := "/srv/app/db.py") (lineno := 7))
      handle h (record "and the datefmt" (name := "svc.db") (created := DT2))
      let h2 ← RichHandler.new (console := some c) (formatter := some
        { fmt := "%(asctime)s %(message)s", datefmt := some "%Y-%m-%d" })
      handle h2 (record "asctime in the message") },
  { name := "logging_handler_exc_plain", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c)
      handle h (record "simple failure" (level := ERROR) (excInfo := some (Trace.ofError "boom" "ValueError")))
      handle h (record "chained" (level := ERROR) (excInfo := some (tr [stk "KeyError" "'k'" (notes := #["a note"]),
        stk "RuntimeError" "second", stk "ValueError" "first" (isCause := true)])))
      handle h (record "no value" (level := ERROR) (excInfo := some (tr [stk "StopIteration" ""])))
      handle h (record "stack info" (stackInfo := some "Stack (most recent call last):\n  File \"x.py\", line 1, in <module>")) },
  { name := "logging_handler_exc_group_plain", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c)
      let inner := tr [stk "ExceptionGroup" "inner (1 sub-exception)" (isGroup := true)
        (exceptions := #[tr [stk "TypeError" "y"]])]
      let g := tr [stk "ExceptionGroup" "many (3 sub-exceptions)" (isGroup := true)
        (exceptions := #[tr [stk "ValueError" "x"], inner, tr [stk "OSError" "z"]])]
      handle h (record "group" (level := ERROR) (excInfo := some g)) },
  { name := "logging_handler_rich_traceback", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c) (richTracebacks := true)
      handle h (record "it failed %s" (args := #[.str "badly"]) (level := ERROR) (excInfo := some TRACE))
      handle h (record "no exception, no traceback") },
  { name := "logging_handler_rich_traceback_options", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c) (richTracebacks := true) (tracebacksWidth := some 70)
        (tracebacksCodeWidth := some 40) (tracebacksExtraLines := 1) (tracebacksTheme := some "monokai")
        (tracebacksWordWrap := false) (tracebacksShowLocals := true) (tracebacksMaxFrames := 4)
        (localsMaxLength := 1) (localsMaxString := 3)
        (formatter := some { fmt := "%(levelname)s %(message)s", datefmt := some "%H:%M" })
      handle h (record "formatted %d" (args := #[.int 1]) (level := ERROR) (excInfo := some TRACE)) },
  { name := "logging_handler_rich_traceback_suppress", width := 100, run := fun c => do
      let h ← RichHandler.new (console := some c) (richTracebacks := true) (tracebacksSuppress := ["tests"])
        (showPath := false)
      handle h (record "suppressed frames" (level := CRITICAL) (excInfo := some TRACE)) },
  { name := "logging_handler_narrow", width := 40, run := fun c => do
      let h ← RichHandler.new (console := some c)
      handle h (record "a long log message that has to wrap over several lines because the console is narrow"
        (pathname := "/a/very/long/path/to/some_module_name.py") (lineno := 1234))
      handle h (record ("".pushn 'x' 70)) },
  { name := "logging_handler_custom_level", width := 100, run := fun c => do
      addLevelName 25 "NOTICE"
      let h ← RichHandler.new (console := some c)
      handle h (record "custom level" (level := 25))
      handle h (record "unnamed level" (level := 33)) },
  { name := "logging_logger", width := 100, run := fun c => do
      setTimeSource (some (pure DT))
      let log ← getLogger "demo"
      log.setLevel INFO
      log.addHandler (← RichHandler.new (console := some c)).toHandler
      let p := "app.py"
      log.debug "hidden debug" (pathname := p) (lineno := 7)
      log.info "visible info %s" #[.str "arg"] (pathname := p) (lineno := 7)
      log.warning "warning with GET" (pathname := p) (lineno := 7)
      log.error "error" (pathname := p) (lineno := 7)
      log.critical "critical" (pathname := p) (lineno := 7)
      let child ← getLogger "demo.child"
      child.info "from the child" (pathname := p) (lineno := 7)
      child.setLevel ERROR
      child.warning "filtered by the child level" (pathname := p) (lineno := 7)
      child.error "child error" (pathname := p) (lineno := 7)
      setTimeSource none },
  { name := "logging_logger_handlers", width := 100, run := fun c => do
      setTimeSource (some (pure DT))
      let log ← getLogger "multi"
      log.setLevel DEBUG
      log.addHandler (← RichHandler.new (console := some c) (level := WARNING) (showPath := false)).toHandler
      log.addHandler (← RichHandler.new (console := some c) (showTime := false)).toHandler
      let p := "app.py"
      log.info "only the second handler" (pathname := p) (lineno := 7)
      log.warning "both handlers" (pathname := p) (lineno := 7)
      log.setPropagate false
      let child ← getLogger "multi.sub"
      child.setPropagate false
      child.addHandler (← RichHandler.new (console := some c) (showLevel := false)).toHandler
      child.info "child handler only" (pathname := p) (lineno := 7)
      setTimeSource none },
  { name := "logging_logger_exception", width := 100, run := fun c => do
      setTimeSource (some (pure DT))
      let log ← getLogger "exc"
      log.addHandler (← RichHandler.new (console := some c) (richTracebacks := true)).toHandler
      log.exception "caught %s" TRACE #[.str "it"] (pathname := "app.py") (lineno := 7)
      let log2 ← getLogger "exc2"
      log2.addHandler (← RichHandler.new (console := some c)).toHandler
      log2.error "plain exception" (excInfo := some (Trace.ofError "boom" "ValueError")) (pathname := "app.py")
        (lineno := 7)
      setTimeSource none }
]

end Tests.Parity.Logging
