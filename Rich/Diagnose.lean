import Rich.Pretty

/-!
# Diagnose (rich `diagnose.py`)

`Diagnose.report` prints information useful in bug reports: the console's detected settings,
the environment variables rich consults and the platform. rich's version uses `inspect` and a
`Panel`; this analog prints the same information with `Pretty` (a `Console(...)` object, the
`WindowsConsoleFeatures`, and the environment variables), followed by `platform="…"`.

```lean
def main : IO Unit := Rich.Diagnose.report
```
-/

namespace Rich.Diagnose

/-- The environment variables rich consults (rich `diagnose.report`'s `env_names`). -/
def envNames : List String := ["CLICOLOR", "COLORTERM", "COLUMNS", "JPY_PARENT_PID", "JUPYTER_COLUMNS",
  "JUPYTER_LINES", "LINES", "NO_COLOR", "TERM_PROGRAM", "TERM", "TTY_COMPATIBLE", "TTY_INTERACTIVE",
  "VSCODE_VERBOSE_LOGGING"]

/-- Python `platform.system()`. -/
def platformSystem : String :=
  if System.Platform.isWindows then "Windows"
  else if System.Platform.isOSX then "Darwin"
  else if System.Platform.isEmscripten then "Emscripten"
  else "Linux"

private def optStr : Option String → PyValue
  | some s => .str s
  | none => .none

private def colorSystemRepr : Option ColorSystem → PyValue
  | some cs => .raw s!"ColorSystem.{cs.name.toUpper}" "ColorSystem"
  | none => .none

/-- The console's settings, shaped like rich's `inspect(console)` attributes. -/
def consoleInfo (c : Console) : IO PyValue := do
  let c ← c.refresh
  let o := c.options
  let st ← c.state.get
  let dims (w h : Nat) : PyValue := .namedtuple "ConsoleDimensions" #[("width", .int w), ("height", .int h)]
  let options : PyValue := .dataclass "ConsoleOptions" #[
    ("size", dims o.size.width o.size.height), ("legacy_windows", .bool o.legacyWindows),
    ("min_width", .int o.minWidth), ("max_width", .int o.maxWidth), ("is_terminal", .bool o.isTerminal),
    ("encoding", .str o.encoding), ("max_height", .int o.maxHeight), ("justify", .none),
    ("overflow", .none), ("no_wrap", toPretty o.noWrap), ("highlight", toPretty o.highlight),
    ("markup", toPretty o.markup), ("height", toPretty o.height)]
  return .attrs "Console" #[
    ("color_system", match c.colorSystemName with | some n => .str n | none => .none),
    ("encoding", .str c.encoding),
    ("height", .int c.height),
    ("is_alt_screen", .bool st.isAltScreen),
    ("is_dumb_terminal", .bool c.isDumbTerminal),
    ("is_interactive", .bool c.isInteractive),
    ("is_jupyter", .bool c.isJupyter),
    ("is_terminal", .bool c.isTerminal),
    ("legacy_windows", .bool c.legacyWindows),
    ("no_color", .bool c.noColor),
    ("options", options),
    ("quiet", .bool st.quiet),
    ("record", .bool c.record),
    ("safe_box", .bool c.safeBox),
    ("size", dims c.width c.height),
    ("soft_wrap", .bool c.softWrap),
    ("stderr", .bool c.stderr),
    ("style", match c.style with | some s => .str (toString s) | none => .none),
    ("tab_size", .int c.tabSize),
    ("width", .int c.width),
    ("_color_system", colorSystemRepr c.colorSystem)]

/-- Print a diagnostic report (rich `diagnose.report`). Uses a new default console unless one
is given. -/
def report (console : Option Console := none) : IO Unit := do
  let c ← match console with
    | some c => pure c
    | none => Console.new
  c.print "[b]Console[/b]"
  c.print (Pretty.new (← consoleInfo c))
  c.print "[b]Windows console features[/b]"
  c.print (Pretty.new (PyValue.namedtuple "WindowsConsoleFeatures" #[("vt", .bool false), ("truecolor", .bool false)]))
  c.print "[b]Environment Variables[/b]"
  let env ← envNames.mapM fun n => do return (PyValue.str n, optStr (← c.getEnv n))
  c.print (Pretty.new (PyValue.dict env.toArray))
  c.print s!"platform=\"{platformSystem}\""

end Rich.Diagnose
