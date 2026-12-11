import tests.Harness
import Rich.ConsoleLog

namespace Tests.Parity.ConsoleLog
open Rich

def here : Option String := some "<test>"
def line1 : Option Nat := some 1

def cases : Array Case := #[
  { name := "console_log_basic", width := 60, highlight := true, run := fun c => do
      c.logAll #[.str "Hello", .str "[bold]world[/]", .str "42"] (file := here) (lineNo := line1)
      c.logAll #[.str "Repeated time is omitted",
        (Pretty.new (PyValue.dict #[(toPretty "a", toPretty (1 : Nat))]) : Renderable)] (file := here) (lineNo := line1)
      c.logAll #[] (file := here) (lineNo := line1) },
  { name := "console_log_options", width := 60, run := fun c => do
      c.log "styled" (style := some "bold red") (file := here) (lineNo := line1)
      c.log "right" (justify := some .right) (file := here) (lineNo := line1)
      c.log "A long message that wraps around the narrow console width because it goes on and on"
        (file := here) (lineNo := line1)
      c.log "[not markup]" (markup := some false) (file := here) (lineNo := line1) },
  { name := "console_log_locals", width := 70, run := fun c => do
      c.log "With locals" (file := here) (lineNo := line1) (logLocals := some #[
        ("x", toPretty (1 : Nat)), ("name", toPretty "rich"), ("items", toPretty [1, 2, 3]),
        ("__hidden", toPretty (0 : Nat))]) },
  { name := "console_log_settings", width := 60, run := fun c => do
      let c := { c with logTimeFormat := "[%Y-%m-%d %H:%M]" }
      c.log "custom time format" (file := here) (lineNo := line1)
      let c := { c with logPath := false }
      c.log "no path" (file := here) (lineNo := line1)
      let c := { c with logTime := false }
      c.log "no time" (file := here) (lineNo := line1) }
]

end Tests.Parity.ConsoleLog
