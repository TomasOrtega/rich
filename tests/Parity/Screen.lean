import tests.Harness
import Rich.Screen

namespace Tests.Parity.Screen
open Rich

def cases : Array Case := #[
  { name := "screen_basic", width := 20, height := 5, run := fun c => do
      c.print (Screen.new [.str "Hello", .str "World"])
      c.print (Screen.new []) },
  { name := "screen_style", width := 20, height := 4, run := fun c => do
      c.print (Screen.new [.str "styled"] (style := some "on blue"))
      c.print (Screen.new [.text (Text.new "text" (style := "bold"))]
        (style := some (.style (Style.new (color := some (Color.parse! "red"))))))
      c.print (Screen.new [.str "empty style"] (style := some "")) },
  { name := "screen_application_mode", width := 16, height := 4, run := fun c => do
      c.print (Screen.new [.str "a\nb"] (applicationMode := true))
      c.print (Screen.new [.str "styled"] (style := some "on green") (applicationMode := true)) },
  { name := "screen_overflow", width := 12, height := 3, run := fun c => do
      c.print (Screen.new [.str ("\n".intercalate ((List.range 6).map fun i => s!"line {i}"))])
      c.print (Screen.new [.str "a long line that wraps around the narrow screen"])
      c.print (Screen.new [.str "中文字符的标签很宽中文"]) },
  { name := "screen_context", width := 20, height := 4, run := fun c => do
      c.withScreen fun screen => do
        screen.update [.str "hi"]
        screen.update [.text (Text.new "x")] (style := some "on red")
        screen.update [.str "one", .str "two"]
        screen.update
      c.withScreen (hideCursor := false) (style := some "on blue") fun screen => screen.update [.str "blue screen"]
      c.withScreen (style := some "bold") fun _ => pure () },
  { name := "screen_not_terminal", width := 20, height := 3, forceTerminal := false, run := fun c => do
      c.withScreen fun screen => screen.update [.str "not a terminal"] }
]

end Tests.Parity.Screen
