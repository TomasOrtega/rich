import tests.Harness
import Rich.Rule
import Rich.Panel

namespace Tests.Parity.Rule
open Rich

def cases : Array Case := #[
  { name := "rule_basic", width := 40, run := fun c => do
      c.print (Rule.new)
      c.print (Rule.new "Title")
      c.rule
      c.rule "Console rule" },
  { name := "rule_align", width := 40, run := fun c => do
      c.print (Rule.new "Left" (align := .left))
      c.print (Rule.new "Center" (align := .center))
      c.print (Rule.new "Right" (align := .right))
      c.rule "console left" (align := .left)
      c.rule "console right" (align := .right) },
  { name := "rule_characters", width := 40, run := fun c => do
      c.print (Rule.new (characters := "="))
      c.print (Rule.new "Title" (characters := "-="))
      c.print (Rule.new "Title" (characters := "abc") (align := .left))
      c.print (Rule.new "Title" (characters := "abc") (align := .right))
      c.print (Rule.new (characters := "＝"))
      c.print (Rule.new "Wide" (characters := "＝"))
      c.print (Rule.new "Wide left" (characters := "＝") (align := .left))
      c.print (Rule.new "Wide right" (characters := "＝") (align := .right))
      c.rule "console chars" (characters := "*") },
  { name := "rule_style", width := 40, run := fun c => do
      c.print (Rule.new (style := "bold red"))
      c.print (Rule.new "[blue]Blue[/blue] title" (style := "green"))
      c.print (Rule.new (.text (Text.new "Text title" "italic magenta")) (style := "yellow"))
      c.print (Rule.new "No style" (style := ""))
      c.rule "[bold]console[/]" (style := "cyan") },
  { name := "rule_end", width := 30, run := fun c => do
      c.print (Rule.new "Title" (end_ := ""))
      c.print (Rule.new "Title" (end_ := "!\n"))
      c.print (Rule.new (end_ := "")) },
  { name := "rule_long_title", width := 30, run := fun c => do
      c.print (Rule.new "This is a very long title that will not fit at all")
      c.print (Rule.new "This is a very long title that will not fit at all" (align := .left))
      c.print (Rule.new "This is a very long title that will not fit at all" (align := .right)) },
  { name := "rule_narrow", width := 10, run := fun c => do
      for w in [1:10] do
        c.print (Rule.new "Title") (width := some w)
        c.print (Rule.new "Title" (align := .left)) (width := some w)
        c.print (Rule.new "Title" (align := .right)) (width := some w)
        c.print (Rule.new) (width := some w) },
  { name := "rule_cjk", width := 30, run := fun c => do
      c.print (Rule.new "你好世界")
      c.print (Rule.new "你好世界" (align := .left))
      c.print (Rule.new "你好世界" (align := .right))
      c.print (Rule.new "这是一个非常长的标题文字它不适合" (align := .center))
      c.print (Rule.new "你好" (characters := "═"))
      c.print (Rule.new "odd" (characters := "你"))
      c.print (Rule.new "你好" (characters := "你") (align := .left)) },
  { name := "rule_cjk_odd", width := 31, run := fun c => do
      c.print (Rule.new "你好世界")
      c.print (Rule.new "这是一个非常长的标题文字它不适合")
      c.print (Rule.new "x" (characters := "你"))
      c.print (Rule.new (characters := "你")) },
  { name := "rule_newline_tab", width := 40, run := fun c => do
      c.print (Rule.new "line1\nline2")
      c.print (Rule.new "tab\there")
      c.print (Rule.new "") },
  { name := "rule_ascii", width := 30, run := fun c => do
      let c := { c with encoding := "ascii" }
      c.print (Rule.new)
      c.print (Rule.new "Title")
      c.print (Rule.new "Title" (characters := "="))
      c.print (Rule.new "Left" (align := .left)) },
  { name := "rule_nested", width := 40, run := fun c => do
      c.print (Panel.new (Rule.new "In panel"))
      c.print (Panel.fit (Rule.new "Fit"))
      c.print (Panel.new "text" (subtitle := some "x") (title := some "y")) },
  { name := "rule_highlight", width := 40, highlight := true, run := fun c => do
      c.print (Rule.new "Numbers 123 and 'str'") },
  { name := "rule_repr", width := 80, run := fun c => do
      let t := ((Text.new "ab" "bold").stylize (.style (Style.new (italic := some true))) 0 (some 1)).stylize "red" 1
      c.print (Rule.new (.text t) (characters := "=")).repr (markup := some false)
      c.print (Rule.new "x").repr (markup := some false)
      c.print (Rule.new "it's").repr (markup := some false)
      match Rule.new? (characters := "") with
      | .error e => c.print e (markup := some false)
      | .ok _ => pure () }
]

end Tests.Parity.Rule
