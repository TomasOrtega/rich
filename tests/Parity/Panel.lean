import tests.Harness
import Rich.Panel

namespace Tests.Parity.Panel
open Rich

def allBoxes : Array Box := #[Box.ASCII, Box.ASCII2, Box.ASCII_DOUBLE_HEAD, Box.SQUARE, Box.SQUARE_DOUBLE_HEAD,
  Box.MINIMAL, Box.MINIMAL_HEAVY_HEAD, Box.MINIMAL_DOUBLE_HEAD, Box.SIMPLE, Box.SIMPLE_HEAD,
  Box.SIMPLE_HEAVY, Box.HORIZONTALS, Box.ROUNDED, Box.HEAVY, Box.HEAVY_EDGE, Box.HEAVY_HEAD,
  Box.DOUBLE, Box.DOUBLE_EDGE, Box.MARKDOWN]

def cases : Array Case := #[
  { name := "panel_basic", width := 40, run := fun c => do
      c.print (Panel.new "Hello, World")
      c.print (Panel.new "Hello\nWorld\nmulti-line content")
      c.print (Panel.new (Text.new "Some styled text" "bold magenta")) },
  { name := "panel_fit", width := 40, run := fun c => do
      c.print (Panel.fit "Hello")
      c.print (Panel.fit "Hello\nWorld, longer line")
      c.print (Panel.new "Not expanded" (expand := false)) },
  { name := "panel_title", width := 40, run := fun c => do
      c.print (Panel.new "Body" (title := some "Title"))
      c.print (Panel.new "Body" (title := some "Left") (titleAlign := .left))
      c.print (Panel.new "Body" (title := some "Right") (titleAlign := .right))
      c.print (Panel.new "Body" (subtitle := some "Sub"))
      c.print (Panel.new "Body" (subtitle := some "Sub left") (subtitleAlign := .left))
      c.print (Panel.new "Body" (subtitle := some "Sub right") (subtitleAlign := .right) (title := some "T")
        (titleAlign := .left)) },
  { name := "panel_title_styles", width := 40, run := fun c => do
      c.print (Panel.new "Body" (title := some "[bold red]Markup[/] title") (borderStyle := "green"))
      c.print (Panel.new "Body" (title := some (.text (Text.new "Text title" "italic blue")))
        (subtitle := some (.text (Text.new "sub" "on red"))) (borderStyle := "yellow") (style := "on black"))
      c.print (Panel.new "Body" (title := some "tab\there\nnewline"))
      c.print (Panel.new "Body" (title := some "[]"))
      c.print (Panel.new "Body" (title := some (.text (Text.new "")))) },
  { name := "panel_title_fit", width := 40, run := fun c => do
      c.print (Panel.fit "x" (title := some "A much longer title"))
      c.print (Panel.fit "content" (subtitle := some "A much longer subtitle here"))
      c.print (Panel.fit "y" (title := some "Exact") (titleAlign := .left))
      c.print (Panel.new "a" (title := some "This title is far too long to fit in the panel width") (width := some 20)) },
  { name := "panel_boxes", width := 30, run := fun c => do
      for b in allBoxes do
        c.print (Panel.new "box" (box := b) (title := some "t") (subtitle := some "s")) },
  { name := "panel_style", width := 40, run := fun c => do
      c.print (Panel.new "Styled panel" (style := "white on blue"))
      c.print (Panel.new "Border only" (borderStyle := "bold red"))
      c.print (Panel.new "[green]Both[/green]" (style := "italic") (borderStyle := "cyan on black") (title := some "Title"))
      c.print (Panel.new (Text.new "Text\nlines" (justify := some .right)) (style := "reverse")) },
  { name := "panel_size", width := 40, run := fun c => do
      c.print (Panel.new "Fixed width" (width := some 20))
      c.print (Panel.new "Fixed height" (height := some 5))
      c.print (Panel.new "Height smaller than content\nline 2\nline 3\nline 4" (height := some 4))
      c.print (Panel.new "h2" (height := some 2))
      c.print (Panel.new "h1" (height := some 1))
      c.print (Panel.new "w and h" (width := some 12) (height := some 6) (title := some "Title"))
      c.print (Panel.new "Width bigger than console" (width := some 60))
      c.print (Panel.new "print height") (height := some 5) },
  { name := "panel_padding", width := 40, run := fun c => do
      c.print (Panel.new "No padding" (padding := 0))
      c.print (Panel.new "Pad 1" (padding := 1))
      c.print (Panel.new "Pad (1, 4)" (padding := ((1, 4) : Nat × Nat)))
      c.print (Panel.new "Pad 4-tuple" (padding := ((0, 1, 2, 3) : Nat × Nat × Nat × Nat)) (style := "on red"))
      c.print (Panel.fit "Fit pad" (padding := ((2, 5) : Nat × Nat)))
      c.print (Panel.fit "Fit nopad" (padding := 0) (title := some "Title")) },
  { name := "panel_highlight", width := 50, run := fun c => do
      c.print (Panel.new "Numbers 123 and 'strings' and [1, 2, 3] None True" (highlight := true))
      c.print (Panel.new "No highlight 123 'str'" (highlight := false))
      c.print (Panel.fit "fit 3.14 0x1F" (highlight := true)) },
  { name := "panel_narrow_1", width := 1, run := fun c => do
      c.print (Panel.new "Hello" (title := some "T"))
      c.print (Panel.fit "Hello") },
  { name := "panel_narrow_2", width := 2, run := fun c => do
      c.print (Panel.new "Hello" (title := some "T"))
      c.print (Panel.new "Hello") },
  { name := "panel_narrow_3", width := 3, run := fun c => do
      c.print (Panel.new "Hello" (title := some "Title") (subtitle := some "S"))
      c.print (Panel.new "Hello") },
  { name := "panel_narrow_4", width := 4, run := fun c => do
      c.print (Panel.new "Hello" (title := some "Title"))
      c.print (Panel.new "Hello" (padding := 0)) },
  { name := "panel_narrow_5", width := 5, run := fun c => do
      c.print (Panel.new "Hello" (title := some "Title") (subtitle := some "Subtitle"))
      c.print (Panel.fit "Hello world" (title := some "T")) },
  { name := "panel_narrow_8", width := 8, run := fun c => do
      c.print (Panel.new "Hello world wraps" (title := some "Title") (subtitle := some "Subtitle") (subtitleAlign := .right))
      c.print (Panel.new "你好世界" (title := some "标题")) },
  { name := "panel_cjk", width := 30, run := fun c => do
      c.print (Panel.new "你好世界，这是一个测试" (title := some "标题") (subtitle := some "副标题"))
      c.print (Panel.fit "日本語のテキスト" (title := some "タイトル"))
      c.print (Panel.new "Mixed 中文 text with emoji :smiley:" (title := some "😀 emoji"))
      c.print (Panel.new "x" (title := some "这是一个非常长的标题文字") (width := some 15))
      c.print (Panel.new "x" (title := some "宽字符") (titleAlign := .left) (width := some 11)) },
  { name := "panel_empty", width := 30, run := fun c => do
      c.print (Panel.new "")
      c.print (Panel.new (Text.new ""))
      c.print (Panel.fit "")
      c.print (Panel.fit "" (title := some "Title"))
      c.print (Panel.new "" (padding := 0))
      c.print (Panel.fit "" (padding := 0)) },
  { name := "panel_nested", width := 40, run := fun c => do
      c.print (Panel.new (Panel.new "Inner") (title := some "Outer"))
      c.print (Panel.fit (Panel.fit "Inner fit" (borderStyle := "red")) (title := some "Outer fit"))
      c.print (Panel.new (Panel.new (Panel.new "Deep" (box := Box.ASCII)) (box := Box.DOUBLE)) (padding := 0))
      c.print (Panel.new (Padding.new "Padded" ((1, 3) : Nat × Nat) (style := "on blue")) (title := some "With Padding"))
      c.print (Panel.fit (Padding.new "Padded fit" 1))
      c.print (Padding.new (Panel.new "Panel in padding") ((1, 2) : Nat × Nat)) },
  { name := "panel_align", width := 40, run := fun c => do
      c.print (Align.center (Panel.fit "Centered").toRenderable)
      c.print (Align.right (Panel.fit "Right" (title := some "Title")).toRenderable)
      c.print (Panel.fit "justify center") (justify := some .center)
      c.print (Panel.new (Align.center "Centered content") (title := some "x")) },
  { name := "panel_safe_box", width := 30, legacyWindows := true, run := fun c => do
      c.print (Panel.new "heavy" (box := Box.HEAVY))
      c.print (Panel.new "rounded unsafe" (safeBox := some false))
      c.print (Panel.new "rounded safe" (safeBox := some true)) },
  { name := "panel_console_unsafe_box", width := 30, legacyWindows := true, safeBox := false, run := fun c => do
      c.print (Panel.new "heavy" (box := Box.HEAVY))
      c.print (Panel.new "forced safe" (box := Box.HEAVY) (safeBox := some true)) },
  { name := "panel_ascii", width := 30, run := fun c => do
      let c := { c with encoding := "ascii" }
      c.print (Panel.new "ascii only" (title := some "T"))
      c.print (Panel.new "ascii box" (box := Box.ASCII2)) },
  { name := "panel_standard_color", width := 30, colorSystem := some "standard", run := fun c => do
      c.print (Panel.new "standard" (style := "on #102030") (borderStyle := "#ff8800") (title := some "[#00ff00]t")) },
  { name := "panel_no_color", width := 30, colorSystem := none, run := fun c => do
      c.print (Panel.new "no color" (style := "on blue") (borderStyle := "red") (title := some "T")) },
  { name := "panel_wrap", width := 30, run := fun c => do
      c.print (Panel.new "This is a long line of text that should wrap inside the panel nicely")
      c.print (Panel.fit "This is a long line of text that should wrap inside the panel nicely")
      c.print (Panel.new (Text.new "No wrap text that is too long for the panel" (noWrap := some true)
        (overflow := some .ellipsis))) },
  { name := "panel_misc", width := 40, run := fun c => do
      c.print (Panel.new "pad and height" (padding := 1) (height := some 6) (title := some "T") (subtitle := some "S"))
      c.print (Panel.new "fit with width" (expand := false) (width := some 30))
      c.print (Panel.fit "fit wide title" (width := some 12) (title := some "A title wider than width"))
      c.print (Panel.new (Text.new "end" (end_ := "")) (title := some (.text (Text.new "styled title" "reverse")))
        (titleAlign := .right))
      c.print (Panel.new ("".pushn 'x' 50) (width := some 25) (height := some 3))
      c.print (Panel.new "[bold]bold[/] markup" (style := "none") (borderStyle := "none"))
      c.print (Panel.new "narrow print") (width := some 12) },
  { name := "panel_ascii_markdown", width := 30, run := fun c => do
      let c := { c with encoding := "ascii" }
      c.print (Panel.new "markdown box" (box := Box.MARKDOWN) (title := some "M"))
      c.print (Panel.fit "heavy" (box := Box.HEAVY)) }
]

end Tests.Parity.Panel
