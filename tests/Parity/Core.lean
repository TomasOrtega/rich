import tests.Harness

namespace Tests.Parity.Core
open Rich

def LOREM : String := "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor " ++
  "incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud " ++
  "exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat."

def cases : Array Case := #[
  { name := "core_markup_basic", run := fun c => do
      c.print "Hello, [bold magenta]World[/bold magenta]!"
      c.print "[italic green]italic green[/] and [bold white on blue] bold on blue [/]"
      c.print "[#ff8800]truecolor[/] [color(39)]256[/] [rgb(10,20,30)]rgb[/] [bright_red on grey23]named[/]"
      c.print "[bold]bold [italic]both[/italic] bold[/bold] plain"
      c.print "[b]b[/b] [i]i[/i] [u]u[/u] [s]s[/s] [d]d[/d] [r]r[/r] [o]o[/o] [uu]uu[/uu] [blink]bl[/] [blink2]b2[/] [conceal]c[/] [frame]f[/] [encircle]e[/]"
      c.print "[not bold]nb[/] [bold not italic]x[/]" },
  { name := "core_markup_escape", run := fun c => do
      c.print "escaped \\[bold] not a tag"
      c.print "double \\\\[bold]bold after backslash[/bold]"
      c.print "unknown [foo] tag and [1, 2, 3] list"
      c.print "unclosed [bold]tag runs to end"
      c.print "[link=https://example.com]a link[/link] after" },
  { name := "core_emoji", run := fun c => do
      c.print ":smile: :thumbs_up: :red_heart: :not_an_emoji: :+1:"
      c.print ":smile-text: :smile-emoji: a:b:c" },
  { name := "core_emoji_off", emoji := false, run := fun c => c.print ":smile: stays" },
  { name := "core_wrap", width := 40, run := fun c => do
      c.print LOREM
      c.print "averyveryveryveryveryverylongwordthatdoesnotfitinthewidthatall and more" },
  { name := "core_justify", width := 40, run := fun c => do
      for j in [JustifyMethod.left, .center, .right, .full] do
        c.print LOREM (justify := some j) },
  { name := "core_overflow", width := 20, run := fun c => do
      let word := "supercalifragilisticexpialidocious"
      for o in [OverflowMethod.fold, .crop, .ellipsis] do
        c.print word (overflow := some o)
      c.print word (noWrap := some true) (overflow := some .ellipsis) },
  { name := "core_cjk", width := 12, run := fun c => do
      c.print "こんにちは世界、ありがとう"
      c.print "abc 中文字符 def 😀😀 ghi"
      c.print "👩‍👩‍👧 family ❤️ heart" },
  { name := "core_text_api", run := fun c => do
      let t := ((Text.new "Hello World" (style := "bold")).stylize "red" 0 (some 5)).stylize "on blue" (-5)
      c.print t
      c.print (Text.assemble ["plain ", ("styled", "green"), " ", Text.new "text" (style := "italic")])
      let (t3, _) := (Text.new "the quick brown fox jumps over the lazy dog").highlightWords ["quick", "lazy", "fox"] "bold yellow"
      c.print t3
      c.print (Text.new "tabs\tand\tmore\ttabs")
      let t5 := (Text.fromMarkup "[red]red[/red] then [blue]blue[/]").appendStr " appended" "underline"
      c.print t5
      c.print (Text.new "right" (justify := some .right))
      c.print (Text.new "center" (justify := some .center) (style := "reverse")) },
  { name := "core_text_divide", run := fun c => do
      let t := Text.fromMarkup "[bold]0123456789[/bold][red]abcdefghij[/red]"
      for line in (t.divide #[3, 7, 12, 15]).lines do c.print line
      for line in ((Text.fromMarkup "a\n[green]b\nc[/green]\n").split "\n").lines do c.print line },
  { name := "core_indent_guides", run := fun c => do
      let code := "def f(x):\n    if x:\n        return 1\n\n    return 2\n"
      c.print (Text.new code).withIndentGuides },
  { name := "core_styles_print", run := fun c => do
      c.print "styled whole" (style := some "bold red on white")
      c.printAll #["one", "two", "three"] (sep := " | ") (end_ := " END\n")
      c.print (strRepeat "width limited " 5) (width := some 30)
      c.printAll #[]
      c.print "x" (end_ := "")
      c.print "y"
      c.print (toString (Style.parse! "bold italic #123456 on color(200)")) },
  { name := "core_color_256", colorSystem := some "256", run := fun c =>
      c.print "[#ff8800]orange[/] [#123456]dark[/] [#808080]gray[/] [rgb(255,0,0)]red[/] [color(200)]n[/] [red]std[/]" },
  { name := "core_color_standard", colorSystem := some "standard", run := fun c =>
      c.print "[#ff8800]orange[/] [#123456]dark[/] [#808080]gray[/] [color(200)]n[/] [bright_cyan]bc[/]" },
  { name := "core_color_windows", colorSystem := some "windows", run := fun c =>
      c.print "[#ff8800]orange[/] [color(200)]n[/] [red]r[/] [bright_red]br[/]" },
  { name := "core_color_none", colorSystem := none, run := fun c => c.print "[bold red]no color system[/]" },
  { name := "core_no_color", run := fun c => do
      let c := { c with noColor := true }
      c.print "[bold red on blue]bold stays, colors go[/]" },
  { name := "core_align", width := 30, run := fun c => do
      c.print (Align.left "left")
      c.print (Align.center "center" (style := some "on blue"))
      c.print (Align.right "right")
      c.print (Align.center "multi\nline text")
      c.print (Align.center "pad off" (pad := false))
      c.print (Align.center "v" (vertical := some .middle) (height := some 3))
      c.print "justified" (justify := some .center) },
  { name := "core_containers", width := 30, run := fun c => do
      c.print (Group.new ["one", Text.new "two" (style := "bold"), "[i]three[/i]"])
      c.print (Styled.mk "styled group" "underline green")
      c.print (Constrain.mk (Text.new "constrained to ten cells wide") (some 10))
      c.print (Renderables.mk #["a", "b"])
      c.print (NewLine.mk 2)
      c.print "after newlines" },
  { name := "core_theme", run := fun c => do
      c.pushTheme (Theme.new [("warning", "bold yellow"), ("danger", "bold red on white")])
      c.print "[warning]warning[/warning] [danger]danger[/] [repr.number]42[/]"
      c.print "styled by theme name" (style := some "warning")
      c.popTheme
      c.print "[repr.str]'string'[/]" },
  { name := "core_soft_wrap", width := 20, softWrap := true, run := fun c =>
      c.print "this line is longer than twenty cells and is not wrapped" },
  { name := "core_new_line_start", run := fun c => do
      c.print "a\nb" (newLineStart := true)
      c.print "single" (newLineStart := true) },
  { name := "core_tab_size", tabSize := 4, run := fun c => do
      c.print "a\tb\tc"
      c.print (Text.new "x\ty" (tabSize := some 2)) },
  { name := "core_out", run := fun c => c.out ["raw", "[bold]not markup[/bold]", "123"] }
]

end Tests.Parity.Core
