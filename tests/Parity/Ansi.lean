import tests.Harness
import Rich.Ansi
import Rich.Panel

namespace Tests.Parity.Ansi
open Rich

def display (c : Console) (t : Text) : IO Unit := do
  c.print t
  c.print t.markup (markup := some false) (highlight := some false) (emoji := some false)

def sgrCodes : List Nat :=
  [1, 2, 3, 4, 5, 6, 7, 8, 9, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 35, 36, 37, 39,
   40, 41, 42, 43, 44, 45, 46, 47, 49, 51, 52, 53, 54, 55, 90, 91, 92, 93, 94, 95, 96, 97,
   100, 101, 102, 103, 104, 105, 106, 107]

def cases : Array Case := #[
  { name := "ansi_basic", width := 60, run := fun c => do
      display c (Text.fromAnsi "\x1b[1mbold\x1b[0m normal \x1b[31mred\x1b[0m \x1b[1;3;4mmulti\x1b[0m")
      display c (Text.fromAnsi "no escapes at all") },
  { name := "ansi_all_sgr", width := 60, run := fun c => do
      for code in sgrCodes do
        display c (Text.fromAnsi s!"\x1b[1;31;44m{code}:\x1b[{code}mX\x1b[0mY") },
  { name := "ansi_colors", width := 60, run := fun c => do
      display c (Text.fromAnsi "\x1b[38;5;196mA\x1b[48;5;21mB\x1b[38;2;10;20;30mC\x1b[48;2;1;2;3mD\x1b[39;49mE")
      display c (Text.fromAnsi "\x1b[38;5;3mlow\x1b[38;5;12mbright\x1b[48;5;100mbg\x1b[0m")
      display c (Text.fromAnsi "\x1b[90mgrey\x1b[97mwhite\x1b[100mbgrey\x1b[107mbwhite\x1b[0m") },
  { name := "ansi_malformed", width := 60, run := fun c => do
      display c (Text.fromAnsi "\x1b[38;2;1;2mA\x1b[0m")
      display c (Text.fromAnsi "\x1b[38mB\x1b[0m")
      display c (Text.fromAnsi "\x1b[38;5mC\x1b[0m")
      display c (Text.fromAnsi "\x1b[48;3;1mD\x1b[0m")
      display c (Text.fromAnsi "\x1b[38;5;999mE\x1b[0m")
      display c (Text.fromAnsi "\x1b[;1mF\x1b[0m")
      display c (Text.fromAnsi "\x1b[1:2mG\x1b[0m")
      display c (Text.fromAnsi "\x1b[1mH\x1b[mI")
      display c (Text.fromAnsi "\x1b[38;2;300;20;30mJ\x1b[0m")
      display c (Text.fromAnsi "\x1b[1 mK\x1b[0m")
      display c (Text.fromAnsi "\x1b[48;5;2;1mL\x1b[0m")
      display c (Text.fromAnsi "\x1b[38;2;1;2;3;4mM\x1b[0m")
      display c (Text.fromAnsi "\x1b[00031mN\x1b[0m")
      display c (Text.fromAnsi "trailing esc \x1b")
      display c (Text.fromAnsi "\x1b[12;99;31mO\x1b[0m") },
  { name := "ansi_links", width := 60, run := fun c => do
      display c (Text.fromAnsi "\x1b]8;id=1;https://example.com\x1b\\link\x1b]8;;\x1b\\ after")
      display c (Text.fromAnsi "\x1b[1m\x1b]8;;https://a.b/c?d=e;f\x1b\\bold link\x1b]8;;\x1b\\\x1b[0m done")
      display c (Text.fromAnsi "\x1b]8;nosemicolon\x1b\\x \x1b]0;window title\x1b\\y")
      display c (Text.fromAnsi "\x1b]8;;http://x\x1b\\a\x1b[32mb\x1b]8;;\x1b\\c\x1b[0md") },
  { name := "ansi_multiline", width := 40, run := fun c => do
      display c (Text.fromAnsi "line1 \x1b[1mbold\nstill bold\x1b[0m\nplain\n")
      display c (Text.fromAnsi "\n\x1b[4munder\n\nline\x1b[0m") },
  { name := "ansi_cr", width := 40, run := fun c => do
      display c (Text.fromAnsi "abc\rdef")
      display c (Text.fromAnsi "progress 10%\rprogress \x1b[1m100%\x1b[0m")
      display c (Text.fromAnsi "\x1b[1mbold\rafter cr")
      display c (Text.fromAnsi "a\r\nb\r") },
  { name := "ansi_other_escapes", width := 40, run := fun c => do
      display c (Text.fromAnsi "\x1b[2Kcleared\x1b[1A up \x1b[?25lhidden\x1b[?25h")
      display c (Text.fromAnsi "\x1b(Bcharset\x1b(0x")
      display c (Text.fromAnsi "\x1b=keypad\x1bMreverse\x1b7save\x1b8")
      display c (Text.fromAnsi "\x1b(")
      display c (Text.fromAnsi "ab\x1b(\x1b[1mc\x1b[0m") },
  { name := "ansi_options", width := 40, run := fun c => do
      let s := "\x1b[31mred\x1b[0m text\nsecond line"
      display c (Text.fromAnsi s (style := "bold"))
      display c (Text.fromAnsi s (justify := some .center))
      display c (Text.fromAnsi s (justify := some .right) (style := "on blue"))
      display c (Text.fromAnsi "a long line that will not wrap at all in this width" (noWrap := some true)
        (overflow := some .ellipsis))
      display c (Text.fromAnsi "ends without newline" (end_ := ""))
      c.print "|"
      display c (Text.fromAnsi "\tTab\x1b[1mbed\tx" (tabSize := some 4))
      display c (Text.fromAnsi "\tTab\tdefault") },
  { name := "ansi_empty", width := 40, run := fun c => do
      display c (Text.fromAnsi "")
      display c (Text.fromAnsi "\n")
      display c (Text.fromAnsi "\x1b[1m\x1b[0m") },
  { name := "ansi_control_chars", width := 40, run := fun c => do
      display c (Text.fromAnsi "bell\x07 back\x08 vt\x0b ff\x0c end") },
  { name := "ansi_decoder_state", width := 40, run := fun c => do
      let d := AnsiDecoder.new
      let (lines1, d) := d.decode "\x1b[1mfoo\nbar\x1b[32m"
      let (lines2, d) := d.decode "continued\x1b[0m plain"
      let (t1, d) := d.decodeLine "\x1b[3mitalic"
      let (t2, d) := d.decodeLine "still italic\x1b]8;;http://z\x1b\\link"
      let (t3, _) := d.decodeLine "next line"
      for l in lines1 ++ lines2 ++ #[t1, t2, t3] do display c l },
  { name := "ansi_cjk", width := 20, run := fun c => do
      display c (Text.fromAnsi "\x1b[32m你好\x1b[0m世界 \x1b[1m日本語のテキストが長い\x1b[0m") },
  { name := "ansi_roundtrip", width := 40, run := fun c => do
      let captured ← c.capture do
        c.print (Panel.new "[bold red]Hello[/] [link=https://x.y]world[/link] :smiley:" (title := some "[i]T"))
        c.print "[on #102030 underline]styled[/] [reverse dim]text[/]"
      display c (Text.fromAnsi captured) },
  { name := "ansi_roundtrip_256", width := 40, colorSystem := some "256", run := fun c => do
      let captured ← c.capture do
        c.print "[#ff8800]orange[/] [on #0000ff]blue[/] [color(100)]c100"
      display c (Text.fromAnsi captured) },
  { name := "ansi_roundtrip_standard", width := 40, colorSystem := some "standard", run := fun c => do
      let captured ← c.capture do
        c.print "[#ff8800]orange[/] [on #0000ff]blue[/] [bright_red]br"
      display c (Text.fromAnsi captured) }
]

end Tests.Parity.Ansi
