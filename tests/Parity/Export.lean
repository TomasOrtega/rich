import tests.Harness
import Rich.Export
import Rich.Panel
import Rich.Rule
import Rich.Ansi

namespace Tests.Parity.Export
open Rich

def customTheme : TerminalTheme :=
  { backgroundColor := ⟨10, 20, 30⟩, foregroundColor := ⟨200, 210, 220⟩,
    ansiColors := #[⟨0, 0, 0⟩, ⟨170, 0, 0⟩, ⟨0, 170, 0⟩, ⟨170, 85, 0⟩, ⟨0, 0, 170⟩, ⟨170, 0, 170⟩, ⟨0, 170, 170⟩,
      ⟨170, 170, 170⟩, ⟨85, 85, 85⟩, ⟨255, 85, 85⟩, ⟨85, 255, 85⟩, ⟨255, 255, 85⟩, ⟨85, 85, 255⟩, ⟨255, 85, 255⟩,
      ⟨85, 255, 255⟩, ⟨255, 255, 255⟩] }

def content (c : Console) : IO Unit := do
  c.print "[bold red]Hello[/] [italic]World[/] [underline]under[/] [strike]strike[/] [overline]over[/]"
  c.print "[blue on white]colors[/] [color(200)]256[/] [#ff8800]truecolor[/] [default on default]default[/]"
  c.print "[dim]dim[/] [dim red]dim red[/] [reverse]reverse[/] [reverse green on black]rev2[/] [dim reverse]dr[/]"
  c.print (Panel.new "Panel [b]content[/b]" (title := some "Title") (borderStyle := "magenta"))

def out (c : Console) (s : String) : IO Unit := c.file.putStr s

def withTempFile (f : System.FilePath → IO Unit) : IO Unit := do
  let (h, path) ← IO.FS.createTempFile
  drop h
  try f path finally IO.FS.removeFile path
where drop (_ : IO.FS.Handle) : IO Unit := pure ()

def cases : Array Case := #[
  { name := "export_html_basic", width := 50, record := true, run := fun c => do
      content c
      out c (← c.exportHtml) },
  { name := "export_html_inline", width := 50, record := true, run := fun c => do
      content c
      out c (← c.exportHtml (inlineStyles := true)) },
  { name := "export_html_theme", width := 50, record := true, run := fun c => do
      content c
      out c (← c.exportHtml (theme := some TerminalTheme.MONOKAI) (clear := false))
      out c (← c.exportHtml (theme := some customTheme) (inlineStyles := true)) },
  { name := "export_html_links", width := 50, record := true, run := fun c => do
      c.print "[link=https://example.com]a link[/link] and [bold link=https://x.y/?a=1&b=\"2\"]bold link[/]"
      c.print (Text.fromAnsi "\x1b]8;;http://x\x1b\\link\x1b]8;;\x1b\\ after")
      out c (← c.exportHtml (clear := false))
      out c (← c.exportHtml (inlineStyles := true)) },
  { name := "export_html_escape", width := 50, record := true, run := fun c => do
      c.print "<tag attr=\"v\" other='w'> & [bold]<b>&amp;[/bold]" (markup := some true)
      c.print (Text.new "plain <>&\"' text")
      out c (← c.exportHtml)
      out c (← c.exportHtml (inlineStyles := true)) },
  { name := "export_html_code_format", width := 40, record := true, run := fun c => do
      c.print "[green]custom[/] format"
      out c (← c.exportHtml (codeFormat := some "<pre>{code}</pre>\n<style>{stylesheet}</style>\n{foreground} {background} {{literal}}\n") (clear := false))
      out c (← c.exportHtml (codeFormat := some "{code}|{stylesheet}|") (inlineStyles := true)) },
  { name := "export_html_clear", width := 40, record := true, run := fun c => do
      c.print "first"
      out c (← c.exportHtml (clear := false))
      c.print "[red]second[/]"
      out c (← c.exportHtml)
      out c (← c.exportHtml) },
  { name := "export_html_control", width := 40, record := true, run := fun c => do
      c.print "a"
      c.bell
      c.print "b"
      out c (← c.exportHtml) },
  { name := "export_html_empty", width := 40, record := true, run := fun c => do
      out c (← c.exportHtml) },
  { name := "export_save_html", width := 40, record := true, run := fun c => do
      content c
      withTempFile fun path => do
        c.saveHtml path (clear := false)
        out c (← IO.FS.readFile path)
        c.saveHtml path (theme := some TerminalTheme.NIGHT_OWLISH) (inlineStyles := true) (codeFormat := "[{code}]")
        out c (← IO.FS.readFile path) },
  { name := "export_svg_basic", width := 50, record := true, run := fun c => do
      content c
      out c (← c.exportSvg) },
  { name := "export_svg_unique_id", width := 50, record := true, run := fun c => do
      content c
      out c (← c.exportSvg (title := "My Title <&> 'q'") (uniqueId := some "test-id") (clear := false))
      out c (← c.exportSvg (title := "Other title")) },
  { name := "export_svg_theme", width := 40, record := true, run := fun c => do
      content c
      out c (← c.exportSvg (theme := some TerminalTheme.MONOKAI) (title := "") (clear := false))
      out c (← c.exportSvg (theme := some customTheme) (title := "custom")) },
  { name := "export_svg_styles", width := 40, record := true, run := fun c => do
      c.print "[on red]bg red[/] [reverse]rev[/] [reverse blue]rev blue[/] [reverse on yellow]rev on yellow[/]"
      c.print "[dim]dim[/] [dim on blue]dim on blue[/] [b i u s]all[/]   [on default]spaces[/]   "
      c.print "[on green]   [/] [on #123456]x[/] [color(100) on color(200)]eight bit[/]"
      out c (← c.exportSvg) },
  { name := "export_svg_font_aspect", width := 30, record := true, run := fun c => do
      c.print "[bold]Aspect[/] ratio test"
      c.print (Rule.new "rule")
      out c (← c.exportSvg (fontAspectRatio := 0.5) (clear := false))
      out c (← c.exportSvg (fontAspectRatio := 0.73) (uniqueId := some "u")) },
  { name := "export_svg_empty", width := 30, record := true, run := fun c => do
      out c (← c.exportSvg) },
  { name := "export_svg_cjk", width := 30, record := true, run := fun c => do
      c.print "你好世界 [bold]日本語[/] :smiley: emoji"
      c.print (Panel.fit "中文" (title := some "标题"))
      out c (← c.exportSvg) },
  { name := "export_svg_ansi", width := 40, record := true, run := fun c => do
      c.print (Text.fromAnsi "\x1b[1;31mred\x1b[0m \x1b]8;;http://x\x1b\\link\x1b]8;;\x1b\\ after \x1b[38;5;100mc\x1b[48;2;1;2;3md")
      out c (← c.exportSvg (clear := false))
      out c (← c.exportHtml) },
  { name := "export_svg_control", width := 30, record := true, run := fun c => do
      c.print "before"
      c.bell
      c.print "after" (end_ := "")
      out c (← c.exportSvg) },
  { name := "export_svg_long", width := 20, record := true, run := fun c => do
      for i in [0:12] do
        c.print (s!"line {i} " ++ "".pushn 'x' i) (style := if i % 2 == 1 then some "bold" else none)
      c.print "a line that is much too long for the width and wraps"
      out c (← c.exportSvg (title := "long")) },
  { name := "export_save_svg", width := 30, record := true, run := fun c => do
      c.print "[bold magenta]save[/] svg"
      withTempFile fun path => do
        c.saveSvg path (clear := false)
        out c (← IO.FS.readFile path)
        c.saveSvg path (title := "T") (theme := some TerminalTheme.MONOKAI) (uniqueId := some "x") (fontAspectRatio := 0.6)
          (codeFormat := "{unique_id} {width} {height} {char_width} {line_height} {terminal_width} {terminal_height} {terminal_x} {terminal_y}\n{matrix}\n{styles}")
        out c (← IO.FS.readFile path) },
  { name := "export_text_styles", width := 30, record := true, run := fun c => do
      c.print "[bold]text[/] export"
      out c (← c.exportText (clear := false))
      out c (← c.exportText (styles := true)) }
]

end Tests.Parity.Export
