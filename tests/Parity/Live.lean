import tests.Harness
import Rich.Live
import Rich.Status
import Rich.Tree
import Rich.ProgressBar

namespace Tests.Parity.Live
open Rich

/-- A console whose clock advances by `step` on every call (mirrors `ticking` in live.py). -/
def ticking (c : Console) (start : Float := 1000.0) (step : Float := 0.1) : IO Console := do
  let n ← IO.mkRef 0
  return { c with getTime := do
    let i ← n.modifyGet fun i => (i, i + 1)
    pure (start + i.toFloat * step) }

def tall (n : Nat) : String := "\n".intercalate ((List.range n).map fun i => s!"line {i}")

/-- Python's `print(s)`: writes `s`, then `"\n"` (two writes). -/
def pyPrint (s : String) (err := false) : IO Unit := do
  let o ← if err then IO.getStderr else IO.getStdout
  o.putStr s
  o.putStr "\n"

def newLive (c : Console) (r : Option LiveContent := none) (transient := false) (screen := false)
    (verticalOverflow : VerticalOverflowMethod := .ellipsis) : IO Live :=
  Live.new r (console := some c) (autoRefresh := false) (transient := transient) (screen := screen)
    (verticalOverflow := verticalOverflow)

/-- Print a `LiveRender` as `console.print(live_render)` does, returning it with its shape. -/
def printLR (c : Console) (lr : LiveRender) : IO LiveRender := do
  let (segs, lr) ← lr.render c c.options
  c.print (Renderable.ofSegments segs)
  return lr

def cases : Array Case := #[
  { name := "live_basic", width := 40, run := fun c => do
      (← newLive c (some "Hello")).withLive fun live => do
        live.update "World"
        live.refresh
        live.update (Text.new "Updated" (style := "bold")) (refresh := true)
        live.update "[red]markup[/red] string" (refresh := true) },
  { name := "live_print_between", width := 40, run := fun c => do
      (← newLive c (some (Text.new "line1\nline2"))).withLive fun live => do
        c.print "printed 1"
        live.update "a\nb\nc" (refresh := true)
        c.print "printed [bold]2[/]"
        live.update "short"
        c.print "printed before refresh: old content redrawn"
        live.refresh
        c.printAll #[.text (Text.new "text object"), .str "and string"] },
  { name := "live_transient", width := 40, run := fun c => do
      (← newLive c (some "transient\ncontent") (transient := true)).withLive fun live => do
        c.print "above"
        live.update "one line" (refresh := true) },
  { name := "live_no_initial", width := 40, run := fun c => do
      (← newLive c).withLive fun live => do
        c.print "no renderable yet"
        live.update (Tree.new "tree") (refresh := true)
      let live ← newLive c
      live.start
      live.start
      live.stop
      live.stop },
  { name := "live_overflow", width := 30, height := 5, run := fun c => do
      for vo in [VerticalOverflowMethod.ellipsis, .crop, .visible] do
        (← newLive c (some (tall 8)) (verticalOverflow := vo)).withLive fun live => do
          live.refresh
          c.print "between"
      (← newLive c (some (tall 5)) (verticalOverflow := .ellipsis)).withLive fun live =>
        live.update (tall 6) (refresh := true) },
  { name := "live_wide", width := 20, run := fun c => do
      (← newLive c (some "a fairly long line of text that wraps at twenty")).withLive fun live => do
        live.update "中文字符的标签很宽中文字符的标签很宽" (refresh := true)
        c.print ("".pushn 'x' 30)
        live.update (Padding.new "padded" ((1, 2) : Nat × Nat) (style := "on blue")) (refresh := true) },
  { name := "live_screen", width := 24, height := 6, run := fun c => do
      (← newLive c (some "on the alt screen") (screen := true)).withLive fun live => do
        live.update "updated\nscreen" (refresh := true)
        c.print "printed on alt screen"
        live.update (tall 10) (refresh := true) },
  { name := "live_nested", width := 40, run := fun c => do
      (← newLive c (some "outer")).withLive fun outer => do
        (← newLive c (some "inner")).withLive fun inner => do
          inner.update "inner 2" (refresh := true)
          c.print "print while nested"
          outer.update "outer 2" (refresh := true)
        outer.refresh
        (← newLive c (some "transient inner") (transient := true)).withLive fun inner2 => inner2.refresh
        outer.refresh },
  { name := "live_get_renderable", width := 40, run := fun c => do
      let n ← IO.mkRef 0
      let get : IO Renderable := do
        n.modify (· + 1)
        return .str s!"call {← n.get}"
      let live ← Live.new (console := some c) (autoRefresh := false) (getRenderable := some get)
      live.withLive fun live => do
        live.refresh
        c.print "printed"
        live.refresh },
  { name := "live_redirect", width := 40, run := fun c => do
      (← newLive c (some "live display")).withLive fun _ => do
        IO.println "from print"
        IO.println "\x1b[1;31mansi bold red\x1b[0m plain \x1b[4munder\x1b[24mline"
        IO.println "\x1b[38;5;208mcolor 208\x1b[0m \x1b[48;2;10;20;30mtruecolor bg\x1b[0m"
        pyPrint "\x1b]8;;http://example.org\x1b\\link\x1b]8;;\x1b\\ after"
        pyPrint "multi\nline"
        let out ← IO.getStdout
        out.putStr "partial "
        out.putStr "line\nand more\n"
        out.putStr "unterminated [b]markup[/b]"
        out.flush
        IO.eprintln "to stderr"
        pyPrint "carriage\rreturn" },
  { name := "live_not_terminal", width := 40, forceTerminal := false, run := fun c => do
      (← newLive c (some "not a terminal")).withLive fun live => do
        live.update "updated" (refresh := true)
        c.print "printed"
      (← newLive c (some "transient") (transient := true)).withLive fun _ => c.print "printed 2" },
  { name := "live_render", width := 30, height := 5, run := fun c => do
      let mut lr := LiveRender.new (Text.new "one\ntwo\nthree") (style := "bold")
      c.control [lr.positionCursor]
      lr ← printLR c lr
      c.control [lr.positionCursor]
      c.control [lr.restoreCursor]
      lr := lr.setRenderable "x"
      lr ← printLR c lr
      c.control [lr.positionCursor]
      c.control [lr.restoreCursor]
      c.print (toString lr.lastRenderHeight)
      let mut lr3 := LiveRender.new (tall 10) (verticalOverflow := .crop)
      lr3 ← printLR c lr3
      c.print (toString lr3.lastRenderHeight)
      lr3 ← printLR c { lr3 with verticalOverflow := .ellipsis }
      c.print (toString lr3.lastRenderHeight)
      lr3 ← printLR c { lr3 with verticalOverflow := .visible }
      c.print (toString lr3.lastRenderHeight)
      c.control [lr3.positionCursor]
      let _ ← printLR c (LiveRender.new "" (style := "on red"))
      let _ ← printLR c (LiveRender.new (Text.new "styled") (style := "italic red")) },
  { name := "live_status", width := 40, run := fun c => do
      let c ← ticking c
      let status ← Status.new "Working..." (console := some c) (autoRefresh := false)
      status.start
      status.refresh
      status.refresh
      status.update (status := some "Still working [bold]hard[/]")
      status.refresh
      c.print "log line"
      status.update (spinner := some "arc") (spinnerStyle := some "red") (speed := some 2.0)
      status.refresh
      status.update (speed := some 0.5)
      status.refresh
      status.refresh
      status.stop },
  { name := "live_status_console", width := 30, run := fun c => do
      let c ← ticking c (start := 5.0) (step := 0.37)
      let status ← Status.new "[magenta]Loading[/]" (console := some c) (spinner := "bouncingBall")
        (spinnerStyle := "bold blue") (speed := 1.5) (autoRefresh := false)
      status.start
      for _ in [0:4] do status.refresh
      status.update (status := some (Group.new [.str "group status", .str "second line"]))
      status.refresh
      status.update (spinner := some "dots") (status := some (Text.new "text status" (style := "green")))
      status.stop
      c.print (← status.toRenderable) },
  { name := "live_status_narrow", width := 12, run := fun c => do
      let c ← ticking c
      let status ← Status.new "a status message that wraps" (console := some c) (spinner := "material")
        (autoRefresh := false)
      status.start
      status.refresh
      status.update (status := some (Group.new [.str "grouped text that wraps too"]))
      status.refresh
      status.stop },
  { name := "live_progress_like", width := 40, run := fun c => do
      let done ← IO.mkRef 0
      let time ← IO.mkRef 0.0
      let get : IO Renderable := do
        let d ← done.get
        let bar : ProgressBar := { total := some 10, completed := d.toFloat, width := some 20 }
        let pulse : ProgressBar := { total := none, width := some 20, animationTime := some (← time.get) }
        return Group.toRenderable (Group.new [.text (Text.new s!"{d}/10"), bar, pulse])
      let live ← Live.new (console := some c) (autoRefresh := false) (getRenderable := some get) (transient := true)
      live.withLive fun live => do
        for i in [0, 3, 6, 9] do
          done.set i
          time.set (i.toFloat * 0.13)
          live.refresh
          if i == 6 then c.print "[green]halfway[/green]" },
  { name := "live_not_interactive", width := 40, run := fun c => do
      let c := { c with isInteractive := false }
      (← newLive c (some "terminal, not interactive")).withLive fun live => do
        live.update "updated" (refresh := true)
        c.print "printed" },
  { name := "live_status_style", width := 40, run := fun c => do
      let c ← ticking c (start := 0.0) (step := 0.05)
      let status ← Status.new "styles" (console := some c) (spinner := "toggle4") (autoRefresh := false)
      status.start
      status.refresh
      status.update (spinnerStyle := some "bold magenta")
      status.refresh
      status.update (status := some "")
      status.refresh
      status.update (spinnerStyle := some "")
      status.refresh
      status.stop },
  { name := "live_print_style_justify", width := 40, run := fun c => do
      (← Live.new (some "display line") (console := some c) (autoRefresh := false)).withLive fun live => do
        c.print "printed red" (style := some "red")
        c.print "right" (justify := some .right)
        c.print "[b]both[/b]" (style := some "on blue") (justify := some .center)
        live.update "updated" (refresh := true) }
]

end Tests.Parity.Live
