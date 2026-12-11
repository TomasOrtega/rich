import tests.Harness
import Rich.Spinner

namespace Tests.Parity.Spinner
open Rich

/-- Render a spinner at each time, printing the frames and threading the state. -/
def printFrames (c : Console) (s : Spinner) (times : List Float) : IO Spinner := do
  let mut s := s
  for t in times do
    let (r, s') := s.render t
    s := s'
    c.print r
  return s

def printMeasure (c : Console) (r : Renderable) (o : ConsoleOptions) : IO Unit := do
  let m := c.measure r (some o)
  c.print s!"{m.minimum} {m.maximum}"

def cases : Array Case := #[
  { name := "spinner_all", width := 60, run := fun c => do
      for name in spinnerNames do
        let s := (Spinner.new name (text := name)).render 0.0 |>.2
        let _ ← printFrames c s [0.0, 0.25, 1.3, 7.77] },
  { name := "spinner_print", width := 40, run := fun c => do
      c.print (Spinner.new "dots")
      c.print (Spinner.new "dots" (text := "[bold]Loading[/bold] stuff") (style := some "red"))
      c.print (Spinner.new "line" (text := Text.new "Text object" (style := "blue"))
        (style := some (.style (Style.new (bold := some true)))))
      c.print (Spinner.new "arc" (text := "fast") (speed := 2.5))
      c.print (Spinner.new "earth" (text := "wide emoji frames"))
      c.print (Spinner.new "dots" (text := "a long status text that will need to wrap at this width")) },
  { name := "spinner_frames", width := 40, run := fun c => do
      let _ ← printFrames c (Spinner.new "dots" (text := "frames") (style := some "cyan"))
        ((List.range 25).map fun i => 100.0 + i.toFloat * 0.04)
      let _ ← printFrames c (Spinner.new "bouncingBar" (speed := 0.5)) ((List.range 12).map fun i => i.toFloat * 0.1)
      let _ ← printFrames c { Spinner.new "star" with startTime := some 50.0 } [10.0, 50.123] },
  { name := "spinner_update", width := 40, run := fun c => do
      let mut s := Spinner.new "dots" (text := "before")
      s ← printFrames c s [0.0, 0.5]
      s := s.update (text := "after [i]update[/i]") (style := some "magenta") (speed := some 3.0)
      s ← printFrames c s [0.6, 0.7, 1.0]
      s := s.update (text := "") (style := none)
      s ← printFrames c s [1.2]
      s := s.update (text := Text.new "text object" (style := "green"))
      s ← printFrames c s [1.3]
      s := s.update (speed := some 0.5)
      let _ ← printFrames c s [1.4, 2.0] },
  { name := "spinner_renderable_text", width := 40, run := fun c => do
      c.print (Spinner.new "dots" (text := Group.new [.str "line one", .str "line two"]))
      c.print (Spinner.new "line" (text := Padding.new "padded" ((0, 2) : Nat × Nat) (style := "on blue"))
        (style := some "yellow"))
      c.print (Spinner.new "dots" (text := Align.right (.str "right")))
      c.print (Spinner.new "pong" (text := Group.new [.str "a long text inside a group that will wrap", .str "short"])) },
  { name := "spinner_renderable_narrow", width := 12, run := fun c => do
      c.print (Spinner.new "dots" (text := Group.new [.str "a long text inside a group that will wrap"]))
      c.print (Spinner.new "shark" (text := Group.new [.str "wrap me please"]))
      c.print (Spinner.new "dots" (text := "plain text wraps here")) },
  { name := "spinner_measure", width := 40, run := fun c => do
      for s in [Spinner.new "dots", Spinner.new "dots" (text := "hello world"), Spinner.new "pong" (text := "x"),
                Spinner.new "dots" (text := Group.new [.str "group text", .str "more"]), Spinner.new "material"] do
        printMeasure c s c.options
      printMeasure c (Spinner.new "dots" (text := "hello world")) (c.options.updateWidth 8) },
  { name := "spinner_unknown", width := 40, run := fun c => do
      match Spinner.new? "not-a-spinner" with
      | .error e => c.print e (markup := some false)
      | .ok _ => c.print "unexpected" }
]

end Tests.Parity.Spinner
