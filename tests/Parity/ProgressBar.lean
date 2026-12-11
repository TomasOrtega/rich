import tests.Harness
import Rich.ProgressBar

namespace Tests.Parity.ProgressBar
open Rich

def standardBars (c : Console) : IO Unit := do
  for completed in [0, 33, 50, 51, 100, 150, -5] do
    c.print ({ total := some 100, completed, width := some 30 } : ProgressBar)

/-- Python's repr of `percentage_completed` (`min(100, …)` returns the int 100 when capped). -/
def pctRepr : Option Float → String
  | none => "None"
  | some v => if v >= 100 then "100" else v.pyRepr

def cases : Array Case := #[
  { name := "progress_bar_basic", width := 40, run := standardBars },
  { name := "progress_bar_partial", width := 40, run := fun c => do
      for i in [0:41] do
        c.print ({ total := some 40, completed := i.toFloat, width := some 20 } : ProgressBar)
      c.print ({ total := some 7, completed := 3.3, width := some 17 } : ProgressBar)
      c.print ({ total := some 0, completed := 0, width := some 10 } : ProgressBar)
      c.print ({ total := some 0.5, completed := 0.25, width := some 10 } : ProgressBar) },
  { name := "progress_bar_width", width := 40, run := fun c => do
      for w in [none, some 60, some 0, some 1, some 2] do
        c.print ({ total := some 100, completed := 40, width := w } : ProgressBar) },
  { name := "progress_bar_styles", width := 40, run := fun c => do
      let kw : ProgressBar := { style := "blue", completeStyle := "bold yellow", finishedStyle := "green on white",
                                pulseStyle := "red", width := some 20 }
      c.print { kw with total := some 100, completed := 30 }
      c.print { kw with total := some 100, completed := 100 }
      c.print { kw with total := some 100, completed := 30, pulse := true, animationTime := some 0.0 }
      c.print ({ total := some 100, completed := 30, width := some 20, style := .style (Style.new (color := some (Color.parse! "cyan"))),
                 completeStyle := .style (Style.new (bold := some true)) } : ProgressBar)
      c.print ({ total := none, width := some 20, style := "none", pulseStyle := "none", animationTime := some 0.0 } : ProgressBar)
      c.print ({ total := none, width := some 20, style := "on red", pulseStyle := "#00ff00", animationTime := some 0.0 } : ProgressBar) },
  { name := "progress_bar_pulse", width := 50, run := fun c => do
      for t in [0.0, 0.05, 0.1, 0.5, 1.0, 1.234, 2.0, 10.0, 123.456] do
        c.print ({ pulse := true, width := some 45, animationTime := some t } : ProgressBar)
      for t in [0.0, 0.3] do
        for w in [7, 20, 41] do
          c.print ({ total := none, width := some w, animationTime := some t } : ProgressBar)
      c.print ({ total := none, animationTime := some (-3.7) } : ProgressBar) },
  { name := "progress_bar_no_total", width := 40, run := fun c => do
      c.print ({ total := none, completed := 50, width := some 30, animationTime := some 0.0 } : ProgressBar)
      let p : ProgressBar := { total := none, width := some 30, animationTime := some 0.0 }
      let p := p.update 10
      c.print p
      let p := p.update 10 (total := some 20)
      c.print p
      let p := p.update 20
      c.print p },
  { name := "progress_bar_standard_colors", width := 40, colorSystem := some "standard", run := fun c => do
      standardBars c
      c.print ({ total := none, width := some 30, animationTime := some 0.5 } : ProgressBar) },
  { name := "progress_bar_256_colors", width := 40, colorSystem := some "256", run := fun c => do
      standardBars c
      c.print ({ total := none, width := some 30, animationTime := some 0.5 } : ProgressBar) },
  { name := "progress_bar_no_color_system", width := 40, colorSystem := none, run := fun c => do
      standardBars c
      c.print ({ total := none, width := some 30, animationTime := some 0.5 } : ProgressBar) },
  { name := "progress_bar_no_color", width := 40, run := fun c => do
      let c := { c with noColor := true }
      standardBars c
      c.print ({ total := none, width := some 30, animationTime := some 0.5 } : ProgressBar) },
  { name := "progress_bar_legacy", width := 40, legacyWindows := true, run := fun c => do
      standardBars c
      c.print ({ total := none, width := some 30, animationTime := some 0.5 } : ProgressBar) },
  { name := "progress_bar_ascii", width := 40, run := fun c => do
      let c := { c with encoding := "ascii" }
      standardBars c
      c.print ({ total := none, width := some 30, animationTime := some 0.5 } : ProgressBar) },
  { name := "progress_bar_measure", width := 40, run := fun c => do
      for p in [({} : ProgressBar), { width := some 12 }, { width := some 70 }] do
        let m := c.measure p (some c.options)
        c.print s!"{m.minimum} {m.maximum}"
      c.print (pctRepr ({ total := some 200, completed := 50 } : ProgressBar).percentageCompleted) (markup := some false)
      c.print (pctRepr ({ total := none } : ProgressBar).percentageCompleted) (markup := some false)
      c.print (pctRepr ({ total := some 10, completed := 20 } : ProgressBar).percentageCompleted) (markup := some false)
      c.print (pctRepr ({ total := some 3, completed := 1 } : ProgressBar).percentageCompleted) (markup := some false) }
]

end Tests.Parity.ProgressBar
