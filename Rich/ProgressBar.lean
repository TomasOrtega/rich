import Rich.Console

/-!
# ProgressBar

A progress bar, or a pulsing animation when the total is unknown (rich `progress_bar.py`).

```lean
console.print ({ total := some 100, completed := 42, width := some 40 } : ProgressBar)
-- a pulse frame at a given time (seconds)
console.print ({ total := none, animationTime := some 1.5 } : ProgressBar)
```

Rendering is pure, so when `animationTime` is `none` the pulse is drawn for time 0 (rich reads
`time.monotonic()` there). To animate a pulse, set `animationTime` (e.g. from
`← console.getTime`) each time the bar is rendered.
-/

namespace Rich

/-- Number of segments in one pulse cycle (rich `PULSE_SIZE`). -/
def PULSE_SIZE : Nat := 20

/-- A progress bar renderable (rich `ProgressBar`). -/
structure ProgressBar where
  /-- Steps needed to complete, or `none` for an indeterminate (pulsing) bar. -/
  total : Option Float := some 100.0
  completed : Float := 0
  width : Option Nat := none
  pulse : Bool := false
  style : StyleLike := "bar.back"
  completeStyle : StyleLike := "bar.complete"
  finishedStyle : StyleLike := "bar.finished"
  pulseStyle : StyleLike := "bar.pulse"
  /-- Time in seconds for the pulse animation. -/
  animationTime : Option Float := none
  deriving Inhabited

namespace ProgressBar

/-- Percentage completed, clamped to 0–100, or `none` without a total (rich `percentage_completed`). -/
def percentageCompleted (p : ProgressBar) : Option Float :=
  p.total.map fun t =>
    let c := p.completed / t * 100.0
    min 100 (max 0.0 c)

/-- Update completed steps and optionally the total (rich `ProgressBar.update`). -/
def update (p : ProgressBar) (completed : Float) (total : Option Float := none) : ProgressBar :=
  { p with completed, total := total <|> p.total }

/-- Python's `int(x)`. -/
private def truncInt (x : Float) : Int :=
  if x < 0 then -((-x).floor.toUInt64.toNat : Int) else (x.floor.toUInt64.toNat : Int)

/-- The segments of one pulse cycle (rich `_get_pulse_segments`). -/
def getPulseSegments (foreStyle backStyle : Style) (colorSystem : Option String) (noColor : Bool)
    (ascii := false) : Array Segment := Id.run do
  let bar := if ascii then "-" else "━"
  let colorful := match colorSystem with
    | some "standard" | some "eight_bit" | some "truecolor" => true
    | _ => false
  if !colorful || noColor then
    return Array.replicate (PULSE_SIZE / 2) (Segment.styled bar foreStyle) ++
      Array.replicate (PULSE_SIZE - PULSE_SIZE / 2) (Segment.styled (if noColor then " " else bar) backStyle)
  let foreColor := match foreStyle.color with
    | some c => c.getTruecolor
    | none => ⟨255, 0, 255⟩
  let backColor := match backStyle.color with
    | some c => c.getTruecolor
    | none => ⟨0, 0, 0⟩
  let pi : Float := 3.141592653589793
  let mut segs : Array Segment := #[]
  for index in [0:PULSE_SIZE] do
    let position := index.toFloat / PULSE_SIZE.toFloat
    let fade := 0.5 + Float.cos (position * pi * 2) / 2.0
    let color := blendRgb foreColor backColor (crossFade := fade)
    segs := segs.push (Segment.styled bar (Style.new (color := some (Color.fromTriplet color))))
  return segs

/-- The pulse animation (rich `_render_pulse`). -/
def renderPulse (p : ProgressBar) (c : Console) (width : Nat) (ascii := false) : Array Segment := Id.run do
  let foreStyle := c.getStyle p.pulseStyle (default := some "white")
  let backStyle := c.getStyle p.style (default := some "black")
  let pulseSegments := getPulseSegments foreStyle backStyle c.colorSystemName c.noColor ascii
  let segmentCount := pulseSegments.size
  if segmentCount == 0 then return #[]
  let currentTime := p.animationTime.getD 0.0
  let mut segments : Array Segment := #[]
  for _ in [0:width / segmentCount + 2] do segments := segments ++ pulseSegments
  let offset := (truncInt (-currentTime * 15) % (segmentCount : Int)).toNat
  return segments.extract offset (offset + width)

/-- Render the bar (rich `ProgressBar.__rich_console__`). -/
def render (p : ProgressBar) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let width := min (match p.width with | some w => if w == 0 then o.maxWidth else w | none => o.maxWidth) o.maxWidth
  let ascii := o.legacyWindows || o.asciiOnly
  let shouldPulse := p.pulse || p.total.isNone
  if shouldPulse then return p.renderPulse c width ascii
  let total := p.total.getD 0
  let completed := min total (max 0 p.completed)
  let bar := if ascii then "-" else "━"
  let halfBarRight := if ascii then " " else "╸"
  let halfBarLeft := if ascii then " " else "╺"
  let completeHalves : Nat :=
    if total != 0 then (truncInt (width.toFloat * 2 * completed / total)).toNat else width * 2
  let barCount := completeHalves / 2
  let halfBarCount := completeHalves % 2
  let style := c.getStyle p.style
  let isFinished := p.completed >= total
  let completeStyle := c.getStyle (if isFinished then p.finishedStyle else p.completeStyle)
  let mut out : Array Segment := #[]
  if barCount != 0 then out := out.push (Segment.styled (strRepeat bar barCount) completeStyle)
  if halfBarCount != 0 then out := out.push (Segment.styled (strRepeat halfBarRight halfBarCount) completeStyle)
  if !c.noColor then
    let mut remainingBars : Int := (width : Int) - barCount - halfBarCount
    if remainingBars != 0 && c.colorSystem.isSome then
      if halfBarCount == 0 && barCount != 0 then
        out := out.push (Segment.styled halfBarLeft style)
        remainingBars := remainingBars - 1
      if remainingBars != 0 then
        out := out.push (Segment.styled (strRepeat bar remainingBars.toNat) style)
  return out

def measure (p : ProgressBar) (_c : Console) (o : ConsoleOptions) : Measurement :=
  match p.width with
  | some w => ⟨w, w⟩
  | none => ⟨4, o.maxWidth⟩

def toRenderable (p : ProgressBar) : Renderable := .custom { render := p.render, measure := some p.measure }
instance : ToRenderable ProgressBar := ⟨toRenderable⟩
instance : Coe ProgressBar Renderable := ⟨toRenderable⟩

end ProgressBar
end Rich
