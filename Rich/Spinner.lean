import Rich.Console
import Rich.Padding
import Rich.PyRepr
import Rich.Data.Spinners

/-!
# Spinner

An animated spinner with optional text (rich `spinner.py`). The spinner frames come from
`Rich.Data.spinnersBlob` (rich `_spinners.py`); see `SPINNERS` / `spinnerNames`.

```lean
let s := Spinner.new "dots" "Working..."
let (frame, s) := s.render 1000.0    -- renderable for time 1000.0 and the updated spinner
console.print frame
```

## Differences from Python

* Python's `Spinner` is mutable: `render(time)` records the start time and applies a pending
  speed change. Here `Spinner.render` returns the renderable *and* the updated spinner, and
  `Spinner.update` returns a new spinner.
* Lean render functions are pure, so they can't read the console clock. `Spinner.toRenderable`
  shows the frame for the spinner's start time (what a freshly created spinner shows in
  Python). To animate, call `render` with a time (e.g. `← console.getTime`), or use `Status`
  / `Live.updateDynamic`, which render the spinner at the console time on every refresh.
* `measure` renders at time 0 as rich does, but does not record that time as the start time.
-/

namespace Rich

/-- Frames and interval (milliseconds) of a spinner (rich `_spinners.SPINNERS` entry). -/
structure SpinnerData where
  interval : Float
  frames : Array String
  deriving Inhabited

private def parseSpinners (blob : String) : Array (String × SpinnerData) := Id.run do
  let mut out := #[]
  for line in blob.splitOn "\n" do
    match line.splitOn "\t" with
    | [name, interval, frames] =>
      let iv := (interval.toNat?.getD 100).toFloat
      out := out.push (name, { interval := iv, frames := (frames.splitOn "\x1f").toArray })
    | _ => pure ()
  return out

/-- All spinners in rich's definition order (rich `SPINNERS`). -/
def SPINNERS : Thunk (Array (String × SpinnerData)) := Thunk.mk fun _ => parseSpinners Rich.Data.spinnersBlob

/-- Names of all spinners, in rich's order. -/
def spinnerNames : Array String := SPINNERS.get.map (·.1)

/-- Look up a spinner by name. -/
def getSpinnerData? (name : String) : Option SpinnerData :=
  (SPINNERS.get.find? (·.1 == name)).map (·.2)

/-- Python's `int(x)` (truncate towards zero). -/
private def truncFloat (x : Float) : Int :=
  if x < 0 then -((-x).floor.toUInt64.toNat : Int) else (x.floor.toUInt64.toNat : Int)

/-! ### The two-column grid rich uses for a spinner with a non-text renderable

rich renders `Table.grid(padding=1)` with one row `(frame, renderable)`. This is that table,
specialised: cells are wrapped in `Padding` (right padding 1 on the frame column, none on
the last column), column widths are computed as `Table._calculate_column_widths` does. -/

private def gridSum (xs : Array Nat) : Nat := xs.foldl (· + ·) 0

private def gridMeasureColumn (c : Console) (o : ConsoleOptions) (cell : Renderable) : Measurement :=
  if o.maxWidth < 1 then ⟨0, 0⟩ else
  let m := c.measure cell (some o)
  (Measurement.mk m.minimum m.maximum).withMaximum o.maxWidth

private def gridCollapseWidths (widths : Array Nat) (maxWidth : Nat) : Array Nat := Id.run do
  let mut widths := widths
  let mut total := gridSum widths
  let mut excess : Int := (total : Int) - maxWidth
  while total > 0 && excess > 0 do
    let maxColumn := widths.foldl max 0
    let secondMax := widths.foldl (fun acc w => max acc (if w != maxColumn then w else 0)) 0
    let diff := maxColumn - secondMax
    let ratios := widths.map fun w => if w == maxColumn then 1 else 0
    if !(ratios.any (· != 0)) || diff == 0 then break
    let maxReduce := Array.replicate widths.size (min excess.toNat diff)
    widths := ratioReduce excess.toNat ratios maxReduce widths
    total := gridSum widths
    excess := (total : Int) - maxWidth
  return widths

private def gridColumnWidths (c : Console) (o : ConsoleOptions) (cells : Array Renderable) : Array Nat := Id.run do
  let maxWidth := o.maxWidth
  let ranges := cells.map (gridMeasureColumn c o)
  let mut widths := ranges.map fun r => if r.maximum == 0 then 1 else r.maximum
  let tableWidth := gridSum widths
  if tableWidth > maxWidth then
    widths := gridCollapseWidths widths maxWidth
    let tw := gridSum widths
    if tw > maxWidth then
      widths := ratioReduce (tw - maxWidth) (Array.replicate widths.size 1) widths widths
    widths := (widths.zip cells).map fun (w, cell) => (gridMeasureColumn c (o.updateWidth w) cell).maximum
  return widths

private def gridCells (frame : Text) (r : Renderable) : Array Renderable :=
  #[Padding.toRenderable { renderable := .text frame, right := 1 }, Padding.toRenderable { renderable := r }]

private def gridRender (cells : Array Renderable) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let widths := gridColumnWidths c (o.updateWidth o.maxWidth) cells
  let tableWidth := gridSum widths
  let renderOptions := o.update (width := some tableWidth) (highlight := some (some false)) (height := some none)
  let mut rendered : Array (Array (Array Segment)) := #[]
  for (w, cell) in widths.zip cells do
    let ro := renderOptions.update (width := some w) (justify := some (some .left)) (noWrap := some (some false))
      (overflow := some (some .ellipsis)) (height := some none) (highlight := some (some false))
    rendered := rendered.push (c.renderLines cell (some ro) (style := some Style.null))
  let maxHeight := rendered.foldl (fun acc l => max acc l.size) 1
  let rowHeight := rendered.foldl (fun acc l => max acc l.size) 0
  let shaped := (widths.zip rendered).map fun (w, lines) =>
    Segment.setShape (Segment.alignTop lines w rowHeight Style.null) w (some maxHeight)
  let mut out : Array Segment := #[]
  for lineNo in [0:maxHeight] do
    for cell in shaped do
      out := out ++ (cell[lineNo]?.getD #[])
    out := out.push Segment.line
  return out

private def gridMeasure (cells : Array Renderable) (c : Console) (o : ConsoleOptions) : Measurement :=
  let maxWidth := gridSum (gridColumnWidths c (o.updateWidth o.maxWidth) cells)
  let ms := cells.map (gridMeasureColumn c (o.updateWidth maxWidth))
  ⟨ms.foldl (· + ·.minimum) 0, ms.foldl (· + ·.maximum) 0⟩

/-- A spinner animation with optional text (rich `Spinner`). -/
structure Spinner where
  name : String
  /-- Text or renderable shown to the right of the spinner (strings are converted with
  `Text.fromMarkup` by `Spinner.new`). -/
  text : Renderable := .text Text.empty
  frames : Array String
  /-- Milliseconds per frame. -/
  interval : Float
  startTime : Option Float := none
  style : Option StyleLike := none
  speed : Float := 1.0
  frameNoOffset : Float := 0.0
  updateSpeed : Float := 0.0
  deriving Inhabited

namespace Spinner

private def convertText : Renderable → Renderable
  | .str s => .text (Text.fromMarkup s)
  | r => r

/-- Python truthiness of the spinner text. -/
private def textIsTruthy : Renderable → Bool
  | .str s => !s.isEmpty
  | .text t => !t.isEmpty
  | .custom _ => true

/-- Create a spinner (rich `Spinner(name, text, style=…, speed=…)`); fails for unknown names. -/
def new? (name : String) (text : Renderable := "") (style : Option StyleLike := none) (speed : Float := 1.0) :
    Except String Spinner :=
  match getSpinnerData? name with
  | none => .error s!"no spinner called {PyRepr.pyStrRepr name}"
  | some d => .ok { name, text := convertText text, frames := d.frames, interval := d.interval, style, speed }

/-- Create a spinner (rich `Spinner(...)`). Panics if there is no spinner called `name`
(rich raises `KeyError`); use `new?` to handle that case. -/
def new (name : String) (text : Renderable := "") (style : Option StyleLike := none) (speed : Float := 1.0) : Spinner :=
  match new? name text style speed with
  | .ok s => s
  | .error e => panic! e

/-- The frame index shown at `time` (without changing the spinner). -/
def frameIndex (s : Spinner) (time : Float) : Nat :=
  let start := s.startTime.getD time
  let frameNo := (time - start) * s.speed / (s.interval / 1000.0) + s.frameNoOffset
  if s.frames.isEmpty then 0 else (truncFloat frameNo % (s.frames.size : Int)).toNat

/-- Render the spinner at a time in seconds (rich `Spinner.render`). Returns the renderable
and the updated spinner (start time recorded, pending speed change applied). -/
def render (s : Spinner) (time : Float) : Renderable × Spinner :=
  let s := if s.startTime.isNone then { s with startTime := some time } else s
  let start := s.startTime.getD time
  let frameNo := (time - start) * s.speed / (s.interval / 1000.0) + s.frameNoOffset
  let idx := if s.frames.isEmpty then 0 else (truncFloat frameNo % (s.frames.size : Int)).toNat
  let style : StyleLike := match s.style with
    | some st => if st.isEmpty then .none else st
    | none => .none
  let frame := Text.new (s.frames[idx]?.getD "") (style := style)
  let s := if s.updateSpeed != 0.0 then
      { s with frameNoOffset := frameNo, startTime := some time, speed := s.updateSpeed, updateSpeed := 0.0 }
    else s
  let r : Renderable :=
    if !textIsTruthy s.text then .text frame
    else match s.text with
      | .str t => .text (Text.assemble [.text frame, .str " ", .str t])
      | .text t => .text (Text.assemble [.text frame, .str " ", .text t])
      | r@(.custom _) =>
        let cells := gridCells frame r
        .custom { render := gridRender cells, measure := some (gridMeasure cells) }
  (r, s)

/-- Update text, style or speed (rich `Spinner.update`). Empty text/style and a zero speed
mean "no change"; a new speed takes effect at the next `render`. -/
def update (s : Spinner) (text : Renderable := "") (style : Option StyleLike := none)
    (speed : Option Float := none) : Spinner := Id.run do
  let mut s := s
  if textIsTruthy text then s := { s with text := convertText text }
  if let some st := style then
    if !st.isEmpty then s := { s with style := some st }
  if let some sp := speed then
    if sp != 0.0 then s := { s with updateSpeed := sp }
  return s

/-- Minimum/maximum width (rich `Spinner.__rich_measure__`: measures the render at time 0). -/
def measure (s : Spinner) (c : Console) (o : ConsoleOptions) : Measurement :=
  c.measure (s.render 0.0).1 (some o)

/-- A renderable showing the spinner at `time`. -/
def toRenderableAt (s : Spinner) (time : Float) : Renderable :=
  .custom { render := fun c o => c.renderChild (s.render time).1 o, measure := some s.measure }

/-- A renderable showing the spinner at its start time (the first frame plus any offset). -/
def toRenderable (s : Spinner) : Renderable :=
  s.toRenderableAt (s.startTime.getD 0.0)

instance : ToRenderable Spinner := ⟨toRenderable⟩
instance : Coe Spinner Renderable := ⟨toRenderable⟩

end Spinner
end Rich
