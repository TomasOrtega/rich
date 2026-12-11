import Rich.ConsoleBase

/-!
# Containers and simple renderables

`Group`, `Renderables`, `NewLine`, `Styled`, `Constrain`, `Align`,
`VerticalCenter`, `Segments`, `SegmentLines` and renderable `Lines`/`Control`
(rich `console.Group`, `containers.py`, `styled.py`, `constrain.py`,
`align.py`, `segment.Segments`).
-/

namespace Rich

instance : ToRenderable Lines where
  toRenderable l := .custom {
    render := fun c o => l.lines.foldl (fun acc t => acc ++ c.renderChild (.text t) o) #[] }
instance : Coe Lines Renderable := ⟨ToRenderable.toRenderable⟩

instance : ToRenderable Control where
  toRenderable ctl := Renderable.ofSegments (if ctl.segment.text.isEmpty then #[] else #[ctl.segment])

/-- Renders a group of renderables one after another (rich `Group`). -/
structure Group where
  renderables : Array Renderable
  /-- Fit to the widest renderable when measured (otherwise take all available width). -/
  fit : Bool := true
  deriving Inhabited

namespace Group
def new (renderables : List Renderable) (fit := true) : Group := ⟨renderables.toArray, fit⟩
def toRenderable (g : Group) : Renderable := .custom {
  render := fun c o => g.renderables.foldl (fun acc r => acc ++ c.renderChild r o) #[]
  measure := some fun c o =>
    if g.fit then c.measureRenderables o g.renderables else ⟨o.maxWidth, o.maxWidth⟩ }
instance : ToRenderable Group := ⟨toRenderable⟩
instance : Coe Group Renderable := ⟨toRenderable⟩
end Group

/-- A list of renderables (rich `containers.Renderables`). -/
structure Renderables where
  renderables : Array Renderable := #[]
  deriving Inhabited

namespace Renderables
def append (r : Renderables) (x : Renderable) : Renderables := ⟨r.renderables.push x⟩
def toRenderable (rs : Renderables) : Renderable := .custom {
  render := fun c o => rs.renderables.foldl (fun acc r => acc ++ c.renderChild r o) #[]
  measure := some fun c o =>
    if rs.renderables.isEmpty then ⟨1, 1⟩ else
    let ms := rs.renderables.map (c.measure · (some o))
    ⟨ms.foldl (fun a m => max a m.minimum) 0, ms.foldl (fun a m => max a m.maximum) 0⟩ }
instance : ToRenderable Renderables := ⟨toRenderable⟩
instance : Coe Renderables Renderable := ⟨toRenderable⟩
end Renderables

/-- One or more blank lines (rich `NewLine`). -/
structure NewLine where
  count : Nat := 1
  deriving Inhabited

namespace NewLine
def toRenderable (n : NewLine) : Renderable := Renderable.ofSegments #[Segment.plain ("".pushn '\n' n.count)]
instance : ToRenderable NewLine := ⟨toRenderable⟩
instance : Coe NewLine Renderable := ⟨toRenderable⟩
end NewLine

/-- Apply a style to a renderable (rich `Styled`). -/
structure Styled where
  renderable : Renderable
  style : StyleLike
  deriving Inhabited

namespace Styled
def toRenderable (s : Styled) : Renderable := .custom {
  render := fun c o => Segment.applyStyle (c.render s.renderable (some o)) (some (c.getStyle s.style))
  measure := some fun c o => c.measure s.renderable (some o) }
instance : ToRenderable Styled := ⟨toRenderable⟩
instance : Coe Styled Renderable := ⟨toRenderable⟩
end Styled

/-- Constrain the width of a renderable (rich `Constrain`). -/
structure Constrain where
  renderable : Renderable
  width : Option Nat := some 80
  deriving Inhabited

namespace Constrain
def toRenderable (k : Constrain) : Renderable := .custom {
  render := fun c o => match k.width with
    | none => c.renderChild k.renderable o
    | some w => c.render k.renderable (some (o.updateWidth (min w o.maxWidth)))
  measure := some fun c o =>
    let o := match k.width with | some w => o.updateWidth w | none => o
    c.measure k.renderable (some o) }
instance : ToRenderable Constrain := ⟨toRenderable⟩
instance : Coe Constrain Renderable := ⟨toRenderable⟩
end Constrain

/-- Align a renderable horizontally and optionally vertically (rich `Align`). -/
structure Align where
  renderable : Renderable
  align : AlignMethod := .left
  style : Option StyleLike := none
  vertical : Option VerticalAlignMethod := none
  pad : Bool := true
  width : Option Nat := none
  height : Option Nat := none
  deriving Inhabited

namespace Align

def left (r : Renderable) (style : Option StyleLike := none) (vertical : Option VerticalAlignMethod := none)
    (pad := true) (width height : Option Nat := none) : Align := { renderable := r, align := .left, style, vertical, pad, width, height }
def center (r : Renderable) (style : Option StyleLike := none) (vertical : Option VerticalAlignMethod := none)
    (pad := true) (width height : Option Nat := none) : Align := { renderable := r, align := .center, style, vertical, pad, width, height }
def right (r : Renderable) (style : Option StyleLike := none) (vertical : Option VerticalAlignMethod := none)
    (pad := true) (width height : Option Nat := none) : Align := { renderable := r, align := .right, style, vertical, pad, width, height }

def render (a : Align) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let width := (c.measure a.renderable (some o)).maximum
  let cw := match a.width with | none => width | some w => min width w
  let rendered := c.render (Constrain.toRenderable ⟨a.renderable, some cw⟩) (some (o.update (height := some none)))
  let lines0 := Segment.splitLines rendered
  let (width, height) := Segment.getShape lines0
  let lines := Segment.setShape lines0 width (some height)
  let newLine := Segment.line
  let excess : Int := (o.maxWidth : Int) - width
  let style : Option Style := a.style.map (c.getStyle ·)
  let mut segs : Array Segment := #[]
  if excess ≤ 0 then
    for line in lines do segs := segs ++ line |>.push newLine
  else
    let excess := excess.toNat
    match a.align with
    | .left =>
      for line in lines do
        segs := segs ++ line
        if a.pad then segs := segs.push ⟨"".pushn ' ' excess, style, none⟩
        segs := segs.push newLine
    | .center =>
      let left := excess / 2
      for line in lines do
        if left > 0 then segs := segs.push ⟨"".pushn ' ' left, style, none⟩
        segs := segs ++ line
        if a.pad then segs := segs.push ⟨"".pushn ' ' (excess - left), style, none⟩
        segs := segs.push newLine
    | .right =>
      for line in lines do
        segs := segs.push ⟨"".pushn ' ' excess, style, none⟩
        segs := segs ++ line |>.push newLine
  let blankLine : Segment :=
    if a.pad then ⟨"".pushn ' ' (a.width.getD o.maxWidth) ++ "\n", style, none⟩ else Segment.line
  let blanks (n : Int) : Array Segment := if n > 0 then Array.replicate n.toNat blankLine else #[]
  let verticalHeight := a.height <|> o.height
  match a.vertical, verticalHeight with
  | some v, some vh =>
    let vh : Int := vh
    let h : Int := height
    match v with
    | .top => segs := segs ++ blanks (vh - h)
    | .middle =>
      let top := Int.fdiv (vh - h) 2
      segs := blanks top ++ segs ++ blanks (vh - top - h)
    | .bottom => segs := blanks (vh - h) ++ segs
  | _, _ => pure ()
  if let some st := a.style then
    let s := c.getStyle st
    if !s.isNull then segs := Segment.applyStyle segs (some s)
  return segs

def toRenderable (a : Align) : Renderable := .custom {
  render := a.render
  measure := some fun c o => c.measure a.renderable (some o) }
instance : ToRenderable Align := ⟨toRenderable⟩
instance : Coe Align Renderable := ⟨toRenderable⟩
end Align

/-- Vertically center a renderable (rich `VerticalCenter`). -/
structure VerticalCenter where
  renderable : Renderable
  style : Option StyleLike := none
  deriving Inhabited

namespace VerticalCenter
def toRenderable (v : VerticalCenter) : Renderable := .custom {
  render := fun c o => Id.run do
    let style := v.style.map (c.getStyle ·)
    let lines := c.renderLines v.renderable (some (o.update (height := some none))) (pad := false)
    let (width, _) := Segment.getShape lines
    let newLine := Segment.line
    let height := o.height.getD o.size.height
    let top : Int := Int.fdiv ((height : Int) - lines.size) 2
    let bottom : Int := (height : Int) - top - lines.size
    let blank : Segment := ⟨"".pushn ' ' width, style, none⟩
    let mut segs : Array Segment := #[]
    if top > 0 then for _ in [0:top.toNat] do segs := segs.push blank |>.push newLine
    for line in lines do segs := segs ++ line |>.push newLine
    if bottom > 0 then for _ in [0:bottom.toNat] do segs := segs.push blank |>.push newLine
    return segs
  measure := some fun c o => c.measure v.renderable (some o) }
instance : ToRenderable VerticalCenter := ⟨toRenderable⟩
instance : Coe VerticalCenter Renderable := ⟨toRenderable⟩
end VerticalCenter

/-- Render fixed segments, optionally one per line (rich `Segments`). -/
structure Segments where
  segments : Array Segment
  newLines : Bool := false

namespace Segments
def toRenderable (s : Segments) : Renderable :=
  Renderable.ofSegments (if s.newLines then (s.segments.map fun seg => #[seg, Segment.line]).flatten else s.segments)
instance : ToRenderable Segments := ⟨toRenderable⟩
instance : Coe Segments Renderable := ⟨toRenderable⟩
end Segments

/-- Render lines of segments (rich `SegmentLines`). -/
structure SegmentLines where
  lines : Array (Array Segment)
  newLines : Bool := false

namespace SegmentLines
def toRenderable (s : SegmentLines) : Renderable :=
  Renderable.ofSegments (if s.newLines then (s.lines.map (·.push Segment.line)).flatten else s.lines.flatten)
instance : ToRenderable SegmentLines := ⟨toRenderable⟩
instance : Coe SegmentLines Renderable := ⟨toRenderable⟩
end SegmentLines

end Rich
