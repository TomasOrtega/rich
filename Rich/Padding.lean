import Rich.ConsoleBase

/-!
# Padding

Port of `rich.padding`: draw space around a renderable.
-/

namespace Rich

/-- Padding on each side, in CSS order (rich `PaddingDimensions`). Coerces from a `Nat`
(all sides), a pair `(vertical, horizontal)` and a 4-tuple `(top, right, bottom, left)`. -/
structure PaddingDimensions where
  top : Nat := 0
  right : Nat := 0
  bottom : Nat := 0
  left : Nat := 0
  deriving Inhabited, BEq, Repr

namespace PaddingDimensions
def all (n : Nat) : PaddingDimensions := ⟨n, n, n, n⟩
instance : OfNat PaddingDimensions n := ⟨all n⟩
instance : Coe Nat PaddingDimensions := ⟨all⟩
instance : Coe (Nat × Nat) PaddingDimensions := ⟨fun (v, h) => ⟨v, h, v, h⟩⟩
instance : Coe (Nat × Nat × Nat × Nat) PaddingDimensions := ⟨fun (t, r, b, l) => ⟨t, r, b, l⟩⟩

/-- rich `Padding.unpack` for a list of 1, 2 or 4 integers. -/
def unpack : List Nat → Except String PaddingDimensions
  | [p] => .ok (all p)
  | [v, h] => .ok ⟨v, h, v, h⟩
  | [t, r, b, l] => .ok ⟨t, r, b, l⟩
  | xs => .error s!"1, 2 or 4 integers required for padding; {xs.length} given"
end PaddingDimensions

/-- Draw space around a renderable (rich `Padding`). -/
structure Padding where
  renderable : Renderable
  top : Nat := 0
  right : Nat := 0
  bottom : Nat := 0
  left : Nat := 0
  style : StyleLike := "none"
  expand : Bool := true
  deriving Inhabited

namespace Padding

/-- `Padding(renderable, pad, style=..., expand=...)`. -/
def new [ToRenderable α] (renderable : α) (pad : PaddingDimensions := 0) (style : StyleLike := "none")
    (expand := true) : Padding :=
  { renderable := ToRenderable.toRenderable renderable, top := pad.top, right := pad.right,
    bottom := pad.bottom, left := pad.left, style, expand }

/-- rich `Padding.indent`: indent a renderable by `level` cells, without expanding. -/
def indent [ToRenderable α] (renderable : α) (level : Nat) : Padding :=
  new renderable ⟨0, 0, 0, level⟩ (expand := false)

def render (p : Padding) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let style := c.getStyle p.style
  let width :=
    if p.expand then o.maxWidth
    else min ((c.measure p.renderable (some o)).maximum + p.left + p.right) o.maxWidth
  let mut ro := o.updateWidth (width - p.left - p.right)
  if let some h := ro.height then
    ro := ro.updateHeight (h - p.top - p.bottom)
  let lines := c.renderLines p.renderable (some ro) (style := some style) (pad := true)
  let st := some style
  let right : Array Segment :=
    if p.right > 0 then #[⟨"".pushn ' ' p.right, st, none⟩, Segment.line] else #[Segment.line]
  let blank : Segment := ⟨"".pushn ' ' width ++ "\n", st, none⟩
  let mut out : Array Segment := #[]
  for _ in [0:p.top] do out := out.push blank
  for line in lines do
    if p.left > 0 then out := out.push ⟨"".pushn ' ' p.left, st, none⟩
    out := out ++ line ++ right
  for _ in [0:p.bottom] do out := out.push blank
  return out

def measure (p : Padding) (c : Console) (o : ConsoleOptions) : Measurement :=
  let maxWidth := o.maxWidth
  let extra := p.left + p.right
  if maxWidth < extra + 1 then ⟨maxWidth, maxWidth⟩ else
  let m := c.measure p.renderable (some o)
  (Measurement.mk (m.minimum + extra) (m.maximum + extra)).withMaximum maxWidth

def toRenderable (p : Padding) : Renderable := .custom { render := p.render, measure := some p.measure }
instance : ToRenderable Padding := ⟨toRenderable⟩
instance : Coe Padding Renderable := ⟨toRenderable⟩

end Padding
end Rich
