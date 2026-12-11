import Rich.Console

/-!
# Bar

A solid bar showing a range `[begin, end)` of `size`, drawn with 1/8 block elements
(rich `bar.py`).

```lean
console.print (Bar.new 100 20 80 (width := some 40) (color := "magenta"))
```
-/

namespace Rich

/-- Left-edge block elements by eighths (rich `BEGIN_BLOCK_ELEMENTS`). -/
def BEGIN_BLOCK_ELEMENTS : Array String := #["█", "█", "█", "▐", "▐", "▐", "▕", "▕"]
/-- Right-edge block elements by eighths (rich `END_BLOCK_ELEMENTS`). -/
def END_BLOCK_ELEMENTS : Array String := #[" ", "▏", "▎", "▍", "▌", "▋", "▊", "▉"]
def FULL_BLOCK : String := "█"

/-- A bar renderable (rich `Bar`). `begin` is clamped to `≥ 0` and `end_` to `≤ size`. -/
structure Bar where
  size : Float
  begin : Float
  end_ : Float
  width : Option Nat := none
  color : Color := Color.default
  bgcolor : Color := Color.default
  deriving Inhabited

namespace Bar

/-- Create a bar (rich `Bar(size, begin, end, width=…, color=…, bgcolor=…)`). Colors are
color names or definitions as accepted by `Color.parse?` (an invalid color panics, as rich
raises). -/
def new (size begin end_ : Float) (width : Option Nat := none) (color : String := "default")
    (bgcolor : String := "default") : Bar :=
  { size, begin := max begin 0, end_ := min end_ size, width,
    color := Color.parse! color, bgcolor := Color.parse! bgcolor }

/-- The bar's style (rich `Bar.style`). -/
def style (b : Bar) : Style := Style.new (color := some b.color) (bgcolor := some b.bgcolor)

private def truncNat (x : Float) : Nat := if x < 0 then 0 else x.floor.toUInt64.toNat

def render (b : Bar) (_c : Console) (o : ConsoleOptions) : Array Segment :=
  let begin := max b.begin 0
  let end_ := min b.end_ b.size
  let width := min (b.width.getD o.maxWidth) o.maxWidth
  let st := some b.style
  if begin >= end_ then #[⟨"".pushn ' ' width, st, none⟩, Segment.line] else
  let prefixCompleteEights := truncNat (width.toFloat * 8 * begin / b.size)
  let prefixBarCount := prefixCompleteEights / 8
  let prefixEightsCount := prefixCompleteEights % 8
  let bodyCompleteEights := truncNat (width.toFloat * 8 * end_ / b.size)
  let bodyBarCount := bodyCompleteEights / 8
  let bodyEightsCount := bodyCompleteEights % 8
  let pre := "".pushn ' ' prefixBarCount ++ (if prefixEightsCount != 0 then BEGIN_BLOCK_ELEMENTS[prefixEightsCount]! else "")
  let body := strRepeat FULL_BLOCK bodyBarCount ++ (if bodyEightsCount != 0 then END_BLOCK_ELEMENTS[bodyEightsCount]! else "")
  let suffix := "".pushn ' ' (width - body.length)
  #[⟨pre ++ String.ofList (body.toList.drop pre.length) ++ suffix, st, none⟩, Segment.line]

def measure (b : Bar) (_c : Console) (o : ConsoleOptions) : Measurement :=
  match b.width with
  | some w => ⟨w, w⟩
  | none => ⟨4, o.maxWidth⟩

def toRenderable (b : Bar) : Renderable := .custom { render := b.render, measure := some b.measure }
instance : ToRenderable Bar := ⟨toRenderable⟩
instance : Coe Bar Renderable := ⟨toRenderable⟩

end Bar
end Rich
