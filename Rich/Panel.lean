import Rich.Console
import Rich.Box
import Rich.Padding

/-!
# Panel

A box drawn around a renderable, with optional title and subtitle (rich `panel.py`).

```lean
console.print (Panel.new "Hello, [bold]World[/bold]!" (title := some "Greeting"))
console.print (Panel.fit "Fits its content" (box := Box.DOUBLE) (borderStyle := "blue"))
```

Differences from Python: `Panel` is an immutable value; Python's `Panel.fit` classmethod is
`Panel.fit`. Widths are natural numbers, so a width below 2 is treated as 0 internally; the
rendered output is the same as rich's (which computes with negative intermediate widths).
-/

namespace Rich

/-- A console renderable that draws a border around its contents (rich `Panel`). -/
structure Panel where
  renderable : Renderable
  box : Box := Box.ROUNDED
  title : Option TextType := none
  titleAlign : AlignMethod := .center
  subtitle : Option TextType := none
  subtitleAlign : AlignMethod := .center
  /-- Disable box characters that don't display on legacy Windows; `none` uses the console setting. -/
  safeBox : Option Bool := none
  /-- Expand to fill the available width (otherwise fit the content). -/
  expand : Bool := true
  style : StyleLike := "none"
  borderStyle : StyleLike := "none"
  width : Option Nat := none
  height : Option Nat := none
  padding : PaddingDimensions := ⟨0, 1, 0, 1⟩
  /-- Highlight string contents (sets `highlight` in the child options). -/
  highlight : Bool := false
  deriving Inhabited

namespace Panel

/-- `Panel(renderable, box, title=…, …)`. -/
def new [ToRenderable α] (renderable : α) (box : Box := Box.ROUNDED) (title : Option TextType := none)
    (titleAlign : AlignMethod := .center) (subtitle : Option TextType := none)
    (subtitleAlign : AlignMethod := .center) (safeBox : Option Bool := none) (expand := true)
    (style : StyleLike := "none") (borderStyle : StyleLike := "none") (width : Option Nat := none)
    (height : Option Nat := none) (padding : PaddingDimensions := ⟨0, 1, 0, 1⟩) (highlight := false) : Panel :=
  { renderable := ToRenderable.toRenderable renderable, box, title, titleAlign, subtitle, subtitleAlign,
    safeBox, expand, style, borderStyle, width, height, padding, highlight }

/-- A panel that fits its content (rich `Panel.fit`, i.e. `expand=False`). -/
def fit [ToRenderable α] (renderable : α) (box : Box := Box.ROUNDED) (title : Option TextType := none)
    (titleAlign : AlignMethod := .center) (subtitle : Option TextType := none)
    (subtitleAlign : AlignMethod := .center) (safeBox : Option Bool := none)
    (style : StyleLike := "none") (borderStyle : StyleLike := "none") (width : Option Nat := none)
    (height : Option Nat := none) (padding : PaddingDimensions := ⟨0, 1, 0, 1⟩) (highlight := false) : Panel :=
  new renderable box title titleAlign subtitle subtitleAlign safeBox (expand := false) style borderStyle
    width height padding highlight

/-- Title or subtitle text, as rich's `_title`/`_subtitle` properties. -/
def makeTitle (t : Option TextType) : Option Text :=
  match t with
  | none => none
  | some tt =>
    if tt.isEmpty then none else
    let tx := tt.toTextMarkup
    let tx := { tx with end_ := "" }
    let tx := tx.setPlain (tx.plain.replace "\n" " ")
    let tx := { tx with noWrap := some true }
    some (tx.expandTabs.pad 1)

/-- rich `Panel._title`. -/
def titleText (p : Panel) : Option Text := makeTitle p.title
/-- rich `Panel._subtitle`. -/
def subtitleText (p : Panel) : Option Text := makeTitle p.subtitle

/-- Align a title within the top/bottom edge, filling with `character` (rich `align_text`). -/
private def alignText (c : Console) (text : Text) (width : Nat) (align : AlignMethod) (character : String)
    (style : Style) : Text :=
  let text := text.truncate width
  let excess := width - cellLen text.plain
  let text := if !text.style.isEmpty then text.stylize (.style (c.getStyle text.style)) else text
  if excess == 0 then text else
  match align with
  | .left =>
    Text.assemble [.text text, .styled (strRepeat character excess) (.style style)] (noWrap := some true) (end_ := "")
  | .center =>
    let left := excess / 2
    Text.assemble [.styled (strRepeat character left) (.style style), .text text,
      .styled (strRepeat character (excess - left)) (.style style)] (noWrap := some true) (end_ := "")
  | .right =>
    Text.assemble [.styled (strRepeat character excess) (.style style), .text text] (noWrap := some true) (end_ := "")

private def nonZero (n : Option Nat) : Option Nat :=
  match n with | some 0 => none | x => x

/-- Render the panel (rich `Panel.__rich_console__`). -/
def render (p : Panel) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let pad := p.padding
  let renderable : Renderable :=
    if pad.top != 0 || pad.right != 0 || pad.bottom != 0 || pad.left != 0 then
      (Padding.new p.renderable pad).toRenderable
    else p.renderable
  let style := c.getStyle p.style
  let borderStyle := style ++ c.getStyle p.borderStyle
  let width := match p.width with | none => o.maxWidth | some w => min o.maxWidth w
  let safeBox := p.safeBox.getD c.safeBox
  let box := p.box.substitute o safeBox
  let titleText := p.titleText.map (·.stylizeBefore (.style borderStyle))
  let childWidth0 : Nat :=
    if p.expand then width - 2
    else (c.measure renderable (some (o.updateWidth (width - 2)))).maximum
  let childHeight : Option Nat := ((nonZero p.height) <|> (nonZero o.height)).map (· - 2)
  let childWidth := match titleText with
    | some t => min (o.maxWidth - 2) (max childWidth0 (t.cellLen + 2))
    | none => childWidth0
  let width := childWidth + 2
  let childOptions := o.update (width := some childWidth) (height := some childHeight)
    (highlight := some (some p.highlight))
  let lines := c.renderLines renderable (some childOptions) (style := some style)
  let lineStart := Segment.styled box.midLeft borderStyle
  let lineEnd := Segment.styled box.midRight borderStyle
  let newLine := Segment.line
  let mut out : Array Segment := #[]
  match titleText with
  | some t =>
    if width ≤ 4 then out := out.push (Segment.styled (box.getTop #[width - 2]) borderStyle)
    else
      let t := alignText c t (width - 4) p.titleAlign box.top borderStyle
      out := out.push (Segment.styled (box.topLeft ++ box.top) borderStyle)
      out := out ++ c.render (.text t) (some (childOptions.updateWidth (width - 4)))
      out := out.push (Segment.styled (box.top ++ box.topRight) borderStyle)
  | none => out := out.push (Segment.styled (box.getTop #[width - 2]) borderStyle)
  out := out.push newLine
  for line in lines do
    out := (out.push lineStart ++ line).push lineEnd |>.push newLine
  let subtitleText := p.subtitleText.map (·.stylizeBefore (.style borderStyle))
  match subtitleText with
  | some t =>
    if width ≤ 4 then out := out.push (Segment.styled (box.getBottom #[width - 2]) borderStyle)
    else
      let t := alignText c t (width - 4) p.subtitleAlign box.bottom borderStyle
      out := out.push (Segment.styled (box.bottomLeft ++ box.bottom) borderStyle)
      out := out ++ c.render (.text t) (some (childOptions.updateWidth (width - 4)))
      out := out.push (Segment.styled (box.bottom ++ box.bottomRight) borderStyle)
  | none => out := out.push (Segment.styled (box.getBottom #[width - 2]) borderStyle)
  out := out.push newLine
  return out

/-- Measure the panel (rich `Panel.__rich_measure__`). -/
def measure (p : Panel) (c : Console) (o : ConsoleOptions) : Measurement :=
  let padding := p.padding.left + p.padding.right
  let rs : Array Renderable := match p.titleText with
    | some t => #[p.renderable, .text t]
    | none => #[p.renderable]
  let width := match p.width with
    | none => (c.measureRenderables (o.updateWidth (o.maxWidth - padding - 2)) rs).maximum + padding + 2
    | some w => w
  ⟨width, width⟩

def toRenderable (p : Panel) : Renderable := .custom { render := p.render, measure := some p.measure }
instance : ToRenderable Panel := ⟨toRenderable⟩
instance : Coe Panel Renderable := ⟨toRenderable⟩

end Panel
end Rich
