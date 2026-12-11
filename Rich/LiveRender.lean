import Rich.Console

/-!
# LiveRender

Renders the content of a live display and remembers its size, so that the next update can
move the cursor back over it (rich `live_render.py`).

```lean
let lr := LiveRender.new "Hello"
let (segs, lr) ← lr.render console console.options   -- records the shape
console.control [lr.positionCursor]                     -- back to the start of the display
```

## Differences from Python

* Python's `LiveRender` is mutable (`_shape` is set by `__rich_console__`). Here `render`
  returns the segments and the updated `LiveRender`; `toRenderable` renders without recording
  the shape.
* Content is a `LiveContent`: a renderable, or an action producing one each time the display
  is rendered. Python renderables may change state when rendered (a `Spinner` advances with the
  console clock); Lean renderables are pure, so such content is `LiveContent.dynamic`.
-/

namespace Rich

/-- What to do when live content is taller than the console (rich `VerticalOverflowMethod`). -/
inductive VerticalOverflowMethod where
  | crop
  | ellipsis
  | visible
  deriving BEq, Repr, Inhabited

/-- Content of a live display: a fixed renderable, or an action run each time the display is
rendered (for content that depends on the clock or on mutable state). -/
inductive LiveContent where
  | static (r : Renderable)
  | dynamic (get : IO Renderable)

instance : Inhabited LiveContent := ⟨.static (.str "")⟩
instance : Coe Renderable LiveContent := ⟨.static⟩

namespace LiveContent

/-- The renderable to show now (runs the action of dynamic content). -/
def resolve : LiveContent → IO Renderable
  | .static r => pure r
  | .dynamic get => get

/-- Apply a function to the renderable. -/
def map (f : Renderable → Renderable) : LiveContent → LiveContent
  | .static r => .static (f r)
  | .dynamic get => .dynamic (f <$> get)

/-- Python's `renderable or ''`: empty strings and empty texts become `""`. -/
def orEmptyRenderable : Renderable → Renderable
  | .str s => .str s
  | .text t => if t.isEmpty then .str "" else .text t
  | r => r

def orEmpty (c : LiveContent) : LiveContent := c.map orEmptyRenderable

/-- Render several contents one after another (rich `Group(*renderables)`); dynamic if any
part is. -/
def group (parts : Array LiveContent) : LiveContent :=
  let statics := parts.filterMap fun | .static r => some r | .dynamic _ => none
  if statics.size == parts.size then .static (Group.toRenderable ⟨statics, true⟩)
  else .dynamic do
    let rs ← parts.mapM resolve
    return Group.toRenderable ⟨rs, true⟩

end LiveContent

/-- The renderer behind a live display (rich `LiveRender`). -/
structure LiveRender where
  renderable : LiveContent
  style : StyleLike := ""
  verticalOverflow : VerticalOverflowMethod := .ellipsis
  /-- `(width, height)` of the last render, if any (rich `_shape`). -/
  shape : Option (Nat × Nat) := none
  deriving Inhabited

namespace LiveRender

def new (renderable : LiveContent) (style : StyleLike := "")
    (verticalOverflow : VerticalOverflowMethod := .ellipsis) : LiveRender :=
  { renderable, style, verticalOverflow }

/-- Height of the last render, or 0 (rich `last_render_height`). -/
def lastRenderHeight (lr : LiveRender) : Nat := match lr.shape with
  | some (_, h) => h
  | none => 0

def setRenderable (lr : LiveRender) (r : LiveContent) : LiveRender := { lr with renderable := r }

/-- Control codes that move the cursor to the start of the last render, erasing it
(rich `position_cursor`). -/
def positionCursor (lr : LiveRender) : Control :=
  match lr.shape with
  | some (_, height) => Id.run do
    let mut codes : Array ControlCode := #[.carriageReturn, .eraseInLine 2]
    for _ in [0:height - 1] do codes := codes.push (.cursorUp 1) |>.push (.eraseInLine 2)
    return Control.new codes
  | none => Control.new #[]

/-- Control codes that erase the last render and leave the cursor above it
(rich `restore_cursor`). -/
def restoreCursor (lr : LiveRender) : Control :=
  match lr.shape with
  | some (_, height) => Id.run do
    let mut codes : Array ControlCode := #[.carriageReturn]
    for _ in [0:height] do codes := codes.push (.cursorUp 1) |>.push (.eraseInLine 2)
    return Control.new codes
  | none => Control.new #[]

/-- Render a renderable as the live display would, returning the segments and the shape
(rich `LiveRender.__rich_console__`). -/
def renderWith (lr : LiveRender) (r : Renderable) (c : Console) (o : ConsoleOptions) :
    Array Segment × (Nat × Nat) := Id.run do
  let style := c.getStyle lr.style
  let mut lines := c.renderLines r (some o) (style := some style) (pad := false)
  let mut shape := Segment.getShape lines
  if shape.2 > o.size.height then
    match lr.verticalOverflow with
    | .crop =>
      lines := lines.extract 0 o.size.height
      shape := Segment.getShape lines
    | .ellipsis =>
      lines := lines.extract 0 (o.size.height - 1)
      let overflowText := Text.new "..." (overflow := some .crop) (justify := some .center) (end_ := "")
        (style := "live.ellipsis")
      lines := lines.push (c.render (.text overflowText))
      shape := Segment.getShape lines
    | .visible => pure ()
  let mut out : Array Segment := #[]
  for (last, line) in loopLast lines do
    out := out ++ line
    if !last then out := out.push Segment.line
  return (out, shape)

/-- Render the content and record its shape. -/
def render (lr : LiveRender) (c : Console) (o : ConsoleOptions) : IO (Array Segment × LiveRender) := do
  if o.maxWidth < 1 then return (#[], lr)
  let r ← lr.renderable.resolve
  let (segs, shape) := lr.renderWith r c o
  return (segs, { lr with shape := some shape })

/-- A renderable for static content (the shape is not recorded; dynamic content renders as
nothing). -/
def toRenderable (lr : LiveRender) : Renderable := .custom {
  render := fun c o => match lr.renderable with
    | .static r => (lr.renderWith r c o).1
    | .dynamic _ => #[] }

end LiveRender
end Rich
