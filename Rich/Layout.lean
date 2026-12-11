import Rich.Console
import Rich.Panel
import Rich.Ansi
import Rich.PyRepr

/-!
# Layout

Divide the screen into regions, each showing a renderable (rich `layout.py`, `region.py`).

```lean
let layout := (Layout.new (name := some "root")).splitColumn
  #[Layout.new (name := some "header") (size := some 3),
    (Layout.new (name := some "main")).splitRow #[Layout.of "left", Layout.of "right"]]
let layout := layout.updateNamed "header" (Panel.new "My App")
console.print layout
```

Differences from Python:

* `Layout` is an immutable tree. rich's mutating methods (`split`, `split_row`, `add_split`,
  `unsplit`, `update`) return the updated layout, and `layout["name"].split_row(...)` becomes
  `layout.modify "name" (·.splitRow #[...])` (or `updateNamed` for `update`).
* rich keys its render map by layout identity; here `renderRegions` returns
  `(layout, LayoutRender)` pairs in the same order, and `refreshScreen` recomputes the region
  of the named layout for the console size instead of reading a cached map.
* `Layout.tree` needs `rich.tree.Tree`, which is not part of this module.
* A layout whose children are all invisible makes rich recurse forever (`RecursionError`);
  here it renders its own renderable (or placeholder) instead.
* The placeholder (`_Placeholder`) pretty-prints the layout like `Pretty(layout)`; that
  object's repr only has `name`, `size`, `minimum_size` and `ratio`, which is reproduced here
  without depending on a full `Pretty` port.
-/

namespace Rich

/-- A rectangular region of the screen (rich `Region`). -/
structure Region where
  x : Nat
  y : Nat
  width : Nat
  height : Nat
  deriving BEq, Repr, Inhabited

namespace Region
/-- Lexicographic order on `(x, y, width, height)`, as Python compares the named tuple. -/
def le (a b : Region) : Bool :=
  if a.x != b.x then a.x < b.x
  else if a.y != b.y then a.y < b.y
  else if a.width != b.width then a.width < b.width
  else a.height ≤ b.height
end Region

/-- How a layout divides its region among its children (rich `RowSplitter` / `ColumnSplitter`). -/
inductive Splitter where
  /-- Children side by side (rich `RowSplitter`). -/
  | row
  /-- Children stacked vertically (rich `ColumnSplitter`). -/
  | column
  deriving BEq, Repr, Inhabited, DecidableEq

namespace Splitter
def name : Splitter → String
  | .row => "row"
  | .column => "column"
/-- rich `get_tree_icon`. -/
def treeIcon : Splitter → String
  | .row => "[layout.tree.row]⬌"
  | .column => "[layout.tree.column]⬍"
/-- Look up a splitter by name (rich `Layout.splitters`); fails like rich's `NoSplitter`. -/
def ofName? : String → Except String Splitter
  | "row" => .ok .row
  | "column" => .ok .column
  | s => .error s!"No splitter called {PyRepr.pyStrRepr s}"
end Splitter

/-- A renderable that divides a fixed height into rows or columns (rich `Layout`). -/
structure Layout where
  /-- The renderable shown when the layout has no children; `none` shows a placeholder. -/
  renderable? : Option Renderable := none
  name : Option String := none
  /-- Fixed size (columns for a row split, lines for a column split), or `none` for flexible. -/
  size : Option Nat := none
  minimumSize : Nat := 1
  ratio : Nat := 1
  visible : Bool := true
  splitter : Splitter := .column
  /-- All children, including invisible ones (rich `_children`). -/
  children : Array Layout := #[]
  deriving Inhabited

/-- A layout's region and its rendered lines (rich `LayoutRender`). -/
structure LayoutRender where
  region : Region
  render : Array (Array Segment)
  deriving Inhabited

namespace Layout

/-- `Layout(renderable, name=…, size=…, minimum_size=…, ratio=…, visible=…)`. As in rich, an
empty string or empty `Text` shows the placeholder. -/
def new (renderable : Option Renderable := none) (name : Option String := none) (size : Option Nat := none)
    (minimumSize := 1) (ratio := 1) (visible := true) : Layout :=
  let r := match renderable with
    | some (.str s) => if s.isEmpty then none else some (Renderable.str s)
    | some (.text t) => if t.isEmpty then none else some (Renderable.text t)
    | r => r
  { renderable? := r, name, size, minimumSize, ratio, visible }

/-- A layout showing a renderable. -/
def of [ToRenderable α] (renderable : α) (name : Option String := none) (size : Option Nat := none)
    (minimumSize := 1) (ratio := 1) (visible := true) : Layout :=
  new (some (ToRenderable.toRenderable renderable)) name size minimumSize ratio visible

instance : Coe Renderable Layout := ⟨fun r => new (some r)⟩

/-- Visible children (rich `Layout.children`). -/
def visibleChildren (l : Layout) : Array Layout := l.children.filter (·.visible)

/-- The layout as an edge for `ratioResolve`. -/
def edge (l : Layout) : Edge := { size := l.size, ratio := l.ratio, minimumSize := l.minimumSize }

/-- Fields shown by rich's `Layout.__rich_repr__`, as `(key, repr)` pairs. -/
def reprArgs (l : Layout) : Array (String × String) := Id.run do
  let mut args : Array (String × String) := #[]
  if let some n := l.name then args := args.push ("name", PyRepr.pyStrRepr n)
  if let some s := l.size then args := args.push ("size", toString s)
  if l.minimumSize != 1 then args := args.push ("minimum_size", toString l.minimumSize)
  if l.ratio != 1 then args := args.push ("ratio", toString l.ratio)
  return args

/-- rich `repr(layout)`, e.g. `Layout(name='left', size=10)`. -/
def repr (l : Layout) : String :=
  "Layout(" ++ ", ".intercalate ((l.reprArgs.map fun (k, v) => k ++ "=" ++ v).toList) ++ ")"

/-- `pretty_repr(layout, max_width=…)`: one line if it fits, otherwise one argument per line. -/
def prettyRepr (l : Layout) (maxWidth : Nat) (indentSize := 4) : String :=
  let args := l.reprArgs
  if args.isEmpty then "Layout()" else
  let one := l.repr
  if cellLen one ≤ maxWidth then one
  else
    let indent := "".pushn ' ' indentSize
    "Layout(\n" ++ ",\n".intercalate ((args.map fun (k, v) => indent ++ k ++ "=" ++ v).toList) ++ "\n)"

/-- `Pretty(layout)` (rich `pretty.Pretty` with default options) for the placeholder. -/
private def prettyRenderable (l : Layout) : Renderable := .custom {
  render := fun c o =>
    let s := l.prettyRepr o.maxWidth
    let t := Text.fromAnsi s (style := "pretty") (justify := o.justify) (overflow := o.overflow)
      (noWrap := some false)
    c.renderChild (.text (ReprHighlighter.apply t)) o
  measure := some fun _ o =>
    let s := l.prettyRepr o.maxWidth
    let w := (splitLines s).foldl (fun acc ln => max acc (cellLen ln)) 0
    ⟨w, w⟩ }

/-- The placeholder shown by a layout without a renderable (rich `_Placeholder`). -/
def placeholder (l : Layout) (style : StyleLike := "") : Renderable := .custom {
  render := fun c o =>
    let width := o.maxWidth
    let height := match o.height with
      | some h => if h == 0 then o.size.height else h
      | none => o.size.height
    let title := match l.name with
      | some n => if n.isEmpty then s!"({width} x {height})" else s!"{PyRepr.pyStrRepr n} ({width} x {height})"
      | none => s!"({width} x {height})"
    let panel := Panel.new (Align.center (prettyRenderable l) (vertical := some .middle)).toRenderable
      (style := style) (title := some (.text (ReprHighlighter.applyStr title))) (borderStyle := "blue")
      (height := some height)
    c.renderChild panel.toRenderable o }

/-- What a leaf layout renders: its renderable, or the placeholder (rich `Layout.renderable`). -/
def getRenderable (l : Layout) : Renderable := l.renderable?.getD l.placeholder

/-- Find a layout by name, searching depth first (rich `Layout.get`). -/
partial def get? (l : Layout) (name : String) : Option Layout :=
  if l.name == some name then some l else l.children.findSome? (·.get? name)

/-- Find a layout by name, panicking if missing (rich `layout[name]`). -/
def get! (l : Layout) (name : String) : Layout :=
  match l.get? name with
  | some x => x
  | none => panic! s!"No layout with name {PyRepr.pyStrRepr name}"

/-- Child-index path to the layout that `get?` finds. -/
partial def findPath? (l : Layout) (name : String) : Option (Array Nat) :=
  if l.name == some name then some #[] else Id.run do
    for i in [0:l.children.size] do
      if let some p := l.children[i]!.findPath? name then return some (#[i] ++ p)
    return none

/-- Apply `f` to the layout that `get? name` would find; `none` if there is none. -/
partial def modify? (l : Layout) (name : String) (f : Layout → Layout) : Option Layout :=
  if l.name == some name then some (f l) else Id.run do
    for i in [0:l.children.size] do
      if let some c := l.children[i]!.modify? name f then
        return some { l with children := l.children.set! i c }
    return none

/-- Apply `f` to the named layout (unchanged if not found). This is how rich's
`layout["name"].split_row(...)` style of mutation is expressed. -/
def modify (l : Layout) (name : String) (f : Layout → Layout) : Layout := (l.modify? name f).getD l

/-- Replace the named layout. -/
def set (l : Layout) (name : String) (new : Layout) : Layout := l.modify name fun _ => new

/-- Split into child layouts (rich `Layout.split`). -/
def split (l : Layout) (layouts : Array Layout) (splitter : Splitter := .column) : Layout :=
  { l with splitter, children := layouts }

/-- Split into a row of layouts (rich `split_row`). -/
def splitRow (l : Layout) (layouts : Array Layout) : Layout := l.split layouts .row

/-- Split into a column of layouts (rich `split_column`). -/
def splitColumn (l : Layout) (layouts : Array Layout) : Layout := l.split layouts .column

/-- Add layouts to the existing split (rich `add_split`). -/
def addSplit (l : Layout) (layouts : Array Layout) : Layout := { l with children := l.children ++ layouts }

/-- Remove all children (rich `unsplit`). -/
def unsplit (l : Layout) : Layout := { l with children := #[] }

/-- Set the renderable (rich `Layout.update`); unlike the constructor an empty string is kept. -/
def update [ToRenderable α] (l : Layout) (renderable : α) : Layout :=
  { l with renderable? := some (ToRenderable.toRenderable renderable) }

/-- `layout[name].update(renderable)`. -/
def updateNamed [ToRenderable α] (l : Layout) (name : String) (renderable : α) : Layout :=
  l.modify name (·.update renderable)

/-- Divide a region among children (rich `Splitter.divide`). -/
def divide (splitter : Splitter) (children : Array Layout) (region : Region) : Array (Layout × Region) := Id.run do
  let edges := children.map edge
  let mut out : Array (Layout × Region) := #[]
  let mut offset := 0
  match splitter with
  | .row =>
    let widths := ratioResolve region.width edges
    for (child, w) in children.zip widths do
      out := out.push (child, ⟨region.x + offset, region.y, w, region.height⟩)
      offset := offset + w
  | .column =>
    let heights := ratioResolve region.height edges
    for (child, h) in children.zip heights do
      out := out.push (child, ⟨region.x, region.y + offset, region.width, h⟩)
      offset := offset + h
  return out

/-- Regions of all visible layouts with their child-index paths, sorted by region as rich's
`_make_region_map` (stable sort of a depth-first traversal). -/
def regionPaths (l : Layout) (width height : Nat) : Array (Array Nat × Layout × Region) := Id.run do
  let mut stack : Array (Array Nat × Layout × Region) := #[(#[], l, ⟨0, 0, width, height⟩)]
  let mut out : Array (Array Nat × Layout × Region) := #[]
  while h : stack.size > 0 do
    let item := stack[stack.size - 1]
    stack := stack.pop
    out := out.push item
    let (path, layout, region) := item
    -- paths index `children` (including invisible ones)
    let visible := (layout.children.zipIdx).filter (·.1.visible)
    if !visible.isEmpty then
      let divided := divide layout.splitter (visible.map (·.1)) region
      for ((child, r), (_, idx)) in divided.zip visible do
        stack := stack.push (path.push idx, child, r)
  return (out.toList.mergeSort fun a b => Region.le a.2.2 b.2.2).toArray

/-- Map of layouts to regions (rich `_make_region_map`). -/
def makeRegionMap (l : Layout) (width height : Nat) : Array (Layout × Region) :=
  (l.regionPaths width height).map (·.2)

private def leafRenders (l : Layout) (c : Console) (o : ConsoleOptions) : Array (Array Nat × Layout × LayoutRender) :=
  let renderWidth := o.maxWidth
  let renderHeight := match o.height with | some h => if h == 0 then c.height else h | none => c.height
  ((l.regionPaths renderWidth renderHeight).filter (·.2.1.visibleChildren.isEmpty)).map fun (p, layout, region) =>
    (p, layout, ⟨region, c.renderLines layout.getRenderable (some (o.updateDimensions region.width region.height))⟩)

/-- Render the leaf layouts to lines (rich `Layout.render`, the render map). -/
def renderRegions (l : Layout) (c : Console) (o : ConsoleOptions) : Array (Layout × LayoutRender) :=
  (l.leafRenders c o).map (·.2)

/-- Render the layout (rich `Layout.__rich_console__`). -/
def richConsole (l : Layout) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let width := if o.maxWidth == 0 then c.width else o.maxWidth
  let height := match o.height with | some h => if h == 0 then c.height else h | none => c.height
  let renders := l.leafRenders c (o.updateDimensions width height)
  let mut layoutLines : Array (Array Segment) := Array.replicate height #[]
  for (_, _, lr) in renders do
    let r := lr.region
    let n := min (min r.height lr.render.size) (height - r.y)
    for i in [0:n] do
      layoutLines := layoutLines.modify (r.y + i) (· ++ lr.render[i]!)
  let mut out : Array Segment := #[]
  for row in layoutLines do
    out := out ++ row |>.push Segment.line
  return out

def toRenderable (l : Layout) : Renderable := .custom { render := l.richConsole }
instance : ToRenderable Layout := ⟨toRenderable⟩
instance : Coe Layout Renderable := ⟨toRenderable⟩

/-- Re-render one named layout on the alternate screen (rich `Layout.refresh_screen`). The
region is that of the layout when the whole layout is rendered at `width` × `height`
(default: the console size, as when printed). Fails if the named layout is not a visible leaf. -/
def refreshScreen (l : Layout) (c : Console) (layoutName : String) (width height : Option Nat := none) :
    IO Unit := do
  let c ← c.refresh
  let some path := l.findPath? layoutName
    | throw (IO.userError s!"No layout with name {PyRepr.pyStrRepr layoutName}")
  let w := width.getD c.width
  let h := height.getD c.height
  let leaves := (l.regionPaths w h).filter (·.2.1.visibleChildren.isEmpty)
  let some (_, layout, region) := leaves.find? (·.1 == path)
    | throw (IO.userError s!"Layout {PyRepr.pyStrRepr layoutName} is not in the render map")
  let lines := c.renderLines layout.toRenderable (some (c.options.updateDimensions region.width region.height))
  c.updateScreenLines lines region.x region.y

end Layout
end Rich
