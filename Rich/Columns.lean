import Rich.Table

/-!
# Columns

Port of rich `columns.py`: display renderables in neat columns, as many as fit in the width.

```lean
console.print (Columns.new ((List.range 60).map fun i => s!"item number {i}"))
console.print (Columns.new ["a", "b", "c"] (equal := true) (expand := true) (columnFirst := true))
```

Like rich, the columns are laid out with a `Table.grid` and strings are converted with the
console's `render_str` settings (markup, emoji, highlighting).

Difference from Python: with a fixed `width` too large for even one column, rich fails with a
division by zero; here a single column is used.
-/

namespace Rich

/-- Display renderables in columns (rich `Columns`). -/
structure Columns where
  renderables : Array Renderable := #[]
  /-- Padding around each renderable; only the left/right values set the gaps between columns. -/
  padding : PaddingDimensions := ⟨0, 1, 0, 1⟩
  /-- Fixed width of every column, or `none` to fit the contents. -/
  width : Option Nat := none
  expand : Bool := false
  /-- Make every column the same width. -/
  equal : Bool := false
  /-- Fill columns top to bottom instead of rows left to right. -/
  columnFirst : Bool := false
  rightToLeft : Bool := false
  align : Option AlignMethod := none
  title : Option TextType := none
  deriving Inhabited

namespace Columns

/-- rich `Columns(renderables, padding, width=…, expand=…, equal=…, column_first=…,
right_to_left=…, align=…, title=…)`. -/
def new [ToRenderable α] (renderables : List α) (padding : PaddingDimensions := ⟨0, 1, 0, 1⟩)
    (width : Option Nat := none) (expand := false) (equal := false) (columnFirst := false)
    (rightToLeft := false) (align : Option AlignMethod := none) (title : Option TextType := none) : Columns :=
  { renderables := renderables.toArray.map ToRenderable.toRenderable, padding, width, expand, equal,
    columnFirst, rightToLeft, align, title }

/-- rich `Columns.add_renderable` (returns the updated value). -/
def addRenderable [ToRenderable α] (cols : Columns) (renderable : α) : Columns :=
  { cols with renderables := cols.renderables.push (ToRenderable.toRenderable renderable) }

/-- rich `Columns.__rich_console__`. -/
def render (cols : Columns) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let renderables : Array Renderable := cols.renderables.map fun r => match r with
    | .str s => .text (c.renderStr s)
    | r => r
  if renderables.isEmpty then return #[]
  let p := cols.padding
  let widthPadding := max p.left p.right
  let maxWidth := o.maxWidth
  let itemCount := renderables.size
  let mut renderableWidths := renderables.map fun r => (c.measure r (some o)).maximum
  if cols.equal then
    renderableWidths := Array.replicate itemCount (renderableWidths.foldl max 0)
  let widthsArr := renderableWidths
  -- rich `iter_renderables`: (width, renderable) in table order, padded with `(0, None)`
  let iterRenderables (columnCount : Nat) : Array (Nat × Option Renderable) := Id.run do
    let mut out : Array (Nat × Option Renderable) := Array.mkEmpty (itemCount + columnCount)
    if cols.columnFirst then
      let mut columnLengths := Array.replicate columnCount (itemCount / columnCount)
      for colNo in [0:itemCount % columnCount] do
        columnLengths := columnLengths.modify colNo (· + 1)
      let rowCount := (itemCount + columnCount - 1) / columnCount
      let mut cells : Array (Option Nat) := Array.replicate (rowCount * columnCount) none
      let mut row := 0
      let mut col := 0
      for index in [0:itemCount] do
        cells := cells.set! (row * columnCount + col) (some index)
        columnLengths := columnLengths.modify col (· - 1)
        if columnLengths[col]! != 0 then row := row + 1
        else
          col := col + 1
          row := 0
      for cell in cells do
        match cell with
        | none => break
        | some index => out := out.push (widthsArr[index]!, some renderables[index]!)
    else
      for i in [0:itemCount] do out := out.push (widthsArr[i]!, some renderables[i]!)
    if itemCount % columnCount != 0 then
      for _ in [0:columnCount - itemCount % columnCount] do out := out.push (0, none)
    return out
  let mut table := Table.grid (padding := cols.padding) (collapsePadding := true) (padEdge := false)
  table := { table with expand := cols.expand, title := cols.title }
  let mut columnCount := itemCount
  match cols.width with
  | some w =>
    columnCount := max 1 (maxWidth / (w + widthPadding))
    for _ in [0:columnCount] do table := table.addColumn (width := some w)
  | none =>
    while columnCount > 1 do
      let mut widths : Array Nat := #[]
      let mut total := 0
      let mut columnNo := 0
      let mut fits := true
      for (renderableWidth, _) in iterRenderables columnCount do
        if columnNo == widths.size then widths := widths.push 0
        let old := widths[columnNo]!
        let new := max old renderableWidth
        widths := widths.set! columnNo new
        total := total + new - old
        if total + widthPadding * (widths.size - 1) > maxWidth then
          columnCount := widths.size - 1
          fits := false
          break
        else
          columnNo := (columnNo + 1) % columnCount
      if fits then break
  if columnCount == 0 then columnCount := 1
  let mut cells : Array (Option Cell) := (iterRenderables columnCount).map fun (_, r) => r.map (Cell.mk · none)
  if cols.equal then
    let w := renderableWidths[0]!
    cells := cells.map (·.map fun cell => Cell.mk (Constrain.toRenderable ⟨cell.renderable, some w⟩) none)
  if let some align := cols.align then
    cells := cells.map (·.map fun cell => (({ renderable := cell.renderable, align } : Align) : Cell))
  let mut start := 0
  while start < cells.size do
    let mut row := cells.extract start (start + columnCount)
    if cols.rightToLeft then row := row.reverse
    table := table.addRow row.toList
    start := start + columnCount
  return c.renderChild table.toRenderable o

def toRenderable (cols : Columns) : Renderable := .custom { render := cols.render }
instance : ToRenderable Columns := ⟨toRenderable⟩
instance : Coe Columns Renderable := ⟨toRenderable⟩

end Columns
end Rich
