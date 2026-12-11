import Rich.Padding
import Rich.Box
import Rich.Containers

/-!
# Table

Port of rich `table.py`: `Column`, `Row` and `Table` (including `Table.grid`), with rich's
exact column-width algorithm (`_calculate_column_widths`, `_collapse_widths`, ratio
distribution) and rendering.

Python's mutating API becomes functional: `t.addColumn …`, `t.addRow …` and `t.addSection`
return the updated table.

```lean
let t := Table.new (title := "Star Wars Movies") (box := Box.ROUNDED)
  |>.addColumn "Released" (style := "cyan") (noWrap := true)
  |>.addColumn "Title" (justify := .right)
  |>.addRow ["Dec 20, 2019", "Star Wars: The Rise of Skywalker"]
  |>.addRow ["May 25, 2018", none]          -- `none` is an empty cell (rich `None`)
console.print t
```

Cells are `Cell` values: a renderable plus the optional vertical alignment that rich reads
from a renderable's `vertical` attribute (only `Align` has one). Strings (markup), `Text`,
`Align`, `Renderable` and anything that coerces to `Renderable` (a nested `Table`, …) coerce to
`Cell`; `addRow` takes `List (Option Cell)` so `none` gives rich's empty cell, and `addRowOf`
takes a homogeneous list such as a `List String`. Python's `Table("a", Column(...))` positional
headers are `Table.new ["a", .column {...}]`; mutating `table.columns[i]` is `modifyColumn`.

Differences from Python:
* There are no `NotRenderableError`s (cells are typed), and invalid style names resolve to the
  null style (as everywhere in this port) instead of raising `MissingStyle`.
* In one degenerate case rich fails with an `AssertionError` (every column collapses to width 0
  while the table must still grow to `min_width` or expand); here the extra width goes to the
  first column.
* String cells are converted to `Text` once per render instead of once per measurement; the
  output is identical (see `prepareCells`).
-/

namespace Rich

/-- A table cell (a header, footer or body cell): a renderable, plus the vertical alignment
that rich takes from the renderable's `vertical` attribute if it has one (`Align`). -/
structure Cell where
  renderable : Renderable
  vertical : Option VerticalAlignMethod := none
  deriving Inhabited

namespace Cell
/-- The empty cell (rich `""`, used for `None` cells). -/
def empty : Cell := ⟨.str "", none⟩
/-- A cell from any renderable value. -/
def of [ToRenderable α] (x : α) (vertical : Option VerticalAlignMethod := none) : Cell :=
  ⟨ToRenderable.toRenderable x, vertical⟩
instance : Coe Renderable Cell := ⟨fun r => ⟨r, none⟩⟩
instance : Coe String Cell := ⟨fun s => ⟨.str s, none⟩⟩
instance : Coe Text Cell := ⟨fun t => ⟨.text t, none⟩⟩
instance : Coe Align Cell := ⟨fun a => ⟨a.toRenderable, a.vertical⟩⟩
end Cell

/-- A column in a table (rich `Column`). -/
structure Column where
  header : Cell := Cell.empty
  footer : Cell := Cell.empty
  headerStyle : StyleLike := .none
  footerStyle : StyleLike := .none
  style : StyleLike := .none
  justify : JustifyMethod := .left
  vertical : VerticalAlignMethod := .top
  overflow : OverflowMethod := .ellipsis
  /-- Fixed width of the column, or `none` to calculate it from the contents. -/
  width : Option Nat := none
  minWidth : Option Nat := none
  maxWidth : Option Nat := none
  /-- Ratio for flexible columns (used when the table expands). -/
  ratio : Option Nat := none
  noWrap : Bool := false
  highlight : Bool := false
  /-- Index of the column in its table (rich `_index`). -/
  index : Nat := 0
  /-- Body cells (rich `_cells`). -/
  cells : Array Cell := #[]
  deriving Inhabited

namespace Column
/-- A copy without cells (rich `Column.copy`). -/
def copy (c : Column) : Column := { c with cells := #[] }
/-- Does the column have a ratio? (rich `Column.flexible`) -/
def flexible (c : Column) : Bool := c.ratio.isSome
end Column

/-- Per-row information (rich `Row`). -/
structure Row where
  style : Option StyleLike := none
  /-- Force a line beneath the row. -/
  endSection : Bool := false
  deriving Inhabited

/-- A positional header for `Table.new` / `Table.grid`: a header string (added with the
table's defaults) or a full `Column`. -/
inductive TableHeader where
  | name (s : String)
  | column (c : Column)

instance : Coe String TableHeader := ⟨.name⟩
instance : Coe Column TableHeader := ⟨.column⟩

/-- A cell ready for rendering (rich `_Cell`). -/
structure TableCell where
  style : Style
  renderable : Renderable
  vertical : VerticalAlignMethod
  deriving Inhabited

/-- A console renderable that draws a table (rich `Table`). -/
structure Table where
  columns : Array Column := #[]
  rows : Array Row := #[]
  title : Option TextType := none
  caption : Option TextType := none
  /-- Fixed width of the table (implies `expand`). -/
  width : Option Nat := none
  minWidth : Option Nat := none
  box : Option Box := some Box.HEAVY_HEAD
  safeBox : Option Bool := none
  padding : PaddingDimensions := ⟨0, 1, 0, 1⟩
  collapsePadding : Bool := false
  padEdge : Bool := true
  /-- Expand to the available width (rich `_expand`; see `Table.expanded`). -/
  expand : Bool := false
  showHeader : Bool := true
  showFooter : Bool := false
  showEdge : Bool := true
  showLines : Bool := false
  leading : Nat := 0
  /-- Style of the table (rich applies it to the borders). -/
  style : StyleLike := "none"
  rowStyles : Array StyleLike := #[]
  headerStyle : StyleLike := "table.header"
  footerStyle : StyleLike := "table.footer"
  borderStyle : StyleLike := .none
  titleStyle : Option StyleLike := none
  captionStyle : Option StyleLike := none
  titleJustify : JustifyMethod := .center
  captionJustify : JustifyMethod := .center
  highlight : Bool := false
  deriving Inhabited

namespace Table

/-- rich `Table.add_column`: add a column (returns the updated table). -/
def addColumn (t : Table) (header : Cell := Cell.empty) (footer : Cell := Cell.empty)
    (headerStyle : StyleLike := .none) (highlight : Option Bool := none)
    (footerStyle : StyleLike := .none) (style : StyleLike := .none)
    (justify : JustifyMethod := .left) (vertical : VerticalAlignMethod := .top)
    (overflow : OverflowMethod := .ellipsis) (width : Option Nat := none)
    (minWidth : Option Nat := none) (maxWidth : Option Nat := none) (ratio : Option Nat := none)
    (noWrap := false) : Table :=
  let column : Column :=
    { index := t.columns.size, header, footer, headerStyle, highlight := highlight.getD t.highlight,
      footerStyle, style, justify, vertical, overflow, width, minWidth, maxWidth, ratio, noWrap }
  { t with columns := t.columns.push column }

/-- Append a `Column` object, as rich's constructor does for `Column` headers. -/
def appendColumn (t : Table) (column : Column) : Table :=
  { t with columns := t.columns.push { column with index := t.columns.size } }

/-- rich `Table(...)`. -/
def new (headers : List TableHeader := []) (title : Option TextType := none)
    (caption : Option TextType := none) (width : Option Nat := none) (minWidth : Option Nat := none)
    (box : Option Box := some Box.HEAVY_HEAD) (safeBox : Option Bool := none)
    (padding : PaddingDimensions := ⟨0, 1, 0, 1⟩) (collapsePadding := false) (padEdge := true)
    (expand := false) (showHeader := true) (showFooter := false) (showEdge := true)
    (showLines := false) (leading : Nat := 0) (style : StyleLike := "none")
    (rowStyles : List StyleLike := []) (headerStyle : StyleLike := "table.header")
    (footerStyle : StyleLike := "table.footer") (borderStyle : StyleLike := .none)
    (titleStyle : Option StyleLike := none) (captionStyle : Option StyleLike := none)
    (titleJustify : JustifyMethod := .center) (captionJustify : JustifyMethod := .center)
    (highlight := false) : Table :=
  let t : Table :=
    { title, caption, width, minWidth, box, safeBox, padding, collapsePadding, padEdge, expand,
      showHeader, showFooter, showEdge, showLines, leading, style, rowStyles := rowStyles.toArray,
      headerStyle, footerStyle, borderStyle, titleStyle, captionStyle, titleJustify, captionJustify,
      highlight }
  headers.foldl (init := t) fun t h => match h with
    | .name s => t.addColumn (Cell.mk (.str s) none)
    | .column c => t.appendColumn c

/-- rich `Table.grid`: a table with no borders or headers, for layout. -/
def grid (headers : List TableHeader := []) (padding : PaddingDimensions := 0)
    (collapsePadding := true) (padEdge := false) (expand := false) : Table :=
  new headers (box := none) (padding := padding) (collapsePadding := collapsePadding)
    (showHeader := false) (showFooter := false) (showEdge := false) (padEdge := padEdge)
    (expand := expand)

/-- rich `Table.expand` (the property): expand if asked to or if a width is set. -/
def expanded (t : Table) : Bool := t.expand || t.width.isSome

/-- Number of cells taken by borders (rich `_extra_width`; negative for a boxed table with
no columns and no edge). -/
def extraWidth (t : Table) : Int :=
  match t.box with
  | some _ => (if t.showEdge then 2 else 0) + (t.columns.size : Int) - 1
  | none => 0

/-- Number of rows (rich `row_count`). -/
def rowCount (t : Table) : Nat := t.rows.size

/-- rich `Table.add_row`: add a row of cells; `none` is an empty cell. Extra cells add new
columns. Returns the updated table. -/
def addRow (t : Table) (renderables : List (Option Cell)) (style : Option StyleLike := none)
    (endSection := false) : Table := Id.run do
  let mut columns := t.columns
  let mut cellRenderables := renderables.toArray
  if cellRenderables.size < columns.size then
    cellRenderables := cellRenderables ++ Array.replicate (columns.size - cellRenderables.size) none
  let rows := t.rows
  let nRows := rows.size
  -- take the arrays out of `t` so they are updated in place
  let t := { t with columns := #[], rows := #[] }
  for index in [0:cellRenderables.size] do
    if index == columns.size then
      columns := columns.push
        { index, highlight := t.highlight, cells := Array.replicate nRows (Cell.mk (.text (Text.new "")) none) }
    let cell := cellRenderables[index]!.getD Cell.empty
    columns := columns.modify index fun c => { c with cells := c.cells.push cell }
  return { t with columns, rows := rows.push { style, endSection } }

/-- `addRow` for a list of values of one renderable type, e.g. a `List String` of markup. -/
def addRowOf [ToRenderable α] (t : Table) (renderables : List α) (style : Option StyleLike := none)
    (endSection := false) : Table :=
  t.addRow (renderables.map fun r => some (Cell.of r)) style endSection

/-- Update the column at index `i` (rich: assigning to `table.columns[i].…`). -/
def modifyColumn (t : Table) (i : Nat) (f : Column → Column) : Table :=
  { t with columns := t.columns.modify i fun col => { f col with index := col.index, cells := col.cells } }

/-- rich `Table.add_section`: end the current section (draw a line under the last row). -/
def addSection (t : Table) : Table :=
  if t.rows.isEmpty then t
  else { t with rows := t.rows.modify (t.rows.size - 1) fun r => { r with endSection := true } }

/-- The style of a body row (rich `get_row_style`). -/
def getRowStyle (t : Table) (c : Console) (index : Nat) : Style :=
  let s := if t.rowStyles.isEmpty then Style.null
    else Style.null ++ c.getStyle t.rowStyles[index % t.rowStyles.size]!
  match t.rows[index]?.bind (·.style) with
  | some rs => s ++ c.getStyle rs
  | none => s

/-- Horizontal padding of a column (rich `_get_padding_width`). -/
def getPaddingWidth (t : Table) (columnIndex : Nat) : Nat :=
  let padRight := t.padding.right
  -- with collapse_padding rich sets pad_left = 0 then pad_right = abs(pad_left - pad_right)
  let padLeft := if t.collapsePadding then 0 else t.padding.left
  let padLeft := if !t.padEdge && columnIndex == 0 then 0 else padLeft
  let padRight := if !t.padEdge && columnIndex + 1 == t.columns.size then 0 else padRight
  padLeft + padRight

/-- Header, body and footer cells of a column, padded and styled (rich `_get_cells`). -/
def getCells (t : Table) (c : Console) (columnIndex : Nat) (column : Column) : Array TableCell := Id.run do
  let p := t.padding
  let anyPadding := p.top != 0 || p.right != 0 || p.bottom != 0 || p.left != 0
  let firstColumn := columnIndex == 0
  let lastColumn := columnIndex + 1 == t.columns.size
  let getPadding (firstRow lastRow : Bool) : Nat × Nat × Nat × Nat :=
    let (top, right, bottom, left) := (p.top, p.right, p.bottom, p.left)
    let left := if t.collapsePadding && !firstColumn then left - right else left
    let bottom := if t.collapsePadding && !lastRow then top - bottom else bottom
    if t.padEdge then (top, right, bottom, left) else
    let left := if firstColumn then 0 else left
    let right := if lastColumn then 0 else right
    let top := if firstRow then 0 else top
    let bottom := if lastRow then 0 else bottom
    (top, right, bottom, left)
  let mut raw : Array (Style × Cell) := Array.mkEmpty (column.cells.size + 2)
  if t.showHeader then
    raw := raw.push (c.getStyle t.headerStyle ++ c.getStyle column.headerStyle, column.header)
  let cellStyle := c.getStyle column.style
  for cell in column.cells do raw := raw.push (cellStyle, cell)
  if t.showFooter then
    raw := raw.push (c.getStyle t.footerStyle ++ c.getStyle column.footerStyle, column.footer)
  if anyPadding then
    let n := raw.size
    -- rich caches the four (first, last) paddings
    let pMid := getPadding false false
    return raw.mapIdx fun i (style, cell) =>
      let first := i == 0
      let last := i + 1 == n
      let (top, right, bottom, left) := if first || last then getPadding first last else pMid
      { style, vertical := cell.vertical.getD column.vertical,
        renderable := Padding.toRenderable { renderable := cell.renderable, top, right, bottom, left } }
  else
    return raw.map fun (style, cell) =>
      { style, renderable := cell.renderable, vertical := cell.vertical.getD column.vertical }

/-- Minimum and maximum widths of a column (rich `_measure_column`). -/
def measureColumn (t : Table) (c : Console) (o : ConsoleOptions) (column : Column) : Measurement :=
  let maxWidth := o.maxWidth
  if maxWidth < 1 then ⟨0, 0⟩ else
  let paddingWidth := t.getPaddingWidth column.index
  match column.width with
  | some w => (Measurement.mk (w + paddingWidth) (w + paddingWidth)).withMaximum maxWidth
  | none =>
    let cells := t.getCells c column.index column
    let m : Measurement :=
      if cells.isEmpty then ⟨1, maxWidth⟩
      else cells.foldl (init := ⟨0, 0⟩) fun acc cell =>
        let m := c.measure cell.renderable (some o)
        ⟨max acc.minimum m.minimum, max acc.maximum m.maximum⟩
    (m.withMaximum maxWidth).clamp (column.minWidth.map (· + paddingWidth))
      (column.maxWidth.map (· + paddingWidth))

private def sumNat (xs : Array Nat) : Nat := xs.foldl (· + ·) 0
private def sumInt (xs : Array Int) : Int := xs.foldl (· + ·) 0

/-! Rich's width arithmetic can go negative (e.g. a flexible column with ratio 0, or a table
narrower than its borders), so widths are computed with `Int` exactly as in Python. A negative
width renders like a zero width, but it still counts in the table's total width. -/

/-- rich `ratio_distribute` over integers. -/
private def ratioDistributeInt (total : Int) (ratios : Array Int) (minimums : Option (Array Int) := none) :
    Array Int := Id.run do
  let ratios := match minimums with
    | some ms => if ms.isEmpty then ratios else (ratios.zip ms).map fun ((r, m) : Int × Int) => if m != 0 then r else 0
    | none => ratios
  let mins := match minimums with
    | some ms => if ms.isEmpty then Array.replicate ratios.size 0 else ms
    | none => Array.replicate ratios.size 0
  let mut totalRatio : Int := sumInt ratios
  let mut totalRemaining := total
  let mut out : Array Int := Array.mkEmpty ratios.size
  for i in [0:ratios.size] do
    let ratio := ratios[i]!
    let distributed : Int :=
      if totalRatio > 0 then max mins[i]! (-(Int.fdiv (-(ratio * totalRemaining)) totalRatio))
      else totalRemaining
    out := out.push distributed
    totalRatio := totalRatio - ratio
    totalRemaining := totalRemaining - distributed
  return out

/-- rich `ratio_reduce` over integers. -/
private def ratioReduceInt (total : Int) (ratios maximums values : Array Int) : Array Int := Id.run do
  let ratios := (ratios.zip maximums).map fun ((r, m) : Int × Int) => if m != 0 then r else 0
  let mut totalRatio : Int := sumInt ratios
  if totalRatio == 0 then return values
  let mut totalRemaining := total
  let mut out : Array Int := Array.mkEmpty values.size
  for i in [0:values.size] do
    let ratio := ratios[i]!
    let value := values[i]!
    if ratio != 0 && totalRatio > 0 then
      -- Python: round(ratio * total_remaining / total_ratio), round half to even
      let q := ratio * totalRemaining
      let distributed := min maximums[i]!
        (if totalRatio > 0 then roundDiv q totalRatio.toNat else 0)
      out := out.push (value - distributed)
      totalRemaining := totalRemaining - distributed
      totalRatio := totalRatio - ratio
    else
      out := out.push value
  return out

/-- Reduce widths so the table fits, narrowing the widest wrappable columns first
(rich `_collapse_widths`). -/
def collapseWidths (widths : Array Int) (wrapable : Array Bool) (maxWidth : Int) : Array Int := Id.run do
  let mut widths := widths
  let mut totalWidth := sumInt widths
  let mut excessWidth : Int := totalWidth - maxWidth
  if wrapable.any id then
    while totalWidth != 0 && excessWidth > 0 do
      let pairs := widths.zip wrapable
      let maxColumn : Int := (pairs.foldl (fun (acc : Option Int) (w, wrap) =>
        if wrap then some (match acc with | some a => max a w | none => w) else acc) none).getD 0
      let secondMaxColumn : Int := (pairs.foldl (fun (acc : Option Int) (w, wrap) =>
        let v := if wrap && w != maxColumn then w else 0
        some (match acc with | some a => max a v | none => v)) none).getD 0
      let columnDifference := maxColumn - secondMaxColumn
      let ratios : Array Int := pairs.map fun (w, wrap) => if w == maxColumn && wrap then 1 else 0
      if !ratios.any (· != 0) || columnDifference == 0 then break
      let maxReduce := Array.replicate widths.size (min excessWidth columnDifference)
      widths := ratioReduceInt excessWidth ratios maxReduce widths
      totalWidth := sumInt widths
      excessWidth := totalWidth - maxWidth
  return widths

/-- Calculate the widths of the columns to fit `maxWidth` (rich `_calculate_column_widths`).
`o` should have its width set to `maxWidth` (clamped at zero); `maxWidth` may be negative, and
so may the resulting widths in degenerate cases (as in rich). -/
def calculateColumnWidths (t : Table) (c : Console) (o : ConsoleOptions) (maxWidth : Int) : Array Int := Id.run do
  let columns := t.columns
  let widthRanges := columns.map (t.measureColumn c o)
  let mut widths : Array Int := widthRanges.map fun r => if r.maximum == 0 then 1 else r.maximum
  let extraWidth := t.extraWidth
  if t.expanded then
    let flexColumns := columns.filter (·.flexible)
    let ratios := flexColumns.map (·.ratio.getD 0)
    if ratios.any (· != 0) then
      let fixedWidths : Array Nat :=
        (widthRanges.zip columns).map fun (r, col) => if col.flexible then 0 else r.maximum
      let flexMinimum : Array Int := flexColumns.map fun col =>
        ((match col.width with | some w => if w == 0 then 1 else w | none => 1) +
          t.getPaddingWidth col.index : Nat)
      let flexibleWidth : Int := maxWidth - sumNat fixedWidths
      let flexWidths := ratioDistributeInt flexibleWidth (ratios.map Int.ofNat) (some flexMinimum)
      let mut j := 0
      for i in [0:columns.size] do
        if columns[i]!.flexible then
          widths := widths.set! i ((fixedWidths[i]! : Int) + flexWidths[j]!)
          j := j + 1
  let mut tableWidth := sumInt widths
  if tableWidth > maxWidth then
    widths := collapseWidths widths (columns.map fun col => col.width.isNone && !col.noWrap) maxWidth
    tableWidth := sumInt widths
    if tableWidth > maxWidth then
      let excessWidth := tableWidth - maxWidth
      widths := ratioReduceInt excessWidth (Array.replicate widths.size 1) widths widths
      tableWidth := sumInt widths
    widths := (widths.zip columns).map fun (w, col) =>
      ((t.measureColumn c (o.updateWidth w.toNat) col).maximum : Int)
  let belowMin := match t.minWidth with
    | some mw => tableWidth < (mw : Int) - extraWidth
    | none => false
  if (tableWidth < maxWidth && t.expanded) || belowMin then
    let maxW : Int := match t.minWidth with
      | none => maxWidth
      | some mw => min ((mw : Int) - extraWidth) maxWidth
    let padWidths := ratioDistributeInt (maxW - tableWidth) widths
    widths := (widths.zip padWidths).map fun (w, p) => w + p
  return widths

/-- Convert string cells to `Text` once, instead of processing their markup every time they are
measured and rendered. The output is unchanged: rich measures strings with
`render_str(…, markup=options.markup, highlight=False)` and renders them with
`highlight=column.highlight`, so the conversion applies to all columns when measuring
(`forRender := false`) and to columns without highlighting when rendering. -/
private def prepareCells (t : Table) (c : Console) (o : ConsoleOptions) (forRender : Bool) : Table :=
  let conv (cell : Cell) : Cell := match cell.renderable with
    | .str s => { cell with renderable := .text (c.renderStr s (markup := o.markup) (highlight := some false)) }
    | _ => cell
  { t with columns := t.columns.map fun col =>
      if forRender && col.highlight then col
      else { col with header := conv col.header, footer := conv col.footer, cells := col.cells.map conv } }

/-- Measure the table (rich `Table.__rich_measure__`). -/
def measure (t : Table) (c : Console) (o : ConsoleOptions) : Measurement :=
  let t := t.prepareCells c o false
  let maxWidth : Int := (t.width.getD o.maxWidth : Nat)
  let extraWidth := t.extraWidth
  let inner := maxWidth - extraWidth
  let maxWidth := sumInt (t.calculateColumnWidths c (o.updateWidth inner.toNat) inner)
  let measurements := t.columns.map fun col => t.measureColumn c (o.updateWidth maxWidth.toNat) col
  let minimumWidth : Int := (sumNat (measurements.map (·.minimum)) : Int) + extraWidth
  let maximumWidth : Int := match t.width with
    | none => (sumNat (measurements.map (·.maximum)) : Int) + extraWidth
    | some w => w
  (Measurement.mk minimumWidth.toNat maximumWidth.toNat).clamp t.minWidth

/-- Render the rows and borders (rich `Table._render`). -/
def renderRows (t : Table) (c : Console) (o : ConsoleOptions) (widths : Array Nat) : Array Segment := Id.run do
  let tableStyle := c.getStyle t.style
  let borderStyle := tableStyle ++ c.getStyle t.borderStyle
  let bs : Option Style := some borderStyle
  let columns := t.columns
  let columnCells := columns.mapIdx fun i col => t.getCells c i col
  -- rich zips the columns' cells, stopping at the shortest column
  let nRows := columnCells.foldl (fun acc cs => min acc cs.size) (columnCells[0]?.map (·.size) |>.getD 0)
  let box? := t.box.map fun b => b.substitute o (safe := pickBool [t.safeBox, some c.safeBox])
  let box? := if t.showHeader then box? else box?.map (·.getPlainHeadedBox)
  let newLine := Segment.line
  let showHeader := t.showHeader
  let showFooter := t.showFooter
  let showEdge := t.showEdge
  let nCols := min widths.size columns.size
  let mut out : Array Segment := #[]
  if let some b := box? then
    if showEdge then out := out.push ⟨b.getTop widths, bs, none⟩ |>.push newLine
  for index in [0:nRows] do
    let first := index == 0
    let last := index + 1 == nRows
    let headerRow := first && showHeader
    let footerRow := last && showFooter
    let rowIndex := if showHeader then index - 1 else index
    let row : Option Row := if !headerRow && !footerRow then t.rows[rowIndex]? else none
    let rowStyle := if headerRow || footerRow then Style.null else t.getRowStyle c rowIndex
    let mut maxHeight := 1
    let mut cells : Array (Array (Array Segment)) := Array.mkEmpty nCols
    for i in [0:nCols] do
      let width := widths[i]!
      let cell := columnCells[i]![index]!
      let column := columns[i]!
      let ro := o.update (width := some width) (justify := some (some column.justify))
        (noWrap := some (some column.noWrap)) (overflow := some (some column.overflow))
        (height := some none) (highlight := some (some column.highlight))
      let lines := c.renderLines cell.renderable (some ro) (style := some (cell.style ++ rowStyle))
      maxHeight := max maxHeight lines.size
      cells := cells.push lines
    let rowHeight := cells.foldl (fun acc l => max acc l.size) 0
    cells := cells.mapIdx fun i lines =>
      let cell := columnCells[i]![index]!
      let width := widths[i]!
      let style := cell.style ++ rowStyle
      let vertical := if headerRow then .bottom else if footerRow then .top else cell.vertical
      let aligned := match vertical with
        | .top => Segment.alignTop lines width rowHeight style
        | .middle => Segment.alignMiddle lines width rowHeight style
        | .bottom => Segment.alignBottom lines width rowHeight style
      Segment.setShape aligned width (some maxHeight)
    match box? with
    | some b =>
      if last && showFooter then
        out := out.push ⟨b.getRow widths .foot showEdge, bs, none⟩ |>.push newLine
      let (left, right, divider) :=
        if first then (b.headLeft, b.headRight, b.headVertical)
        else if last then (b.footLeft, b.footRight, b.footVertical)
        else (b.midLeft, b.midRight, b.midVertical)
      let leftSeg : Segment := ⟨left, bs, none⟩
      let rightSeg : Segment := ⟨right, bs, none⟩
      let dividerSeg : Segment :=
        if (strip divider).isEmpty then ⟨divider, some (rowStyle.backgroundStyle ++ borderStyle), none⟩
        else ⟨divider, bs, none⟩
      for lineNo in [0:maxHeight] do
        if showEdge then out := out.push leftSeg
        for i in [0:cells.size] do
          out := out ++ cells[i]![lineNo]!
          if i + 1 < cells.size then out := out.push dividerSeg
        if showEdge then out := out.push rightSeg
        out := out.push newLine
    | none =>
      for lineNo in [0:maxHeight] do
        for rendered in cells do out := out ++ rendered[lineNo]!
        out := out.push newLine
    if let some b := box? then
      if first && showHeader then
        out := out.push ⟨b.getRow widths .head showEdge, bs, none⟩ |>.push newLine
      let endSection := match row with | some r => r.endSection | none => false
      if t.showLines || t.leading != 0 || endSection then
        if !last && !(showFooter && index + 2 ≥ nRows) && !(showHeader && headerRow) then
          if t.leading != 0 then
            out := out.push ⟨strRepeat (b.getRow widths .mid showEdge) t.leading, bs, none⟩
          else
            out := out.push ⟨b.getRow widths .row showEdge, bs, none⟩
          out := out.push newLine
  if let some b := box? then
    if showEdge then out := out.push ⟨b.getBottom widths, bs, none⟩ |>.push newLine
  return out

/-- Render the table (rich `Table.__rich_console__`). -/
def render (t : Table) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  if t.columns.isEmpty then return #[Segment.line]
  let t := t.prepareCells c o true
  let maxWidth : Int := (t.width.getD o.maxWidth : Nat)
  let extraWidth := t.extraWidth
  let inner := maxWidth - extraWidth
  let widthsInt := t.calculateColumnWidths c (o.updateWidth inner.toNat) inner
  let tableWidth : Int := sumInt widthsInt + extraWidth
  -- a negative column width renders as a zero width
  let widths := widthsInt.map Int.toNat
  let renderOptions := o.update (width := some tableWidth.toNat) (highlight := some (some t.highlight))
    (height := some none)
  let annotation (text : TextType) (style : StyleLike) (justify : JustifyMethod) : Array Segment :=
    let renderText : Text := match text with
      | .str s => c.renderStr s style (highlight := some false)
      | .text t => t
    c.render (.text renderText) (some (renderOptions.update (justify := some (some justify))))
  let mut out : Array Segment := #[]
  if let some title := t.title then
    if !title.isEmpty then
      out := out ++ annotation title (t.titleStyle.getD "table.title") t.titleJustify
  out := out ++ t.renderRows c renderOptions widths
  if let some caption := t.caption then
    if !caption.isEmpty then
      out := out ++ annotation caption (t.captionStyle.getD "table.caption") t.captionJustify
  return out

def toRenderable (t : Table) : Renderable := .custom { render := t.render, measure := some t.measure }
instance : ToRenderable Table := ⟨toRenderable⟩
instance : Coe Table Renderable := ⟨toRenderable⟩

end Table
end Rich
