import Rich.Util
import Rich.Data.CellWidths

/-!
# Cell widths

Terminal cell width of characters and strings (rich `cells.py`), including
rich's handling of zero-width joiners (U+200D) and the emoji variation
selector (U+FE0F).
-/

namespace Rich.Cells

/-- Parsed width table: parallel arrays of range starts, ends and widths. -/
structure WidthTable where
  starts : Array UInt32
  ends : Array UInt32
  widths : Array UInt8

private def parseNat (s : String) : Nat := s.toNat?.getD 0

def widthTable : Thunk WidthTable := Thunk.mk fun _ => Id.run do
  let mut st : Array UInt32 := #[]
  let mut en : Array UInt32 := #[]
  let mut wd : Array UInt8 := #[]
  for entry in Rich.Data.cellWidthsBlob.splitOn ";" do
    match entry.splitOn "," with
    | [a, b, w] =>
      st := st.push (parseNat a).toUInt32
      en := en.push (parseNat b).toUInt32
      wd := wd.push (parseNat w).toUInt8
    | _ => pure ()
  return ⟨st, en, wd⟩

def narrowToWide : Thunk (Array UInt32) := Thunk.mk fun _ =>
  (Rich.Data.narrowToWideBlob.splitOn ",").toArray.map fun s => (parseNat s).toUInt32

private def isNarrowToWide (c : Char) : Bool :=
  narrowToWide.get.contains c.val

/-- Is this character in one of rich's guaranteed single-cell ranges? -/
@[inline] def isSingleCellChar (c : Char) : Bool :=
  let o := c.val
  (32 ≤ o && o ≤ 126) || (160 ≤ o && o ≤ 172) || (174 ≤ o && o ≤ 767) ||
  (880 ≤ o && o ≤ 1154) || (9472 ≤ o && o ≤ 9724) || (10240 ≤ o && o ≤ 10495)

/-- Are all characters single-cell?  (rich `_is_single_cell_widths`) -/
@[inline] def isSingleCellWidths (s : String) : Bool := s.all isSingleCellChar

private def lookup (cp : UInt32) : Nat := Id.run do
  let t := widthTable.get
  let n := t.starts.size
  if n == 0 then return 1
  if cp > t.ends[n - 1]! then return 1
  let mut lo : Int := 0
  let mut hi : Int := n - 1
  while lo ≤ hi do
    let idx := ((lo + hi) / 2).toNat
    let s := t.starts[idx]!
    let e := t.ends[idx]!
    if cp < s then hi := idx - 1
    else if cp > e then lo := idx + 1
    else return t.widths[idx]!.toNat
  return 1

/-- Cell width of one character (rich `get_character_cell_size`). -/
def charCellSize (c : Char) : Nat :=
  let o := c.val
  if (o != 0 && o < 32) || (127 ≤ o && o < 160) then 0
  else if isSingleCellChar c then 1
  else lookup o

private def ZWJ : Char := '‍'
private def VS16 : Char := '️'

private def cellLenSlow (s : String) : Nat := Id.run do
  if !(hasChar s ZWJ) && !(hasChar s VS16) then
    return s.foldl (fun acc c => acc + charCellSize c) 0
  let cs := s.toList.toArray
  let mut total := 0
  let mut last : Option Char := none
  let mut i := 0
  while i < cs.size do
    let c := cs[i]!
    if c == ZWJ then
      i := i + 1
    else if c == VS16 then
      match last with
      | some l =>
        if isNarrowToWide l then total := total + 1
        last := none
      | none => pure ()
    else
      let w := charCellSize c
      if w != 0 then
        last := some c
        total := total + w
    i := i + 1
  return total

/-- Number of terminal cells needed to display `s` (rich `cell_len`). -/
def cellLen (s : String) : Nat :=
  if isSingleCellWidths s then s.length else cellLenSlow s

/-- Grapheme spans `(start, end, cells)` in char offsets, and the total width (rich `split_graphemes`). -/
def splitGraphemes (s : String) : Array (Nat × Nat × Nat) × Nat := Id.run do
  let cs := s.toList.toArray
  let n := cs.size
  let mut index := 0
  let mut last : Option Char := none
  let mut total := 0
  let mut spans : Array (Nat × Nat × Nat) := #[]
  while index < n do
    let c := cs[index]!
    if c == ZWJ || c == VS16 then
      if spans.isEmpty then
        spans := spans.push (index, index + 1, 0)
        index := index + 1
        continue
      if c == ZWJ then
        index := index + (if index + 1 < n then 2 else 1)
        let (st, _, cl) := spans.back!
        spans := spans.set! (spans.size - 1) (st, index, cl)
      else
        index := index + 1
        match last with
        | some l =>
          let (st, _, cl) := spans.back!
          if isNarrowToWide l then
            last := none
            spans := spans.set! (spans.size - 1) (st, index, cl + 1)
            total := total + 1
          else
            spans := spans.set! (spans.size - 1) (st, index, cl)
        | none =>
          let (st, _, cl) := spans.back!
          spans := spans.set! (spans.size - 1) (st, index, cl)
      continue
    let w := charCellSize c
    if w != 0 then
      last := some c
      spans := spans.push (index, index + 1, w)
      total := total + w
      index := index + 1
    else if !spans.isEmpty then
      let (st, _, cl) := spans.back!
      index := index + 1
      spans := spans.set! (spans.size - 1) (st, index, cl)
    else
      spans := spans.push (index, index + 1, 0)
      index := index + 1
  return (spans, total)

private def splitTextSlow (s : String) (cellPosition : Nat) : String × String := Id.run do
  if cellPosition == 0 then return ("", s)
  let (spans, cellLength) := splitGraphemes s
  let len := s.length
  if spans.isEmpty || cellLength == 0 then return (s, "")
  let mut offset : Nat := min spans.size (cellPosition * spans.size / cellLength)
  let mut leftSize := (spans.extract 0 offset).foldl (fun acc (_, _, w) => acc + w) 0
  let mut fuel := 4 * spans.size + 8
  while fuel > 0 do
    fuel := fuel - 1
    if leftSize == cellPosition then
      if offset ≥ spans.size then return (s, "")
      let (si, _, _) := spans[offset]!
      return (sliceL s len 0 si, sliceL s len si len)
    if leftSize < cellPosition then
      if offset ≥ spans.size then return (s, "")
      let (st, en, w) := spans[offset]!
      if leftSize + w > cellPosition then
        return (sliceL s len 0 st ++ " ", " " ++ sliceL s len en len)
      offset := offset + 1
      leftSize := leftSize + w
    else
      let (st, en, w) := spans[offset - 1]!
      if leftSize - w < cellPosition then
        return (sliceL s len 0 st ++ " ", " " ++ sliceL s len en len)
      offset := offset - 1
      leftSize := leftSize - w
  return (s, "")

/-- Split `s` at a cell position; a double-width character straddling the split is replaced
by spaces on both sides (rich `split_text`). -/
def splitText (s : String) (cellPosition : Nat) : String × String :=
  if isSingleCellWidths s then
    let len := s.length
    (sliceL s len 0 cellPosition, sliceL s len cellPosition len)
  else splitTextSlow s cellPosition

/-- Crop or pad `s` with spaces to exactly `total` cells (rich `set_cell_size`). -/
def setCellSize (s : String) (total : Nat) : String :=
  if isSingleCellWidths s then
    let size := s.length
    if size < total then s.pushn ' ' (total - size)
    else sliceL s size 0 total
  else if total == 0 then ""
  else
    let cs := cellLen s
    if cs == total then s
    else if cs < total then s.pushn ' ' (total - cs)
    else (splitTextSlow s total).1

/-- Split `s` into lines of at most `width` cells (rich `chop_cells`). -/
def chopCells (s : String) (width : Nat) : Array String := Id.run do
  let width := max width 1
  if isSingleCellWidths s then
    let len := s.length
    let mut out := #[]
    let mut i := 0
    while i < len do
      out := out.push (sliceL s len i (i + width))
      i := i + width
    return out
  let (spans, _) := splitGraphemes s
  let len := s.length
  let mut lineSize := 0
  let mut lines : Array String := #[]
  let mut lineOffset := 0
  for (st, _, w) in spans do
    if lineSize + w > width then
      lines := lines.push (sliceL s len lineOffset st)
      lineOffset := st
      lineSize := 0
    lineSize := lineSize + w
  if lineSize != 0 then lines := lines.push (sliceL s len lineOffset len)
  return lines

end Rich.Cells

namespace Rich
export Cells (cellLen setCellSize chopCells charCellSize)
end Rich
