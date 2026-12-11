import Rich.Style
import Rich.Cells

/-!
# Segments

A `Segment` is a piece of text with a single style — the unit of output
(rich `segment.py`), plus terminal control codes (rich `control.py`).
-/

namespace Rich

/-- A terminal control code (rich `ControlType` with parameters). -/
inductive ControlCode where
  | bell
  | carriageReturn
  | home
  | clear
  | showCursor
  | hideCursor
  | enableAltScreen
  | disableAltScreen
  | cursorUp (n : Nat)
  | cursorDown (n : Nat)
  | cursorForward (n : Nat)
  | cursorBackward (n : Nat)
  | cursorMoveToColumn (x : Nat)
  | cursorMoveTo (x y : Nat)
  | eraseInLine (mode : Nat)
  | setWindowTitle (title : String)
  deriving BEq, Repr, Inhabited

namespace ControlCode
/-- The escape sequence for a control code (rich `CONTROL_CODES_FORMAT`). -/
def render : ControlCode → String
  | .bell => "\x07"
  | .carriageReturn => "\r"
  | .home => "\x1b[H"
  | .clear => "\x1b[2J"
  | .enableAltScreen => "\x1b[?1049h"
  | .disableAltScreen => "\x1b[?1049l"
  | .showCursor => "\x1b[?25h"
  | .hideCursor => "\x1b[?25l"
  | .cursorUp n => s!"\x1b[{n}A"
  | .cursorDown n => s!"\x1b[{n}B"
  | .cursorForward n => s!"\x1b[{n}C"
  | .cursorBackward n => s!"\x1b[{n}D"
  | .cursorMoveToColumn x => s!"\x1b[{x + 1}G"
  | .eraseInLine m => s!"\x1b[{m}K"
  | .cursorMoveTo x y => s!"\x1b[{y + 1};{x + 1}H"
  | .setWindowTitle t => s!"\x1b]0;{t}\x07"
end ControlCode

/-- A piece of text with an optional style, or a control sequence (rich `Segment`). -/
structure Segment where
  text : String
  style : Option Style := none
  control : Option (Array ControlCode) := none
  deriving BEq, Repr, Inhabited

namespace Segment

/-- A segment holding control codes, rendered to their escape sequences. -/
def ofControl (codes : Array ControlCode) : Segment :=
  { text := String.join (codes.toList.map ControlCode.render), control := some codes }

@[inline] def isControl (s : Segment) : Bool := s.control.isSome

/-- Cell width (0 for control segments). -/
@[inline] def cellLength (s : Segment) : Nat := if s.isControl then 0 else cellLen s.text

/-- A newline segment. -/
def line : Segment := ⟨"\n", none, none⟩

@[inline] def styled (text : String) (style : Style) : Segment := ⟨text, some style, none⟩
@[inline] def plain (text : String) : Segment := ⟨text, none, none⟩
/-- Segment with an optional style. -/
@[inline] def mk' (text : String) (style : Option Style) : Segment := ⟨text, style, none⟩

private def splitCellsSlow (seg : Segment) (cut : Nat) : Segment × Segment := Id.run do
  let text := seg.text
  let len := text.length
  let cellLength := seg.cellLength
  if cut ≥ cellLength then return (seg, { seg with text := "" })
  let cs := text.toList.toArray
  let mut pos : Nat := cut * len / cellLength
  let mut fuel := 2 * len + 4
  while fuel > 0 do
    fuel := fuel - 1
    let before := sliceL text len 0 pos
    let cellPos := cellLen before
    if cellPos == cut then
      return ({ seg with text := before }, { seg with text := sliceL text len pos len })
    if cellPos + 1 == cut && pos < cs.size && charCellSize cs[pos]! == 2 then
      return ({ seg with text := before ++ " " }, { seg with text := " " ++ sliceL text len (pos + 1) len })
    if cellPos == cut + 1 && pos > 0 && charCellSize cs[pos - 1]! == 2 then
      return ({ seg with text := sliceL text len 0 (pos - 1) ++ " " }, { seg with text := " " ++ sliceL text len pos len })
    if cellPos < cut then pos := pos + 1 else pos := pos - 1
  return (seg, { seg with text := "" })

/-- Split a segment at a cell offset (rich `Segment.split_cells`). -/
def splitCells (seg : Segment) (cut : Nat) : Segment × Segment :=
  if Cells.isSingleCellWidths seg.text then
    let len := seg.text.length
    if cut ≥ len then (seg, { seg with text := "" })
    else ({ seg with text := sliceL seg.text len 0 cut }, { seg with text := sliceL seg.text len cut len })
  else splitCellsSlow seg cut

/-- Apply a style beneath (`style + segment.style`) and/or above (`segment.style + post`) each
segment (rich `Segment.apply_style`). -/
def applyStyle (segments : Array Segment) (style : Option Style := none) (postStyle : Option Style := none) :
    Array Segment := Id.run do
  let mut segs := segments
  if let some st := style then
    if !st.isNull then
      segs := segs.map fun s => if s.isControl then { s with style := none } else { s with style := some (st.addOpt s.style) }
  if let some ps := postStyle then
    if !ps.isNull then
      segs := segs.map fun s =>
        if s.isControl then { s with style := none }
        else { s with style := some (match s.style with | some st => if st.isNull then ps else st ++ ps | none => ps) }
  return segs

/-- Keep only control (or only non-control) segments. -/
def filterControl (segments : Array Segment) (isControl := false) : Array Segment :=
  segments.filter fun s => s.isControl == isControl

/-- Split segments into lines at newlines (rich `Segment.split_lines`). -/
def splitLines (segments : Array Segment) : Array (Array Segment) := Id.run do
  let mut lines : Array (Array Segment) := #[]
  let mut line : Array Segment := #[]
  for seg in segments do
    if !seg.isControl && hasChar seg.text '\n' then
      let parts := seg.text.splitOn "\n"
      let n := parts.length
      let mut i := 0
      for part in parts do
        if !part.isEmpty then line := line.push ⟨part, seg.style, none⟩
        if i + 1 < n then
          lines := lines.push line
          line := #[]
        i := i + 1
    else line := line.push seg
  if !line.isEmpty then lines := lines.push line
  return lines

/-- Like `splitLines` but also reports whether each line ended with a newline. -/
def splitLinesTerminator (segments : Array Segment) : Array (Array Segment × Bool) := Id.run do
  let mut lines : Array (Array Segment × Bool) := #[]
  let mut line : Array Segment := #[]
  for seg in segments do
    if !seg.isControl && hasChar seg.text '\n' then
      let parts := seg.text.splitOn "\n"
      let n := parts.length
      let mut i := 0
      for part in parts do
        if !part.isEmpty then line := line.push ⟨part, seg.style, none⟩
        if i + 1 < n then
          lines := lines.push (line, true)
          line := #[]
        i := i + 1
    else line := line.push seg
  if !line.isEmpty then lines := lines.push (line, false)
  return lines

/-- Sum of cell lengths of a line (rich `Segment.get_line_length`). -/
def getLineLength (line : Array Segment) : Nat :=
  line.foldl (fun acc s => if s.isControl then acc else acc + cellLen s.text) 0

/-- Crop or pad a line to exactly `length` cells (rich `Segment.adjust_line_length`). -/
def adjustLineLength (line : Array Segment) (length : Nat) (style : Option Style := none) (pad := true) :
    Array Segment := Id.run do
  let lineLength := getLineLength line
  if lineLength < length then
    if pad then return line.push ⟨"".pushn ' ' (length - lineLength), style, none⟩
    else return line
  else if lineLength > length then
    let mut newLine : Array Segment := #[]
    let mut ll := 0
    for seg in line do
      let sl := seg.cellLength
      if ll + sl < length || seg.isControl then
        newLine := newLine.push seg
        ll := ll + sl
      else
        newLine := newLine.push ⟨setCellSize seg.text (length - ll), seg.style, none⟩
        break
    return newLine
  else return line

/-- Split into lines, cropping/padding each to `length` (rich `Segment.split_and_crop_lines`). -/
def splitAndCropLines (segments : Array Segment) (length : Nat) (style : Option Style := none)
    (pad := true) (includeNewLines := true) : Array (Array Segment) := Id.run do
  let mut lines : Array (Array Segment) := #[]
  let mut line : Array Segment := #[]
  for seg in segments do
    if !seg.isControl && hasChar seg.text '\n' then
      let parts := seg.text.splitOn "\n"
      let n := parts.length
      let mut i := 0
      for part in parts do
        if !part.isEmpty then line := line.push ⟨part, seg.style, none⟩
        if i + 1 < n then
          let mut cropped := adjustLineLength line length style pad
          if includeNewLines then cropped := cropped.push Segment.line
          lines := lines.push cropped
          line := #[]
        i := i + 1
    else line := line.push seg
  if !line.isEmpty then lines := lines.push (adjustLineLength line length style pad)
  return lines

/-- `(max width, height)` of lines. -/
def getShape (lines : Array (Array Segment)) : Nat × Nat :=
  (lines.foldl (fun acc l => max acc (getLineLength l)) 0, lines.size)

/-- Set lines to a given width and height (rich `Segment.set_shape`). -/
def setShape (lines : Array (Array Segment)) (width : Nat) (height : Option Nat := none)
    (style : Option Style := none) (newLines := false) : Array (Array Segment) := Id.run do
  let h := match height with | some 0 | none => lines.size | some h => h
  let blank : Array Segment :=
    if newLines then #[⟨"".pushn ' ' width ++ "\n", style, none⟩] else #[⟨"".pushn ' ' width, style, none⟩]
  -- rich adjusts *all* lines (it slices then overwrites with the full list)
  let mut shaped := lines.map fun l => adjustLineLength l width style
  while shaped.size < h do shaped := shaped.push blank
  return shaped

private def blankLine (width : Nat) (style : Style) (newLines : Bool) : Segment :=
  if newLines then ⟨"".pushn ' ' width ++ "\n", some style, none⟩ else ⟨"".pushn ' ' width, some style, none⟩

/-- Pad lines at the bottom to `height` (rich `Segment.align_top`). -/
def alignTop (lines : Array (Array Segment)) (width height : Nat) (style : Style) (newLines := false) :
    Array (Array Segment) :=
  if lines.size == height then lines else
  let ls := lines.extract 0 height
  ls ++ Array.replicate (height - ls.size) #[blankLine width style newLines]

/-- Pad lines at the top to `height` (rich `Segment.align_bottom`). -/
def alignBottom (lines : Array (Array Segment)) (width height : Nat) (style : Style) (newLines := false) :
    Array (Array Segment) :=
  if lines.size == height then lines else
  let ls := lines.extract 0 height
  Array.replicate (height - ls.size) #[blankLine width style newLines] ++ ls

/-- Center lines vertically in `height` (rich `Segment.align_middle`). -/
def alignMiddle (lines : Array (Array Segment)) (width height : Nat) (style : Style) (newLines := false) :
    Array (Array Segment) :=
  if lines.size == height then lines else
  let ls := lines.extract 0 height
  let extra := height - ls.size
  let top := extra / 2
  let blank := #[blankLine width style newLines]
  Array.replicate top blank ++ ls ++ Array.replicate (extra - top) blank

/-- Merge adjacent segments with equal styles (rich `Segment.simplify`). -/
def simplify (segments : Array Segment) : Array Segment := Id.run do
  if segments.isEmpty then return segments
  let mut out : Array Segment := #[]
  let mut last := segments[0]!
  for seg in segments[1:] do
    if last.style == seg.style && !seg.isControl then
      last := ⟨last.text ++ seg.text, last.style, none⟩
    else
      out := out.push last
      last := seg
  return out.push last

/-- Remove links from styles. -/
def stripLinks (segments : Array Segment) : Array Segment :=
  segments.map fun s => if s.isControl then s else match s.style with
    | some st => { s with style := some (st.updateLink none) }
    | none => s

/-- Remove all styles. -/
def stripStyles (segments : Array Segment) : Array Segment :=
  segments.map fun s => { s with style := none }

/-- Remove colors from styles. -/
def removeColor (segments : Array Segment) : Array Segment :=
  segments.map fun s => match s.style with
    | some st => if st.isNull then { s with style := none } else { s with style := some st.withoutColor }
    | none => s

/-- Divide segments at cell offsets `cuts` (rich `Segment.divide`). -/
def divide (segments : Array Segment) (cuts : Array Nat) : Array (Array Segment) := Id.run do
  let mut out : Array (Array Segment) := #[]
  let mut cutIdx := 0
  -- leading zero cuts yield empty lists
  while cutIdx < cuts.size && cuts[cutIdx]! == 0 do
    out := out.push #[]
    cutIdx := cutIdx + 1
  if cutIdx ≥ cuts.size then return out
  let mut cut := cuts[cutIdx]!
  let mut split : Array Segment := #[]
  let mut pos := 0
  let mut done := false
  for seg0 in segments do
    if done then break
    let mut seg := seg0
    while !seg.text.isEmpty && !done do
      let endPos := if seg.isControl then pos else pos + cellLen seg.text
      if endPos < cut then
        split := split.push seg
        pos := endPos
        break
      if endPos == cut then
        split := split.push seg
        out := out.push split
        split := #[]
        pos := endPos
        cutIdx := cutIdx + 1
        if cutIdx ≥ cuts.size then
          done := true
        else cut := cuts[cutIdx]!
        break
      else
        let (before, after) := seg.splitCells (cut - pos)
        seg := after
        split := split.push before
        out := out.push split
        split := #[]
        pos := cut
      cutIdx := cutIdx + 1
      if cutIdx ≥ cuts.size then
        if !split.isEmpty then out := out.push split
        return out
      cut := cuts[cutIdx]!
  if done then
    if !split.isEmpty then out := out.push split
    return out
  return out.push split

end Segment

/-- Control code segments (rich `Control`). -/
structure Control where
  segment : Segment
  deriving Inhabited

namespace Control
def new (codes : Array ControlCode) : Control := ⟨Segment.ofControl codes⟩
def bell : Control := new #[.bell]
def home : Control := new #[.home]
def clear : Control := new #[.clear]
/-- Move the cursor relative to its position. -/
def move (x : Int := 0) (y : Int := 0) : Control := Id.run do
  let mut codes : Array ControlCode := #[]
  if x != 0 then codes := codes.push (if x > 0 then .cursorForward x.toNat else .cursorBackward (-x).toNat)
  if y != 0 then codes := codes.push (if y > 0 then .cursorDown y.toNat else .cursorUp (-y).toNat)
  return new codes
def moveToColumn (x : Nat) (y : Int := 0) : Control :=
  if y != 0 then new #[.cursorMoveToColumn x, if y > 0 then .cursorDown y.toNat else .cursorUp (-y).toNat]
  else new #[.cursorMoveToColumn x]
def moveTo (x y : Nat) : Control := new #[.cursorMoveTo x y]
def showCursor (visible : Bool) : Control := new #[if visible then .showCursor else .hideCursor]
def altScreen (enable : Bool) : Control :=
  if enable then new #[.enableAltScreen, .home] else new #[.disableAltScreen]
def title (t : String) : Control := new #[.setWindowTitle t]
instance : ToString Control := ⟨fun c => c.segment.text⟩
end Control

/-- Remove control characters that would corrupt layout: BEL, BS, VT, FF, CR (rich `strip_control_codes`). -/
def stripControlCodes (s : String) : String :=
  if s.any (fun c => c.val == 7 || c.val == 8 || c.val == 11 || c.val == 12 || c.val == 13) then
    String.ofList (s.toList.filter fun c => !(c.val == 7 || c.val == 8 || c.val == 11 || c.val == 12 || c.val == 13))
  else s

/-- Escape control characters as `\a`, `\b` etc. (rich `escape_control_codes`). -/
def escapeControlCodes (s : String) : String :=
  String.join <| s.toList.map fun c => match c.val with
    | 7 => "\\a" | 8 => "\\b" | 11 => "\\v" | 12 => "\\f" | 13 => "\\r" | _ => c.toString

end Rich
