import Std.Data.HashMap
import Rich.Segment
import Rich.Measure

/-!
# Text

Styled text (rich `text.py`, `_wrap.py`, `containers.Lines`). A `Text` is a
plain string plus a list of `Span`s, each applying a style to a range of
character offsets. Text can be wrapped, justified, cropped, divided and
rendered to segments.

Unlike Python, `Text` is an immutable value: methods that mutate in rich
return a new `Text` here (e.g. `t.stylize "bold" 0 5` returns the styled copy).

Functions that need to resolve style names take a `getStyle : StyleLike → Style`
argument; `Console.getStyle` provides it (see `Rich.Console`).
-/

namespace Rich

/-- How text is justified within its width. -/
inductive JustifyMethod where
  | default | left | center | right | full
  deriving BEq, Repr, Inhabited, DecidableEq

/-- What to do with text that doesn't fit. -/
inductive OverflowMethod where
  | fold | crop | ellipsis | ignore
  deriving BEq, Repr, Inhabited, DecidableEq

/-- Horizontal alignment. -/
inductive AlignMethod where
  | left | center | right
  deriving BEq, Repr, Inhabited, DecidableEq

/-- Vertical alignment. -/
inductive VerticalAlignMethod where
  | top | middle | bottom
  deriving BEq, Repr, Inhabited, DecidableEq

def JustifyMethod.ofAlign : AlignMethod → JustifyMethod
  | .left => .left | .center => .center | .right => .right

/-- A style applied to the character range `[start, stop)`. -/
structure Span where
  start : Nat
  stop : Nat
  style : StyleLike
  deriving BEq, Repr, Inhabited

namespace Span
/-- True if the span covers at least one character (rich `bool(span)`). -/
def nonEmpty (s : Span) : Bool := s.stop > s.start
def split (s : Span) (offset : Nat) : Span × Option Span :=
  if offset < s.start || offset ≥ s.stop then (s, none)
  else
    let s1 := { s with stop := min s.stop offset }
    (s1, some { s with start := s1.stop })
def move (s : Span) (offset : Nat) : Span := { s with start := s.start + offset, stop := s.stop + offset }
def rightCrop (s : Span) (offset : Nat) : Span := if offset ≥ s.stop then s else { s with stop := min offset s.stop }
def extend (s : Span) (cells : Nat) : Span := if cells == 0 then s else { s with stop := s.stop + cells }
end Span

/-- Styled text (rich `Text`). -/
structure Text where
  plain : String
  /-- Number of characters in `plain` (cached). -/
  length : Nat
  spans : Array Span := #[]
  style : StyleLike := .none
  justify : Option JustifyMethod := none
  overflow : Option OverflowMethod := none
  noWrap : Option Bool := none
  end_ : String := "\n"
  tabSize : Option Nat := none
  deriving Repr, Inhabited

/-- A list of lines of text (rich `containers.Lines`). -/
structure Lines where
  lines : Array Text := #[]
  deriving Inhabited

/-- One part of `Text.assemble`. -/
inductive TextPart where
  | str (s : String)
  | text (t : Text)
  | styled (s : String) (style : StyleLike)

instance : Coe String TextPart := ⟨.str⟩
instance : Coe Text TextPart := ⟨.text⟩
instance : Coe (String × String) TextPart := ⟨fun (s, st) => .styled s (.name st)⟩
instance : Coe (String × Style) TextPart := ⟨fun (s, st) => .styled s (.style st)⟩
instance : Coe (String × StyleLike) TextPart := ⟨fun (s, st) => .styled s st⟩

/-- Escape text so that it won't be interpreted as markup (rich `markup.escape`).
Mirrors the regex `(\\*)(\[[a-z#/@][^[]*?])`. -/
def escapeMarkup (markup : String) : String := Id.run do
  if !hasChar markup '[' && !markup.endsWith "\\" then return markup
  let cs := markup.toList.toArray
  let n := cs.size
  let isTagStart (c : Char) : Bool := ('a' ≤ c && c ≤ 'z') || c == '#' || c == '/' || c == '@'
  -- find the end (index of `]`) of a tag starting with `[` at i, if valid
  let tagEnd? (i : Nat) : Option Nat := Id.run do
    if i + 1 ≥ n || !isTagStart cs[i+1]! then return none
    let mut j := i + 2
    while j < n do
      if cs[j]! == ']' then return some j
      if cs[j]! == '[' then return none
      j := j + 1
    return none
  let mut out := ""
  let mut i := 0
  let mut pending := ""   -- run of backslashes not yet emitted
  while i < n do
    let c := cs[i]!
    if c == '\\' then
      pending := pending.push c
      i := i + 1
    else if c == '[' then
      match tagEnd? i with
      | some j =>
        out := out ++ pending ++ pending ++ "\\" ++ String.ofList (cs.extract i (j + 1)).toList
        pending := ""
        i := j + 1
      | none =>
        out := out ++ pending
        pending := ""
        out := out.push c
        i := i + 1
    else
      out := out ++ pending
      pending := ""
      out := out.push c
      i := i + 1
  out := out ++ pending
  if out.endsWith "\\" && !out.endsWith "\\\\" then out := out ++ "\\"
  return out

/-- Break positions for wrapping `text` to `width` cells (rich `_wrap.divide_line`). -/
def divideLine (text : String) (width : Nat) (fold := true) : Array Nat := Id.run do
  let cs := text.toList.toArray
  let n := cs.size
  let mut breaks : Array Nat := #[]
  let mut cellOffset : Nat := 0
  let mut pos := 0
  while pos < n do
    -- word := \s*\S+\s* matched at pos
    let mut j := pos
    while j < n && isPySpace cs[j]! do j := j + 1
    if j ≥ n then break
    while j < n && !isPySpace cs[j]! do j := j + 1
    while j < n && isPySpace cs[j]! do j := j + 1
    let start0 := pos
    let word := String.ofList (cs.extract pos j).toList
    pos := j
    let wordLength := cellLen (rstrip word)
    let remaining : Int := (width : Int) - cellOffset
    if remaining ≥ wordLength then
      cellOffset := cellOffset + cellLen word
    else if wordLength > width then
      if fold then
        let folded := chopCells word width
        let mut start := start0
        for (last, line) in loopLast folded do
          if start != 0 then breaks := breaks.push start
          if last then cellOffset := cellLen line
          else start := start + line.length
      else
        if start0 != 0 then breaks := breaks.push start0
        cellOffset := cellLen word
    else if cellOffset != 0 && start0 != 0 then
      breaks := breaks.push start0
      cellOffset := cellLen word
  return breaks

namespace Text

instance : BEq Text := ⟨fun a b => a.plain == b.plain && a.spans == b.spans⟩

/-- Create text, removing control codes that would break layout (rich `Text(...)`). -/
def new (text : String := "") (style : StyleLike := .none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none) (end_ := "\n")
    (tabSize : Option Nat := none) (spans : Array Span := #[]) : Text :=
  let s := stripControlCodes text
  { plain := s, length := s.length, spans, style, justify, overflow, noWrap, end_, tabSize }

instance : Coe String Text := ⟨fun s => Text.new s⟩
instance : ToString Text := ⟨Text.plain⟩

/-- Empty text. -/
def empty : Text := Text.new ""

def isEmpty (t : Text) : Bool := t.length == 0

/-- Cell width of the text. -/
def cellLen (t : Text) : Nat := Rich.cellLen t.plain

/-- A copy with the same settings but new plain text and no spans (rich `blank_copy`). -/
def blankCopy (t : Text) (plain : String := "") : Text :=
  Text.new plain t.style t.justify t.overflow t.noWrap t.end_ t.tabSize

/-- Remove spans beyond the end of the text (rich `_trim_spans`). -/
def trimSpans (t : Text) : Text :=
  let maxOffset := t.length
  { t with spans := t.spans.filterMap fun sp =>
      if sp.start < maxOffset then
        some (if sp.stop < maxOffset then sp else { sp with stop := min maxOffset sp.stop })
      else none }

/-- Replace the plain text, keeping spans (trimmed if the text got shorter) (rich `plain` setter). -/
def setPlain (t : Text) (newText : String) : Text :=
  if newText == t.plain then t else
  let s := stripControlCodes newText
  let oldLength := t.length
  let t' := { t with plain := s, length := s.length }
  if oldLength > t'.length then t'.trimSpans else t'

/-- Apply a style to a range (rich `stylize`). Negative offsets count from the end. -/
def stylize (t : Text) (style : StyleLike) (start : Int := 0) (stop : Option Int := none) : Text :=
  if style.isEmpty then t else
  let length : Int := t.length
  let start := if start < 0 then length + start else start
  let stop := match stop with | none => length | some e => if e < 0 then length + e else e
  if start ≥ length || stop ≤ start then t
  else { t with spans := t.spans.push ⟨start.toNat, (min length stop).toNat, style⟩ }

/-- Apply a style beneath existing styles (rich `stylize_before`). -/
def stylizeBefore (t : Text) (style : StyleLike) (start : Int := 0) (stop : Option Int := none) : Text :=
  if style.isEmpty then t else
  let length : Int := t.length
  let start := if start < 0 then length + start else start
  let stop := match stop with | none => length | some e => if e < 0 then length + e else e
  if start ≥ length || stop ≤ start then t
  else { t with spans := #[⟨start.toNat, (min length stop).toNat, style⟩] ++ t.spans }

/-- Text with a style applied to all of it as a span (rich `Text.styled`). -/
def styled (text : String) (style : StyleLike := .none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) : Text :=
  (Text.new text (justify := justify) (overflow := overflow)).stylize style

/-- Append a string (optionally styled) (rich `append` with a `str`). -/
def appendStr (t : Text) (text : String) (style : StyleLike := .none) : Text :=
  if text.isEmpty then t else
  let s := stripControlCodes text
  let len := s.length
  let spans := if style.isEmpty then t.spans else t.spans.push ⟨t.length, t.length + len, style⟩
  { t with plain := t.plain ++ s, length := t.length + len, spans }

/-- Append another text, including its style and spans (rich `append_text`). -/
def appendText (t : Text) (other : Text) : Text :=
  if other.length == 0 then t else
  let off := t.length
  let spans := if other.style.isEmpty then t.spans else t.spans.push ⟨off, off + other.length, other.style⟩
  let spans := spans ++ other.spans.map (·.move off)
  { t with plain := t.plain ++ other.plain, length := off + other.length, spans }

/-- Append string/style tokens (rich `append_tokens`). -/
def appendTokens (t : Text) (tokens : List (String × StyleLike)) : Text :=
  tokens.foldl (fun acc (s, st) =>
    let s := stripControlCodes s
    let len := s.length
    let spans := if st.isEmpty then acc.spans else acc.spans.push ⟨acc.length, acc.length + len, st⟩
    { acc with plain := acc.plain ++ s, length := acc.length + len, spans }) t

instance : Append Text := ⟨appendText⟩
instance : HAppend Text String Text := ⟨fun t s => t.appendStr s⟩

/-- Build text from parts (rich `Text.assemble`). -/
def assemble (parts : List TextPart) (style : StyleLike := .none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none) (end_ := "\n")
    (tabSize : Nat := 8) : Text :=
  parts.foldl (fun acc p => match p with
    | .str s => acc.appendStr s
    | .text t => acc.appendText t
    | .styled s st => acc.appendStr s st)
    (Text.new "" style justify overflow noWrap end_ (some tabSize))

/-- Add spans from another text (rich `copy_styles`). -/
def copyStyles (t : Text) (other : Text) : Text := { t with spans := t.spans ++ other.spans }

/-- The style at a character offset (rich `get_style_at_offset`). -/
def getStyleAtOffset (t : Text) (getStyle : StyleLike → Style) (offset : Int) : Style := Id.run do
  let offset := if offset < 0 then (t.length : Int) + offset else offset
  let mut style := getStyle t.style
  for sp in t.spans do
    if (sp.stop : Int) > offset && offset ≥ sp.start then
      style := style ++ getStyle sp.style
  return style

/-- Extend the text with spaces, extending spans that touch the end (rich `extend_style`). -/
def extendStyle (t : Text) (spaces : Nat) : Text :=
  if spaces == 0 then t else
  let pad := "".pushn ' ' spaces
  if t.spans.isEmpty then t.setPlain (t.plain ++ pad)
  else
    let endOffset := t.length
    { t with spans := t.spans.map (fun sp => if sp.stop ≥ endOffset then sp.extend spaces else sp),
             plain := t.plain ++ pad, length := t.length + spaces }

/-- Highlight occurrences of words (rich `highlight_words`); earlier words win at a position. -/
def highlightWords (t : Text) (words : List String) (style : StyleLike) (caseSensitive := true) : (Text × Nat) := Id.run do
  let words := words.filter (!·.isEmpty)
  if words.isEmpty then return (t, 0)
  let norm (c : Char) := if caseSensitive then c else c.toLower
  let cs := (t.plain.toList.map norm).toArray
  let ws := words.toArray.map fun w => (w.toList.map norm).toArray
  let mut spans := t.spans
  let mut count := 0
  let mut i := 0
  while i < cs.size do
    let mut matched := false
    for w in ws do
      if i + w.size ≤ cs.size && (List.range w.size).all (fun k => cs[i+k]! == w[k]!) then
        spans := spans.push ⟨i, i + w.size, style⟩
        count := count + 1
        i := i + w.size
        matched := true
        break
    if !matched then i := i + 1
  return ({ t with spans }, count)

/-- Remove trailing whitespace. -/
def rstrip (t : Text) : Text := t.setPlain (Rich.rstrip t.plain)

/-- Crop from the right (rich `right_crop`). -/
def rightCrop (t : Text) (amount : Nat := 1) : Text :=
  if amount == 0 then t else
  let maxOffset := t.length - amount
  { t with
    spans := t.spans.filterMap fun sp =>
      if sp.start < maxOffset then
        some (if sp.stop < maxOffset then sp else { sp with stop := min maxOffset sp.stop })
      else none
    plain := sliceL t.plain t.length 0 maxOffset
    length := maxOffset }

/-- Remove trailing whitespace beyond `size` characters (rich `rstrip_end`). -/
def rstripEnd (t : Text) (size : Nat) : Text :=
  if t.length ≤ size then t else
  let excess := t.length - size
  let ws := (t.plain.toList.reverse.takeWhile isPySpace).length
  if ws == 0 then t else t.rightCrop (min ws excess)

/-- Pad left and right (rich `pad`). -/
def pad (t : Text) (count : Nat) (character : Char := ' ') : Text :=
  if count == 0 then t else
  let p := "".pushn character count
  { t with plain := p ++ t.plain ++ p, length := t.length + 2 * count, spans := t.spans.map (·.move count) }

/-- Pad on the left (rich `pad_left`). -/
def padLeft (t : Text) (count : Nat) (character : Char := ' ') : Text :=
  if count == 0 then t else
  { t with plain := "".pushn character count ++ t.plain, length := t.length + count,
           spans := t.spans.map (·.move count) }

/-- Pad on the right (rich `pad_right`). -/
def padRight (t : Text) (count : Nat) (character : Char := ' ') : Text :=
  if count == 0 then t else
  { t with plain := t.plain.pushn character count, length := t.length + count }

/-- Set the length, padding or cropping (rich `set_length`). -/
def setLength (t : Text) (newLength : Nat) : Text :=
  if t.length < newLength then t.padRight (newLength - t.length)
  else if t.length > newLength then t.rightCrop (t.length - newLength)
  else t

/-- Remove a suffix if present. -/
def removeSuffix (t : Text) (suffix : String) : Text :=
  if !suffix.isEmpty && t.plain.endsWith suffix then t.rightCrop suffix.length else t

/-- Truncate (and optionally pad) to `maxWidth` cells (rich `truncate`). -/
def truncate (t : Text) (maxWidth : Nat) (overflow : Option OverflowMethod := none) (pad := false) : Text :=
  let ov := (overflow <|> t.overflow).getD .fold
  if ov == .ignore then t else
  let length := Rich.cellLen t.plain
  let t := if length > maxWidth then
      if ov == .ellipsis then t.setPlain (setCellSize t.plain (maxWidth - 1) ++ "…")
      else t.setPlain (setCellSize t.plain maxWidth)
    else t
  if pad && length < maxWidth then
    let spaces := maxWidth - length
    let p := t.plain.pushn ' ' spaces
    { t with plain := p, length := p.length }
  else t

/-- Align within `width` (rich `align`). -/
def align (t : Text) (align : AlignMethod) (width : Nat) (character : Char := ' ') : Text :=
  let t := t.truncate width
  let excess := width - Rich.cellLen t.plain
  if excess == 0 then t else
  match align with
  | .left => t.padRight excess character
  | .center =>
    let left := excess / 2
    (t.padLeft left character).padRight (excess - left) character
  | .right => t.padLeft excess character

/-- Join texts with this text as the separator (rich `join`). -/
def join (sep : Text) (lines : Array Text) : Text := Id.run do
  let mut plain := ""
  let mut spans : Array Span := #[]
  let mut offset := 0
  let items : Array Text :=
    if sep.length != 0 then
      (lines.mapIdx fun i l => if i + 1 < lines.size then #[l, sep] else #[l]).flatten
    else lines
  for t in items do
    plain := plain ++ t.plain
    if !t.style.isEmpty then spans := spans.push ⟨offset, offset + t.length, t.style⟩
    for sp in t.spans do spans := spans.push (sp.move offset)
    offset := offset + t.length
  return { sep.blankCopy with plain, length := offset, spans }

/-- Character offsets of non-overlapping occurrences of `sep` in `s`. -/
private def findAll (s : String) (sep : String) : Array (Nat × Nat) := Id.run do
  let cs := s.toList.toArray
  let ps := sep.toList.toArray
  let m := ps.size
  if m == 0 then return #[]
  let mut out := #[]
  let mut i := 0
  while i + m ≤ cs.size do
    let mut ok := true
    for k in [0:m] do
      if cs[i+k]! != ps[k]! then ok := false; break
    if ok then
      out := out.push (i, i + m)
      i := i + m
    else i := i + 1
  return out

/-- Divide text at character offsets (rich `divide`). -/
def divide (t : Text) (offsets : Array Nat) : Lines := Id.run do
  if offsets.isEmpty then return ⟨#[t]⟩
  let len := t.length
  let divs := #[0] ++ offsets ++ #[len]
  let ranges : Array (Nat × Nat) := (List.range (divs.size - 1)).toArray.map fun i => (divs[i]!, divs[i+1]!)
  let pieces := slicesAt t.plain len offsets
  let mut newLines : Array Text := ranges.mapIdx fun i _ =>
    Text.new (pieces[i]!) t.style t.justify t.overflow
  if t.spans.isEmpty then return ⟨newLines⟩
  let lineCount := ranges.size
  for sp in t.spans do
    let spanStart : Int := sp.start
    let spanEnd : Int := sp.stop
    let mut lower : Int := 0
    let mut upper : Int := lineCount
    let mut startLine : Int := (lower + upper) / 2
    let mut fuel := 2 * lineCount + 8
    let mut lineEnd : Int := 0
    while fuel > 0 do
      fuel := fuel - 1
      let idx := if startLine < 0 then lineCount - 1 else min startLine.toNat (lineCount - 1)
      let (ls, le) := ranges[idx]!
      lineEnd := le
      if spanStart < ls then upper := startLine - 1
      else if spanStart > le then lower := startLine + 1
      else break
      startLine := Int.fdiv (lower + upper) 2
    let startIdx := if startLine < 0 then 0 else min startLine.toNat (lineCount - 1)
    let mut endIdx := startIdx
    if spanEnd ≥ lineEnd then
      let mut endLine : Int := startIdx
      lower := startIdx
      upper := lineCount
      fuel := 2 * lineCount + 8
      while fuel > 0 do
        fuel := fuel - 1
        let idx := if endLine < 0 then lineCount - 1 else min endLine.toNat (lineCount - 1)
        let (ls, le) := ranges[idx]!
        if spanEnd < ls then upper := endLine - 1
        else if spanEnd > le then lower := endLine + 1
        else break
        endLine := Int.fdiv (lower + upper) 2
      endIdx := if endLine < 0 then 0 else min endLine.toNat (lineCount - 1)
    for lineNo in [startIdx:endIdx + 1] do
      let (ls, le) := ranges[lineNo]!
      let newStart := (spanStart - ls).toNat
      let newEnd : Int := min (spanEnd - ls) ((le : Int) - ls)
      if newEnd > newStart then
        newLines := newLines.modify lineNo fun l => { l with spans := l.spans.push ⟨newStart, newEnd.toNat, sp.style⟩ }
  return ⟨newLines⟩

/-- Split text on a separator (rich `split`). -/
def split (t : Text) (separator : String := "\n") (includeSeparator := false) (allowBlank := false) : Lines := Id.run do
  let occ := findAll t.plain separator
  if occ.isEmpty then return ⟨#[t]⟩
  let mut lines : Array Text :=
    if includeSeparator then (t.divide (occ.map (·.2))).lines
    else ((t.divide ((occ.map fun (a, b) => #[a, b]).flatten)).lines.filter (·.plain != separator))
  if !allowBlank && t.plain.endsWith separator && !lines.isEmpty then lines := lines.pop
  return ⟨lines⟩

/-- Expand tab characters to spaces (rich `expand_tabs`). -/
def expandTabs (t : Text) (tabSize : Option Nat := none) : Text := Id.run do
  if !hasChar t.plain '\t' then return t
  let tabSize := (tabSize <|> t.tabSize).getD 8
  let tabSize := if tabSize == 0 then 8 else tabSize
  let mut newText : Array Text := #[]
  for line in (t.split "\n" (includeSeparator := true)).lines do
    if !hasChar line.plain '\t' then newText := newText.push line
    else
      let mut cellPosition := 0
      for part in (line.split "\t" (includeSeparator := true)).lines do
        if part.plain.endsWith "\t" then
          let mut part := { part with plain := (part.plain.dropEnd 1).toString ++ " " }
          cellPosition := cellPosition + part.cellLen
          let rem := cellPosition % tabSize
          if rem != 0 then
            let spaces := tabSize - rem
            cellPosition := cellPosition + spaces
            part := part.extendStyle spaces
          newText := newText.push part
        else
          cellPosition := cellPosition + part.cellLen
          newText := newText.push part
  let result := (Text.new "").join newText
  return { t with plain := result.plain, length := result.length, spans := result.spans }

/-- Fit text to `width` per line, padding or cropping (rich `fit`). -/
def fit (t : Text) (width : Nat) : Lines := ⟨(t.split).lines.map (·.setLength width)⟩

/-- Detect the indentation size (rich `detect_indentation`). -/
def detectIndentation (t : Text) : Nat :=
  let indents := (t.plain.splitOn "\n").map fun l => (l.toList.takeWhile (· == ' ')).length
  let even := (indents.eraseDups).filter (· % 2 == 0)
  match even with
  | [] => 1
  | x :: xs => let g := xs.foldl Nat.gcd x; if g == 0 then 1 else g

/-- Add indentation guides (rich `with_indent_guides`). -/
def withIndentGuides (t : Text) (indentSize : Option Nat := none) (character := "│")
    (style : StyleLike := .name "dim green") : Text := Id.run do
  let size := indentSize.getD t.detectIndentation
  let size := if size == 0 then 1 else size
  let text := t.expandTabs
  let indentLine := character ++ "".pushn ' ' (size - 1)
  let mut newLines : Array Text := #[]
  let mut blankLines := 0
  for line in (text.split (allowBlank := true)).lines do
    let indent := (line.plain.toList.takeWhile (· == ' ')).length
    if indent == line.length then
      blankLines := blankLines + 1
      continue
    let full := indent / size
    let remaining := indent % size
    let newIndent := strRepeat indentLine full ++ "".pushn ' ' remaining
    let ni := newIndent.length
    let line := (line.setPlain (newIndent ++ sliceL line.plain line.length ni line.length)).stylize style 0 (some ni)
    if blankLines > 0 then
      newLines := newLines ++ Array.replicate blankLines (Text.new newIndent style)
      blankLines := 0
    newLines := newLines.push line
  if blankLines > 0 then newLines := newLines ++ Array.replicate blankLines (Text.new "" style)
  return (text.blankCopy "\n").join newLines

/-- Minimum and maximum width (rich `__rich_measure__`). -/
def measure (t : Text) : Measurement :=
  let lines := splitLines t.plain
  let maxW := lines.foldl (fun acc l => max acc (Rich.cellLen l)) 0
  let words := splitWhitespace t.plain
  let minW := if words.isEmpty then maxW else words.foldl (fun acc w => max acc (Rich.cellLen w)) 0
  ⟨minW, maxW⟩

/-- Sort distinct naturals ascending, skipping the sort when they are already in order. -/
private def sortNats (a : Array Nat) : Array Nat := Id.run do
  for i in [1:a.size] do
    if a[i]! < a[i-1]! then return a.qsort (· < ·)
  return a

/-- Merge two ascending arrays. -/
private def mergeSorted (a b : Array Nat) : Array Nat := Id.run do
  let mut out : Array Nat := Array.mkEmpty (a.size + b.size)
  let mut i := 0
  let mut j := 0
  while i < a.size || j < b.size do
    if j ≥ b.size || (i < a.size && a[i]! < b[j]!) then
      out := out.push a[i]!; i := i + 1
    else
      out := out.push b[j]!; j := j + 1
  return out

private structure Event where
  offset : Nat
  leaving : Bool
  id : Nat
  order : Nat
  deriving Inhabited

/-- Render to segments (rich `Text.render`). -/
def render (t : Text) (getStyle : StyleLike → Style) (end_ : String := "") : Array Segment := Id.run do
  let text := t.plain
  if t.spans.isEmpty then
    let segs := #[Segment.plain text]
    return if end_.isEmpty then segs else segs.push (Segment.plain end_)
  let n := t.spans.size
  let styleMap : Array Style := #[getStyle t.style] ++ t.spans.map (getStyle ·.style)
  -- Python sorts (offset, leaving, style_id) events stably by (offset, leaving). Each event is
  -- packed into one Nat `offset·2^33 + leaving·2^32 + order` so the sort compares scalars
  -- (multiplication, not `<<<`: `Nat.shiftLeft` goes through GMP in the runtime). Enter and
  -- leave events are sorted separately (each is usually already in order) and then merged.
  let mut enters : Array Nat := Array.mkEmpty (n + 1)
  let mut leaves : Array Nat := Array.mkEmpty (n + 1)
  let mut ids : Array Nat := Array.mkEmpty (2 * n + 2)
  enters := enters.push 0
  ids := ids.push 0
  for i in [0:n] do
    enters := enters.push (t.spans[i]!.start * 8589934592 + ids.size)
    ids := ids.push (i + 1)
  for i in [0:n] do
    leaves := leaves.push (t.spans[i]!.stop * 8589934592 + 4294967296 + ids.size)
    ids := ids.push (i + 1)
  leaves := leaves.push (t.length * 8589934592 + 4294967296 + ids.size)
  ids := ids.push 0
  let keys := mergeSorted (sortNats enters) (sortNats leaves)
  let events : Array Event := keys.map fun k =>
    let order := k % 4294967296
    ⟨k / 8589934592, (k / 4294967296) % 2 == 1, ids[order]!, order⟩
  -- byte positions for event offsets (events are sorted by offset)
  let ascii := isAsciiLen text t.length
  let mut bytePos : Array String.Pos.Raw := Array.mkEmpty events.size
  let mut prevC := 0
  let mut prevB : String.Pos.Raw := ⟨0⟩
  for e in events do
    let off := min e.offset t.length
    let b := if ascii then ⟨off⟩ else if off ≥ prevC then charToByte text (off - prevC) prevB else prevB
    bytePos := bytePos.push b
    if off ≥ prevC then
      prevC := off
      prevB := b
  let mut stack : Array Nat := #[]
  let mut cache : Std.HashMap (Array Nat) Style := {}
  let mut out : Array Segment := Array.mkEmpty events.size
  for i in [0:events.size - 1] do
    let e := events[i]!
    if e.leaving then
      stack := stack.erase e.id
    else stack := stack.push e.id
    let nextOffset := events[i+1]!.offset
    if nextOffset > e.offset then
      let key := stack.qsort (· < ·)
      let style ← match cache.get? key with
        | some s => pure s
        | none =>
          let s := key.foldl (fun acc id => acc ++ styleMap[id]!) Style.null
          cache := cache.insert key s
          pure s
      out := out.push ⟨String.Pos.Raw.extract text bytePos[i]! bytePos[i+1]!, some style, none⟩
  if !end_.isEmpty then out := out.push (Segment.plain end_)
  return out

/-- rich-style markup for this text (rich `Text.markup`). -/
def markup (t : Text) : String := Id.run do
  let len := t.length
  let mut items : Array (Nat × Bool × Nat × StyleLike) := #[(0, false, 0, t.style)]
  for sp in t.spans do items := items.push (sp.start, false, items.size, sp.style)
  for sp in t.spans do items := items.push (sp.stop, true, items.size, sp.style)
  items := items.push (len, true, items.size, t.style)
  items := items.qsort fun (o1, c1, i1, _) (o2, c2, i2, _) =>
    if o1 != o2 then o1 < o2 else if c1 != c2 then !c1 else i1 < i2
  let mut out := ""
  let mut position := 0
  for (offset, closing, _, style) in items do
    if offset > position then
      out := out ++ escapeMarkup (sliceL t.plain len position offset)
      position := offset
    if !style.isEmpty then
      out := out ++ (if closing then s!"[/{style}]" else s!"[{style}]")
  return out

end Text

namespace Lines

instance : Coe (Array Text) Lines := ⟨Lines.mk⟩
def size (l : Lines) : Nat := l.lines.size
def push (l : Lines) (t : Text) : Lines := ⟨l.lines.push t⟩
def append (l : Lines) (o : Lines) : Lines := ⟨l.lines ++ o.lines⟩

/-- Justify and pad all lines (rich `Lines.justify`). -/
def justify (l : Lines) (getStyle : StyleLike → Style) (width : Nat) (justify : JustifyMethod := .left)
    (overflow : OverflowMethod := .fold) : Lines := Id.run do
  match justify with
  | .left => return ⟨l.lines.map fun line => line.truncate width overflow (pad := true)⟩
  | .center => return ⟨l.lines.map fun line =>
      let line := (line.rstrip.truncate width overflow)
      let line := line.padLeft ((width - Rich.cellLen line.plain) / 2)
      line.padRight (width - Rich.cellLen line.plain)⟩
  | .right => return ⟨l.lines.map fun line =>
      let line := (line.rstrip.truncate width overflow)
      line.padLeft (width - Rich.cellLen line.plain)⟩
  | .full =>
    let mut out := l.lines
    for idx in [0:l.lines.size] do
      if idx + 1 == l.lines.size then break
      let line := l.lines[idx]!
      let words := (line.split " ").lines
      let wordsSize := words.foldl (fun acc w => acc + Rich.cellLen w.plain) 0
      let mut numSpaces := words.size - 1
      let mut spaces := Array.replicate numSpaces 1
      let mut index := 0
      if !spaces.isEmpty then
        while wordsSize + numSpaces < width do
          let k := spaces.size - index - 1
          spaces := spaces.modify k (· + 1)
          numSpaces := numSpaces + 1
          index := (index + 1) % spaces.size
      let mut tokens : Array Text := #[]
      for i in [0:words.size] do
        let word := words[i]!
        tokens := tokens.push word
        if i < spaces.size then
          let style := word.getStyleAtOffset getStyle (-1)
          let nextStyle := words[i+1]!.getStyleAtOffset getStyle 0
          let spaceStyle : StyleLike := if style == nextStyle then .style style else line.style
          tokens := tokens.push (Text.new ("".pushn ' ' spaces[i]!) spaceStyle)
      out := out.set! idx ((Text.new "").join tokens)
    return ⟨out⟩
  | .default => return l

end Lines

namespace Text

/-- Wrap text into lines (rich `wrap`). -/
def wrapWith (t : Text) (getStyle : StyleLike → Style) (width : Nat) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (tabSize : Nat := 8) (noWrap : Option Bool := none) : Lines := Id.run do
  let wrapJustify := (justify <|> t.justify).getD .default
  let wrapOverflow := (overflow <|> t.overflow).getD .fold
  let noWrap := pickBool [noWrap, t.noWrap, some false] || overflow == some .ignore
  let mut lines : Array Text := #[]
  for line0 in (t.split (allowBlank := true)).lines do
    let line := if hasChar line0.plain '\t' then line0.expandTabs (some tabSize) else line0
    let mut newLines : Lines := ⟨#[]⟩
    if noWrap then
      if overflow == some .ignore then
        lines := lines.push line
        continue
      newLines := ⟨#[line]⟩
    else
      let offsets := divideLine line.plain width (fold := wrapOverflow == .fold)
      newLines := ⟨(line.divide offsets).lines.map (·.rstripEnd width)⟩
    newLines := newLines.justify getStyle width wrapJustify wrapOverflow
    lines := lines ++ newLines.lines.map (·.truncate width wrapOverflow)
  return ⟨lines⟩

end Text
end Rich
