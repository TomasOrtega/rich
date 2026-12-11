import Std.Data.HashMap
import Rich.Regex
import Rich.MarkdownIt.Token
import Rich.MarkdownIt.Common
import Rich.MarkdownIt.Helpers
import Rich.MarkdownIt.Url

/-!
# `Rich.MarkdownIt.Block`

Port of markdown-it-py's block parser (`parser_block.py`, `rules_block/state_block.py`) and the
block rules active in `MarkdownIt("commonmark").enable(["strikethrough", "table"])`, in chain
order: `table`, `code`, `fence`, `blockquote`, `hr`, `list`, `reference`, `html_block`,
`heading`, `lheading`, `paragraph`.

Options are fixed to that configuration (`html=True`, `maxNesting=20`, no `alerts`,
`tasklists` or `inline_definitions`).
-/

namespace Rich.MarkdownIt

open Rich.Regex (Regex)

inductive ParentType where
  | root | paragraph | blockquote | list | reference | table
  deriving BEq, Inhabited

/-- A reference definition: `(href, title)`. -/
abbrev RefMap := Std.HashMap String (String × String)

structure BState where
  src : Array Char
  tokens : Array Token := #[]
  bMarks : Array Nat := #[]
  eMarks : Array Nat := #[]
  tShift : Array Nat := #[]
  sCount : Array Int := #[]
  bsCount : Array Int := #[]
  blkIndent : Int := 0
  line : Nat := 0
  lineMax : Nat := 0
  tight : Bool := false
  listIndent : Int := -1
  parentType : ParentType := .root
  level : Nat := 0
  refs : RefMap := {}

abbrev BM := StateM BState

def maxNesting : Nat := 20

namespace Block

/-- `StateBlock.__init__`: line markers. -/
def initState (src : Array Char) : BState := Id.run do
  let mut st : BState := { src }
  let length := src.size
  let mut start := 0
  let mut bMarks := #[]
  let mut eMarks := #[]
  let mut tShift := #[]
  let mut sCount := #[]
  let mut bsCount := #[]
  while start < length do
    let mut end_ := start
    while end_ < length && src[end_]! != '\n' do end_ := end_ + 1
    let mut indent := 0
    let mut offset := 0
    let mut pos := start
    while pos < end_ do
      let c := src[pos]!
      if !isStrSpace c then break
      indent := indent + 1
      if c == '\t' then offset := offset + 4 - offset % 4 else offset := offset + 1
      pos := pos + 1
    if pos == end_ && end_ == length then break
    bMarks := bMarks.push start
    eMarks := eMarks.push end_
    tShift := tShift.push indent
    sCount := sCount.push (offset : Int)
    bsCount := bsCount.push 0
    start := if end_ < length then end_ + 1 else length
  bMarks := bMarks.push length
  eMarks := eMarks.push length
  tShift := tShift.push 0
  sCount := sCount.push 0
  bsCount := bsCount.push 0
  st := { st with bMarks, eMarks, tShift, sCount, bsCount, lineMax := bMarks.size - 1 }
  return st

/-! ### State helpers -/

@[inline] def bM (i : Nat) : BM Nat := return (← get).bMarks[i]!
@[inline] def eM (i : Nat) : BM Nat := return (← get).eMarks[i]!
@[inline] def tS (i : Nat) : BM Nat := return (← get).tShift[i]!
@[inline] def sC (i : Nat) : BM Int := return (← get).sCount[i]!
@[inline] def bsC (i : Nat) : BM Int := return (← get).bsCount[i]!
@[inline] def srcAt? (i : Nat) : BM (Option Char) := return (← get).src[i]?
@[inline] def getSrc : BM (Array Char) := return (← get).src
@[inline] def blkIndent : BM Int := return (← get).blkIndent

@[inline] def setBM (i v : Nat) : BM Unit := modify fun s => { s with bMarks := s.bMarks.set! i v }
@[inline] def setTS (i v : Nat) : BM Unit := modify fun s => { s with tShift := s.tShift.set! i v }
@[inline] def setSC (i : Nat) (v : Int) : BM Unit := modify fun s => { s with sCount := s.sCount.set! i v }
@[inline] def setBsC (i : Nat) (v : Int) : BM Unit := modify fun s => { s with bsCount := s.bsCount.set! i v }
@[inline] def setLine (l : Nat) : BM Unit := modify fun s => { s with line := l }

/-- `state.push`: append a block token, returning its index. -/
def push (type tag : String) (nesting : Int) : BM Nat := modifyGet fun s =>
  let level := if nesting < 0 then s.level - 1 else s.level
  let tok : Token := { type, tag, nesting, level, block := true }
  let newLevel := if nesting > 0 then level + 1 else level
  (s.tokens.size, { s with tokens := s.tokens.push tok, level := newLevel })

@[inline] def modTok (i : Nat) (f : Token → Token) : BM Unit :=
  modify fun s => { s with tokens := s.tokens.modify i f }

def isEmpty (line : Nat) : BM Bool := do
  let s ← get
  return s.bMarks[line]! + s.tShift[line]! ≥ s.eMarks[line]!

def skipEmptyLines (from_ : Nat) : BM Nat := do
  let s ← get
  let mut l := from_
  while l < s.lineMax do
    if s.bMarks[l]! + s.tShift[l]! < s.eMarks[l]! then break
    l := l + 1
  return l

def skipSpaces (src : Array Char) (pos : Nat) : Nat := Id.run do
  let mut p := pos
  while p < src.size && isStrSpace src[p]! do p := p + 1
  return p

def skipSpacesBack (src : Array Char) (pos minimum : Nat) : Nat := Id.run do
  if pos ≤ minimum then return pos
  let mut p := pos
  while p > minimum do
    p := p - 1
    if !isStrSpace src[p]! then return p + 1
  return p

def skipCharsStr (src : Array Char) (pos : Nat) (ch : Char) : Nat := Id.run do
  let mut p := pos
  while p < src.size && src[p]! == ch do p := p + 1
  return p

def skipCharsStrBack (src : Array Char) (pos : Nat) (ch : Char) (minimum : Nat) : Nat := Id.run do
  if pos ≤ minimum then return pos
  let mut p := pos
  while p > minimum do
    p := p - 1
    if ch != src[p]! then return p + 1
  return p

/-- `state.getLines(begin, end, indent, keepLastLF)`. -/
def getLines (begin end_ : Nat) (indent : Int) (keepLastLF : Bool) : BM String := do
  if begin ≥ end_ then return ""
  let s ← get
  let src := s.src
  let indent := indent.toNat
  let mut out := ""
  for line in [begin:end_] do
    let mut lineIndent := 0
    let lineStart := s.bMarks[line]!
    let mut first := lineStart
    let last := if line + 1 < end_ || keepLastLF then s.eMarks[line]! + 1 else s.eMarks[line]!
    while first < last && lineIndent < indent do
      match src[first]? with
      | none => break
      | some ch =>
        if isStrSpace ch then
          if ch == '\t' then
            lineIndent := lineIndent + (4 - ((lineIndent : Int) + s.bsCount[line]!) % 4).toNat
          else lineIndent := lineIndent + 1
        else if first - lineStart < s.tShift[line]! then
          lineIndent := lineIndent + 1
        else break
      first := first + 1
    if lineIndent > indent then
      out := out.pushn ' ' (lineIndent - indent)
    out := appendSlice out src first last
  return out

def isCodeBlock (line : Nat) : BM Bool := do
  let s ← get
  return s.sCount[line]! - s.blkIndent ≥ 4

/-! ### HTML block regexes -/

def blockNames : List String := ["address", "article", "aside", "base", "basefont", "blockquote",
  "body", "caption", "center", "col", "colgroup", "dd", "details", "dialog", "dir", "div", "dl",
  "dt", "fieldset", "figcaption", "figure", "footer", "form", "frame", "frameset", "h1", "h2",
  "h3", "h4", "h5", "h6", "head", "header", "hr", "html", "iframe", "legend", "li", "link",
  "main", "menu", "menuitem", "nav", "noframes", "ol", "optgroup", "option", "p", "param",
  "search", "section", "summary", "table", "tbody", "td", "tfoot", "th", "thead", "title", "tr",
  "track", "ul"]

end Block

/-! `common/html_re.py` -/
namespace HtmlRe
def attrName : String := "[a-zA-Z_:][a-zA-Z0-9:._-]*"
def unquoted : String := "[^\"'=<>`\\x00-\\x20]+"
def singleQuoted : String := "'[^']*'"
def doubleQuoted : String := "\"[^\"]*\""
def attrValue : String := "(?:" ++ unquoted ++ "|" ++ singleQuoted ++ "|" ++ doubleQuoted ++ ")"
def attributeRe : String := "(?:\\s+" ++ attrName ++ "(?:\\s*=\\s*" ++ attrValue ++ ")?)"
def openTag : String := "<[A-Za-z][A-Za-z0-9\\-]*" ++ attributeRe ++ "*\\s*\\/?>"
def closeTag : String := "<\\/[A-Za-z][A-Za-z0-9\\-]*\\s*>"
def comment : String := "<!---?>|<!--(?:[^-]|-[^-]|--[^>])*-->"
def processing : String := "<[?][\\s\\S]*?[?]>"
def declaration : String := "<![A-Za-z][^>]*>"
def cdata : String := "<!\\[CDATA\\[[\\s\\S]*?\\]\\]>"
def HTML_TAG_STR : String :=
  "(?:" ++ openTag ++ "|" ++ closeTag ++ "|" ++ comment ++ "|" ++ processing ++ "|" ++
    declaration ++ "|" ++ cdata ++ ")"
def HTML_OPEN_CLOSE_TAG_STR : String := "^(?:" ++ openTag ++ "|" ++ closeTag ++ ")"
def HTML_TAG_RE : Thunk Regex := Thunk.mk fun _ => Regex.compile! HTML_TAG_STR
end HtmlRe

namespace Block

/-- `HTML_SEQUENCES`: (opening regex, closing regex, can terminate a paragraph). -/
def htmlSequences : Thunk (Array (Regex × Regex × Bool)) := Thunk.mk fun _ =>
  let ic : Rich.Regex.Flags := { ignoreCase := true }
  #[(Regex.compile! "^<(?a:(script|pre|style|textarea))(?=(\\s|>|$))" ic,
     Regex.compile! "<\\/(?a:(script|pre|style|textarea))>" ic, true),
    (Regex.compile! "^<!--", Regex.compile! "-->", true),
    (Regex.compile! "^<\\?", Regex.compile! "\\?>", true),
    (Regex.compile! "^<![A-Za-z]", Regex.compile! ">", true),
    (Regex.compile! "^<!\\[CDATA\\[", Regex.compile! "\\]\\]>", true),
    (Regex.compile! ("^</?(?a:(" ++ "|".intercalate blockNames ++ "))(?=(\\s|/?>|$))") ic,
     Regex.compile! "^$", true),
    (Regex.compile! (HtmlRe.HTML_OPEN_CLOSE_TAG_STR ++ "\\s*$"), Regex.compile! "^$", false)]

/-! ### List markers -/

/-- `skipBulletListMarker`; `none` for -1. -/
def skipBulletListMarker (startLine : Nat) : BM (Option Nat) := do
  let s ← get
  let mut pos := s.bMarks[startLine]! + s.tShift[startLine]!
  let maximum := s.eMarks[startLine]!
  let some marker := s.src[pos]? | return none
  pos := pos + 1
  if marker != '*' && marker != '-' && marker != '+' then return none
  if pos < maximum then
    if !isStrSpace s.src[pos]! then return none
  return some pos

/-- `skipOrderedListMarker`; `none` for -1. -/
def skipOrderedListMarker (startLine : Nat) : BM (Option Nat) := do
  let s ← get
  let start := s.bMarks[startLine]! + s.tShift[startLine]!
  let mut pos := start
  let maximum := s.eMarks[startLine]!
  if pos + 1 ≥ maximum then return none
  let ch := s.src[pos]!
  pos := pos + 1
  if ch < '0' || ch > '9' then return none
  repeat
    if pos ≥ maximum then return none
    let ch := s.src[pos]!
    pos := pos + 1
    if '0' ≤ ch && ch ≤ '9' then
      if pos - start ≥ 10 then return none
      continue
    if ch == ')' || ch == '.' then break
    return none
  if pos < maximum then
    if !isStrSpace s.src[pos]! then return none
  return some pos

def markTightParagraphs (idx : Nat) : BM Unit := modify fun s => Id.run do
  let level := s.level + 2
  let mut toks := s.tokens
  let mut i := idx + 2
  let length := toks.size - 2
  while i < length do
    if toks[i]!.level == level && toks[i]!.type == "paragraph_open" then
      toks := toks.modify (i + 2) fun t => { t with hidden := true }
      toks := toks.modify i fun t => { t with hidden := true }
      i := i + 2
    i := i + 1
  return { s with tokens := toks }

/-! ### Table helpers -/

/-- `getLine(state, line)` bounds: `src[bMarks+tShift : eMarks]`. -/
def lineBounds (line : Nat) : BM (Nat × Nat) := do
  let s ← get
  return (s.bMarks[line]! + s.tShift[line]!, s.eMarks[line]!)

/-- `escapedSplit` on `s[a:b]`. -/
def escapedSplit (src : Array Char) (a b : Nat) : Array String := Id.run do
  let mut result : Array String := #[]
  let mut pos := a
  let mut isEscaped := false
  let mut lastPos := a
  let mut current := ""
  while pos < b do
    let ch := src[pos]!
    if ch == '|' then
      if !isEscaped then
        result := result.push (appendSlice current src lastPos pos)
        current := ""
        lastPos := pos + 1
      else
        current := appendSlice current src lastPos (pos - 1)
        lastPos := pos
    isEscaped := ch == '\\'
    pos := pos + 1
  result := result.push (appendSlice current src lastPos b)
  return result

/-- `headerLineRe = ^:?-+:?$` on a trimmed cell. -/
def isHeaderLine (t : String) : Bool := Id.run do
  let cs := toChars t
  let mut i := 0
  if i < cs.size && cs[i]! == ':' then i := i + 1
  let s := i
  while i < cs.size && cs[i]! == '-' do i := i + 1
  if i == s then return false
  if i < cs.size && cs[i]! == ':' then i := i + 1
  return i == cs.size

inductive Rule where
  | table | code | fence | blockquote | hr | list | reference | htmlBlock | heading | lheading
  | paragraph
  deriving BEq, Inhabited

def mainRules : Array Rule :=
  #[.table, .code, .fence, .blockquote, .hr, .list, .reference, .htmlBlock, .heading, .lheading,
    .paragraph]
def paragraphTerminators : Array Rule := #[.table, .fence, .blockquote, .hr, .list, .htmlBlock, .heading]
def referenceTerminators : Array Rule := paragraphTerminators
def blockquoteTerminators : Array Rule := #[.fence, .blockquote, .hr, .list, .htmlBlock, .heading]
def listTerminators : Array Rule := #[.fence, .blockquote, .hr]

/-! ### Non-recursive rules -/

def code (startLine endLine : Nat) (_silent : Bool) : BM Bool := do
  if !(← isCodeBlock startLine) then return false
  let mut nextLine := startLine + 1
  let mut last := nextLine
  while nextLine < endLine do
    if ← isEmpty nextLine then
      nextLine := nextLine + 1
      continue
    if ← isCodeBlock nextLine then
      nextLine := nextLine + 1
      last := nextLine
      continue
    break
  setLine last
  let content := (← getLines startLine last (4 + (← blkIndent)) false) ++ "\n"
  let i ← push "code_block" "code" 0
  modTok i fun t => { t with content, map := some (startLine, last) }
  return true

def fence (startLine endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let mut haveEndMarker := false
  let mut pos := (← bM startLine) + (← tS startLine)
  let mut maximum ← eM startLine
  if ← isCodeBlock startLine then return false
  if pos + 3 > maximum then return false
  let marker := src[pos]!
  if marker != '~' && marker != '`' then return false
  let mut mem := pos
  pos := skipCharsStr src pos marker
  let length := pos - mem
  if length < 3 then return false
  let markup := sliceStr src mem pos
  let paramsStart := pos
  let paramsEnd := maximum
  if marker == '`' && (List.range (paramsEnd - paramsStart)).any (fun k => src[paramsStart + k]! == '`') then
    return false
  if silent then return true
  let mut nextLine := startLine
  repeat
    nextLine := nextLine + 1
    if nextLine ≥ endLine then break
    pos := (← bM nextLine) + (← tS nextLine)
    mem := pos
    maximum ← eM nextLine
    if pos < maximum && (← sC nextLine) < (← blkIndent) then break
    match src[pos]? with
    | none => break
    | some c => if c != marker then continue
    if ← isCodeBlock nextLine then continue
    pos := skipCharsStr src pos marker
    if pos - mem < length then continue
    pos := skipSpaces src pos
    if pos < maximum then continue
    haveEndMarker := true
    break
  let len2 ← sC startLine
  let line := nextLine + (if haveEndMarker then 1 else 0)
  setLine line
  let content ← getLines (startLine + 1) nextLine len2 true
  let i ← push "fence" "code" 0
  modTok i fun t => { t with info := sliceStr src paramsStart paramsEnd, content, markup,
                             map := some (startLine, line) }
  return true

def hr (startLine _endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let mut pos := (← bM startLine) + (← tS startLine)
  let maximum ← eM startLine
  if ← isCodeBlock startLine then return false
  let some marker := src[pos]? | return false
  pos := pos + 1
  if marker != '*' && marker != '-' && marker != '_' then return false
  let mut cnt := 1
  while pos < maximum do
    let ch := src[pos]!
    pos := pos + 1
    if ch != marker && !isStrSpace ch then return false
    if ch == marker then cnt := cnt + 1
  if cnt < 3 then return false
  if silent then return true
  setLine (startLine + 1)
  let i ← push "hr" "hr" 0
  modTok i fun t => { t with map := some (startLine, startLine + 1),
                             markup := "".pushn marker (cnt + 1) }
  return true

def heading (startLine _endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let mut pos := (← bM startLine) + (← tS startLine)
  let mut maximum ← eM startLine
  if ← isCodeBlock startLine then return false
  let some ch := src[pos]? | return false
  if ch != '#' || pos ≥ maximum then return false
  let mut level := 1
  pos := pos + 1
  let mut ch := src[pos]?
  while ch == some '#' && pos < maximum && level ≤ 6 do
    level := level + 1
    pos := pos + 1
    ch := src[pos]?
  if level > 6 || (pos < maximum && !isStrSpaceO ch) then return false
  if silent then return true
  maximum := skipSpacesBack src maximum pos
  let tmp := skipCharsStrBack src maximum '#' pos
  if tmp > pos && isStrSpace src[tmp - 1]! then maximum := tmp
  setLine (startLine + 1)
  let tag := "h" ++ toString level
  let markup := "".pushn '#' level
  let i ← push "heading_open" tag 1
  modTok i fun t => { t with markup, map := some (startLine, startLine + 1) }
  let i ← push "inline" "" 0
  modTok i fun t => { t with content := mdTrimSlice src pos maximum,
                             map := some (startLine, startLine + 1), children := some #[] }
  let i ← push "heading_close" tag (-1)
  modTok i fun t => { t with markup }
  return true

def htmlBlock (startLine endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let pos := (← bM startLine) + (← tS startLine)
  let maximum ← eM startLine
  if ← isCodeBlock startLine then return false
  let some c := src[pos]? | return false
  if c != '<' then return false
  let lineText := src.extract pos maximum
  let seqs := htmlSequences.get
  let mut found : Option (Regex × Regex × Bool) := none
  for sq in seqs do
    if (sq.1.searchChars lineText).isSome then
      found := some sq
      break
  let some (_, closeRe, canTerm) := found | return false
  if silent then return canTerm
  let mut nextLine := startLine + 1
  let endsOnBlankLine := (closeRe.searchChars #[]).isSome
  if (closeRe.searchChars lineText).isNone then
    while nextLine < endLine do
      if (← sC nextLine) < (← blkIndent) && (endsOnBlankLine || !(← isEmpty nextLine)) then break
      let p := (← bM nextLine) + (← tS nextLine)
      let mx ← eM nextLine
      let lt := src.extract p mx
      if (closeRe.searchChars lt).isSome then
        if lt.size != 0 then nextLine := nextLine + 1
        break
      nextLine := nextLine + 1
  setLine nextLine
  let content ← getLines startLine nextLine (← blkIndent) true
  let i ← push "html_block" "" 0
  modTok i fun t => { t with map := some (startLine, nextLine), content }
  return true

/-! ### Recursive part: tokenizer, container rules and rules that call terminators -/

mutual

partial def runRule (r : Rule) (startLine endLine : Nat) (silent : Bool) : BM Bool :=
  match r with
  | .table => table startLine endLine silent
  | .code => code startLine endLine silent
  | .fence => fence startLine endLine silent
  | .blockquote => blockquote startLine endLine silent
  | .hr => hr startLine endLine silent
  | .list => list startLine endLine silent
  | .reference => reference startLine endLine silent
  | .htmlBlock => htmlBlock startLine endLine silent
  | .heading => heading startLine endLine silent
  | .lheading => lheading startLine endLine silent
  | .paragraph => paragraph startLine endLine silent

partial def anyTerminator (rules : Array Rule) (line endLine : Nat) : BM Bool := do
  for r in rules do
    if ← runRule r line endLine true then return true
  return false

/-- `ParserBlock.tokenize`. -/
partial def tokenize (startLine endLine : Nat) : BM Unit := do
  let mut line := startLine
  let mut hasEmptyLines := false
  while line < endLine do
    line ← skipEmptyLines line
    setLine line
    if line ≥ endLine then break
    if (← sC line) < (← blkIndent) then break
    if (← get).level ≥ maxNesting then
      setLine endLine
      break
    for r in mainRules do
      if ← runRule r line endLine false then break
    modify fun s => { s with tight := !hasEmptyLines }
    line := (← get).line
    if line - 1 < endLine && (← isEmpty (line - 1)) then hasEmptyLines := true
    if line < endLine && (← isEmpty line) then
      hasEmptyLines := true
      line := line + 1
      setLine line

partial def table (startLine endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  if startLine + 2 > endLine then return false
  let mut nextLine := startLine + 1
  if (← sC nextLine) < (← blkIndent) then return false
  if ← isCodeBlock nextLine then return false
  let mut pos := (← bM nextLine) + (← tS nextLine)
  let e ← eM nextLine
  if pos ≥ e then return false
  let firstCh := src[pos]!
  pos := pos + 1
  if firstCh != '|' && firstCh != '-' && firstCh != ':' then return false
  if pos ≥ e then return false
  let secondCh := src[pos]!
  pos := pos + 1
  if secondCh != '|' && secondCh != '-' && secondCh != ':' && !isStrSpace secondCh then return false
  if firstCh == '-' && isStrSpace secondCh then return false
  while pos < e do
    let ch := src[pos]!
    if ch != '|' && ch != '-' && ch != ':' && !isStrSpace ch then return false
    pos := pos + 1
  let (la, lb) ← lineBounds (startLine + 1)
  -- lineText.split("|")
  let mut columns : Array (Nat × Nat) := #[]
  let mut cs := la
  for k in [la:lb] do
    if src[k]! == '|' then
      columns := columns.push (cs, k)
      cs := k + 1
  columns := columns.push (cs, lb)
  let mut aligns : Array String := #[]
  for i in [0:columns.size] do
    let (ca, cb) := columns[i]!
    let t := mdTrimSlice src ca cb
    if t.isEmpty then
      if i == 0 || i == columns.size - 1 then continue
      else return false
    if !isHeaderLine t then return false
    let tc := toChars t
    if tc[tc.size - 1]! == ':' then
      aligns := aligns.push (if tc[0]! == ':' then "center" else "right")
    else if tc[0]! == ':' then aligns := aligns.push "left"
    else aligns := aligns.push ""
  let (ha, hb) ← lineBounds startLine
  let (ta, tb) := mdTrimBounds src ha hb
  if !(List.range (tb - ta)).any (fun k => src[ta + k]! == '|') then return false
  if ← isCodeBlock startLine then return false
  let mut hcols := escapedSplit src ta tb
  if hcols.size > 0 && hcols[0]! == "" then hcols := hcols.extract 1 hcols.size
  if hcols.size > 0 && hcols[hcols.size - 1]! == "" then hcols := hcols.pop
  let columnCount := hcols.size
  if columnCount == 0 || columnCount != aligns.size then return false
  if silent then return true
  let oldParentType := (← get).parentType
  modify fun s => { s with parentType := .table }
  let tableIdx ← push "table_open" "table" 1
  let i ← push "thead_open" "thead" 1
  modTok i fun t => { t with map := some (startLine, startLine + 1) }
  let i ← push "tr_open" "tr" 1
  modTok i fun t => { t with map := some (startLine, startLine + 1) }
  for i in [0:hcols.size] do
    let j ← push "th_open" "th" 1
    if aligns[i]! != "" then
      modTok j fun t => { t with attrs := #[("style", .str ("text-align:" ++ aligns[i]!))] }
    let j ← push "inline" "" 0
    modTok j fun t => { t with map := some (startLine, startLine + 1), content := mdTrim hcols[i]!,
                               children := some #[] }
    let _ ← push "th_close" "th" (-1)
  let _ ← push "tr_close" "tr" (-1)
  let _ ← push "thead_close" "thead" (-1)
  let mut autocompleted : Int := 0
  let mut tbodyIdx : Option Nat := none
  nextLine := startLine + 2
  while nextLine < endLine do
    if (← sC nextLine) < (← blkIndent) then break
    if ← anyTerminator blockquoteTerminators nextLine endLine then break
    let (a, b) ← lineBounds nextLine
    let (a, b) := mdTrimBounds src a b
    if a ≥ b then break
    if ← isCodeBlock nextLine then break
    let mut cols := escapedSplit src a b
    if cols.size > 0 && cols[0]! == "" then cols := cols.extract 1 cols.size
    if cols.size > 0 && cols[cols.size - 1]! == "" then cols := cols.pop
    autocompleted := autocompleted + columnCount - cols.size
    if autocompleted > 0x10000 then break
    if nextLine == startLine + 2 then
      let j ← push "tbody_open" "tbody" 1
      tbodyIdx := some j
    let j ← push "tr_open" "tr" 1
    modTok j fun t => { t with map := some (nextLine, nextLine + 1) }
    for i in [0:columnCount] do
      let j ← push "td_open" "td" 1
      if aligns[i]! != "" then
        modTok j fun t => { t with attrs := #[("style", .str ("text-align:" ++ aligns[i]!))] }
      let j ← push "inline" "" 0
      let content := match cols[i]? with
        | some c => if c == "" then "" else mdTrim c
        | none => ""
      modTok j fun t => { t with map := some (nextLine, nextLine + 1), content, children := some #[] }
      let _ ← push "td_close" "td" (-1)
    let _ ← push "tr_close" "tr" (-1)
    nextLine := nextLine + 1
  if let some j := tbodyIdx then
    let _ ← push "tbody_close" "tbody" (-1)
    modTok j fun t => { t with map := some (startLine + 2, nextLine) }
  let _ ← push "table_close" "table" (-1)
  modTok tableIdx fun t => { t with map := some (startLine, nextLine) }
  modify fun s => { s with parentType := oldParentType, line := nextLine }
  return true

partial def blockquote (startLine endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let oldLineMax := (← get).lineMax
  let mut pos := (← bM startLine) + (← tS startLine)
  let mut max ← eM startLine
  if ← isCodeBlock startLine then return false
  match src[pos]? with
  | some '>' => pure ()
  | _ => return false
  pos := pos + 1
  if silent then return true
  let mut offset : Int := (← sC startLine) + 1
  let mut initial := offset
  let mut adjustTab := false
  let mut spaceAfterMarker := false
  match src[pos]? with
  | some ' ' =>
    pos := pos + 1
    initial := initial + 1
    offset := offset + 1
    adjustTab := false
    spaceAfterMarker := true
  | some '\t' =>
    spaceAfterMarker := true
    if ((← bsC startLine) + offset) % 4 == 3 then
      pos := pos + 1
      initial := initial + 1
      offset := offset + 1
      adjustTab := false
    else
      adjustTab := true
  | _ => spaceAfterMarker := false
  let mut oldBMarks := #[← bM startLine]
  setBM startLine pos
  while pos < max do
    let ch := src[pos]!
    if isStrSpace ch then
      if ch == '\t' then
        offset := offset + 4 - (offset + (← bsC startLine) + (if adjustTab then 1 else 0)) % 4
      else offset := offset + 1
    else break
    pos := pos + 1
  let mut oldBSCount := #[← bsC startLine]
  setBsC startLine ((← sC startLine) + 1 + (if spaceAfterMarker then 1 else 0))
  let mut lastLineEmpty : Bool := pos ≥ max
  let mut oldSCount := #[← sC startLine]
  setSC startLine (offset - initial)
  let mut oldTShift := #[← tS startLine]
  setTS startLine (pos - (← bM startLine))
  let oldParentType := (← get).parentType
  modify fun s => { s with parentType := .blockquote }
  let mut nextLine := startLine + 1
  while nextLine < endLine do
    let isOutdented := (← sC nextLine) < (← blkIndent)
    pos := (← bM nextLine) + (← tS nextLine)
    max ← eM nextLine
    if pos ≥ max then break
    let evaluatesTrue := src[pos]! == '>' && !isOutdented
    pos := pos + 1
    if evaluatesTrue then
      offset := (← sC nextLine) + 1
      initial := offset
      match src[pos]? with
      | some ' ' =>
        pos := pos + 1
        initial := initial + 1
        offset := offset + 1
        adjustTab := false
        spaceAfterMarker := true
      | some '\t' =>
        spaceAfterMarker := true
        if ((← bsC nextLine) + offset) % 4 == 3 then
          pos := pos + 1
          initial := initial + 1
          offset := offset + 1
          adjustTab := false
        else
          adjustTab := true
      | _ => spaceAfterMarker := false
      oldBMarks := oldBMarks.push (← bM nextLine)
      setBM nextLine pos
      while pos < max do
        let ch := src[pos]!
        if isStrSpace ch then
          if ch == '\t' then
            offset := offset + 4 - (offset + (← bsC nextLine) + (if adjustTab then 1 else 0)) % 4
          else offset := offset + 1
        else break
        pos := pos + 1
      lastLineEmpty := pos ≥ max
      oldBSCount := oldBSCount.push (← bsC nextLine)
      setBsC nextLine ((← sC nextLine) + 1 + (if spaceAfterMarker then 1 else 0))
      oldSCount := oldSCount.push (← sC nextLine)
      setSC nextLine (offset - initial)
      oldTShift := oldTShift.push (← tS nextLine)
      setTS nextLine (pos - (← bM nextLine))
      nextLine := nextLine + 1
      continue
    if lastLineEmpty then break
    if ← anyTerminator blockquoteTerminators nextLine endLine then
      modify fun s => { s with lineMax := nextLine }
      let bi ← blkIndent
      if bi != 0 then
        oldBMarks := oldBMarks.push (← bM nextLine)
        oldBSCount := oldBSCount.push (← bsC nextLine)
        oldTShift := oldTShift.push (← tS nextLine)
        oldSCount := oldSCount.push (← sC nextLine)
        setSC nextLine ((← sC nextLine) - bi)
      break
    oldBMarks := oldBMarks.push (← bM nextLine)
    oldBSCount := oldBSCount.push (← bsC nextLine)
    oldTShift := oldTShift.push (← tS nextLine)
    oldSCount := oldSCount.push (← sC nextLine)
    setSC nextLine (-1)
    nextLine := nextLine + 1
  let oldIndent ← blkIndent
  modify fun s => { s with blkIndent := 0 }
  let openIdx ← push "blockquote_open" "blockquote" 1
  modTok openIdx fun t => { t with markup := ">" }
  tokenize startLine nextLine
  let closeIdx ← push "blockquote_close" "blockquote" (-1)
  modTok closeIdx fun t => { t with markup := ">" }
  modify fun s => { s with lineMax := oldLineMax, parentType := oldParentType }
  let line := (← get).line
  modTok openIdx fun t => { t with map := some (startLine, line) }
  for i in [0:oldTShift.size] do
    setBM (i + startLine) oldBMarks[i]!
    setTS (i + startLine) oldTShift[i]!
    setSC (i + startLine) oldSCount[i]!
    setBsC (i + startLine) oldBSCount[i]!
  modify fun s => { s with blkIndent := oldIndent }
  return true

partial def list (startLine0 endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let mut startLine := startLine0
  let mut isTerminatingParagraph := false
  let mut tight := true
  if ← isCodeBlock startLine then return false
  let s0 ← get
  if s0.listIndent ≥ 0 && s0.sCount[startLine]! - s0.listIndent ≥ 4 && s0.sCount[startLine]! < s0.blkIndent then
    return false
  if silent && s0.parentType == .paragraph && s0.sCount[startLine]! ≥ s0.blkIndent then
    isTerminatingParagraph := true
  let mut isOrdered := false
  let mut start := 0
  let mut markerValue := 0
  let mut posAfterMarker := 0
  match ← skipOrderedListMarker startLine with
  | some p =>
    posAfterMarker := p
    isOrdered := true
    start := (← bM startLine) + (← tS startLine)
    markerValue := (sliceStr src start (p - 1)).toNat!
    if isTerminatingParagraph && markerValue != 1 then return false
  | none =>
    match ← skipBulletListMarker startLine with
    | some p => posAfterMarker := p
    | none => return false
  if isTerminatingParagraph && skipSpaces src posAfterMarker ≥ (← eM startLine) then return false
  let markerChar := src[posAfterMarker - 1]!
  if silent then return true
  let listTokIdx := (← get).tokens.size
  if isOrdered then
    let i ← push "ordered_list_open" "ol" 1
    if markerValue != 1 then
      modTok i fun t => { t with attrs := #[("start", .int markerValue)] }
  else
    let _ ← push "bullet_list_open" "ul" 1
  modTok listTokIdx fun t => { t with markup := String.singleton markerChar }
  let mut nextLine := startLine
  let mut prevEmptyEnd := false
  let oldParentType := (← get).parentType
  modify fun s => { s with parentType := .list }
  while nextLine < endLine do
    let mut pos := posAfterMarker
    let maximum ← eM nextLine
    let mut offset : Int := (← sC nextLine) + (posAfterMarker : Int) - ((← bM startLine) + (← tS startLine) : Nat)
    let initial := offset
    while pos < maximum do
      let ch := src[pos]!
      if ch == '\t' then
        offset := offset + 4 - (offset + (← bsC nextLine)) % 4
      else if ch == ' ' then offset := offset + 1
      else break
      pos := pos + 1
    let contentStart := pos
    let mut indentAfterMarker : Int := if contentStart ≥ maximum then 1 else offset - initial
    if indentAfterMarker > 4 then indentAfterMarker := 1
    let indent := initial + indentAfterMarker
    let itemStart := startLine
    let itemIdx ← push "list_item_open" "li" 1
    let info := if isOrdered then sliceStr src start (posAfterMarker - 1) else ""
    modTok itemIdx fun t => { t with markup := String.singleton markerChar, info }
    let s ← get
    let oldTight := s.tight
    let oldTShift := s.tShift[startLine]!
    let oldSCount := s.sCount[startLine]!
    let oldListIndent := s.listIndent
    modify fun s => { s with listIndent := s.blkIndent, blkIndent := indent, tight := true }
    setTS startLine (contentStart - (← bM startLine))
    setSC startLine offset
    if contentStart ≥ maximum && (← isEmpty (startLine + 1)) then
      modify fun s => { s with line := min (s.line + 2) endLine }
    else
      tokenize startLine endLine
    if !(← get).tight || prevEmptyEnd then tight := false
    let line := (← get).line
    prevEmptyEnd := line - startLine > 1 && (← isEmpty (line - 1))
    modify fun s => { s with blkIndent := s.listIndent, listIndent := oldListIndent }
    setTS startLine oldTShift
    setSC startLine oldSCount
    modify fun s => { s with tight := oldTight }
    let ci ← push "list_item_close" "li" (-1)
    modTok ci fun t => { t with markup := String.singleton markerChar }
    nextLine := (← get).line
    startLine := nextLine
    modTok itemIdx fun t => { t with map := some (itemStart, nextLine) }
    if nextLine ≥ endLine then break
    if (← sC nextLine) < (← blkIndent) then break
    if ← isCodeBlock startLine then break
    if ← anyTerminator listTerminators nextLine endLine then break
    if isOrdered then
      match ← skipOrderedListMarker nextLine with
      | none => break
      | some p =>
        posAfterMarker := p
        start := (← bM nextLine) + (← tS nextLine)
    else
      match ← skipBulletListMarker nextLine with
      | none => break
      | some p => posAfterMarker := p
    if markerChar != src[posAfterMarker - 1]! then break
  let closeIdx ← if isOrdered then push "ordered_list_close" "ol" (-1)
    else push "bullet_list_close" "ul" (-1)
  modTok closeIdx fun t => { t with markup := String.singleton markerChar }
  modTok listTokIdx fun t => { t with map := some (startLine0, nextLine) }
  modify fun s => { s with line := nextLine, parentType := oldParentType }
  if tight then markTightParagraphs listTokIdx
  return true

/-- `getNextLine` of the reference rule. -/
partial def refGetNextLine (nextLine : Nat) : BM (Option (Nat × Nat)) := do
  let endLine := (← get).lineMax
  if nextLine ≥ endLine || (← isEmpty nextLine) then return none
  let mut isContinuation := false
  if ← isCodeBlock nextLine then isContinuation := true
  if (← sC nextLine) < 0 then isContinuation := true
  if !isContinuation then
    let oldParentType := (← get).parentType
    modify fun s => { s with parentType := .reference }
    let terminate ← anyTerminator referenceTerminators nextLine endLine
    modify fun s => { s with parentType := oldParentType }
    if terminate then return none
  let pos := (← bM nextLine) + (← tS nextLine)
  let maximum ← eM nextLine
  return some (pos, maximum + 1)

partial def reference (startLine _endLine : Nat) (silent : Bool) : BM Bool := do
  let src ← getSrc
  let mut pos := (← bM startLine) + (← tS startLine)
  let mut maximum ← eM startLine
  let mut nextLine := startLine + 1
  if ← isCodeBlock startLine then return false
  if src[pos]? != some '[' then return false
  let mut str := src.extract pos (maximum + 1)
  let appendLine := fun (str : Array Char) (r : Nat × Nat) => str ++ src.extract r.1 r.2
  maximum := str.size
  let mut labelEndO : Option Nat := none
  pos := 1
  while pos < maximum do
    let ch := str[pos]!
    if ch == '[' then return false
    else if ch == ']' then
      labelEndO := some pos
      break
    else if ch == '\n' then
      if let some r ← refGetNextLine nextLine then
        str := appendLine str r
        maximum := str.size
        nextLine := nextLine + 1
    else if ch == '\\' then
      pos := pos + 1
      if pos < maximum && str[pos]! == '\n' then
        if let some r ← refGetNextLine nextLine then
          str := appendLine str r
          maximum := str.size
          nextLine := nextLine + 1
    pos := pos + 1
  let some labelEnd := labelEndO | return false
  if str[labelEnd + 1]? != some ':' then return false
  pos := labelEnd + 2
  while pos < maximum do
    let ch := str[pos]!
    if ch == '\n' then
      if let some r ← refGetNextLine nextLine then
        str := appendLine str r
        maximum := str.size
        nextLine := nextLine + 1
    else if isStrSpace ch then pure ()
    else break
    pos := pos + 1
  let destRes := parseLinkDestination str pos maximum
  if !destRes.ok then return false
  let href := Url.normalizeLink destRes.str
  if !Url.validateLink href then return false
  pos := destRes.pos
  let destEndPos := pos
  let destEndLineNo := nextLine
  let start := pos
  while pos < maximum do
    let ch := str[pos]!
    if ch == '\n' then
      if let some r ← refGetNextLine nextLine then
        str := appendLine str r
        maximum := str.size
        nextLine := nextLine + 1
    else if isStrSpace ch then pure ()
    else break
    pos := pos + 1
  let mut titleRes := parseLinkTitle str pos maximum none
  while titleRes.canContinue do
    let some r ← refGetNextLine nextLine | break
    str := appendLine str r
    pos := maximum
    maximum := str.size
    nextLine := nextLine + 1
    titleRes := parseLinkTitle str pos maximum (some titleRes)
  let mut title := ""
  if pos < maximum && start != pos && titleRes.ok then
    title := titleRes.str
    pos := titleRes.pos
  else
    title := ""
    pos := destEndPos
    nextLine := destEndLineNo
  while pos < maximum do
    if !isStrSpace str[pos]! then break
    pos := pos + 1
  if pos < maximum && str[pos]! != '\n' && title != "" then
    title := ""
    pos := destEndPos
    nextLine := destEndLineNo
    while pos < maximum do
      if !isStrSpace str[pos]! then break
      pos := pos + 1
  if pos < maximum && str[pos]! != '\n' then return false
  let label := normalizeReference (sliceStr str 1 labelEnd)
  if label == "" then return false
  if silent then return true
  modify fun s => { s with line := nextLine }
  modify fun s => if s.refs.contains label then s else { s with refs := s.refs.insert label (href, title) }
  return true

partial def lheading (startLine endLine : Nat) (_silent : Bool) : BM Bool := do
  let src ← getSrc
  let mut level : Nat := 0
  let mut marker := ' '
  let mut nextLine := startLine + 1
  if ← isCodeBlock startLine then return false
  let oldParentType := (← get).parentType
  modify fun s => { s with parentType := .paragraph }
  while nextLine < endLine && !(← isEmpty nextLine) do
    let bi ← blkIndent
    if (← sC nextLine) - bi > 3 then
      nextLine := nextLine + 1
      continue
    if (← sC nextLine) ≥ bi then
      let mut pos := (← bM nextLine) + (← tS nextLine)
      let maximum ← eM nextLine
      if pos < maximum then
        let m := src[pos]!
        if m == '-' || m == '=' then
          marker := m
          pos := skipCharsStr src pos m
          pos := skipSpaces src pos
          if pos ≥ maximum then
            level := if m == '=' then 1 else 2
            break
    if (← sC nextLine) < 0 then
      nextLine := nextLine + 1
      continue
    if ← anyTerminator paragraphTerminators nextLine endLine then break
    nextLine := nextLine + 1
  if level == 0 then return false  -- note: parentType is deliberately not restored (as upstream)
  let content := mdTrim (← getLines startLine nextLine (← blkIndent) false)
  setLine (nextLine + 1)
  let tag := "h" ++ toString level
  let i ← push "heading_open" tag 1
  modTok i fun t => { t with markup := String.singleton marker, map := some (startLine, nextLine + 1) }
  let i ← push "inline" "" 0
  modTok i fun t => { t with content, map := some (startLine, nextLine), children := some #[] }
  let i ← push "heading_close" tag (-1)
  modTok i fun t => { t with markup := String.singleton marker }
  modify fun s => { s with parentType := oldParentType }
  return true

partial def paragraph (startLine _endLine : Nat) (_silent : Bool) : BM Bool := do
  let mut nextLine := startLine + 1
  let endLine := (← get).lineMax
  let oldParentType := (← get).parentType
  modify fun s => { s with parentType := .paragraph }
  while nextLine < endLine do
    if ← isEmpty nextLine then break
    if (← sC nextLine) - (← blkIndent) > 3 then
      nextLine := nextLine + 1
      continue
    if (← sC nextLine) < 0 then
      nextLine := nextLine + 1
      continue
    if ← anyTerminator paragraphTerminators nextLine endLine then break
    nextLine := nextLine + 1
  let content := mdTrim (← getLines startLine nextLine (← blkIndent) false)
  setLine nextLine
  let i ← push "paragraph_open" "p" 1
  modTok i fun t => { t with map := some (startLine, nextLine) }
  let i ← push "inline" "" 0
  modTok i fun t => { t with content, map := some (startLine, nextLine), children := some #[] }
  let _ ← push "paragraph_close" "p" (-1)
  modify fun s => { s with parentType := oldParentType }
  return true

end

/-- `ParserBlock.parse`: block tokens and the reference map. -/
def parse (src : Array Char) : Array Token × RefMap :=
  if src.isEmpty then (#[], {})
  else
    let st := initState src
    let ((), st) := (tokenize 0 st.lineMax).run st
    (st.tokens, st.refs)

end Block

end Rich.MarkdownIt
