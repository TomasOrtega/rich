import Std.Data.HashMap
import Rich.Regex
import Rich.MarkdownIt.Token
import Rich.MarkdownIt.Common
import Rich.MarkdownIt.Helpers
import Rich.MarkdownIt.Url
import Rich.MarkdownIt.Block

/-!
# `Rich.MarkdownIt.Inline`

Port of markdown-it-py's inline parser (`parser_inline.py`, `rules_inline/state_inline.py`),
the inline rules active in this configuration, in chain order: `text`, `newline`, `escape`,
`backticks`, `strikethrough`, `emphasis`, `link`, `image`, `autolink`, `html_inline`, `entity`,
and the post-processing chain (`ruler2`): `balance_pairs`, `strikethrough`, `emphasis`,
`fragments_join`. `parseLinkLabel` lives here too.
-/

namespace Rich.MarkdownIt

open Rich.Regex (Regex)

/-- `Delimiter`. `end_` is `-1` when unmatched. -/
structure Delim where
  marker : Char
  length : Nat
  token : Nat
  end_ : Int
  open_ : Bool
  close : Bool
  deriving Inhabited

structure IState where
  src : Array Char
  refs : RefMap
  /-- `"references" in env` -/
  hasRefs : Bool
  pos : Nat := 0
  posMax : Nat
  level : Nat := 0
  pending : String := ""
  pendingLevel : Nat := 0
  tokens : Array Token := #[]
  /-- `tokens_meta` entries: the delimiter list of each opening token (`none` otherwise). -/
  tokensMeta : Array (Option (Array Delim)) := #[]
  delimiters : Array Delim := #[]
  /-- `_prev_delimiters`, with the `tokensMeta` index of the opener that started the inner list. -/
  prevDelims : Array (Nat × Array Delim) := #[]
  cache : Std.HashMap Nat Nat := {}
  backticks : Std.HashMap Nat Nat := {}
  backticksScanned : Bool := false
  /-- cache for `html_terminator_last` (`>`, `-->`, `]]>`, `?>`) -/
  htmlTerms : Array (Option Int) := #[none, none, none, none]

abbrev IM := StateM IState

namespace Inline

@[inline] def getSrc : IM (Array Char) := return (← get).src
@[inline] def getPos : IM Nat := return (← get).pos
@[inline] def setPos (p : Nat) : IM Unit := modify fun s => { s with pos := p }

def pushPending : IM Unit := modify fun s =>
  let tok : Token := { type := "text", tag := "", nesting := 0, content := s.pending,
                       level := s.pendingLevel }
  { s with tokens := s.tokens.push tok, pending := "" }

/-- `state.push`; returns the index of the new token. -/
def push (type tag : String) (nesting : Int) : IM Nat := do
  if (← get).pending != "" then pushPending
  modifyGet fun s => Id.run do
    let mut s := s
    if nesting < 0 then
      let (metaIdx, outer) := s.prevDelims.back!
      s := { s with level := s.level - 1, prevDelims := s.prevDelims.pop,
                    tokensMeta := s.tokensMeta.set! metaIdx (some s.delimiters),
                    delimiters := outer }
    let tok : Token := { type, tag, nesting, level := s.level }
    let mut metaEntry : Option (Array Delim) := none
    if nesting > 0 then
      s := { s with level := s.level + 1,
                    prevDelims := s.prevDelims.push (s.tokensMeta.size, s.delimiters),
                    delimiters := #[] }
      metaEntry := some #[]
    let idx := s.tokens.size
    return (idx, { s with pendingLevel := s.level, tokens := s.tokens.push tok,
                          tokensMeta := s.tokensMeta.push metaEntry })

@[inline] def modTok (i : Nat) (f : Token → Token) : IM Unit :=
  modify fun s => { s with tokens := s.tokens.modify i f }

@[inline] def appendPendingSlice (a b : Nat) : IM Unit :=
  modify fun s => { s with pending := appendSlice s.pending s.src a b }

@[inline] def appendPendingStr (t : String) : IM Unit :=
  modify fun s => { s with pending := s.pending ++ t }

/-- `scanDelims(start, canSplitWord)`: `(can_open, can_close, length)`. -/
def scanDelims (start : Nat) (canSplitWord : Bool) : IM (Bool × Bool × Nat) := do
  let s ← get
  let src := s.src
  let maximum := s.posMax
  let marker := src[start]!
  let lastChar := if start > 0 then src[start - 1]! else ' '
  let mut pos := start
  while pos < maximum && src[pos]! == marker do pos := pos + 1
  let count := pos - start
  let nextChar := if pos < maximum then src[pos]! else ' '
  let isLastPunctChar := isMdAsciiPunct lastChar || isPunctChar lastChar
  let isNextPunctChar := isMdAsciiPunct nextChar || isPunctChar nextChar
  let isLastWhiteSpace := isWhiteSpace lastChar
  let isNextWhiteSpace := isWhiteSpace nextChar
  let leftFlanking := !(isNextWhiteSpace || (isNextPunctChar && !(isLastWhiteSpace || isLastPunctChar)))
  let rightFlanking := !(isLastWhiteSpace || (isLastPunctChar && !(isNextWhiteSpace || isNextPunctChar)))
  let canOpen := leftFlanking && (canSplitWord || !rightFlanking || isLastPunctChar)
  let canClose := rightFlanking && (canSplitWord || !leftFlanking || isNextPunctChar)
  return (canOpen, canClose, count)

@[inline] def isTerminatorChar (c : Char) : Bool :=
  match c with
  | '\n' | '!' | '#' | '$' | '%' | '&' | '*' | '+' | '-' | ':' | '<' | '=' | '>' | '@' | '['
  | '\\' | ']' | '^' | '_' | '`' | '{' | '}' | '~' => true
  | _ => false

/-! ### Simple rules -/

def ruleText (silent : Bool) : IM Bool := do
  let s ← get
  let src := s.src
  let start := s.pos
  let mut p := start
  while p < src.size && !isTerminatorChar src[p]! do p := p + 1
  let pos := if p < src.size then p else s.posMax
  if pos == start then return false
  if !silent then appendPendingSlice start pos
  setPos pos
  return true

/-- Number of trailing `' '` characters of `s`. -/
def trailingSpaces (s : String) : Nat :=
  s.foldl (fun n c => if c == ' ' then n + 1 else 0) 0

def ruleNewline (silent : Bool) : IM Bool := do
  let src ← getSrc
  let mut pos ← getPos
  if src[pos]! != '\n' then return false
  let maximum := (← get).posMax
  if !silent then
    let pending := (← get).pending
    let n := trailingSpaces pending
    if n ≥ 2 then
      -- strip all trailing spaces
      let keep := pending.utf8ByteSize - n
      modify fun s => { s with pending := String.Pos.Raw.extract s.pending ⟨0⟩ ⟨keep⟩ }
      let _ ← push "hardbreak" "br" 0
    else if n == 1 then
      let keep := pending.utf8ByteSize - 1
      modify fun s => { s with pending := String.Pos.Raw.extract s.pending ⟨0⟩ ⟨keep⟩ }
      let _ ← push "softbreak" "br" 0
    else
      let _ ← push "softbreak" "br" 0
  pos := pos + 1
  while pos < maximum && isStrSpace src[pos]! do pos := pos + 1
  setPos pos
  return true

def ruleEscape (silent : Bool) : IM Bool := do
  let src ← getSrc
  let mut pos ← getPos
  let maximum := (← get).posMax
  if src[pos]! != '\\' then return false
  pos := pos + 1
  if pos ≥ maximum then return false
  let ch1 := src[pos]!
  if ch1 == '\n' then
    if !silent then
      let _ ← push "hardbreak" "br" 0
    pos := pos + 1
    while pos < maximum do
      if !isStrSpace src[pos]! then break
      pos := pos + 1
    setPos pos
    return true
  let escapedStr := String.singleton ch1
  let origStr := "\\" ++ escapedStr
  if !silent then
    let i ← push "text_special" "" 0
    modTok i fun t => { t with content := if isMdAsciiPunct ch1 then escapedStr else origStr,
                               markup := origStr, info := "escape" }
  setPos (pos + 1)
  return true

/-- `_build_last_runs`: backtick run length ↦ start of its last occurrence. -/
def buildLastRuns (src : Array Char) : Std.HashMap Nat Nat := Id.run do
  let mut m : Std.HashMap Nat Nat := {}
  let mut pos := 0
  while pos < src.size do
    if src[pos]! == '`' then
      let start := pos
      pos := pos + 1
      while pos < src.size && src[pos]! == '`' do pos := pos + 1
      m := m.insert (pos - start) start
    else pos := pos + 1
  return m

def ruleBackticks (silent : Bool) : IM Bool := do
  let src ← getSrc
  let start ← getPos
  if src[start]! != '`' then return false
  let maximum := (← get).posMax
  let mut pos := start + 1
  while pos < maximum && src[pos]! == '`' do pos := pos + 1
  let openerLength := pos - start
  if !(← get).backticksScanned then
    modify fun s => { s with backticks := buildLastRuns s.src, backticksScanned := true }
  let last := (← get).backticks[openerLength]?
  if (match last with | some l => decide (l ≥ pos) | none => false) then
    let mut matchEnd := pos
    repeat
      -- match_start = src.find("`", match_end)
      let mut ms := matchEnd
      while ms < src.size && src[ms]! != '`' do ms := ms + 1
      if !(ms < src.size && ms < maximum) then break
      matchEnd := ms + 1
      while matchEnd < src.size && src[matchEnd]! == '`' do matchEnd := matchEnd + 1
      if matchEnd > maximum then break
      if matchEnd - ms == openerLength then
        if !silent then
          let mut content := ""
          for k in [pos:ms] do
            let c := src[k]!
            content := content.push (if c == '\n' then ' ' else c)
          let cs := toChars content
          if cs.size > 0 && cs[0]! == ' ' && cs[cs.size - 1]! == ' ' && cs.any (· != ' ') then
            content := sliceStr cs 1 (cs.size - 1)
          let i ← push "code_inline" "code" 0
          modTok i fun t => { t with markup := sliceStr src start pos, content }
        setPos matchEnd
        return true
  if !silent then appendPendingSlice start pos
  setPos pos
  return true

def ruleStrikethrough (silent : Bool) : IM Bool := do
  let src ← getSrc
  let start ← getPos
  let ch := src[start]!
  if silent then return false
  if ch != '~' then return false
  let (canOpen, canClose, len0) ← scanDelims start true
  let mut length := len0
  if length < 2 then return false
  if length % 2 == 1 then
    let i ← push "text" "" 0
    modTok i fun t => { t with content := "~" }
    length := length - 1
  let mut i := 0
  while i < length do
    let j ← push "text" "" 0
    modTok j fun t => { t with content := "~~" }
    let d : Delim := { marker := '~', length := 0, token := j, end_ := -1, open_ := canOpen,
                       close := canClose }
    modify fun s => { s with delimiters := s.delimiters.push d }
    i := i + 2
  setPos (start + len0)
  return true

def ruleEmphasis (silent : Bool) : IM Bool := do
  let src ← getSrc
  let start ← getPos
  let marker := src[start]!
  if silent then return false
  if marker != '_' && marker != '*' then return false
  let (canOpen, canClose, length) ← scanDelims start (marker == '*')
  for _ in [0:length] do
    let j ← push "text" "" 0
    modTok j fun t => { t with content := String.singleton marker }
    let d : Delim := { marker, length, token := j, end_ := -1, open_ := canOpen, close := canClose }
    modify fun s => { s with delimiters := s.delimiters.push d }
  setPos (start + length)
  return true

def autolinkRe : Thunk Regex := Thunk.mk fun _ =>
  Regex.compile! "^([a-zA-Z][a-zA-Z0-9+.\\-]{1,31}):([^<>\\x00-\\x20]*)$"
def emailRe : Thunk Regex := Thunk.mk fun _ =>
  Regex.compile! "^([a-zA-Z0-9.!#$%&\\'*+\\/=?^_`{|}~-]+@[a-zA-Z0-9](?:[a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?(?:\\.[a-zA-Z0-9](?:[a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?)*)$"

def autolinkEmit (url fullUrl : String) (len : Nat) (silent : Bool) : IM Unit := do
  if !silent then
    let i ← push "link_open" "a" 1
    modTok i fun t => { t with attrs := #[("href", .str fullUrl)], markup := "autolink", info := "auto" }
    let i ← push "text" "" 0
    modTok i fun t => { t with content := Url.normalizeLinkText url }
    let i ← push "link_close" "a" (-1)
    modTok i fun t => { t with markup := "autolink", info := "auto" }
  modify fun s => { s with pos := s.pos + len + 2 }

def ruleAutolink (silent : Bool) : IM Bool := do
  let src ← getSrc
  let mut pos ← getPos
  if src[pos]! != '<' then return false
  let start := pos
  let maximum := (← get).posMax
  repeat
    pos := pos + 1
    if pos ≥ maximum then return false
    let ch := src[pos]!
    if ch == '<' then return false
    if ch == '>' then break
  let urlChars := src.extract (start + 1) pos
  let url := sliceStr src (start + 1) pos
  if (autolinkRe.get.searchChars urlChars).isSome then
    let fullUrl := Url.normalizeLink url
    if !Url.validateLink fullUrl then return false
    autolinkEmit url fullUrl urlChars.size silent
    return true
  if (emailRe.get.searchChars urlChars).isSome then
    let fullUrl := Url.normalizeLink ("mailto:" ++ url)
    if !Url.validateLink fullUrl then return false
    autolinkEmit url fullUrl urlChars.size silent
    return true
  return false

/-- `src.startswith(p, pos)`. -/
def startsWithAt (src : Array Char) (p : String) (pos : Nat) : Bool := Id.run do
  let mut i := pos
  for c in p.toList do
    if i ≥ src.size || src[i]! != c then return false
    i := i + 1
  return true

/-- `src.rfind(term)` (or -1). -/
def rfindStr (src : Array Char) (term : String) : Int := Id.run do
  let t := toChars term
  if t.size > src.size then return -1
  let mut i := src.size - t.size + 1
  while i > 0 do
    i := i - 1
    let mut ok := true
    for k in [0:t.size] do
      if src[i + k]! != t[k]! then
        ok := false
        break
    if ok then return i
  return -1

/-- `state.html_terminator_last(term)` for the 4 terminators used by `html_inline`. -/
def htmlTerminatorLast (k : Nat) : IM Int := do
  match (← get).htmlTerms[k]! with
  | some v => return v
  | none =>
    let term := #[">", "-->", "]]>", "?>"][k]!
    let v := rfindStr (← getSrc) term
    modify fun s => { s with htmlTerms := s.htmlTerms.set! k (some v) }
    return v

def ruleHtmlInline (silent : Bool) : IM Bool := do
  let src ← getSrc
  let pos ← getPos
  let maximum := (← get).posMax
  if src[pos]! != '<' || pos + 2 ≥ maximum then return false
  let ch := src[pos + 1]!
  if ch != '!' && ch != '?' && ch != '/' && !isAsciiAlpha ch then return false
  let p : Int := pos
  if startsWithAt src "<!--" pos then
    if (← htmlTerminatorLast 0) < p + 4 then return false
    if !startsWithAt src "<!-->" pos && !startsWithAt src "<!--->" pos &&
        (← htmlTerminatorLast 1) < p + 4 then return false
  else if startsWithAt src "<![CDATA[" pos then
    if (← htmlTerminatorLast 2) < p + 9 then return false
  else if ch == '?' then
    if (← htmlTerminatorLast 3) < p + 2 then return false
  else if ch == '!' then
    if (← htmlTerminatorLast 0) < p + 3 then return false
  else if (← htmlTerminatorLast 0) < p + 2 then return false
  let some m := HtmlRe.HTML_TAG_RE.get.matchChars src pos | return false
  let len := m.stop - m.start
  if !silent then
    let i ← push "html_inline" "" 0
    modTok i fun t => { t with content := sliceStr src pos (pos + len) }
  setPos (pos + len)
  return true

def ruleEntity (silent : Bool) : IM Bool := do
  let src ← getSrc
  let pos ← getPos
  let maximum := (← get).posMax
  if src[pos]! != '&' then return false
  if pos + 1 ≥ maximum then return false
  if src[pos + 1]! == '#' then
    -- DIGITAL_RE = &#((?:x[a-f0-9]{1,6}|[0-9]{1,7}));  (IGNORECASE), matched on the full src
    let n := src.size
    let mut res : Option (Nat × Nat) := none  -- (end of match, code)
    if pos + 2 < n && (src[pos + 2]! == 'x' || src[pos + 2]! == 'X') then
      let mut j := pos + 3
      while j < n && j - (pos + 3) < 6 && isHexDigit src[j]! do j := j + 1
      if j > pos + 3 && j < n && src[j]! == ';' then
        res := some (j + 1, parseNat src (pos + 3) j 16)
    if res.isNone then
      let mut j := pos + 2
      while j < n && j - (pos + 2) < 7 && isAsciiDigit src[j]! do j := j + 1
      if j > pos + 2 && j < n && src[j]! == ';' then
        res := some (j + 1, parseNat src (pos + 2) j 10)
    if let some (e, code) := res then
      if !silent then
        let i ← push "text_special" "" 0
        let content := if isValidEntityCode code then String.singleton (Char.ofNat code) else "�"
        modTok i fun t => { t with content, markup := sliceStr src pos e, info := "entity" }
      setPos e
      return true
  else
    -- NAMED_RE = &([a-z][a-z0-9]{1,31});  (IGNORECASE)
    let n := src.size
    if pos + 1 < n && isAsciiAlpha src[pos + 1]! then
      let mut j := pos + 2
      while j < n && j - (pos + 2) < 31 && isAsciiAlnum src[j]! do j := j + 1
      if j > pos + 2 && j < n && src[j]! == ';' then
        let name := sliceStr src (pos + 1) j
        if let some v := entities.get[name]? then
          if !silent then
            let i ← push "text_special" "" 0
            modTok i fun t => { t with content := v, markup := sliceStr src pos (j + 1), info := "entity" }
          setPos (j + 1)
          return true
  return false

/-! ### Post-processing (`ruler2`) -/

/-- `balance_pairs.processDelimiters`. -/
def processDelimiters (delims0 : Array Delim) : Array Delim := Id.run do
  let mut delims := delims0
  if delims.isEmpty then return delims
  let mut openersBottom : Std.HashMap Char (Array Int) := {}
  let maximum := delims.size
  let mut headerIdx := 0
  let mut lastTokenIdx : Int := -2
  let mut jumps : Array Nat := Array.mkEmpty maximum
  let mut closerIdx := 0
  while closerIdx < maximum do
    let closer := delims[closerIdx]!
    jumps := jumps.push 0
    if delims[headerIdx]!.marker != closer.marker || lastTokenIdx != (closer.token : Int) - 1 then
      headerIdx := closerIdx
    lastTokenIdx := closer.token
    if !closer.close then
      closerIdx := closerIdx + 1
      continue
    if !openersBottom.contains closer.marker then
      openersBottom := openersBottom.insert closer.marker #[-1, -1, -1, -1, -1, -1]
    let slot := (if closer.open_ then 3 else 0) + closer.length % 3
    let minOpenerIdx := openersBottom[closer.marker]![slot]!
    let mut openerIdx : Int := (headerIdx : Int) - jumps[headerIdx]! - 1
    let mut newMinOpenerIdx := openerIdx
    while openerIdx > minOpenerIdx do
      let oi := openerIdx.toNat
      let opener := delims[oi]!
      if opener.marker != closer.marker then
        openerIdx := openerIdx - jumps[oi]! - 1
        continue
      if opener.open_ && opener.end_ < 0 then
        let mut isOddMatch := false
        if (opener.close || closer.open_) && (opener.length + closer.length) % 3 == 0 &&
            (opener.length % 3 != 0 || closer.length % 3 != 0) then
          isOddMatch := true
        if !isOddMatch then
          let lastJump := if oi > 0 && !delims[oi - 1]!.open_ then jumps[oi - 1]! + 1 else 0
          jumps := jumps.set! closerIdx (closerIdx - oi + lastJump)
          jumps := jumps.set! oi lastJump
          delims := delims.modify closerIdx fun d => { d with open_ := false }
          delims := delims.modify oi fun d => { d with end_ := closerIdx, close := false }
          newMinOpenerIdx := -1
          lastTokenIdx := -2
          break
      openerIdx := openerIdx - jumps[oi]! - 1
    if newMinOpenerIdx != -1 then
      let closer := delims[closerIdx]!
      let slot := (if closer.open_ then 3 else 0) + closer.length % 3
      openersBottom := openersBottom.modify closer.marker fun a => a.set! slot newMinOpenerIdx
    closerIdx := closerIdx + 1
  return delims

/-- `strikethrough._postProcess`. -/
def strikethroughPost (tokens0 : Array Token) (delims : Array Delim) : Array Token := Id.run do
  let mut tokens := tokens0
  let mut loneMarkers : Array Nat := #[]
  for startDelim in delims do
    if startDelim.marker != '~' then continue
    if startDelim.end_ == -1 then continue
    let endDelim := delims[startDelim.end_.toNat]!
    let markup := tokens[startDelim.token]!.content
    tokens := tokens.modify startDelim.token fun t =>
      { t with type := "s_open", tag := "s", nesting := 1, markup, content := "" }
    tokens := tokens.modify endDelim.token fun t =>
      { t with type := "s_close", tag := "s", nesting := -1, markup, content := "" }
    let prev := tokens[endDelim.token - 1]!
    if prev.type == "text" && prev.content == "~" then
      loneMarkers := loneMarkers.push (endDelim.token - 1)
  while !loneMarkers.isEmpty do
    let i := loneMarkers.back!
    loneMarkers := loneMarkers.pop
    let mut j := i + 1
    while j < tokens.size && tokens[j]!.type == "s_close" do j := j + 1
    j := j - 1
    if i != j then
      let ti := tokens[i]!
      let tj := tokens[j]!
      tokens := (tokens.set! j ti).set! i tj
  return tokens

/-- `emphasis._postProcess`. -/
def emphasisPost (tokens0 : Array Token) (delims : Array Delim) : Array Token := Id.run do
  let mut tokens := tokens0
  let mut i : Int := delims.size - 1
  while i ≥ 0 do
    let ii := i.toNat
    let startDelim := delims[ii]!
    if startDelim.marker != '_' && startDelim.marker != '*' then
      i := i - 1
      continue
    if startDelim.end_ == -1 then
      i := i - 1
      continue
    let e := startDelim.end_.toNat
    let endDelim := delims[e]!
    let isStrong := ii > 0 && delims[ii - 1]!.end_ == startDelim.end_ + 1 &&
      delims[ii - 1]!.marker == startDelim.marker &&
      (delims[ii - 1]!.token : Int) == (startDelim.token : Int) - 1 &&
      delims[e + 1]!.token == endDelim.token + 1
    let ch := String.singleton startDelim.marker
    let markup := if isStrong then ch ++ ch else ch
    let tag := if isStrong then "strong" else "em"
    tokens := tokens.modify startDelim.token fun t =>
      { t with type := if isStrong then "strong_open" else "em_open", tag, nesting := 1, markup,
               content := "" }
    tokens := tokens.modify endDelim.token fun t =>
      { t with type := if isStrong then "strong_close" else "em_close", tag, nesting := -1, markup,
               content := "" }
    if isStrong then
      tokens := tokens.modify delims[ii - 1]!.token fun t => { t with content := "" }
      tokens := tokens.modify delims[e + 1]!.token fun t => { t with content := "" }
      i := i - 1
    i := i - 1
  return tokens

/-- `fragments_join`. -/
def fragmentsJoin (tokens : Array Token) : Array Token := Id.run do
  let mut out : Array Token := Array.mkEmpty tokens.size
  let mut level : Nat := 0
  let maximum := tokens.size
  let mut curr := 0
  while curr < maximum do
    let mut t := tokens[curr]!
    if t.nesting < 0 then level := level - 1
    t := { t with level }
    if t.nesting > 0 then level := level + 1
    if t.type == "text" && curr + 1 < maximum && tokens[curr + 1]!.type == "text" then
      let mut content := t.content
      curr := curr + 1
      while curr < maximum && tokens[curr]!.type == "text" do
        content := content ++ tokens[curr]!.content
        curr := curr + 1
      let merged := tokens[curr - 1]!
      out := out.push { merged with content, level }
      continue
    out := out.push t
    curr := curr + 1
  return out

/-- Run `ruler2` on a finished inline state. -/
def postProcess (s : IState) : Array Token := Id.run do
  -- balance_pairs
  let mut topDelims := processDelimiters s.delimiters
  let mut metas := s.tokensMeta.map fun m => m.map processDelimiters
  -- strikethrough
  let mut tokens := strikethroughPost s.tokens topDelims
  for m in metas do
    if let some ds := m then tokens := strikethroughPost tokens ds
  -- emphasis
  tokens := emphasisPost tokens topDelims
  for m in metas do
    if let some ds := m then tokens := emphasisPost tokens ds
  return fragmentsJoin tokens

/-! ### Rules that recurse into the tokenizer -/

mutual

/-- `ParserInline.skipToken`. -/
partial def skipToken : IM Unit := do
  let pos ← getPos
  if let some p := (← get).cache[pos]? then
    setPos p
    return
  let mut ok := false
  if (← get).level < maxNesting then
    for k in [0:11] do
      modify fun s => { s with level := s.level + 1 }
      ok ← runRule k true
      modify fun s => { s with level := s.level - 1 }
      if ok then break
  else
    modify fun s => { s with pos := s.posMax }
  if !ok then modify fun s => { s with pos := s.pos + 1 }
  modify fun s => { s with cache := s.cache.insert pos s.pos }

/-- Inline rule `k` of the chain. -/
partial def runRule (k : Nat) (silent : Bool) : IM Bool :=
  match k with
  | 0 => ruleText silent
  | 1 => ruleNewline silent
  | 2 => ruleEscape silent
  | 3 => ruleBackticks silent
  | 4 => ruleStrikethrough silent
  | 5 => ruleEmphasis silent
  | 6 => ruleLink silent
  | 7 => ruleImage silent
  | 8 => ruleAutolink silent
  | 9 => ruleHtmlInline silent
  | _ => ruleEntity silent

/-- `ParserInline.tokenize`. -/
partial def tokenize : IM Unit := do
  let end_ := (← get).posMax
  while (← getPos) < end_ do
    let mut ok := false
    if (← get).level < maxNesting then
      for k in [0:11] do
        ok ← runRule k false
        if ok then break
    if ok then
      if (← getPos) ≥ end_ then break
      continue
    modify fun s => { s with pending := s.pending.push s.src[s.pos]!, pos := s.pos + 1 }
  if (← get).pending != "" then pushPending

/-- `parseLinkLabel(state, start, disableNested)`; `none` for -1. -/
partial def parseLinkLabel (start : Nat) (disableNested : Bool) : IM (Option Nat) := do
  let src ← getSrc
  let oldPos ← getPos
  let mut found := false
  setPos (start + 1)
  let mut level := 1
  while (← getPos) < (← get).posMax do
    let p ← getPos
    let marker := src[p]!
    if marker == ']' then
      level := level - 1
      if level == 0 then
        found := true
        break
    let prevPos := p
    skipToken
    if marker == '[' then
      if prevPos == (← getPos) - 1 then level := level + 1
      else if disableNested then
        setPos oldPos
        return none
  let cur ← getPos
  let labelEnd := if found then some cur else none
  setPos oldPos
  return labelEnd

partial def ruleLink (silent : Bool) : IM Bool := do
  let src ← getSrc
  let mut href := ""
  let mut title := ""
  let mut label : Option String := none
  let oldPos ← getPos
  let maximum := (← get).posMax
  let mut parseReference := true
  if src[oldPos]! != '[' then return false
  let labelStart := oldPos + 1
  let some labelEnd ← parseLinkLabel oldPos true | return false
  let mut pos := labelEnd + 1
  if pos < maximum && src[pos]! == '(' then
    parseReference := false
    pos := pos + 1
    while pos < maximum do
      let ch := src[pos]!
      if !isStrSpace ch && ch != '\n' then break
      pos := pos + 1
    if pos ≥ maximum then return false
    let res := parseLinkDestination src pos maximum
    if res.ok then
      href := Url.normalizeLink res.str
      if Url.validateLink href then pos := res.pos
      else href := ""
      let start := pos
      while pos < maximum do
        let ch := src[pos]!
        if !isStrSpace ch && ch != '\n' then break
        pos := pos + 1
      let tres := parseLinkTitle src pos maximum
      if pos < maximum && start != pos && tres.ok then
        title := tres.str
        pos := tres.pos
        while pos < maximum do
          let ch := src[pos]!
          if !isStrSpace ch && ch != '\n' then break
          pos := pos + 1
    if pos ≥ maximum || src[pos]! != ')' then parseReference := true
    pos := pos + 1
  if parseReference then
    if !(← get).hasRefs then return false
    if pos < maximum && src[pos]! == '[' then
      let start := pos + 1
      match ← parseLinkLabel pos false with
      | some p =>
        label := some (sliceStr src start p)
        pos := p + 1
      | none => pos := labelEnd + 1
    else
      pos := labelEnd + 1
    let lbl := match label with
      | some l => if l == "" then sliceStr src labelStart labelEnd else l
      | none => sliceStr src labelStart labelEnd
    let lbl := normalizeReference lbl
    match (← get).refs[lbl]? with
    | none =>
      setPos oldPos
      return false
    | some (h, t) =>
      href := h
      title := t
  if !silent then
    modify fun s => { s with pos := labelStart, posMax := labelEnd }
    let i ← push "link_open" "a" 1
    let attrs : Array (String × AttrValue) :=
      if title != "" then #[("href", .str href), ("title", .str title)] else #[("href", .str href)]
    modTok i fun t => { t with attrs }
    tokenize
    let _ ← push "link_close" "a" (-1)
  modify fun s => { s with pos, posMax := maximum }
  return true

partial def ruleImage (silent : Bool) : IM Bool := do
  let src ← getSrc
  let mut href := ""
  let mut title := ""
  let mut label : Option String := none
  let oldPos ← getPos
  let max := (← get).posMax
  if src[oldPos]! != '!' then return false
  if oldPos + 1 < max && src[oldPos + 1]! != '[' then return false
  let labelStart := oldPos + 2
  let some labelEnd ← parseLinkLabel (oldPos + 1) false | return false
  let mut pos := labelEnd + 1
  if pos < max && src[pos]! == '(' then
    pos := pos + 1
    while pos < max do
      let ch := src[pos]!
      if !isStrSpace ch && ch != '\n' then break
      pos := pos + 1
    if pos ≥ max then return false
    let res := parseLinkDestination src pos max
    if res.ok then
      href := Url.normalizeLink res.str
      if Url.validateLink href then pos := res.pos
      else href := ""
    let start := pos
    while pos < max do
      let ch := src[pos]!
      if !isStrSpace ch && ch != '\n' then break
      pos := pos + 1
    let tres := parseLinkTitle src pos max none
    if pos < max && start != pos && tres.ok then
      title := tres.str
      pos := tres.pos
      while pos < max do
        let ch := src[pos]!
        if !isStrSpace ch && ch != '\n' then break
        pos := pos + 1
    else
      title := ""
    if pos ≥ max || src[pos]! != ')' then
      setPos oldPos
      return false
    pos := pos + 1
  else
    if !(← get).hasRefs then return false
    if pos < max && src[pos]! == '[' then
      let start := pos + 1
      match ← parseLinkLabel pos false with
      | some p =>
        label := some (sliceStr src start p)
        pos := p + 1
      | none => pos := labelEnd + 1
    else
      pos := labelEnd + 1
    let lbl := match label with
      | some l => if l == "" then sliceStr src labelStart labelEnd else l
      | none => sliceStr src labelStart labelEnd
    let lbl := normalizeReference lbl
    match (← get).refs[lbl]? with
    | none =>
      setPos oldPos
      return false
    | some (h, t) =>
      href := h
      title := t
  if !silent then
    let contentChars := src.extract labelStart labelEnd
    let st := (← get)
    let children := parseChars contentChars st.refs st.hasRefs
    let i ← push "image" "img" 0
    let attrs : Array (String × AttrValue) :=
      if title != "" then #[("src", .str href), ("alt", .str ""), ("title", .str title)]
      else #[("src", .str href), ("alt", .str "")]
    modTok i fun t => { t with attrs, children := if children.isEmpty then none else some children,
                               content := sliceStr src labelStart labelEnd }
  modify fun s => { s with pos, posMax := max }
  return true

/-- `ParserInline.parse`: tokenize `src` and run the post-processing chain. -/
partial def parseChars (src : Array Char) (refs : RefMap) (hasRefs : Bool) : Array Token :=
  let st : IState := { src, refs, hasRefs, posMax := src.size }
  let ((), st) := tokenize.run st
  postProcess st

end

end Inline

end Rich.MarkdownIt
