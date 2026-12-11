import Rich.MarkdownIt.Common

/-!
# `Rich.MarkdownIt.Helpers`

`parseLinkDestination` and `parseLinkTitle` from `markdown_it.helpers`
(`parseLinkLabel` needs the inline parser and lives in `Rich.MarkdownIt.Inline`).
-/

namespace Rich.MarkdownIt

structure DestResult where
  ok : Bool := false
  pos : Nat := 0
  str : String := ""
  deriving Inhabited

/-- `parseLinkDestination(string, pos, maximum)`. -/
def parseLinkDestination (s : Array Char) (pos0 maximum : Nat) : DestResult := Id.run do
  let start := pos0
  let mut pos := pos0
  if s[pos]? == some '<' then
    pos := pos + 1
    while pos < maximum do
      let code := s[pos]?
      if code == some '\n' then return {}
      if code == some '<' then return {}
      if code == some '>' then
        return { ok := true, pos := pos + 1, str := unescapeAllSlice s (start + 1) pos }
      if code == some '\\' && pos + 1 < maximum then
        pos := pos + 2
        continue
      pos := pos + 1
    return {}
  let mut level : Nat := 0
  while pos < maximum do
    match s[pos]? with
    | none => break
    | some c =>
      if c == ' ' then break
      if c.toNat < 0x20 || c.toNat == 0x7F then break
      if c == '\\' && pos + 1 < maximum then
        if s[pos + 1]? == some ' ' then break
        pos := pos + 2
        continue
      if c == '(' then
        level := level + 1
        if level > 32 then return {}
      if c == ')' then
        if level == 0 then break
        level := level - 1
      pos := pos + 1
  if start == pos then return {}
  if level != 0 then return {}
  return { ok := true, pos, str := unescapeAllSlice s start pos }

structure TitleState where
  ok : Bool := false
  canContinue : Bool := false
  pos : Nat := 0
  str : String := ""
  marker : Char := '\x00'
  deriving Inhabited

/-- `parseLinkTitle(string, start, maximum, prev_state)`. -/
def parseLinkTitle (s : Array Char) (start0 maximum : Nat) (prev : Option TitleState := none) :
    TitleState := Id.run do
  let mut pos := start0
  let mut start := start0
  let mut st : TitleState := {}
  match prev with
  | some p =>
    st := { st with str := p.str, marker := p.marker }
  | none =>
    if pos ≥ maximum then return st
    let marker := s[pos]!
    if marker != '"' && marker != '\'' && marker != '(' then return st
    start := start + 1
    pos := pos + 1
    st := { st with marker := if marker == '(' then ')' else marker }
  while pos < maximum do
    let code := s[pos]!
    if code == st.marker then
      return { st with pos := pos + 1, str := st.str ++ unescapeAllSlice s start pos, ok := true }
    else if code == '(' && st.marker == ')' then
      return st
    else if code == '\\' && pos + 1 < maximum then
      pos := pos + 1
    pos := pos + 1
  return { st with canContinue := true, str := st.str ++ unescapeAllSlice s start pos }

end Rich.MarkdownIt
