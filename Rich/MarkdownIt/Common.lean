import Std.Data.HashMap
import Rich.Data.HtmlEntities
import Rich.Data.MarkdownUnicode

/-!
# `Rich.MarkdownIt.Common`

Port of `markdown_it.common.utils` (and `common.entities`): character classes, `mdTrim`,
`normalizeReference`, `unescapeAll`, the HTML entity table and `isValidEntityCode`.

All "string positions" in the parser are code-point offsets into an `Array Char`, as in Python.
-/

namespace Rich.MarkdownIt

/-- `src[a:b]` (Python slice semantics: clamped, empty if `a ≥ b`). -/
def sliceStr (s : Array Char) (a b : Nat) : String := Id.run do
  let b := min b s.size
  let mut out := ""
  let mut i := a
  while i < b do
    out := out.push s[i]!
    i := i + 1
  return out

/-- Append `src[a:b]` to `acc`. -/
def appendSlice (acc : String) (s : Array Char) (a b : Nat) : String := Id.run do
  let b := min b s.size
  let mut out := acc
  let mut i := a
  while i < b do
    out := out.push s[i]!
    i := i + 1
  return out

/-- Decode a string into code points. -/
def toChars (s : String) : Array Char := s.foldl (fun a c => a.push c) (Array.mkEmpty s.utf8ByteSize)

/-- `isStrSpace`: tab or space. -/
@[inline] def isStrSpace (c : Char) : Bool := c == ' ' || c == '\t'

/-- `isStrSpace` on an optional character (`None` is not a space). -/
@[inline] def isStrSpaceO : Option Char → Bool
  | some c => isStrSpace c
  | none => false

/-- `isWhiteSpace`: Zs or `[\t\f\v\r\n]` (markdown-it's set). -/
def isWhiteSpace (c : Char) : Bool :=
  let o := c.toNat
  if 0x2000 ≤ o && o ≤ 0x200A then true
  else o == 0x09 || o == 0x0A || o == 0x0B || o == 0x0C || o == 0x0D || o == 0x20 || o == 0xA0 ||
    o == 0x1680 || o == 0x202F || o == 0x205F || o == 0x3000

/-- `isMdAsciiPunct`. -/
def isMdAsciiPunct (c : Char) : Bool :=
  let o := c.toNat
  (0x21 ≤ o && o ≤ 0x2F) || (0x3A ≤ o && o ≤ 0x40) || (0x5B ≤ o && o ≤ 0x60) ||
    (0x7B ≤ o && o ≤ 0x7E)

private def parseRanges (src : String) : Array (Nat × Nat) :=
  (src.splitOn ";").toArray.filterMap fun r =>
    match r.splitOn "," with
    | [a, b] => some (a.toNat!, b.toNat!)
    | _ => none

def punctRanges : Thunk (Array (Nat × Nat)) := Thunk.mk fun _ => parseRanges Rich.Data.punctRangesBlob

/-- `isPunctChar`: `unicodedata.category(ch)` starts with `P` or `S`. -/
def isPunctChar (c : Char) : Bool :=
  let cp := c.toNat
  if cp < 128 then isMdAsciiPunct c
  else Id.run do
    let rs := punctRanges.get
    let mut lo := 0
    let mut hi := rs.size
    while lo < hi do
      let mid := (lo + hi) / 2
      if rs[mid]!.1 ≤ cp then lo := mid + 1 else hi := mid
    if lo == 0 then return false
    let (a, b) := rs[lo - 1]!
    return a ≤ cp && cp ≤ b

/-- Characters stripped by `mdTrim` (`MD_TRIM_CHARS`). -/
def isMdTrimChar (c : Char) : Bool :=
  let o := c.toNat
  if o < 0x80 then o == 0x20 || (0x09 ≤ o && o ≤ 0x0D)
  else o == 0xA0 || o == 0x1680 || (0x2000 ≤ o && o ≤ 0x200A) || o == 0x2028 || o == 0x2029 ||
    o == 0x202F || o == 0x205F || o == 0x3000

/-- `mdTrim` on `s[a:b]`: the trimmed bounds. -/
def mdTrimBounds (s : Array Char) (a b : Nat) : Nat × Nat := Id.run do
  let mut a := a
  let mut b := min b s.size
  while a < b && isMdTrimChar s[a]! do a := a + 1
  while b > a && isMdTrimChar s[b - 1]! do b := b - 1
  return (a, b)

/-- `mdTrim(s[a:b])`. -/
def mdTrimSlice (s : Array Char) (a b : Nat) : String :=
  let (a, b) := mdTrimBounds s a b
  sliceStr s a b

/-- `mdTrim`: strip leading and trailing whitespace, using the CommonMark set. -/
def mdTrim (s : String) : String :=
  if s.isEmpty then s
  else if !(isMdTrimChar s.front || isMdTrimChar s.back) then s
  else
    let cs := toChars s
    mdTrimSlice cs 0 cs.size

/-! ### `normalizeReference` -/

def lowerUpperMap : Thunk (Std.HashMap Nat String) := Thunk.mk fun _ => Id.run do
  let mut m : Std.HashMap Nat String := {}
  for rec in Rich.Data.lowerUpperBlob.splitOn ";" do
    match rec.splitOn "=" with
    | [a, b] =>
      let s := (b.splitOn ",").foldl (fun acc x => acc.push (Char.ofNat x.toNat!)) ""
      m := m.insert a.toNat! s
    | _ => pure ()
  return m

/-- Append `c.lower().upper()` (Python) to `acc`. -/
def pushLowerUpper (acc : String) (c : Char) : String :=
  let o := c.toNat
  if o < 128 then
    if 'a' ≤ c && c ≤ 'z' then acc.push (Char.ofNat (o - 32)) else acc.push c
  else match lowerUpperMap.get[o]? with
    | some s => acc ++ s
    | none => acc.push c

/-- `normalizeReference`: trim, collapse whitespace runs to one space, then `.lower().upper()`. -/
def normalizeReference (s : String) : String := Id.run do
  let t := mdTrim s
  let mut out := ""
  let mut inWs := false
  for c in t.toList do
    if isMdTrimChar c then
      if !inWs then out := out.push ' '
      inWs := true
    else
      inWs := false
      out := pushLowerUpper out c
  return out

/-! ### Entities -/

def entities : Thunk (Std.HashMap String String) := Thunk.mk fun _ => Id.run do
  let mut m : Std.HashMap String String := {}
  for rec in Rich.Data.htmlEntitiesBlob.splitOn "\x1f" do
    match rec.splitOn "\t" with
    | [] => pure ()
    | name :: rest => m := m.insert name ("\t".intercalate rest)
  return m

/-- `isValidEntityCode`. -/
def isValidEntityCode (c : Nat) : Bool :=
  if c ≥ 0xD800 && c ≤ 0xDFFF then false
  else if c ≥ 0xFDD0 && c ≤ 0xFDEF then false
  else if c % 65536 == 0xFFFF || c % 65536 == 0xFFFE then false
  else if c ≤ 0x08 then false
  else if c == 0x0B then false
  else if c ≥ 0x0E && c ≤ 0x1F then false
  else if c ≥ 0x7F && c ≤ 0x9F then false
  else !(c > 0x10FFFF)

@[inline] def isAsciiAlpha (c : Char) : Bool := ('a' ≤ c && c ≤ 'z') || ('A' ≤ c && c ≤ 'Z')
@[inline] def isAsciiDigit (c : Char) : Bool := '0' ≤ c && c ≤ '9'
@[inline] def isAsciiAlnum (c : Char) : Bool := isAsciiAlpha c || isAsciiDigit c
@[inline] def isHexDigit (c : Char) : Bool :=
  isAsciiDigit c || ('a' ≤ c && c ≤ 'f') || ('A' ≤ c && c ≤ 'F')

def hexVal (c : Char) : Nat :=
  if isAsciiDigit c then c.toNat - 48
  else if 'a' ≤ c && c ≤ 'f' then c.toNat - 87
  else if 'A' ≤ c && c ≤ 'F' then c.toNat - 55
  else 0

/-- Parse `s[a:b]` as an integer in base 10 or 16 (the caller validated the digits). -/
def parseNat (s : Array Char) (a b : Nat) (base : Nat) : Nat := Id.run do
  let mut n := 0
  for i in [a:b] do
    n := n * base + hexVal s[i]!
  return n

/-- `replaceEntityPattern(match, name)` where `name = s[a:b]` (the text between `&` and `;`). -/
def replaceEntityPattern (s : Array Char) (a b : Nat) : String :=
  let name := sliceStr s a b
  match entities.get[name]? with
  | some v => v
  | none =>
    let n := b - a
    let code : Option Nat :=
      if n ≥ 2 && s[a]! == '#' && n - 1 ≤ 8 && (List.range (n - 1)).all (fun i => isAsciiDigit s[a + 1 + i]!) then
        some (parseNat s (a + 1) b 10)
      else if n ≥ 3 && s[a]! == '#' && (s[a + 1]! == 'x' || s[a + 1]! == 'X') && n - 2 ≤ 8 &&
          (List.range (n - 2)).all (fun i => isHexDigit s[a + 2 + i]!) then
        some (parseNat s (a + 2) b 16)
      else none
    match code with
    | some c => if isValidEntityCode c then (String.singleton (Char.ofNat c)) else "&" ++ name ++ ";"
    | none => "&" ++ name ++ ";"

/-- Is `c` one of the ASCII punctuation characters that may be backslash-escaped? -/
@[inline] def isEscapable (c : Char) : Bool := isMdAsciiPunct c

/-- If an entity-like `&name;` (`&([a-z#][a-z0-9]{1,31});`, case-insensitive) starts at `i`,
return the position of the `;`. -/
def entityLikeEnd? (s : Array Char) (i : Nat) (stop : Nat) : Option Nat := Id.run do
  if !(i + 1 < stop) then return none
  let c := s[i + 1]!
  if !(isAsciiAlpha c || c == '#') then return none
  let mut j := i + 2
  while j < stop && j - (i + 2) < 31 && isAsciiAlnum s[j]! do j := j + 1
  if j - (i + 2) < 1 then return none
  if j < stop && s[j]! == ';' then return some j
  return none

/-- `unescapeAll(s[a:b])`. -/
def unescapeAllSlice (s : Array Char) (a b : Nat) : String := Id.run do
  let b := min b s.size
  let mut out := ""
  let mut i := a
  while i < b do
    let c := s[i]!
    if c == '\\' && i + 1 < b && isEscapable s[i + 1]! then
      out := out.push s[i + 1]!
      i := i + 2
    else if c == '&' then
      match entityLikeEnd? s i b with
      | some j =>
        out := out ++ replaceEntityPattern s (i + 1) j
        i := j + 1
      | none =>
        out := out.push c
        i := i + 1
    else
      out := out.push c
      i := i + 1
  return out

/-- `unescapeAll`. -/
def unescapeAll (s : String) : String :=
  if !(s.contains '\\') && !(s.contains '&') then s
  else let cs := toChars s; unescapeAllSlice cs 0 cs.size

end Rich.MarkdownIt
