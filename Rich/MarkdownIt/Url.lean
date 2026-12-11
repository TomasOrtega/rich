import Rich.Util
import Rich.MarkdownIt.Common

/-!
# `Rich.MarkdownIt.Url`

Ports of `mdurl` 0.1.2 (`parse`, `format`, `encode`, `decode`), markdown-it-py's
`_punycode` (on top of CPython's `punycode` codec) and `common.normalize_url`
(`normalizeLink`, `normalizeLinkText`, `validateLink`).

Deviation: CPython's punycode decoder can produce lone surrogates (code points
U+D800–U+DFFF), which a Lean `String` cannot hold; such labels are treated as undecodable
(the hostname is left unchanged, as for any other decoding error).
-/

namespace Rich.MarkdownIt.Url

open Rich (isPySpace)

/-- `mdurl.URL`. -/
structure URL where
  protocol : Option String := none
  slashes : Bool := false
  auth : Option String := none
  port : Option String := none
  hostname : Option String := none
  hash : Option String := none
  search : Option String := none
  pathname : Option String := none
  deriving Inhabited, Repr

/-- Python `str.strip()` (whitespace per `str.isspace`). -/
def pyStrip (s : Array Char) : Array Char := Id.run do
  let mut a := 0
  let mut b := s.size
  while a < b && isPySpace s[a]! do a := a + 1
  while b > a && isPySpace s[b - 1]! do b := b - 1
  return s.extract a b

@[inline] private def ofChars (s : Array Char) : String := sliceStr s 0 s.size

/-- First index of `c` in `s` at or after `start`, or `none`. -/
def findChar? (s : Array Char) (c : Char) (start : Nat := 0) : Option Nat := Id.run do
  let mut i := start
  while i < s.size do
    if s[i]! == c then return some i
    i := i + 1
  return none

/-- Last index of `c` in `s[0:stop]`, or `none`. -/
def rfindChar? (s : Array Char) (c : Char) (stop : Nat) : Option Nat := Id.run do
  let mut i := min stop s.size
  while i > 0 do
    i := i - 1
    if s[i]! == c then return some i
  return none

private def isProtoChar (c : Char) : Bool :=
  -- `[a-z0-9.+-]` under `re.IGNORECASE` (Unicode): also U+0130, U+0131, U+017F, U+212A.
  isAsciiAlnum c || c == '.' || c == '+' || c == '-' || c == 'İ' || c == 'ı' ||
    c == 'ſ' || c == 'K'

private def asciiLower (s : String) : String := s.map fun c => if 'A' ≤ c && c ≤ 'Z' then Char.ofNat (c.toNat + 32) else c

private def isSlashedProtocol (p : String) : Bool :=
  p == "http" || p == "https" || p == "ftp" || p == "gopher" || p == "file" ||
    p == "http:" || p == "https:" || p == "ftp:" || p == "gopher:" || p == "file:"

private def isHostlessProtocol (p : String) : Bool := p == "javascript" || p == "javascript:"

private def isNonHostChar (c : Char) : Bool :=
  c == '%' || c == '/' || c == '?' || c == ';' || c == '#' || c == '\'' || c == '{' || c == '}' ||
    c == '|' || c == '\\' || c == '^' || c == '`' || c == '<' || c == '>' || c == '"' || c == ' ' ||
    c == '\r' || c == '\n' || c == '\t'

private def isHostnamePartChar (c : Char) : Bool := c == '+' || isAsciiAlnum c || c == '_' || c == '-'

/-- `HOSTNAME_PART_PATTERN.search(part)`: `^[+a-z0-9A-Z_-]{0,63}$`. -/
private def hostnamePartOk (part : Array Char) : Bool :=
  part.size ≤ 63 && part.all isHostnamePartChar

private def splitOnChar (s : Array Char) (c : Char) : Array (Array Char) := Id.run do
  let mut out : Array (Array Char) := #[]
  let mut cur : Array Char := #[]
  for x in s do
    if x == c then
      out := out.push cur
      cur := #[]
    else cur := cur.push x
  return out.push cur

private def joinDot (parts : List (Array Char)) : Array Char :=
  match parts with
  | [] => #[]
  | p :: ps => ps.foldl (fun acc q => (acc.push '.') ++ q) p

/-- `mdurl.parse(url, slashes_denote_host=True)`. -/
def parse (url : String) : URL := Id.run do
  let mut u : URL := {}
  let mut rest := pyStrip (toChars url)
  -- slashes_denote_host is always true here: the simple-path fast path is skipped.
  let mut proto := ""
  let mut lowerProto := ""
  -- PROTOCOL_PATTERN = ^([a-z0-9.+-]+:)  (IGNORECASE)
  let mut k := 0
  while k < rest.size && isProtoChar rest[k]! do k := k + 1
  if k > 0 && k < rest.size && rest[k]! == ':' then
    proto := sliceStr rest 0 (k + 1)
    lowerProto := asciiLower proto
    u := { u with protocol := some proto }
    rest := rest.extract (k + 1) rest.size
  -- `if slashes_denote_host or ...` is always true
  let slashes := rest.size ≥ 2 && rest[0]! == '/' && rest[1]! == '/'
  if slashes && !(proto != "" && isHostlessProtocol proto) then
    rest := rest.extract 2 rest.size
    u := { u with slashes := true }
  if !isHostlessProtocol proto && (slashes || (proto != "" && !isSlashedProtocol proto)) then
    -- host_end: first of '/', '?', '#'
    let mut hostEnd : Option Nat := none
    for i in [0:rest.size] do
      let c := rest[i]!
      if c == '/' || c == '?' || c == '#' then
        hostEnd := some i
        break
    let atSign := match hostEnd with
      | none => rfindChar? rest '@' rest.size
      | some he => rfindChar? rest '@' (he + 1)
    if let some at_ := atSign then
      u := { u with auth := some (sliceStr rest 0 at_) }
      rest := rest.extract (at_ + 1) rest.size
    let mut he := rest.size
    for i in [0:rest.size] do
      if isNonHostChar rest[i]! then
        he := i
        break
    if he > 0 && rest[he - 1]! == ':' then he := he - 1
    let mut host := rest.extract 0 he
    rest := rest.extract he rest.size
    -- parse_host
    -- PORT_PATTERN = :[0-9]*$  (search)
    match rfindChar? host ':' host.size with
    | some p =>
      let mut allDigits := true
      for i in [p + 1:host.size] do
        if !isAsciiDigit host[i]! then allDigits := false
      if allDigits then
        let port := sliceStr host p host.size
        if port != ":" then u := { u with port := some (sliceStr host (p + 1) host.size) }
        host := host.extract 0 p
    | none => pure ()
    if host.size > 0 then u := { u with hostname := some (ofChars host) }
    let mut hostname : Array Char := toChars (u.hostname.getD "")
    let ipv6 := hostname.size ≥ 1 && hostname[0]! == '[' && hostname[hostname.size - 1]! == ']'
    if !ipv6 then
      let hostparts := splitOnChar hostname '.'
      let l := hostparts.size
      let mut i := 0
      while i < l do
        let part := hostparts[i]!
        if part.isEmpty then
          i := i + 1
          continue
        if !hostnamePartOk part then
          let newpart := part.map fun c => if c.toNat > 127 then 'x' else c
          if !hostnamePartOk newpart then
            let mut validParts := (hostparts.extract 0 i).toList
            let mut notHost := (hostparts.extract (i + 1) l).toList
            -- HOSTNAME_PART_START = ^([+a-z0-9A-Z_-]{0,63})(.*)$
            let mut j := 0
            while j < part.size && j < 63 && isHostnamePartChar part[j]! do j := j + 1
            validParts := validParts ++ [part.extract 0 j]
            notHost := part.extract j part.size :: notHost
            rest := joinDot notHost ++ rest
            hostname := joinDot validParts
            break
        i := i + 1
    if hostname.size > 255 then hostname := #[]
    if ipv6 then hostname := hostname.extract 1 (hostname.size - 1)
    u := { u with hostname := some (ofChars hostname) }
  if let some h := findChar? rest '#' then
    u := { u with hash := some (sliceStr rest h rest.size) }
    rest := rest.extract 0 h
  if let some q := findChar? rest '?' then
    u := { u with search := some (sliceStr rest q rest.size) }
    rest := rest.extract 0 q
  if rest.size > 0 then u := { u with pathname := some (ofChars rest) }
  if isSlashedProtocol lowerProto && (u.hostname.getD "") != "" && (u.pathname.getD "") == "" then
    u := { u with pathname := some "" }
  return u

/-- `mdurl.format`. -/
def format (u : URL) : String := Id.run do
  let mut r := u.protocol.getD ""
  if u.slashes then r := r ++ "//"
  if let some a := u.auth then if a != "" then r := r ++ a ++ "@"
  let h := u.hostname.getD ""
  if h != "" && h.contains ':' then r := r ++ "[" ++ h ++ "]"
  else r := r ++ h
  if let some p := u.port then if p != "" then r := r ++ ":" ++ p
  r := r ++ u.pathname.getD "" ++ u.search.getD "" ++ u.hash.getD ""
  return r

private def hexUpper (n : Nat) : Char :=
  if n < 10 then Char.ofNat (48 + n) else Char.ofNat (55 + n)

private def pushPct (acc : String) (b : Nat) : String :=
  ((acc.push '%').push (hexUpper (b / 16))).push (hexUpper (b % 16))

/-- UTF-8 bytes of a character. -/
def utf8Bytes (c : Char) : Array Nat :=
  let n := c.toNat
  if n < 0x80 then #[n]
  else if n < 0x800 then #[0xC0 + n / 64, 0x80 + n % 64]
  else if n < 0x10000 then #[0xE0 + n / 4096, 0x80 + (n / 64) % 64, 0x80 + n % 64]
  else #[0xF0 + n / 262144, 0x80 + (n / 4096) % 64, 0x80 + (n / 64) % 64, 0x80 + n % 64]

def ENCODE_DEFAULT_CHARS : String := ";/?:@&=+$,-_.!~*'()#"

/-- `mdurl.encode(string, exclude)` (with `keep_escaped=True`). -/
def encode (s : String) (exclude : String := ENCODE_DEFAULT_CHARS) : String := Id.run do
  let cs := toChars s
  let l := cs.size
  let mut out := ""
  let mut i := 0
  while i < l do
    let c := cs[i]!
    let code := c.toNat
    if code == 0x25 && i + 2 < l && isHexDigit cs[i + 1]! && isHexDigit cs[i + 2]! then
      out := ((out.push c).push cs[i + 1]!).push cs[i + 2]!
      i := i + 3
      continue
    if code < 128 then
      if isAsciiAlnum c || exclude.contains c then out := out.push c
      else out := pushPct out code
      i := i + 1
      continue
    for b in utf8Bytes c do out := pushPct out b
    i := i + 1
  return out

def DECODE_DEFAULT_CHARS : String := ";/?:@&=+$,#"

/-- Strict UTF-8 validity of a 2–4 byte sequence (Python's `bytes.decode()` succeeding). -/
private def validUtf8 (bs : Array Nat) : Bool :=
  match bs with
  | #[b1, _] => b1 ≥ 0xC2 && b1 ≤ 0xDF
  | #[b1, b2, _] =>
    if b1 == 0xE0 then b2 ≥ 0xA0
    else if b1 == 0xED then b2 ≤ 0x9F
    else b1 ≥ 0xE1 && b1 ≤ 0xEF
  | #[b1, b2, _, _] =>
    if b1 == 0xF0 then b2 ≥ 0x90
    else if b1 == 0xF4 then b2 ≤ 0x8F
    else b1 ≥ 0xF1 && b1 ≤ 0xF3
  | _ => false

private def decodeUtf8 (bs : Array Nat) : Char :=
  match bs with
  | #[b1, b2] => Char.ofNat ((b1 % 32) * 64 + b2 % 64)
  | #[b1, b2, b3] => Char.ofNat ((b1 % 16) * 4096 + (b2 % 64) * 64 + b3 % 64)
  | #[b1, b2, b3, b4] => Char.ofNat ((b1 % 8) * 262144 + (b2 % 64) * 4096 + (b3 % 64) * 64 + b4 % 64)
  | _ => '�'

/-- Decode one maximal run of `%XX` triplets, `cs[a:b]` (`repl_func_with_cache`). -/
private def decodeRun (cs : Array Char) (a b : Nat) (exclude : String) (acc : String) : String := Id.run do
  let mut out := acc
  let l := b - a
  let byteAt := fun (k : Nat) => hexVal cs[a + k + 1]! * 16 + hexVal cs[a + k + 2]!
  let mut i := 0
  while i < l do
    let b1 := byteAt i
    if b1 < 0x80 then
      let ch := Char.ofNat b1
      if exclude.contains ch then out := pushPct out b1 else out := out.push ch
      i := i + 3
      continue
    if b1 % 0x100 / 0x20 == 0x6 && i + 3 < l then
      let b2 := byteAt (i + 3)
      if b2 / 0x40 == 2 then
        let bs := #[b1, b2]
        if validUtf8 bs then out := out.push (decodeUtf8 bs) else out := out ++ "��"
        i := i + 6
        continue
    if b1 / 0x10 == 0xE && i + 6 < l then
      let b2 := byteAt (i + 3)
      let b3 := byteAt (i + 6)
      if b2 / 0x40 == 2 && b3 / 0x40 == 2 then
        let bs := #[b1, b2, b3]
        if validUtf8 bs then out := out.push (decodeUtf8 bs) else out := out ++ "���"
        i := i + 9
        continue
    if b1 / 0x8 == 0x1E && i + 9 < l then
      let b2 := byteAt (i + 3)
      let b3 := byteAt (i + 6)
      let b4 := byteAt (i + 9)
      if b2 / 0x40 == 2 && b3 / 0x40 == 2 && b4 / 0x40 == 2 then
        let bs := #[b1, b2, b3, b4]
        if validUtf8 bs then out := out.push (decodeUtf8 bs) else out := out ++ "����"
        i := i + 12
        continue
    out := out.push '�'
    i := i + 3
  return out

/-- `mdurl.decode(string, exclude)`. -/
def decode (s : String) (exclude : String := DECODE_DEFAULT_CHARS) : String := Id.run do
  let cs := toChars s
  let n := cs.size
  let mut out := ""
  let mut i := 0
  while i < n do
    if cs[i]! == '%' && i + 2 < n + 0 && isHexDigit cs[i + 1]! && isHexDigit cs[i + 2]! then
      let mut j := i
      while j + 2 < n && cs[j]! == '%' && isHexDigit cs[j + 1]! && isHexDigit cs[j + 2]! do j := j + 3
      out := decodeRun cs i j exclude out
      i := j
    else
      out := out.push cs[i]!
      i := i + 1
  return out

/-! ### Punycode (CPython's `encodings.punycode`) -/

private def pT (j bias : Int) : Int :=
  let res := 36 * (j + 1) - bias
  if res < 1 then 1 else if res > 26 then 26 else res

private def adapt (delta : Int) (first : Bool) (numchars : Int) : Int := Id.run do
  let mut delta := if first then delta / 700 else delta / 2
  delta := delta + delta / numchars
  let mut divisions : Int := 0
  while delta > 455 do
    delta := delta / 35
    divisions := divisions + 36
  return divisions + (36 * delta / (delta + 38))

private def punyDigit (n : Int) : Char :=
  let n := n.toNat
  if n < 26 then Char.ofNat (97 + n) else Char.ofNat (48 + n - 26)

/-- `codecs.encode(s, "punycode").decode()`. -/
def punycodeEncode (s : Array Char) : String := Id.run do
  let mut base := ""
  let mut extended : Array Char := #[]
  for c in s do
    if c.toNat < 128 then base := base.push c
    else if !extended.contains c then extended := extended.push c
  extended := extended.qsort (· < ·)
  -- insertion_unsort
  let mut deltas : Array Int := #[]
  let mut oldchar : Int := 0x80
  let mut oldindex : Int := -1
  for c in extended do
    let char : Int := c.toNat
    let curlen : Int := (s.filter (fun x => (x.toNat : Int) < char)).size
    let mut delta : Int := (curlen + 1) * (char - oldchar)
    let mut index : Int := -1
    let mut pos : Int := -1
    repeat
      -- selective_find
      let mut found := false
      repeat
        pos := pos + 1
        if pos == s.size then
          break
        let x := s[pos.toNat]!
        if x == c then
          index := index + 1
          found := true
          break
        else if x < c then index := index + 1
      if !found then break
      delta := delta + index - oldindex
      deltas := deltas.push (delta - 1)
      oldindex := index
      delta := 0
    oldchar := char
  -- generate_integers
  let mut ext := ""
  let mut bias : Int := 72
  let baselen : Int := base.length
  let mut points : Nat := 0
  for delta in deltas do
    let mut n := delta
    let mut j : Int := 0
    repeat
      let t := pT j bias
      if n < t then
        ext := ext.push (punyDigit n)
        break
      ext := ext.push (punyDigit (t + (n - t) % (36 - t)))
      n := (n - t) / (36 - t)
      j := j + 1
    bias := adapt delta (points == 0) (baselen + points + 1)
    points := points + 1
  if base != "" then return base ++ "-" ++ ext
  return ext

/-- `codecs.decode(s, "punycode")` with `errors="strict"`; `none` on error. `s` must be ASCII. -/
def punycodeDecode (text : Array Char) : Option String := Id.run do
  let upper := fun (c : Char) => if 'a' ≤ c && c ≤ 'z' then Char.ofNat (c.toNat - 32) else c
  let (base0, extended) := match rfindChar? text '-' text.size with
    | none => ((#[] : Array Char), text.map upper)
    | some p => (text.extract 0 p, (text.extract (p + 1) text.size).map upper)
  let mut base := base0
  let mut char : Int := 0x80
  let mut pos : Int := -1
  let mut bias : Int := 72
  let mut extpos := 0
  while extpos < extended.size do
    -- decode_generalized_number
    let mut result : Int := 0
    let mut w : Int := 1
    let mut j : Int := 0
    let mut p := extpos
    let mut done := false
    while !done do
      if p ≥ extended.size then return none
      let ch := extended[p]!
      p := p + 1
      let digit : Int :=
        if 'A' ≤ ch && ch ≤ 'Z' then (ch.toNat - 0x41 : Nat)
        else if '0' ≤ ch && ch ≤ '9' then (ch.toNat - 22 : Nat)
        else -1
      if digit < 0 then return none
      let t := pT j bias
      result := result + digit * w
      if digit < t then done := true
      else
        w := w * (36 - t)
        j := j + 1
    let delta := result
    pos := pos + delta + 1
    let blen : Int := base.size + 1
    char := char + pos / blen
    if char > 0x10FFFF then return none
    if 0xD800 ≤ char && char ≤ 0xDFFF then return none  -- lone surrogate: see module doc
    pos := pos % blen
    let pn := pos.toNat
    base := (base.extract 0 pn).push (Char.ofNat char.toNat) ++ base.extract pn base.size
    bias := adapt delta (extpos == 0) base.size
    extpos := p
  return some (ofChars base)

private def isSeparator (c : Char) : Bool :=
  c == '.' || c == '。' || c == '．' || c == '｡'

/-- `_punycode.map_domain`; `fn` may fail (`none`), which fails the whole mapping. -/
private def mapDomain (s : String) (fn : Array Char → Option String) : Option String := do
  let cs := toChars s
  let parts := splitOnChar cs '@'
  let mut result := ""
  let mut str := cs
  if parts.size > 1 then
    result := ofChars parts[0]! ++ "@"
    str := parts[1]!
  -- REGEX_SEPARATORS.split
  let mut labels : Array (Array Char) := #[]
  let mut cur : Array Char := #[]
  for c in str do
    if isSeparator c then
      labels := labels.push cur
      cur := #[]
    else cur := cur.push c
  labels := labels.push cur
  let mut enc : Array String := #[]
  for l in labels do
    enc := enc.push (← fn l)
  return result ++ ".".intercalate enc.toList

/-- `_punycode.to_ascii`. -/
def toAscii (s : String) : String :=
  (mapDomain s fun l =>
    if l.any (fun c => c.toNat > 0x7E) then some ("xn--" ++ punycodeEncode l) else some (ofChars l)).getD s

/-- `_punycode.to_unicode` (errors leave the input unchanged, as `suppress(Exception)` does). -/
def toUnicode (s : String) : String :=
  (mapDomain s fun l =>
    if l.size ≥ 4 && l[0]! == 'x' && l[1]! == 'n' && l[2]! == '-' && l[3]! == '-' then do
      -- `obj[4:].lower()` must be ASCII for the codec
      let mut low : Array Char := #[]
      for c in l.extract 4 l.size do
        if c.toNat < 128 then
          low := low.push (if 'A' ≤ c && c ≤ 'Z' then Char.ofNat (c.toNat + 32) else c)
        else if c == 'K' then low := low.push 'k'
        else none
      punycodeDecode low
    else some (ofChars l)).getD s

private def isRecodeProtocol (p : String) : Bool := p == "http:" || p == "https:" || p == "mailto:"

/-- `normalizeLink`. -/
def normalizeLink (url : String) : String := Id.run do
  let mut parsed := parse url
  if let some h := parsed.hostname then
    if h != "" && (parsed.protocol.isNone || parsed.protocol == some "" ||
        isRecodeProtocol (parsed.protocol.getD "")) then
      parsed := { parsed with hostname := some (toAscii h) }
  let h := parsed.hostname.getD ""
  if h == "" || !h.contains ':' then return encode (format parsed)
  let enc := fun (o : Option String) => o.map fun s => if s == "" then s else encode s
  return format { parsed with
    protocol := enc parsed.protocol, auth := enc parsed.auth,
    hostname := some (encode h), pathname := enc parsed.pathname,
    search := enc parsed.search, hash := enc parsed.hash }

/-- `normalizeLinkText`. -/
def normalizeLinkText (url : String) : String := Id.run do
  let mut parsed := parse url
  if let some h := parsed.hostname then
    if h != "" && (parsed.protocol.isNone || parsed.protocol == some "" ||
        isRecodeProtocol (parsed.protocol.getD "")) then
      parsed := { parsed with hostname := some (toUnicode h) }
  return decode (format parsed) (DECODE_DEFAULT_CHARS ++ "%")

/-- `validateLink`. -/
def validateLink (url : String) : Bool :=
  let cs := pyStrip (toChars url)
  let low := cs.map fun c => if 'A' ≤ c && c ≤ 'Z' then Char.ofNat (c.toNat + 32) else c
  let s := sliceStr low 0 low.size
  let bad := s.startsWith "vbscript:" || s.startsWith "javascript:" || s.startsWith "file:" ||
    s.startsWith "data:"
  if bad then
    s.startsWith "data:image/gif;" || s.startsWith "data:image/png;" ||
      s.startsWith "data:image/jpeg;" || s.startsWith "data:image/webp;"
  else true

end Rich.MarkdownIt.Url
