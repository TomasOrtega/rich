import Rich.Repr
import Rich.PyNumber
import Rich.Console

/-!
# JSON (rich `json.py`)

`JSON` renders JSON text pretty-printed and highlighted, exactly as rich's `JSON` class does:
the input is parsed with `json.loads` semantics and re-serialized with `json.dumps(indent=…)`
semantics, then highlighted with `JSONHighlighter`.

```lean
def main : IO Unit := do
  let console ← Console.new
  console.print (JSON.new! "{\"name\": \"rich\", \"tags\": [1, 2.5, null]}")
  console.printJson (data := some (toPretty [("a", 1), ("b", 2)]))   -- a list of 2-tuples
```

`Rich.Json.loads` and `Rich.Json.dumps` are the underlying parser and serializer, working on
`PyValue` (see `Rich.Repr`):

* `loads` follows CPython's `json` module: object key order is kept and a duplicate key keeps
  its first position with the last value; integers are arbitrary precision; numbers with a
  fraction or exponent become the nearest double; `NaN`, `Infinity` and `-Infinity` are
  accepted. Error messages have CPython's form (`Expecting value: line 1 column 1 (char 0)`).
* `dumps` matches `json.dumps(obj, indent=…, ensure_ascii=…, sort_keys=…, skipkeys=…,
  allow_nan=…, default=…)` byte for byte: floats via `repr`, `\uXXXX` escapes (surrogate pairs
  above U+FFFF) with `ensure_ascii`, `", "`/`": "` separators (`","` with an indent), `[]`/`{}`
  for empty containers. Lists, tuples and namedtuples serialize as arrays; dicts (and the
  dict-like `PyValue.mapping` containers) as objects; anything else goes through `default` or
  fails with CPython's `TypeError` message.

Differences from Python: a JSON string containing an unpaired surrogate escape (`"\ud800"`) is
decoded with U+FFFD in its place, since Lean strings cannot hold surrogates. `check_circular`
is accepted for API compatibility; Lean values cannot be cyclic, but a `default` function that
keeps returning unserializable values is cut off with `Circular reference detected`.
-/

namespace Rich

/-- JSON indentation (Python `indent: None | int | str`). -/
inductive JsonIndent where
  /-- Compact output on one line (`indent=None`). -/
  | none
  /-- Indent with `n` spaces per level (`indent=n`). -/
  | spaces (n : Nat)
  /-- Indent with a string per level (`indent="\t"`). -/
  | str (s : String)
  deriving Inhabited, BEq, Repr

instance : OfNat JsonIndent n := ⟨.spaces n⟩
instance : Coe String JsonIndent := ⟨.str⟩

namespace Json

/-! ## Parsing (`json.loads`) -/

private structure P where
  s : String
  b : ByteArray

/-- CPython's `JSONDecodeError` message: `msg: line L column C (char N)`, with positions in
characters. -/
private def errAt (p : P) (msg : String) (bytePos : Nat) : String := Id.run do
  let bytePos := min bytePos p.b.size
  let mut line := 1
  let mut chars := 0
  let mut lastNl : Option Nat := none
  for i in [0:bytePos] do
    let c := p.b[i]!
    if c &&& 0xC0 != 0x80 then
      if c == 10 then
        line := line + 1
        lastNl := some chars
      chars := chars + 1
  let col := match lastNl with
    | some n => chars - n
    | none => chars + 1
  return s!"{msg}: line {line} column {col} (char {chars})"

@[inline] private def byteAt (p : P) (i : Nat) : UInt8 := if h : i < p.b.size then p.b[i] else 0

private def skipWs (p : P) (i : Nat) : Nat := Id.run do
  let mut i := i
  while i < p.b.size do
    let c := p.b[i]!
    if c == 32 || c == 9 || c == 10 || c == 13 then i := i + 1 else break
  return i

private def hexVal (c : UInt8) : Option Nat :=
  if 48 ≤ c && c ≤ 57 then some (c - 48).toNat
  else if 97 ≤ c && c ≤ 102 then some (c - 87).toNat
  else if 65 ≤ c && c ≤ 70 then some (c - 55).toNat
  else none

private def hex4 (p : P) (i : Nat) : Option Nat := do
  if i + 4 > p.b.size then none
  let a ← hexVal p.b[i]!
  let b ← hexVal p.b[i+1]!
  let c ← hexVal p.b[i+2]!
  let d ← hexVal p.b[i+3]!
  return ((a * 16 + b) * 16 + c) * 16 + d

/-- Scan a string whose opening quote is at `begin`; returns the string and the index after the
closing quote (CPython `scanstring`, strict). -/
private def scanString (p : P) (begin : Nat) : Except String (String × Nat) := do
  let n := p.b.size
  let mut out := ""
  let mut i := begin + 1
  let mut chunk := i
  while true do
    -- fast scan for the end of a run of ordinary characters
    while i < n do
      let c := p.b[i]!
      if c == 34 || c == 92 || c < 32 then break
      i := i + 1
    if i ≥ n then throw (errAt p "Unterminated string starting at" begin)
    if i > chunk then out := out ++ String.Pos.Raw.extract p.s ⟨chunk⟩ ⟨i⟩
    let c := p.b[i]!
    if c == 34 then return (out, i + 1)
    if c != 92 then throw (errAt p "Invalid control character at" i)
    -- escape
    if i + 1 ≥ n then throw (errAt p "Unterminated string starting at" begin)
    let e := p.b[i+1]!
    if e != 117 then
      let ch ← match e with
        | 34 => pure '"' | 92 => pure '\\' | 47 => pure '/' | 98 => pure '\x08'
        | 102 => pure '\x0c' | 110 => pure '\n' | 114 => pure '\r' | 116 => pure '\t'
        | _ => throw (errAt p "Invalid \\escape" i)
      out := out.push ch
      i := i + 2
    else
      let some u := hex4 p (i + 2) | throw (errAt p "Invalid \\uXXXX escape" (i + 1))
      i := i + 6
      let mut cp := u
      if 0xD800 ≤ u && u ≤ 0xDBFF && i + 1 < n && p.b[i]! == 92 && p.b[i+1]! == 117 then
        let some u2 := hex4 p (i + 2) | throw (errAt p "Invalid \\uXXXX escape" (i + 1))
        if 0xDC00 ≤ u2 && u2 ≤ 0xDFFF then
          cp := 0x10000 + ((u - 0xD800) <<< 10) + (u2 - 0xDC00)
          i := i + 6
      if 0xD800 ≤ cp && cp ≤ 0xDFFF then cp := 0xFFFD
      out := out.push (Char.ofNat cp)
    chunk := i
  throw "unreachable"

/-- Match a JSON number at `i` (CPython `_match_number_unicode`). -/
private def scanNumber (p : P) (i : Nat) : Except String (PyValue × Nat) := do
  let start := i
  let mut i := i
  let isDigit (c : UInt8) : Bool := 48 ≤ c && c ≤ 57
  let neg := byteAt p i == 45
  if neg then
    i := i + 1
    if i ≥ p.b.size then throw (errAt p "Expecting value" start)
  let c := byteAt p i
  if 49 ≤ c && c ≤ 57 then
    i := i + 1
    while i < p.b.size && isDigit p.b[i]! do i := i + 1
  else if c == 48 then i := i + 1
  else throw (errAt p "Expecting value" start)
  let intEnd := i
  let mut fracStart := i
  let mut fracEnd := i
  let mut isFloat := false
  if byteAt p i == 46 && isDigit (byteAt p (i + 1)) then
    isFloat := true
    fracStart := i + 1
    i := i + 2
    while i < p.b.size && isDigit p.b[i]! do i := i + 1
    fracEnd := i
  let mut exp : Int := 0
  let c := byteAt p i
  if i < p.b.size && (c == 101 || c == 69) then
    let eStart := i
    let mut j := i + 1
    let eneg := byteAt p j == 45
    if byteAt p j == 45 || byteAt p j == 43 then j := j + 1
    let dStart := j
    while j < p.b.size && isDigit p.b[j]! do j := j + 1
    if j > dStart then
      isFloat := true
      let v := (String.Pos.Raw.extract p.s ⟨dStart⟩ ⟨j⟩).toNat!
      exp := if eneg then -(v : Int) else v
      i := j
    else i := eStart
  let intDigits := String.Pos.Raw.extract p.s ⟨if neg then start + 1 else start⟩ ⟨intEnd⟩
  if isFloat then
    let fracDigits := String.Pos.Raw.extract p.s ⟨fracStart⟩ ⟨fracEnd⟩
    let digits := (intDigits ++ fracDigits).toNat!
    return (.float (PyNumber.decimalToFloat neg digits (exp - fracDigits.length)), i)
  else
    if intDigits.length > 4300 then
      throw s!"Exceeds the limit (4300 digits) for integer string conversion: value has {intDigits.length} digits; use sys.set_int_max_str_digits() to increase the limit"
    let v := intDigits.toNat!
    return (.int (if neg then -(v : Int) else v), i)

private def startsWithAt (p : P) (i : Nat) (lit : String) : Bool := Id.run do
  let lb := lit.toUTF8
  if i + lb.size > p.b.size then return false
  for k in [0:lb.size] do
    if p.b[i + k]! != lb[k]! then return false
  return true

/-- Insert into an object, keeping the first position of a duplicate key with the last value. -/
private def objInsert (items : Array (PyValue × PyValue)) (index : Std.HashMap String Nat)
    (k : String) (v : PyValue) : Array (PyValue × PyValue) × Std.HashMap String Nat :=
  if items.size < 8 then
    match items.findIdx? (fun (k', _) => match k' with | .str s => s == k | _ => false) with
    | some j => (items.set! j (.str k, v), index)
    | none =>
      let items := items.push (.str k, v)
      if items.size == 8 then
        (items, (items.mapIdx fun j (k', _) => (j, k')).foldl (init := {}) fun m (j, k') =>
          match k' with | .str s => m.insert s j | _ => m)
      else (items, index)
  else
    match index.get? k with
    | some j => (items.set! j (.str k, v), index)
    | none => (items.push (.str k, v), index.insert k items.size)

/-- Scan one JSON value at `i` (CPython `scan_once`). -/
private partial def scanOnce (p : P) (i : Nat) : Except String (PyValue × Nat) := do
  if i ≥ p.b.size then throw (errAt p "Expecting value" i)
  let c := p.b[i]!
  match c with
  | 34 =>
    let (s, j) ← scanString p i
    return (.str s, j)
  | 123 =>
    -- object
    let mut j := skipWs p (i + 1)
    let mut items : Array (PyValue × PyValue) := #[]
    let mut index : Std.HashMap String Nat := {}
    if byteAt p j != 125 then
      while true do
        if byteAt p j != 34 || j ≥ p.b.size then
          throw (errAt p "Expecting property name enclosed in double quotes" j)
        let (k, j') ← scanString p j
        j := skipWs p j'
        if byteAt p j != 58 || j ≥ p.b.size then throw (errAt p "Expecting ':' delimiter" j)
        j := skipWs p (j + 1)
        let (v, j') ← scanOnce p j
        (items, index) := objInsert items index k v
        j := skipWs p j'
        if j < p.b.size && p.b[j]! == 125 then break
        if byteAt p j != 44 || j ≥ p.b.size then throw (errAt p "Expecting ',' delimiter" j)
        let comma := j
        j := skipWs p (j + 1)
        if j < p.b.size && p.b[j]! == 125 then
          throw (errAt p "Illegal trailing comma before end of object" comma)
    return (.dict items, j + 1)
  | 91 =>
    -- array
    let mut j := skipWs p (i + 1)
    let mut items : Array PyValue := #[]
    if byteAt p j != 93 || j ≥ p.b.size then
      while true do
        let (v, j') ← scanOnce p j
        items := items.push v
        j := skipWs p j'
        if j < p.b.size && p.b[j]! == 93 then break
        if byteAt p j != 44 || j ≥ p.b.size then throw (errAt p "Expecting ',' delimiter" j)
        let comma := j
        j := skipWs p (j + 1)
        if j < p.b.size && p.b[j]! == 93 then
          throw (errAt p "Illegal trailing comma before end of array" comma)
    return (.list items, j + 1)
  | 110 => if startsWithAt p i "null" then return (.none, i + 4) else throw (errAt p "Expecting value" i)
  | 116 => if startsWithAt p i "true" then return (.bool true, i + 4) else throw (errAt p "Expecting value" i)
  | 102 => if startsWithAt p i "false" then return (.bool false, i + 5) else throw (errAt p "Expecting value" i)
  | 78 => if startsWithAt p i "NaN" then return (.float PyNumber.nan, i + 3) else throw (errAt p "Expecting value" i)
  | 73 => if startsWithAt p i "Infinity" then return (.float PyNumber.inf, i + 8) else throw (errAt p "Expecting value" i)
  | 45 =>
    if startsWithAt p i "-Infinity" then return (.float (-PyNumber.inf), i + 9)
    else scanNumber p i
  | _ => scanNumber p i

/-- Parse JSON text with Python `json.loads` semantics. -/
def loads (s : String) : Except String PyValue := do
  let p : P := ⟨s, s.toUTF8⟩
  if s.startsWith "﻿" then throw (errAt p "Unexpected UTF-8 BOM (decode using utf-8-sig)" 0)
  let i := skipWs p 0
  let (v, j) ← scanOnce p i
  let j := skipWs p j
  if j != p.b.size then throw (errAt p "Extra data" j)
  return v

/-! ## Serializing (`json.dumps`) -/

/-- Options of `json.dumps`. -/
structure DumpOptions where
  indent : JsonIndent := .none
  skipKeys : Bool := false
  ensureAscii : Bool := true
  allowNan : Bool := true
  sortKeys : Bool := false
  /-- Python's `default=`: convert an unserializable value, or fail with a message. -/
  default : Option (PyValue → Except String PyValue) := none

private def hex4Str (n : Nat) : String :=
  let s := String.ofList (Nat.toDigits 16 n)
  "".pushn '0' (4 - s.length) ++ s

/-- `json.encoder.encode_basestring(_ascii)`: a JSON string literal appended to `out`. -/
def encodeString (s : String) (ensureAscii : Bool) (out : String := "") : String := Id.run do
  let needs (c : Char) : Bool :=
    c == '"' || c == '\\' || c.toNat < 32 || (ensureAscii && c.toNat ≥ 127)
  let mut out := out.push '"'
  if !s.any needs then return (out ++ s).push '"'
  for c in s.toList do
    if !needs c then out := out.push c
    else
      match c with
      | '"' => out := out ++ "\\\""
      | '\\' => out := out ++ "\\\\"
      | '\n' => out := out ++ "\\n"
      | '\r' => out := out ++ "\\r"
      | '\t' => out := out ++ "\\t"
      | '\x08' => out := out ++ "\\b"
      | '\x0c' => out := out ++ "\\f"
      | _ =>
        let n := c.toNat
        if n ≥ 0x10000 then
          let v := n - 0x10000
          out := out ++ "\\u" ++ hex4Str (0xD800 ||| ((v >>> 10) &&& 0x3FF)) ++ "\\u" ++ hex4Str (0xDC00 ||| (v &&& 0x3FF))
        else out := out ++ "\\u" ++ hex4Str n
  return out.push '"'

/-- `json.encoder` float formatting (`NaN`, `Infinity`, `-Infinity`, else `repr`). -/
def floatStr (f : Float) (allowNan : Bool) : Except String String := do
  let text := if f.isNaN then "NaN" else if f.isInf then (if f > 0 then "Infinity" else "-Infinity") else ""
  if text.isEmpty then return PyFloat.pyRepr f
  if !allowNan then throw s!"Out of range float values are not JSON compliant: {PyFloat.pyRepr f}"
  return text

/-- Compare an arbitrary integer with a binary64 value without rounding the integer.
`none` means unordered (NaN), for which both strict comparisons are false. -/
private def compareIntFloat (i : Int) (f : Float) : Option Ordering :=
  match PyFloat.classify f with
  | .nan => none
  | .inf neg => some (if neg then .gt else .lt)
  | .zero _ => some (compare i 0)
  | .finite b =>
    let m : Int := if b.neg then -(b.m : Int) else b.m
    if b.e ≥ 0 then some (compare i (m * (2 : Int) ^ b.e.toNat))
    else some (compare (i * (2 : Int) ^ (-b.e).toNat) m)

/-- Python `<` between dict keys, for `sort_keys`. -/
private def keyLt (a b : PyValue) : Except String Bool :=
  match a, b with
  | .str x, .str y => return decide (x < y)
  | .int x, .int y => return decide (x < y)
  | .int x, .bool y => return decide (x < (if y then 1 else 0))
  | .bool x, .int y => return decide ((if x then 1 else 0) < y)
  | .bool x, .bool y => return (!x && y)
  | .int x, .float y => return compareIntFloat x y == some .lt
  | .float x, .int y => return compareIntFloat y x == some .gt
  | .bool x, .float y => return compareIntFloat (if x then 1 else 0) y == some .lt
  | .float x, .bool y => return compareIntFloat (if y then 1 else 0) x == some .gt
  | .float x, .float y => return x < y
  | _, _ => throw s!"'<' not supported between instances of '{a.typeName}' and '{b.typeName}'"

private def sortItems (items : Array (PyValue × PyValue)) : Except String (Array (PyValue × PyValue)) := do
  -- A singleton never needs a key comparison; None and skipped keys must reach the encoder.
  if items.size < 2 then return items
  -- Python raises if any two keys can't be compared. Timsort starts by comparing each item
  -- with its predecessor (`a[i] < a[i-1]`), so check in that order to report the same pair.
  for i in [1:items.size] do
    let _ ← keyLt items[i]!.1 items[i-1]!.1
  if h : 0 < items.size then
    let k0 := items[0].1
    for (k, _) in items do
      let _ ← keyLt k k0
  let idx := items.mapIdx fun i kv => (i, kv)
  let sorted := idx.qsort fun (i, (a, _)) (j, (b, _)) =>
    match keyLt a b, keyLt b a with
    | .ok true, _ => true
    | .ok false, .ok false => i < j
    | _, _ => false
  return sorted.map (·.2)

private def listItems? : PyValue → Option (Array PyValue)
  | .list xs | .tuple xs => some xs
  | .namedtuple _ fs => some (fs.map (·.2))
  | _ => Option.none

private def dictItems? : PyValue → Option (Array (PyValue × PyValue))
  | .dict kvs | .mapping _ _ _ kvs => some kvs
  | _ => Option.none

private partial def encodeValue (o : DumpOptions) (ind : Option String) (itemSep : String)
    (v : PyValue) (level : Nat) (fuel : Nat) (out : String) : Except String String := do
  match v with
  | .str s => return encodeString s o.ensureAscii out
  | .none => return out ++ "null"
  | .bool b => return out ++ (if b then "true" else "false")
  | .int i => return out ++ (← PyValue.intRepr? i)
  | .float f => return out ++ (← floatStr f o.allowNan)
  | _ =>
  if let some xs := listItems? v then
    if xs.isEmpty then return out ++ "[]"
    let level := level + 1
    let nl := match ind with
      | some s => some ("\n" ++ strRepeat s level)
      | none => Option.none
    let sep := match nl with
      | some n => itemSep ++ n
      | none => itemSep
    let mut out := out.push '['
    if let some n := nl then out := out ++ n
    let mut first := true
    for x in xs do
      if !first then out := out ++ sep
      first := false
      out ← encodeValue o ind itemSep x level fuel out
    if nl.isSome then out := out ++ "\n" ++ strRepeat (ind.getD "") (level - 1)
    return out.push ']'
  else if let some kvs := dictItems? v then
    if kvs.isEmpty then return out ++ "{}"
    let level := level + 1
    let nl := match ind with
      | some s => some ("\n" ++ strRepeat s level)
      | none => Option.none
    let sep := match nl with
      | some n => itemSep ++ n
      | none => itemSep
    let kvs ← if o.sortKeys then sortItems kvs else pure kvs
    let mut out := out.push '{'
    let mut first := true
    for (k, x) in kvs do
      let key ← match k with
        | .str s => pure (some s)
        | .float f => pure (some (← floatStr f o.allowNan))
        | .bool true => pure (some "true")
        | .bool false => pure (some "false")
        | .none => pure (some "null")
        | .int i => pure (some (← PyValue.intRepr? i))
        | _ =>
          if o.skipKeys then pure Option.none
          else throw s!"keys must be str, int, float, bool or None, not {k.typeName}"
      let some key := key | continue
      if first then
        first := false
        if let some n := nl then out := out ++ n
      else out := out ++ sep
      out := encodeString key o.ensureAscii out
      out := out ++ ": "
      out ← encodeValue o ind itemSep x level fuel out
    if !first && nl.isSome then out := out ++ "\n" ++ strRepeat (ind.getD "") (level - 1)
    return out.push '}'
  else
    match o.default with
    | some f =>
      if fuel == 0 then throw "Circular reference detected"
      encodeValue o ind itemSep (← f v) level (fuel - 1) out
    | Option.none => throw s!"Object of type {v.typeName} is not JSON serializable"

/-- Serialize with Python `json.dumps` semantics. -/
def dumps (v : PyValue) (indent : JsonIndent := .none) (skipKeys := false) (ensureAscii := true)
    (allowNan := true) (default : Option (PyValue → Except String PyValue) := none)
    (sortKeys := false) : Except String String :=
  let o : DumpOptions := { indent, skipKeys, ensureAscii, allowNan, sortKeys, default }
  let ind : Option String := match indent with
    | .none => Option.none
    | .spaces n => some ("".pushn ' ' n)
    | .str s => some s
  let itemSep := if ind.isSome then "," else ", "
  encodeValue o ind itemSep v 0 1000 ""

end Json

/-- Pretty-printed, highlighted JSON (rich `JSON`). -/
structure JSON where
  text : Text
  deriving Inhabited

namespace JSON

private def ofDumped (json : String) (highlight : Bool) : JSON :=
  let t := (if highlight then JSONHighlighter else NullHighlighter).applyStr json
  { text := { t with noWrap := some true, overflow := none } }

/-- Parse JSON text and re-format it (rich `JSON(json, …)`); fails like Python's
`json.loads`/`json.dumps` would. -/
def new? (json : String) (indent : JsonIndent := 2) (highlight := true) (skipKeys := false)
    (ensureAscii := false) (checkCircular := true) (allowNan := true)
    (default : Option (PyValue → Except String PyValue) := none) (sortKeys := false) : Except String JSON := do
  let _ := checkCircular
  let data ← Json.loads json
  let s ← Json.dumps data indent skipKeys ensureAscii allowNan default sortKeys
  return ofDumped s highlight

/-- Like `new?`, panicking on invalid JSON. -/
def new! (json : String) (indent : JsonIndent := 2) (highlight := true) (skipKeys := false)
    (ensureAscii := false) (checkCircular := true) (allowNan := true)
    (default : Option (PyValue → Except String PyValue) := none) (sortKeys := false) : JSON :=
  match new? json indent highlight skipKeys ensureAscii checkCircular allowNan default sortKeys with
  | .ok j => j
  | .error e => panic! e

/-- Format data as JSON (rich `JSON.from_data`). -/
def fromData? [ToPretty α] (data : α) (indent : JsonIndent := 2) (highlight := true) (skipKeys := false)
    (ensureAscii := false) (checkCircular := true) (allowNan := true)
    (default : Option (PyValue → Except String PyValue) := none) (sortKeys := false) : Except String JSON := do
  let _ := checkCircular
  let s ← Json.dumps (toPretty data) indent skipKeys ensureAscii allowNan default sortKeys
  return ofDumped s highlight

/-- Like `fromData?`, panicking if the data can't be serialized. -/
def fromData! [ToPretty α] (data : α) (indent : JsonIndent := 2) (highlight := true) (skipKeys := false)
    (ensureAscii := false) (checkCircular := true) (allowNan := true)
    (default : Option (PyValue → Except String PyValue) := none) (sortKeys := false) : JSON :=
  match fromData? data indent highlight skipKeys ensureAscii checkCircular allowNan default sortKeys with
  | .ok j => j
  | .error e => panic! e

/-- The renderable (rich `JSON.__rich__`). -/
def toRenderable (j : JSON) : Renderable := .text j.text
instance : ToRenderable JSON := ⟨toRenderable⟩
instance : Coe JSON Renderable := ⟨toRenderable⟩

end JSON

namespace Console

/-- Pretty print JSON (rich `Console.print_json`): `json` text, or else `data` serialized.
Throws an `IO.userError` where Python raises. -/
def printJson (c : Console) (json : Option String := none) (data : Option PyValue := none)
    (indent : JsonIndent := 2) (highlight := true) (skipKeys := false) (ensureAscii := false)
    (checkCircular := true) (allowNan := true)
    (default : Option (PyValue → Except String PyValue) := none) (sortKeys := false) : IO Unit := do
  let r := match json with
    | none => JSON.fromData? (data.getD .none) indent highlight skipKeys ensureAscii checkCircular allowNan default sortKeys
    | some s => JSON.new? s indent highlight skipKeys ensureAscii checkCircular allowNan default sortKeys
  match r with
  | .ok j => c.print j (softWrap := some true)
  | .error e => throw (IO.userError e)

end Console

end Rich
