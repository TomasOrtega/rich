import Rich.Data.Printable

/-!
# Python-compatible `repr` of strings

`pyStrRepr s` is CPython's `repr(s)` for a `str`: same quote choice and escapes, with
non-printable characters (per `str.isprintable`, Unicode data from CPython 3.14) escaped.
-/

namespace Rich.PyRepr

def nonPrintable : Thunk (Array (Nat × Nat)) := Thunk.mk fun _ =>
  (Rich.Data.nonPrintableRanges.splitOn ";").toArray.filterMap fun r =>
    match r.splitOn "," with
    | [a, b] => some (a.toNat!, b.toNat!)
    | _ => none

/-- CPython `str.isprintable` for one character. -/
def isPrintable (c : Char) : Bool :=
  let cp := c.toNat
  if cp ≥ 32 && cp < 127 then true else
  let rs := nonPrintable.get
  -- binary search for the last range starting at or before cp
  Id.run do
    let mut lo := 0
    let mut hi := rs.size
    while lo < hi do
      let mid := (lo + hi) / 2
      if rs[mid]!.1 ≤ cp then lo := mid + 1 else hi := mid
    if lo == 0 then return true
    let (a, b) := rs[lo - 1]!
    return !(a ≤ cp && cp ≤ b)

def hexDigits (n width : Nat) : String :=
  let s := String.ofList (Nat.toDigits 16 n)
  "".pushn '0' (width - s.length) ++ s

/-- CPython `repr(s)` for a string. -/
def pyStrRepr (s : String) : String := Id.run do
  let quote := if s.contains '\'' && !s.contains '"' then '"' else '\''
  let mut out := "".push quote
  for c in s.toList do
    let cp := c.toNat
    if c == quote || c == '\\' then out := out.push '\\' |>.push c
    else if c == '\t' then out := out ++ "\\t"
    else if c == '\n' then out := out ++ "\\n"
    else if c == '\r' then out := out ++ "\\r"
    else if cp < 32 || cp == 127 then out := out ++ "\\x" ++ hexDigits cp 2
    else if cp < 127 then out := out.push c
    else if isPrintable c then out := out.push c
    else if cp ≤ 0xff then out := out ++ "\\x" ++ hexDigits cp 2
    else if cp ≤ 0xffff then out := out ++ "\\u" ++ hexDigits cp 4
    else out := out ++ "\\U" ++ hexDigits cp 8
  return out.push quote

/-- Python `repr` of a bool. -/
def pyBoolRepr (b : Bool) : String := if b then "True" else "False"

end Rich.PyRepr
