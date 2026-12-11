import Rich.Util

/-!
# Python number parsing and exact conversions

Helpers shared by `Rich.Json`, `Rich.FileSize` and `Rich.Prompt`:

* `PyNumber.ratToFloat neg num den`: the double nearest to `±num/den` (round half to even),
  which is what Python's true division `int / int` returns.
* `PyNumber.decimalToFloat neg digits exp10`: the double nearest to `±digits × 10^exp10`
  (what `float("123e-5")` and `json.loads` return).
* `PyNumber.parseFloat? s`: Python `float(s)` for a string (`None` where Python raises
  `ValueError`).
* `PyNumber.parseInt? s`: Python `int(s)` for a string.
-/

namespace Rich.PyNumber

/-- Number of bits of `n` (`n.bit_length()`). -/
def bitLen (n : Nat) : Nat := if n == 0 then 0 else Nat.log2 n + 1

/-- Build a double from sign, 53-bit-or-less mantissa `m` and exponent `e2` of its
least significant bit, where `m < 2^53` and `m ≥ 2^52` unless subnormal (`e2 = -1074`). -/
private def assemble (neg : Bool) (m : Nat) (e2 : Int) : Float :=
  let sign : UInt64 := if neg then 0x8000000000000000 else 0
  if m == 0 then Float.ofBits sign
  else if m ≥ 2 ^ 52 then
    let bexp := e2 + 52 + 1023
    if bexp ≥ 2047 then Float.ofBits (sign ||| 0x7ff0000000000000)
    else Float.ofBits (sign ||| (bexp.toNat.toUInt64 <<< 52) ||| (m - 2 ^ 52).toUInt64)
  else Float.ofBits (sign ||| m.toUInt64)

/-- The double nearest to `±num/den` (round half to even); `den > 0`. Python `int / int`. -/
def ratToFloat (neg : Bool) (num den : Nat) : Float := Id.run do
  if num == 0 || den == 0 then return assemble neg 0 0
  -- 2^e ≤ num/den < 2^(e+1)
  let mut e : Int := (bitLen num : Int) - bitLen den
  let below := if e ≥ 0 then num < den <<< e.toNat else num <<< (-e).toNat < den
  if below then e := e - 1
  if e > 1023 then return assemble neg (2 ^ 52) 1024
  let e' := max e (-1022)
  let shift : Int := 52 - e'
  let (n, d) := if shift ≥ 0 then (num <<< shift.toNat, den) else (num, den <<< (-shift).toNat)
  let mut m := n / d
  let r := n % d
  if 2 * r > d || (2 * r == d && m % 2 == 1) then m := m + 1
  let mut e2 : Int := e' - 52
  if m == 2 ^ 53 then
    m := 2 ^ 52
    e2 := e2 + 1
  return assemble neg m e2

/-- `10^i` as doubles for `i ≤ 22`; each is exact. -/
private def pow10F : Array Float := Id.run do
  let mut a : Array Float := #[1.0]
  for _ in [0:22] do a := a.push (a.back! * 10.0)
  return a

/-- The double nearest to `±digits × 10^exp10`. -/
def decimalToFloat (neg : Bool) (digits : Nat) (exp10 : Int) : Float :=
  if digits == 0 then assemble neg 0 0 else
  -- Clinger's fast path: both factors are exact doubles, so one IEEE operation rounds once.
  if digits < 9007199254740992 && exp10.natAbs ≤ 22 then
    let m := digits.toUInt64.toFloat
    let v := if exp10 ≥ 0 then m * pow10F[exp10.toNat]! else m / pow10F[exp10.natAbs]!
    if neg then -v else v
  else
  let nd : Int := (toString digits).length
  if nd + exp10 ≤ -324 then assemble neg 0 0
  else if nd + exp10 - 1 ≥ 309 then assemble neg (2 ^ 52) 1024
  else if exp10 ≥ 0 then ratToFloat neg (digits * 10 ^ exp10.toNat) 1
  else ratToFloat neg digits (10 ^ (-exp10).toNat)

/-- Positive infinity. -/
def inf : Float := Float.ofBits 0x7ff0000000000000
/-- A quiet NaN (Python `float('nan')`). -/
def nan : Float := Float.ofBits 0x7ff8000000000000

/-- Python digit groups with optional single underscores between digits (`1_000`).
Returns the digits without underscores, or `none` if malformed or empty. -/
private def digitsWithUnderscores (cs : List Char) : Option String := Id.run do
  if cs.isEmpty then return none
  let mut out := ""
  let mut prevDigit := false
  for c in cs do
    if c.isDigit then out := out.push c; prevDigit := true
    else if c == '_' then
      if !prevDigit then return none
      prevDigit := false
    else return none
  if !prevDigit then return none
  return some out

/-- Python `int(s)` (base 10): surrounding whitespace, a sign, digits with single underscores
between them. Integers with more than 4300 digits are rejected, like CPython's default
`sys.get_int_max_str_digits()`. Only ASCII digits are accepted (CPython also accepts other
Unicode decimal digits). -/
def parseInt? (s : String) : Option Int := do
  let s := strip s
  let (neg, rest) := match s.toList with
    | '-' :: r => (true, r)
    | '+' :: r => (false, r)
    | r => (false, r)
  let ds ← digitsWithUnderscores rest
  if ds.length > 4300 then none
  let n := ds.toNat!
  return if neg then -(n : Int) else n

/-- Python `float(s)`: surrounding whitespace, a sign, `inf`/`infinity`/`nan` (any case), or
`digits[.digits][e[sign]digits]` / `.digits…` with single underscores between digits. -/
def parseFloat? (s : String) : Option Float := do
  let s := strip s
  let (neg, rest) := match s.toList with
    | '-' :: r => (true, r)
    | '+' :: r => (false, r)
    | r => (false, r)
  let low := (String.ofList rest).toLower
  if low == "inf" || low == "infinity" then return (if neg then -inf else inf)
  if low == "nan" then return nan
  -- split mantissa and exponent
  let (mant, expPart) := match rest.findIdx? (fun c => c == 'e' || c == 'E') with
    | some i => (rest.take i, some (rest.drop (i + 1)))
    | none => (rest, none)
  let (intCs, fracCs) := match mant.findIdx? (· == '.') with
    | some i => (mant.take i, some (mant.drop (i + 1)))
    | none => (mant, none)
  let intDs ← if intCs.isEmpty then some "" else digitsWithUnderscores intCs
  let fracDs ← match fracCs with
    | none => some ""
    | some [] => some ""
    | some f => digitsWithUnderscores f
  if intDs.isEmpty && fracDs.isEmpty then none
  let exp : Int ← match expPart with
    | none => some 0
    | some e =>
      let (eneg, er) := match e with
        | '-' :: r => (true, r)
        | '+' :: r => (false, r)
        | r => (false, r)
      let eds ← digitsWithUnderscores er
      let v : Int := eds.toNat!
      some (if eneg then -v else v)
  let digits := (intDs ++ fracDs).toNat!
  return decimalToFloat neg digits (exp - fracDs.length)

end Rich.PyNumber
