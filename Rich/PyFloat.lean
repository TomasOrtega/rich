/-!
# Python-compatible float formatting

Exact (correctly rounded) decimal formatting of binary64 floats, matching CPython:

* `pyRepr x`: `repr(x)` / `str(x)`, the shortest string that round-trips.
* `formatG x p`: `format(x, '.{p}g')` (default `p = 6`, i.e. `format(x, 'g')`).
* `formatF x p`: `format(x, '.{p}f')`, with optional `,` thousands grouping.
* `formatE x p`: `format(x, '.{p}e')`.

All rounding is round-half-even on the exact binary value, as CPython does.
-/

namespace Rich.PyFloat

/-- A finite nonzero double as `m * 2^e` (exactly). -/
structure Binary where
  neg : Bool
  m : Nat
  e : Int
  /-- `m` is the smallest normal mantissa (2^52) and the exponent is above the minimum:
  the lower neighbour is closer. -/
  boundary : Bool

inductive Kind where
  | nan | inf (neg : Bool) | zero (neg : Bool) | finite (b : Binary)

def classify (x : Float) : Kind :=
  let bits := x.toBits
  let neg := bits >>> 63 == 1
  let bexp := ((bits >>> 52) &&& 0x7ff).toNat
  let frac := (bits &&& 0xfffffffffffff).toNat
  if bexp == 0x7ff then (if frac == 0 then .inf neg else .nan)
  else if bexp == 0 then
    if frac == 0 then .zero neg else .finite ⟨neg, frac, -1074, false⟩
  else .finite ⟨neg, frac + 2 ^ 52, (bexp : Int) - 1075, frac == 0 && bexp > 1⟩

/-- Exact value as `d * 10^q`. -/
def Binary.decimal (b : Binary) : Nat × Int :=
  if b.e ≥ 0 then (b.m * 2 ^ b.e.toNat, 0) else (b.m * 5 ^ (-b.e).toNat, b.e)

def numDigits (n : Nat) : Nat := (toString n).length

/-- Divide by `10^k` rounding half to even. -/
def divPow10HalfEven (d k : Nat) : Nat :=
  if k == 0 then d else
  let p := 10 ^ k
  let q := d / p
  let r := d % p
  if 2 * r > p then q + 1 else if 2 * r < p then q else if q % 2 == 1 then q + 1 else q

/-- Round `d * 10^q` to `p ≥ 1` significant digits: `(digits, decpt)` with
value ≈ `0.digits × 10^decpt` and `digits` having exactly `p` digits. -/
def roundSig (d : Nat) (q : Int) (p : Nat) : Nat × Int :=
  let n := numDigits d
  if n ≤ p then (d * 10 ^ (p - n), (n : Int) + q)
  else
    let hi := divPow10HalfEven d (n - p)
    if hi == 10 ^ p then (10 ^ (p - 1), (n : Int) + q + 1) else (hi, (n : Int) + q)

/-- Compare `a * 10^a10` with `b * 2^b2`. -/
def cmpScaled (a : Nat) (a10 : Int) (b : Nat) (b2 : Int) : Ordering :=
  let (l, r) := if a10 ≥ 0 then (a * 10 ^ a10.toNat, b) else (a, b * 10 ^ (-a10).toNat)
  let (l, r) := if b2 ≥ 0 then (l, r * 2 ^ b2.toNat) else (l * 2 ^ (-b2).toNat, r)
  compare l r

/-- Does the decimal `c * 10^c10` read back as the double `b` (round-half-even)? -/
def roundTrips (b : Binary) (c : Nat) (c10 : Int) : Bool :=
  -- low/high midpoints as (numerator, exponent of 2)
  let (lowN, lowE) := if b.boundary then (4 * b.m - 1, b.e - 2) else (2 * b.m - 1, b.e - 1)
  let (highN, highE) := (2 * b.m + 1, b.e - 1)
  let even := b.m % 2 == 0
  let lo := cmpScaled c c10 lowN lowE
  let hi := cmpScaled c c10 highN highE
  (lo == .gt || (even && lo == .eq)) && (hi == .lt || (even && hi == .eq))

/-- Shortest round-tripping digits `(digits, decpt)` of a finite double (CPython `repr`). -/
def shortest (b : Binary) : Nat × Int := Id.run do
  let (d, q) := b.decimal
  for p in [1:18] do
    let (hi, dp) := roundSig d q p
    let e10 := dp - p
    if roundTrips b hi e10 then return (hi, dp)
    -- at a binary boundary the nearest p-digit decimal may fall outside while a neighbour fits
    if roundTrips b (hi + 1) e10 then
      return if hi + 1 == 10 ^ p then (10 ^ (p - 1), dp + 1) else (hi + 1, dp)
    if hi > 0 && roundTrips b (hi - 1) e10 then
      return if hi - 1 < 10 ^ (p - 1) then (10 ^ p - 1, dp - 1) else (hi - 1, dp)
  return roundSig d q 17

/-- `10^i` as doubles for `i ≤ 22`; each is exact. -/
def pow10F : Array Float := Id.run do
  let mut a : Array Float := #[1.0]
  for _ in [0:22] do a := a.push (a.back! * 10.0)
  return a

/-- `10^i` as naturals for `i ≤ 16`. A table, since `Nat.pow` is slow in the runtime. -/
def pow10N : Array Nat := Id.run do
  let mut a : Array Nat := #[1]
  for _ in [0:16] do a := a.push (a.back! * 10)
  return a

/-- `c × 10^e` correctly rounded, for `c < 2^53` and `|e| ≤ 22`: both factors are exact
doubles, so one IEEE operation rounds once (Clinger's fast path). -/
@[inline] def scaleExact (c : Nat) (e : Int) : Float :=
  let m := c.toUInt64.toFloat
  if e ≥ 0 then m * pow10F[e.toNat]! else m / pow10F[(-e).toNat]!

/-- `shortest` without big integers, for `1e-7 ≤ |x| < 1e16` when the answer has at most 15
digits; `none` otherwise.

For `p ≤ 15` the gap between `p`-digit decimals is wider than the round-trip interval of `x`,
so at most one `p`-digit decimal reads back as `x`. Scaling `x` by `10^(p-dp)` in floating
point is within 0.11 of the exact value, so that decimal is the rounded scaled value or one
of its neighbours. `scaleExact` decides round-tripping exactly. When the decimal-exponent
estimate looks wrong (the scaled value has the wrong number of digits) this returns `none`. -/
def shortestFast? (x : Float) : Option (Nat × Int) := Id.run do
  let a := x.abs
  if !(a ≥ 1e-7 && a < 1e16) then return none
  let l := Float.floor (Float.log10 a)
  let dp : Int := (if l ≥ 0 then (l.toUInt64.toNat : Int) else -((-l).toUInt64.toNat : Int)) + 1
  for p in [1:16] do
    let e10 : Int := dp - p
    let y := if e10 ≥ 0 then a / pow10F[e10.toNat]! else a * pow10F[(-e10).toNat]!
    let c := (Float.round y).toUInt64.toNat
    let lo := pow10N[p - 1]!
    let hi := pow10N[p]!
    if c < lo || c > hi then return none
    for cand in [c - 1, c, c + 1] do
      if lo ≤ cand && cand ≤ hi && scaleExact cand e10 == a then
        return some (if cand == hi then (lo, dp + 1) else (cand, dp))
  return none

def stripZerosRight (s : String) : String := Id.run do
  let mut cs := s.toList.reverse
  while cs.head? == some '0' do cs := cs.tail
  return String.ofList cs.reverse

def expStr (x : Int) : String :=
  let a := x.natAbs
  (if x < 0 then "-" else "+") ++ (if a < 10 then "0" else "") ++ toString a

/-- Place digits `ds` (no leading zeros) with decimal point position `decpt`
(value = 0.ds × 10^decpt) in fixed notation, `frac` digits after the point (padding with zeros). -/
def fixedOf (ds : String) (decpt : Int) (frac : Nat) : String :=
  let n := ds.length
  if decpt ≤ 0 then
    let zeros := "".pushn '0' (-decpt).toNat
    let f := zeros ++ ds
    "0." ++ f ++ "".pushn '0' (frac - f.length)
  else
    let dp := decpt.toNat
    let intPart := if dp ≥ n then ds ++ "".pushn '0' (dp - n) else String.ofList (ds.toList.take dp)
    let fracPart := if dp ≥ n then "" else String.ofList (ds.toList.drop dp)
    let fracPart := fracPart ++ "".pushn '0' (frac - fracPart.length)
    if fracPart.isEmpty then intPart else intPart ++ "." ++ fracPart

/-- CPython `repr(x)`. -/
def pyRepr (x : Float) : String :=
  match classify x with
  | .nan => "nan"
  | .inf neg => if neg then "-inf" else "inf"
  | .zero neg => if neg then "-0.0" else "0.0"
  | .finite b =>
    let (digits, decpt) := (shortestFast? x).getD (shortest b)
    let ds := stripZerosRight (toString digits)
    let sign := if b.neg then "-" else ""
    if decpt > 16 || decpt < -3 then
      let mant := if ds.length == 1 then ds else (ds.take 1).toString ++ "." ++ (ds.drop 1).toString
      sign ++ mant ++ "e" ++ expStr (decpt - 1)
    else
      let s := fixedOf ds decpt 0
      sign ++ (if s.contains '.' then s else s ++ ".0")

/-- Insert `,` every three digits of an integer string. -/
def groupThousands (s : String) (sep : Char := ',') : String := Id.run do
  let cs := s.toList
  let n := cs.length
  let mut out := ""
  for i in [0:n] do
    if i > 0 && (n - i) % 3 == 0 then out := out.push sep
    out := out.push cs[i]!
  return out

/-- CPython `format(x, '.{prec}f')` (and `',.{prec}f'` with `grouping`). -/
def formatF (x : Float) (prec : Nat := 6) (grouping := false) : String :=
  match classify x with
  | .nan => "nan"
  | .inf neg => if neg then "-inf" else "inf"
  | .zero neg =>
    (if neg then "-" else "") ++ "0" ++ (if prec > 0 then "." ++ "".pushn '0' prec else "")
  | .finite b =>
    let (d, q) := b.decimal
    -- value * 10^prec, rounded half-even to an integer
    let t := q + prec
    let n : Nat := if t ≥ 0 then d * 10 ^ t.toNat else divPow10HalfEven d (-t).toNat
    let s := toString n
    let s := if s.length ≤ prec then "".pushn '0' (prec + 1 - s.length) ++ s else s
    let intPart := String.ofList (s.toList.take (s.length - prec))
    let fracPart := String.ofList (s.toList.drop (s.length - prec))
    let intPart := if grouping then groupThousands intPart else intPart
    (if b.neg then "-" else "") ++ intPart ++ (if prec > 0 then "." ++ fracPart else "")

/-- CPython `format(x, '.{prec}e')`. -/
def formatE (x : Float) (prec : Nat := 6) : String :=
  match classify x with
  | .nan => "nan"
  | .inf neg => if neg then "-inf" else "inf"
  | .zero neg =>
    (if neg then "-" else "") ++ "0" ++ (if prec > 0 then "." ++ "".pushn '0' prec else "") ++ "e+00"
  | .finite b =>
    let (d, q) := b.decimal
    let (hi, decpt) := roundSig d q (prec + 1)
    let ds := toString hi
    let mant := if prec == 0 then ds else (ds.take 1).toString ++ "." ++ (ds.drop 1).toString
    (if b.neg then "-" else "") ++ mant ++ "e" ++ expStr (decpt - 1)

/-- CPython `format(x, '.{prec}g')`; `format(x, 'g')` is `prec = 6`. -/
def formatG (x : Float) (prec : Nat := 6) : String :=
  let p := if prec == 0 then 1 else prec
  match classify x with
  | .nan => "nan"
  | .inf neg => if neg then "-inf" else "inf"
  | .zero neg => if neg then "-0" else "0"
  | .finite b =>
    let (d, q) := b.decimal
    let (hi, decpt) := roundSig d q p
    let exp := decpt - 1
    let ds := stripZerosRight (toString hi)
    let sign := if b.neg then "-" else ""
    if exp < -4 || exp ≥ p then
      let mant := if ds.length == 1 then ds else (ds.take 1).toString ++ "." ++ (ds.drop 1).toString
      sign ++ mant ++ "e" ++ expStr exp
    else sign ++ fixedOf ds decpt 0

end Rich.PyFloat

/-- CPython `repr(x)` for a float. -/
def Float.pyRepr (x : Float) : String := Rich.PyFloat.pyRepr x
