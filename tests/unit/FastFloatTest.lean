import Rich.PyFloat
import Rich.PyNumber

/-!
Checks the float fast paths against the exact big-integer algorithms:
`PyFloat.shortestFast?` against `PyFloat.shortest`, and `PyNumber.decimalToFloat`'s Clinger
path against `PyNumber.ratToFloat`. Run: `lake env lean --run tests/unit/FastFloatTest.lean [n]`.
-/

open Rich

/-- xorshift64 step. -/
def next (s : UInt64) : UInt64 :=
  let s := s ^^^ (s <<< 13)
  let s := s ^^^ (s >>> 7)
  s ^^^ (s <<< 17)

def pow10 (k : Nat) : Nat := 10 ^ k

/-- Exact `c × 10^e` as a double. -/
def exactDecimal (c : Nat) (e : Int) : Float :=
  if e ≥ 0 then PyNumber.ratToFloat false (c * pow10 e.toNat) 1
  else PyNumber.ratToFloat false c (pow10 e.natAbs)

def main (args : List String) : IO UInt32 := do
  let n := (args.head? >>= String.toNat?).getD 4000
  let mut s : UInt64 := 0x9E3779B97F4A7C15
  let mut bad := 0
  let mut fastHits := 0
  let mut checked := 0
  let mut missed := 0
  -- candidate doubles: short decimals, their neighbours, powers of ten, random bit patterns
  let mut xs : Array Float := #[]
  for k in [0:40] do
    let e : Int := (k : Int) - 20
    xs := xs.push (exactDecimal 1 e)
  for _ in [0:n] do
    s := next s
    let nd := (s % 15).toNat + 1
    s := next s
    let c := (s.toNat % pow10 nd) + 1
    s := next s
    let e : Int := ((s % 40).toNat : Int) - 27
    let x := exactDecimal c e
    xs := xs.push x
    xs := xs.push (Float.ofBits (x.toBits + 1))
    xs := xs.push (Float.ofBits (x.toBits - 1))
    s := next s
    -- random double in [1e-8, 1e17)
    let r := Float.ofBits ((s % 0x0010000000000000) ||| (((s >>> 52) % 83 + 996) <<< 52))
    xs := xs.push r
  for x in xs do
    match PyFloat.classify x with
    | .finite b =>
      checked := checked + 1
      let want := PyFloat.shortest b
      match PyFloat.shortestFast? x with
      | some r =>
        fastHits := fastHits + 1
        if r != want then
          bad := bad + 1
          if bad < 10 then IO.println s!"shortest {x.toBits}: fast {r} slow {want}"
      | none =>
        -- the fast path should cover every in-range value with at most 15 digits
        let a := x.abs
        if a ≥ 1e-7 && a < 1e16 && (PyFloat.stripZerosRight (toString want.1)).length ≤ 15 then
          missed := missed + 1
          if missed < 10 then IO.println s!"fell back on {x.toBits}: slow {want}"
    | _ => pure ()
  -- Clinger parse path
  let mut parseBad := 0
  for _ in [0:n] do
    s := next s
    let c := (s % 9007199254740992).toNat >>> (s % 40).toNat
    s := next s
    let e : Int := ((s % 45).toNat : Int) - 22
    let got := PyNumber.decimalToFloat false c e
    let want := exactDecimal c e
    if got.toBits != want.toBits then
      parseBad := parseBad + 1
      if parseBad < 10 then IO.println s!"parse {c}e{e}: fast {got.toBits} exact {want.toBits}"
  IO.println s!"{checked} doubles ({fastHits} on the fast path), {bad} repr mismatches, {missed} needless fallbacks; {n} decimals, {parseBad} parse mismatches"
  return if bad == 0 && missed == 0 && parseBad == 0 then 0 else 1
