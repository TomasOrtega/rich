/-!
# Utilities

String helpers with Python semantics (character offsets, `str.isspace`,
`str.splitlines`, rounding), loop helpers and the ratio functions from rich's
`_ratio.py`.
-/

namespace Rich

/-- Python's `str.isspace()` for a single character. -/
@[inline] def isPySpace (c : Char) : Bool :=
  let o := c.toNat
  if o < 128 then
    o == 32 || (9 ≤ o && o ≤ 13) || (28 ≤ o && o ≤ 31)
  else
    o == 0x85 || o == 0xA0 || o == 0x1680 || (0x2000 ≤ o && o ≤ 0x200A) ||
    o == 0x2028 || o == 0x2029 || o == 0x202F || o == 0x205F || o == 0x3000

/-- `"".pushn c n` -/
@[inline] def String.spaces (n : Nat) : String := "".pushn ' ' n

/-- Repeat a string `n` times (Python `s * n`). -/
def strRepeat (s : String) (n : Nat) : String := Id.run do
  if s.length == 1 then return "".pushn (String.Pos.Raw.get s ⟨0⟩) n
  let mut out := ""
  for _ in [0:n] do out := out ++ s
  return out

/-- Byte position of the `n`-th character (clamped to the end). -/
def charToByte (s : String) (n : Nat) (startByte : String.Pos.Raw := ⟨0⟩) : String.Pos.Raw := Id.run do
  let mut p := startByte
  let mut i := 0
  while i < n && !(String.Pos.Raw.atEnd s p) do
    p := String.Pos.Raw.next s p
    i := i + 1
  return p

/-- Is every character ASCII?  (Then char offsets equal byte offsets.) -/
@[inline] def isAsciiLen (s : String) (len : Nat) : Bool := s.utf8ByteSize == len

/-- Python `s[start:stop]` with character offsets (non-negative, clamped). `len` is `s.length`. -/
def sliceL (s : String) (len start stop : Nat) : String :=
  let stop := min stop len
  if start ≥ stop then ""
  else if isAsciiLen s len then String.Pos.Raw.extract s ⟨start⟩ ⟨stop⟩
  else
    let b := charToByte s start
    let e := charToByte s (stop - start) b
    String.Pos.Raw.extract s b e

/-- Python `s[start:stop]` with character offsets. -/
@[inline] def slice (s : String) (start stop : Nat) : String := sliceL s s.length start stop

/-- Python `s[start:]`. -/
@[inline] def sliceFrom (s : String) (start : Nat) : String := slice s start s.length

/-- Slice `s` at a sorted list of character offsets in a single pass. Returns pieces between
consecutive offsets of `[0] ++ offsets ++ [len]`. -/
def slicesAt (s : String) (len : Nat) (offsets : Array Nat) : Array String := Id.run do
  let ascii := isAsciiLen s len
  let mut out : Array String := Array.mkEmpty (offsets.size + 1)
  let mut prevChar := 0
  let mut prevByte : String.Pos.Raw := ⟨0⟩
  for off in offsets.push len do
    let off := max prevChar (min off len)
    let b : String.Pos.Raw := if ascii then ⟨off⟩ else charToByte s (off - prevChar) prevByte
    out := out.push (String.Pos.Raw.extract s prevByte b)
    prevChar := off
    prevByte := b
  return out

/-- Python `str.rstrip()` (whitespace). -/
def rstrip (s : String) : String :=
  let cs := s.toList.reverse.dropWhile isPySpace
  if cs.length == s.length then s else String.ofList cs.reverse

/-- Python `str.strip()` (whitespace). -/
def strip (s : String) : String :=
  String.ofList ((s.toList.dropWhile isPySpace).reverse.dropWhile isPySpace).reverse

/-- Python `str.lstrip()` (whitespace). -/
def lstrip (s : String) : String := String.ofList (s.toList.dropWhile isPySpace)

/-- Python `str.split()` with no arguments. -/
def splitWhitespace (s : String) : List String := Id.run do
  let mut out : Array String := #[]
  let mut cur := ""
  for c in s.toList do
    if isPySpace c then
      if !cur.isEmpty then out := out.push cur; cur := ""
    else cur := cur.push c
  if !cur.isEmpty then out := out.push cur
  return out.toList

/-- Python `str.splitlines()` (without keepends). -/
def splitLines (s : String) : List String := Id.run do
  let mut out : Array String := #[]
  let mut cur := ""
  let mut cs := s.toList
  while true do
    match cs with
    | [] => break
    | '\r' :: '\n' :: rest => out := out.push cur; cur := ""; cs := rest
    | c :: rest =>
      let o := c.toNat
      if o == 10 || o == 13 || o == 11 || o == 12 || o == 0x1c || o == 0x1d || o == 0x1e ||
         o == 0x85 || o == 0x2028 || o == 0x2029 then
        out := out.push cur; cur := ""
      else cur := cur.push c
      cs := rest
  if !cur.isEmpty then out := out.push cur
  return out.toList

/-- Does `s` contain the character `c`? -/
@[inline] def hasChar (s : String) (c : Char) : Bool := s.any (· == c)

/-- Split on a non-empty separator string (Python `str.split(sep)`). -/
@[inline] def splitOn (s sep : String) : List String := s.splitOn sep

/-- Python's `round()` (round half to even) for floats, returning an Int. -/
def pyRound (x : Float) : Int :=
  let f := x.floor
  let d := x - f
  let fi : Int := if f < 0 then -((-f).toUInt64.toNat : Int) else (f.toUInt64.toNat : Int)
  if d > 0.5 then fi + 1
  else if d < 0.5 then fi
  else if fi % 2 == 0 then fi else fi + 1

/-- Round-half-even of the rational `a / b` (b > 0). -/
def roundDiv (a : Int) (b : Nat) : Int :=
  let bi : Int := b
  let q := Int.ediv a bi
  let r := a - q * bi
  if 2 * r > bi then q + 1
  else if 2 * r < bi then q
  else if q % 2 == 0 then q else q + 1

/-- Ceiling of `a / b` for natural numbers (b > 0). -/
@[inline] def ceilDiv (a b : Nat) : Nat := (a + b - 1) / b

/-- Python `pick_bool`: first non-`none` value, else the last value's truthiness. -/
def pickBool : List (Option Bool) → Bool
  | [] => false
  | [x] => x.getD false
  | (some b) :: _ => b
  | none :: rest => pickBool rest

/-- `(isLast, value)` pairs, like rich's `loop_last`. -/
def loopLast (xs : Array α) : Array (Bool × α) :=
  xs.mapIdx fun i x => (i + 1 == xs.size, x)

/-- `(isFirst, value)` pairs, like rich's `loop_first`. -/
def loopFirst (xs : Array α) : Array (Bool × α) :=
  xs.mapIdx fun i x => (i == 0, x)

/-- `(isFirst, isLast, value)` triples, like rich's `loop_first_last`. -/
def loopFirstLast (xs : Array α) : Array (Bool × Bool × α) :=
  xs.mapIdx fun i x => (i == 0, i + 1 == xs.size, x)

/-- An edge for `ratioResolve` (rich `_ratio.Edge`). -/
structure Edge where
  size : Option Nat := none
  ratio : Nat := 1
  minimumSize : Nat := 1
  deriving Repr, Inhabited

/-- Divide `total` space among edges with fixed sizes, ratios and minimum sizes
(rich `ratio_resolve`), using exact rational arithmetic like Python's `Fraction`. -/
partial def ratioResolve (total : Nat) (edges : Array Edge) : Array Nat :=
  let sizes : Array (Option Nat) := edges.map fun e => match e.size with | some 0 => none | s => s
  go sizes
where
  go (sizes : Array (Option Nat)) : Array Nat :=
    if sizes.all Option.isSome then sizes.map (·.getD 0) else
    let flexible := (sizes.zip edges).zipIdx.filterMap fun ((s, e), i) => if s.isNone then some (i, e) else none
    let used := sizes.foldl (fun acc s => acc + s.getD 0) 0
    if total ≤ used then
      (sizes.zip edges).map fun (s, e) => match s with
        | none => if e.minimumSize == 0 then 1 else e.minimumSize
        | some v => v
    else
      let remaining := total - used
      let den := flexible.foldl (fun acc (_, e) => acc + (if e.ratio == 0 then 1 else e.ratio)) 0
      -- portion = remaining / den
      match flexible.find? (fun (_, e) => remaining * e.ratio ≤ e.minimumSize * den) with
      | some (i, e) => go (sizes.set! i (some e.minimumSize))
      | none => Id.run do
        let mut sizes := sizes
        let mut remNum := 0   -- remainder numerator over `den`
        for (i, e) in flexible do
          let v := remaining * e.ratio + remNum
          sizes := sizes.set! i (some (v / den))
          remNum := v % den
        return sizes.map (·.getD 0)

/-- rich `ratio_reduce`. -/
def ratioReduce (total : Nat) (ratios maximums values : Array Nat) : Array Nat := Id.run do
  let ratios := (ratios.zip maximums).map fun (r, m) => if m != 0 then r else 0
  let mut totalRatio : Nat := ratios.foldl (· + ·) 0
  if totalRatio == 0 then return values
  let mut totalRemaining : Int := total
  let mut result : Array Nat := #[]
  for i in [0:ratios.size] do
    let ratio : Nat := ratios[i]!
    let maximum : Nat := maximums[i]!
    let value : Nat := values[i]!
    if ratio != 0 && totalRatio > 0 then
      let distributed : Int := min (maximum : Int) (roundDiv ((ratio : Int) * totalRemaining) totalRatio)
      result := result.push ((value : Int) - distributed).toNat
      totalRemaining := totalRemaining - distributed
      totalRatio := totalRatio - ratio
    else
      result := result.push value
  return result

/-- rich `ratio_distribute`. -/
def ratioDistribute (total : Nat) (ratios : Array Nat) (minimums : Option (Array Nat) := none) : Array Nat := Id.run do
  let ratios := match minimums with
    | some ms => (ratios.zip ms).map fun (r, m) => if m != 0 then r else 0
    | none => ratios
  let mut totalRatio : Nat := ratios.foldl (· + ·) 0
  let mut totalRemaining : Int := total
  let mins := minimums.getD (Array.replicate ratios.size 0)
  let mut out : Array Nat := #[]
  for i in [0:ratios.size] do
    let ratio : Nat := ratios[i]!
    let minimum : Nat := mins[i]!
    let distributed : Int :=
      if totalRatio > 0 then
        let num : Int := (ratio : Int) * totalRemaining
        let c : Int := -(Int.ediv (-num) (totalRatio : Int))   -- ceil
        max (Int.ofNat minimum) c
      else totalRemaining
    out := out.push distributed.toNat
    totalRatio := totalRatio - ratio
    totalRemaining := totalRemaining - distributed
  return out

/-- Format a natural number in lowercase hex with at least `width` digits. -/
def hexPad (n width : Nat) : String :=
  let s := String.ofList (Nat.toDigits 16 n)
  "".pushn '0' (width - s.length) ++ s

end Rich
