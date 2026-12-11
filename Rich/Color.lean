namespace Rich

/-- A terminal color: default, one of the 16 standard colors, a 256-color index, or truecolor RGB. -/
inductive Color where
  | default
  | standard (n : Fin 16)
  | eightBit (n : UInt8)
  | rgb (r g b : UInt8)
  deriving Repr, BEq, Inhabited

namespace Color

def standardNames : List String :=
  ["black", "red", "green", "yellow", "blue", "magenta", "cyan", "white",
   "bright_black", "bright_red", "bright_green", "bright_yellow",
   "bright_blue", "bright_magenta", "bright_cyan", "bright_white"]

private def hexDigit? (c : Char) : Option Nat :=
  if c.isDigit then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c ∧ c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
  else if 'A' ≤ c ∧ c ≤ 'F' then some (c.toNat - 'A'.toNat + 10)
  else none

private def hexByte? (s : List Char) : Option UInt8 :=
  match s with
  | [a, b] => do return (16 * (← hexDigit? a) + (← hexDigit? b)).toUInt8
  | _ => none

/-- Parse a color name as Rich does: `red`, `bright_blue`, `default`, `#ff8800`, `color(208)`. -/
def parse? (s : String) : Option Color :=
  let s := s.trimAscii.toString.toLower
  if s == "default" then some .default
  else if s.startsWith "#" then
    match (s.drop 1).toString.toList with
    | [r1, r2, g1, g2, b1, b2] => do
      return .rgb (← hexByte? [r1, r2]) (← hexByte? [g1, g2]) (← hexByte? [b1, b2])
    | _ => none
  else if s.startsWith "color(" && s.endsWith ")" then
    match ((s.drop 6).dropEnd 1).toString.toNat? with
    | some n => if n < 256 then some (.eightBit n.toUInt8) else none
    | none => none
  else
    match standardNames.idxOf? s with
    | some i => if h : i < 16 then some (.standard ⟨i, h⟩) else none
    | none => none

/-- SGR parameters selecting this color as foreground (`bg := false`) or background. -/
def sgr (c : Color) (bg : Bool := false) : List String :=
  let base := if bg then 40 else 30
  match c with
  | .default => [toString (base + 9)]
  | .standard n =>
    if n.val < 8 then [toString (base + n.val)] else [toString (base + 60 + n.val - 8)]
  | .eightBit n => [toString (base + 8), "5", toString n.toNat]
  | .rgb r g b => [toString (base + 8), "2", toString r.toNat, toString g.toNat, toString b.toNat]

end Color
end Rich
