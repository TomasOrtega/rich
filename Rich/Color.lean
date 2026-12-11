import Std.Data.HashMap
import Rich.Util
import Rich.Data.Colors
import Rich.Data.TerminalThemes

/-!
# Colors

Terminal colors (rich `color.py`, `color_triplet.py`, `palette.py`,
`terminal_theme.py`): parsing color names, `#rrggbb`, `color(N)` and
`rgb(r,g,b)`, downgrading between color systems, and SGR codes.
-/

namespace Rich

/-- An RGB triple, components 0–255. -/
structure ColorTriplet where
  red : Nat
  green : Nat
  blue : Nat
  deriving BEq, Hashable, Repr, Inhabited

namespace ColorTriplet
/-- CSS hex, e.g. `#ff0000`. -/
def hex (t : ColorTriplet) : String := s!"#{hexPad t.red 2}{hexPad t.green 2}{hexPad t.blue 2}"
/-- CSS `rgb(r,g,b)`. -/
def rgb (t : ColorTriplet) : String := s!"rgb({t.red},{t.green},{t.blue})"
/-- Components normalized to 0.0–1.0. -/
def normalized (t : ColorTriplet) : Float × Float × Float :=
  (t.red.toFloat / 255.0, t.green.toFloat / 255.0, t.blue.toFloat / 255.0)
end ColorTriplet

/-- Linear blend between two colors (rich `blend_rgb`). -/
def blendRgb (c1 c2 : ColorTriplet) (crossFade : Float := 0.5) : ColorTriplet :=
  let f (a b : Nat) : Nat :=
    let v := a.toFloat + (b.toFloat - a.toFloat) * crossFade
    -- Python int() truncates toward zero; values are non-negative here
    if v < 0 then 0 else v.toUInt64.toNat
  ⟨f c1.red c2.red, f c1.green c2.green, f c1.blue c2.blue⟩

/-- A palette of colors with nearest-color matching (rich `Palette`). -/
structure Palette where
  colors : Array ColorTriplet
  deriving Inhabited

namespace Palette
def get (p : Palette) (n : Nat) : ColorTriplet := p.colors[n]!

/-- Index of the closest color by rich's weighted RGB distance. -/
def «match» (p : Palette) (c : ColorTriplet) : Nat := Id.run do
  let r1 : Int := c.red
  let g1 : Int := c.green
  let b1 : Int := c.blue
  let mut best := 0
  let mut bestD : Int := -1
  for i in [0:p.colors.size] do
    let c2 := p.colors[i]!
    let r2 : Int := c2.red
    let redMean := Int.ediv (r1 + r2) 2
    let red := r1 - r2
    let green := g1 - (c2.green : Int)
    let blue := b1 - (c2.blue : Int)
    let d := Int.ediv ((512 + redMean) * red * red) 256 + 4 * green * green +
      Int.ediv ((767 - redMean) * blue * blue) 256
    if bestD < 0 || d < bestD then
      best := i
      bestD := d
  return best
end Palette

private def parseTriples (s : String) : Array ColorTriplet :=
  (s.splitOn ";").toArray.filterMap fun e =>
    match e.splitOn "," with
    | [r, g, b] => some ⟨r.toNat?.getD 0, g.toNat?.getD 0, b.toNat?.getD 0⟩
    | _ => none

def STANDARD_PALETTE : Thunk Palette := Thunk.mk fun _ => ⟨parseTriples Rich.Data.standardPaletteBlob⟩
def EIGHT_BIT_PALETTE : Thunk Palette := Thunk.mk fun _ => ⟨parseTriples Rich.Data.eightBitPaletteBlob⟩
def WINDOWS_PALETTE : Thunk Palette := Thunk.mk fun _ => ⟨parseTriples Rich.Data.windowsPaletteBlob⟩

/-- A terminal color theme, used when exporting HTML/SVG (rich `TerminalTheme`). -/
structure TerminalTheme where
  backgroundColor : ColorTriplet
  foregroundColor : ColorTriplet
  ansiColors : Array ColorTriplet   -- 16 colors: 8 normal then 8 bright
  deriving Inhabited

namespace TerminalTheme
private def ofData (name : String) : TerminalTheme :=
  match Rich.Data.terminalThemes.find? (·.1 == name) with
  | some (_, (br, bg, bb), (fr, fg, fb), ansi) =>
    { backgroundColor := ⟨br, bg, bb⟩, foregroundColor := ⟨fr, fg, fb⟩,
      ansiColors := ansi.toArray.map fun (r, g, b) => ⟨r, g, b⟩ }
  | none => default

def DEFAULT : TerminalTheme := ofData "DEFAULT_TERMINAL_THEME"
def MONOKAI : TerminalTheme := ofData "MONOKAI"
def DIMMED_MONOKAI : TerminalTheme := ofData "DIMMED_MONOKAI"
def NIGHT_OWLISH : TerminalTheme := ofData "NIGHT_OWLISH"
def SVG_EXPORT : TerminalTheme := ofData "SVG_EXPORT_THEME"
end TerminalTheme

/-- The color system a terminal supports. -/
inductive ColorSystem where
  | standard
  | eightBit
  | truecolor
  | windows
  deriving BEq, Hashable, Repr, Inhabited, DecidableEq

namespace ColorSystem
/-- rich's names: `standard`, `256`, `truecolor`, `windows`. -/
def name : ColorSystem → String
  | .standard => "standard" | .eightBit => "256" | .truecolor => "truecolor" | .windows => "windows"
def ofName? : String → Option ColorSystem
  | "standard" => some .standard | "256" => some .eightBit
  | "truecolor" => some .truecolor | "windows" => some .windows | _ => none
end ColorSystem

/-- The kind of color value. -/
inductive ColorType where
  | default
  | standard
  | eightBit
  | truecolor
  | windows
  deriving BEq, Hashable, Repr, Inhabited, DecidableEq

/-- A terminal color (rich `Color`). The `name` is kept for round-tripping style definitions. -/
structure Color where
  name : String
  type : ColorType
  number : Option Nat := none
  triplet : Option ColorTriplet := none
  deriving BEq, Hashable, Repr, Inhabited

/-- Map from rich's ANSI color names to color numbers. -/
def ANSI_COLOR_NAMES : Thunk (Std.HashMap String Nat) := Thunk.mk fun _ =>
  (Rich.Data.colorNamesBlob.splitOn ";").foldl (init := {}) fun m e =>
    match e.splitOn "," with
    | [k, v] => m.insert k (v.toNat?.getD 0)
    | _ => m

namespace Color

def system (c : Color) : ColorSystem :=
  match c.type with
  | .default | .standard => .standard
  | .eightBit => .eightBit
  | .truecolor => .truecolor
  | .windows => .windows

def isSystemDefined (c : Color) : Bool := !(c.system == .eightBit || c.system == .truecolor)
def isDefault (c : Color) : Bool := c.type == .default

def fromAnsi (n : Nat) : Color :=
  { name := s!"color({n})", type := if n < 16 then .standard else .eightBit, number := some n }
def fromTriplet (t : ColorTriplet) : Color := { name := t.hex, type := .truecolor, triplet := some t }
def fromRgb (r g b : Nat) : Color := fromTriplet ⟨r, g, b⟩
def default : Color := { name := "default", type := .default }

private def hexVal? (c : Char) : Option Nat :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
  else none

/-- Parse a color definition (rich `Color.parse`). -/
def parse? (color : String) : Except String Color := do
  let original := color
  let color := (strip color).toLower
  if color == "default" then return { name := color, type := .default }
  if let some n := ANSI_COLOR_NAMES.get.get? color then
    return { name := color, type := if n < 16 then .standard else .eightBit, number := some n }
  let cs := color.toList
  match cs with
  | '#' :: rest =>
    if rest.length == 6 then
      let hs := rest.filterMap hexVal?
      if hs.length == 6 then
        let v := fun i => hs[i]! * 16 + hs[i+1]!
        return { name := color, type := .truecolor, triplet := some ⟨v 0, v 2, v 4⟩ }
    throw s!"'{original}' is not a valid color"
  | _ =>
    if color.startsWith "color(" && color.endsWith ")" then
      let inner := (color.drop 6).dropEnd 1 |>.toString
      if 1 ≤ inner.length && inner.length ≤ 3 && inner.all Char.isDigit then
        let n := inner.toNat!
        if n > 255 then throw s!"color number must be <= 255 in '{color}'"
        return { name := color, type := if n < 16 then .standard else .eightBit, number := some n }
      throw s!"'{original}' is not a valid color"
    else if color.startsWith "rgb(" && color.endsWith ")" then
      let inner := (color.drop 4).dropEnd 1 |>.toString
      if inner.isEmpty || !(inner.all fun c => c.isDigit || c == ',' || isPySpace c) then
        throw s!"'{original}' is not a valid color"
      match inner.splitOn "," with
      | [r, g, b] =>
        let p := fun (s : String) => (strip s).toNat?
        match p r, p g, p b with
        | some r, some g, some b =>
          if r > 255 || g > 255 || b > 255 then
            throw s!"color components must be <= 255 in '{original}'"
          return { name := color, type := .truecolor, triplet := some ⟨r, g, b⟩ }
        | _, _, _ => throw s!"'{original}' is not a valid color"
      | _ => throw s!"expected three components in '{original}'"
    else throw s!"'{original}' is not a valid color"

/-- Parse a color, panicking on error. -/
def parse! (s : String) : Color :=
  match parse? s with
  | .ok c => c
  | .error e => panic! e

/-- The color as a truecolor triplet, resolving standard colors through a terminal theme. -/
def getTruecolor (c : Color) (theme : TerminalTheme := TerminalTheme.DEFAULT) (foreground := true) : ColorTriplet :=
  match c.type with
  | .truecolor => c.triplet.getD ⟨0, 0, 0⟩
  | .eightBit => EIGHT_BIT_PALETTE.get.get (c.number.getD 0)
  | .standard => theme.ansiColors[c.number.getD 0]!
  | .windows => WINDOWS_PALETTE.get.get (c.number.getD 0)
  | .default => if foreground then theme.foregroundColor else theme.backgroundColor

/-- SGR parameters for this color (rich `get_ansi_codes`). -/
def getAnsiCodes (c : Color) (foreground := true) : List String :=
  match c.type with
  | .default => [if foreground then "39" else "49"]
  | .windows | .standard =>
    let n := c.number.getD 0
    let (fore, back) := if n < 8 then (30, 40) else (82, 92)
    [toString (if foreground then fore + n else back + n)]
  | .eightBit => [if foreground then "38" else "48", "5", toString (c.number.getD 0)]
  | .truecolor =>
    let t := c.triplet.getD ⟨0, 0, 0⟩
    [if foreground then "38" else "48", "2", toString t.red, toString t.green, toString t.blue]

private def typeOfSystem : ColorSystem → ColorType
  | .standard => .standard | .eightBit => .eightBit | .truecolor => .truecolor | .windows => .windows

/-- Convert to a color supported by `system` (rich `Color.downgrade`). -/
def downgrade (c : Color) (system : ColorSystem) : Color :=
  if c.type == .default || c.type == typeOfSystem system then c
  else if system == .eightBit && c.system == .truecolor then
    let t := c.triplet.getD ⟨0, 0, 0⟩
    let (r, g, b) := t.normalized
    let maxc := max r (max g b)
    let minc := min r (min g b)
    let l := (maxc + minc) / 2.0
    let s := if minc == maxc then 0.0
      else if l <= 0.5 then (maxc - minc) / (maxc + minc)
      else (maxc - minc) / (2.0 - maxc - minc)
    if s < 0.15 then
      let gray := pyRound (l * 25.0)
      let n := if gray == 0 then 16 else if gray == 25 then 231 else (231 + gray).toNat
      { name := c.name, type := .eightBit, number := some n }
    else
      let six (v : Nat) : Float := if v < 95 then v.toFloat / 95.0 else 1.0 + (v.toFloat - 95.0) / 40.0
      let n := 16 + 36 * pyRound (six t.red) + 6 * pyRound (six t.green) + pyRound (six t.blue)
      { name := c.name, type := .eightBit, number := some n.toNat }
  else if system == .standard then
    let t := if c.system == .truecolor then c.triplet.getD ⟨0, 0, 0⟩
      else EIGHT_BIT_PALETTE.get.get (c.number.getD 0)
    { name := c.name, type := .standard, number := some (STANDARD_PALETTE.get.match t) }
  else if system == .windows then
    if c.system == .truecolor then
      { name := c.name, type := .windows, number := some (WINDOWS_PALETTE.get.match (c.triplet.getD ⟨0, 0, 0⟩)) }
    else
      let n := c.number.getD 0
      if n < 16 then { name := c.name, type := .windows, number := some n }
      else { name := c.name, type := .windows, number := some (WINDOWS_PALETTE.get.match (EIGHT_BIT_PALETTE.get.get n)) }
  else c

end Color

/-- Parse a 6-digit hex color (rich `parse_rgb_hex`). -/
def parseRgbHex (s : String) : ColorTriplet :=
  match (Color.parse? ("#" ++ s.toLower)) with
  | .ok c => c.triplet.getD ⟨0, 0, 0⟩
  | .error _ => ⟨0, 0, 0⟩

end Rich
