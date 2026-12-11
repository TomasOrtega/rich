import Rich.Color

namespace Rich

/-- A text style. `none` fields are unset and inherit when styles are combined. -/
structure Style where
  color : Option Color := none
  bgcolor : Option Color := none
  bold : Option Bool := none
  dim : Option Bool := none
  italic : Option Bool := none
  underline : Option Bool := none
  blink : Option Bool := none
  reverse : Option Bool := none
  strike : Option Bool := none
  deriving Repr, BEq, Inhabited

namespace Style

def null : Style := {}

/-- Combine two styles; fields set in `b` override those in `a` (Rich's `a + b`). -/
def combine (a b : Style) : Style where
  color := b.color <|> a.color
  bgcolor := b.bgcolor <|> a.bgcolor
  bold := b.bold <|> a.bold
  dim := b.dim <|> a.dim
  italic := b.italic <|> a.italic
  underline := b.underline <|> a.underline
  blink := b.blink <|> a.blink
  reverse := b.reverse <|> a.reverse
  strike := b.strike <|> a.strike

instance : Append Style := ⟨combine⟩

private def setAttr (s : Style) (name : String) (v : Bool) : Option Style :=
  match name with
  | "bold" | "b" => some { s with bold := v }
  | "dim" | "d" => some { s with dim := v }
  | "italic" | "i" => some { s with italic := v }
  | "underline" | "u" => some { s with underline := v }
  | "blink" => some { s with blink := v }
  | "reverse" | "r" => some { s with reverse := v }
  | "strike" | "s" => some { s with strike := v }
  | _ => none

/-- Parse a style definition such as `"bold red on white"` or `"not italic #00ff00"`. -/
partial def parse? (s : String) : Option Style :=
  go ((s.splitOn " ").filter (· ≠ "")) {}
where
  go : List String → Style → Option Style
    | [], st => some st
    | "on" :: c :: rest, st => do go rest { st with bgcolor := some (← Color.parse? c) }
    | "not" :: a :: rest, st => do go rest (← setAttr st a.toLower false)
    | w :: rest, st =>
      match setAttr st w.toLower true with
      | some st' => go rest st'
      | none => do go rest { st with color := some (← Color.parse? w) }

/-- SGR parameter list for this style. -/
def sgrParams (s : Style) : List String :=
  let flag (o : Option Bool) (on off : String) : List String :=
    match o with | some true => [on] | some false => [off] | none => []
  flag s.bold "1" "22" ++ flag s.dim "2" "22" ++ flag s.italic "3" "23" ++
  flag s.underline "4" "24" ++ flag s.blink "5" "25" ++ flag s.reverse "7" "27" ++
  flag s.strike "9" "29" ++
  (s.color.map (·.sgr)).getD [] ++ (s.bgcolor.map (·.sgr (bg := true))).getD []

/-- Wrap `text` in ANSI escape codes for this style. -/
def render (s : Style) (text : String) : String :=
  match s.sgrParams with
  | [] => text
  | ps => s!"\x1b[{";".intercalate ps}m{text}\x1b[0m"

end Style
end Rich
