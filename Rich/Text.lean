import Rich.Style

namespace Rich

/-- A run of text with a single style. -/
structure Span where
  text : String
  style : Style := {}
  deriving Repr, Inhabited

/-- Styled text: a sequence of spans (cf. `rich.text.Text`). -/
structure Text where
  spans : Array Span := #[]
  deriving Repr, Inhabited

namespace Text

def plain (t : Text) : String := t.spans.foldl (· ++ ·.text) ""

def append (a b : Text) : Text := ⟨a.spans ++ b.spans⟩
instance : Append Text := ⟨append⟩

def styled (s : String) (style : Style := {}) : Text := ⟨#[{ text := s, style }]⟩

/-- Render to a string with ANSI escape codes. -/
def render (t : Text) : String := t.spans.foldl (fun acc sp => acc ++ sp.style.render sp.text) ""

/-- Printable cell width (currently character count; wide/East-Asian chars TODO). -/
def cellLength (t : Text) : Nat := t.plain.length

end Text
end Rich
