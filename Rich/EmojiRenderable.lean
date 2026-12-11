import Rich.Console
import Rich.PyRepr

/-!
# Emoji renderable (rich `emoji.py`)

The core module `Rich.Emoji` already provides the emoji table (`Emoji.get?`) and code
replacement (`Emoji.replace`, rich's `Emoji.replace` classmethod) in namespace `Rich.Emoji`.
This module adds rich's `Emoji` *class* as the structure `Rich.Emoji` (so those functions read
as its static methods, as in Python) plus the `NoEmoji` error:

```lean
def main : IO Unit := do
  let console ← Console.new
  match Emoji.new "thumbs_up" (style := "bold") with
  | .ok e => console.print e          -- 👍 (no newline, as in rich)
  | .error (err : NoEmoji) => IO.eprintln err.message
  console.print (Emoji.new! "heart" (variant := some .text))
```
-/

namespace Rich

/-- Raised when there is no emoji with the given name (rich `NoEmoji`). -/
structure NoEmoji where
  message : String
  deriving Repr, Inhabited

instance : ToString NoEmoji := ⟨NoEmoji.message⟩

/-- A single emoji character (rich `Emoji`). Renders as one segment, without a newline. -/
structure Emoji where
  name : String
  style : StyleLike := "none"
  variant : Option EmojiVariant := none
  /-- The emoji character(s), including the variant selector if any (rich `_char`). -/
  char : String
  deriving Inhabited

namespace Emoji

/-- rich `Emoji.VARIANTS`: presentation selectors for `"text"` and `"emoji"`. -/
def VARIANTS : List (String × String) := [("text", "︎"), ("emoji", "️")]

/-- Look up an emoji by name (rich `Emoji(name, style, variant)`); fails with `NoEmoji`. -/
def new (name : String) (style : StyleLike := "none") (variant : Option EmojiVariant := none) :
    Except NoEmoji Emoji :=
  match Emoji.get? name with
  | none => .error ⟨s!"No emoji called {PyRepr.pyStrRepr name}"⟩
  | some ch =>
    let ch := match variant with
      | some v => ch ++ v.selector
      | none => ch
    .ok { name, style, variant, char := ch }

/-- Like `new`, panicking if the emoji doesn't exist. -/
def new! (name : String) (style : StyleLike := "none") (variant : Option EmojiVariant := none) : Emoji :=
  match new name style variant with
  | .ok e => e
  | .error e => panic! e.message

/-- rich `repr(emoji)`: `<emoji 'name'>`. -/
def repr (e : Emoji) : String := s!"<emoji {PyRepr.pyStrRepr e.name}>"

instance : ToString Emoji := ⟨Emoji.char⟩

/-- Render (rich `Emoji.__rich_console__`): one segment with the emoji in its style. -/
def render (e : Emoji) (c : Console) (_o : ConsoleOptions) : Array Segment :=
  #[Segment.styled e.char (c.getStyle e.style)]

def toRenderable (e : Emoji) : Renderable := .custom { render := e.render }
instance : ToRenderable Emoji := ⟨toRenderable⟩
instance : Coe Emoji Renderable := ⟨toRenderable⟩

end Emoji
end Rich
