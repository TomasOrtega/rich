import Rich.Text
import Rich.Emoji

/-!
# Console markup

Parse rich's console markup — `[bold red]text[/bold red]`, `[/]` to close the
last tag, `[link=https://…]`, and `\[` escapes — into `Text` (rich `markup.py`).
-/

namespace Rich.Markup

/-- A markup tag (rich `Tag`). -/
structure Tag where
  name : String
  parameters : Option String := none
  deriving BEq, Repr, Inhabited

namespace Tag
protected def toString (t : Tag) : String :=
  match t.parameters with
  | none => t.name
  | some p => t.name ++ " " ++ p
instance : ToString Tag := ⟨Tag.toString⟩
/-- The tag as markup. -/
def markup (t : Tag) : String :=
  match t.parameters with
  | none => s!"[{t.name}]"
  | some p => s!"[{t.name}={p}]"
end Tag

/-- Escape text so it is not interpreted as markup (rich `escape`). -/
def escape (s : String) : String := Rich.escapeMarkup s

/-- A parsed markup element: plain text or a tag, with its character position. -/
inductive Element where
  | text (position : Nat) (s : String)
  | tag (position : Nat) (t : Tag)
  deriving Repr, Inhabited

private def isTagStart (c : Char) : Bool := ('a' ≤ c && c ≤ 'z') || c == '#' || c == '/' || c == '@'

/-- Split markup into text and tags (rich `_parse`), following the regex
`((\\*)\[([a-z#/@][^[]*?)])` with `finditer` semantics. -/
def parse (markup : String) : Array Element := Id.run do
  let cs := markup.toList.toArray
  let n := cs.size
  let str (a b : Nat) : String := String.ofList (cs.extract a b).toList
  let mut out : Array Element := #[]
  let mut position := 0
  let mut runStart := 0    -- start of the current run of backslashes
  let mut i := 0
  while i < n do
    let c := cs[i]!
    if c == '\\' then
      if i == 0 || cs[i-1]! != '\\' || i - 1 < position then runStart := i
      i := i + 1
      continue
    if c == '[' && i + 1 < n && isTagStart cs[i+1]! then
      -- find closing `]` with no `[` in between
      let mut j := i + 2
      let mut close : Option Nat := none
      while j < n do
        if cs[j]! == ']' then close := some j; break
        if cs[j]! == '[' then break
        j := j + 1
      match close with
      | none => i := i + 1
      | some k =>
        let start0 := if i > 0 && cs[i-1]! == '\\' then max runStart position else i
        let escapes := i - start0
        let mut start := start0
        if start > position then out := out.push (.text position (str position start))
        let tagText := str (i + 1) k
        let mut literal := false
        if escapes > 0 then
          let backslashes := escapes / 2
          let escaped := escapes % 2
          if backslashes > 0 then
            out := out.push (.text start ("".pushn '\\' backslashes))
            start := start + backslashes * 2
          if escaped == 1 then
            out := out.push (.text start (str i (k + 1)))
            literal := true
        if !literal then
          let tag := match tagText.splitOn "=" with
            | [name] => { name := name : Tag }
            | name :: rest => { name, parameters := some ("=".intercalate rest) }
            | [] => { name := tagText }
          out := out.push (.tag start tag)
        position := k + 1
        i := k + 1
      continue
    i := i + 1
  if position < n then out := out.push (.text position (str position n))
  return out

/-- Replace `\[` with `[`. -/
private def unescapeBrackets (s : String) : String :=
  if hasChar s '\\' then s.replace "\\[" "[" else s

/-- Render markup to `Text` (rich `markup.render`); fails on unbalanced closing tags. -/
def render? (markup : String) (style : StyleLike := .none) (emoji := true)
    (emojiVariant : Option EmojiVariant := none) : Except String Text := do
  if !hasChar markup '[' then
    return Text.new (if emoji then Emoji.replace markup emojiVariant else markup) style
  let mut text := Text.new "" style
  let mut stack : Array (Nat × Tag) := #[]
  let mut spans : Array Span := #[]
  for el in parse markup do
    match el with
    | .text _ s =>
      let s := unescapeBrackets s
      text := text.appendStr (if emoji then Emoji.replace s else s)
    | .tag position tag =>
      if tag.name.startsWith "/" then
        let styleName := strip (sliceFrom tag.name 1)
        let popped ← if !styleName.isEmpty then do
            let styleName := Style.normalize styleName
            match (stack.toList.reverse.findIdx? (·.2.name == styleName)) with
            | some k =>
              let idx := stack.size - 1 - k
              let item := stack[idx]!
              stack := stack.eraseIdx! idx
              pure item
            | none => throw s!"closing tag '{tag.markup}' at position {position} doesn't match any open tag"
          else do
            match stack.back? with
            | some item => stack := stack.pop; pure item
            | none => throw s!"closing tag '[/]' at position {position} has nothing to close"
        let (start, openTag) := popped
        if openTag.name.startsWith "@" then
          let st : Style := { metaData := some (openTag.name ++ "=" ++ (openTag.parameters.getD "")) }
          spans := spans.push ⟨start, text.length, .style st⟩
        else
          spans := spans.push ⟨start, text.length, .name openTag.toString⟩
      else
        stack := stack.push (text.length, { tag with name := Style.normalize tag.name })
  let textLength := text.length
  while !stack.isEmpty do
    let (start, tag) := stack.back!
    stack := stack.pop
    let s := tag.toString
    if !s.isEmpty then spans := spans.push ⟨start, textLength, .name s⟩
  -- rich: sorted(spans[::-1], key=start) (stable)
  let rev := spans.reverse
  let indexed := rev.mapIdx fun i sp => (i, sp)
  let sorted := indexed.qsort fun (i, a) (j, b) => if a.start != b.start then a.start < b.start else i < j
  return { text with spans := sorted.map (·.2) }

/-- Render markup; on a markup error the text is returned unparsed (as plain text). -/
def render (markup : String) (style : StyleLike := .none) (emoji := true)
    (emojiVariant : Option EmojiVariant := none) : Text :=
  match render? markup style emoji emojiVariant with
  | .ok t => t
  | .error _ => Text.new markup style

end Rich.Markup

namespace Rich.Text
/-- Create text from console markup (rich `Text.from_markup`). -/
def fromMarkup (text : String) (style : StyleLike := .none) (emoji := true)
    (emojiVariant : Option EmojiVariant := none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (end_ := "\n") : Text :=
  { Markup.render text style emoji emojiVariant with justify, overflow, end_ }
end Rich.Text
