import Std.Data.HashMap
import Rich.Util
import Rich.Data.Emoji

/-!
# Emoji

Emoji codes such as `:smile:` (rich `emoji.py`, `_emoji_replace.py`).
-/

namespace Rich

/-- Emoji presentation variant. -/
inductive EmojiVariant where
  | emoji
  | text
  deriving BEq, Repr, Inhabited

namespace EmojiVariant
def selector : EmojiVariant → String
  | .text => "︎"
  | .emoji => "️"
def ofName? : String → Option EmojiVariant
  | "emoji" => some .emoji | "text" => some .text | _ => none
end EmojiVariant

/-- Map from emoji name to emoji. -/
def EMOJI : Thunk (Std.HashMap String String) := Thunk.mk fun _ =>
  (Rich.Data.emojiBlob.splitOn "\n").foldl (init := {}) fun m line =>
    match line.splitOn "\t" with
    | [k, v] => m.insert k v
    | _ => m

namespace Emoji

/-- Look up an emoji by name. -/
def get? (name : String) : Option String := EMOJI.get.get? name

/-- Replace `:name:` / `:name-emoji:` / `:name-text:` codes with emoji (rich `_emoji_replace`).
Mirrors the regex `(:(\S*?)(?:(?:\-)(emoji|text))?:)`. -/
def replace (text : String) (defaultVariant : Option EmojiVariant := none) : String := Id.run do
  if !hasChar text ':' then return text
  let defaultCode := (defaultVariant.map EmojiVariant.selector).getD ""
  let cs := text.toList.toArray
  let n := cs.size
  let mut out := ""
  let mut i := 0
  while i < n do
    let c := cs[i]!
    if c != ':' then
      out := out.push c
      i := i + 1
      continue
    -- find the shortest run of non-space chars ending in ':'
    let mut j := i + 1
    let mut matched := false
    while j < n && !isPySpace cs[j]! do
      if cs[j]! == ':' then
        let inner := String.ofList (cs.extract (i + 1) j).toList
        -- optional -emoji / -text suffix
        let (name, variant) :=
          if inner.endsWith "-emoji" then ((inner.dropEnd 6).toString, some EmojiVariant.emoji)
          else if inner.endsWith "-text" then ((inner.dropEnd 5).toString, some EmojiVariant.text)
          else (inner, none)
        match get? name.toLower with
        | some e =>
          out := out ++ e ++ ((variant.map EmojiVariant.selector).getD defaultCode)
        | none => out := out ++ String.ofList (cs.extract i (j + 1)).toList
        i := j + 1
        matched := true
        break
      j := j + 1
    if !matched then
      out := out.push c
      i := i + 1
  return out

end Emoji
end Rich
