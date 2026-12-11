import tests.Harness
import Rich.EmojiRenderable

namespace Tests.Parity.EmojiRenderable
open Rich

/-! Mirrors tests/gen/emoji_renderable.py. -/

def cases : Array Case := #[
  { name := "emojir_basic", run := fun c => do
      c.print (Emoji.new! "smile")
      c.print (Emoji.new! "thumbs_up" (style := "bold red"))
      c.print (Emoji.new! "heart" (variant := some .text))
      c.print (Emoji.new! "heart" (variant := some .emoji))
      c.print (Emoji.new! "rocket" (style := .style (Style.new (bgcolor := some (Color.parse! "blue")))))
      c.print "after" },
  { name := "emojir_misc", width := 30, run := fun c => do
      let e := Emoji.new! "vampire" (variant := some .emoji)
      c.print (Text.new e.repr)
      c.print (Text.new (toString e))
      c.print (Text.new (Emoji.replace "hi :wave: :not_an_emoji: :heart-text:"))
      match Emoji.new "not_an_emoji" with
      | .error err => c.print (Text.new err.message)
      | .ok _ => pure ()
      match Emoji.new "it's" with
      | .error err => c.print (Text.new err.message)
      | .ok _ => pure ()
      c.printAll #[Emoji.new! "smile", Emoji.new! "star"] }
]

end Tests.Parity.EmojiRenderable
