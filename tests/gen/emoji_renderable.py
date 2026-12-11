"""Parity cases for rich.emoji.Emoji (Lean: tests/Parity/EmojiRenderable.lean)."""

from harness import case, main
from rich.emoji import Emoji, NoEmoji
from rich.style import Style
from rich.text import Text


@case("emojir_basic")
def _(c):
    c.print(Emoji("smile"))
    c.print(Emoji("thumbs_up", style="bold red"))
    c.print(Emoji("heart", variant="text"))
    c.print(Emoji("heart", variant="emoji"))
    c.print(Emoji("rocket", style=Style(bgcolor="blue")))
    c.print("after")


@case("emojir_misc", width=30)
def _(c):
    e = Emoji("vampire", variant="emoji")
    c.print(Text(repr(e)))
    c.print(Text(str(e)))
    c.print(Text(Emoji.replace("hi :wave: :not_an_emoji: :heart-text:")))
    try:
        Emoji("not_an_emoji")
    except NoEmoji as err:
        c.print(Text(str(err)))
    try:
        Emoji("it's")
    except NoEmoji as err:
        c.print(Text(str(err)))
    c.print(Emoji("smile"), Emoji("star"))


if __name__ == "__main__":
    main()
