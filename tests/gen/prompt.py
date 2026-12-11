"""Parity cases for rich.prompt (Lean: tests/Parity/Prompt.lean)."""

import io

from harness import case, main
from rich.prompt import Confirm, FloatPrompt, IntPrompt, InvalidResponse, Prompt
from rich.text import Text


def show(c, value):
    c.print(Text(repr(value)))


@case("prompt_basic")
def _(c):
    show(c, Prompt.ask("Enter your [bold]name[/bold]", console=c, stream=io.StringIO("  Will  \n")))
    show(c, Prompt.ask(Text("Styled prompt", style="red"), console=c, stream=io.StringIO("x\n")))
    show(c, Prompt.ask(console=c, stream=io.StringIO("no prompt\n")))


@case("prompt_default")
def _(c):
    show(c, Prompt.ask("Name", console=c, default="Paul", stream=io.StringIO("")))
    show(c, Prompt.ask("Name", console=c, default="Paul", stream=io.StringIO("\n")))
    show(
        c, Prompt.ask("Name", console=c, default="Paul", show_default=False, stream=io.StringIO(""))
    )
    show(c, Prompt.ask("Name", console=c, stream=io.StringIO("")))


@case("prompt_choices", width=60)
def _(c):
    show(
        c,
        Prompt.ask(
            "Pick a colour",
            console=c,
            choices=["red", "green", "blue"],
            stream=io.StringIO("purple\nGREEN\n green \n"),
        ),
    )
    show(
        c,
        Prompt.ask(
            "Pick",
            console=c,
            choices=["red", "Green"],
            case_sensitive=False,
            stream=io.StringIO("GREEN\n"),
        ),
    )
    show(
        c,
        Prompt.ask(
            "Pick",
            console=c,
            choices=["a", "b"],
            show_choices=False,
            default="a",
            stream=io.StringIO("c\n\n"),
        ),
    )
    show(c, Prompt.ask("Pick", console=c, choices=["a", "b"], default="b", stream=io.StringIO("")))


@case("prompt_int", width=60)
def _(c):
    show(c, IntPrompt.ask("Age", console=c, stream=io.StringIO("abc\n1.5\n\n 42 \n")))
    show(c, IntPrompt.ask("Age", console=c, default=5, stream=io.StringIO("")))
    show(c, IntPrompt.ask("N", console=c, choices=["1", "2", "3"], stream=io.StringIO("4\n2\n")))
    show(c, IntPrompt.ask("N", console=c, stream=io.StringIO("+1_000\n")))
    show(c, IntPrompt.ask("N", console=c, stream=io.StringIO("1__0\n-007\n")))
    show(c, IntPrompt.ask("N", console=c, stream=io.StringIO("123456789012345678901234567890\n")))


@case("prompt_float", width=60)
def _(c):
    show(c, FloatPrompt.ask("Ratio", console=c, stream=io.StringIO("x\n1e3\n")))
    show(c, FloatPrompt.ask("Ratio", console=c, default=1.5, stream=io.StringIO("")))
    for s in [
        "  .5",
        "5.",
        "-inf",
        "NaN",
        "1_0.2_5",
        "0.1",
        "1e-400",
        "1e400",
        "infinity",
        "1e5_0",
    ]:
        show(c, FloatPrompt.ask("F", console=c, stream=io.StringIO(s + "\n")))
    show(c, FloatPrompt.ask("F", console=c, stream=io.StringIO("1._5\n._5\n.\n7\n")))


@case("prompt_confirm", width=60)
def _(c):
    show(c, Confirm.ask("Continue?", console=c, stream=io.StringIO("maybe\nY\n")))
    show(c, Confirm.ask("Continue?", console=c, default=True, stream=io.StringIO("")))
    show(c, Confirm.ask("Continue?", console=c, default=False, stream=io.StringIO("")))
    show(c, Confirm.ask("Continue?", console=c, default=False, stream=io.StringIO(" n \n")))
    show(
        c,
        Confirm.ask(
            "Continue?",
            console=c,
            show_choices=False,
            show_default=False,
            default=True,
            stream=io.StringIO("yes\nN\n"),
        ),
    )
    show(
        c,
        Confirm.ask(
            "Seguir?", console=c, choices=["s", "n"], default=True, stream=io.StringIO("y\nS\n")
        ),
    )


class EvenPrompt(IntPrompt):
    validate_error_message = "[red]Not a number"
    prompt_suffix = " > "

    def process_response(self, value):
        n = super().process_response(value)
        if n % 2:
            raise InvalidResponse("[prompt.invalid]Number must be [b]even[/b]")
        return n


@case("prompt_custom", width=60)
def _(c):
    show(c, EvenPrompt.ask("Even", console=c, stream=io.StringIO("x\n3\n4\n")))
    show(c, EvenPrompt.ask("Even", console=c, default=2, stream=io.StringIO("")))


if __name__ == "__main__":
    main()
