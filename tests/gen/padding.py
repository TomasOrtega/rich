from harness import case, main
from rich.padding import Padding
from rich.text import Text


@case("padding_basic", width=30)
def _(c):
    c.print(Padding("Hello, World", 1))
    c.print(Padding("Hello", (1, 4)))
    c.print(Padding("Hello", (0, 1, 2, 3), style="on blue"))


@case("padding_noexpand", width=30)
def _(c):
    c.print(Padding("Hi there", 2, expand=False, style="red on white"))
    c.print(Padding.indent("Indented text that wraps around the narrow width", 6))


@case("padding_nested", width=24)
def _(c):
    c.print(Padding(Padding(Text("Nested [not markup]", style="bold"), (1, 2), style="on red"), 1))
    c.print(Padding("x" * 40, (0, 3)))
    c.print(Padding("", 1, style="on green"))


if __name__ == "__main__":
    main()
