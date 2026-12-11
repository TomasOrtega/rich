"""Core parity cases: markup, styles, colors, text wrapping/justification, containers, console.print."""

from harness import case, main
from rich.align import Align
from rich.console import Group, NewLine
from rich.constrain import Constrain
from rich.containers import Renderables
from rich.style import Style
from rich.styled import Styled
from rich.text import Text
from rich.theme import Theme

LOREM = (
    "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor "
    "incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud "
    "exercitation ullamco laboris nisi ut aliquip ex ea commodo consequat."
)


@case("core_markup_basic")
def _(c):
    c.print("Hello, [bold magenta]World[/bold magenta]!")
    c.print("[italic green]italic green[/] and [bold white on blue] bold on blue [/]")
    c.print(
        "[#ff8800]truecolor[/] [color(39)]256[/] [rgb(10,20,30)]rgb[/] [bright_red on grey23]named[/]"
    )
    c.print("[bold]bold [italic]both[/italic] bold[/bold] plain")
    c.print(
        "[b]b[/b] [i]i[/i] [u]u[/u] [s]s[/s] [d]d[/d] [r]r[/r] [o]o[/o] [uu]uu[/uu] [blink]bl[/] [blink2]b2[/] [conceal]c[/] [frame]f[/] [encircle]e[/]"
    )
    c.print("[not bold]nb[/] [bold not italic]x[/]")


@case("core_markup_escape")
def _(c):
    c.print(r"escaped \[bold] not a tag")
    c.print(r"double \\[bold]bold after backslash[/bold]")
    c.print("unknown [foo] tag and [1, 2, 3] list")
    c.print("unclosed [bold]tag runs to end")
    c.print("[link=https://example.com]a link[/link] after")


@case("core_emoji")
def _(c):
    c.print(":smile: :thumbs_up: :red_heart: :not_an_emoji: :+1:")
    c.print(":smile-text: :smile-emoji: a:b:c")


@case("core_emoji_off", emoji=False)
def _(c):
    c.print(":smile: stays")


@case("core_wrap", width=40)
def _(c):
    c.print(LOREM)
    c.print("averyveryveryveryveryverylongwordthatdoesnotfitinthewidthatall and more")


@case("core_justify", width=40)
def _(c):
    for j in ["left", "center", "right", "full"]:
        c.print(LOREM, justify=j)


@case("core_overflow", width=20)
def _(c):
    word = "supercalifragilisticexpialidocious"
    for o in ["fold", "crop", "ellipsis"]:
        c.print(word, overflow=o)
    c.print(word, no_wrap=True, overflow="ellipsis")


@case("core_cjk", width=12)
def _(c):
    c.print("こんにちは世界、ありがとう")
    c.print("abc 中文字符 def 😀😀 ghi")
    c.print("👩‍👩‍👧 family ❤️ heart")


@case("core_text_api")
def _(c):
    t = Text("Hello World", style="bold")
    t.stylize("red", 0, 5)
    t.stylize("on blue", -5)
    c.print(t)
    t2 = Text.assemble("plain ", ("styled", "green"), " ", Text("text", style="italic"))
    c.print(t2)
    t3 = Text("the quick brown fox jumps over the lazy dog")
    t3.highlight_words(["quick", "lazy", "fox"], "bold yellow")
    c.print(t3)
    t4 = Text("tabs\tand\tmore\ttabs")
    c.print(t4)
    t5 = Text.from_markup("[red]red[/red] then [blue]blue[/]")
    t5.append(" appended", style="underline")
    c.print(t5)
    c.print(Text("right", justify="right"))
    c.print(Text("center", justify="center", style="reverse"))


@case("core_text_divide")
def _(c):
    t = Text.from_markup("[bold]0123456789[/bold][red]abcdefghij[/red]")
    for line in t.divide([3, 7, 12, 15]):
        c.print(line)
    for line in Text.from_markup("a\n[green]b\nc[/green]\n").split("\n"):
        c.print(line)


@case("core_indent_guides")
def _(c):
    code = "def f(x):\n    if x:\n        return 1\n\n    return 2\n"
    c.print(Text(code).with_indent_guides())


@case("core_styles_print")
def _(c):
    c.print("styled whole", style="bold red on white")
    c.print("one", "two", "three", sep=" | ", end=" END\n")
    c.print("width limited " * 5, width=30)
    c.print()
    c.print("x", end="")
    c.print("y")
    c.print(str(Style.parse("bold italic #123456 on color(200)")))


@case("core_color_256", color_system="256")
def _(c):
    c.print(
        "[#ff8800]orange[/] [#123456]dark[/] [#808080]gray[/] [rgb(255,0,0)]red[/] [color(200)]n[/] [red]std[/]"
    )


@case("core_color_standard", color_system="standard")
def _(c):
    c.print(
        "[#ff8800]orange[/] [#123456]dark[/] [#808080]gray[/] [color(200)]n[/] [bright_cyan]bc[/]"
    )


@case("core_color_windows", color_system="windows")
def _(c):
    c.print("[#ff8800]orange[/] [color(200)]n[/] [red]r[/] [bright_red]br[/]")


@case("core_color_none", color_system=None)
def _(c):
    c.print("[bold red]no color system[/]")


@case("core_no_color", no_color=True)
def _(c):
    c.print("[bold red on blue]bold stays, colors go[/]")


@case("core_align", width=30)
def _(c):
    c.print(Align("left", "left"))
    c.print(Align("center", "center", style="on blue"))
    c.print(Align("right", "right"))
    c.print(Align.center("multi\nline text"))
    c.print(Align("pad off", "center", pad=False))
    c.print(Align("v", "center", vertical="middle", height=3))
    c.print("justified", justify="center")


@case("core_containers", width=30)
def _(c):
    c.print(Group("one", Text("two", style="bold"), "[i]three[/i]"))
    c.print(Styled("styled group", "underline green"))
    c.print(Constrain(Text("constrained to ten cells wide"), 10))
    c.print(Renderables(["a", "b"]))
    c.print(NewLine(2))
    c.print("after newlines")


@case("core_theme")
def _(c):
    c.push_theme(Theme({"warning": "bold yellow", "danger": "bold red on white"}))
    c.print("[warning]warning[/warning] [danger]danger[/] [repr.number]42[/]")
    c.print("styled by theme name", style="warning")
    c.pop_theme()
    c.print("[repr.str]'string'[/]")


@case("core_soft_wrap", width=20, soft_wrap=True)
def _(c):
    c.print("this line is longer than twenty cells and is not wrapped")


@case("core_new_line_start")
def _(c):
    c.print("a\nb", new_line_start=True)
    c.print("single", new_line_start=True)


@case("core_tab_size", tab_size=4)
def _(c):
    c.print("a\tb\tc")
    c.print(Text("x\ty", tab_size=2))


@case("core_out")
def _(c):
    c.out("raw", "[bold]not markup[/bold]", 123)


if __name__ == "__main__":
    main()
