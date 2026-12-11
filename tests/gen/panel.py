import io

from harness import case, main
from rich import box
from rich.align import Align
from rich.padding import Padding
from rich.panel import Panel
from rich.text import Text


class AsciiIO(io.StringIO):
    @property
    def encoding(self):
        return "ascii"


@case("panel_basic", width=40)
def _(c):
    c.print(Panel("Hello, World"))
    c.print(Panel("Hello\nWorld\nmulti-line content"))
    c.print(Panel(Text("Some styled text", style="bold magenta")))


@case("panel_fit", width=40)
def _(c):
    c.print(Panel.fit("Hello"))
    c.print(Panel.fit("Hello\nWorld, longer line"))
    c.print(Panel("Not expanded", expand=False))


@case("panel_title", width=40)
def _(c):
    c.print(Panel("Body", title="Title"))
    c.print(Panel("Body", title="Left", title_align="left"))
    c.print(Panel("Body", title="Right", title_align="right"))
    c.print(Panel("Body", subtitle="Sub"))
    c.print(Panel("Body", subtitle="Sub left", subtitle_align="left"))
    c.print(
        Panel("Body", subtitle="Sub right", subtitle_align="right", title="T", title_align="left")
    )


@case("panel_title_styles", width=40)
def _(c):
    c.print(Panel("Body", title="[bold red]Markup[/] title", border_style="green"))
    c.print(
        Panel(
            "Body",
            title=Text("Text title", style="italic blue"),
            subtitle=Text("sub", style="on red"),
            border_style="yellow",
            style="on black",
        )
    )
    c.print(Panel("Body", title="tab\there\nnewline"))
    c.print(Panel("Body", title="[]"))
    c.print(Panel("Body", title=Text("")))


@case("panel_title_fit", width=40)
def _(c):
    c.print(Panel.fit("x", title="A much longer title"))
    c.print(Panel.fit("content", subtitle="A much longer subtitle here"))
    c.print(Panel.fit("y", title="Exact", title_align="left"))
    c.print(Panel("a", title="This title is far too long to fit in the panel width", width=20))


@case("panel_boxes", width=30)
def _(c):
    for b in [
        box.ASCII,
        box.ASCII2,
        box.ASCII_DOUBLE_HEAD,
        box.SQUARE,
        box.SQUARE_DOUBLE_HEAD,
        box.MINIMAL,
        box.MINIMAL_HEAVY_HEAD,
        box.MINIMAL_DOUBLE_HEAD,
        box.SIMPLE,
        box.SIMPLE_HEAD,
        box.SIMPLE_HEAVY,
        box.HORIZONTALS,
        box.ROUNDED,
        box.HEAVY,
        box.HEAVY_EDGE,
        box.HEAVY_HEAD,
        box.DOUBLE,
        box.DOUBLE_EDGE,
        box.MARKDOWN,
    ]:
        c.print(Panel("box", box=b, title="t", subtitle="s"))


@case("panel_style", width=40)
def _(c):
    c.print(Panel("Styled panel", style="white on blue"))
    c.print(Panel("Border only", border_style="bold red"))
    c.print(
        Panel("[green]Both[/green]", style="italic", border_style="cyan on black", title="Title")
    )
    c.print(Panel(Text("Text\nlines", justify="right"), style="reverse"))


@case("panel_size", width=40)
def _(c):
    c.print(Panel("Fixed width", width=20))
    c.print(Panel("Fixed height", height=5))
    c.print(Panel("Height smaller than content\nline 2\nline 3\nline 4", height=4))
    c.print(Panel("h2", height=2))
    c.print(Panel("h1", height=1))
    c.print(Panel("w and h", width=12, height=6, title="Title"))
    c.print(Panel("Width bigger than console", width=60))
    c.print(Panel("print height"), height=5)


@case("panel_padding", width=40)
def _(c):
    c.print(Panel("No padding", padding=0))
    c.print(Panel("Pad 1", padding=1))
    c.print(Panel("Pad (1, 4)", padding=(1, 4)))
    c.print(Panel("Pad 4-tuple", padding=(0, 1, 2, 3), style="on red"))
    c.print(Panel.fit("Fit pad", padding=(2, 5)))
    c.print(Panel.fit("Fit nopad", padding=0, title="Title"))


@case("panel_highlight", width=50)
def _(c):
    c.print(Panel("Numbers 123 and 'strings' and [1, 2, 3] None True", highlight=True))
    c.print(Panel("No highlight 123 'str'", highlight=False))
    c.print(Panel.fit("fit 3.14 0x1F", highlight=True))


@case("panel_narrow_1", width=1)
def _(c):
    c.print(Panel("Hello", title="T"))
    c.print(Panel.fit("Hello"))


@case("panel_narrow_2", width=2)
def _(c):
    c.print(Panel("Hello", title="T"))
    c.print(Panel("Hello"))


@case("panel_narrow_3", width=3)
def _(c):
    c.print(Panel("Hello", title="Title", subtitle="S"))
    c.print(Panel("Hello"))


@case("panel_narrow_4", width=4)
def _(c):
    c.print(Panel("Hello", title="Title"))
    c.print(Panel("Hello", padding=0))


@case("panel_narrow_5", width=5)
def _(c):
    c.print(Panel("Hello", title="Title", subtitle="Subtitle"))
    c.print(Panel.fit("Hello world", title="T"))


@case("panel_narrow_8", width=8)
def _(c):
    c.print(Panel("Hello world wraps", title="Title", subtitle="Subtitle", subtitle_align="right"))
    c.print(Panel("你好世界", title="标题"))


@case("panel_cjk", width=30)
def _(c):
    c.print(Panel("你好世界，这是一个测试", title="标题", subtitle="副标题"))
    c.print(Panel.fit("日本語のテキスト", title="タイトル"))
    c.print(Panel("Mixed 中文 text with emoji :smiley:", title="😀 emoji"))
    c.print(Panel("x", title="这是一个非常长的标题文字", width=15))
    c.print(Panel("x", title="宽字符", title_align="left", width=11))


@case("panel_empty", width=30)
def _(c):
    c.print(Panel(""))
    c.print(Panel(Text("")))
    c.print(Panel.fit(""))
    c.print(Panel.fit("", title="Title"))
    c.print(Panel("", padding=0))
    c.print(Panel.fit("", padding=0))


@case("panel_nested", width=40)
def _(c):
    c.print(Panel(Panel("Inner"), title="Outer"))
    c.print(Panel.fit(Panel.fit("Inner fit", border_style="red"), title="Outer fit"))
    c.print(Panel(Panel(Panel("Deep", box=box.ASCII), box=box.DOUBLE), padding=0))
    c.print(Panel(Padding("Padded", (1, 3), style="on blue"), title="With Padding"))
    c.print(Panel.fit(Padding("Padded fit", 1)))
    c.print(Padding(Panel("Panel in padding"), (1, 2)))


@case("panel_align", width=40)
def _(c):
    c.print(Align.center(Panel.fit("Centered")))
    c.print(Align.right(Panel.fit("Right", title="Title")))
    c.print(Panel.fit("justify center"), justify="center")
    c.print(Panel(Align.center("Centered content"), title="x"))


@case("panel_safe_box", width=30, legacy_windows=True)
def _(c):
    c.print(Panel("heavy", box=box.HEAVY))
    c.print(Panel("rounded unsafe", safe_box=False))
    c.print(Panel("rounded safe", safe_box=True))


@case("panel_console_unsafe_box", width=30, legacy_windows=True, safe_box=False)
def _(c):
    c.print(Panel("heavy", box=box.HEAVY))
    c.print(Panel("forced safe", box=box.HEAVY, safe_box=True))


@case("panel_ascii", width=30)
def _(c):
    c.file = AsciiIO()
    c.print(Panel("ascii only", title="T"))
    c.print(Panel("ascii box", box=box.ASCII2))


@case("panel_standard_color", width=30, color_system="standard")
def _(c):
    c.print(Panel("standard", style="on #102030", border_style="#ff8800", title="[#00ff00]t"))


@case("panel_no_color", width=30, color_system=None)
def _(c):
    c.print(Panel("no color", style="on blue", border_style="red", title="T"))


@case("panel_wrap", width=30)
def _(c):
    c.print(Panel("This is a long line of text that should wrap inside the panel nicely"))
    c.print(Panel.fit("This is a long line of text that should wrap inside the panel nicely"))
    c.print(
        Panel(
            Text("No wrap text that is too long for the panel", no_wrap=True, overflow="ellipsis")
        )
    )


@case("panel_misc", width=40)
def _(c):
    c.print(Panel("pad and height", padding=1, height=6, title="T", subtitle="S"))
    c.print(Panel("fit with width", expand=False, width=30))
    c.print(Panel.fit("fit wide title", width=12, title="A title wider than width"))
    c.print(
        Panel(Text("end", end=""), title=Text("styled title", style="reverse"), title_align="right")
    )
    c.print(Panel("x" * 50, width=25, height=3))
    c.print(Panel("[bold]bold[/] markup", style="none", border_style="none"))
    c.print(Panel("narrow print"), width=12)


@case("panel_ascii_markdown", width=30)
def _(c):
    c.file = AsciiIO()
    c.print(Panel("markdown box", box=box.MARKDOWN, title="M"))
    c.print(Panel.fit("heavy", box=box.HEAVY))


if __name__ == "__main__":
    main()
