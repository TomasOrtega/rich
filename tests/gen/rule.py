import io

from harness import case, main
from rich.panel import Panel
from rich.rule import Rule
from rich.style import Style
from rich.text import Text


class AsciiIO(io.StringIO):
    @property
    def encoding(self):
        return "ascii"


@case("rule_basic", width=40)
def _(c):
    c.print(Rule())
    c.print(Rule("Title"))
    c.rule()
    c.rule("Console rule")


@case("rule_align", width=40)
def _(c):
    c.print(Rule("Left", align="left"))
    c.print(Rule("Center", align="center"))
    c.print(Rule("Right", align="right"))
    c.rule("console left", align="left")
    c.rule("console right", align="right")


@case("rule_characters", width=40)
def _(c):
    c.print(Rule(characters="="))
    c.print(Rule("Title", characters="-="))
    c.print(Rule("Title", characters="abc", align="left"))
    c.print(Rule("Title", characters="abc", align="right"))
    c.print(Rule(characters="＝"))
    c.print(Rule("Wide", characters="＝"))
    c.print(Rule("Wide left", characters="＝", align="left"))
    c.print(Rule("Wide right", characters="＝", align="right"))
    c.rule("console chars", characters="*")


@case("rule_style", width=40)
def _(c):
    c.print(Rule(style="bold red"))
    c.print(Rule("[blue]Blue[/blue] title", style="green"))
    c.print(Rule(Text("Text title", style="italic magenta"), style="yellow"))
    c.print(Rule("No style", style=""))
    c.rule("[bold]console[/]", style="cyan")


@case("rule_end", width=30)
def _(c):
    c.print(Rule("Title", end=""))
    c.print(Rule("Title", end="!\n"))
    c.print(Rule(end=""))


@case("rule_long_title", width=30)
def _(c):
    c.print(Rule("This is a very long title that will not fit at all"))
    c.print(Rule("This is a very long title that will not fit at all", align="left"))
    c.print(Rule("This is a very long title that will not fit at all", align="right"))


@case("rule_narrow", width=10)
def _(c):
    for w in range(1, 10):
        c.print(Rule("Title"), width=w)
        c.print(Rule("Title", align="left"), width=w)
        c.print(Rule("Title", align="right"), width=w)
        c.print(Rule(), width=w)


@case("rule_cjk", width=30)
def _(c):
    c.print(Rule("你好世界"))
    c.print(Rule("你好世界", align="left"))
    c.print(Rule("你好世界", align="right"))
    c.print(Rule("这是一个非常长的标题文字它不适合", align="center"))
    c.print(Rule("你好", characters="═"))
    c.print(Rule("odd", characters="你"))
    c.print(Rule("你好", characters="你", align="left"))


@case("rule_cjk_odd", width=31)
def _(c):
    c.print(Rule("你好世界"))
    c.print(Rule("这是一个非常长的标题文字它不适合"))
    c.print(Rule("x", characters="你"))
    c.print(Rule(characters="你"))


@case("rule_newline_tab", width=40)
def _(c):
    c.print(Rule("line1\nline2"))
    c.print(Rule("tab\there"))
    c.print(Rule(""))


@case("rule_ascii", width=30)
def _(c):
    c.file = AsciiIO()
    c.print(Rule())
    c.print(Rule("Title"))
    c.print(Rule("Title", characters="="))
    c.print(Rule("Left", align="left"))


@case("rule_nested", width=40)
def _(c):
    c.print(Panel(Rule("In panel")))
    c.print(Panel.fit(Rule("Fit")))
    c.print(Panel("text", subtitle="x", title="y"))


@case("rule_highlight", width=40, highlight=True)
def _(c):
    c.print(Rule("Numbers 123 and 'str'"))


@case("rule_repr", width=80)
def _(c):
    t = Text("ab", style="bold")
    t.stylize(Style(italic=True), 0, 1)
    t.stylize("red", 1)
    c.print(repr(Rule(t, characters="=")), markup=False)
    c.print(repr(Rule("x")), markup=False)
    c.print(repr(Rule("it's")), markup=False)
    try:
        Rule(characters="")
    except ValueError as error:
        c.print(str(error), markup=False)


if __name__ == "__main__":
    main()
