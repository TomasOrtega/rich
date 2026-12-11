from harness import case, main
from rich.screen import Screen
from rich.style import Style
from rich.text import Text


@case("screen_basic", width=20, height=5)
def _(c):
    c.print(Screen("Hello", "World"))
    c.print(Screen())


@case("screen_style", width=20, height=4)
def _(c):
    c.print(Screen("styled", style="on blue"))
    c.print(Screen(Text("text", style="bold"), style=Style(color="red")))
    c.print(Screen("empty style", style=""))


@case("screen_application_mode", width=16, height=4)
def _(c):
    c.print(Screen("a\nb", application_mode=True))
    c.print(Screen("styled", style="on green", application_mode=True))


@case("screen_overflow", width=12, height=3)
def _(c):
    c.print(Screen("\n".join(f"line {i}" for i in range(6))))
    c.print(Screen("a long line that wraps around the narrow screen"))
    c.print(Screen("中文字符的标签很宽中文"))


@case("screen_context", width=20, height=4)
def _(c):
    with c.screen() as screen:
        screen.update("hi")
        screen.update(Text("x"), style="on red")
        screen.update("one", "two")
        screen.update()
    with c.screen(hide_cursor=False, style="on blue") as screen:
        screen.update("blue screen")
    with c.screen(style="bold") as screen:
        pass


@case("screen_not_terminal", width=20, height=3, force_terminal=False)
def _(c):
    with c.screen() as screen:
        screen.update("not a terminal")


if __name__ == "__main__":
    main()
