import sys

from harness import case, main
from rich.console import Group
from rich.live import Live
from rich.live_render import LiveRender
from rich.padding import Padding
from rich.progress_bar import ProgressBar
from rich.spinner import Spinner
from rich.status import Status
from rich.text import Text
from rich.tree import Tree


def ticking(c, start=1000.0, step=0.1):
    """Replace the console clock with one that advances on every call."""
    ticks = iter([start + i * step for i in range(10000)])
    c.get_time = lambda: next(ticks)


def tall(n):
    return "\n".join(f"line {i}" for i in range(n))


@case("live_basic", width=40)
def _(c):
    with Live("Hello", console=c, auto_refresh=False) as live:
        live.update("World")
        live.refresh()
        live.update(Text("Updated", style="bold"), refresh=True)
        live.update("[red]markup[/red] string", refresh=True)


@case("live_print_between", width=40)
def _(c):
    with Live(Text("line1\nline2"), console=c, auto_refresh=False) as live:
        c.print("printed 1")
        live.update("a\nb\nc", refresh=True)
        c.print("printed [bold]2[/]")
        live.update("short")
        c.print("printed before refresh: old content redrawn")
        live.refresh()
        c.print(Text("text object"), "and string")


@case("live_transient", width=40)
def _(c):
    with Live("transient\ncontent", console=c, auto_refresh=False, transient=True) as live:
        c.print("above")
        live.update("one line", refresh=True)


@case("live_no_initial", width=40)
def _(c):
    with Live(console=c, auto_refresh=False) as live:
        c.print("no renderable yet")
        live.update(Tree("tree"), refresh=True)
    live = Live(console=c, auto_refresh=False)
    live.start()
    live.start()
    live.stop()
    live.stop()


@case("live_overflow", width=30, height=5)
def _(c):
    with Live(tall(8), console=c, auto_refresh=False) as live:
        live.refresh()
        c.print("between")
    with Live(tall(8), console=c, auto_refresh=False, vertical_overflow="crop") as live:
        live.refresh()
        c.print("between")
    with Live(tall(8), console=c, auto_refresh=False, vertical_overflow="visible") as live:
        live.refresh()
        c.print("between")
    with Live(tall(5), console=c, auto_refresh=False, vertical_overflow="ellipsis") as live:
        live.update(tall(6), refresh=True)


@case("live_wide", width=20)
def _(c):
    with Live("a fairly long line of text that wraps at twenty", console=c, auto_refresh=False) as live:
        live.update("中文字符的标签很宽中文字符的标签很宽", refresh=True)
        c.print("x" * 30)
        live.update(Padding("padded", (1, 2), style="on blue"), refresh=True)


@case("live_screen", width=24, height=6)
def _(c):
    with Live("on the alt screen", console=c, auto_refresh=False, screen=True) as live:
        live.update("updated\nscreen", refresh=True)
        c.print("printed on alt screen")
        live.update(tall(10), refresh=True)


@case("live_nested", width=40)
def _(c):
    with Live("outer", console=c, auto_refresh=False) as outer:
        with Live("inner", console=c, auto_refresh=False) as inner:
            inner.update("inner 2", refresh=True)
            c.print("print while nested")
            outer.update("outer 2", refresh=True)
        outer.refresh()
        with Live("transient inner", console=c, auto_refresh=False, transient=True) as inner2:
            inner2.refresh()
        outer.refresh()


@case("live_get_renderable", width=40)
def _(c):
    n = [0]

    def get():
        n[0] += 1
        return f"call {n[0]}"

    with Live(console=c, auto_refresh=False, get_renderable=get) as live:
        live.refresh()
        c.print("printed")
        live.refresh()


@case("live_redirect", width=40)
def _(c):
    with Live("live display", console=c, auto_refresh=False) as live:
        print("from print")
        print("\x1b[1;31mansi bold red\x1b[0m plain \x1b[4munder\x1b[24mline")
        print("\x1b[38;5;208mcolor 208\x1b[0m \x1b[48;2;10;20;30mtruecolor bg\x1b[0m")
        print("\x1b]8;;http://example.org\x1b\\link\x1b]8;;\x1b\\ after")
        print("multi\nline")
        sys.stdout.write("partial ")
        sys.stdout.write("line\nand more\n")
        sys.stdout.write("unterminated [b]markup[/b]")
        sys.stdout.flush()
        print("to stderr", file=sys.stderr)
        print("carriage\rreturn")


@case("live_not_terminal", width=40, force_terminal=False)
def _(c):
    with Live("not a terminal", console=c, auto_refresh=False) as live:
        live.update("updated", refresh=True)
        c.print("printed")
    with Live("transient", console=c, auto_refresh=False, transient=True) as live:
        c.print("printed 2")


@case("live_render", width=30, height=5)
def _(c):
    lr = LiveRender(Text("one\ntwo\nthree"), style="bold")
    c.control(lr.position_cursor())
    c.print(lr)
    c.control(lr.position_cursor())
    c.control(lr.restore_cursor())
    lr.set_renderable("x")
    c.print(lr)
    c.control(lr.position_cursor())
    c.control(lr.restore_cursor())
    c.print(str(lr.last_render_height))
    lr3 = LiveRender(tall(10), vertical_overflow="crop")
    c.print(lr3)
    c.print(str(lr3.last_render_height))
    lr3.vertical_overflow = "ellipsis"
    c.print(lr3)
    c.print(str(lr3.last_render_height))
    lr3.vertical_overflow = "visible"
    c.print(lr3)
    c.print(str(lr3.last_render_height))
    c.control(lr3.position_cursor())
    c.print(LiveRender("", style="on red"))
    c.print(LiveRender(Text("styled"), style="italic red"))


@case("live_status", width=40)
def _(c):
    ticking(c)
    status = Status("Working...", console=c)
    status._live.auto_refresh = False
    status.start()
    status._live.refresh()
    status._live.refresh()
    status.update("Still working [bold]hard[/]")
    status._live.refresh()
    c.print("log line")
    status.update(spinner="arc", spinner_style="red", speed=2.0)
    status._live.refresh()
    status.update(speed=0.5)
    status._live.refresh()
    status._live.refresh()
    status.stop()


@case("live_status_console", width=30)
def _(c):
    ticking(c, start=5.0, step=0.37)
    status = c.status("[magenta]Loading[/]", spinner="bouncingBall", spinner_style="bold blue", speed=1.5)
    status._live.auto_refresh = False
    status.start()
    for _ in range(4):
        status._live.refresh()
    status.update(Group("group status", "second line"))
    status._live.refresh()
    status.update(spinner="dots", status=Text("text status", style="green"))
    status.stop()
    c.print(status.renderable)


@case("live_status_narrow", width=12)
def _(c):
    ticking(c)
    status = Status("a status message that wraps", console=c, spinner="material")
    status._live.auto_refresh = False
    status.start()
    status._live.refresh()
    status.update(Group("grouped text that wraps too"))
    status._live.refresh()
    status.stop()


@case("live_progress_like", width=40)
def _(c):
    state = {"done": 0, "time": 0.0}

    def get():
        bar = ProgressBar(total=10, completed=state["done"], width=20)
        pulse = ProgressBar(total=None, width=20, animation_time=state["time"])
        return Group(Text(f"{state['done']}/10"), bar, pulse)

    with Live(console=c, auto_refresh=False, get_renderable=get, transient=True) as live:
        for i in range(0, 11, 3):
            state["done"] = i
            state["time"] = i * 0.13
            live.refresh()
            if i == 6:
                c.print("[green]halfway[/green]")


@case("live_not_interactive", width=40, force_interactive=False)
def _(c):
    with Live("terminal, not interactive", console=c, auto_refresh=False) as live:
        live.update("updated", refresh=True)
        c.print("printed")


@case("live_status_style", width=40)
def _(c):
    ticking(c, start=0.0, step=0.05)
    status = Status("styles", console=c, spinner="toggle4")
    status._live.auto_refresh = False
    status.start()
    status._live.refresh()
    status.update(spinner_style="bold magenta")
    status._live.refresh()
    status.update(status="")
    status._live.refresh()
    status.update(spinner_style="")
    status._live.refresh()
    status.stop()


@case("live_print_style_justify", width=40)
def _(c):
    with Live("display line", console=c, auto_refresh=False) as live:
        c.print("printed red", style="red")
        c.print("right", justify="right")
        c.print("[b]both[/b]", style="on blue", justify="center")
        live.update("updated", refresh=True)


if __name__ == "__main__":
    main()
