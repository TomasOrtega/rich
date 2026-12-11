from harness import case, main
from rich._spinners import SPINNERS
from rich.align import Align
from rich.console import Group
from rich.measure import Measurement
from rich.padding import Padding
from rich.spinner import Spinner
from rich.style import Style
from rich.text import Text


@case("spinner_all", width=60)
def _(c):
    for name in SPINNERS:
        s = Spinner(name, text=name)
        s.render(0.0)
        for t in (0.0, 0.25, 1.3, 7.77):
            c.print(s.render(t))


@case("spinner_print", width=40)
def _(c):
    c.print(Spinner("dots"))
    c.print(Spinner("dots", text="[bold]Loading[/bold] stuff", style="red"))
    c.print(Spinner("line", text=Text("Text object", style="blue"), style=Style(bold=True)))
    c.print(Spinner("arc", text="fast", speed=2.5))
    c.print(Spinner("earth", text="wide emoji frames"))
    c.print(Spinner("dots", text="a long status text that will need to wrap at this width"))


@case("spinner_frames", width=40)
def _(c):
    s = Spinner("dots", text="frames", style="cyan")
    for i in range(25):
        c.print(s.render(100.0 + i * 0.04))
    s2 = Spinner("bouncingBar", speed=0.5)
    for i in range(12):
        c.print(s2.render(i * 0.1))
    s3 = Spinner("star")
    s3.start_time = 50.0
    c.print(s3.render(10.0))
    c.print(s3.render(50.123))


@case("spinner_update", width=40)
def _(c):
    s = Spinner("dots", text="before")
    c.print(s.render(0.0))
    c.print(s.render(0.5))
    s.update(text="after [i]update[/i]", style="magenta", speed=3.0)
    c.print(s.render(0.6))
    c.print(s.render(0.7))
    c.print(s.render(1.0))
    s.update(text="", style=None)
    c.print(s.render(1.2))
    s.update(text=Text("text object", style="green"))
    c.print(s.render(1.3))
    s.update(speed=0.5)
    c.print(s.render(1.4))
    c.print(s.render(2.0))


@case("spinner_renderable_text", width=40)
def _(c):
    c.print(Spinner("dots", text=Group("line one", "line two")))
    c.print(Spinner("line", text=Padding("padded", (0, 2), style="on blue"), style="yellow"))
    c.print(Spinner("dots", text=Align.right("right")))
    s = Spinner("pong", text=Group("a long text inside a group that will wrap", "short"))
    c.print(s)


@case("spinner_renderable_narrow", width=12)
def _(c):
    c.print(Spinner("dots", text=Group("a long text inside a group that will wrap")))
    c.print(Spinner("shark", text=Group("wrap me please")))
    c.print(Spinner("dots", text="plain text wraps here"))


@case("spinner_measure", width=40)
def _(c):
    for s in (
        Spinner("dots"),
        Spinner("dots", text="hello world"),
        Spinner("pong", text="x"),
        Spinner("dots", text=Group("group text", "more")),
        Spinner("material"),
    ):
        m = Measurement.get(c, c.options, s)
        c.print(f"{m.minimum} {m.maximum}")
    m = Measurement.get(c, c.options.update_width(8), Spinner("dots", text="hello world"))
    c.print(f"{m.minimum} {m.maximum}")


@case("spinner_unknown", width=40)
def _(c):
    try:
        Spinner("not-a-spinner")
    except KeyError as e:
        c.print(e.args[0], markup=False)


if __name__ == "__main__":
    main()
