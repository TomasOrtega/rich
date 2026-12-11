import io

from harness import case, main
from rich.measure import Measurement
from rich.progress_bar import ProgressBar
from rich.style import Style


class AsciiIO(io.StringIO):
    encoding = "ascii"


def standard_bars(c):
    c.print(ProgressBar(total=100, completed=0, width=30))
    c.print(ProgressBar(total=100, completed=33, width=30))
    c.print(ProgressBar(total=100, completed=50, width=30))
    c.print(ProgressBar(total=100, completed=51, width=30))
    c.print(ProgressBar(total=100, completed=100, width=30))
    c.print(ProgressBar(total=100, completed=150, width=30))
    c.print(ProgressBar(total=100, completed=-5, width=30))


@case("progress_bar_basic", width=40)
def _(c):
    standard_bars(c)


@case("progress_bar_partial", width=40)
def _(c):
    for i in range(0, 41):
        c.print(ProgressBar(total=40, completed=i, width=20))
    c.print(ProgressBar(total=7, completed=3.3, width=17))
    c.print(ProgressBar(total=0, completed=0, width=10))
    c.print(ProgressBar(total=0.5, completed=0.25, width=10))


@case("progress_bar_width", width=40)
def _(c):
    c.print(ProgressBar(total=100, completed=40))
    c.print(ProgressBar(total=100, completed=40, width=60))
    c.print(ProgressBar(total=100, completed=40, width=0))
    c.print(ProgressBar(total=100, completed=40, width=1))
    c.print(ProgressBar(total=100, completed=40, width=2))


@case("progress_bar_styles", width=40)
def _(c):
    kw = dict(
        style="blue",
        complete_style="bold yellow",
        finished_style="green on white",
        pulse_style="red",
    )
    c.print(ProgressBar(total=100, completed=30, width=20, **kw))
    c.print(ProgressBar(total=100, completed=100, width=20, **kw))
    c.print(ProgressBar(total=100, completed=30, width=20, pulse=True, animation_time=0.0, **kw))
    c.print(
        ProgressBar(
            total=100,
            completed=30,
            width=20,
            style=Style(color="cyan"),
            complete_style=Style(bold=True),
        )
    )
    c.print(ProgressBar(total=None, width=20, style="none", pulse_style="none", animation_time=0.0))
    c.print(
        ProgressBar(total=None, width=20, style="on red", pulse_style="#00ff00", animation_time=0.0)
    )


@case("progress_bar_pulse", width=50)
def _(c):
    for t in (0.0, 0.05, 0.1, 0.5, 1.0, 1.234, 2.0, 10.0, 123.456):
        c.print(ProgressBar(pulse=True, width=45, animation_time=t))
    for t in (0.0, 0.3):
        c.print(ProgressBar(total=None, width=7, animation_time=t))
        c.print(ProgressBar(total=None, width=20, animation_time=t))
        c.print(ProgressBar(total=None, width=41, animation_time=t))
    c.print(ProgressBar(total=None, animation_time=-3.7))


@case("progress_bar_no_total", width=40)
def _(c):
    c.print(ProgressBar(total=None, completed=50, width=30, animation_time=0.0))
    p = ProgressBar(total=None, width=30, animation_time=0.0)
    p.update(10)
    c.print(p)
    p.update(10, total=20)
    c.print(p)
    p.update(20)
    c.print(p)


@case("progress_bar_standard_colors", width=40, color_system="standard")
def _(c):
    standard_bars(c)
    c.print(ProgressBar(total=None, width=30, animation_time=0.5))


@case("progress_bar_256_colors", width=40, color_system="256")
def _(c):
    standard_bars(c)
    c.print(ProgressBar(total=None, width=30, animation_time=0.5))


@case("progress_bar_no_color_system", width=40, color_system=None)
def _(c):
    standard_bars(c)
    c.print(ProgressBar(total=None, width=30, animation_time=0.5))


@case("progress_bar_no_color", width=40, no_color=True)
def _(c):
    standard_bars(c)
    c.print(ProgressBar(total=None, width=30, animation_time=0.5))


@case("progress_bar_legacy", width=40, legacy_windows=True)
def _(c):
    standard_bars(c)
    c.print(ProgressBar(total=None, width=30, animation_time=0.5))


@case("progress_bar_ascii", width=40)
def _(c):
    c.file = AsciiIO()
    standard_bars(c)
    c.print(ProgressBar(total=None, width=30, animation_time=0.5))


@case("progress_bar_measure", width=40)
def _(c):
    for p in (ProgressBar(), ProgressBar(width=12), ProgressBar(width=70)):
        m = Measurement.get(c, c.options, p)
        c.print(f"{m.minimum} {m.maximum}")
    p = ProgressBar(total=200, completed=50)
    c.print(repr(p.percentage_completed), markup=False)
    c.print(repr(ProgressBar(total=None).percentage_completed), markup=False)
    c.print(repr(ProgressBar(total=10, completed=20).percentage_completed), markup=False)
    c.print(repr(ProgressBar(total=3, completed=1).percentage_completed), markup=False)


if __name__ == "__main__":
    main()
