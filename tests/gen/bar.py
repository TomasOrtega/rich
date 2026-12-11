import io

from harness import case, main
from rich.bar import Bar
from rich.measure import Measurement


@case("bar_basic", width=40)
def _(c):
    c.print(Bar(100, 0, 100))
    c.print(Bar(100, 0, 50))
    c.print(Bar(100, 25, 75))
    c.print(Bar(100, 50, 100))
    c.print(Bar(100, 0, 0))
    c.print(Bar(100, 60, 40))
    c.print(Bar(100, -10, 200))


@case("bar_eighths", width=40)
def _(c):
    for i in range(17):
        c.print(Bar(16, i / 2.0, 16 - i / 3.0, width=10))
    for i in range(9):
        c.print(Bar(80, i, 40 + i, width=10))


@case("bar_width_colors", width=40)
def _(c):
    c.print(Bar(10, 2, 7, width=20, color="red"))
    c.print(Bar(10, 2, 7, width=20, color="magenta", bgcolor="blue"))
    c.print(Bar(10, 2.5, 7.25, width=13, color="#ff8800", bgcolor="rgb(10,20,30)"))
    c.print(Bar(10, 0, 10, width=60, color="green"))
    c.print(Bar(3, 1, 2, width=7))
    c.print(Bar(1.0, 0.1, 0.9))


@case("bar_narrow", width=5)
def _(c):
    c.print(Bar(100, 10, 90))
    c.print(Bar(100, 33, 66, width=3))


@case("bar_measure", width=40)
def _(c):
    for b in (Bar(10, 0, 5), Bar(10, 0, 5, width=12), Bar(10, 0, 5, width=60)):
        m = Measurement.get(c, c.options, b)
        c.print(f"{m.minimum} {m.maximum}")


if __name__ == "__main__":
    main()
