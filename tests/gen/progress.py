"""Golden cases for rich.progress (Lean: tests/Parity/Progress.lean).

All cases inject a deterministic clock (`Clock`: a settable time, or `Ticking`: advances on
every call) and use auto_refresh=False, so output (cursor movement included) is exact.
"""

import io
import os
import tempfile

from harness import case, main
from rich.highlighter import ReprHighlighter
from rich.progress import (
    BarColumn,
    DownloadColumn,
    FileSizeColumn,
    MofNCompleteColumn,
    Progress,
    ProgressColumn,
    RenderableColumn,
    SpinnerColumn,
    TaskProgressColumn,
    TextColumn,
    TimeElapsedColumn,
    TimeRemainingColumn,
    TotalFileSizeColumn,
    TransferSpeedColumn,
    track,
    wrap_file,
)
from rich.progress import open as progress_open
from rich.table import Column
from rich.text import Text


class Clock:
    def __init__(self, t=1000.0):
        self.t = t

    def __call__(self):
        return self.t

    def tick(self, dt):
        self.t += dt


class Ticking:
    """A clock advancing by `step` at every call (checks the order of get_time calls)."""

    def __init__(self, t=1000.0, step=0.25):
        self.t = t
        self.step = step

    def __call__(self):
        t = self.t
        self.t += self.step
        return t


def show(console, progress):
    console.print(progress.get_renderable())


@case("progress_benchmark", width=100)
def _(c):
    p = Progress(
        SpinnerColumn(),
        TextColumn("[progress.description]{task.description}"),
        BarColumn(),
        TaskProgressColumn(),
        TimeRemainingColumn(),
        console=c,
        auto_refresh=False,
        get_time=lambda: 1000.0,
    )
    for i in range(5):
        p.add_task(f"task {i}", total=100, completed=i * 20 + 7)
    c.print(p.get_renderable())


@case("progress_default_columns", width=80)
def _(c):
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock)
    a = p.add_task("Downloading", total=1000, completed=250)
    p.add_task("[bold]Processing", total=None)
    d = p.add_task("Done", total=50)
    p.add_task("Not started", start=False)
    f = p.add_task("Float", total=100.0, completed=33.3)
    show(c, p)
    for _ in range(4):
        clock.tick(2.0)
        p.advance(a, 50)
        p.advance(f, 1.5)
    p.update(d, completed=50)
    show(c, p)
    c.print(repr(p.finished), str(p.task_ids), str(len(p.tasks)), markup=False)


@case("progress_default_no_console_time", width=80)
def _(c):
    # get_time defaults to the console clock (fixed at 1000.0 in the harness)
    p = Progress(console=c, auto_refresh=False)
    p.add_task("one", total=10, completed=3)
    p.add_task("two", total=None)
    show(c, p)


@case("progress_spinner", width=60)
def _(c):
    clock = Clock()
    p = Progress(
        SpinnerColumn(),
        SpinnerColumn("line", style="red", speed=2.0),
        SpinnerColumn("arc", finished_text="[green]done"),
        SpinnerColumn(style=None),
        TextColumn("{task.description}"),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("running", total=10)
    p.add_task("finished", total=10)
    p.update(1, completed=10)
    for _ in range(5):
        show(c, p)
        clock.tick(0.13)
    p.columns[1].set_spinner("dots2", spinner_style="blue", speed=0.5)
    clock.tick(0.4)
    show(c, p)
    clock.tick(0.3)
    show(c, p)


@case("progress_text_column", width=80)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}", style="bold blue"),
        TextColumn(
            "[red]{task.completed}[/red]/{task.total}",
            justify="right",
            table_column=Column(width=12),
        ),
        TextColumn("[not markup] {task.fields[name]}", markup=False),
        TextColumn("{task.fields[name]} {task.completed} 0x1f", highlighter=ReprHighlighter()),
        TextColumn(
            "{task.description}", justify="center", table_column=Column(width=14, no_wrap=True)
        ),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("alpha", total=10, completed=3, name="first")
    p.add_task("beta beta beta beta", total=12.5, completed=2.25, name="second")
    p.add_task("[italic]gamma", total=None, name=None)
    show(c, p)


@case("progress_format_specs", width=160)
def _(c):
    clock = Clock()
    fmts = [
        "{task.completed:>8.2f}|",
        "{task.total}|",
        "{task.id:03d}|",
        "{task.description!r}|",
        "{task.description:*^12}|",
        "{task.fields[size]:,}|",
        "{task.percentage:.1f}%|",
        "{task.fields[name]!s:>6}|",
        "{{lit}}|",
        "{task.remaining}|",
        "{task.finished}|{task.started}|{task.visible}|",
        "{task.time_remaining}|",
        "{task.completed:+08.3f}|",
        "{task.fields[size]:_x}|{task.fields[size]:#o}|",
        "{task.percentage:e}|{task.percentage:.3g}|{task.percentage:.3}|",
        "{task.fields[ratio]:.1%}|{task.fields[flag]}|{task.fields[flag]:>3}|",
        "{task.description[0]}|{task.fields[name]:.2}|",
    ]
    p = Progress(
        *[TextColumn(f, markup=False) for f in fmts], console=c, auto_refresh=False, get_time=clock
    )
    p.add_task("alpha", total=10, completed=3, size=1234567, name="ab", ratio=0.4567, flag=True)
    p.add_task("βeta", total=7.5, completed=7.5, size=-42, name="longname", ratio=-0.5, flag=False)
    p.update(1, completed=7.5)
    p.add_task("gamma", total=None, completed=0, size=0, name="", ratio=1e-7, flag=1)
    clock.tick(3)
    p.advance(0, 2)
    show(c, p)
    p2 = Progress(
        "{task.fields}",
        "{task.speed}",
        "{task.elapsed}",
        "{task.start_time}|{task.stop_time}",
        "{task.finished_time}|{task.finished_speed}",
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    t = p2.add_task("x", total=4, a=1, b="two", c=3.5, d=None)
    clock.tick(1.5)
    p2.advance(t, 2)
    clock.tick(0.5)
    p2.advance(t, 2)
    show(c, p2)


@case("progress_barcol", width=90)
def _(c):
    clock = Clock(1000.3)
    p = Progress(
        TextColumn("{task.description}"),
        BarColumn(bar_width=None),
        BarColumn(
            bar_width=10,
            style="blue",
            complete_style="yellow",
            finished_style="green",
            pulse_style="magenta",
        ),
        BarColumn(bar_width=0),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("half", total=10, completed=5)
    p.add_task("odd", total=7, completed=3)
    p.add_task("done", total=10, completed=10)
    p.update(2, completed=10)
    p.add_task("not started", total=10, start=False)
    p.add_task("indeterminate", total=None)
    p.add_task("over", total=10, completed=25)
    p.add_task("negative", total=10, completed=-3)
    p.add_task("zero total", total=0)
    show(c, p)
    clock.tick(0.7)
    show(c, p)


@case("progress_expand", width=70)
def _(c):
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock, expand=True)
    p.add_task("expanding", total=10, completed=4)
    p.add_task("other task", total=3, completed=1)
    show(c, p)
    p2 = Progress(
        TextColumn("{task.description}"),
        BarColumn(bar_width=None, table_column=Column(ratio=2)),
        TextColumn("end", table_column=Column(ratio=1)),
        console=c,
        auto_refresh=False,
        get_time=clock,
        expand=True,
    )
    p2.add_task("ratio", total=10, completed=7)
    show(c, p2)


@case("progress_task_progress_column", width=80)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}"),
        TaskProgressColumn(),
        TaskProgressColumn(show_speed=True),
        TaskProgressColumn(
            text_format="{task.percentage:.2f}",
            text_format_no_percentage="n/a",
            justify="right",
            style="cyan",
        ),
        TaskProgressColumn(text_format="[bold]{task.completed}", markup=False),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    slow = p.add_task("slow", total=None)
    fast = p.add_task("fast", total=None)
    faster = p.add_task("faster", total=None)
    huge = p.add_task("huge", total=None)
    p.add_task("pct", total=200, completed=33)
    fin = p.add_task("fin", total=4)
    show(c, p)
    for _ in range(3):
        clock.tick(0.5)
        p.advance(slow, 1)
        p.advance(fast, 1500)
        p.advance(faster, 2500000)
        p.advance(huge, 7.5e12)
        p.advance(fin, 2)
    show(c, p)


@case("progress_time_columns", width=100)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}"),
        TimeElapsedColumn(),
        TimeRemainingColumn(),
        TimeRemainingColumn(compact=True),
        TimeRemainingColumn(elapsed_when_finished=True),
        TimeRemainingColumn(compact=True, elapsed_when_finished=True),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("not started", total=100, start=False)
    running = p.add_task("running", total=100)
    stopped = p.add_task("stopped", total=100)
    done = p.add_task("done", total=10)
    slow = p.add_task("slow", total=100000)
    nototal = p.add_task("no total", total=None)
    show(c, p)
    clock.tick(30.0)
    p.advance(running, 10)
    p.advance(slow, 1)
    p.advance(nototal, 5)
    clock.tick(45.5)
    p.advance(running, 20)
    p.advance(slow, 1)
    p.advance(done, 10)
    p.stop_task(stopped)
    clock.tick(90000.0)
    show(c, p)


@case("progress_filesize_columns", width=110)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}"),
        FileSizeColumn(),
        TotalFileSizeColumn(),
        DownloadColumn(),
        DownloadColumn(binary_units=True),
        TransferSpeedColumn(),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    sizes = [
        (0, 0),
        (1, 1),
        (999, 1000),
        (1000, 1500),
        (1500, 2048),
        (123456, 1234567),
        (5_000_000_000, 7_340_032_000),
        (2**40, 2**41),
        (3 * 10**24, 10**25),
    ]
    ids = []
    for completed, total in sizes:
        ids.append(p.add_task(f"{completed}/{total}", total=total, completed=completed))
    p.add_task("no total", total=None, completed=4096)
    show(c, p)
    for i, (completed, total) in enumerate(sizes):
        clock.tick(0.25)
        p.update(ids[i], advance=(total - completed) // 3 + 1)
    p.update(ids[1], completed=1)
    show(c, p)


@case("progress_mofn", width=60)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}"),
        MofNCompleteColumn(),
        MofNCompleteColumn(separator=" of "),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("a", total=10, completed=3)
    p.add_task("b", total=1000, completed=7)
    p.add_task("c", total=None, completed=12)
    p.add_task("d", total=5.9, completed=2.7)
    p.add_task("e", total=100, completed=-5)
    show(c, p)


@case("progress_speed", width=100)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}"),
        TextColumn("{task.speed!r}"),
        TransferSpeedColumn(),
        TimeRemainingColumn(),
        TaskProgressColumn(show_speed=True),
        console=c,
        auto_refresh=False,
        get_time=clock,
        speed_estimate_period=2.0,
    )
    a = p.add_task("ints", total=100)
    b = p.add_task("floats", total=10.0)
    d = p.add_task("update", total=1000)
    e = p.add_task("finish", total=6)
    for i in range(8):
        clock.tick(0.5)
        p.advance(a, i + 1)
        p.advance(b, 0.1 * (i + 1))
        p.update(d, completed=(i + 1) ** 3)
        if i < 3:
            p.advance(e, 2)
        if i % 3 == 0:
            show(c, p)
    p.update(a, total=200)
    show(c, p)


@case("progress_live", width=60)
def _(c):
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock)
    p.start()
    t1 = p.add_task("first", total=10)
    p.refresh()
    clock.tick(1.0)
    p.advance(t1, 3)
    p.refresh()
    p.print("a message above")
    t2 = p.add_task("second", total=None)
    clock.tick(1.0)
    p.update(t1, advance=7, refresh=True)
    c.print("[bold]console print[/bold]")
    p.update(t2, total=4, completed=4, refresh=True)
    p.stop()
    c.print("after")


@case("progress_live_context", width=50)
def _(c):
    clock = Clock()
    with Progress(
        TextColumn("{task.description}"),
        BarColumn(bar_width=20),
        console=c,
        auto_refresh=False,
        get_time=clock,
    ) as p:
        t = p.add_task("ctx", total=4)
        for _ in range(4):
            clock.tick(0.5)
            p.advance(t)
            p.refresh()
        p.remove_task(t)
        p.refresh()
        p.add_task("new", total=2, completed=1)


@case("progress_transient", width=60)
def _(c):
    clock = Clock()
    c.print("before")
    with Progress(console=c, auto_refresh=False, get_time=clock, transient=True) as p:
        t = p.add_task("transient", total=3)
        p.add_task("second line", total=3)
        for _ in range(3):
            clock.tick(1.0)
            p.advance(t)
            p.refresh()
    c.print("after")


@case("progress_not_interactive", width=60, force_interactive=False)
def _(c):
    clock = Clock()
    with Progress(console=c, auto_refresh=False, get_time=clock) as p:
        t = p.add_task("quiet", total=2)
        p.advance(t)
        p.refresh()
        p.print("printed")
        p.advance(t)
    c.print("end")


@case("progress_disable", width=60)
def _(c):
    clock = Clock()
    with Progress(console=c, auto_refresh=False, get_time=clock, disable=True) as p:
        t = p.add_task("hidden", total=2)
        p.advance(t)
        p.refresh()
    c.print("disabled progress printed nothing", repr(p.finished))
    show(c, p)


@case("progress_track", width=70)
def _(c):
    clock = Clock()
    with Progress(console=c, auto_refresh=False, get_time=clock) as p:
        total = 0
        for x in p.track([1, 2, 3, 4, 5], description="Tracking"):
            clock.tick(0.5)
            total += x
        t = p.add_task("reused", total=10)
        for _x in p.track(range(3), task_id=t, completed=4, total=6):
            clock.tick(0.25)
        for _x in p.track(iter([5, 6, 7]), description="iter"):
            clock.tick(0.5)
        for _x in p.track((x for x in [7, 8]), description="no len"):
            clock.tick(1.0)
    c.print("sum", total)


@case("progress_track_module", width=70)
def _(c):
    clock = Clock()
    acc = []
    for x in track(range(4), description="Working", console=c, auto_refresh=False, get_time=clock):
        clock.tick(1.0)
        acc.append(x)
    for _x in track(
        [1, 2, 3],
        description="",
        console=c,
        auto_refresh=False,
        get_time=clock,
        show_speed=False,
        transient=True,
    ):
        clock.tick(0.5)
    for _x in track(
        (i for i in range(3)),
        description="gen",
        console=c,
        auto_refresh=False,
        get_time=clock,
        complete_style="blue",
        style="white",
    ):
        clock.tick(2.0)
    for x in track(
        range(5), description="break", total=10, console=c, auto_refresh=False, get_time=clock
    ):
        clock.tick(1.0)
        if x == 2:
            break
    c.print(str(acc), markup=False)


def _data():
    return b"".join(b"line %04d " % i + b"x" * 80 + b"\n" for i in range(250))


def _tempfile():
    fd, path = tempfile.mkstemp()
    with os.fdopen(fd, "wb") as f:
        f.write(_data())
    return path


@case("progress_wrap_file", width=80)
def _(c):
    clock = Clock()
    data = _data()
    with wrap_file(
        io.BytesIO(data), total=len(data), console=c, auto_refresh=False, get_time=clock
    ) as f:
        clock.tick(1.0)
        f.read(5000)
        clock.tick(1.0)
        f.readline()
        f.read()
    p = Progress(
        TextColumn("{task.description}"),
        DownloadColumn(),
        TransferSpeedColumn(),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    with p:
        r = p.wrap_file(io.BytesIO(data), total=len(data), description="wrapped")
        for i, _line in enumerate(r):
            clock.tick(0.01)
            if i % 60 == 0:
                p.refresh()
        t = p.add_task("by id", total=1000)
        r2 = p.wrap_file(io.BytesIO(data[:1000]), task_id=t)
        r2.read(10)
        r2.readlines(300)
        p.refresh()


@case("progress_open_text", width=80)
def _(c):
    path = _tempfile()
    try:
        clock = Clock()
        p = Progress(
            TextColumn("{task.description}"),
            BarColumn(),
            DownloadColumn(),
            TransferSpeedColumn(),
            console=c,
            auto_refresh=False,
            get_time=clock,
        )
        with p:
            with p.open(path, description="text") as f:
                for i, _line in enumerate(f):
                    clock.tick(0.01)
                    if i % 50 == 0:
                        p.refresh()
            p.refresh()
            with p.open(path, "rt", description="read(n)") as f:
                clock.tick(0.1)
                f.read(100)
                p.refresh()
                f.read(10000)
                p.refresh()
                f.readline()
                f.read()
                p.refresh()
        with progress_open(path, console=c, auto_refresh=False, get_time=clock) as f:
            clock.tick(1.0)
            n = len(f.read())
        c.print("chars", n)
    finally:
        os.unlink(path)


@case("progress_open_binary", width=80)
def _(c):
    path = _tempfile()
    try:
        clock = Clock()
        p = Progress(
            TextColumn("{task.description}"),
            DownloadColumn(binary_units=True),
            TimeRemainingColumn(),
            console=c,
            auto_refresh=False,
            get_time=clock,
        )
        with p:
            with p.open(path, "rb", description="binary") as f:
                clock.tick(0.5)
                f.read(1000)
                p.refresh()
                clock.tick(0.5)
                f.readline()
                lines = f.readlines(400)
                p.refresh()
                clock.tick(0.5)
                for i, _line in enumerate(f):
                    if i == 100:
                        break
                p.refresh()
                f.read()
                p.refresh()
            c.print(len(lines))
        with progress_open(
            path,
            "rb",
            description="",
            console=c,
            auto_refresh=False,
            get_time=clock,
            transient=True,
        ) as f:
            f.read(3000)
    finally:
        os.unlink(path)


@case("progress_update_reset", width=90)
def _(c):
    clock = Clock()
    p = Progress(
        TextColumn("{task.description}"),
        TextColumn("{task.fields}"),
        BarColumn(bar_width=10),
        TaskProgressColumn(),
        TimeElapsedColumn(),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    a = p.add_task("a", total=10, x=1)
    b = p.add_task("b", total=10)
    clock.tick(5.0)
    p.update(a, completed=5, description="a renamed", x=2, y="new")
    p.update(b, total=20, advance=4, visible=True)
    show(c, p)
    p.update(b, visible=False)
    p.reset(a, start=False, total=30, completed=2, description="a reset", z=0)
    show(c, p)
    clock.tick(2.0)
    p.start_task(a)
    p.stop_task(b)
    p.update(b, visible=True)
    clock.tick(2.0)
    p.reset(b)
    show(c, p)
    p.remove_task(a)
    c.print(str(p.task_ids), repr(p.finished), markup=False)
    p.update(b, completed=10, total=10)
    c.print(repr(p.finished))
    show(c, p)


@case("progress_str_columns", width=80)
def _(c):
    clock = Clock()
    p = Progress(
        "[bold]{task.description}",
        "{task.completed}/{task.total}",
        BarColumn(bar_width=12),
        "[magenta]{task.percentage:>5.1f}%",
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("str columns", total=8, completed=3)
    p.add_task("[red]markup[/red] desc", total=8.0, completed=8)
    show(c, p)


class ClockColumn(ProgressColumn):
    max_refresh = 1.0

    def render(self, task):
        return Text(f"t={task.get_time():.2f}", style="yellow")


class PctColumn(ProgressColumn):
    def render(self, task):
        return f"[b]{task.percentage:.0f}[/b]"


@case("progress_custom_columns", width=90)
def _(c):
    clock = Clock()
    p = Progress(
        RenderableColumn(Text("fixed", style="green")),
        RenderableColumn(),
        RenderableColumn("[italic]markup str"),
        ClockColumn(),
        PctColumn(),
        TimeRemainingColumn(),
        TextColumn("{task.description}", table_column=Column(justify="right", width=12)),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    a = p.add_task("zero", total=100)
    b = p.add_task("moving", total=100, completed=1)
    show(c, p)
    clock.tick(0.4)
    p.update(a, total=0)
    p.advance(b, 1)
    show(c, p)
    clock.tick(0.7)
    show(c, p)
    clock.tick(0.4)
    show(c, p)


class HeaderProgress(Progress):
    def get_renderables(self):
        yield Text("== header ==", style="bold")
        yield self.make_tasks_table(self.tasks)
        yield "footer [dim]text[/dim]"


@case("progress_get_renderables", width=60)
def _(c):
    clock = Clock()
    p = HeaderProgress(console=c, auto_refresh=False, get_time=clock)
    p.add_task("custom layout", total=4, completed=1)
    show(c, p)
    p.start()
    p.advance(0)
    p.refresh()
    p.stop()
    c.print(p.make_tasks_table([t for t in p.tasks]))


@case("progress_ticking_clock", width=100)
def _(c):
    clock = Ticking()
    p = Progress(
        SpinnerColumn(),
        TextColumn("{task.description} {task.elapsed:.2f}"),
        BarColumn(),
        TaskProgressColumn(),
        TimeElapsedColumn(),
        TimeRemainingColumn(),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p.add_task("one", total=10)
    p.add_task("two", total=None)
    with p:
        for _ in range(3):
            p.advance(0, 2)
            p.update(1, advance=1)
            p.refresh()
    show(c, p)


@case("progress_narrow_wide", width=40)
def _(c):
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock)
    p.add_task("中文字符的标签很宽", total=10, completed=6)
    p.add_task("a rather long description that will not fit", total=10, completed=2)
    show(c, p)
    p2 = Progress(
        SpinnerColumn(),
        TextColumn("{task.description}"),
        BarColumn(),
        console=c,
        auto_refresh=False,
        get_time=clock,
    )
    p2.add_task("😀 emoji :smiley:", total=10, completed=5)
    show(c, p2)


@case("progress_color_systems", width=60, color_system="standard")
def _(c):
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock)
    p.add_task("standard", total=10, completed=4)
    p.add_task("pulse", total=None)
    show(c, p)


@case("progress_no_color", width=60, color_system=None)
def _(c):
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock)
    p.add_task("none", total=10, completed=4)
    p.add_task("pulse", total=None)
    show(c, p)


FMT_VALUES = [
    0,
    7,
    -42,
    1234567,
    255,
    10**20,
    0.0,
    -0.0,
    1.5,
    2.5,
    -3.75,
    1234.5678,
    1e-7,
    1e16,
    123456789.123,
    0.1,
    100.0,
    float("inf"),
    float("-inf"),
    float("nan"),
    True,
    False,
    None,
    "abc",
    "",
    "\u03b2eta",
]
FMT_SPECS = [
    "",
    ">8",
    "<8",
    "^9",
    "*^9",
    "=+9",
    "+",
    " ",
    "-",
    "08",
    "08.2f",
    ",",
    "_",
    ",.2f",
    ".0f",
    ".3f",
    "f",
    "F",
    "e",
    ".2e",
    "E",
    "g",
    ".3g",
    "G",
    "%",
    ".1%",
    ".3",
    ".0",
    "#x",
    "x",
    "X",
    "o",
    "b",
    "#b",
    "c",
    "n",
    "d",
    "s",
    ".2",
    "z.1f",
    "010,.1f",
    ">+10.3e",
    "#.0f",
    "#.0e",
    ".2%",
    "_x",
    "#o",
    "x<+#012_d",
    "^",
    "0>5",
    "07",
    ".1g",
    ",d",
    "_b",
    "+.1f",
    " .2e",
    "12",
    ".1",
    "z",
    "z.0f",
]
FORMAT_STRINGS = [
    "{task.description:>10}",
    "{",
    "}",
    "{{}}",
    "{task",
    "{task.nope}",
    "{0}",
    "{}",
    "{x}",
    "{task.fields[nope]}",
    "{task.fields[name]!x}",
    "{task.description!a}",
    "{task.fields[n]:{task.fields[n]}}",
    "{task.fields[n]:{task.fields[name]}}",
    "{task.completed:{task.fields[n]}.{task.fields[n]}f}",
    "{task.description[1]}",
    "{task.fields[name][0]}",
    "{task.description.x}",
    "{task.fields[n]!s:^7}",
    "a}}b{{c",
    "{task.percentage:.{task.fields[n]}}",
    "{task[0]}",
    "{task.fields[n]!r}",
    "{task.id!s:>3}",
    "{task.fields[f]:.2f}{task.fields[name]:>{task.fields[n]}}",
    "{task.description:{{}}}",
]


@case("progress_pyformat", width=120)
def _(c):
    lines = []
    for v in FMT_VALUES:
        for s in FMT_SPECS:
            try:
                r = format(v, s)
            except Exception:
                r = "ERR"
            lines.append(f"{v!r} {s!r} {r!r}")
    clock = Clock()
    p = Progress(console=c, auto_refresh=False, get_time=clock)
    p.add_task("d\u00e9sc", total=10, completed=4, name="N", n=5, f=2.345)
    task = p.tasks[0]
    for f in FORMAT_STRINGS:
        try:
            r = f.format(task=task)
        except Exception:
            r = "ERR"
        lines.append(f"{f!r} {r!r}")
    c.print("\n".join(lines), markup=False, soft_wrap=True)


if __name__ == "__main__":
    main()
