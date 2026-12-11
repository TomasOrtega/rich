"""Parity cases for rich._log_render and rich.logging (Lean: tests/Parity/Logging.lean).

Named logging_cases.py rather than logging.py so that it does not shadow the stdlib module.

Records get a fixed `created` time (and explicit pathname/lineno), since Lean has no frames.
Exceptions logged without rich tracebacks have no Python traceback (`exc_info=(type, value,
None)`), so their plain text is deterministic. For rich tracebacks, `Traceback.extract` is
replaced by a function returning an explicit Trace (the Lean record carries the Trace).
"""

import copy
import logging
import os
from datetime import datetime

from harness import case, main
from rich import pretty
from rich._log_render import LogRender
from rich.highlighter import NullHighlighter
from rich.logging import RichHandler
from rich.text import Text
from rich.traceback import Frame, Stack, Trace, Traceback

ROOT = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
os.chdir(ROOT)

APP = "tests/traceback_samples/app.py"
DT = datetime(2026, 1, 2, 3, 4, 5)
DT2 = datetime(2026, 1, 2, 3, 4, 6)
TS = DT.timestamp()
TS2 = DT2.timestamp()


def prep(
    trace,
    show_locals=False,
    locals_hide_dunder=True,
    locals_hide_sunder=False,
    locals_max_length=10,
    locals_max_string=80,
    locals_max_depth=None,
):
    for stack in trace.stacks:
        for frame in stack.frames:
            if frame.locals is not None:
                if not show_locals:
                    frame.locals = None
                else:
                    frame.locals = {
                        k: pretty.traverse(
                            v,
                            max_length=locals_max_length,
                            max_string=locals_max_string,
                            max_depth=locals_max_depth,
                        )
                        for k, v in frame.locals.items()
                        if not (locals_hide_dunder and k.startswith("__"))
                        and not (locals_hide_sunder and k.startswith("_"))
                    }
        for sub in stack.exceptions:
            prep(
                sub,
                show_locals,
                locals_hide_dunder,
                locals_hide_sunder,
                locals_max_length,
                locals_max_string,
                locals_max_depth,
            )
    return trace


def use_trace(trace):
    """Make `Traceback.from_exception` render `trace`."""

    def extract(
        cls,
        exc_type,
        exc_value,
        traceback,
        *,
        show_locals=False,
        locals_max_length=10,
        locals_max_string=80,
        locals_max_depth=None,
        locals_hide_dunder=True,
        locals_hide_sunder=False,
        _visited_exceptions=None,
    ):
        return prep(
            copy.deepcopy(trace),
            show_locals,
            locals_hide_dunder,
            locals_hide_sunder,
            locals_max_length,
            locals_max_string,
            locals_max_depth,
        )

    Traceback.extract = classmethod(extract)


def record(
    msg,
    level=logging.INFO,
    args=(),
    name="app",
    pathname="/srv/app/main.py",
    lineno=42,
    exc_info=None,
    created=TS,
    sinfo=None,
    **extra,
):
    r = logging.LogRecord(name, level, pathname, lineno, msg, args, exc_info, sinfo=sinfo)
    r.created = created
    for k, v in extra.items():
        setattr(r, k, v)
    return r


def exc(value, cause=None, context=None, notes=()):
    if cause is not None:
        value.__cause__ = cause
    if context is not None:
        value.__context__ = context
    for n in notes:
        value.add_note(n)
    return (type(value), value, None)


# --- LogRender ---------------------------------------------------------------------------


@case("log_render_basic", width=80)
def _(c):
    lr = LogRender()
    c.print(
        lr(
            c,
            [Text("Server starting")],
            log_time=DT,
            path="main.py",
            line_no=10,
            link_path="/srv/main.py",
        )
    )
    c.print(
        lr(
            c,
            [Text("Same second")],
            log_time=DT,
            path="main.py",
            line_no=11,
            link_path="/srv/main.py",
        )
    )
    c.print(
        lr(
            c,
            [Text("Next second"), Text("second renderable")],
            log_time=DT2,
            path="main.py",
            line_no=12,
        )
    )


@case("log_render_options", width=60)
def _(c):
    lr = LogRender(
        show_time=True, show_level=True, show_path=True, omit_repeated_times=False, level_width=6
    )
    c.print(lr(c, [Text("level as str")], log_time=DT, level="[bold]INFO", path="a.py"))
    c.print(
        lr(
            c,
            [Text("level as Text")],
            log_time=DT,
            level=Text("WARN", style="yellow"),
            path="a.py",
            line_no=0,
        )
    )
    c.print(lr(c, [Text("time format override " * 3)], log_time=DT, time_format="%H:%M", path=""))
    lr2 = LogRender(show_time=False, show_level=False, show_path=False)
    c.print(lr2(c, ["[i]markup string[/i]"], log_time=DT, path="ignored.py", line_no=3))
    lr3 = LogRender(
        time_format=lambda dt: Text(dt.strftime("%Y/%m/%d"), style="bold magenta"),
        level_width=None,
        show_level=True,
    )
    c.print(lr3(c, [Text("callable time")], log_time=DT, level="DEBUG"))
    c.print(lr3(c, [Text("callable time again")], log_time=DT2, level="DEBUG"))
    c.print(lr3(c, [Text("empty format falls back")], log_time=DT2, time_format="", level="X"))


# --- RichHandler -------------------------------------------------------------------------


@case("logging_handler_levels", width=100)
def _(c):
    h = RichHandler(console=c)
    for lvl in (logging.DEBUG, logging.INFO, logging.WARNING, logging.ERROR, logging.CRITICAL, 5):
        h.handle(record(f"message at level {lvl}", level=lvl))
    h.handle(record("a later message", created=TS2, lineno=0))


@case("logging_handler_highlight", width=100)
def _(c):
    h = RichHandler(console=c)
    h.handle(record("GET /index.html 200 in 3.5ms from 192.168.0.1 {'ok': True, 'n': None}"))
    h.handle(record("POST and DELETE and get, PATCH/PUT HEAD OPTIONS TRACE"))
    h.handle(record("no highlight here: 42 'str'", highlighter=None))
    h.handle(record("null highlighter 42 GET", highlighter=NullHighlighter()))
    h2 = RichHandler(console=c, keywords=["foo", "bar"], highlighter=NullHighlighter())
    h2.handle(record("foo bar GET baz 42"))
    h3 = RichHandler(console=c, keywords=[])
    h3.handle(record("GET nothing emphasized"))


@case("logging_handler_markup", width=100)
def _(c):
    h = RichHandler(console=c, markup=True)
    h.handle(record("[bold red]Alert![/] value=[green]42[/]"))
    h.handle(record("[bold]not markup here[/bold]", markup=False))
    h2 = RichHandler(console=c)
    h2.handle(record("[bold]plain by default[/bold]"))
    h2.handle(record("[italic]markup per record[/italic] GET", markup=True))


@case("logging_handler_options", width=100)
def _(c):
    RichHandler(console=c, show_time=False).handle(record("no time"))
    RichHandler(console=c, show_level=False).handle(record("no level"))
    RichHandler(console=c, show_path=False).handle(record("no path"))
    RichHandler(console=c, enable_link_path=False).handle(record("no link"))
    h = RichHandler(console=c, omit_repeated_times=False, log_time_format="%H:%M:%S")
    h.handle(record("time format one"))
    h.handle(record("time format two"))
    h2 = RichHandler(
        console=c, log_time_format=lambda dt: Text(dt.strftime("%d %b %Y"), style="green")
    )
    h2.handle(record("callable time format"))
    h2.handle(record("repeated callable time"))


@case("logging_handler_args", width=100)
def _(c):
    h = RichHandler(console=c)
    h.handle(record("%s has %d items (%.2f%%)", args=("cart", 3, 12.5)))
    h.handle(
        record(
            "repr %r, padded [%5s] [%-5s] [%05d] [%+d] %x %X %#o %e %g %c",
            args=("q", "ab", "cd", 42, 7, 255, 255, 8, 12345.678, 0.0001, 65),
        )
    )
    h.handle(record("no args keeps %d literally"))


@case("logging_handler_formatter", width=100)
def _(c):
    h = RichHandler(console=c)
    h.setFormatter(
        logging.Formatter(
            "%(name)s | %(levelname)-8s | %(module)s:%(lineno)d | %(message)s", datefmt="[%X]"
        )
    )
    h.handle(record("with a formatter", name="svc.db", pathname="/srv/app/db.py", lineno=7))
    h.handle(record("and the datefmt", name="svc.db", created=TS2))
    h2 = RichHandler(console=c)
    h2.setFormatter(logging.Formatter("%(asctime)s %(message)s", datefmt="%Y-%m-%d"))
    h2.handle(record("asctime in the message"))


@case("logging_handler_exc_plain", width=100)
def _(c):
    h = RichHandler(console=c)
    h.handle(record("simple failure", level=logging.ERROR, exc_info=exc(ValueError("boom"))))
    h.handle(
        record(
            "chained",
            level=logging.ERROR,
            exc_info=exc(
                KeyError("k"),
                context=exc(RuntimeError("second"), cause=ValueError("first"))[1],
                notes=["a note"],
            ),
        )
    )
    h.handle(record("no value", level=logging.ERROR, exc_info=exc(StopIteration())))
    h.handle(
        record(
            "stack info", sinfo='Stack (most recent call last):\n  File "x.py", line 1, in <module>'
        )
    )


@case("logging_handler_exc_group_plain", width=100)
def _(c):
    h = RichHandler(console=c)
    g = ExceptionGroup(
        "many", [ValueError("x"), ExceptionGroup("inner", [TypeError("y")]), OSError("z")]
    )
    h.handle(record("group", level=logging.ERROR, exc_info=(type(g), g, None)))


TRACE = Trace(
    [
        Stack(
            "ValueError",
            "result too large: 4.0",
            frames=[
                Frame(APP, 37, "<module>"),
                Frame(
                    APP,
                    21,
                    "main",
                    locals={"argv": ["app"], "result": 4.0, "_x": 1},
                    last_instruction=((21, 8), (21, 58)),
                ),
            ],
        )
    ]
)


@case("logging_handler_rich_traceback", width=100)
def _(c):
    use_trace(TRACE)
    h = RichHandler(console=c, rich_tracebacks=True)
    h.handle(
        record("it failed %s", args=("badly",), level=logging.ERROR, exc_info=exc(ValueError("x")))
    )
    h.handle(record("no exception, no traceback"))


@case("logging_handler_rich_traceback_options", width=100)
def _(c):
    use_trace(TRACE)
    h = RichHandler(
        console=c,
        rich_tracebacks=True,
        tracebacks_width=70,
        tracebacks_code_width=40,
        tracebacks_extra_lines=1,
        tracebacks_theme="monokai",
        tracebacks_word_wrap=False,
        tracebacks_show_locals=True,
        tracebacks_max_frames=4,
        locals_max_length=1,
        locals_max_string=3,
    )
    h.setFormatter(logging.Formatter("%(levelname)s %(message)s", datefmt="%H:%M"))
    h.handle(record("formatted %d", args=(1,), level=logging.ERROR, exc_info=exc(ValueError("x"))))


@case("logging_handler_rich_traceback_suppress", width=100)
def _(c):
    use_trace(TRACE)
    h = RichHandler(console=c, rich_tracebacks=True, tracebacks_suppress=["tests"], show_path=False)
    h.handle(record("suppressed frames", level=logging.CRITICAL, exc_info=exc(ValueError("x"))))


@case("logging_handler_narrow", width=40)
def _(c):
    h = RichHandler(console=c)
    h.handle(
        record(
            "a long log message that has to wrap over several lines because the console is narrow",
            pathname="/a/very/long/path/to/some_module_name.py",
            lineno=1234,
        )
    )
    h.handle(record("x" * 70))


@case("logging_handler_custom_level", width=100)
def _(c):
    logging.addLevelName(25, "NOTICE")
    h = RichHandler(console=c)
    h.handle(record("custom level", level=25))
    h.handle(record("unnamed level", level=33))


# --- Logger ------------------------------------------------------------------------------


def fixed_records(pathname="app.py", lineno=7):
    old = logging.getLogRecordFactory()

    def factory(*args, **kwargs):
        r = old(*args, **kwargs)
        r.created = TS
        r.pathname = pathname
        r.lineno = lineno
        return r

    logging.setLogRecordFactory(factory)


@case("logging_logger", width=100)
def _(c):
    fixed_records()
    log = logging.getLogger("demo")
    log.setLevel(logging.INFO)
    log.addHandler(RichHandler(console=c))
    log.debug("hidden debug")
    log.info("visible info %s", "arg")
    log.warning("warning with GET")
    log.error("error")
    log.critical("critical")
    child = logging.getLogger("demo.child")
    child.info("from the child")
    child.setLevel(logging.ERROR)
    child.warning("filtered by the child level")
    child.error("child error")


@case("logging_logger_handlers", width=100)
def _(c):
    fixed_records()
    log = logging.getLogger("multi")
    log.setLevel(logging.DEBUG)
    log.addHandler(RichHandler(console=c, level=logging.WARNING, show_path=False))
    log.addHandler(RichHandler(console=c, show_time=False))
    log.info("only the second handler")
    log.warning("both handlers")
    log.propagate = False
    child = logging.getLogger("multi.sub")
    child.propagate = False
    child.addHandler(RichHandler(console=c, show_level=False))
    child.info("child handler only")


@case("logging_logger_exception", width=100)
def _(c):
    fixed_records()
    use_trace(TRACE)
    log = logging.getLogger("exc")
    log.addHandler(RichHandler(console=c, rich_tracebacks=True))
    try:
        raise ValueError("x")
    except ValueError:
        log.exception("caught %s", "it")
    log2 = logging.getLogger("exc2")
    log2.addHandler(RichHandler(console=c))
    log2.error("plain exception", exc_info=exc(ValueError("boom")))


if __name__ == "__main__":
    main()
