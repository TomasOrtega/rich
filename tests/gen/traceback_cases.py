"""Parity cases for rich.traceback (Lean: tests/Parity/Traceback.lean).

Named traceback_cases.py rather than traceback.py so that it does not shadow the stdlib module.

Traces are built explicitly (Lean has no Python frames). Frame locals are given raw and
converted the way `Traceback.extract` does it (`prep`), so the result equals
`Traceback.from_exception` on a real exception with those locals. Source files live in
tests/traceback_samples and paths are relative to the repository root, which is the working
directory of both the Python and the Lean runs.
"""

import os

from harness import case, main
from rich import pretty
from rich.traceback import Frame, Stack, Trace, Traceback, _SyntaxError

ROOT = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
os.chdir(ROOT)

S = "tests/traceback_samples/"
APP = S + "app.py"


def prep(
    trace,
    show_locals=False,
    locals_hide_dunder=True,
    locals_hide_sunder=False,
    locals_max_length=10,
    locals_max_string=80,
    locals_max_depth=None,
):
    """Apply `Traceback.extract`'s treatment of frame locals to raw locals dicts."""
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


def tb(trace, **kw):
    keys = (
        "show_locals",
        "locals_hide_dunder",
        "locals_hide_sunder",
        "locals_max_length",
        "locals_max_string",
        "locals_max_depth",
    )
    prep(trace, **{k: kw[k] for k in keys if k in kw})
    return Traceback(trace=trace, **kw)


def main_frame(**kw):
    return Frame(APP, 21, "main", **kw)


def app_frames():
    return [
        Frame(APP, 37, "<module>"),
        Frame(APP, 21, "main", last_instruction=((21, 8), (21, 58))),
    ]


LOCALS = {
    "argv": ["app", "config.json"],
    "config": {"name": "demo", "values": [1, 2, 3], "verbose": True},
    "result": 4.0,
    "_hidden": "sunder",
    "__file__": "app.py",
    "long_text": "x" * 120,
    "many": list(range(30)),
    "nested": {"a": {"b": {"c": [1, 2, {"d": None}]}}},
}


@case("traceback_basic", width=100)
def _(c):
    c.print(tb(Trace([Stack("ValueError", "result too large: 4.0", frames=app_frames())])))


@case("traceback_default_width")
def _(c):
    c.print(tb(Trace([Stack("ValueError", "result too large: 4.0", frames=app_frames())])))


@case("traceback_no_frames", width=100)
def _(c):
    c.print(tb(Trace([Stack("KeyError", "'missing'")])))
    c.print(tb(Trace([Stack("StopIteration", "")])))
    c.print(tb(Trace([Stack("IO.Error.userError", "config file is invalid")])))


@case("traceback_notes", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ValueError",
                        "bad [value] 42",
                        notes=["first note", "second note with 'str' 3.5"],
                        frames=[main_frame()],
                    )
                ]
            )
        )
    )


@case("traceback_chain_cause", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack("RuntimeError", "could not compute", frames=[Frame(APP, 37, "<module>")]),
                    Stack(
                        "ValueError", "result too large: 4.0", is_cause=True, frames=[main_frame()]
                    ),
                ]
            )
        )
    )


@case("traceback_chain_context", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack("KeyError", "'x'", frames=[Frame(APP, 14, "compute")]),
                    Stack(
                        "ZeroDivisionError",
                        "division by zero",
                        is_cause=False,
                        frames=[Frame(APP, 33, "process")],
                    ),
                    Stack("OSError", "disk full", is_cause=True),
                ]
            )
        )
    )


@case("traceback_syntax_error", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "SyntaxError",
                        "invalid syntax",
                        syntax_error=_SyntaxError(
                            offset=12,
                            filename=S + "bad_syntax.py",
                            line="def broken(:\n",
                            lineno=1,
                            msg="invalid syntax",
                        ),
                    )
                ]
            )
        )
    )


@case("traceback_syntax_error_variants", width=80)
def _(c):
    # <stdin>: no file line; missing file: no file line; offset 0 and past the end
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "SyntaxError",
                        "x",
                        syntax_error=_SyntaxError(
                            offset=5,
                            filename="<stdin>",
                            line="1 +* 2",
                            lineno=1,
                            msg="invalid syntax",
                        ),
                    )
                ]
            )
        )
    )
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "SyntaxError",
                        "x",
                        syntax_error=_SyntaxError(
                            offset=0,
                            filename="missing.py",
                            line="    x = [1, 2",
                            lineno=3,
                            msg="'[' was never closed",
                        ),
                    )
                ]
            )
        )
    )
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "IndentationError",
                        "x",
                        syntax_error=_SyntaxError(
                            offset=40,
                            filename=S + "bad_syntax.py",
                            line="  pass  ",
                            lineno=2,
                            msg="unexpected indent",
                        ),
                    )
                ],
            ),
            width=50,
        )
    )
    # a syntax error raised from a frame, with notes
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "SyntaxError",
                        "x",
                        notes=["note one"],
                        frames=[main_frame()],
                        syntax_error=_SyntaxError(
                            offset=3,
                            filename=S + "bad_syntax.py",
                            line="def broken(:",
                            lineno=1,
                            msg="bad",
                        ),
                    )
                ]
            )
        )
    )


@case("traceback_locals", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ValueError",
                        "result too large: 4.0",
                        frames=[
                            main_frame(locals=dict(LOCALS), last_instruction=((21, 8), (21, 58)))
                        ],
                    )
                ]
            ),
            show_locals=True,
        )
    )


@case("traceback_locals_options", width=100)
def _(c):
    c.print(
        tb(
            Trace([Stack("ValueError", "v", frames=[main_frame(locals=dict(LOCALS))])]),
            show_locals=True,
            locals_hide_dunder=False,
            locals_hide_sunder=True,
            locals_max_length=3,
            locals_max_string=10,
        )
    )
    c.print(
        tb(
            Trace([Stack("ValueError", "v", frames=[main_frame(locals=dict(LOCALS))])]),
            show_locals=True,
            locals_hide_dunder=False,
            locals_max_depth=2,
            indent_guides=False,
        )
    )
    # locals given but show_locals off: not shown
    c.print(tb(Trace([Stack("ValueError", "v", frames=[main_frame(locals=dict(LOCALS))])])))
    # only hidden locals: no locals panel
    c.print(
        tb(
            Trace([Stack("ValueError", "v", frames=[main_frame(locals={"__x": 1})])]),
            show_locals=True,
        )
    )


@case("traceback_locals_overflow", width=60)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ValueError",
                        "v",
                        frames=[main_frame(locals={"s": "word " * 30, "t": "abc"})],
                    )
                ]
            ),
            show_locals=True,
            locals_overlow="ellipsis",
            locals_max_string=None,
        )
    )


@case("traceback_angle_filename", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "NameError",
                        "name 'y' is not defined",
                        frames=[
                            Frame("<string>", 1, "<module>", locals={"a": 1, "b": "two"}),
                            Frame("<stdin>", 3, "f"),
                            main_frame(),
                        ],
                    )
                ]
            ),
            show_locals=True,
        )
    )


@case("traceback_missing_file", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ImportError",
                        "cannot import name 'x'",
                        frames=[
                            Frame(S + "does_not_exist.py", 10, "load"),
                            main_frame(),
                        ],
                    )
                ]
            )
        )
    )


@case("traceback_max_frames", width=100)
def _(c):
    frames = [Frame(S + "deep.py", 4, "recurse") for _ in range(12)] + [
        Frame(S + "deep.py", 3, "recurse")
    ]
    c.print(
        tb(
            Trace([Stack("RecursionError", "maximum recursion depth exceeded", frames=frames)]),
            max_frames=6,
        )
    )


@case("traceback_max_frames_small", width=100)
def _(c):
    frames = [Frame(S + "deep.py", 4, "recurse") for _ in range(6)]
    # max_frames below 4 is raised to 4; 5 hides the middle frames too
    c.print(
        tb(
            Trace([Stack("RecursionError", "deep", frames=list(frames))]),
            max_frames=1,
            extra_lines=0,
        )
    )
    c.print(
        tb(
            Trace([Stack("RecursionError", "deep", frames=list(frames))]),
            max_frames=5,
            extra_lines=0,
        )
    )


@case("traceback_max_frames_unlimited", width=100)
def _(c):
    frames = [Frame(S + "deep.py", 4, "recurse") for _ in range(5)]
    c.print(
        tb(Trace([Stack("RecursionError", "deep", frames=frames)]), max_frames=0, extra_lines=1)
    )


@case("traceback_extra_lines", width=100)
def _(c):
    c.print(tb(Trace([Stack("ValueError", "v", frames=[Frame(APP, 21, "main")])]), extra_lines=0))
    c.print(
        tb(Trace([Stack("ValueError", "v", frames=[Frame(APP, 2, "<module>")])]), extra_lines=5)
    )
    c.print(
        tb(Trace([Stack("ValueError", "v", frames=[Frame(APP, 37, "<module>")])]), extra_lines=1)
    )
    # line number past the end of the file
    c.print(tb(Trace([Stack("ValueError", "v", frames=[Frame(APP, 80, "ghost")])]), extra_lines=2))


@case("traceback_themes", width=100)
def _(c):
    for theme in ("monokai", "ansi_light", "github-dark"):
        c.print(
            tb(
                Trace(
                    [
                        Stack(
                            "ValueError",
                            "v",
                            frames=[
                                Frame(APP, 14, "compute", last_instruction=((14, 11), (14, 34)))
                            ],
                        )
                    ]
                ),
                theme=theme,
                show_locals=True,
            )
        )


@case("traceback_theme_locals", width=100)
def _(c):
    c.print(
        tb(
            Trace([Stack("ValueError", "v", frames=[main_frame(locals={"x": 1, "y": [1, 2]})])]),
            theme="monokai",
            show_locals=True,
        )
    )


@case("traceback_word_wrap", width=70)
def _(c):
    frame = Frame(S + "wide.py", 2, "greet", last_instruction=((2, 14), (2, 80)))
    c.print(
        tb(
            Trace([Stack("TypeError", "can only concatenate str", frames=[frame])]),
            word_wrap=True,
            code_width=40,
        )
    )
    c.print(
        tb(
            Trace([Stack("TypeError", "can only concatenate str", frames=[frame])]),
            word_wrap=False,
            code_width=40,
        )
    )
    c.print(
        tb(Trace([Stack("TypeError", "can only concatenate str", frames=[frame])]), code_width=None)
    )


@case("traceback_width", width=100)
def _(c):
    c.print(tb(Trace([Stack("ValueError", "v", frames=[main_frame()])]), width=60))
    c.print(tb(Trace([Stack("ValueError", "v", frames=[main_frame()])]), width=None, extra_lines=0))


@case("traceback_narrow", width=40)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ValueError",
                        "a long message that will wrap across lines [1, 2, 3]",
                        frames=app_frames(),
                    )
                ]
            ),
            show_locals=True,
        )
    )


@case("traceback_indent_guides", width=100)
def _(c):
    c.print(
        tb(
            Trace([Stack("ValueError", "v", frames=[Frame(APP, 13, "compute")])]),
            indent_guides=False,
        )
    )


@case("traceback_last_instruction", width=100)
def _(c):
    # multi-line range, column 0 start, range on a missing line
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ValueError",
                        "v",
                        frames=[
                            Frame(APP, 30, "run", last_instruction=((29, 4), (31, 20))),
                            Frame(APP, 12, "compute", last_instruction=((12, 0), (12, 30))),
                            Frame(APP, 21, "main", last_instruction=((90, 1), (90, 5))),
                        ],
                    )
                ]
            )
        )
    )


@case("traceback_lexers", width=100)
def _(c):
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "SystemExit",
                        "1",
                        frames=[
                            Frame(S + "script", 5, "<module>"),
                            Frame(S + "notes.txt", 2, "read"),
                            Frame(S + "crlf.py", 2, "windows_style"),
                        ],
                    )
                ]
            )
        )
    )


@case("traceback_group", width=100)
def _(c):
    sub1 = Trace([Stack("ValueError", "first", frames=[Frame(APP, 14, "compute")])])
    sub2 = Trace([Stack("TypeError", "second"), Stack("KeyError", "'k'", is_cause=True)])
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ExceptionGroup",
                        "many errors (2 sub-exceptions)",
                        is_group=True,
                        frames=[main_frame()],
                        exceptions=[sub1, sub2],
                    )
                ]
            )
        )
    )


@case("traceback_group_nested", width=80)
def _(c):
    inner = Trace(
        [
            Stack(
                "ExceptionGroup",
                "inner (1 sub-exception)",
                is_group=True,
                exceptions=[Trace([Stack("OSError", "nope")])],
            )
        ]
    )
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "ExceptionGroup",
                        "outer (2 sub-exceptions)",
                        is_group=True,
                        exceptions=[inner, Trace([Stack("ValueError", "")])],
                    ),
                    Stack("RuntimeError", "before", is_cause=False),
                ]
            )
        )
    )


@case("traceback_suppress", width=100)
def _(c):
    # A suppressed frame shows its path but no code. /etc/hosts is an absolute path that
    # exists everywhere, so the output doesn't depend on where the repo is checked out.
    helpers = "/etc/hosts"
    trace = Trace(
        [
            Stack(
                "AttributeError",
                "'int' object has no attribute 'missing'",
                frames=[
                    main_frame(locals={"x": 1}),
                    Frame(helpers, 2, "helper", locals={"x": 1}),
                ],
            )
        ]
    )
    with c.capture() as cap:
        c.print(tb(trace, suppress=["/etc"], show_locals=True))
    c.file.write(cap.get())


@case("traceback_standard_colors", width=100, color_system="standard")
def _(c):
    c.print(
        tb(
            Trace([Stack("ValueError", "v", frames=[main_frame(locals={"x": [1, 2]})])]),
            show_locals=True,
            theme="monokai",
        )
    )


@case("traceback_wrap_main", width=100)
def _(c):
    # Lean: Traceback.wrapMain / wrapMainUnit / ofError on Lean errors
    c.print(tb(Trace([Stack("IO.Error.userError", "boom")])))
    c.print("exit code 1")
    c.print(
        tb(
            Trace(
                [
                    Stack(
                        "IO.Error.noFileOrDirectory",
                        "no such file or directory (error code: 4294967294)\n"
                        "  file: tests/traceback_samples/missing.txt",
                    )
                ]
            )
        )
    )
    c.print("exit code 1")
    c.print("exit code 3")
    c.print(tb(Trace([Stack("Error", "a plain string error")])))
    c.print(tb(Trace([Stack("Error", "42", notes=["from a Nat"])]), width=40))


if __name__ == "__main__":
    main()
