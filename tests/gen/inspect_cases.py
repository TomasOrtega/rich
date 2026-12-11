"""Parity cases for rich._inspect (Lean: tests/Parity/Inspect.lean).

Named inspect_cases.py rather than inspect.py so that it does not shadow the stdlib module.

The Lean side describes each object as an `InspectObject` (title, kind, value, doc and the
attributes `dir()`/`getattr` give). `python inspect_cases.py --lean` prints those descriptions
for the objects below; they are pasted into tests/Parity/Inspect.lean.
"""

import inspect as pyinspect
import re
import sys

from harness import case, main
from rich._inspect import Inspect


class Point:
    """A point in 2D space.

    Points can be added and scaled.

        Indented third paragraph\twith a tab.
    """

    dims = 2
    _origin = (0, 0)

    def __init__(self, x, y):
        self.x = x
        self.y = y
        self.label = "p" * 70
        self.tags = list(range(15))

    def __repr__(self):
        return f"Point(x={self.x}, y={self.y})"

    def norm(self) -> float:
        """Distance from the origin."""
        return 0.0

    def scale(self, factor: float = 1.0, *, inplace: bool = False) -> "Point":  # noqa: UP037 (inspect shows the string)
        """Scale the point.

        Returns a new point unless inplace is set.
        Line two of paragraph two."""
        return self

    async def fetch(self, url: str, timeout=None):
        """Fetch something
        over two lines."""

    def _helper(self):
        pass

    @property
    def broken(self):
        raise AttributeError("broken property")

    class Inner:
        """Nested class."""

        def __init__(self, a, b=2):
            pass


class Weird:
    """A callable without a signature."""

    __signature__ = "bad"

    def __call__(self):
        pass

    def __repr__(self):
        return "<Weird callable>"


class Shape:
    """Shapes.\a"""

    sides = 0

    def __init__(self, name: str):
        self.name = name

    def __repr__(self):
        return f"Shape({self.name!r})"

    def area(self):
        return 0


class Empty:
    __slots__ = ()

    def __repr__(self):
        return "Empty()"


def describe_me(a, b: int = 2, *args, c, **kwargs) -> None:
    """Module-level function.

    With details."""


async def fetch_it(url):
    """Async function."""


P = Point(1, 2)
P.weird = Weird()

# name: (object, describe dunder attributes fully)
OBJECTS = {
    "objPoint": (P, True),
    "objShapeInstance": (Shape("sq"), False),
    "objShapeClass": (Shape, False),
    "objFunction": (describe_me, False),
    "objAsyncFunction": (fetch_it, False),
    "objRange": (range, False),
    "objInt": (42, False),
    "objEmpty": (Empty(), True),
    "objNone": (None, False),
}


@case("inspect_instance_default", width=100)
def _(c):
    c.print(Inspect(P, all=False))


@case("inspect_methods", width=100)
def _(c):
    c.print(Inspect(P, all=False, methods=True))


@case("inspect_private", width=100)
def _(c):
    c.print(Inspect(P, all=False, private=True))


@case("inspect_all", width=110)
def _(c):
    c.print(Inspect(P))


@case("inspect_help", width=100)
def _(c):
    c.print(Inspect(P, all=False, help=True, methods=True))


@case("inspect_no_docs", width=100)
def _(c):
    c.print(Inspect(P, all=False, docs=False, methods=True, value=False))


@case("inspect_no_sort", width=100)
def _(c):
    c.print(Inspect(P, all=False, sort=False, methods=True, private=True))


@case("inspect_title", width=100)
def _(c):
    c.print(Inspect(P, all=False, title="[bold magenta]Custom[/] title"))
    c.print(Inspect(Shape("sq"), all=False, title=""))


@case("inspect_class", width=100)
def _(c):
    c.print(Inspect(Shape, all=False, methods=True))
    c.print(Inspect(Shape, all=False))


@case("inspect_function", width=100)
def _(c):
    c.print(Inspect(describe_me, all=False, title="describe_me"))
    c.print(Inspect(describe_me, all=False, title="describe_me", help=True))
    c.print(Inspect(fetch_it, all=False, title="fetch_it"))


@case("inspect_builtin", width=100)
def _(c):
    c.print(Inspect(range, all=False, methods=True))
    c.print(Inspect(42, all=False))


@case("inspect_empty", width=60)
def _(c):
    c.print(Inspect(Empty(), all=False))
    c.print(Inspect(Empty(), all=False, dunder=True, methods=True))
    c.print(Inspect(None, all=False, docs=False))


@case("inspect_narrow", width=50)
def _(c):
    c.print(Inspect(P, all=False, methods=True, help=True))


# --- Lean descriptions -------------------------------------------------------------------


def lean_str(s):
    s = re.sub(" at 0x[0-9a-f]+", " at 0x0", s)  # addresses (only in reprs that are never shown)
    out = []
    for ch in s:
        o = ord(ch)
        if ch == "\\":
            out.append("\\\\")
        elif ch == '"':
            out.append('\\"')
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\t":
            out.append("\\t")
        elif o < 32 or o == 127:
            out.append(f"\\x{o:02x}")
        else:
            out.append(ch)
    return '"' + "".join(out) + '"'


def lean_value(v):
    if v is None:
        return ".none"
    if isinstance(v, bool):
        return ".bool " + ("true" if v else "false")
    if isinstance(v, int):
        return f".int ({v})"
    if isinstance(v, float):
        return f".float {v!r}"
    if isinstance(v, str):
        return ".str " + lean_str(v)
    if isinstance(v, list):
        return ".list #[" + ", ".join(lean_value(x) for x in v) + "]"
    if isinstance(v, tuple):
        return ".tuple #[" + ", ".join(lean_value(x) for x in v) + "]"
    if isinstance(v, dict):
        return (
            ".dict #["
            + ", ".join(f"({lean_value(k)}, {lean_value(x)})" for k, x in v.items())
            + "]"
        )
    return f".raw {lean_str(repr(v))}"


def raw_doc(obj):
    try:
        doc = obj.__doc__
    except AttributeError:
        return None
    if doc is None:
        try:
            doc = pyinspect._finddoc(obj)
        except AttributeError, TypeError:
            return None
    return doc if isinstance(doc, str) else None


def lean_opt_str(s):
    return "none" if s is None else f"some {lean_str(s)}"


def lean_callable(obj, qualname=""):
    try:
        sig = ".sig " + lean_str(str(pyinspect.signature(obj)))
    except ValueError:
        sig = ".unknown"
    except TypeError:
        sig = ".unsupported"
    if pyinspect.isclass(obj):
        kind = ".class_"
    elif pyinspect.iscoroutinefunction(obj):
        kind = ".asyncFunction"
    else:
        kind = ".function"
    return (
        f"{{ signature := {sig}, kind := {kind}, doc := {lean_opt_str(raw_doc(obj))}, "
        f"repr := {lean_str(repr(obj))}, qualname := {lean_str(qualname)} }}"
    )


def lean_object(name, obj, full=True):
    title = (
        str(obj)
        if pyinspect.isclass(obj) or callable(obj) or pyinspect.ismodule(obj)
        else str(type(obj))
    )
    lines = [f"def {name} : InspectObject := {{", f"  title := {lean_str(title)}"]
    if callable(obj):
        qualname = getattr(obj, "__qualname__", "")
        lines.append(
            f"  callable := some {lean_callable(obj, qualname if isinstance(qualname, str) else '')}"
        )
    if pyinspect.ismodule(obj):
        lines.append("  isModule := true")
    if not (pyinspect.isclass(obj) or callable(obj) or pyinspect.ismodule(obj)):
        lines.append(f"  value := some ({lean_value(obj)})")
    lines.append(f"  doc := {lean_opt_str(raw_doc(obj))}")
    attrs = []
    for key in dir(obj):
        try:
            value = getattr(obj, key)
        except Exception as error:  # noqa: BLE001
            attrs.append(f"    ({lean_str(key)}, .error {lean_str(repr(error))})")
            continue
        if not full and key.startswith("__"):
            # never shown by the cases using this object (dunder attributes hidden): only counted
            attrs.append(f"    ({lean_str(key)}, .value .none)")
        elif callable(value):
            attrs.append(f"    ({lean_str(key)}, .callable {lean_callable(value)})")
        else:
            attrs.append(f"    ({lean_str(key)}, .value ({lean_value(value)}))")
    lines.append("  attributes := #[\n" + ",\n".join(attrs) + "] }")
    return "\n".join(lines)


if __name__ == "__main__":
    if sys.argv[1:] == ["--lean"]:
        for name, (obj, full) in OBJECTS.items():
            print(lean_object(name, obj, full))
            print()
    else:
        main()
