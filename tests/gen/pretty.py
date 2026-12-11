"""Parity cases for rich.pretty / rich.repr (Lean: tests/Parity/Pretty.lean)."""

import types
from array import array
from collections import Counter, defaultdict, deque, namedtuple
from dataclasses import dataclass, field

import rich.repr
from harness import case, main
from rich.highlighter import NullHighlighter
from rich.measure import Measurement
from rich.pretty import Pretty, pprint, pretty_repr
from rich.text import Text


@dataclass
class Point:
    x: int
    y: int


@dataclass
class Empty:
    pass


@dataclass
class Config:
    name: str
    values: list
    nested: dict
    hidden: int = field(default=0, repr=False)


Pair = namedtuple("Pair", ["first", "second"])
Nothing = namedtuple("Nothing", [])


@rich.repr.auto
class Bird:
    def __init__(self, name, eats, fly=True, extinct=False, ratio=1):
        self.name = name
        self.eats = eats
        self.fly = fly
        self.extinct = extinct
        self.ratio = ratio

    def __rich_repr__(self):
        yield self.name
        yield "eats", self.eats
        yield "fly", self.fly, True
        yield "extinct", self.extinct, False
        yield "ratio", self.ratio, 1


@rich.repr.auto(angular=True)
class Egg:
    def __init__(self, size, colour="white"):
        self.size = size
        self.colour = colour

    def __rich_repr__(self):
        yield self.size
        yield "colour", self.colour, "white"


@rich.repr.auto
class Bare:
    def __rich_repr__(self):
        return iter(())


@rich.repr.auto(angular=True)
class BareAngular:
    def __rich_repr__(self):
        return iter(())


class Custom:
    def __init__(self, r):
        self.r = r

    def __repr__(self):
        return self.r


SCALARS = [
    None,
    True,
    False,
    0,
    -5,
    2**200,
    -(2**70),
    1.5,
    float("inf"),
    float("-inf"),
    float("nan"),
    -0.0,
    1e16,
    1e15,
    0.1 + 0.2,
    1e-7,
    123456789.123,
    5e-324,
    1.7976931348623157e308,
    "hello",
    "it's",
    'say "hi"',
    "both ' and \"",
    "tab\tnew\nline\\",
    "\x00\x1b\x7f\x85​",
    "café 中文 😀",
    "",
    b"",
    b"bytes",
    b"\x00'\"\x7f\xff\\",
    b"it's",
]

NESTED = {
    "name": "rich",
    "version": (15, 0, 0),
    "tags": ["terminal", "ansi", "color"],
    "flags": {"debug": False, "verbose": True, "level": None},
    "matrix": [[1, 2, 3], [4, 5, 6], [7, 8, 9]],
    "point": Point(1, 2),
    "pair": Pair("a", [1, 2]),
    "empty": [[], (), {}, set(), frozenset()],
}


def p(c, obj, **kw):
    c.print(Pretty(obj, **kw))


@case("pretty_scalars")
def _(c):
    for x in SCALARS:
        p(c, x)


@case("pretty_nested_80", width=80)
def _(c):
    p(c, NESTED)


@case("pretty_nested_40", width=40)
def _(c):
    p(c, NESTED)


@case("pretty_nested_20", width=20)
def _(c):
    p(c, NESTED)


@case("pretty_nested_8", width=8)
def _(c):
    p(c, NESTED)


@case("pretty_max_length", width=60)
def _(c):
    p(c, list(range(20)), max_length=5)
    p(c, {i: str(i) for i in range(10)}, max_length=3)
    p(c, [list(range(10)), (1, 2, 3, 4)], max_length=2)
    p(c, (1,), max_length=0)
    p(c, [1, 2], max_length=0)
    p(c, {"a": 1}, max_length=0)
    p(c, set(range(6)), max_length=4)
    p(c, NESTED, max_length=2)


@case("pretty_max_string", width=50)
def _(c):
    p(c, "abcdefghijklmnopqrstuvwxyz", max_string=10)
    p(c, ["short", "a much longer string here", b"bytes are long too"], max_string=5)
    p(c, {"keykeykey": "valuevalue", "k": "v"}, max_string=3)
    p(c, "中文中文中文中文", max_string=3)
    p(c, "exact", max_string=5)


@case("pretty_max_depth", width=60)
def _(c):
    deep = {
        "a": [1, [2, [3, [4, {"b": (5, (6,))}]]]],
        "e": [],
        "s": set(),
        "f": frozenset(),
        "pt": Point(1, 2),
        "pair": Pair(1, 2),
        "bird": Bird("x", []),
        "egg": Egg(3),
        "bare": Bare(),
        "nothing": Nothing(),
        "empty": Empty(),
    }
    for d in range(5):
        p(c, deep, max_depth=d)


@case("pretty_indent_guides", width=30)
def _(c):
    p(c, NESTED, indent_guides=True)
    p(c, NESTED, indent_guides=True, indent_size=2)


@case("pretty_expand_all", width=80)
def _(c):
    p(c, {"a": [1, 2], "b": (3,), "c": {}, "d": Point(1, 2)}, expand_all=True)
    p(c, [1, [2, [3]]], expand_all=True, indent_size=2)


@case("pretty_objects", width=50)
def _(c):
    p(c, Point(10, 20))
    p(c, Config("cfg", [1, 2, 3], {"x": Point(1, 2)}, hidden=99))
    p(c, Pair(first="one", second=Point(3, 4)))
    p(c, Bird("gull", ["fish", "chips", "ice cream", "sausage rolls"], fly=False, ratio=1.0))
    p(c, Bird("penguin", ["fish"], fly=False, extinct=False, ratio=2))
    p(c, Egg(5))
    p(c, Egg(5, colour="speckled brown and blue"))
    p(c, [Egg(i, colour="blue") for i in range(4)])
    p(c, [Bare(), BareAngular(), Empty(), Nothing()])
    p(c, {"nested": [Bird("a", []), Egg(1)]}, indent_guides=True)


@case("pretty_objects_narrow", width=20)
def _(c):
    p(c, Config("cfg", [1, 2, 3], {"x": Point(1, 2)}))
    p(c, Egg(5, colour="speckled brown and blue"))
    p(c, Bird("gull", ["fish", "chips"]))
    p(c, Pair(first="one", second=Point(3, 4)))


@case("pretty_attrs", width=40)
def _(c):
    import rich.pretty as rp

    class FakeAttribute:
        def __init__(self, name, repr=True):
            self.name = name
            self.repr = repr

    rp._has_attrs = True
    rp._attr_module = types.SimpleNamespace(
        has=lambda cls: hasattr(cls, "__attrs_attrs__"), fields=lambda cls: cls.__attrs_attrs__
    )

    class Thing:
        __attrs_attrs__ = (
            FakeAttribute("a"),
            FakeAttribute("b"),
            FakeAttribute("secret", repr=False),
            FakeAttribute("c", repr=lambda v: f"<{v}>"),
        )

        def __init__(self, a, b, secret, c):
            self.a, self.b, self.secret, self.c = a, b, secret, c

    class NoFields:
        __attrs_attrs__ = ()

    p(c, Thing(1, [1, 2], "x", 5))
    p(c, Thing("a long string value", {"k": [1, 2, 3, 4, 5]}, "x", "zz"))
    p(c, [NoFields(), Thing(1, 2, 3, 4)], max_depth=1)


@case("pretty_tuples", width=12)
def _(c):
    p(c, (1,))
    p(c, ((1,),))
    p(c, ([1, 2, 3, 4, 5],))
    p(c, (("abcdefghijk",),))
    p(c, ())
    p(c, (1, 2))
    p(c, [(i,) for i in range(3)])


@case("pretty_keys", width=40)
def _(c):
    p(
        c,
        {
            1: "int",
            2.5: "float",
            None: "none",
            False: "bool",
            (1, 2): "tuple",
            b"k": "bytes",
            "s": "str",
            -0.0: "negzero",  # noqa: F601 (collides with 0 on purpose, as in Python)
        },
    )
    p(c, {(1, ("a", 2.5)): [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]})


@case("pretty_containers", width=40)
def _(c):
    p(c, deque([1, 2, 3]))
    p(c, deque([1, 2], maxlen=5))
    p(c, deque())
    p(c, deque(maxlen=2))
    p(c, Counter({"a": 3, "b": 1}))
    p(c, Counter())
    p(c, defaultdict(list, {"x": [1, 2]}))
    p(c, defaultdict(int))
    p(c, array("i", [1, 2, 3]))
    p(c, array("d"))
    p(c, deque(["a long string", "another long string", "third"], maxlen=3))
    p(c, {1, 2, 3})
    p(c, frozenset({1, 2, 3}))


@case("pretty_wide", width=16)
def _(c):
    p(c, ["中文中文", "日本語", "한국어", "😀😀😀"])
    p(c, {"键": "值值值值值值"})


@case("pretty_custom_repr", width=40)
def _(c):
    p(c, [Custom("<custom>"), Custom("multi\nline"), Custom("a\rb")])
    p(c, Custom("\x1b[1;31mred bold\x1b[0m plain \x1b[38;5;45mfg\x1b[48;2;10;20;30m bg"))
    p(c, Custom(""))
    p(c, [10**4300, 7])


@case("pretty_options", width=40)
def _(c):
    p(c, {"a": 1, "b": [1, 2, 3]}, justify="center")
    p(c, {"a": 1, "b": [1, 2, 3]}, justify="right")
    p(c, "x" * 60, overflow="ellipsis", no_wrap=True)
    p(c, "x" * 60, overflow="crop")
    p(c, "x" * 60)
    p(c, ["abc", "def", "ghi", "jkl", "mno"], margin=20)
    p(c, [1, 2, 3], insert_line=True)
    p(c, list(range(20)), insert_line=True)
    p(c, {"a": [1, 2, 3]}, highlighter=NullHighlighter())
    p(c, [1, 2, 3], indent_guides=True)


@case("pretty_measure", width=40)
def _(c):
    for obj in [[1, 2, 3], NESTED, "", "x" * 50, {"a": "中文"}]:
        m = Measurement.get(c, c.options, Pretty(obj))
        c.print(Text(f"{m.minimum} {m.maximum}"))


@case("pretty_repr_fn", width=80)
def _(c):
    c.print(Text(pretty_repr(NESTED)))
    c.print(Text(pretty_repr(NESTED, max_width=30)))
    c.print(Text(pretty_repr(NESTED, max_width=30, indent_size=2)))
    c.print(Text(pretty_repr(NESTED, max_length=1, max_string=2, max_depth=2)))
    c.print(Text(pretty_repr([1, 2, 3], expand_all=True)))
    c.print(Text(pretty_repr({"k": "v"}, max_width=0)))
    c.print(Text(pretty_repr([1, [2]], max_width=-5)))
    c.print(Text(repr(Bird("gull", ["fish"], fly=False))))
    c.print(Text(repr(Egg(3, colour="red"))))
    c.print(Text(repr(BareAngular())))


@case("pretty_pprint", width=40)
def _(c):
    pprint(NESTED, console=c)
    pprint(NESTED, console=c, indent_guides=False, max_length=2)
    pprint(list(range(30)), console=c, expand_all=True, max_length=3)
    pprint("x" * 70, console=c, max_string=50)


@case("pretty_print_highlight", width=40, highlight=True)
def _(c):
    c.print(Pretty([1, "two", 3.0, None, True]))
    c.print(Pretty({"url": "https://example.com", "ip": "192.168.0.1"}))


@dataclass
class Point3:
    x: int
    y: int
    z: float


@dataclass
class Box:
    items: list
    label: str


def ctor(name, *args, **kwargs):
    """An object printed like a Lean constructor derived with `deriving ToPretty`."""

    def __rich_repr__(self):
        yield from args
        yield from kwargs.items()

    return type(name, (), {"__rich_repr__": __rich_repr__})()


@case("pretty_derived", width=40)
def _(c):
    empty = Custom("Shape.empty")
    p(
        c,
        [
            ctor("Shape.circle", center=Point(0, 0), radius=1.5),
            ctor("Shape.poly", [Point(1, 2)]),
            empty,
            ctor("Shape.group", children=[empty, ctor("Shape.nested", empty)]),
        ],
    )
    p(c, Point3(1, 2, 3.0))
    p(c, Box([1, 2, 3], "nums"))
    p(
        c,
        ctor(
            "Tree.node",
            l=Custom("Tree.leaf"),
            v=1,
            r=ctor("Tree.node", l=Custom("Tree.leaf"), v=2, r=Custom("Tree.leaf")),
        ),
    )
    p(c, {"origin": Point(0, 0), "pts": [Point(i, -i) for i in range(3)]}, max_depth=2)


@rich.repr.auto
class AutoBird:
    def __init__(self, name, eats, fly=True, wings=4):
        self.name, self.eats, self.fly, self.wings = name, eats, fly, wings


@rich.repr.auto(angular=True)
class AutoEgg:
    def __init__(self, size, colour="white"):
        self.size, self.colour = size, colour


@case("pretty_derived_auto", width=40)
def _(c):
    p(c, AutoBird("gull", ["fish"]))
    p(c, AutoBird("gull", ["fish", "chips", "ice cream"], fly=False, wings=2))
    p(c, [AutoEgg(3), AutoEgg(4, colour="blue")])
    c.print(Text(repr(AutoBird("gull", ["fish"], wings=2))))
    c.print(Text(repr(AutoEgg(4, colour="blue"))))


@case("pretty_lean_types", width=40)
def _(c):
    p(c, [None, "a"])
    p(c, (1, "two", 3.5, True))
    p(c, ((), [1, 2]))
    p(c, b"xy")
    p(c, {"k": 1})
    p(c, ((1, 2), 3))
    p(c, (-3, 7, 2))
    p(c, [[(1, "a")], [(2, "b"), (3, "c")]], max_length=1)


if __name__ == "__main__":
    main()
