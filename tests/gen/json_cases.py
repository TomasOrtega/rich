"""Parity cases for rich.json (Lean: tests/Parity/Json.lean).

Named json_cases.py rather than json.py so that it does not shadow the stdlib json module."""

import os
from collections import namedtuple

from harness import case, main
from rich.json import JSON
from rich.text import Text

HERE = os.path.dirname(os.path.abspath(__file__))
SAMPLE = os.path.join(HERE, "..", "..", "bench", "data", "sample.json")

DOC = (
    '{"name": "rich", "version": 15, "pi": 3.14159, "ok": true, "no": false, "nothing": null, '
    '"list": [1, 2, {"k": "v"}], "nested": {"a": {"b": {"c": []}}}, "empty": {}}'
)

NUMBERS = (
    "[0, -0, 1, -1, 1.0, -0.0, 0.1, 1e16, 1E5, 1.5e-10, 2.5e+3, 1e400, -1e400, 1e-400, "
    "123456789012345678901234567890, 0.30000000000000004, 1.7976931348623157e308, 5e-324, "
    "9007199254740993, 9007199254740993.0, 3.141592653589793238462643383279, NaN, Infinity, -Infinity, "
    "100000000000000000000000.5, 0.000001, 1e-7, 12345678901234567890e-10]"
)

STRINGS = r'["plain", "café", "😀 emoji", "tab\tnl\n", "quote\" back\\ slash\/", "\b\f\r", "\u0000\u001f\u007f", "中文", "ÿĀ"]'

Pt = namedtuple("Pt", "x y")


def show_error(c, fn):
    try:
        fn()
    except Exception as e:  # noqa: BLE001
        c.print(Text(f"{type(e).__name__}: {e}"))


@case("json_basic")
def _(c):
    c.print(JSON(DOC))


@case("json_indent")
def _(c):
    c.print(JSON(DOC, indent=None))
    c.print(JSON(DOC, indent=4))
    c.print(JSON(DOC, indent=0))
    c.print(JSON(DOC, indent="\t"))
    c.print(JSON(DOC, indent="--"))


@case("json_no_highlight")
def _(c):
    c.print(JSON(DOC, highlight=False))


@case("json_numbers")
def _(c):
    c.print(JSON(NUMBERS))
    c.print(JSON(NUMBERS, indent=None))


@case("json_strings")
def _(c):
    c.print(JSON(STRINGS))
    c.print(JSON(STRINGS, ensure_ascii=True))


@case("json_sort_keys")
def _(c):
    c.print(
        JSON(
            '{"b": 1, "a": {"z": 1, "y": [{"d": 1, "c": 2}]}, "C": 3, "é": 4, "aa": 5}',
            sort_keys=True,
        )
    )


@case("json_duplicates")
def _(c):
    c.print(JSON('{"a": 1, "b": 2, "a": 3}', indent=None))
    keys = ", ".join(f'"k{i}": {i}' for i in range(12))
    c.print(JSON("{" + keys + ', "k3": "x", "k10": "y", "k0": "z"}', indent=None))


@case("json_empty")
def _(c):
    for s in [
        "[]",
        "{}",
        "[[]]",
        '{"a": {}}',
        '""',
        "null",
        "true",
        "0",
        "  [ 1 , 2 ]  ",
        '[{}, [], [[]], {"x": []}]',
    ]:
        c.print(JSON(s))


@case("json_from_data")
def _(c):
    c.print(
        JSON.from_data(
            {
                "tuple": (1, 2),
                "pt": Pt(1, 2),
                1: "int key",
                2.5: "float key",
                None: "none key",
                True: "true key",  # noqa: F601 (collides with 1 on purpose, as in Python)
                False: "false key",
                "list": [None, True, 1.5, "s"],
            }
        )
    )
    c.print(JSON.from_data({(1, 2): "skipped", "kept": 1}, skip_keys=True))
    c.print(JSON.from_data({(1, 2): "skipped"}, skip_keys=True))
    c.print(JSON.from_data({"s": {3, 1, 2}}, default=lambda o: sorted(o)))
    c.print(JSON.from_data([float("nan"), float("inf"), -float("inf")]))
    c.print(JSON.from_data("just a string"))
    c.print(JSON.from_data({"b": 1, "a": 2, "c": {"y": 1, "x": 2}}, sort_keys=True, indent=1))
    c.print(JSON.from_data({3: "c", 1: "a", 2.5: "b"}, sort_keys=True))


@case("json_errors")
def _(c):
    show_error(c, lambda: JSON.from_data([float("nan")], allow_nan=False))
    show_error(c, lambda: JSON.from_data({"s": {1}}))
    show_error(c, lambda: JSON.from_data({(1, 2): 1}))
    show_error(c, lambda: JSON.from_data(b"bytes"))
    show_error(c, lambda: JSON.from_data({"a": 1, 2: 3}, sort_keys=True))
    for bad in [
        "",
        "[",
        "[1,]",
        '{"a": 1,}',
        '{"a" 1}',
        "{1: 2}",
        '"abc',
        '"a\\x"',
        '"\\u12"',
        "[1 2]",
        "tru",
        "1 2",
        '"tab\there"',
        "\n\n  [1,\n  oops]",
        "-",
        "01",
        "[1.]",
        "{",
        '{"a"',
        '{"a":',
        "[1,",
    ]:
        show_error(c, lambda bad=bad: JSON(bad))


@case("json_narrow", width=20)
def _(c):
    c.print(JSON('{"a long key name here": "a long value that does not fit", "n": [1, 2, 3]}'))


@case("json_print_json", width=30)
def _(c):
    c.print_json('{"a long key name here": "a long value that does not fit", "n": [1, 2, 3]}')
    c.print_json(data={"x": [1, 2], "y": None})
    c.print_json("[1, 2]", indent=None, highlight=False)
    c.print_json(data=None)


@case("json_benchmark", width=100)
def _(c):
    with open(SAMPLE, encoding="utf-8") as f:
        c.print(JSON(f.read()))


if __name__ == "__main__":
    main()
