from harness import case, main
from rich.highlighter import ISO8601Highlighter, JSONHighlighter, RegexHighlighter, ReprHighlighter
from rich.text import Text

SAMPLES = [
    "{'id': 1, 'name': 'item-1', 'price': 1.25, 'tags': ['a', 'b'], 'ok': True, 'none': None}",
    "Numbers: 0 -1 3.14 1e10 2.5e-3 0xdeadBEEF 1+2j -3.5e2-4j and 12abc",
    "URL https://example.com/path?q=1&r=2#frag and file:///tmp/x.txt ws://host:80/",
    "Paths: /usr/local/bin/python3 /home/user/ and ./relative/not",
    "IPs 192.168.0.1 ::1 fe80::1ff:fe23:4567:890a 2001:db8::8a2e:370:7334",
    "MAC 00:1A:2B:3C:4D:5E 00-1A-2B-3C-4D-5E 0123.4567.89ab EUI64 00:1A:2B:3C:4D:5E:6F:70",
    "UUID 123e4567-e89b-12d3-a456-426614174000",
    '<Foo bar=1 baz="qux"> call(foo, bar.baz(1)) ... Ellipsis',
    "Strings: 'single' \"double\" b'bytes' '''triple''' \"\"\"triple2\"\"\" 'esc\\'aped'",
    'attrs: x=1 y="two" z=three',
    "unicode: café 中文 😀 'naïve' 42",
]


@case("highlight_repr", width=60, highlight=True)
def _(c):
    for s in SAMPLES:
        c.print(s, markup=False)


@case("highlight_repr_direct", width=80)
def _(c):
    h = ReprHighlighter()
    for s in SAMPLES:
        c.print(h(s))


@case("highlight_json", width=80)
def _(c):
    h = JSONHighlighter()
    c.print(
        h(
            '{"name": "rich", "version": 15, "pi": 3.14, "ok": true, "no": false, "x": null,\n "list": [1, 2, {"k" : "v"}], "nested": {"a": "b"}}'
        )
    )


@case("highlight_iso8601", width=80)
def _(c):
    h = ISO8601Highlighter()
    for s in [
        "2026-01-02",
        "2026-01-02T03:04:05Z",
        "2026-01-02T03:04:05.123+05:30",
        "20260102",
        "2026-W05",
        "2026-W05-3",
        "2026-123",
        "03:04:05",
        "0304",
        "030405",
        "Z",
        "+05:30",
        "2026-01-02 03:04:05",
        "20260102 030405",
        "not a date",
        "1999-13-01",
    ]:
        c.print(h(s))


@case("highlight_custom", width=80)
def _(c):
    class EmailHighlighter(RegexHighlighter):
        base_style = "example."
        highlights = [r"(?P<email>[\w-]+@([\w-]+\.)+[\w-]+)"]

    from rich.theme import Theme

    c.push_theme(Theme({"example.email": "bold magenta"}))
    c.print(EmailHighlighter()("Send funds to money@example.org or admin@x.co.uk"))
    t = Text("hello world, hello there")
    t.highlight_regex(r"hel+o", "bold red")
    t.highlight_regex(r"(?P<w>w\w+)", style_prefix="repr.")
    c.print(t)
    t2 = Text("foo bar baz")
    t2.highlight_words(["bar", "baz"], "underline")
    c.print(t2)


@case("highlight_print_mixed", width=50, highlight=True)
def _(c):
    c.print("[bold]Markup[/bold] with 123 and 'str' and None", "456", "True None 1.5")
    c.print("highlight off 123", highlight=False)
    c.print("[red]https://example.com[/red] trailing 7")


if __name__ == "__main__":
    main()
