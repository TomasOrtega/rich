from harness import case, main
from rich import box
from rich.columns import Columns
from rich.padding import Padding
from rich.table import Table
from rich.text import Text

WORDS = [
    "apple",
    "banana",
    "cherry",
    "date",
    "elderberry",
    "fig",
    "grape",
    "honeydew",
    "kiwi",
    "lemon",
    "mango",
    "nectarine",
    "orange",
    "papaya",
    "quince",
    "raspberry",
    "strawberry",
    "tangerine",
    "ugli",
    "vanilla",
    "watermelon",
    "xigua",
    "yam",
    "zucchini",
]


@case("columns_bench", width=100, height=40)
def _(c):
    c.print(Columns([f"item number {i}" for i in range(60)]))


@case("columns_basic", width=60)
def _(c):
    c.print(Columns(WORDS))
    c.print(Columns(WORDS[:3]))
    c.print(Columns(["single"]))


@case("columns_equal_expand", width=60)
def _(c):
    c.print(Columns(WORDS, equal=True))
    c.print(Columns(WORDS, expand=True))
    c.print(Columns(WORDS, equal=True, expand=True))


@case("columns_column_first", width=60)
def _(c):
    c.print(Columns(WORDS, column_first=True))
    c.print(Columns(WORDS[:7], column_first=True))
    c.print(Columns(WORDS[:5], column_first=True, equal=True))
    c.print(Columns(WORDS, column_first=True, right_to_left=True))


@case("columns_right_to_left", width=60)
def _(c):
    c.print(Columns(WORDS, right_to_left=True))
    c.print(Columns(WORDS[:5], right_to_left=True, equal=True, expand=True))


@case("columns_align", width=60)
def _(c):
    for align in ("left", "center", "right"):
        c.print(Columns(WORDS[:10], align=align, equal=True))
    c.print(Columns(WORDS[:10], align="center", expand=True))
    c.print(Columns(WORDS[:10], align="right", column_first=True))


@case("columns_width", width=60)
def _(c):
    c.print(Columns(WORDS, width=10))
    c.print(Columns(WORDS[:6], width=12, expand=True))
    c.print(Columns(WORDS[:6], width=5))
    c.print(Columns(WORDS[:6], width=8, align="right"))


@case("columns_padding", width=60)
def _(c):
    c.print(Columns(WORDS, padding=(0, 3)))
    c.print(Columns(WORDS[:8], padding=(1, 2)))
    c.print(Columns(WORDS[:8], padding=0))
    c.print(Columns(WORDS[:8], padding=(0, 1, 0, 4)))


@case("columns_title", width=60)
def _(c):
    c.print(Columns(WORDS, title="Fruits"))
    c.print(Columns(WORDS[:4], title=Text("Styled title", style="bold red"), expand=True))


@case("columns_empty", width=60)
def _(c):
    c.print(Columns([]))
    c.print(Columns())
    c.print("after")


@case("columns_mixed", width=60)
def _(c):
    t = Table("a", "b", box=box.ROUNDED)
    t.add_row("1", "2")
    items = [
        "[bold]markup[/bold]",
        Text("text object", style="green"),
        t,
        Padding("padded", 1, style="on blue"),
        "plain string",
        "名前 漢字 wide",
        "😀😀",
    ]
    c.print(Columns(items))
    c.print(Columns(items, equal=True))
    c.print(Columns(items, column_first=True, align="center"))


@case("columns_narrow", width=20)
def _(c):
    c.print(Columns(WORDS))
    c.print(Columns(["a long string that is wider than the console width", "short"]))
    c.print(Columns(WORDS[:6], equal=True, expand=True))


@case("columns_highlight", width=60, highlight=True)
def _(c):
    c.print(Columns([f"value {i} = {i * 1.5}" for i in range(10)]))


@case("columns_many", width=80)
def _(c):
    c.print(Columns([str(i) for i in range(200)]))
    c.print(Columns([("x" * (i % 7 + 1)) for i in range(50)], column_first=True))


@case("columns_bench_hl", width=100, height=40, highlight=True)
def _(c):
    c.print(Columns([f"item number {i}" for i in range(60)]))


@case("columns_in_table", width=60)
def _(c):
    t = Table("name", "columns", box=box.ROUNDED)
    t.add_row("fruits", Columns(WORDS[:12]))
    t.add_row("short", Columns(["x", "y"], expand=True))
    c.print(t)
    g = Table.grid(expand=True)
    g.add_column(ratio=1)
    g.add_column(ratio=1)
    g.add_row(Columns(WORDS[:8], equal=True), Columns(WORDS[8:16], column_first=True))
    c.print(g)


# Randomised columns, mirrored in tests/Parity/Columns.lean (same LCG as tests/gen/table.py).
class Rng:
    def __init__(self, seed):
        self.x = seed

    def next(self, n):
        self.x = (self.x * 1103515245 + 12345) % 2147483648
        return (self.x >> 8) % n


FUZZ_WORDS = [
    "a",
    "bb",
    "ccc",
    "word",
    "hello",
    "longerword",
    "x",
    "supercalifragilistic",
    "中文",
    "日本語テキスト",
    "[bold]b[/]",
    "two\nlines",
    "",
    "end.",
]
FUZZ_PADS = [(0, 1), 0, (1, 2), (0, 1, 0, 2), (0, 2, 0, 0)]
FUZZ_ALIGN = [None, "left", "center", "right"]


def fuzz_item(r):
    return " ".join(FUZZ_WORDS[r.next(len(FUZZ_WORDS))] for _ in range(1 + r.next(3)))


def fuzz_columns(r):
    items = [fuzz_item(r) for _ in range(r.next(30))]
    kw = {}
    kw["padding"] = FUZZ_PADS[r.next(len(FUZZ_PADS))]
    kw["expand"] = r.next(3) == 0
    kw["equal"] = r.next(3) == 0
    kw["column_first"] = r.next(2) == 0
    kw["right_to_left"] = r.next(4) == 0
    kw["align"] = FUZZ_ALIGN[r.next(4)]
    kw["width"] = 3 + r.next(10) if r.next(5) == 0 else None
    kw["title"] = fuzz_item(r) if r.next(5) == 0 else None
    width = 15 + r.next(65)
    return Columns(items, **kw), width


def fuzz_case(seed):
    def run(c):
        r = Rng(seed)
        for i in range(20):
            cols, width = fuzz_columns(r)
            c.print(f"#{i} width={width}")
            c.print(cols, width=width)

    return run


for _seed in range(1, 5):
    case(f"columns_fuzz_{_seed}", width=80)(fuzz_case(_seed))


if __name__ == "__main__":
    main()
