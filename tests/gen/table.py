from harness import case, main
from rich import box
from rich.align import Align
from rich.padding import Padding
from rich.table import Column, Table
from rich.text import Text

BOXES = [
    "ASCII",
    "ASCII2",
    "ASCII_DOUBLE_HEAD",
    "SQUARE",
    "SQUARE_DOUBLE_HEAD",
    "MINIMAL",
    "MINIMAL_HEAVY_HEAD",
    "MINIMAL_DOUBLE_HEAD",
    "SIMPLE",
    "SIMPLE_HEAD",
    "SIMPLE_HEAVY",
    "HORIZONTALS",
    "ROUNDED",
    "HEAVY",
    "HEAVY_EDGE",
    "HEAVY_HEAD",
    "DOUBLE",
    "DOUBLE_EDGE",
    "MARKDOWN",
]

MOVIES = [
    ("Dec 20, 2019", "Star Wars: The Rise of Skywalker", "$952,110,690"),
    ("May 25, 2018", "Solo: A Star Wars Story", "$393,151,347"),
    ("Dec 15, 2017", "Star Wars Ep. V111: The Last Jedi", "$1,332,539,889"),
    ("Dec 16, 2016", "Rogue One: A Star Wars Story", "$1,332,439,889"),
]


def movies(**kwargs):
    t = Table(**kwargs)
    t.add_column("Released", style="cyan", no_wrap=True)
    t.add_column("Title", style="magenta")
    t.add_column("Box Office", justify="right", style="green")
    for row in MOVIES:
        t.add_row(*row)
    return t


def small(**kwargs):
    t = Table(**kwargs)
    t.add_column("A", footer="fa")
    t.add_column("Bee", footer="fb")
    t.add_row("1", "one")
    t.add_row("22", "two\nlines")
    t.add_row("333", "three")
    return t


@case("table_basic", width=80)
def _(c):
    c.print(movies(title="Star Wars Movies"))


@case("table_bench", width=100, height=40)
def _(c):
    t = Table(title="Benchmark table", box=box.ROUNDED, header_style="bold magenta")
    for name in ["ID", "Name", "Description", "Price", "Status"]:
        t.add_column(name, justify="right" if name in ("ID", "Price") else "left")
    for i in range(30):
        t.add_row(
            str(i),
            f"Item {i}",
            f"A [italic]longer[/italic] description for item {i}",
            f"{i * 3.5:.2f}",
            "[green]ok[/green]" if i % 3 else "[red]fail[/red]",
        )
    c.print(t)


@case("table_boxes", width=40)
def _(c):
    for name in BOXES:
        c.print(name)
        c.print(small(box=getattr(box, name), show_footer=True))


@case("table_boxes_lines", width=40)
def _(c):
    for name in BOXES:
        c.print(small(box=getattr(box, name), show_lines=True, title=name))


@case("table_boxes_noheader", width=40)
def _(c):
    for name in BOXES:
        c.print(small(box=getattr(box, name), show_header=False, caption=name))


@case("table_boxes_noedge", width=40)
def _(c):
    for name in BOXES:
        c.print(small(box=getattr(box, name), show_edge=False, show_footer=True, show_lines=True))


@case("table_show_flags", width=50)
def _(c):
    for header in (True, False):
        for footer in (True, False):
            for edge in (True, False):
                for lines in (True, False):
                    c.print(f"header={header} footer={footer} edge={edge} lines={lines}")
                    c.print(
                        small(
                            show_header=header, show_footer=footer, show_edge=edge, show_lines=lines
                        )
                    )


@case("table_no_box", width=50)
def _(c):
    c.print(small(box=None))
    c.print(small(box=None, show_footer=True, show_lines=True, leading=1))
    c.print(small(box=None, show_header=False, padding=0))


@case("table_leading", width=50)
def _(c):
    c.print(small(leading=1))
    c.print(small(leading=2, show_footer=True, box=box.SQUARE))
    c.print(small(leading=1, show_edge=False, box=box.ROUNDED))


@case("table_sections", width=50)
def _(c):
    t = Table("Name", "Value", box=box.ROUNDED)
    t.add_row("a", "1")
    t.add_row("b", "2", end_section=True)
    t.add_row("c", "3")
    t.add_section()
    t.add_row("d", "4")
    t.add_row("e", "5")
    t.add_section()
    c.print(t)
    t.show_footer = True
    c.print(t)
    empty = Table("x")
    empty.add_section()
    c.print(empty)


@case("table_row_styles", width=60)
def _(c):
    t = movies(row_styles=["", "on grey11"])
    c.print(t)
    t = movies(row_styles=["dim", "bold"], box=box.SIMPLE)
    c.print(t)
    t = Table("A", "B", box=box.MINIMAL, row_styles=["on blue"])
    t.add_row("1", "2", style="on red")
    t.add_row("3", "4")
    t.add_row("5", "6", style="italic")
    c.print(t)
    t = Table("A", "B", box=box.SIMPLE_HEAD)
    t.add_row("x", "y", style="on #203040")
    t.add_row("z", "w", style=None)
    c.print(t)


@case("table_title_caption", width=60)
def _(c):
    for j in ("left", "center", "right", "full"):
        c.print(
            movies(
                title=f"Title {j} justified with some words",
                caption=f"Caption {j} justified, a long caption that will wrap around",
                title_justify=j,
                caption_justify=j,
            )
        )
    c.print(
        small(
            title="[bold]Styled[/] title",
            title_style="red on white",
            caption="cap",
            caption_style="italic blue",
        )
    )
    c.print(
        small(
            title=Text("Text title", style="green"), caption=Text("Text caption", justify="right")
        )
    )
    c.print(small(title="", caption=""))
    c.print(small(title="no style", title_style=""))


@case("table_padding", width=60)
def _(c):
    c.print(small(padding=0))
    c.print(small(padding=(1, 2)))
    c.print(small(padding=(1, 2, 0, 3), show_footer=True))
    c.print(small(padding=(1, 2), collapse_padding=True))
    c.print(small(padding=(0, 2), pad_edge=False))
    c.print(small(padding=(1, 1, 1, 1), pad_edge=False, collapse_padding=True, show_lines=True))
    c.print(small(padding=(2, 1, 1, 3), collapse_padding=True, box=None))


@case("table_expand", width=60)
def _(c):
    c.print(small(expand=True))
    c.print(small(width=40))
    c.print(small(width=20))
    c.print(small(min_width=30))
    c.print(small(min_width=30, expand=True))
    c.print(movies(expand=True))
    c.print(small(min_width=10, expand=True))
    c.print(small(width=50, min_width=70))


@case("table_ratio", width=60)
def _(c):
    t = Table(expand=True)
    t.add_column("one", ratio=1)
    t.add_column("two", ratio=2)
    t.add_column("fixed")
    t.add_row("a", "b", "c")
    c.print(t)
    t = Table(expand=True, box=box.SQUARE)
    t.add_column("r3", ratio=3)
    t.add_column("r1", ratio=1, width=20)
    t.add_column("none", ratio=None)
    t.add_row("some text here", "x", "fixed width column")
    c.print(t)
    t = Table(width=30)
    t.add_column("A", ratio=1)
    t.add_column("B", ratio=1)
    t.add_column("C", ratio=1)
    t.add_row("a long piece of text that wraps", "b", "c")
    c.print(t)
    t = Table()
    t.add_column("not expanded", ratio=2)
    t.add_column("x", ratio=1)
    t.add_row("ratio ignored", "y")
    c.print(t)
    t = Table.grid(expand=True)
    t.add_column(ratio=1)
    t.add_column(ratio=3, justify="right")
    t.add_row("left", "right")
    c.print(t)
    t = Table(expand=True)
    t.add_column("big", ratio=1)
    t.add_column("fixed", min_width=50)
    t.add_row("x", "y")
    c.print(t)
    t = Table(expand=True)
    t.add_column("zero", ratio=0)
    t.add_column("one", ratio=1)
    t.add_row("x", "y")
    c.print(t)


@case("table_minmax", width=60)
def _(c):
    t = Table()
    t.add_column("min", min_width=12)
    t.add_column("max", max_width=6)
    t.add_column("both", min_width=4, max_width=8)
    t.add_column("fixed", width=5)
    t.add_row("a", "long text in max column", "text text text", "abcdefghij")
    c.print(t)
    t = Table(box=box.ASCII)
    t.add_column("w0", width=0)
    t.add_column("w1", width=1)
    t.add_row("x", "yy")
    c.print(t)


LOREM = (
    "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor "
    "incididunt ut labore et dolore magna aliqua."
)


@case("table_narrow", width=40)
def _(c):
    t = Table("Name", "Description", "Notes")
    t.add_row("short", LOREM, "x")
    t.add_row("a bit longer name", "words", LOREM[:50])
    c.print(t)
    c.print(t, width=25)
    c.print(t, width=12)
    c.print(t, width=6)
    c.print(t, width=3)
    t = Table("nowrap", "wrap")
    t.columns[0].no_wrap = True
    t.add_row("this column will not wrap at all", "this one wraps around nicely")
    c.print(t)
    c.print(movies(), width=30)


@case("table_overflow", width=40)
def _(c):
    for ov in ("fold", "crop", "ellipsis", "ignore"):
        t = Table(title=ov)
        t.add_column("col", overflow=ov, max_width=8)
        t.add_column("nowrap", overflow=ov, no_wrap=True, max_width=8)
        t.add_row("supercalifragilistic word", "another long line here")
        c.print(t)


@case("table_justify_vertical", width=70)
def _(c):
    t = Table(show_lines=True)
    for j in ("left", "center", "right", "full"):
        t.add_column(j, justify=j, width=12)
    t.add_row(*(["some words to justify in a cell"] * 4))
    c.print(t)
    t = Table(show_lines=True)
    for v in ("top", "middle", "bottom"):
        t.add_column(v, vertical=v)
    t.add_column("tall")
    t.add_row("a", "b", "c", "1\n2\n3\n4\n5")
    t.add_row("x\ny", "x\ny", "x\ny", "1\n2\n3\n4")
    c.print(t)
    t = Table("A", "B")
    t.add_row(Align("top", vertical="top"), "1\n2\n3")
    t.add_row(Align("mid", vertical="middle", align="center"), "1\n2\n3")
    t.add_row(Align("bot", vertical="bottom", align="right"), "1\n2\n3")
    t.columns[0].vertical = "bottom"
    c.print(t)
    t = Table(Column("H1\nH2\nH3"), Column("short header", vertical="middle"), show_footer=True)
    t.columns[0].footer = "f"
    t.columns[1].footer = "foot\ntwo\nthree"
    t.add_row("x", "y")
    c.print(t)


@case("table_cjk", width=50)
def _(c):
    t = Table("名前", "説明", title="日本語のテーブル")
    t.add_row("東京", "日本の首都であり、最大の都市です。")
    t.add_row("大阪", "関西地方の中心都市")
    t.add_row("mixed 漢字 text", "😀 emoji 😀 and 한국어")
    c.print(t)
    c.print(t, width=24)
    c.print(t, width=14)


@case("table_empty", width=40)
def _(c):
    c.print(Table())
    c.print(Table(title="no columns"))
    c.print(Table("A", "B"))
    c.print(Table("A", "B", show_header=False))
    c.print(Table("A", "B", show_footer=True))
    t = Table("A", "B", title="header only", box=box.ROUNDED)
    c.print(t)
    t = Table(show_header=False)
    t.add_column()
    c.print(t)
    t = Table("", "")
    t.add_row("", "")
    c.print(t)
    c.print(Table.grid())
    t = Table.grid()
    t.add_row()
    c.print(t)


@case("table_nested", width=70)
def _(c):
    inner = Table("x", "y", box=box.SIMPLE)
    inner.add_row("1", "2")
    inner.add_row("3", "4")
    t = Table("outer", "nested", title="Nested")
    t.add_row("first", inner)
    t.add_row("second", movies(box=box.MINIMAL))
    c.print(t)
    deep = Table("level 3")
    deep.add_row("deep cell content")
    mid = Table("level 2", box=box.DOUBLE)
    mid.add_row(deep)
    top = Table("level 1", box=box.ROUNDED, expand=True)
    top.add_row(mid)
    c.print(top)
    c.print(top, width=20)
    g = Table.grid(padding=(0, 1))
    g.add_row(inner, Padding(inner, 1))
    c.print(g)


@case("table_grid", width=50)
def _(c):
    g = Table.grid()
    g.add_column()
    g.add_column(justify="right")
    g.add_row("Name:", "Value")
    g.add_row("Longer name:", "v")
    c.print(g)
    g = Table.grid(padding=1)
    g.add_row("a", "b", "c")
    g.add_row("dd", "ee", "ff")
    c.print(g)
    g = Table.grid(expand=True)
    g.add_column(justify="left")
    g.add_column(justify="center")
    g.add_column(justify="right")
    g.add_row("left", "center", "right")
    c.print(g)
    g = Table.grid("h1", "h2", pad_edge=True, padding=(0, 2))
    g.add_row("x", "y")
    c.print(g)
    g = Table.grid(collapse_padding=False, padding=(1, 2))
    g.add_row("p", "q")
    g.add_row("r", "s")
    c.print(g)


@case("table_styles", width=60)
def _(c):
    t = movies(
        style="on grey23",
        border_style="bright_blue",
        header_style="bold red",
        title="styled",
        title_style="reverse",
    )
    c.print(t)
    t = small(
        show_footer=True, footer_style="italic yellow", header_style=None, border_style="green"
    )
    t.columns[0].header_style = "underline"
    t.columns[1].footer_style = "bold"
    t.columns[1].style = "on dark_red"
    c.print(t)
    t = small(box=box.SIMPLE, style="blue", row_styles=["on #101010", "on #303030"])
    c.print(t)


@case("table_highlight", width=60)
def _(c):
    t = Table("data", "more", highlight=True)
    t.add_row("1 2 3 True None", "'string' https://example.com")
    t.add_column("late column")
    c.print(t)
    t = Table(title="1 2 3 not highlighted")
    t.add_column("hl", highlight=True)
    t.add_column("no")
    t.add_row("[1, 2.5, None]", "[1, 2.5, None]")
    c.print(t)


@case("table_highlight_console", width=60, highlight=True)
def _(c):
    t = Table("numbers 123", "plain", title="Title 123")
    t.add_row("1 2 3", "x")
    c.print(t)


@case("table_extra_cells", width=60)
def _(c):
    t = Table("A")
    t.add_row("1")
    t.add_row("2", "extra", "more")
    t.add_row(None, "x")
    t.add_row()
    c.print(t)
    t = Table("A", "B")
    t.add_row("x", "y")
    t.add_column("C")
    t.add_row("p", "q", "r")
    c.print(t)
    t = Table("A", "B", show_footer=True)
    t.add_row("only")
    c.print(t)


@case("table_columns_obj", width=60)
def _(c):
    t = Table(
        Column("First", style="red", justify="center"),
        "Second",
        Column(header="Third", footer="foot", no_wrap=True),
        show_footer=True,
    )
    t.add_row("a", "b", "c")
    c.print(t)
    print(t.row_count, file=c.file)


@case("table_measure", width=60)
def _(c):
    c.print(small(), justify="center")
    c.print(small(), justify="right")
    c.print(Padding(small(title="padded"), (0, 4), expand=False))
    c.print(Align.center(small(width=30)))
    c.print(Align.center(small(min_width=36)))
    t = Table("aaa", "b", box=box.ROUNDED, show_edge=False)
    t.add_row("x", "y")
    c.print(t, justify="center")
    c.print(Align.center(Table.grid()))
    c.print(Align.right(Table(box=None)))


@case("table_text_cells", width=60)
def _(c):
    t = Table("Text", "Markup")
    t.add_row(Text("plain [not markup]"), "[bold red]markup[/]")
    t.add_row(Text("right justified", justify="right"), Text("styled", style="blue on white"))
    t.add_row(Text.assemble(("multi", "bold"), " ", ("styled", "italic")), ":smile: emoji")
    t.add_row(Text("no wrap text that is long", no_wrap=True, overflow="ellipsis"), "x" * 70)
    c.print(t)


@case("table_legacy_windows", width=40, legacy_windows=True)
def _(c):
    c.print(small(box=box.ROUNDED))
    c.print(small(box=box.ROUNDED, safe_box=False))
    c.print(small(box=box.HEAVY_HEAD))


@case("table_unsafe_console", width=40, legacy_windows=True, safe_box=False)
def _(c):
    c.print(small(box=box.ROUNDED))
    c.print(small(box=box.ROUNDED, safe_box=True))


@case("table_many_columns", width=50)
def _(c):
    t = Table(*[f"c{i}" for i in range(12)])
    t.add_row(*[f"value {i}" for i in range(12)])
    c.print(t)
    t = Table(*[f"col{i}" for i in range(30)], box=box.ASCII)
    t.add_row(*["v"] * 30)
    c.print(t)


@case("table_wide_content", width=80)
def _(c):
    t = Table("id", "text", "more", box=box.HEAVY_EDGE, show_lines=True)
    for i in range(5):
        t.add_row(str(i), LOREM * (i % 3 + 1), "word " * (i * 4))
    c.print(t)


@case("table_bench_hl", width=100, height=40, highlight=True)
def _(c):
    t = Table(title="Benchmark table", box=box.ROUNDED, header_style="bold magenta")
    for name in ["ID", "Name", "Description", "Price", "Status"]:
        t.add_column(name, justify="right" if name in ("ID", "Price") else "left")
    for i in range(30):
        t.add_row(
            str(i),
            f"Item {i}",
            f"A [italic]longer[/italic] description for item {i}",
            f"{i * 3.5:.2f}",
            "[green]ok[/green]" if i % 3 else "[red]fail[/red]",
        )
    c.print(t)


@case("table_markup_off", width=60)
def _(c):
    t = Table("[b]head[/b]", "plain", title="[i]title[/i]", caption="[u]cap[/u]")
    t.add_row("[red]not markup[/red]", Text("[x]"))
    t.add_column("hl [1]", highlight=True)
    c.print(t, markup=False)
    c.print(t)


@case("table_console_markup_off", width=60, markup=False)
def _(c):
    t = Table("[b]head[/b]", "plain", title="[i]title[/i]")
    t.add_row("[red]not markup[/red]", "x")
    c.print(t)


# Randomised tables: a tiny LCG (mirrored in tests/Parity/Table.lean) picks table/column options,
# cell contents and the print width.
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
    "some longer text with spaces",
    "end.",
]
FUZZ_BOXES = [
    box.ASCII,
    box.SQUARE,
    box.MINIMAL,
    box.SIMPLE,
    box.HORIZONTALS,
    box.ROUNDED,
    box.HEAVY_HEAD,
    box.DOUBLE_EDGE,
    box.MARKDOWN,
    None,
]
FUZZ_PADS = [(0, 1), 0, (1, 2), (0, 1, 0, 2), (1, 1, 0, 0)]
JUSTIFY = ["left", "center", "right", "full"]
VERTICAL = ["top", "middle", "bottom"]
OVERFLOW = ["fold", "crop", "ellipsis", "ignore"]


def fuzz_text(r):
    n = r.next(4)
    return " ".join(FUZZ_WORDS[r.next(len(FUZZ_WORDS))] for _ in range(n))


def fuzz_nested(r):
    t = Table(box=box.SIMPLE if r.next(2) == 0 else box.SQUARE)
    for _ in range(1 + r.next(2)):
        t.add_column(fuzz_text(r))
    t.add_row(fuzz_text(r), fuzz_text(r))
    return t


def fuzz_table(r):
    kw = {}
    kw["box"] = FUZZ_BOXES[r.next(len(FUZZ_BOXES))]
    kw["show_header"] = r.next(4) != 0
    kw["show_footer"] = r.next(3) == 0
    kw["show_edge"] = r.next(4) != 0
    kw["show_lines"] = r.next(3) == 0
    kw["padding"] = FUZZ_PADS[r.next(len(FUZZ_PADS))]
    kw["collapse_padding"] = r.next(3) == 0
    kw["pad_edge"] = r.next(4) != 0
    kw["expand"] = r.next(3) == 0
    kw["width"] = 20 + r.next(40) if r.next(6) >= 4 else None
    kw["min_width"] = 10 + r.next(50) if r.next(6) >= 4 else None
    kw["leading"] = 1 if r.next(8) == 0 else 0
    kw["title"] = fuzz_text(r) if r.next(4) == 0 else None
    kw["title_justify"] = JUSTIFY[r.next(4)]
    kw["row_styles"] = ["", "on blue"] if r.next(4) == 0 else None
    t = Table(**kw)
    ncols = 1 + r.next(5)
    for _ in range(ncols):
        ckw = {}
        ckw["justify"] = JUSTIFY[r.next(4)]
        ckw["vertical"] = VERTICAL[r.next(3)]
        ckw["overflow"] = OVERFLOW[r.next(4)]
        ckw["no_wrap"] = r.next(5) == 0
        ckw["width"] = 1 + r.next(15) if r.next(8) == 0 else None
        ckw["min_width"] = r.next(20) if r.next(6) == 0 else None
        ckw["max_width"] = r.next(20) if r.next(6) == 0 else None
        ckw["ratio"] = r.next(4) if r.next(5) == 0 else None
        header = fuzz_text(r)
        footer = fuzz_text(r)
        t.add_column(header, footer, **ckw)
    nrows = r.next(5)
    for _ in range(nrows):
        n = r.next(ncols + 2)
        cells = [fuzz_nested(r) if r.next(12) == 0 else fuzz_text(r) for _ in range(n)]
        t.add_row(*cells, end_section=r.next(5) == 0)
    width = 5 + r.next(70)
    return t, width


def fuzz_case(seed):
    def run(c):
        r = Rng(seed)
        for i in range(25):
            t, width = fuzz_table(r)
            c.print(f"#{i} width={width}")
            c.print(t, width=width)

    return run


# Seeds 2 and 14 are skipped: they produce a table on which rich itself fails
# (AssertionError in ratio_distribute when every column collapses to width 0).
FUZZ_SEEDS = [1, 3, 4, 5, 6, 7, 8, 9, 10, 11]
for _seed in FUZZ_SEEDS:
    case(f"table_fuzz_{_seed}", width=80)(fuzz_case(_seed))


if __name__ == "__main__":
    main()
