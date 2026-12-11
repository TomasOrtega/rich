from harness import case, main
from rich.layout import Layout, NoSplitter
from rich.panel import Panel
from rich.text import Text


def regions(c, layout, width, height):
    for lay, (region, lines) in layout.render(
        c, c.options.update_dimensions(width, height)
    ).items():
        c.print(
            f"{lay.name} {region.x} {region.y} {region.width} {region.height} {len(lines)}",
            markup=False,
        )


@case("layout_placeholder", width=40, height=8)
def _(c):
    c.print(Layout())


@case("layout_named_placeholder", width=40, height=6)
def _(c):
    c.print(Layout(name="root"))
    c.print(Layout(name="sized", size=3, minimum_size=2, ratio=4))


@case("layout_split_column", width=40, height=12)
def _(c):
    layout = Layout(name="root")
    layout.split_column(
        Layout(name="header", size=3), Layout(name="main"), Layout(name="footer", size=3)
    )
    c.print(layout)


@case("layout_split_row", width=60, height=6)
def _(c):
    layout = Layout()
    layout.split_row(
        Layout(name="a"), Layout(name="b", ratio=2), Layout("fixed", name="c", size=10)
    )
    c.print(layout)


@case("layout_nested", width=60, height=14)
def _(c):
    layout = Layout(name="root")
    layout.split(
        Layout(name="header", size=3), Layout(ratio=1, name="main"), Layout(size=4, name="footer")
    )
    layout["main"].split_row(Layout(name="side"), Layout(name="body", ratio=2, minimum_size=20))
    layout["side"].split(Layout(name="top"), Layout(name="bottom"))
    layout["header"].update(Panel("[bold]Header[/]", style="on blue"))
    layout["body"].update(
        Text("Body text that is quite long and should wrap around inside the region", style="green")
    )
    layout["footer"].update("Footer [italic]markup[/]")
    c.print(layout)
    regions(c, layout, 60, 14)


@case("layout_visible", width=40, height=6)
def _(c):
    layout = Layout()
    layout.split_row(
        Layout("one", name="one"),
        Layout("two", name="two", visible=False),
        Layout("three", name="three"),
    )
    c.print(layout)
    layout["two"].visible = True
    layout["one"].visible = False
    c.print(layout)


@case("layout_add_unsplit", width=40, height=5)
def _(c):
    layout = Layout("root content")
    layout.split_row(Layout("a"), Layout("b"))
    layout.add_split(Layout("c"), "plain string")
    c.print(layout)
    layout.unsplit()
    c.print(layout)


@case("layout_minimum_size", width=30, height=6)
def _(c):
    layout = Layout()
    layout.split_row(
        Layout("x", minimum_size=20), Layout("y", minimum_size=20), Layout("z", size=5)
    )
    c.print(layout)
    layout2 = Layout()
    layout2.split_row(Layout("p", minimum_size=0, size=40), Layout("q", minimum_size=0))
    c.print(layout2)
    layout3 = Layout()
    layout3.split_row(Layout("r", ratio=0), Layout("s", ratio=3), Layout("t", size=0))
    c.print(layout3)


@case("layout_ratios", width=37, height=7)
def _(c):
    layout = Layout()
    layout.split_column(Layout("1", ratio=1), Layout("2", ratio=2), Layout("3", ratio=3))
    c.print(layout)
    layout = Layout()
    layout.split_row(*[Layout(str(i), ratio=i) for i in range(1, 6)])
    c.print(layout)


@case("layout_narrow", width=12, height=6)
def _(c):
    layout = Layout(name="a very long name")
    layout.split_row(Layout(name="left side"), Layout(name="r", size=5))
    c.print(layout)


@case("layout_narrow_tiny", width=5, height=3)
def _(c):
    c.print(Layout(name="x"))
    c.print(Layout())


@case("layout_cjk", width=40, height=6)
def _(c):
    layout = Layout(name="中文")
    layout.split_row(Layout("你好世界，这是一个很长的句子", name="左"), Layout(name="右边"))
    c.print(layout)


@case("layout_empty_renderable", width=30, height=4)
def _(c):
    layout = Layout()
    layout.split_row(Layout(""), Layout(Text("")), Layout(name="u"))
    layout["u"].update("")
    c.print(layout)


@case("layout_print_height", width=30, height=20)
def _(c):
    layout = Layout(name="h")
    layout.split_column(Layout("top"), Layout("bottom"))
    c.print(layout, height=6)


@case("layout_in_panel", width=40, height=20)
def _(c):
    layout = Layout()
    layout.split_row(Layout("left"), Layout("right"))
    c.print(Panel(layout, height=6, title="Layout in panel"))


@case("layout_get", width=40, height=5)
def _(c):
    layout = Layout(name="root")
    layout.split_row(Layout(name="left"), Layout(name="right", visible=False))
    layout["right"].split_column(Layout(name="deep"))
    for name in ["root", "left", "right", "deep", "missing"]:
        found = layout.get(name)
        c.print(f"{name}: {found!r}", markup=False)
    try:
        layout["missing"]
    except KeyError as error:
        c.print(str(error), markup=False)
    try:
        layout.split(splitter="diagonal")
    except NoSplitter as error:
        c.print(str(error), markup=False)
    c.print(repr(Layout(name="x", size=3, minimum_size=2, ratio=3)), markup=False)
    c.print(layout["deep"])


@case("layout_refresh_screen", width=30, height=6)
def _(c):
    layout = Layout(name="root")
    layout.split_row(Layout("left", name="left"), Layout("right", name="right"))
    c.print(layout)
    c.set_alt_screen(True)
    layout["right"].update("[bold]updated[/] content here")
    layout.refresh_screen(c, "right")
    c.set_alt_screen(False)


@case("layout_style_renderables", width=40, height=6)
def _(c):
    layout = Layout()
    layout.split_row(Layout(Panel("A", border_style="red")), Layout(Panel.fit("B", title="t")))
    c.print(layout, style="on grey23")


@case("layout_tree", width=80)
def _(c):
    layout = Layout(name="root")
    layout.split(
        Layout(name="header", size=3), Layout(ratio=1, name="main"), Layout(size=10, name="footer")
    )
    layout["main"].split_row(Layout(name="side"), Layout(name="body", ratio=2, minimum_size=4))
    layout["side"].visible = False
    layout["body"].split_column(Layout(), Layout(name="deep"))
    c.print(layout.tree)
    c.print(Layout().tree)


if __name__ == "__main__":
    main()
