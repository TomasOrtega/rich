import io

from harness import case, main
from rich.align import Align
from rich.console import Group
from rich.measure import Measurement
from rich.padding import Padding
from rich.segment import Segments
from rich.style import Style
from rich.text import Text
from rich.tree import Tree


class AsciiIO(io.StringIO):
    encoding = "ascii"


def sample():
    tree = Tree("Root")
    fruit = tree.add("Fruit")
    fruit.add("Apple")
    fruit.add("Banana")
    citrus = fruit.add("Citrus")
    citrus.add("Orange")
    citrus.add("Lemon")
    veg = tree.add("Vegetables")
    veg.add("Carrot")
    tree.add("Nuts")
    return tree


@case("tree_basic", width=40)
def _(c):
    c.print(sample())
    c.print(Tree("Lonely root"))
    t = Tree("One child")
    t.add("only").add("grandchild")
    c.print(t)


@case("tree_guide_styles", width=50)
def _(c):
    tree = Tree("Styled", guide_style="bold bright_blue")
    a = tree.add("bold guides (heavy)")
    a.add("inherits heavy")
    b = tree.add("double", guide_style="underline2 red")
    b.add("double child")
    b.add("double child 2").add("deeper")
    d = tree.add("thin green", guide_style="green")
    d.add("thin child")
    d.add("bold again", guide_style="bold").add("x")
    c.print(tree)


@case("tree_styles", width=50)
def _(c):
    tree = Tree("[b]Root[/b]", style="italic", guide_style="dim")
    a = tree.add("Red node", style="red")
    a.add("inherits red")
    a.add("on blue background", style="on blue").add("child of blue bg")
    tree.add(Text("Text label", style="magenta"))
    tree.add("plain [underline]markup[/]", style=Style(bold=True))
    tree.add("guide with bgcolor", guide_style="yellow on red").add("leaf")
    c.print(tree)


@case("tree_expanded", width=40)
def _(c):
    tree = Tree("Root")
    a = tree.add("collapsed", expanded=False)
    a.add("hidden 1")
    a.add("hidden 2")
    b = tree.add("open")
    b.add("visible").add("collapsed leaf parent", expanded=False).add("hidden")
    tree.add("last")
    c.print(tree)
    c.print(Tree("collapsed root", expanded=False))
    t = Tree("collapsed root with kids", expanded=False)
    t.add("kid")
    c.print(t)


@case("tree_hide_root", width=40)
def _(c):
    tree = sample()
    tree.hide_root = True
    c.print(tree)
    t = Tree("hidden", hide_root=True)
    t.add("single").add("child")
    c.print(t)
    t2 = Tree("hidden", hide_root=True)
    c.print(t2)
    t3 = Tree("hidden", hide_root=True, guide_style="bold red")
    x = t3.add("a")
    x.add("a1")
    x.add("a2")
    t3.add("b").add("b1")
    c.print(t3)


@case("tree_highlight", width=60)
def _(c):
    tree = Tree("Numbers 123 and 'strings' True None", highlight=True)
    tree.add("child 456 [1, 2, 3]").add("http://example.org 0x1F")
    c.print(tree)
    t2 = Tree("No highlight 123 True")
    t2.add("child 456")
    c.print(t2)


@case("tree_wide", width=24)
def _(c):
    tree = Tree("A root label that is long enough to wrap around")
    a = tree.add("A child label which also wraps over several lines")
    a.add("Grandchild with more words that wrap").add("Great grandchild deep in the tree")
    a.add("中文字符的标签很宽")
    tree.add("multi\nline\nlabel").add("child\nof multi")
    tree.add("last child with wrapping text here")
    c.print(tree)


@case("tree_narrow", width=10)
def _(c):
    tree = Tree("root")
    n = tree
    for i in range(4):
        n = n.add(f"level{i}")
        n.add(f"leaf{i}")
    c.print(tree)


@case("tree_very_narrow", width=4)
def _(c):
    c.print(sample())


@case("tree_ascii", width=40)
def _(c):
    c.file = AsciiIO()
    t = sample()
    t.children[0].guide_style = "bold"
    c.print(t)


@case("tree_legacy", width=40, legacy_windows=True)
def _(c):
    t = Tree("Legacy", guide_style="bold")
    t.add("a").add("b")
    t.add("c", guide_style="underline2")
    c.print(t)


@case("tree_renderable_labels", width=40)
def _(c):
    inner = Tree("inner tree")
    inner.add("inner child")
    tree = Tree(Padding("padded root", (0, 2), style="on green"))
    tree.add(inner)
    tree.add(Group("group line 1", "group line 2"))
    tree.add(Align.right("right"))
    tree.add("")
    tree.add("after empty")
    c.print(tree)


@case("tree_justify", width=40)
def _(c):
    t = sample()
    c.print(t, justify="center")
    c.print(t, justify="right")
    c.print(t, justify="left")
    c.print(t, justify="full")


@case("tree_measure", width=40)
def _(c):
    for t in (sample(), Tree("x"), Tree("collapsed", expanded=False)):
        m = Measurement.get(c, c.options, t)
        c.print(f"{m.minimum} {m.maximum}")
    t = sample()
    t.add("a much longer label at the top level of this tree")
    m = Measurement.get(c, c.options, t)
    c.print(f"{m.minimum} {m.maximum}")
    m = Measurement.get(c, c.options.update_width(20), t)
    c.print(f"{m.minimum} {m.maximum}")


@case("tree_style_names", width=40)
def _(c):
    t = Tree("root", style="layout.tree.row", guide_style="layout.tree.column")
    t.add("child").add("grandchild", style="not dim green")
    c.print(t)


@case("tree_segments", width=30)
def _(c):
    t = sample()
    opts = c.options.update(width=16)
    c.print(Segments(c.render(t, opts)))


if __name__ == "__main__":
    main()
