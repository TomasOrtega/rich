import os
import tempfile

from harness import case, main
from rich.panel import Panel
from rich.rule import Rule
from rich.terminal_theme import MONOKAI, NIGHT_OWLISH, TerminalTheme
from rich.text import Text

CUSTOM_THEME = TerminalTheme(
    (10, 20, 30),
    (200, 210, 220),
    [
        (0, 0, 0),
        (170, 0, 0),
        (0, 170, 0),
        (170, 85, 0),
        (0, 0, 170),
        (170, 0, 170),
        (0, 170, 170),
        (170, 170, 170),
    ],
    [
        (85, 85, 85),
        (255, 85, 85),
        (85, 255, 85),
        (255, 255, 85),
        (85, 85, 255),
        (255, 85, 255),
        (85, 255, 255),
        (255, 255, 255),
    ],
)


def content(c):
    c.print(
        "[bold red]Hello[/] [italic]World[/] [underline]under[/] [strike]strike[/] [overline]over[/]"
    )
    c.print(
        "[blue on white]colors[/] [color(200)]256[/] [#ff8800]truecolor[/] [default on default]default[/]"
    )
    c.print(
        "[dim]dim[/] [dim red]dim red[/] [reverse]reverse[/] [reverse green on black]rev2[/] [dim reverse]dr[/]"
    )
    c.print(Panel("Panel [b]content[/b]", title="Title", border_style="magenta"))


@case("export_html_basic", width=50, record=True)
def _(c):
    content(c)
    c.file.write(c.export_html())


@case("export_html_inline", width=50, record=True)
def _(c):
    content(c)
    c.file.write(c.export_html(inline_styles=True))


@case("export_html_theme", width=50, record=True)
def _(c):
    content(c)
    c.file.write(c.export_html(theme=MONOKAI, clear=False))
    c.file.write(c.export_html(theme=CUSTOM_THEME, inline_styles=True))


@case("export_html_links", width=50, record=True)
def _(c):
    c.print(
        '[link=https://example.com]a link[/link] and [bold link=https://x.y/?a=1&b="2"]bold link[/]'
    )
    c.print(Text.from_ansi("\x1b]8;;http://x\x1b\\link\x1b]8;;\x1b\\ after"))
    c.file.write(c.export_html(clear=False))
    c.file.write(c.export_html(inline_styles=True))


@case("export_html_escape", width=50, record=True)
def _(c):
    c.print("<tag attr=\"v\" other='w'> & [bold]<b>&amp;[/bold]", markup=True)
    c.print(Text("plain <>&\"' text"))
    c.file.write(c.export_html())
    c.file.write(c.export_html(inline_styles=True))


@case("export_html_code_format", width=40, record=True)
def _(c):
    c.print("[green]custom[/] format")
    c.file.write(
        c.export_html(
            code_format="<pre>{code}</pre>\n<style>{stylesheet}</style>\n{foreground} {background} {{literal}}\n",
            clear=False,
        )
    )
    c.file.write(c.export_html(code_format="{code}|{stylesheet}|", inline_styles=True))


@case("export_html_clear", width=40, record=True)
def _(c):
    c.print("first")
    c.file.write(c.export_html(clear=False))
    c.print("[red]second[/]")
    c.file.write(c.export_html())
    c.file.write(c.export_html())


@case("export_html_control", width=40, record=True)
def _(c):
    c.print("a")
    c.bell()
    c.print("b")
    c.file.write(c.export_html())


@case("export_html_empty", width=40, record=True)
def _(c):
    c.file.write(c.export_html())


@case("export_save_html", width=40, record=True)
def _(c):
    content(c)
    fd, path = tempfile.mkstemp()
    os.close(fd)
    c.save_html(path, clear=False)
    with open(path, encoding="utf-8") as f:
        c.file.write(f.read())
    c.save_html(path, theme=NIGHT_OWLISH, inline_styles=True, code_format="[{code}]")
    with open(path, encoding="utf-8") as f:
        c.file.write(f.read())
    os.unlink(path)


@case("export_svg_basic", width=50, record=True)
def _(c):
    content(c)
    c.file.write(c.export_svg())


@case("export_svg_unique_id", width=50, record=True)
def _(c):
    content(c)
    c.file.write(c.export_svg(title="My Title <&> 'q'", unique_id="test-id", clear=False))
    c.file.write(c.export_svg(title="Other title"))


@case("export_svg_theme", width=40, record=True)
def _(c):
    content(c)
    c.file.write(c.export_svg(theme=MONOKAI, title="", clear=False))
    c.file.write(c.export_svg(theme=CUSTOM_THEME, title="custom"))


@case("export_svg_styles", width=40, record=True)
def _(c):
    c.print(
        "[on red]bg red[/] [reverse]rev[/] [reverse blue]rev blue[/] [reverse on yellow]rev on yellow[/]"
    )
    c.print("[dim]dim[/] [dim on blue]dim on blue[/] [b i u s]all[/]   [on default]spaces[/]   ")
    c.print("[on green]   [/] [on #123456]x[/] [color(100) on color(200)]eight bit[/]")
    c.file.write(c.export_svg())


@case("export_svg_font_aspect", width=30, record=True)
def _(c):
    c.print("[bold]Aspect[/] ratio test")
    c.print(Rule("rule"))
    c.file.write(c.export_svg(font_aspect_ratio=0.5, clear=False))
    c.file.write(c.export_svg(font_aspect_ratio=0.73, unique_id="u"))


@case("export_svg_empty", width=30, record=True)
def _(c):
    c.file.write(c.export_svg())


@case("export_svg_cjk", width=30, record=True)
def _(c):
    c.print("你好世界 [bold]日本語[/] :smiley: emoji")
    c.print(Panel.fit("中文", title="标题"))
    c.file.write(c.export_svg())


@case("export_svg_ansi", width=40, record=True)
def _(c):
    c.print(
        Text.from_ansi(
            "\x1b[1;31mred\x1b[0m \x1b]8;;http://x\x1b\\link\x1b]8;;\x1b\\ after \x1b[38;5;100mc\x1b[48;2;1;2;3md"
        )
    )
    c.file.write(c.export_svg(clear=False))
    c.file.write(c.export_html())


@case("export_svg_control", width=30, record=True)
def _(c):
    c.print("before")
    c.bell()
    c.print("after", end="")
    c.file.write(c.export_svg())


@case("export_svg_long", width=20, record=True)
def _(c):
    for i in range(12):
        c.print(f"line {i} " + "x" * i, style="bold" if i % 2 else None)
    c.print("a line that is much too long for the width and wraps")
    c.file.write(c.export_svg(title="long"))


@case("export_save_svg", width=30, record=True)
def _(c):
    c.print("[bold magenta]save[/] svg")
    fd, path = tempfile.mkstemp()
    os.close(fd)
    c.save_svg(path, clear=False)
    with open(path, encoding="utf-8") as f:
        c.file.write(f.read())
    c.save_svg(
        path,
        title="T",
        theme=MONOKAI,
        unique_id="x",
        font_aspect_ratio=0.6,
        code_format="{unique_id} {width} {height} {char_width} {line_height} {terminal_width} {terminal_height} {terminal_x} {terminal_y}\n{matrix}\n{styles}",
    )
    with open(path, encoding="utf-8") as f:
        c.file.write(f.read())
    os.unlink(path)


@case("export_text_styles", width=30, record=True)
def _(c):
    c.print("[bold]text[/] export")
    c.file.write(c.export_text(clear=False))
    c.file.write(c.export_text(styles=True))


if __name__ == "__main__":
    main()
