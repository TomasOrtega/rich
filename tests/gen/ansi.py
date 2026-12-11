from harness import case, main
from rich.ansi import SGR_STYLE_MAP, AnsiDecoder
from rich.panel import Panel
from rich.text import Text


def show(c, text):
    c.print(text)
    c.print(text.markup, markup=False, highlight=False, emoji=False)


@case("ansi_basic", width=60)
def _(c):
    show(c, Text.from_ansi("\x1b[1mbold\x1b[0m normal \x1b[31mred\x1b[0m \x1b[1;3;4mmulti\x1b[0m"))
    show(c, Text.from_ansi("no escapes at all"))


@case("ansi_all_sgr", width=60)
def _(c):
    for code in sorted(SGR_STYLE_MAP):
        show(c, Text.from_ansi(f"\x1b[1;31;44m{code}:\x1b[{code}mX\x1b[0mY"))


@case("ansi_colors", width=60)
def _(c):
    show(
        c,
        Text.from_ansi(
            "\x1b[38;5;196mA\x1b[48;5;21mB\x1b[38;2;10;20;30mC\x1b[48;2;1;2;3mD\x1b[39;49mE"
        ),
    )
    show(c, Text.from_ansi("\x1b[38;5;3mlow\x1b[38;5;12mbright\x1b[48;5;100mbg\x1b[0m"))
    show(c, Text.from_ansi("\x1b[90mgrey\x1b[97mwhite\x1b[100mbgrey\x1b[107mbwhite\x1b[0m"))


@case("ansi_malformed", width=60)
def _(c):
    show(c, Text.from_ansi("\x1b[38;2;1;2mA\x1b[0m"))
    show(c, Text.from_ansi("\x1b[38mB\x1b[0m"))
    show(c, Text.from_ansi("\x1b[38;5mC\x1b[0m"))
    show(c, Text.from_ansi("\x1b[48;3;1mD\x1b[0m"))
    show(c, Text.from_ansi("\x1b[38;5;999mE\x1b[0m"))
    show(c, Text.from_ansi("\x1b[;1mF\x1b[0m"))
    show(c, Text.from_ansi("\x1b[1:2mG\x1b[0m"))
    show(c, Text.from_ansi("\x1b[1mH\x1b[mI"))
    show(c, Text.from_ansi("\x1b[38;2;300;20;30mJ\x1b[0m"))
    show(c, Text.from_ansi("\x1b[1 mK\x1b[0m"))
    show(c, Text.from_ansi("\x1b[48;5;2;1mL\x1b[0m"))
    show(c, Text.from_ansi("\x1b[38;2;1;2;3;4mM\x1b[0m"))
    show(c, Text.from_ansi("\x1b[00031mN\x1b[0m"))
    show(c, Text.from_ansi("trailing esc \x1b"))
    show(c, Text.from_ansi("\x1b[12;99;31mO\x1b[0m"))


@case("ansi_links", width=60)
def _(c):
    show(c, Text.from_ansi("\x1b]8;id=1;https://example.com\x1b\\link\x1b]8;;\x1b\\ after"))
    show(
        c,
        Text.from_ansi(
            "\x1b[1m\x1b]8;;https://a.b/c?d=e;f\x1b\\bold link\x1b]8;;\x1b\\\x1b[0m done"
        ),
    )
    show(c, Text.from_ansi("\x1b]8;nosemicolon\x1b\\x \x1b]0;window title\x1b\\y"))
    show(c, Text.from_ansi("\x1b]8;;http://x\x1b\\a\x1b[32mb\x1b]8;;\x1b\\c\x1b[0md"))


@case("ansi_multiline", width=40)
def _(c):
    show(c, Text.from_ansi("line1 \x1b[1mbold\nstill bold\x1b[0m\nplain\n"))
    show(c, Text.from_ansi("\n\x1b[4munder\n\nline\x1b[0m"))


@case("ansi_cr", width=40)
def _(c):
    show(c, Text.from_ansi("abc\rdef"))
    show(c, Text.from_ansi("progress 10%\rprogress \x1b[1m100%\x1b[0m"))
    show(c, Text.from_ansi("\x1b[1mbold\rafter cr"))
    show(c, Text.from_ansi("a\r\nb\r"))


@case("ansi_other_escapes", width=40)
def _(c):
    show(c, Text.from_ansi("\x1b[2Kcleared\x1b[1A up \x1b[?25lhidden\x1b[?25h"))
    show(c, Text.from_ansi("\x1b(Bcharset\x1b(0x"))
    show(c, Text.from_ansi("\x1b=keypad\x1bMreverse\x1b7save\x1b8"))
    show(c, Text.from_ansi("\x1b("))
    show(c, Text.from_ansi("ab\x1b(\x1b[1mc\x1b[0m"))


@case("ansi_options", width=40)
def _(c):
    s = "\x1b[31mred\x1b[0m text\nsecond line"
    show(c, Text.from_ansi(s, style="bold"))
    show(c, Text.from_ansi(s, justify="center"))
    show(c, Text.from_ansi(s, justify="right", style="on blue"))
    show(
        c,
        Text.from_ansi(
            "a long line that will not wrap at all in this width", no_wrap=True, overflow="ellipsis"
        ),
    )
    show(c, Text.from_ansi("ends without newline", end=""))
    c.print("|")
    show(c, Text.from_ansi("\tTab\x1b[1mbed\tx", tab_size=4))
    show(c, Text.from_ansi("\tTab\tdefault"))


@case("ansi_empty", width=40)
def _(c):
    show(c, Text.from_ansi(""))
    show(c, Text.from_ansi("\n"))
    show(c, Text.from_ansi("\x1b[1m\x1b[0m"))


@case("ansi_control_chars", width=40)
def _(c):
    show(c, Text.from_ansi("bell\x07 back\x08 vt\x0b ff\x0c end"))


@case("ansi_decoder_state", width=40)
def _(c):
    # Decode everything before printing: rich caches str(style) on the decoder's style object,
    # and Style.update_link copies that cache (so printing markup in between would change it).
    decoder = AnsiDecoder()
    texts = list(decoder.decode("\x1b[1mfoo\nbar\x1b[32m"))
    texts += list(decoder.decode("continued\x1b[0m plain"))
    texts.append(decoder.decode_line("\x1b[3mitalic"))
    texts.append(decoder.decode_line("still italic\x1b]8;;http://z\x1b\\link"))
    texts.append(decoder.decode_line("next line"))
    for text in texts:
        show(c, text)


@case("ansi_cjk", width=20)
def _(c):
    show(c, Text.from_ansi("\x1b[32m你好\x1b[0m世界 \x1b[1m日本語のテキストが長い\x1b[0m"))


@case("ansi_roundtrip", width=40)
def _(c):
    with c.capture() as cap:
        c.print(Panel("[bold red]Hello[/] [link=https://x.y]world[/link] :smiley:", title="[i]T"))
        c.print("[on #102030 underline]styled[/] [reverse dim]text[/]")
    captured = cap.get()
    show(c, Text.from_ansi(captured))


@case("ansi_roundtrip_256", width=40, color_system="256")
def _(c):
    with c.capture() as cap:
        c.print("[#ff8800]orange[/] [on #0000ff]blue[/] [color(100)]c100")
    show(c, Text.from_ansi(cap.get()))


@case("ansi_roundtrip_standard", width=40, color_system="standard")
def _(c):
    with c.capture() as cap:
        c.print("[#ff8800]orange[/] [on #0000ff]blue[/] [bright_red]br")
    show(c, Text.from_ansi(cap.get()))


if __name__ == "__main__":
    main()
