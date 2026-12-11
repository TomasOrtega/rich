"""Golden cases for rich.syntax (and the Pygments-compatible lexers/styles behind it)."""

import os

from harness import case, main
from pygments.lexers import get_lexer_by_name
from pygments.styles import get_all_styles
from rich.measure import Measurement
from rich.syntax import Syntax
from rich.text import Text

HERE = os.path.dirname(os.path.abspath(__file__))
SAMPLES = os.path.join(HERE, "..", "syntax_samples")
BENCH = os.path.join(HERE, "..", "..", "bench", "data")


def sample(name):
    with open(os.path.join(SAMPLES, name), encoding="utf-8") as f:
        return f.read()


# (case suffix, lexer alias, sample file)
LANGS = [
    ("python", "python", "sample.py"),
    ("python3", "python3", "sample.py"),
    ("py", "py", "sample.py"),
    ("pycon", "pycon", "sample_pycon.txt"),
    ("json", "json", "sample.json"),
    ("bash", "bash", "sample.sh"),
    ("toml", "toml", "sample.toml"),
    ("yaml", "yaml", "sample.yaml"),
    ("javascript", "javascript", "sample.js"),
    ("typescript", "typescript", "sample.ts"),
    ("c", "c", "sample.c"),
    ("cpp", "cpp", "sample.cpp"),
    ("rust", "rust", "sample.rs"),
    ("go", "go", "sample.go"),
    ("html", "html", "sample.html"),
    ("xml", "xml", "sample.xml"),
    ("css", "css", "sample.css"),
    ("sql", "sql", "sample.sql"),
    ("diff", "diff", "sample.diff"),
    ("ini", "ini", "sample.ini"),
    ("make", "make", "Makefile"),
    ("markdown", "markdown", "sample.md"),
    ("lean4", "lean4", "sample.lean"),
    ("text", "text", "sample.txt"),
]

for suffix, alias, fname in LANGS:

    def _lang(c, alias=alias, fname=fname):
        c.print(Syntax(sample(fname), alias))

    case(f"syntax_lang_{suffix}", width=80)(_lang)

    def _tokens(c, alias=alias, fname=fname):
        lexer = get_lexer_by_name(alias, stripnl=False, ensurenl=True)
        for t, v in lexer.get_tokens(sample(fname)):
            c.print(Text(f"{t!r} {v!r}"), soft_wrap=True)

    case(f"syntax_tokens_{suffix}", width=80)(_tokens)

# More languages, token streams only: (case suffix, lexer alias, file under syntax_samples/extra)
EXTRA = [
    ("php", "php", "sample.php"),
    ("lua", "lua", "sample.lua"),
    ("csharp", "csharp", "sample.cs"),
    ("swift", "swift", "sample.swift"),
    ("objective_c", "objective-c", "sample.m"),
    ("elixir", "elixir", "sample.ex"),
    ("scheme", "scheme", "sample.scm"),
    ("common_lisp", "common-lisp", "sample.lisp"),
    ("cuda", "cuda", "sample.cu"),
    ("arduino", "arduino", "sample.ino"),
    ("java", "java", "Sample.java"),
    ("kotlin", "kotlin", "sample.kt"),
    ("haskell", "haskell", "sample.hs"),
    ("perl", "perl", "sample.pl"),
    ("powershell", "powershell", "sample.ps1"),
    ("docker", "docker", "Dockerfile"),
    ("smarty", "smarty", "sample.tpl"),
]

for suffix, alias, fname in EXTRA:

    def _xtokens(c, alias=alias, fname=fname):
        lexer = get_lexer_by_name(alias, stripnl=False, ensurenl=True)
        for t, v in lexer.get_tokens(sample(os.path.join("extra", fname))):
            c.print(Text(f"{t!r} {v!r}"), soft_wrap=True)

    case(f"syntax_tokens_x_{suffix}", width=80)(_xtokens)


@case("syntax_lang_x_php", width=80)
def _(c):
    c.print(Syntax(sample(os.path.join("extra", "sample.php")), "php", line_numbers=True))


@case("syntax_lexer_options", width=80)
def _(c):
    def show(lexer, code):
        c.print(Text(lexer.name), soft_wrap=True)
        for t, v in lexer.get_tokens(code):
            c.print(Text(f"{t!r} {v!r}"), soft_wrap=True)

    php = "echo strlen('x'); $y = array_map(null, []);\n"
    show(get_lexer_by_name("php"), php)
    show(get_lexer_by_name("php", startinline=True), php)
    show(get_lexer_by_name("php", startinline=True, funcnamehighlighting=False), php)
    lua = "print(string.format('%d', 1), foo.bar, table.insert)\n"
    show(get_lexer_by_name("lua"), lua)
    show(get_lexer_by_name("lua", func_name_highlighting=False), lua)
    c_code = "size_t n; int32_t m; atomic_int a; ssize_t k; FILE *f;\n"
    show(get_lexer_by_name("c"), c_code)
    show(get_lexer_by_name("c", stdlibhighlighting=False, c99highlighting=False), c_code)
    show(get_lexer_by_name("c", c11highlighting=False, platformhighlighting=False), c_code)
    c.print(Syntax(php, get_lexer_by_name("php", startinline=True)))


SNIPPET = '''def fib(n: int) -> int:
    """Return the n-th Fibonacci number."""
    if n < 2:  # base case
        return n
    return fib(n - 1) + fib(n - 2)

print([fib(i) for i in range(10)], 'done', 0x1F, 3.5)
'''

for style in sorted(get_all_styles()) + ["ansi_dark", "ansi_light", "no-such-style"]:

    def _theme(c, style=style):
        c.print(Syntax(SNIPPET, "python", theme=style, line_numbers=True))

    case(f"syntax_theme_{style}", width=60)(_theme)


@case("syntax_bench_sample", width=100, height=40)
def _(c):
    with open(os.path.join(BENCH, "sample.py"), encoding="utf-8") as f:
        code = f.read()
    c.print(Syntax(code, "python", line_numbers=True, theme="monokai"))


@case("syntax_line_numbers", width=60)
def _(c):
    c.print(Syntax(SNIPPET, "python", line_numbers=True))
    c.print(Syntax(SNIPPET, "python", line_numbers=True, start_line=98))
    c.print(Syntax(SNIPPET, "python", line_numbers=True, highlight_lines={2, 4, 99}))
    c.print(Syntax(SNIPPET, "python", line_numbers=True, start_line=0, highlight_lines={0, 3}))


@case("syntax_line_range", width=60)
def _(c):
    for rng in [
        (2, 4),
        (None, 3),
        (5, None),
        (None, None),
        (3, 3),
        (10, 20),
        (0, 2),
        (2, 0),
        (7, 9),
    ]:
        c.print(f"range {rng}", markup=False)
        c.print(Syntax(SNIPPET, "python", line_range=rng))
        c.print(Syntax(SNIPPET, "python", line_range=rng, line_numbers=True, highlight_lines={3}))


@case("syntax_word_wrap", width=30)
def _(c):
    c.print(Syntax(SNIPPET, "python", word_wrap=True))
    c.print(Syntax(SNIPPET, "python", word_wrap=True, line_numbers=True))
    c.print(Syntax(SNIPPET, "python", word_wrap=False))
    c.print(Syntax(SNIPPET, "python", word_wrap=False, line_numbers=True))


@case("syntax_word_wrap_narrow", width=16)
def _(c):
    c.print(Syntax(SNIPPET, "python", word_wrap=True, line_numbers=True, theme="ansi_dark"))
    c.print(Syntax(SNIPPET, "python", word_wrap=True, line_numbers=True, line_range=(2, 3)))
    c.print(Syntax(SNIPPET, "python", word_wrap=False, line_numbers=True, theme="default"))


@case("syntax_code_width", width=60)
def _(c):
    c.print(Syntax(SNIPPET, "python", code_width=20))
    c.print(Syntax(SNIPPET, "python", code_width=20, line_numbers=True))
    c.print(Syntax(SNIPPET, "python", code_width=0))
    c.print(Syntax(SNIPPET, "python", code_width=80, word_wrap=True))


TABS = "def f():\n\tif x:\n\t\treturn 1\n\treturn\t2  # tab\tinside\n"


@case("syntax_tab_size", width=50)
def _(c):
    c.print(Syntax(TABS, "python"))
    c.print(Syntax(TABS, "python", tab_size=2))
    c.print(Syntax(TABS, "python", tab_size=8, line_numbers=True))
    c.print(Syntax(TABS, "python", tab_size=3, indent_guides=True))


@case("syntax_indent_guides", width=60)
def _(c):
    c.print(Syntax(SNIPPET, "python", indent_guides=True))
    c.print(Syntax(SNIPPET, "python", indent_guides=True, line_numbers=True))
    c.print(
        Syntax(sample("sample.yaml"), "yaml", indent_guides=True, tab_size=2, theme="ansi_light")
    )
    c.print(Syntax(SNIPPET, "python", indent_guides=True, word_wrap=True, theme="ansi_dark"))


@case("syntax_padding", width=50)
def _(c):
    c.print(Syntax(SNIPPET, "python", padding=1))
    c.print(Syntax(SNIPPET, "python", padding=(1, 2), line_numbers=True))
    c.print(Syntax(SNIPPET, "python", padding=(0, 1, 2, 3), theme="ansi_dark"))
    c.print(Syntax(SNIPPET, "python", padding=(1, 4), word_wrap=True, line_numbers=True))


@case("syntax_background", width=50)
def _(c):
    c.print(Syntax(SNIPPET, "python", background_color="#000033"))
    c.print(Syntax(SNIPPET, "python", background_color="red", line_numbers=True))
    c.print(Syntax(SNIPPET, "python", background_color="default", line_numbers=True))
    c.print(
        Syntax(SNIPPET, "python", background_color="#102030", theme="ansi_light", line_numbers=True)
    )
    c.print(
        Syntax(SNIPPET, "python", background_color="default", theme="ansi_dark", word_wrap=True)
    )


DEDENT = "    def f():\n        return 1\n\n    \n    x = 2\n"


@case("syntax_dedent", width=40)
def _(c):
    c.print(Syntax(DEDENT, "python"))
    c.print(Syntax(DEDENT, "python", dedent=True))
    c.print(Syntax(DEDENT, "python", dedent=True, line_numbers=True))
    c.print(Syntax("\tdef g():\n\t    pass\n", "python", dedent=True))


@case("syntax_edges", width=40)
def _(c):
    c.print(Syntax("", "python"))
    c.print(Syntax("", "python", line_numbers=True))
    c.print(Syntax("x = 1", "python"))
    c.print(Syntax("x = 1", "python", line_numbers=True))
    c.print(Syntax("x = 1\n\n\n", "python", line_numbers=True))
    c.print(Syntax("\n\nx = 1\n\n", "python"))
    c.print(Syntax("x = 1\r\ny = 2\rz = 3\n", "python"))
    c.print(
        Syntax("s = '日本語のテキスト'  # wide 文字 characters here\n", "python", line_numbers=True)
    )
    c.print(
        Syntax(
            "s = '日本語のテキスト'  # wide 文字 characters\n",
            "python",
            word_wrap=True,
            line_numbers=True,
        )
    )
    c.print(Syntax("x = 1\n", "no-such-lexer"))
    c.print(Syntax("x = 1\n", ""))


@case("syntax_stylize_range", width=60)
def _(c):
    s = Syntax(SNIPPET, "python")
    s.stylize_range("bold red", (1, 4), (1, 7))
    s.stylize_range("on blue", (2, 0), (3, 10), style_before=True)
    s.stylize_range("underline", (5, 2), (5, 100))
    s.stylize_range("reverse", (99, 0), (100, 1))
    s.stylize_range("italic", (7, 0), (8, 0))
    c.print(s)
    t = Syntax(SNIPPET, "python", line_numbers=True, line_range=(2, 5))
    t.stylize_range("bold magenta", (3, 4), (4, 8))
    t.stylize_range("strike", (0, 0), (1, 3))
    c.print(t)


@case("syntax_measure", width=80)
def _(c):
    for s in [
        Syntax(SNIPPET, "python"),
        Syntax(SNIPPET, "python", line_numbers=True),
        Syntax(SNIPPET, "python", code_width=30),
        Syntax(SNIPPET, "python", padding=(1, 3)),
        Syntax(SNIPPET, "python", code_width=30, line_numbers=True, padding=2),
        Syntax("", "python"),
        Syntax("日本語\n", "python", line_numbers=True, start_line=99),
    ]:
        m = Measurement.get(c, c.options, s)
        c.print(f"{m.minimum} {m.maximum}")
    c.print(Syntax(SNIPPET, "python", line_numbers=True), width=40)


@case("syntax_highlight_method", width=60)
def _(c):
    s = Syntax(SNIPPET, "python", theme="ansi_dark")
    text = s.highlight("x = [1, 2]\nprint(x)\n")
    c.print(text)
    c.print(repr(text.plain), markup=False)
    c.print(s.highlight(SNIPPET, line_range=(2, 3)))


@case("syntax_lexer_object", width=60)
def _(c):
    c.print(Syntax("\n\nx = 1\n\n", get_lexer_by_name("python")))
    c.print(Syntax("\n\nx = 1\n\n", get_lexer_by_name("python", stripnl=False)))
    c.print(Syntax("[1, 2]", get_lexer_by_name("json"), line_numbers=True))


@case("syntax_color_256", width=60, color_system="256")
def _(c):
    c.print(Syntax(SNIPPET, "python", line_numbers=True, highlight_lines={2}))
    c.print(Syntax(SNIPPET, "python", line_numbers=True, theme="ansi_dark"))


@case("syntax_color_standard", width=60, color_system="standard")
def _(c):
    c.print(Syntax(SNIPPET, "python", line_numbers=True, highlight_lines={2}))
    c.print(Syntax(SNIPPET, "python", theme="solarized-light"))


@case("syntax_no_color", width=60, color_system=None)
def _(c):
    c.print(Syntax(SNIPPET, "python", line_numbers=True, highlight_lines={2}, word_wrap=True))


@case("syntax_legacy_windows", width=60, legacy_windows=True)
def _(c):
    c.print(Syntax(SNIPPET, "python", line_numbers=True, highlight_lines={1, 3}))


@case("syntax_from_path", width=70)
def _(c):
    for name in [
        "sample.rs",
        "sample.go",
        "sample.yaml",
        "sample.json",
        "Makefile",
        "sample.c",
        "sample.html",
        "sample.xml",
        "sample.css",
        "sample.sql",
        "sample.diff",
        "sample.ini",
        "sample.md",
        "sample.lean",
        "sample.ts",
        "sample.js",
        "sample.toml",
        "sample.sh",
    ]:
        s = Syntax.from_path(os.path.join(SAMPLES, name), line_numbers=True, line_range=(1, 4))
        c.print(f"{name}:", markup=False)
        c.print(s)
    c.print(Syntax.from_path(os.path.join(SAMPLES, "sample.py"), lexer="text", line_range=(1, 2)))


GUESSES = [
    ("x.py", "import os\n"),
    ("x.py", None),
    ("x.json", "{}"),
    ("x.js", "var x = 1;"),
    ("x.js", "{% block x %}{{ y }}"),
    ("page.html", "<!DOCTYPE html>\n<html></html>"),
    ("page.html", "<?php echo 1; ?>"),
    ("page.html", "<p>hi</p>"),
    ("data.xml", "<?xml version='1.0'?><a/>"),
    ("data.xml", "<a>b</a>"),
    ("style.css", "a { color: red; }"),
    ("q.sql", "SELECT 1;"),
    ("q.sql", "DECLARE @x INT"),
    ("q.sql", "select {{ ref('a') }}"),
    ("x.h", "#include <stdio.h>\n"),
    ("x.h", "@interface Foo\n@end\n"),
    ("Makefile", "all:\n"),
    ("x.mk", "A = $(B)\n"),
    ("x.lean", "import Mathlib\n"),
    ("x.lean", "import data.nat\n"),
    ("x.lean", "def x := 1\n"),
    ("x.rb", "puts 1"),
    ("x.unknownext", "hello"),
    (".bashrc", "alias x=y"),
    ("x.txt", "text"),
    ("dir.d/file", "x"),
    ("x.cpp", "using namespace std;"),
    ("x.yml", "a: 1"),
    ("x.PY", "x = 1"),
    ("x.tsx", "let x = 1"),
    ("x.sh", "#!/bin/bash\n"),
    ("x.ini", "[a]\nb=c\n"),
    ("x.diff", "diff x"),
]


@case("syntax_guess_lexer", width=80)
def _(c):
    for path, code in GUESSES:
        c.print(f"{path} -> {Syntax.guess_lexer(path, code)}", markup=False)


if __name__ == "__main__":
    main()
