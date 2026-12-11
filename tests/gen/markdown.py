"""Golden cases for rich.markdown.

Most cases are `console.print(Markdown(source, **kwargs))` and are listed in MD_CASES as
(name, console kwargs, markdown source, Markdown kwargs); tests/Parity/Markdown.lean mirrors
the same table (same names, sources and options).
"""

import os

from harness import case, main
from rich.markdown import Markdown
from rich.panel import Panel

HERE = os.path.dirname(os.path.abspath(__file__))
BENCH = os.path.join(HERE, "..", "..", "bench", "data")


def bench_sample():
    with open(os.path.join(BENCH, "sample.md"), encoding="utf-8") as f:
        return f.read()


LONG = (
    "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor "
    "incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud."
)

INLINE_CODE = (
    "Use `print('hi')` and `x = 1 + 2` inline, plus `def f(): pass`.\n\n"
    "# Heading `import os`\n\n"
    "| Code | Note |\n|---|---|\n| `len(x)` | builtin |\n\n"
    "- item with `[1, 2]`\n\n"
    "[link `code`](http://x.com)\n\n"
    "```python\nfence = 'not inline'\n```\n"
)

MIXED = (
    "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n"
    "- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n"
    "```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n"
)

# (name, console kwargs, source, Markdown kwargs)
MD_CASES = [
    ("markdown_empty", {}, "", {}),
    ("markdown_whitespace", {}, "   \n\n  \n", {}),
    ("markdown_paragraph", {}, "Hello, **World**!\n", {}),
    (
        "markdown_paragraphs",
        {},
        "First paragraph.\n\nSecond paragraph.\n\n\n\nThird after blank lines.\n",
        {},
    ),
    (
        "markdown_breaks",
        {"width": 40},
        "Line one\nline two (soft)  \nhard break\\\nanother line\n\nSecond paragraph.\n",
        {},
    ),
    ("markdown_long_wrap", {"width": 30}, LONG + "\n\n*" + LONG + "*\n", {}),
    (
        "markdown_headings",
        {},
        "# H1\n\n## H2\n\n### H3\n\n#### H4\n\n##### H5\n\n###### H6\n\nSetext 1\n========\n\n"
        "Setext 2\n--------\n\n# Closed heading ##\n",
        {},
    ),
    (
        "markdown_headings_narrow",
        {"width": 12},
        "# A long heading level one\n\n## A long heading level two\n",
        {},
    ),
    (
        "markdown_headings_inline",
        {},
        "# Title with *em* and `code`\n\n## [Link](http://example.com) heading\n\n### **Bold** ~~gone~~\n",
        {},
    ),
    ("markdown_heading_empty", {}, "#\n\ntext\n\n##   \n\nmore\n", {}),
    ("markdown_heading_then_list", {}, "# Head\n- a\n- b\n## Next\n1. x\n", {}),
    (
        "markdown_inline",
        {},
        "*em* _em_ **strong** __strong__ ***both*** ~~strike~~ `code` ``co`de``\n\n"
        "**bold *nested em* bold** and ~~strike **bold**~~ and *em `code` em*\n",
        {},
    ),
    (
        "markdown_inline_narrow",
        {"width": 16},
        "Some **bold text that wraps** and *emphasis that also wraps* plus `inline code`.\n",
        {},
    ),
    (
        "markdown_links",
        {},
        'Visit [Example](https://example.com "Title") or <https://auto.link/path> or '
        "[**bold link**](http://b.com). Empty [](http://x) and [y](). Mail <foo@bar.com>.\n",
        {},
    ),
    (
        "markdown_links_no_hyperlinks",
        {},
        'Visit [Example](https://example.com "Title") or <https://auto.link/path> or '
        "[**bold link**](http://b.com). Empty [](http://x) and [y](). Mail <foo@bar.com>.\n",
        {"hyperlinks": False},
    ),
    ("markdown_links_reference", {}, 'See [ref link][r] and [r].\n\n[r]: http://ref.com "T"\n', {}),
    (
        "markdown_links_reference_no_hyperlinks",
        {},
        'See [ref link][r] and [r].\n\n[r]: http://ref.com "T"\n',
        {"hyperlinks": False},
    ),
    (
        "markdown_images",
        {},
        "![Alt text](https://example.com/image.png)\n\n"
        "Text before ![](https://example.com/path/to/pic.jpg/) after\n\n"
        "[![logo](logo.png)](https://example.com)\n\n![no src]()\n\n![](/)\n\n"
        "# Heading ![icon](icon.svg)\n",
        {},
    ),
    (
        "markdown_images_no_hyperlinks",
        {},
        "![Alt text](https://example.com/image.png)\n\n"
        "Text before ![](https://example.com/path/to/pic.jpg/) after\n\n"
        "[![logo](logo.png)](https://example.com)\n\n![no src]()\n\n![](/)\n\n"
        "# Heading ![icon](icon.svg)\n",
        {"hyperlinks": False},
    ),
    ("markdown_image_after_paragraph", {}, "para one\n\nHello ![alt *x*](img.png) world\n", {}),
    ("markdown_image_in_list", {}, "- item ![pic](a/b/c.png)\n- two\n", {}),
    ("markdown_code_python", {}, "```python\ndef f(x):\n    return x + 1  # comment\n```\n", {}),
    ("markdown_code_nolang", {}, "```\nplain code\n  indented\n```\n", {}),
    ("markdown_code_indented", {}, "Para\n\n    indented code\n    more\n\nAfter\n", {}),
    (
        "markdown_code_info",
        {},
        "```python extra words\nprint('hi')\n```\n\n``` python\nprint('space before')\n```\n\n"
        "```nosuchlang\nx = 1\n```\n\n~~~rust\nfn main() {}\n~~~\n",
        {},
    ),
    ("markdown_code_empty", {}, "```python\n```\n\ntext\n\n```\n\n\n```\n", {}),
    ("markdown_code_tabs", {}, "```\na\tb\n\tindented\n```\n\nText\twith tab.\n", {}),
    (
        "markdown_code_wrap",
        {"width": 30},
        "```python\nresult = some_function(argument_one, argument_two, argument_three)\n```\n",
        {},
    ),
    (
        "markdown_code_theme_ansi",
        {},
        "```python\nimport os\nprint(os.getcwd())\n```\n",
        {"code_theme": "ansi_dark"},
    ),
    (
        "markdown_code_theme_friendly",
        {},
        "```python\nimport os\nprint(os.getcwd())\n```\n",
        {"code_theme": "friendly"},
    ),
    (
        "markdown_blockquote",
        {},
        "> Quote line one\n> continues here\n>\n> second para with **bold**\n",
        {},
    ),
    ("markdown_blockquote_nested", {}, "> outer\n>> inner\n>>> innermost\n\nafter\n", {}),
    (
        "markdown_blockquote_list",
        {},
        "> - item one\n> - item two\n>\n> 1. first\n> 2. second\n",
        {},
    ),
    ("markdown_blockquote_code", {}, "> ```python\n> x = 1\n> ```\n> text\n", {}),
    (
        "markdown_blockquote_narrow",
        {"width": 12},
        "> A quote that has to wrap over several lines\n",
        {},
    ),
    ("markdown_hr", {}, "Above\n\n---\n\nBetween\n\n***\n___\n\nBelow\n", {}),
    ("markdown_hr_first", {"width": 20}, "---\n\ntext\n\n- - -\n", {}),
    ("markdown_bullets", {}, "- one\n- two\n- three\n\n* star\n+ plus\n", {}),
    (
        "markdown_bullets_nested",
        {},
        "- level 1\n  - level 2\n    - level 3\n  - back 2\n- back 1\n",
        {},
    ),
    ("markdown_bullets_loose", {}, "- para one\n\n  continued para\n- item two\n", {}),
    (
        "markdown_bullets_wrap",
        {"width": 24},
        "- a bullet item that is long enough to wrap\n  - nested item that also wraps around\n",
        {},
    ),
    ("markdown_list_empty_item", {}, "- \n- b\n", {}),
    ("markdown_list_after_para", {}, "Paragraph\n- a\n- b\n\nNext\n", {}),
    ("markdown_numbered", {}, "1. one\n2. two\n3. three\n", {}),
    (
        "markdown_numbered_start",
        {},
        "3. three\n4. four\n\ntext\n\n0. zero\n1. one\n\ntext\n\n7. a\n8. b\n9. c\n\ntext\n\n"
        "98) x\n99) y\n",
        {},
    ),
    ("markdown_numbered_many", {}, "".join(f"{i}. item {i}\n" for i in range(1, 13)), {}),
    (
        "markdown_numbered_nested",
        {},
        "1. first\n   - bullet\n   - bullet\n2. second\n   1. sub one\n   2. sub two\n",
        {},
    ),
    (
        "markdown_numbered_wrap",
        {"width": 20},
        "1. a numbered item that wraps over lines\n2. short\n",
        {},
    ),
    (
        "markdown_list_code",
        {},
        "- item\n\n  ```python\n  x = 1\n  ```\n- other\n\n1. step\n\n       indented code\n",
        {},
    ),
    ("markdown_list_hr", {}, "- a\n\n  ***\n- b\n", {}),
    ("markdown_list_breaks", {}, "- one  \n  two\n- three\n  four\n", {}),
    ("markdown_table", {}, "| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n", {}),
    (
        "markdown_table_align",
        {},
        "| Left | Center | Right | None |\n|:-----|:------:|------:|------|\n| l | c | r | n |\n"
        "| longer left | mid | 1.0 | x |\n",
        {},
    ),
    (
        "markdown_table_inline",
        {},
        "| Name | Desc |\n|---|---|\n| **bold** | *em* and `code` |\n| [link](http://x.com) | ~~s~~ |\n"
        "| | empty first |\n",
        {},
    ),
    (
        "markdown_table_inline_no_hyperlinks",
        {},
        "| Name | Desc |\n|---|---|\n| **bold** | *em* and `code` |\n| [link](http://x.com) | ~~s~~ |\n",
        {"hyperlinks": False},
    ),
    (
        "markdown_table_narrow",
        {"width": 20},
        "| Column one | Column two | Three |\n|---|:---:|--:|\n| some long text | more text | 123 |\n",
        {},
    ),
    ("markdown_table_header_only", {}, "| A | B |\n|---|---|\n", {}),
    ("markdown_table_ragged", {}, "| A | B | C |\n|---|---|---|\n| 1 |\n| 1 | 2 | 3 | 4 |\n", {}),
    ("markdown_table_image", {}, "| A |\n|---|\n| ![i](x.png) |\n", {}),
    ("markdown_table_in_quote", {}, "> | a | b |\n> |---|---|\n> | 1 | 2 |\n", {}),
    (
        "markdown_kbd",
        {},
        "Press <kbd>Ctrl</kbd>+<kbd>C</kbd> to copy. <span>ignored</span> html <b>bold?</b>.\n",
        {},
    ),
    ("markdown_html_block", {}, "Para\n\n<div>\nblock html\n</div>\n\nAfter\n", {}),
    ("markdown_html_first", {}, "<!-- comment -->\n\ntext\n", {}),
    (
        "markdown_entities",
        {},
        "&amp; &lt;tag&gt; &copy; &#169; &#x1F600; \\*not em\\* \\# not heading &nbsp;x\n",
        {},
    ),
    (
        "markdown_unicode",
        {"width": 40},
        "# 你好世界\n\nこんにちは、世界！ This is a mix of 中文 and English text that should wrap "
        "nicely at narrow widths.\n\n- 🎉 Party\n- 🐍 Python\n- 👍🏽 Thumbs\n\n"
        "> Emoji quote 😀 with wide chars 漢字漢字漢字漢字漢字漢字漢字漢字\n\n"
        "| 名前 | 値 |\n|---|---|\n| ✓ | 日本 |\n",
        {},
    ),
    ("markdown_emoji_codes", {}, ":smile: is not replaced :+1: [bold]markup[/bold] stays\n", {}),
    ("markdown_justify_left", {"width": 40}, LONG + "\n", {"justify": "left"}),
    ("markdown_justify_center", {"width": 40}, LONG + "\n\n# Heading\n", {"justify": "center"}),
    ("markdown_justify_right", {"width": 40}, LONG + "\n\n- item\n", {"justify": "right"}),
    ("markdown_justify_full", {"width": 40}, LONG + "\n\n> " + LONG + "\n", {"justify": "full"}),
    ("markdown_justify_default", {"width": 40}, LONG + "\n", {"justify": "default"}),
    ("markdown_style", {}, MIXED, {"style": "on #202020"}),
    ("markdown_style_italic", {"width": 50}, MIXED, {"style": "italic red"}),
    ("markdown_style_theme_name", {}, "Hello *there*\n\n- a\n", {"style": "markdown.code"}),
    ("markdown_inline_code_lexer", {}, INLINE_CODE, {"inline_code_lexer": "python"}),
    (
        "markdown_inline_code_lexer_no_hyperlinks",
        {},
        INLINE_CODE,
        {"inline_code_lexer": "python", "hyperlinks": False},
    ),
    (
        "markdown_inline_code_theme",
        {},
        INLINE_CODE,
        {"inline_code_lexer": "python", "inline_code_theme": "friendly"},
    ),
    (
        "markdown_inline_code_theme_ansi",
        {},
        INLINE_CODE,
        {"inline_code_lexer": "python", "inline_code_theme": "ansi_light"},
    ),
    (
        "markdown_inline_code_code_theme",
        {},
        INLINE_CODE,
        {"inline_code_lexer": "python", "code_theme": "vim"},
    ),
    (
        "markdown_inline_code_unknown_lexer",
        {},
        "Inline `x = 1` here.\n",
        {"inline_code_lexer": "nosuchlexer"},
    ),
    ("markdown_mixed", {}, MIXED, {}),
    ("markdown_mixed_w20", {"width": 20}, MIXED, {}),
    ("markdown_mixed_w5", {"width": 5}, MIXED, {}),
    ("markdown_mixed_w3", {"width": 3}, MIXED, {}),
    ("markdown_mixed_w1", {"width": 1}, MIXED, {}),
    ("markdown_mixed_256", {"color_system": "256"}, MIXED, {}),
    ("markdown_mixed_standard", {"color_system": "standard"}, MIXED, {}),
    ("markdown_mixed_nocolor", {"color_system": None}, MIXED, {}),
    (
        "markdown_nested_deep",
        {},
        "> 1. item\n>    ```\n>    code\n>    ```\n>    > nested quote\n>    - bullet\n>      - deeper\n",
        {},
    ),
    ("markdown_strikethrough_single", {}, "~one~ ~~two~~ ~~~three~~~\n", {}),
    (
        "markdown_kbd_unclosed",
        {},
        "a <kbd>b c\n\nnext\n\n> q <kbd>x\n\n- i <kbd>y\n- j\n\nafter\n",
        {},
    ),
    ("markdown_kbd_in_link", {}, "[<kbd>K</kbd> key](http://k.com)\n", {"hyperlinks": False}),
    ("markdown_setext_multiline", {}, "first line  \nsecond line\nthird\n===\n", {}),
    (
        "markdown_style_link",
        {},
        "Text with ![pic](p.png) and [a](http://a.com).\n",
        {"style": "link https://example.com"},
    ),
    ("markdown_link_image_text", {}, "[![a](b.png) text](http://x)\n", {"hyperlinks": False}),
    ("markdown_link_image_text_hyperlinks", {}, "[![a](b.png) text](http://x)\n", {}),
    ("markdown_numbered_big", {"width": 30}, "123456789. big\n123456790. next\n", {}),
    (
        "markdown_list_complex",
        {"width": 50},
        "1. Para one\n\n   Para two\n\n   | a | b |\n   |---|---|\n   | 1 | 2 |\n\n   > quote\n\n"
        "   <div>html</div>\n2. Last\n",
        {},
    ),
    (
        "markdown_table_escaped_pipe",
        {},
        "| a \\| b | `c \\| d` |\n|---|---|\n| <kbd>x</kbd> | y |\n",
        {},
    ),
    ("markdown_refs_only", {}, "[r]: http://x\n", {}),
    ("markdown_crlf", {}, "# Head\r\n\r\npara\r\nline\r\n\r\n- a\r\n- b\r\n", {}),
    ("markdown_control_chars", {}, "bell\x07 and esc\x1b[31m red and back\x08space\n", {}),
    (
        "markdown_zwj",
        {"width": 30},
        "Family 👨‍👩‍👧 flag 🇬🇧 skin 👍🏽 keycap 1️⃣ end\n\n- 👨‍👩‍👧 item\n",
        {},
    ),
    ("markdown_code_wide", {"width": 20}, "```\n漢字漢字漢字漢字漢字漢字漢字\n```\n", {}),
    ("markdown_code_theme_unknown", {}, "```python\nx = 1\n```\n", {"code_theme": "nosuchtheme"}),
    (
        "markdown_deep_nesting",
        {"width": 60},
        "".join("  " * i + f"- level {i}\n" for i in range(12)) + "\n" + ">" * 25 + " deep quote\n",
        {},
    ),
    ("markdown_hr_after_para", {}, "text\n***\nmore\n", {}),
    ("markdown_heading_hardbreak_list", {}, "- a\\\n  b\n\n# h\n", {}),
]


def _md_case(name, console_kwargs, source, md_kwargs):
    @case(name, **console_kwargs)
    def _(console):
        console.print(Markdown(source, **md_kwargs))


for _args in MD_CASES:
    _md_case(*_args)


@case("markdown_sample", width=100)
def _(console):
    console.print(Markdown(bench_sample()))


@case("markdown_sample_w60", width=60)
def _(console):
    console.print(Markdown(bench_sample()))


@case("markdown_sample_w24", width=24)
def _(console):
    console.print(Markdown(bench_sample(), hyperlinks=False, inline_code_lexer="python"))


@case("markdown_in_panel", width=50)
def _(console):
    console.print(Panel(Markdown(MIXED), title="Markdown"))


@case("markdown_panel_fit", width=50)
def _(console):
    console.print(Panel.fit(Markdown("# Hi\n\ntext *em*\n")))


@case("markdown_print_justify", width=30)
def _(console):
    console.print(Markdown("![img](a/b.png)\n\ntext\n"), justify="right")


@case("markdown_print_style", width=40)
def _(console):
    console.print(Markdown("Some *text*\n\n> quote\n"), style="on blue")


if __name__ == "__main__":
    main()
