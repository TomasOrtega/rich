import tests.Harness
import Rich.Markdown
import Rich.Panel

/-! Parity cases for `Rich.Markdown` (golden files from `tests/gen/markdown.py`).

`mdCases` mirrors `MD_CASES` in the Python generator (same names, sources and options). -/

namespace Tests.Parity.Markdown
open Rich

def benchSample : IO String := IO.FS.readFile "bench/data/sample.md"

def mixed : String :=
  "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n"

def mdCases : Array Case := #[
  { name := "markdown_empty", run := fun c =>
      c.print (Markdown.new "") },
  { name := "markdown_whitespace", run := fun c =>
      c.print (Markdown.new "   \n\n  \n") },
  { name := "markdown_paragraph", run := fun c =>
      c.print (Markdown.new "Hello, **World**!\n") },
  { name := "markdown_paragraphs", run := fun c =>
      c.print (Markdown.new "First paragraph.\n\nSecond paragraph.\n\n\n\nThird after blank lines.\n") },
  { name := "markdown_breaks", width := 40, run := fun c =>
      c.print (Markdown.new "Line one\nline two (soft)  \nhard break\\\nanother line\n\nSecond paragraph.\n") },
  { name := "markdown_long_wrap", width := 30, run := fun c =>
      c.print (Markdown.new "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n\n*Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.*\n") },
  { name := "markdown_headings", run := fun c =>
      c.print (Markdown.new "# H1\n\n## H2\n\n### H3\n\n#### H4\n\n##### H5\n\n###### H6\n\nSetext 1\n========\n\nSetext 2\n--------\n\n# Closed heading ##\n") },
  { name := "markdown_headings_narrow", width := 12, run := fun c =>
      c.print (Markdown.new "# A long heading level one\n\n## A long heading level two\n") },
  { name := "markdown_headings_inline", run := fun c =>
      c.print (Markdown.new "# Title with *em* and `code`\n\n## [Link](http://example.com) heading\n\n### **Bold** ~~gone~~\n") },
  { name := "markdown_heading_empty", run := fun c =>
      c.print (Markdown.new "#\n\ntext\n\n##   \n\nmore\n") },
  { name := "markdown_heading_then_list", run := fun c =>
      c.print (Markdown.new "# Head\n- a\n- b\n## Next\n1. x\n") },
  { name := "markdown_inline", run := fun c =>
      c.print (Markdown.new "*em* _em_ **strong** __strong__ ***both*** ~~strike~~ `code` ``co`de``\n\n**bold *nested em* bold** and ~~strike **bold**~~ and *em `code` em*\n") },
  { name := "markdown_inline_narrow", width := 16, run := fun c =>
      c.print (Markdown.new "Some **bold text that wraps** and *emphasis that also wraps* plus `inline code`.\n") },
  { name := "markdown_links", run := fun c =>
      c.print (Markdown.new "Visit [Example](https://example.com \"Title\") or <https://auto.link/path> or [**bold link**](http://b.com). Empty [](http://x) and [y](). Mail <foo@bar.com>.\n") },
  { name := "markdown_links_no_hyperlinks", run := fun c =>
      c.print (Markdown.new "Visit [Example](https://example.com \"Title\") or <https://auto.link/path> or [**bold link**](http://b.com). Empty [](http://x) and [y](). Mail <foo@bar.com>.\n" (hyperlinks := false)) },
  { name := "markdown_links_reference", run := fun c =>
      c.print (Markdown.new "See [ref link][r] and [r].\n\n[r]: http://ref.com \"T\"\n") },
  { name := "markdown_links_reference_no_hyperlinks", run := fun c =>
      c.print (Markdown.new "See [ref link][r] and [r].\n\n[r]: http://ref.com \"T\"\n" (hyperlinks := false)) },
  { name := "markdown_images", run := fun c =>
      c.print (Markdown.new "![Alt text](https://example.com/image.png)\n\nText before ![](https://example.com/path/to/pic.jpg/) after\n\n[![logo](logo.png)](https://example.com)\n\n![no src]()\n\n![](/)\n\n# Heading ![icon](icon.svg)\n") },
  { name := "markdown_images_no_hyperlinks", run := fun c =>
      c.print (Markdown.new "![Alt text](https://example.com/image.png)\n\nText before ![](https://example.com/path/to/pic.jpg/) after\n\n[![logo](logo.png)](https://example.com)\n\n![no src]()\n\n![](/)\n\n# Heading ![icon](icon.svg)\n" (hyperlinks := false)) },
  { name := "markdown_image_after_paragraph", run := fun c =>
      c.print (Markdown.new "para one\n\nHello ![alt *x*](img.png) world\n") },
  { name := "markdown_image_in_list", run := fun c =>
      c.print (Markdown.new "- item ![pic](a/b/c.png)\n- two\n") },
  { name := "markdown_code_python", run := fun c =>
      c.print (Markdown.new "```python\ndef f(x):\n    return x + 1  # comment\n```\n") },
  { name := "markdown_code_nolang", run := fun c =>
      c.print (Markdown.new "```\nplain code\n  indented\n```\n") },
  { name := "markdown_code_indented", run := fun c =>
      c.print (Markdown.new "Para\n\n    indented code\n    more\n\nAfter\n") },
  { name := "markdown_code_info", run := fun c =>
      c.print (Markdown.new "```python extra words\nprint('hi')\n```\n\n``` python\nprint('space before')\n```\n\n```nosuchlang\nx = 1\n```\n\n~~~rust\nfn main() {}\n~~~\n") },
  { name := "markdown_code_empty", run := fun c =>
      c.print (Markdown.new "```python\n```\n\ntext\n\n```\n\n\n```\n") },
  { name := "markdown_code_tabs", run := fun c =>
      c.print (Markdown.new "```\na\tb\n\tindented\n```\n\nText\twith tab.\n") },
  { name := "markdown_code_wrap", width := 30, run := fun c =>
      c.print (Markdown.new "```python\nresult = some_function(argument_one, argument_two, argument_three)\n```\n") },
  { name := "markdown_code_theme_ansi", run := fun c =>
      c.print (Markdown.new "```python\nimport os\nprint(os.getcwd())\n```\n" (codeTheme := "ansi_dark")) },
  { name := "markdown_code_theme_friendly", run := fun c =>
      c.print (Markdown.new "```python\nimport os\nprint(os.getcwd())\n```\n" (codeTheme := "friendly")) },
  { name := "markdown_blockquote", run := fun c =>
      c.print (Markdown.new "> Quote line one\n> continues here\n>\n> second para with **bold**\n") },
  { name := "markdown_blockquote_nested", run := fun c =>
      c.print (Markdown.new "> outer\n>> inner\n>>> innermost\n\nafter\n") },
  { name := "markdown_blockquote_list", run := fun c =>
      c.print (Markdown.new "> - item one\n> - item two\n>\n> 1. first\n> 2. second\n") },
  { name := "markdown_blockquote_code", run := fun c =>
      c.print (Markdown.new "> ```python\n> x = 1\n> ```\n> text\n") },
  { name := "markdown_blockquote_narrow", width := 12, run := fun c =>
      c.print (Markdown.new "> A quote that has to wrap over several lines\n") },
  { name := "markdown_hr", run := fun c =>
      c.print (Markdown.new "Above\n\n---\n\nBetween\n\n***\n___\n\nBelow\n") },
  { name := "markdown_hr_first", width := 20, run := fun c =>
      c.print (Markdown.new "---\n\ntext\n\n- - -\n") },
  { name := "markdown_bullets", run := fun c =>
      c.print (Markdown.new "- one\n- two\n- three\n\n* star\n+ plus\n") },
  { name := "markdown_bullets_nested", run := fun c =>
      c.print (Markdown.new "- level 1\n  - level 2\n    - level 3\n  - back 2\n- back 1\n") },
  { name := "markdown_bullets_loose", run := fun c =>
      c.print (Markdown.new "- para one\n\n  continued para\n- item two\n") },
  { name := "markdown_bullets_wrap", width := 24, run := fun c =>
      c.print (Markdown.new "- a bullet item that is long enough to wrap\n  - nested item that also wraps around\n") },
  { name := "markdown_list_empty_item", run := fun c =>
      c.print (Markdown.new "- \n- b\n") },
  { name := "markdown_list_after_para", run := fun c =>
      c.print (Markdown.new "Paragraph\n- a\n- b\n\nNext\n") },
  { name := "markdown_numbered", run := fun c =>
      c.print (Markdown.new "1. one\n2. two\n3. three\n") },
  { name := "markdown_numbered_start", run := fun c =>
      c.print (Markdown.new "3. three\n4. four\n\ntext\n\n0. zero\n1. one\n\ntext\n\n7. a\n8. b\n9. c\n\ntext\n\n98) x\n99) y\n") },
  { name := "markdown_numbered_many", run := fun c =>
      c.print (Markdown.new "1. item 1\n2. item 2\n3. item 3\n4. item 4\n5. item 5\n6. item 6\n7. item 7\n8. item 8\n9. item 9\n10. item 10\n11. item 11\n12. item 12\n") },
  { name := "markdown_numbered_nested", run := fun c =>
      c.print (Markdown.new "1. first\n   - bullet\n   - bullet\n2. second\n   1. sub one\n   2. sub two\n") },
  { name := "markdown_numbered_wrap", width := 20, run := fun c =>
      c.print (Markdown.new "1. a numbered item that wraps over lines\n2. short\n") },
  { name := "markdown_list_code", run := fun c =>
      c.print (Markdown.new "- item\n\n  ```python\n  x = 1\n  ```\n- other\n\n1. step\n\n       indented code\n") },
  { name := "markdown_list_hr", run := fun c =>
      c.print (Markdown.new "- a\n\n  ***\n- b\n") },
  { name := "markdown_list_breaks", run := fun c =>
      c.print (Markdown.new "- one  \n  two\n- three\n  four\n") },
  { name := "markdown_table", run := fun c =>
      c.print (Markdown.new "| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |\n") },
  { name := "markdown_table_align", run := fun c =>
      c.print (Markdown.new "| Left | Center | Right | None |\n|:-----|:------:|------:|------|\n| l | c | r | n |\n| longer left | mid | 1.0 | x |\n") },
  { name := "markdown_table_inline", run := fun c =>
      c.print (Markdown.new "| Name | Desc |\n|---|---|\n| **bold** | *em* and `code` |\n| [link](http://x.com) | ~~s~~ |\n| | empty first |\n") },
  { name := "markdown_table_inline_no_hyperlinks", run := fun c =>
      c.print (Markdown.new "| Name | Desc |\n|---|---|\n| **bold** | *em* and `code` |\n| [link](http://x.com) | ~~s~~ |\n" (hyperlinks := false)) },
  { name := "markdown_table_narrow", width := 20, run := fun c =>
      c.print (Markdown.new "| Column one | Column two | Three |\n|---|:---:|--:|\n| some long text | more text | 123 |\n") },
  { name := "markdown_table_header_only", run := fun c =>
      c.print (Markdown.new "| A | B |\n|---|---|\n") },
  { name := "markdown_table_ragged", run := fun c =>
      c.print (Markdown.new "| A | B | C |\n|---|---|---|\n| 1 |\n| 1 | 2 | 3 | 4 |\n") },
  { name := "markdown_table_image", run := fun c =>
      c.print (Markdown.new "| A |\n|---|\n| ![i](x.png) |\n") },
  { name := "markdown_table_in_quote", run := fun c =>
      c.print (Markdown.new "> | a | b |\n> |---|---|\n> | 1 | 2 |\n") },
  { name := "markdown_kbd", run := fun c =>
      c.print (Markdown.new "Press <kbd>Ctrl</kbd>+<kbd>C</kbd> to copy. <span>ignored</span> html <b>bold?</b>.\n") },
  { name := "markdown_html_block", run := fun c =>
      c.print (Markdown.new "Para\n\n<div>\nblock html\n</div>\n\nAfter\n") },
  { name := "markdown_html_first", run := fun c =>
      c.print (Markdown.new "<!-- comment -->\n\ntext\n") },
  { name := "markdown_entities", run := fun c =>
      c.print (Markdown.new "&amp; &lt;tag&gt; &copy; &#169; &#x1F600; \\*not em\\* \\# not heading &nbsp;x\n") },
  { name := "markdown_unicode", width := 40, run := fun c =>
      c.print (Markdown.new "# 你好世界\n\nこんにちは、世界！ This is a mix of 中文 and English text that should wrap nicely at narrow widths.\n\n- 🎉 Party\n- 🐍 Python\n- 👍🏽 Thumbs\n\n> Emoji quote 😀 with wide chars 漢字漢字漢字漢字漢字漢字漢字漢字\n\n| 名前 | 値 |\n|---|---|\n| ✓ | 日本 |\n") },
  { name := "markdown_emoji_codes", run := fun c =>
      c.print (Markdown.new ":smile: is not replaced :+1: [bold]markup[/bold] stays\n") },
  { name := "markdown_justify_left", width := 40, run := fun c =>
      c.print (Markdown.new "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n" (justify := some .left)) },
  { name := "markdown_justify_center", width := 40, run := fun c =>
      c.print (Markdown.new "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n\n# Heading\n" (justify := some .center)) },
  { name := "markdown_justify_right", width := 40, run := fun c =>
      c.print (Markdown.new "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n\n- item\n" (justify := some .right)) },
  { name := "markdown_justify_full", width := 40, run := fun c =>
      c.print (Markdown.new "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n\n> Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n" (justify := some .full)) },
  { name := "markdown_justify_default", width := 40, run := fun c =>
      c.print (Markdown.new "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, quis nostrud.\n" (justify := some .default)) },
  { name := "markdown_style", run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n" (style := "on #202020")) },
  { name := "markdown_style_italic", width := 50, run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n" (style := "italic red")) },
  { name := "markdown_style_theme_name", run := fun c =>
      c.print (Markdown.new "Hello *there*\n\n- a\n" (style := "markdown.code")) },
  { name := "markdown_inline_code_lexer", run := fun c =>
      c.print (Markdown.new "Use `print('hi')` and `x = 1 + 2` inline, plus `def f(): pass`.\n\n# Heading `import os`\n\n| Code | Note |\n|---|---|\n| `len(x)` | builtin |\n\n- item with `[1, 2]`\n\n[link `code`](http://x.com)\n\n```python\nfence = 'not inline'\n```\n" (inlineCodeLexer := some "python")) },
  { name := "markdown_inline_code_lexer_no_hyperlinks", run := fun c =>
      c.print (Markdown.new "Use `print('hi')` and `x = 1 + 2` inline, plus `def f(): pass`.\n\n# Heading `import os`\n\n| Code | Note |\n|---|---|\n| `len(x)` | builtin |\n\n- item with `[1, 2]`\n\n[link `code`](http://x.com)\n\n```python\nfence = 'not inline'\n```\n" (inlineCodeLexer := some "python") (hyperlinks := false)) },
  { name := "markdown_inline_code_theme", run := fun c =>
      c.print (Markdown.new "Use `print('hi')` and `x = 1 + 2` inline, plus `def f(): pass`.\n\n# Heading `import os`\n\n| Code | Note |\n|---|---|\n| `len(x)` | builtin |\n\n- item with `[1, 2]`\n\n[link `code`](http://x.com)\n\n```python\nfence = 'not inline'\n```\n" (inlineCodeLexer := some "python") (inlineCodeTheme := some "friendly")) },
  { name := "markdown_inline_code_theme_ansi", run := fun c =>
      c.print (Markdown.new "Use `print('hi')` and `x = 1 + 2` inline, plus `def f(): pass`.\n\n# Heading `import os`\n\n| Code | Note |\n|---|---|\n| `len(x)` | builtin |\n\n- item with `[1, 2]`\n\n[link `code`](http://x.com)\n\n```python\nfence = 'not inline'\n```\n" (inlineCodeLexer := some "python") (inlineCodeTheme := some "ansi_light")) },
  { name := "markdown_inline_code_code_theme", run := fun c =>
      c.print (Markdown.new "Use `print('hi')` and `x = 1 + 2` inline, plus `def f(): pass`.\n\n# Heading `import os`\n\n| Code | Note |\n|---|---|\n| `len(x)` | builtin |\n\n- item with `[1, 2]`\n\n[link `code`](http://x.com)\n\n```python\nfence = 'not inline'\n```\n" (inlineCodeLexer := some "python") (codeTheme := "vim")) },
  { name := "markdown_inline_code_unknown_lexer", run := fun c =>
      c.print (Markdown.new "Inline `x = 1` here.\n" (inlineCodeLexer := some "nosuchlexer")) },
  { name := "markdown_mixed", run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_w20", width := 20, run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_w5", width := 5, run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_w3", width := 3, run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_w1", width := 1, run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_256", colorSystem := some "256", run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_standard", colorSystem := some "standard", run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_mixed_nocolor", colorSystem := none, run := fun c =>
      c.print (Markdown.new "# Title\n\nIntro *text* with **bold**.\n\n> Quote with `code`\n\n- one\n- two\n\n1. first\n2. second\n\n---\n\n| A | B |\n|:-|-:|\n| x | y |\n\n```python\nprint('hi')\n```\n\nEnd ![img](pic.png) here.\n") },
  { name := "markdown_nested_deep", run := fun c =>
      c.print (Markdown.new "> 1. item\n>    ```\n>    code\n>    ```\n>    > nested quote\n>    - bullet\n>      - deeper\n") },
  { name := "markdown_strikethrough_single", run := fun c =>
      c.print (Markdown.new "~one~ ~~two~~ ~~~three~~~\n") },
  { name := "markdown_kbd_unclosed", run := fun c =>
      c.print (Markdown.new "a <kbd>b c\n\nnext\n\n> q <kbd>x\n\n- i <kbd>y\n- j\n\nafter\n") },
  { name := "markdown_kbd_in_link", run := fun c =>
      c.print (Markdown.new "[<kbd>K</kbd> key](http://k.com)\n" (hyperlinks := false)) },
  { name := "markdown_setext_multiline", run := fun c =>
      c.print (Markdown.new "first line  \nsecond line\nthird\n===\n") },
  { name := "markdown_style_link", run := fun c =>
      c.print (Markdown.new "Text with ![pic](p.png) and [a](http://a.com).\n" (style := "link https://example.com")) },
  { name := "markdown_link_image_text", run := fun c =>
      c.print (Markdown.new "[![a](b.png) text](http://x)\n" (hyperlinks := false)) },
  { name := "markdown_link_image_text_hyperlinks", run := fun c =>
      c.print (Markdown.new "[![a](b.png) text](http://x)\n") },
  { name := "markdown_numbered_big", width := 30, run := fun c =>
      c.print (Markdown.new "123456789. big\n123456790. next\n") },
  { name := "markdown_list_complex", width := 50, run := fun c =>
      c.print (Markdown.new "1. Para one\n\n   Para two\n\n   | a | b |\n   |---|---|\n   | 1 | 2 |\n\n   > quote\n\n   <div>html</div>\n2. Last\n") },
  { name := "markdown_table_escaped_pipe", run := fun c =>
      c.print (Markdown.new "| a \\| b | `c \\| d` |\n|---|---|\n| <kbd>x</kbd> | y |\n") },
  { name := "markdown_refs_only", run := fun c =>
      c.print (Markdown.new "[r]: http://x\n") },
  { name := "markdown_crlf", run := fun c =>
      c.print (Markdown.new "# Head\x0d\n\x0d\npara\x0d\nline\x0d\n\x0d\n- a\x0d\n- b\x0d\n") },
  { name := "markdown_control_chars", run := fun c =>
      c.print (Markdown.new "bell\x07 and esc\x1b[31m red and back\x08space\n") },
  { name := "markdown_zwj", width := 30, run := fun c =>
      c.print (Markdown.new "Family 👨‍👩‍👧 flag 🇬🇧 skin 👍🏽 keycap 1️⃣ end\n\n- 👨‍👩‍👧 item\n") },
  { name := "markdown_code_wide", width := 20, run := fun c =>
      c.print (Markdown.new "```\n漢字漢字漢字漢字漢字漢字漢字\n```\n") },
  { name := "markdown_code_theme_unknown", run := fun c =>
      c.print (Markdown.new "```python\nx = 1\n```\n" (codeTheme := "nosuchtheme")) },
  { name := "markdown_deep_nesting", width := 60, run := fun c =>
      c.print (Markdown.new "- level 0\n  - level 1\n    - level 2\n      - level 3\n        - level 4\n          - level 5\n            - level 6\n              - level 7\n                - level 8\n                  - level 9\n                    - level 10\n                      - level 11\n\n>>>>>>>>>>>>>>>>>>>>>>>>> deep quote\n") },
  { name := "markdown_hr_after_para", run := fun c =>
      c.print (Markdown.new "text\n***\nmore\n") },
  { name := "markdown_heading_hardbreak_list", run := fun c =>
      c.print (Markdown.new "- a\\\n  b\n\n# h\n") }
]

def otherCases : Array Case := #[
  { name := "markdown_sample", width := 100, run := fun c => do
      c.print (Markdown.new (← benchSample)) },
  { name := "markdown_sample_w60", width := 60, run := fun c => do
      c.print (Markdown.new (← benchSample)) },
  { name := "markdown_sample_w24", width := 24, run := fun c => do
      c.print (Markdown.new (← benchSample) (hyperlinks := false) (inlineCodeLexer := some "python")) },
  { name := "markdown_in_panel", width := 50, run := fun c =>
      c.print (Panel.new (Markdown.new mixed) (title := some (.str "Markdown"))) },
  { name := "markdown_panel_fit", width := 50, run := fun c =>
      c.print (Panel.fit (Markdown.new "# Hi\n\ntext *em*\n")) },
  { name := "markdown_print_justify", width := 30, run := fun c =>
      c.print (Markdown.new "![img](a/b.png)\n\ntext\n") (justify := some .right) },
  { name := "markdown_print_style", width := 40, run := fun c =>
      c.print (Markdown.new "Some *text*\n\n> quote\n") (style := some "on blue") }]

def cases : Array Case := mdCases ++ otherCases

end Tests.Parity.Markdown
