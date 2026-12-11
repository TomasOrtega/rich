#!/usr/bin/env python3
"""Dump markdown-it-py's token streams for the `Rich.MarkdownIt` parity test.

Usage (from the repository root):

    uv run python -I tests/markdown/gen_cases.py
    # extra, larger random runs (not part of the default corpus):
    uv run python -I tests/markdown/gen_cases.py --fuzz N SEED OUT.jsonl

Then (after `nice lake build Rich.MarkdownIt`):

    LEAN_NUM_THREADS=1 nice lake env lean --run tests/markdown/MdTest.lean [CASES.jsonl] [PREFIX…]

Writes `tests/markdown/cases.jsonl`: one JSON object per line,
`{"name": ..., "src": ..., "tokens": [<token json>, ...]}` where each token is a compact JSON
object holding every field that differs from its default (see `tok`; attrs/meta as lists of
`[key, value]` pairs, children recursively), dumped with
`json.dumps(..., ensure_ascii=False, separators=(",", ":"))`. `Rich.MarkdownIt.Token.toJson`
renders the Lean tokens the same way, so `tests/markdown/MdTest.lean` compares every field of
every token (children included) by string equality.

Inputs:

* a hand-written corpus covering every block and inline construct (`HANDWRITTEN` below),
  unicode and tab cases;
* all CommonMark 0.31.2 spec examples, from `tests/markdown/data/spec.json`
  (https://spec.commonmark.org/0.31.2/spec.json);
* markdown-it-py's own test fixtures from `tests/markdown/data/fixtures/*.md`
  (https://github.com/executablebooks/markdown-it-py/tree/master/tests/test_port/fixtures;
  every fixture input is used, whatever options the fixture was written for);
* `bench/data/sample.md`;
* targeted Unicode cases (`unicode_cases`): every HTML entity name (in text, link destinations
  and titles), emphasis flanking around every Unicode P*/S* range boundary, whitespace-like
  characters in reference labels, `str.lower().upper()` label folding for every affected code
  point, and URL normalization (punycode, IPv6, ports, auth, percent-encoding);
* deterministic random documents: fragment soup (`fuzz_`), line-structured (`struct_`) and
  character-level (`char_`).

The parser configuration is the one `rich.markdown` uses:
`MarkdownIt().enable("strikethrough").enable("table")`.
"""

import json
import os
import random
import sys

from markdown_it import MarkdownIt

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, "..", ".."))
OUT = os.path.join(HERE, "cases.jsonl")

md = MarkdownIt().enable("strikethrough").enable("table")


def tok(t):
    """Compact token encoding: a JSON object with the fields that differ from the defaults.

    Keys (in this order): t=type, g=tag, n=nesting, a=attrs, m=map, l=level, ch=children,
    c=content, mk=markup, i=info, me=meta, b=block, h=hidden. `t` is always present; any other
    key is omitted when its value is the default (`""`, `0`, `[]`, `null`, `false`), so a
    missing key and the default value are the same thing on both sides of the comparison.
    """
    d = {"t": t.type}
    if t.tag:
        d["g"] = t.tag
    if t.nesting:
        d["n"] = t.nesting
    if t.attrs:
        d["a"] = [[k, v] for k, v in t.attrs.items()]
    if t.map is not None:
        d["m"] = t.map
    if t.level:
        d["l"] = t.level
    if t.children is not None:
        d["ch"] = [tok(c) for c in t.children]
    if t.content:
        d["c"] = t.content
    if t.markup:
        d["mk"] = t.markup
    if t.info:
        d["i"] = t.info
    if t.meta:
        d["me"] = [[k, str(v)] for k, v in t.meta.items()]
    if t.block:
        d["b"] = True
    if t.hidden:
        d["h"] = True
    return d


def dumps(x):
    return json.dumps(x, ensure_ascii=False, separators=(",", ":"))


HANDWRITTEN = [
    # paragraphs & breaks
    "",
    "hello",
    "hello\n",
    "hello\nworld",
    "hello  \nworld",
    "hello \nworld",
    "hello\\\nworld",
    "hello     \nworld",
    "   \n",
    "  ",
    "\n\n\n",
    "a\n\n\nb",
    "   leading spaces",
    "trailing spaces   ",
    "a\r\nb\rc\n",
    "nul\x00char",
    "\x00",
    # headings
    "# h1\n## h2\n### h3\n#### h4\n##### h5\n###### h6\n####### h7",
    "#5 bolt",
    "#hashtag",
    "# foo ###",
    "# foo ### b",
    "# foo#",
    "### ###",
    "#",
    "# ",
    "#\tfoo",
    "  # foo",
    "    # foo",
    "Foo\n===",
    "Foo\n---",
    "Foo\nbar\n===",
    "Foo\n= =",
    "  Foo\n  ---",
    "Foo\n    ---",
    "- Foo\n---",
    "> Foo\n---",
    "Foo\n---\nbar",
    "===",
    "Foo\n\n---",
    # hr
    "***\n---\n___",
    "* * *",
    "- - -",
    "_____________________________________",
    " ***",
    "    ***",
    "**",
    "--",
    "*-*",
    "a\n***",
    "- - - -    ",
    # code
    "    code\n    block",
    "    code\n\n    more",
    "\tcode",
    "  \tcode",
    "    a\n  b",
    "```\ncode\n```",
    "```python\nprint(1)\n```",
    "~~~\ncode\n~~~",
    "```\nunclosed",
    "````\n```\n````",
    "~~~ ~~~\nx\n~~~",
    "``` a`b\n```",
    "~~~ a`b\nc\n~~~",
    "```\n  indented\n```",
    "  ```\n  a\n b\nc\n  ```",
    "```  info  string  \nx\n```",
    "```\n```",
    "```",
    "- ```\n  a\n- b",
    "> ```\n> code\n\nafter",
    "```\nx\n   ```   \ny",
    "```\nx\n    ```\n```",
    "``\nfoo\n``",
    # blockquotes
    "> quote",
    "> a\n> b",
    "> a\nlazy",
    "> a\n\n> b",
    ">a",
    ">\ta",
    ">  \ta",
    "> > nested",
    "> - list\n> - items",
    "> # heading\n> para",
    ">\n> a\n>",
    "> a\n---",
    "> a\n    b",
    "- > a\n  > b\n- c",
    "1. > a\n   b",
    "   > a",
    "    > a",
    "> ```\n> a\n```",
    # lists
    "- a\n- b\n- c",
    "* a\n* b",
    "+ a\n+ b",
    "- a\n+ b",
    "1. a\n2. b",
    "1) a\n2) b",
    "3. a\n4. b",
    "0. zero",
    "123456789. nine digits",
    "1234567890. ten digits",
    "- a\n\n- b",
    "- a\n\n  b",
    "- a\n  - b\n    - c",
    "1. a\n\n   b\n2. c",
    "- \n  foo",
    "-\n\n  foo",
    "-",
    "- ",
    "1.",
    "-    code\n\n      more",
    "- a\n - b\n  - c\n   - d\n    - e",
    "a\n- b",
    "a\n1. b",
    "a\n2. b",
    "a\n-",
    "- a\n-\n- c",
    "-\tfoo",
    "- a\n\n\n- b",
    "1. a\n1. b\n1. c",
    "- [ ] task\n- [x] done",
    "* a\n\n  > q\n* b",
    "- a\n  ```\n  code\n  ```\n- b",
    "10. ten\n11. eleven",
    "- a\n    - b",
    "- a\n\n      code",
    "1.  a\n\n    b",
    "- # head\n- ***",
    "- a\n***\n- b",
    # html blocks
    "<div>\nhello\n</div>",
    "<div>\n\n*emph*\n\n</div>",
    "<script>\nalert(1)\n</script>\nafter",
    "<pre>\n  x\n</pre>",
    "<style>p{}</style>",
    "<textarea>\n\nx\n</textarea>",
    "<!-- comment -->",
    "<!--\nmulti\n\nline\n-->",
    "<?php echo 1; ?>",
    "<!DOCTYPE html>",
    "<![CDATA[\nx\n]]>",
    '<a href="x">\n*b*',
    '<a href="x"> text',
    "</div>",
    "<DIV>\nx",
    "<custom-tag>\nx\n\ny",
    "para\n<div>",
    "para\n<span>",
    "<del>*foo*</del>",
    "- <div>\n  x\n\n- y",
    "<!-- a\n- b\n-->",
    "  <div>",
    "    <div>",
    "<div",
    "<scRipt>\nx\n</SCRIPT>",
    "<\u017fcript>\nx",
    "<table><tr><td>\n<pre>\n**Hello**,\n\n_world_.\n</pre>\n</td></tr></table>",
    # references
    '[foo]: /url "title"\n\n[foo]',
    "[foo]: /url\n[bar]: /other\n\n[foo] [bar]",
    "[Foo Bar]: /url\n\n[foo bar]",
    "[foo]:\n/url\n\n[foo]",
    "[foo]: /url 'title\nline2'\n\n[foo]",
    '[foo]: /url "title" ok\n\n[foo]',
    '[foo]: /url\n"title" ok\n\n[foo]',
    "[foo]: <bar>(baz)\n\n[foo]",
    "[foo]: <>\n\n[foo]",
    "[foo]\n\n[foo]: /url",
    "[ ]: /url\n\n[ ]",
    "[foo]: /url\n[foo]: /other\n\n[foo]",
    "[foo]: /a b\n\n[foo]",
    "[\nfoo\n]: /url\nbar",
    "[foo]: /url\n===\n[foo]",
    "[foo]: /url\n\n[foo][]",
    "[foo]: /url\n\n[bar][foo]",
    "[foo]: /url\n\n[foo] []",
    "[foo]: javascript:alert(1)\n\n[foo]",
    "[a\\]b]: /url\n\n[a\\]b]",
    "[foo]: /url\n> [foo]",
    "> [foo]: /url\n\n[foo]",
    "[ẞ]: /url\n\n[SS]",
    "[ΑΓΩ]: /φου\n\n[αγω]",
    "[foo]: /url 'title' \t \n\n[foo]",
    "[foo]: /url (title)\n\n[foo]",
    "[foo]: /url (ti(tle)\n\n[foo]",
    "[foo]: /url\n'title\n\nwith blank'\n\n[foo]",
    "[a]: b\n- [a]",
    # emphasis
    "*em* _em_ **strong** __strong__",
    "***both***",
    "*a **b** c*",
    "**a *b* c**",
    "*foo**bar**baz*",
    "*foo*bar",
    "_foo_bar",
    "foo_bar_",
    "foo*bar*",
    "* a *",
    "** a **",
    "*(*foo*)*",
    "**foo*",
    "*foo**",
    "__foo_bar__",
    "a * b * c",
    "*a\nb*",
    "_*a*_",
    "**a**b",
    "*****Hello*world****",
    "*_*_*_*_*_*_*",
    "**a**\n*b*",
    "*αβγ*",
    "_é_",
    "日本*語*",
    'a*"b"*c',
    "*$*alpha.",
    '**"foo"**bar',
    # strikethrough
    "~~strike~~",
    "~single~",
    "~~~triple~~~",
    "~~a ~~b~~ c~~",
    "~~a~~b",
    "a~~b~~",
    "~~ a ~~",
    "~~~~~a~~",
    "~~a~~~~~",
    "*~~a~~*",
    "~~*a*~~",
    "~~a\nb~~",
    "x ~~~~~ y",
    "~~foo~~~bar~~",
    # code spans
    "`code`",
    "``code``",
    "`` ` ``",
    "` a `",
    "`  `",
    "`a\nb`",
    "`unclosed",
    "``a`",
    "`a``b`",
    "*a `*` b*",
    "`<a>`",
    "foo`bar`baz",
    "```a```",
    "` `` `",
    # links
    "[link](/url)",
    '[link](/url "title")',
    "[link](/url 'title')",
    "[link](/url (title))",
    '[link](<a b> "t")',
    "[link]( /url )",
    '[link](/url\n"title")',
    "[link]()",
    "[link](<>)",
    "[a](b c)",
    "[a](b(c)d)",
    "[a](b(c)",
    "[a](b\\)c)",
    "[a](\\(b)",
    "[a](#frag)",
    "[a](?q=1)",
    "[a](http://example.com/a b)",
    "[a](http://example.com/ä)",
    "[a](http://example.com/%41)",
    "[a](http://example.com/%zz)",
    "[a](http://EXAMPLE.com)",
    "[a](HTTP://EXAMPLE.COM/A)",
    "[a](mailto:foo@bar.com)",
    "[a](javascript:alert(1))",
    "[a](JAVASCRIPT:alert(1))",
    "[a](data:image/png;base64,xx)",
    "[a](data:text/html;base64,xx)",
    "[a](vbscript:x)",
    "[a](file:///etc/passwd)",
    "[a](  javascript:x)",
    "[link [nested]](/u)",
    "[link [nested](/a)](/b)",
    "[a *b*](/u)",
    "[a `b]` c](/u)",
    "[a <b>](/u)",
    "[a](/u) [b](/v)",
    "[](/empty)",
    "[a]",
    "[a][b]",
    '[a](/u "t" x)',
    '[a](/u"t")',
    "[a](</u\nx>)",
    '[link](/url "ti\\"tle")',
    "[link](/url &quot;t&quot;)",
    "[a](/&amp;&copy;&#65;&#x42;&bogus;)",
    "[a](/\\*)",
    "[a](</my uri>)",
    "[a](http://[::1]:8080/x)",
    "[a](http://user:pass@host.com:80/p?q#h)",
    "[a](//host/path)",
    "[a](http://例え.テスト/パス)",
    "[a](http://xn--r8jz45g.xn--zckzah/)",
    "[a](mailto:user@例え.テスト)",
    "[a](skype:γγγ)",
    "[a](http://a.b.c" + "d" * 70 + ".com)",
    "[a](http://" + "x" * 300 + ")",
    "[a](http://a_b.com)",
    "[a](http://a b.com)",
    "[a](http://a%20b.com)",
    "[a](http://host:/x)",
    "[a](http://host:abc/x)",
    "[a](http://[v6/x)",
    "[a](ſ:x)",
    "[a](http://ſ.com)",
    "[a](javascript)",
    "[a](javascript://x)",
    "[a](ftp:x)",
    "[a](HTTP:x)",
    "[a](http:x)",
    "[a](h@t:x)",
    "[a](a@b)",
    "[a](//@)",
    "[a](http://@/)",
    "[a](http://a@b@c/)",
    "[a](%E2%82%AC)",
    "[a](%C3%28)",
    "[a](\u00a0)",
    # images
    "![alt](/img.png)",
    '![alt](/img.png "title")',
    "![](/img.png)",
    "![a *b* c](/i)",
    "![a ![b](/x) c](/i)",
    "![a [b](/x) c](/i)",
    "![&amp;](/i)",
    "![a\\*b](/i)",
    "![a](/i",
    "![a]",
    "[foo]: /u\n\n![foo]",
    "[foo]: /u\n\n![foo][]",
    "[foo]: /u\n\n![bar][foo]",
    "!",
    "![",
    "!a",
    "[![img](/i)](/l)",
    # autolinks
    "<http://example.com>",
    "<https://example.com/a?b=c&d=e>",
    "<mailto:foo@bar.com>",
    "<foo@bar.com>",
    "<foo@bar>",
    "<a+b@c.d>",
    "<http://a b>",
    "<http://a<b>",
    "<irc://foo.bar:2233/baz>",
    "<MAILTO:FOO@BAR.BAZ>",
    "<a.b-c_d@a.b>",
    "<localhost:5001/foo>",
    "<javascript:alert(1)>",
    "<http://例え.テスト>",
    "<http://xn--r8jz45g.xn--zckzah>",
    "<http://xn--zzzz.com>",
    "<http://xn--.com>",
    "<http://foo.bar/%E2%82%AC>",
    "<http://foo.bar/%2F%3a>",
    "<http://foo.bar/%C3%28>",
    "<http://foo.bar/%F0%9F%98%80>",
    "<http://foo.bar/%ED%A0%80>",
    "<http://foo.bar/%e2%82>",
    "<made-up-scheme://foo,bar>",
    "<a1:b>",
    "<x:>",
    "<http:>",
    "<>",
    "<http://foo\n>",
    "a <http://x\n> b",
    # raw html inline
    "<span>text</span>",
    "<a href=\"x\" title='y' data-z=w>link</a>",
    "<img src=x />",
    "<br/>",
    "</closing>",
    "<!-- comment -->x",
    "a <!-- b --> c",
    "a <!--> b",
    "a <!---> b",
    "a <!-- -- --> b",
    "a <?php x ?> b",
    "a <!DOCTYPE x> b",
    "a <![CDATA[ x ]]> b",
    "a <33> b",
    "a <a/b> c",
    "a <a  =x> c",
    'a <a b="c\nd"> e',
    "<a",
    "a <!-- unterminated",
    "a <? unterminated",
    "a <![CDATA[ unterminated",
    "a <!x",
    "a </",
    '<a href="\u00e9">',
    # entities
    "&amp; &lt; &gt; &quot; &copy;",
    "&#35; &#1234; &#992; &#0;",
    "&#X22; &#XD06; &#xcab;",
    "&nbsp &x; &#; &#x; &#87654321; &#abcdef0; &ThisIsNotDefined; &hi?;",
    "&copy",
    "&MadeUpEntity;",
    "&#x110000; &#xD800; &#xFFFE; &#x1F600;",
    "&#1234567; &#12345678;",
    "&NewLine; &Tab;",
    "&ngE; &nGt;",
    "&AMP;",
    "&",
    "a&b",
    "\\&amp;",
    "&amp;amp;",
    # escapes
    "\\*not em\\*",
    "\\\\backslash",
    "\\a\\b",
    "\\",
    "foo\\",
    "\\`not code\\`",
    "\\# not heading",
    "\\- not list",
    "\\[not link](/u)",
    "\\<br/>",
    "\\é",
    "a\\\n",
    # tables
    "| a | b |\n|---|---|\n| 1 | 2 |",
    "a | b\n--|--\n1 | 2",
    "| a |\n|:-|\n| 1 |",
    "| left | center | right |\n|:-----|:------:|------:|\n| l | c | r |",
    "| a | b |\n| --- | --- |\n| 1 |",
    "| a | b |\n| --- | --- |\n| 1 | 2 | 3 |",
    "| a | b |\n| --- |\n| 1 | 2 |",
    "| a \\| b |\n| --- |\n| c \\| d |",
    "| a | b |\n|---|---|\n| `|` | x |",
    "| a |\n| - |",
    "|a|\n|-|\n|b|\n\nafter",
    "| a | b |\n|---|---|\n| 1 | 2 |\n> quote",
    "| a | b |\n|---|---|\n| 1 | 2 |\n- list",
    "| a | b |\n|---|---|\nplain",
    "a\n|---|",
    "| a | b |\n|-|-|\n|*e*|**s**|",
    "| a |\n|---|\n|",
    "|a|b|\n|--|--|\n||",
    "| a |\n| --- |\n    | code |",
    "- | a |\n  | - |\n  | b |",
    "> | a |\n> | - |\n> | b |",
    "| a | b |\n| ---: | :---: |\n",
    "a|b\n-|-",
    "-|-\n-|-",
    "| a | b |\n|---|---|\n\n| 1 | 2 |",
    "para\n| a | b |\n|---|---|",
    "| a |\n|:-:|\n|日本|",
    "| é | ü |\n|---|---|\n| ß | Ω |",
    "|\ta\t|\tb\t|\n|---|---|\n|\t1\t|\t2\t|",
    "| a | b |\n|- - |---|",
    "| a |\n| -:- |",
    "| a |\n| :--: |\n| b |",
    "a\n:-:",
    "| a |\n|---|\n| b |\n    c",
    "|||\n|-|-|",
    # unicode
    "Ünïcödé text with émojis 😀🎉",
    "日本語のテキスト",
    "**日本語**と*強調*",
    "Ελληνικά _κείμενο_",
    "עברית *טקסט*",
    "a\u00a0*b*\u00a0c",
    "a\u2000*b*\u3000c",
    "*\u00a0a*",
    "\u3000# not heading",
    "word\u200b*zw*",
    "→*arrow*←",
    "«*quote*»",
    "a*\u2014*b",
    "💩*x*💩",
    "*💩*",
    "x\u0301*y*",
    "\ufeffBOM",
    "# 🎉 Heading 🎉",
    "- 項目\n- 項目2",
    "| 列 | 列2 |\n|---|---|\n| 値 | 値2 |",
    "\u2028line sep",
    "a\u0085b",
    "\x1cfoo\x1d",
    # tabs
    "\tfoo\tbaz\t\tbim",
    "  \tfoo\tbaz\t\tbim",
    "    a\ta\n    ὐ\ta",
    "  - foo\n\n\tbar",
    "- foo\n\n\t\tbar",
    ">\t\tfoo",
    "-\t\tfoo",
    "    foo\n\tbar",
    " - foo\n   - bar\n\t - baz",
    "#\tFoo",
    "*\t*\t*\t",
    "a\tb\tc",
    "> a\n>\tb",
    "1.\ta\n\tb",
    "- a\n\t- b\n\t\t- c",
    "```\n\tcode\n```",
    "| a\t| b |\n|---|---|",
    "\t\n\t",
    "foo\t\nbar",
    "foo  \t\nbar",
    # nesting limits
    "> " * 25 + "deep",
    "- " * 25 + "deep",
    "[" * 25 + "a" + "]" * 25 + "(/u)",
    "*" * 30 + "a" + "*" * 30,
    "[[[[[[[[[[[[[[[[[[[[[foo]()",
    "![" * 22 + "a" + "](/b)" * 22,
    "[a](/b)" * 30,
    "<" * 50,
    "&" * 20,
    "`" * 40,
    "_a" * 30,
    "**" * 30,
    "~~a" * 20,
    "\\" * 20,
    # mixed
    "# Title\n\nSome *text* with `code` and [link](http://x.y).\n\n- item **bold**\n- item ~~strike~~\n\n> quote\n\n```js\nvar a;\n```\n\n| a | b |\n|---|---|\n| 1 | 2 |\n",
    "Setext\n======\n\nPara with <span>html</span> &amp; entities &#169;.\n\n1. one\n2. two\n   - nested\n\n***\n",
    "text\n\n    code\n\ntext",
    "*a\n\nb*",
    "[a\n\nb](/u)",
    "`a\n\nb`",
    "line1\nline2\nline3",
    "a  \n  b  \n  c",
]


def fixture_inputs(path):
    """Inputs of a markdown-it fixture file (blocks of `.`-separated input/output)."""
    out = []
    with open(path, encoding="utf-8") as f:
        lines = f.read().split("\n")
    i = 0
    n = len(lines)
    while i < n:
        if lines[i] == ".":
            j = i + 1
            buf = []
            while j < n and lines[j] != ".":
                buf.append(lines[j])
                j += 1
            out.append("\n".join(buf) + "\n")
            # skip the expected output
            k = j + 1
            while k < n and lines[k] != ".":
                k += 1
            i = k + 1
        else:
            i += 1
    return out


FRAGMENTS = [
    "a",
    "foo",
    "bar baz",
    " ",
    "  ",
    "   ",
    "    ",
    "\t",
    "\n",
    "\n",
    "\n\n",
    "\n  ",
    "\n    ",
    "*",
    "**",
    "***",
    "_",
    "__",
    "~",
    "~~",
    "~~~",
    "`",
    "``",
    "```",
    "~~~\n",
    "[",
    "]",
    "](",
    "(",
    ")",
    "![",
    "[a]",
    "[a]: /u",
    "[a]: /u 't'\n",
    "[b]:\n<x>\n",
    "<",
    ">",
    "> ",
    "<http://x.y>",
    "<a@b.c>",
    "<span>",
    "</span>",
    "<div>",
    "</div>",
    "<!--",
    "-->",
    "<?",
    "?>",
    "<![CDATA[",
    "]]>",
    "<!X",
    "<a href='x'>",
    "\\",
    "\\*",
    "\\\n",
    "&amp;",
    "&#123;",
    "&#x1F600;",
    "&bogus;",
    "&",
    "#",
    "# ",
    "## ",
    "######",
    "-",
    "- ",
    "+ ",
    "* ",
    "1. ",
    "2) ",
    "10. ",
    "=",
    "===",
    "---",
    "|",
    "| a ",
    "|---",
    "|:-:",
    "-|-",
    ":",
    '"',
    "'",
    "(t)",
    '"t"',
    "é",
    "日本",
    "\u00a0",
    "😀",
    "\u3000",
    ".",
    ",",
    "!",
    "?",
    "/u",
    "http://e.com",
    "<x",
]


def fuzz_cases(n, seed):
    rnd = random.Random(seed)
    out = []
    for _ in range(n):
        k = rnd.randint(1, 14)
        out.append("".join(rnd.choice(FRAGMENTS) for _ in range(k)))
    return out


LINE_STARTS = [
    "",
    "",
    "",
    " ",
    "  ",
    "   ",
    "    ",
    "\t",
    "> ",
    ">",
    "> > ",
    "- ",
    "* ",
    "+ ",
    "1. ",
    "2) ",
    "  - ",
    "    - ",
    "# ",
    "## ",
    "### ",
    "```",
    "~~~",
    "```py",
    "| ",
    "|",
    "<div>",
    "<!--",
    "[x]: ",
    "[y]: <",
    "    ",
    "\t- ",
    "> - ",
    "- > ",
    "1. > ",
    "-",
    "#",
    ">\t",
]
LINE_BODIES = [
    "",
    "text",
    "more text here",
    "*em*",
    "**strong**",
    "_u_",
    "__uu__",
    "~~s~~",
    "`c`",
    "[l](/u)",
    "[l][x]",
    "[x]",
    "![i](/i)",
    "<http://a.b>",
    "<a@b.c>",
    "<b>raw</b>",
    "&amp;",
    "&#65;",
    "\\*",
    "a | b | c",
    "---|---",
    ":-:|-:",
    "| x |",
    "===",
    "---",
    "***",
    "- - -",
    "/url 'title'",
    "/url",
    '"t"',
    "-->",
    "</div>",
    "```",
    "日本 *語*",
    "é **ü**",
    "a  ",
    "a\\",
    "<span",
    "x_y_z",
    "*a **b** c*",
    "~~~",
    "<!-- c -->",
    "(",
    ")",
    "]",
    "[",
]


def structured_fuzz(n, seed):
    rnd = random.Random(seed)
    out = []
    for _ in range(n):
        lines = []
        for _ in range(rnd.randint(1, 10)):
            body = "".join(
                rnd.choice(LINE_BODIES) + rnd.choice(["", " ", "  "])
                for _ in range(rnd.randint(0, 3))
            )
            lines.append(rnd.choice(LINE_STARTS) + body)
        out.append("\n".join(lines) + rnd.choice(["", "\n", "\n\n", " ", "\t"]))
    return out


def unicode_cases():
    """Targeted Unicode/entity/URL/case-folding coverage."""
    import unicodedata

    out = []
    # every named entity, in text and in a link destination / title
    from markdown_it.common.entities import entities

    names = sorted(entities)
    for i in range(0, len(names), 60):
        chunk = names[i : i + 60]
        out.append(("ent_text_", " ".join(f"&{n};" for n in chunk)))
        out.append(
            (
                "ent_link_",
                "[x](/"
                + "".join(f"&{n};" for n in chunk)
                + ' "'
                + "".join(f"&{n};" for n in chunk)
                + '")',
            )
        )
    # emphasis flanking around punctuation/symbol/whitespace boundaries
    cps = set()
    start = None
    for cp in range(0x110000):
        ok = (
            cp < 0x110000
            and not (0xD800 <= cp <= 0xDFFF)
            and unicodedata.category(chr(cp))[0] in "PS"
        )
        if ok and start is None:
            start = cp
        elif not ok and start is not None:
            cps.update({start - 1, start, cp - 1, cp})
            start = None
    cps.update(
        [
            0x09,
            0x0B,
            0x0C,
            0x20,
            0x85,
            0xA0,
            0x1680,
            0x180E,
            0x200B,
            0x2028,
            0x2029,
            0x202F,
            0x205F,
            0x3000,
            0xFEFF,
            0x1C,
            0x1D,
            0x1E,
            0x1F,
        ]
        + list(range(0x2000, 0x200C))
    )
    rnd = random.Random(99)
    cps.update(rnd.randrange(0x80, 0x30000) for _ in range(100))
    cps = sorted(
        c for c in cps if 0x20 < c < 0x110000 and not (0xD800 <= c <= 0xDFFF) and c != 0x7F
    )
    for i in range(0, len(cps), 40):
        chunk = [chr(c) for c in cps[i : i + 40]]
        out.append(("uni_emph_", "\n\n".join(f"*{c}a* a*{c}* a_{c}_b" for c in chunk)))
    # whitespace-like characters: mdTrim / normalizeReference / isspace
    ws = [
        chr(c) for c in range(0x3400) if chr(c).isspace() or unicodedata.category(chr(c))[0] in "ZC"
    ]
    ws = [c for c in ws if c not in "\n\r" and not (0xD800 <= ord(c) <= 0xDFFF)] + [
        "\u3000",
        "\ufeff",
    ]
    for i in range(0, len(ws), 40):
        chunk = ws[i : i + 40]
        out.append(("uni_trim_", "\n\n".join(f"[{c}x{c}y]: /u\n\n[x y] [x{c}y]" for c in chunk)))
    # reference label folding (str.lower().upper())
    fold = [
        chr(c)
        for c in range(0x110000)
        if not (0xD800 <= c <= 0xDFFF) and chr(c).lower().upper() != chr(c)
    ]
    for i in range(0, len(fold), 40):
        chunk = fold[i : i + 40]
        defs = "\n".join(f"[a{c}b]: /u{j}" for j, c in enumerate(chunk))
        refs = "\n\n".join(f"[A{c.lower()}B]" for c in chunk)
        out.append(("ref_fold_", defs + "\n\n" + refs))
    # URLs: normalizeLink / normalizeLinkText / punycode / mdurl
    schemes = [
        "",
        "http:",
        "https:",
        "HTTP:",
        "mailto:",
        "ftp:",
        "file:",
        "javascript:",
        "skype:",
        "x-y.z+1:",
        "ſ:",
        "K:",
    ]
    hosts = [
        "example.com",
        "EXAMPLE.COM",
        "例え.テスト",
        "xn--r8jz45g.xn--zckzah",
        "xn--zz",
        "xn--",
        "xn--a-ecp.ru",
        "münchen.de",
        "ü.ü。ü．ü｡ü",
        "[::1]",
        "[2001:db8::1]:8080",
        "a_b.c-d",
        "a b",
        "a%20b",
        "a.b.c." + "x" * 64,
        "x" * 260,
        "host:",
        "host:99",
        "host:9a",
        "user@host",
        "u:p@host",
        "@host",
        "a@b@c",
        "日本",
        "ÀÉÎ.com",
        "xn--Kelvin",
        "xn--\u212a",
        "XN--R8JZ45G",
        "Ⅷ.com",
        "ſtraße.de",
        "a.b",
        "",
        "-",
        "a..b",
    ]
    paths = [
        "",
        "/",
        "/path",
        "/pä th",
        "/%41%zz%",
        "/%e2%82%ac",
        "/%C3%28",
        "/%F0%9F%98%80",
        "/%ED%A0%80",
        "/a?b=c&d",
        "/#frag",
        "/?q=日本#片",
        "/\\back",
        "/'quote'",
        "/(paren)",
        "/%2f%2F%3a",
    ]
    urls = []
    for sc in schemes:
        for h in hosts:
            for slashes in ["//", ""]:
                urls.append(sc + slashes + h + rnd.choice(paths))
    for i in range(0, len(urls), 25):
        chunk = urls[i : i + 25]
        out.append(("url_auto_", "\n\n".join(f"<{u}>" for u in chunk)))
        out.append(("url_link_", "\n\n".join(f"[a](<{u}>)" for u in chunk)))
    return out


CHARS = list("\r\x00\t \n\n*_`[]()<>!\\&#;|-:~a1.\"'=+/@xX") + [
    "é",
    "\u00a0",
    "😀",
    "\u3000",
    "&amp;",
    "    ",
]


def char_fuzz(n, seed):
    rnd = random.Random(seed)
    return ["".join(rnd.choice(CHARS) for _ in range(rnd.randint(1, 40))) for _ in range(n)]


def write_cases(path, cases):
    with open(path, "w", encoding="utf-8") as f:
        for name, src in cases:
            tokens = [dumps(tok(t)) for t in md.parse(src)]
            f.write(dumps({"name": name, "src": src, "tokens": tokens}) + "\n")


def main():
    if len(sys.argv) > 1 and sys.argv[1] == "--fuzz":
        # extra, larger fuzz runs: --fuzz N SEED OUT
        n, seed, path = int(sys.argv[2]), int(sys.argv[3]), sys.argv[4]
        cases = [(f"xfuzz_{i:05d}", s) for i, s in enumerate(fuzz_cases(n, seed))]
        cases += [(f"xstruct_{i:05d}", s) for i, s in enumerate(structured_fuzz(n, seed + 1))]
        cases += [(f"xchar_{i:05d}", s) for i, s in enumerate(char_fuzz(n, seed + 2))]
        write_cases(path, cases)
        print(f"wrote {len(cases)} cases to {path}")
        return
    cases = []

    def add(prefix, i, src):
        cases.append((f"{prefix}{i:04d}", src))

    for i, s in enumerate(HANDWRITTEN):
        add("hand_", i, s)
    spec_path = os.path.join(HERE, "data", "spec.json")
    if os.path.exists(spec_path):
        with open(spec_path, encoding="utf-8") as f:
            spec = json.load(f)
        for ex in spec:
            cases.append((f"spec_{ex['example']:04d}", ex["markdown"]))
    else:
        print("warning: no spec.json", file=sys.stderr)
    fx_dir = os.path.join(HERE, "data", "fixtures")
    if os.path.isdir(fx_dir):
        for fn in sorted(os.listdir(fx_dir)):
            if fn.endswith(".md"):
                base = fn[:-3].replace("-", "_")
                for i, s in enumerate(fixture_inputs(os.path.join(fx_dir, fn))):
                    add(f"fx_{base}_", i, s)
    with open(os.path.join(ROOT, "bench", "data", "sample.md"), encoding="utf-8") as f:
        cases.append(("sample_md", f.read()))
    for i, s in enumerate(fuzz_cases(1000, 20261211)):
        add("fuzz_", i, s)
    for i, s in enumerate(structured_fuzz(400, 20261212)):
        add("struct_", i, s)
    for i, s in enumerate(char_fuzz(600, 20261213)):
        add("char_", i, s)
    counters = {}
    for prefix, s in unicode_cases():
        k = counters.get(prefix, 0)
        counters[prefix] = k + 1
        add(prefix, k, s)

    write_cases(OUT, cases)
    print(f"wrote {len(cases)} cases to {os.path.relpath(OUT, ROOT)}")


if __name__ == "__main__":
    main()
