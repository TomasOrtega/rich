import tests.Harness
import Rich

namespace Tests.Parity.Highlight
open Rich

def SAMPLES : List String := [
  "{'id': 1, 'name': 'item-1', 'price': 1.25, 'tags': ['a', 'b'], 'ok': True, 'none': None}",
  "Numbers: 0 -1 3.14 1e10 2.5e-3 0xdeadBEEF 1+2j -3.5e2-4j and 12abc",
  "URL https://example.com/path?q=1&r=2#frag and file:///tmp/x.txt ws://host:80/",
  "Paths: /usr/local/bin/python3 /home/user/ and ./relative/not",
  "IPs 192.168.0.1 ::1 fe80::1ff:fe23:4567:890a 2001:db8::8a2e:370:7334",
  "MAC 00:1A:2B:3C:4D:5E 00-1A-2B-3C-4D-5E 0123.4567.89ab EUI64 00:1A:2B:3C:4D:5E:6F:70",
  "UUID 123e4567-e89b-12d3-a456-426614174000",
  "<Foo bar=1 baz=\"qux\"> call(foo, bar.baz(1)) ... Ellipsis",
  "Strings: 'single' \"double\" b'bytes' '''triple''' \"\"\"triple2\"\"\" 'esc\\'aped'",
  "attrs: x=1 y=\"two\" z=three",
  "unicode: café 中文 😀 'naïve' 42"]

def cases : Array Case := #[
  { name := "highlight_repr", width := 60, highlight := true, run := fun c => do
      for s in SAMPLES do c.print s (markup := some false) },
  { name := "highlight_repr_direct", run := fun c => do
      for s in SAMPLES do c.print (ReprHighlighter.applyStr s) },
  { name := "highlight_json", run := fun c =>
      c.print (JSONHighlighter.applyStr "{\"name\": \"rich\", \"version\": 15, \"pi\": 3.14, \"ok\": true, \"no\": false, \"x\": null,\n \"list\": [1, 2, {\"k\" : \"v\"}], \"nested\": {\"a\": \"b\"}}") },
  { name := "highlight_iso8601", run := fun c => do
      for s in ["2026-01-02", "2026-01-02T03:04:05Z", "2026-01-02T03:04:05.123+05:30", "20260102",
                "2026-W05", "2026-W05-3", "2026-123", "03:04:05", "0304", "030405", "Z", "+05:30",
                "2026-01-02 03:04:05", "20260102 030405", "not a date", "1999-13-01"] do
        c.print (ISO8601Highlighter.applyStr s) },
  { name := "highlight_custom", run := fun c => do
      let email := RegexHighlighter.new "example." ["(?P<email>[\\w-]+@([\\w-]+\\.)+[\\w-]+)"]
      c.pushTheme (Theme.new [("example.email", "bold magenta")])
      c.print ((email : Highlighter).applyStr "Send funds to money@example.org or admin@x.co.uk")
      let t := Text.new "hello world, hello there"
      let t := (t.highlightRegex "hel+o" (some "bold red")).1
      let t := (t.highlightRegex "(?P<w>w\\w+)" (stylePrefix := "repr.")).1
      c.print t
      let t2 := (Text.new "foo bar baz").highlightWords ["bar", "baz"] "underline"
      c.print t2.1 },
  { name := "highlight_print_mixed", width := 50, highlight := true, run := fun c => do
      c.printAll #[.str "[bold]Markup[/bold] with 123 and 'str' and None", .str "456", .str "True None 1.5"]
      c.print "highlight off 123" (highlight := some false)
      c.print "[red]https://example.com[/red] trailing 7" }
]

end Tests.Parity.Highlight
