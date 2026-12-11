import Rich.Text
import Rich.Regex

/-!
# Highlighters

A highlighter adds styles to text by pattern (rich `highlighter.py`). The
patterns are rich's own regular expressions, run with `Rich.Regex`, so
highlighting matches Python rich.

* `ReprHighlighter` — numbers, strings, booleans, `None`, URLs, paths, UUIDs,
  IP/MAC addresses, tags and brackets (styles `repr.*`). Default for `Console`.
* `JSONHighlighter` — JSON tokens and keys (styles `json.*`).
* `ISO8601Highlighter` — ISO 8601 dates and times (styles `iso8601.*`).
* `RegexHighlighter.new base patterns` — build your own.
-/

namespace Rich

/-- Something that adds style spans to text (rich `Highlighter`). -/
structure Highlighter where
  highlight : Text → Text

namespace Highlighter
instance : Inhabited Highlighter := ⟨⟨id⟩⟩
/-- Highlight text (rich `Highlighter.__call__` with a `Text`). -/
def apply (h : Highlighter) (t : Text) : Text := h.highlight t
/-- Highlight a string (rich `Highlighter.__call__` with a `str`). -/
def applyStr (h : Highlighter) (s : String) : Text := h.highlight (Text.new s)
end Highlighter

/-- A highlighter that does nothing (rich `NullHighlighter`). -/
def NullHighlighter : Highlighter := ⟨id⟩

namespace Text

/-- Add spans for each named group of each match (rich `highlight_regex` with a style prefix),
plus a span with `style` for the whole match if given. Returns the text and the match count.
`chars` may be passed to avoid re-decoding the plain text. -/
def highlightRegexWith (t : Text) (re : Regex.Regex) (style : Option (String → Option StyleLike) := none)
    (stylePrefix : String := "") (chars : Option (Array Char) := none) : Text × Nat := Id.run do
  let cs := chars.getD t.plain.toList.toArray
  let ms := re.finditerChars cs
  if ms.isEmpty then return (t, 0)
  let names := re.groupNames
  let mut spans := t.spans
  for m in ms do
    if let some f := style then
      let (s, e) := m.span
      if e > s then
        if let some st := f (String.ofList (cs.extract s e).toList) then
          spans := spans.push ⟨s, e, st⟩
    for (name, idx) in names do
      match m.group idx with
      | some (s, e) => if e > s then spans := spans.push ⟨s, e, .name (stylePrefix ++ name)⟩
      | none => pure ()
  return ({ t with spans }, ms.size)

/-- Highlight a regular expression (rich `Text.highlight_regex`). Named groups get the style
`stylePrefix ++ groupName`; `style`, if given, styles the whole match. -/
def highlightRegex (t : Text) (pattern : String) (style : Option StyleLike := none)
    (stylePrefix : String := "") : Text × Nat :=
  match Regex.compile pattern with
  | .ok re => t.highlightRegexWith re (style.map fun st _ => some st) stylePrefix
  | .error _ => (t, 0)

end Text

/-- A highlighter driven by a list of regular expressions (rich `RegexHighlighter`). -/
structure RegexHighlighter where
  baseStyle : String := ""
  highlights : Array Regex.Regex

namespace RegexHighlighter
/-- Compile patterns into a regex highlighter (invalid patterns are skipped). -/
def new (baseStyle : String) (patterns : List String) : RegexHighlighter :=
  { baseStyle, highlights := patterns.toArray.filterMap fun p => (Regex.compile p).toOption }

def highlight (h : RegexHighlighter) (t : Text) : Text := Id.run do
  if t.length == 0 then return t
  let cs := t.plain.toList.toArray
  let mut t := t
  for re in h.highlights do
    t := (t.highlightRegexWith re none h.baseStyle (some cs)).1
  return t

def toHighlighter (h : RegexHighlighter) : Highlighter := ⟨h.highlight⟩
instance : Coe RegexHighlighter Highlighter := ⟨toHighlighter⟩
end RegexHighlighter

private def combineRegex (rs : List String) : String := "|".intercalate rs

/-- rich's `ReprHighlighter` patterns. -/
def reprHighlights : List String := [
  "(?P<tag_start><)(?P<tag_name>[-\\w.:|]*)(?P<tag_contents>[\\w\\W]*)(?P<tag_end>>)",
  "(?P<attrib_name>[\\w_]{1,50})=(?P<attrib_value>\"?[\\w_]+\"?)?",
  "(?P<brace>[][{}()])",
  combineRegex [
    "(?P<ipv4>[0-9]{1,3}\\.[0-9]{1,3}\\.[0-9]{1,3}\\.[0-9]{1,3})",
    "(?P<ipv6>([A-Fa-f0-9]{1,4}::?){1,7}[A-Fa-f0-9]{1,4})",
    "(?P<eui64>(?:[0-9A-Fa-f]{1,2}-){7}[0-9A-Fa-f]{1,2}|(?:[0-9A-Fa-f]{1,2}:){7}[0-9A-Fa-f]{1,2}|(?:[0-9A-Fa-f]{4}\\.){3}[0-9A-Fa-f]{4})",
    "(?P<eui48>(?:[0-9A-Fa-f]{1,2}-){5}[0-9A-Fa-f]{1,2}|(?:[0-9A-Fa-f]{1,2}:){5}[0-9A-Fa-f]{1,2}|(?:[0-9A-Fa-f]{4}\\.){2}[0-9A-Fa-f]{4})",
    "(?P<uuid>[a-fA-F0-9]{8}-[a-fA-F0-9]{4}-[a-fA-F0-9]{4}-[a-fA-F0-9]{4}-[a-fA-F0-9]{12})",
    "(?P<call>[\\w.]*?)\\(",
    "\\b(?P<bool_true>True)\\b|\\b(?P<bool_false>False)\\b|\\b(?P<none>None)\\b",
    "(?P<ellipsis>\\.\\.\\.)",
    "(?P<number_complex>(?<!\\w)(?:\\-?[0-9]+\\.?[0-9]*(?:e[-+]?\\d+?)?)(?:[-+](?:[0-9]+\\.?[0-9]*(?:e[-+]?\\d+)?))?j)",
    "(?P<number>(?<!\\w)\\-?[0-9]+\\.?[0-9]*(e[-+]?\\d+?)?\\b|0x[0-9a-fA-F]*)",
    "(?P<path>\\B(/[-\\w._+]+)*\\/)(?P<filename>[-\\w._+]*)?",
    "(?<![\\\\\\w])(?P<str>b?'''.*?(?<!\\\\)'''|b?'.*?(?<!\\\\)'|b?\\\"\\\"\\\".*?(?<!\\\\)\\\"\\\"\\\"|b?\\\".*?(?<!\\\\)\\\")",
    "(?P<url>(file|https|http|ws|wss)://[-0-9a-zA-Z$_+!`(),.?/;:&=%#~@]*)"]]

private def reprCompiled : Thunk RegexHighlighter := Thunk.mk fun _ => RegexHighlighter.new "repr." reprHighlights

/-- Highlights Python-repr-like text: numbers, strings, booleans, URLs, … (rich `ReprHighlighter`). -/
def ReprHighlighter : Highlighter := ⟨fun t => reprCompiled.get.highlight t⟩

private def jsonStr : String := "(?<![\\\\\\w])(?P<str>b?\\\".*?(?<!\\\\)\\\")"

private def jsonCompiled : Thunk (RegexHighlighter × Regex.Regex) := Thunk.mk fun _ =>
  (RegexHighlighter.new "json." [combineRegex [
      "(?P<brace>[\\{\\[\\(\\)\\]\\}])",
      "\\b(?P<bool_true>true)\\b|\\b(?P<bool_false>false)\\b|\\b(?P<null>null)\\b",
      "(?P<number>(?<!\\w)\\-?[0-9]+\\.?[0-9]*(e[\\-\\+]?\\d+?)?\\b|0x[0-9a-fA-F]*)",
      jsonStr]],
   Regex.compile! jsonStr)

/-- Highlights JSON, including object keys (rich `JSONHighlighter`). -/
def JSONHighlighter : Highlighter := ⟨fun t => Id.run do
  let (base, strRe) := jsonCompiled.get
  let t := base.highlight t
  let cs := t.plain.toList.toArray
  let mut spans := t.spans
  for m in strRe.finditerChars cs do
    let (start, stop) := m.span
    let mut cursor := stop
    while cursor < cs.size do
      let ch := cs[cursor]!
      cursor := cursor + 1
      if ch == ':' then
        spans := spans.push ⟨start, stop, .name "json.key"⟩
      else if ch == ' ' || ch == '\n' || ch == '\r' || ch == '\t' then
        continue
      break
  return { t with spans }⟩

/-- rich's `ISO8601Highlighter` patterns. -/
def iso8601Highlights : List String := [
  "^(?P<year>[0-9]{4})-(?P<month>1[0-2]|0[1-9])$",
  "^(?P<date>(?P<year>[0-9]{4})(?P<month>1[0-2]|0[1-9])(?P<day>3[01]|0[1-9]|[12][0-9]))$",
  "^(?P<date>(?P<year>[0-9]{4})-?(?P<day>36[0-6]|3[0-5][0-9]|[12][0-9]{2}|0[1-9][0-9]|00[1-9]))$",
  "^(?P<date>(?P<year>[0-9]{4})-?W(?P<week>5[0-3]|[1-4][0-9]|0[1-9]))$",
  "^(?P<date>(?P<year>[0-9]{4})-?W(?P<week>5[0-3]|[1-4][0-9]|0[1-9])-?(?P<day>[1-7]))$",
  "^(?P<time>(?P<hour>2[0-3]|[01][0-9]):?(?P<minute>[0-5][0-9]))$",
  "^(?P<time>(?P<hour>2[0-3]|[01][0-9])(?P<minute>[0-5][0-9])(?P<second>[0-5][0-9]))$",
  "^(?P<timezone>(Z|[+-](?:2[0-3]|[01][0-9])(?::?(?:[0-5][0-9]))?))$",
  "^(?P<time>(?P<hour>2[0-3]|[01][0-9])(?P<minute>[0-5][0-9])(?P<second>[0-5][0-9]))(?P<timezone>Z|[+-](?:2[0-3]|[01][0-9])(?::?(?:[0-5][0-9]))?)$",
  "^(?P<date>(?P<year>[0-9]{4})(?P<hyphen>-)?(?P<month>1[0-2]|0[1-9])(?(hyphen)-)(?P<day>3[01]|0[1-9]|[12][0-9])) (?P<time>(?P<hour>2[0-3]|[01][0-9])(?(hyphen):)(?P<minute>[0-5][0-9])(?(hyphen):)(?P<second>[0-5][0-9]))$",
  "^(?P<date>(?P<year>-?(?:[1-9][0-9]*)?[0-9]{4})-(?P<month>1[0-2]|0[1-9])-(?P<day>3[01]|0[1-9]|[12][0-9]))(?P<timezone>Z|[+-](?:2[0-3]|[01][0-9]):[0-5][0-9])?$",
  "^(?P<time>(?P<hour>2[0-3]|[01][0-9]):(?P<minute>[0-5][0-9]):(?P<second>[0-5][0-9])(?P<frac>\\.[0-9]+)?)(?P<timezone>Z|[+-](?:2[0-3]|[01][0-9]):[0-5][0-9])?$",
  "^(?P<date>(?P<year>-?(?:[1-9][0-9]*)?[0-9]{4})-(?P<month>1[0-2]|0[1-9])-(?P<day>3[01]|0[1-9]|[12][0-9]))T(?P<time>(?P<hour>2[0-3]|[01][0-9]):(?P<minute>[0-5][0-9]):(?P<second>[0-5][0-9])(?P<ms>\\.[0-9]+)?)(?P<timezone>Z|[+-](?:2[0-3]|[01][0-9]):[0-5][0-9])?$"]

private def isoCompiled : Thunk RegexHighlighter := Thunk.mk fun _ => RegexHighlighter.new "iso8601." iso8601Highlights

/-- Highlights ISO 8601 dates and times (rich `ISO8601Highlighter`). -/
def ISO8601Highlighter : Highlighter := ⟨fun t => isoCompiled.get.highlight t⟩

end Rich
