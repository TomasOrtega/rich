/-!
# `Rich.MarkdownIt.Token`

The token produced by the markdown-it-py port (`markdown_it.token.Token`).

Fields mirror markdown-it-py exactly:

* `type` — e.g. `"paragraph_open"`, `"inline"`, `"text"`, `"fence"`.
* `tag` — HTML tag name (`"p"`, `"h1"`, `"code"`, `""` …).
* `nesting` — `1` opening, `0` self-closing, `-1` closing.
* `attrs` — HTML attributes in insertion order (a Python `dict`). Values are strings, except
  `start` on `ordered_list_open`, which is an integer (`AttrValue.int`). Use `attrGet?` /
  `attrStr?` for `token.attrs.get(name)`.
* `map` — source line range `[begin, end)` (`none` for most inline tokens).
* `level` — nesting level.
* `children` — inline children: `some` (possibly empty) for `inline` tokens, `some` for an
  `image` with a non-empty alt text (the parsed alt), `none` otherwise.
* `content`, `markup`, `info` — see below.
* `metaData` — Python's `meta` dict. Always empty in this configuration (it is only filled by
  options/plugins that are not enabled: `store_labels`, `tasklists`, `alerts`, …).
* `block` — `true` for block-level tokens; `hidden` — `true` for the `paragraph_open` /
  `paragraph_close` of tight lists.

## Tokens produced in this configuration

Block level (`block = true`), top-level array:

* `paragraph_open`/`_close` (`p`); `heading_open`/`_close` (`h1`…`h6`; `markup` is `"#"`…`"######"`
  for ATX headings, `"="` or `"-"` for setext headings);
* `blockquote_open`/`_close` (`markup ">"`);
* `bullet_list_open`/`_close` (`ul`), `ordered_list_open`/`_close` (`ol`, attr `start` (int) when
  the first number is not 1), `list_item_open`/`_close` (`li`); `markup` is the marker character
  (`-`, `*`, `+`, `.` or `)`), and ordered items have the number as `info` (e.g. `"3"`);
* `code_block` (`code`; `content` is the code with a trailing `\n`), `fence` (`code`; `info` is the
  raw text after the opening fence, untrimmed and not unescaped; `markup` is the fence);
* `hr` (`markup` is the marker repeated once more than in the source, as in markdown-it-py);
* `html_block` (`content` is the raw HTML);
* `table_open`/`_close`, `thead_open`/`_close`, `tbody_open`/`_close`, `tr_open`/`_close`,
  `th_open`/`_close`, `td_open`/`_close` (attr `style` = `"text-align:left|center|right"` when
  aligned);
* `inline` (`content` is the raw inline source; `children` the parsed inline tokens).

Inline level (`children` of `inline` tokens, `block = false`):

* `text` (`content`); escapes (`\*`) and entities (`&amp;`) are merged into the surrounding text by
  `text_join`, and a merged run keeps the `markup`/`info` of its first token (e.g. `info =
  "escape"`, `markup = "\\*"`), exactly as in markdown-it-py;
* `softbreak`, `hardbreak` (`br`); `code_inline` (`code`; `markup` is the backtick run);
* `em_open`/`_close` (`markup "*"` or `"_"`), `strong_open`/`_close` (`"**"` / `"__"`),
  `s_open`/`_close` (`"~~"`);
* `link_open`/`_close` (`a`; attrs `href` and, if present, `title`; autolinks have
  `markup = "autolink"`, `info = "auto"`);
* `image` (`img`; attrs `src`, `alt` (always `""`), optional `title`; `content` is the raw alt
  source and `children` its parsed tokens, or `none` if empty);
* `html_inline` (`content` is the raw tag).
-/

namespace Rich.MarkdownIt

/-- An attribute value: Python `str | int`. -/
inductive AttrValue where
  | str (s : String)
  | int (n : Nat)
  deriving Inhabited, BEq, Repr

instance : ToString AttrValue where
  toString
    | .str s => s
    | .int n => toString n

instance : Coe String AttrValue := ⟨.str⟩

structure Token where
  type : String
  tag : String
  nesting : Int
  attrs : Array (String × AttrValue) := #[]
  map : Option (Nat × Nat) := none
  level : Nat := 0
  children : Option (Array Token) := none
  content : String := ""
  markup : String := ""
  info : String := ""
  metaData : Array (String × String) := #[]
  block : Bool := false
  hidden : Bool := false
  deriving Inhabited, Repr

namespace Token

/-- `Token.attrGet`: the value of attribute `name`, if present. -/
def attrGet? (t : Token) (name : String) : Option AttrValue :=
  (t.attrs.find? (·.1 == name)).map (·.2)

/-- The value of attribute `name` as a string (`int` values are rendered with `toString`). -/
def attrStr? (t : Token) (name : String) : Option String :=
  (t.attrGet? name).map toString

/-- `Token.attrSet`: set `name`, overriding an existing value but keeping its position. -/
def attrSet (t : Token) (name : String) (v : AttrValue) : Token :=
  match t.attrs.findIdx? (·.1 == name) with
  | some i => { t with attrs := t.attrs.set! i (name, v) }
  | none => { t with attrs := t.attrs.push (name, v) }

/-! ### JSON (for tests and debugging)

`toJson` renders a token as a compact JSON object holding every field that differs from its
default (`t`=type (always present), `g`=tag, `n`=nesting, `a`=attrs, `m`=map, `l`=level,
`ch`=children, `c`=content, `mk`=markup, `i`=info, `me`=meta, `b`=block, `h`=hidden), byte for
byte as `tests/markdown/gen_cases.py` renders a markdown-it-py token with Python's
`json.dumps(…, ensure_ascii=False, separators=(",", ":"))`. -/

private def hex4 (n : Nat) : String :=
  let s := String.ofList (Nat.toDigits 16 n)
  "".pushn '0' (4 - s.length) ++ s

/-- Python `json.dumps(s, ensure_ascii=False)`. -/
def jsonStr (s : String) : String := Id.run do
  let mut out := "\""
  for c in s.toList do
    if c == '"' then out := out ++ "\\\""
    else if c == '\\' then out := out ++ "\\\\"
    else if c == '\n' then out := out ++ "\\n"
    else if c == '\r' then out := out ++ "\\r"
    else if c == '\t' then out := out ++ "\\t"
    else if c == '\x08' then out := out ++ "\\b"
    else if c == '\x0c' then out := out ++ "\\f"
    else if c.toNat < 0x20 then out := out ++ "\\u" ++ hex4 c.toNat
    else out := out.push c
  return out.push '"'

partial def toJson (t : Token) : String := Id.run do
  let mut out := "{\"t\":" ++ jsonStr t.type
  if t.tag != "" then out := out ++ ",\"g\":" ++ jsonStr t.tag
  if t.nesting != 0 then out := out ++ ",\"n\":" ++ toString t.nesting
  if !t.attrs.isEmpty then
    out := out ++ ",\"a\":[" ++ ",".intercalate (t.attrs.toList.map fun (k, v) =>
      "[" ++ jsonStr k ++ "," ++ (match v with | .str s => jsonStr s | .int n => toString n) ++ "]") ++ "]"
  if let some (a, b) := t.map then out := out ++ s!",\"m\":[{a},{b}]"
  if t.level != 0 then out := out ++ ",\"l\":" ++ toString t.level
  if let some cs := t.children then
    out := out ++ ",\"ch\":[" ++ ",".intercalate (cs.toList.map toJson) ++ "]"
  if t.content != "" then out := out ++ ",\"c\":" ++ jsonStr t.content
  if t.markup != "" then out := out ++ ",\"mk\":" ++ jsonStr t.markup
  if t.info != "" then out := out ++ ",\"i\":" ++ jsonStr t.info
  if !t.metaData.isEmpty then
    out := out ++ ",\"me\":[" ++ ",".intercalate (t.metaData.toList.map fun (k, v) =>
      "[" ++ jsonStr k ++ "," ++ jsonStr v ++ "]") ++ "]"
  if t.block then out := out ++ ",\"b\":true"
  if t.hidden then out := out ++ ",\"h\":true"
  return out ++ "}"

end Token

end Rich.MarkdownIt
