import Rich.MarkdownIt.Token
import Rich.MarkdownIt.Common
import Rich.MarkdownIt.Url
import Rich.MarkdownIt.Helpers
import Rich.MarkdownIt.Block
import Rich.MarkdownIt.Inline

/-!
# `Rich.MarkdownIt` — a port of markdown-it-py 4.3.0 (parser only)

`Rich.MarkdownIt.parse src` returns the same token stream as

```python
MarkdownIt().enable("strikethrough").enable("table").parse(src)
```

i.e. the CommonMark preset (`html=True`, no linkify, no typographer, `maxNesting=20`) plus GFM
tables and strikethrough, as used by `rich.markdown`. See `Rich.MarkdownIt.Token` for the
token fields.

Core chain: `normalize`, `block`, `inline`, `text_join` (the `linkify`, `replacements` and
`smartquotes` core rules are disabled in this configuration).

Submodules: `Token`, `Common` (character classes, entities, `normalizeReference`,
`unescapeAll`), `Url` (`mdurl`, punycode, `normalizeLink`/`normalizeLinkText`/`validateLink`),
`Helpers` (link destination/title), `Block` (block state and rules), `Inline` (inline state,
rules and post-processing).
-/

namespace Rich.MarkdownIt

/-- `normalize`: `\r\n?` → `\n`, NUL → U+FFFD. -/
def normalize (s : String) : Array Char :=
  if !s.any (fun c => c == '\r' || c == '\x00') then toChars s
  else
    let (out, _) := s.foldl (init := ((Array.mkEmpty s.utf8ByteSize : Array Char), false))
      fun (out, prevCR) c =>
        if c == '\r' then (out.push '\n', true)
        else if c == '\n' && prevCR then (out, false)
        else (out.push (if c == '\x00' then '\uFFFD' else c), false)
    out

/-- `_join_text_tokens`: `text_special` → `text`, and merge runs of `text` into the first one. -/
def joinTextTokens (tokens : Array Token) : Array Token := Id.run do
  let mut out : Array Token := Array.mkEmpty tokens.size
  for t0 in tokens do
    let t := if t0.type == "text_special" then { t0 with type := "text" } else t0
    if t.type == "text" && out.size > 0 && out[out.size - 1]!.type == "text" then
      out := out.modify (out.size - 1) fun p => { p with content := p.content ++ t.content }
    else
      out := out.push t
  return out

/-- Core rule `text_join`. -/
def textJoin (tokens : Array Token) : Array Token :=
  tokens.map fun tok =>
    if tok.type != "inline" then tok
    else
      let children := (tok.children.getD #[]).map fun c =>
        match c.children with
        | some cs => if cs.isEmpty then c else { c with children := some (joinTextTokens cs) }
        | none => c
      { tok with children := some (joinTextTokens children) }

/-- Parse Markdown source into markdown-it-py's token stream. -/
def parse (src : String) : Array Token :=
  let cs := normalize src
  let (tokens, refs) := Block.parse cs
  let hasRefs := !refs.isEmpty
  -- core rule `inline`
  let tokens := tokens.map fun tok =>
    if tok.type == "inline" then
      let children := Inline.parseChars (toChars tok.content) refs hasRefs
      { tok with children := some ((tok.children.getD #[]) ++ children) }
    else tok
  textJoin tokens

end Rich.MarkdownIt
