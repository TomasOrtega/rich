import Std.Data.HashMap
import Rich.Console
import Rich.Containers
import Rich.Padding
import Rich.Regex
import Rich.Pygments.Token
import Rich.Pygments.Lexer
import Rich.Pygments.Lexers
import Rich.Pygments.Style
import Rich.Pygments.Guess

/-!
# Syntax highlighting (rich `syntax.py`)

`Syntax` renders source code highlighted by a Pygments-compatible lexer (`Rich.Pygments`) with
a syntax theme, optionally with line numbers, a line range, highlighted lines, word wrapping,
indent guides, padding and a background color.

```lean
c.print (Syntax.new code "python" (lineNumbers := true) (theme := "monokai"))
```

* Themes: any builtin pygments style name (`PygmentsSyntaxTheme`), `"ansi_dark"` /
  `"ansi_light"` (`ANSISyntaxTheme` over `ANSI_DARK` / `ANSI_LIGHT`), or a custom
  `SyntaxTheme` (the Python ABC becomes a structure of its two methods).
* Lexers: a pygments alias (`"python"`, `"rust"`, …) or a `Rich.Pygments.Lexer`. Aliases of
  pygments lexers that are not ported to Lean behave like an unknown alias (the `text` lexer is
  used), see `Rich.Pygments.Lexers`.
* Python's mutating `stylize_range` returns an updated `Syntax`.
-/

namespace Rich
open Rich.Pygments

/-- The default theme (rich `DEFAULT_THEME`). -/
def DEFAULT_THEME : String := "monokai"

/-- Width of the gap between line numbers and code (rich `NUMBERS_COLUMN_DEFAULT_PADDING`). -/
def NUMBERS_COLUMN_DEFAULT_PADDING : Nat := 2

/-- A theme for syntax highlighting (rich `SyntaxTheme`). -/
structure SyntaxTheme where
  /-- Style for a token type (`get_style_for_token`). -/
  getStyleForToken : TokenType → Style
  /-- Background style (`get_background_style`). -/
  getBackgroundStyle : Style

instance : Inhabited SyntaxTheme := ⟨⟨fun _ => Style.null, Style.null⟩⟩

private def ansiStyle (color : String) (bold underline dim : Option Bool := none) : Style :=
  Style.new (color := if color.isEmpty then none else some (Color.parse! color)) (bold := bold)
    (underline := underline) (dim := dim)

/-- rich `ANSI_LIGHT`. -/
def ANSI_LIGHT : Array (TokenType × Style) := #[
  (Token, Style.new),
  (Token.Text.Whitespace, ansiStyle "white"),
  (Token.Comment, Style.new (dim := some true)),
  (Token.Comment.Preproc, ansiStyle "cyan"),
  (Token.Keyword, ansiStyle "blue"),
  (Token.Keyword.Type, ansiStyle "cyan"),
  (Token.Operator.Word, ansiStyle "magenta"),
  (Token.Name.Builtin, ansiStyle "cyan"),
  (Token.Name.Function, ansiStyle "green"),
  (Token.Name.Namespace, ansiStyle "cyan" (underline := some true)),
  (Token.Name.Class, ansiStyle "green" (underline := some true)),
  (Token.Name.Exception, ansiStyle "cyan"),
  (Token.Name.Decorator, ansiStyle "magenta" (bold := some true)),
  (Token.Name.Variable, ansiStyle "red"),
  (Token.Name.Constant, ansiStyle "red"),
  (Token.Name.Attribute, ansiStyle "cyan"),
  (Token.Name.Tag, ansiStyle "bright_blue"),
  (Token.Literal.String, ansiStyle "yellow"),
  (Token.Literal.Number, ansiStyle "blue"),
  (Token.Generic.Deleted, ansiStyle "bright_red"),
  (Token.Generic.Inserted, ansiStyle "green"),
  (Token.Generic.Heading, Style.new (bold := some true)),
  (Token.Generic.Subheading, ansiStyle "magenta" (bold := some true)),
  (Token.Generic.Prompt, Style.new (bold := some true)),
  (Token.Generic.Error, ansiStyle "bright_red"),
  (Token.Error, ansiStyle "red" (underline := some true))]

/-- rich `ANSI_DARK`. -/
def ANSI_DARK : Array (TokenType × Style) := #[
  (Token, Style.new),
  (Token.Text.Whitespace, ansiStyle "bright_black"),
  (Token.Comment, Style.new (dim := some true)),
  (Token.Comment.Preproc, ansiStyle "bright_cyan"),
  (Token.Keyword, ansiStyle "bright_blue"),
  (Token.Keyword.Type, ansiStyle "bright_cyan"),
  (Token.Operator.Word, ansiStyle "bright_magenta"),
  (Token.Name.Builtin, ansiStyle "bright_cyan"),
  (Token.Name.Function, ansiStyle "bright_green"),
  (Token.Name.Namespace, ansiStyle "bright_cyan" (underline := some true)),
  (Token.Name.Class, ansiStyle "bright_green" (underline := some true)),
  (Token.Name.Exception, ansiStyle "bright_cyan"),
  (Token.Name.Decorator, ansiStyle "bright_magenta" (bold := some true)),
  (Token.Name.Variable, ansiStyle "bright_red"),
  (Token.Name.Constant, ansiStyle "bright_red"),
  (Token.Name.Attribute, ansiStyle "bright_cyan"),
  (Token.Name.Tag, ansiStyle "bright_blue"),
  (Token.Literal.String, ansiStyle "yellow"),
  (Token.Literal.Number, ansiStyle "bright_blue"),
  (Token.Generic.Deleted, ansiStyle "bright_red"),
  (Token.Generic.Inserted, ansiStyle "bright_green"),
  (Token.Generic.Heading, Style.new (bold := some true)),
  (Token.Generic.Subheading, ansiStyle "bright_magenta" (bold := some true)),
  (Token.Generic.Prompt, Style.new (bold := some true)),
  (Token.Generic.Error, ansiStyle "bright_red"),
  (Token.Error, ansiStyle "red" (underline := some true))]

/-- rich `RICH_SYNTAX_THEMES`. -/
def RICH_SYNTAX_THEMES : List (String × Array (TokenType × Style)) :=
  [("ansi_light", ANSI_LIGHT), ("ansi_dark", ANSI_DARK)]

namespace ANSISyntaxTheme
/-- rich `ANSISyntaxTheme(style_map)`: a token type gets the style of its nearest ancestor in
the map (the null style if none). -/
def new (styleMap : Array (TokenType × Style)) : SyntaxTheme :=
  let m : Std.HashMap TokenType Style := styleMap.foldl (init := {}) fun m (t, s) => m.insert t s
  let lookup (t : TokenType) : Style := Id.run do
    let mut parts := t.parts
    while !parts.isEmpty do
      if let some s := m.get? ⟨parts⟩ then return s
      parts := parts.pop
    return Style.null
  { getStyleForToken := lookup, getBackgroundStyle := Style.null }
end ANSISyntaxTheme

namespace PygmentsSyntaxTheme

private def styleOf (bg : Option Color) (ts : TokenStyle) : Style :=
  let col (c : Option String) : Option Color := c.bind fun c => (Color.parse? ("#" ++ c)).toOption
  Style.new (color := match ts.color with | some _ => col ts.color | none => col (some "000000"))
    (bgcolor := match ts.bgcolor with | some _ => col ts.bgcolor | none => bg)
    (bold := some ts.bold) (italic := some ts.italic) (underline := some ts.underline)

/-- rich `PygmentsSyntaxTheme(style_class)`. -/
def ofStyle (s : PygmentsStyle) : SyntaxTheme :=
  let bg := (Color.parse? s.backgroundColor).toOption
  let table : Std.HashMap TokenType Style := s.styles.fold (init := {}) fun m t ts => m.insert t (styleOf bg ts)
  { getStyleForToken := fun t => table.getD t Style.null
    getBackgroundStyle := Style.new (bgcolor := bg) }

private def cache : Std.HashMap String (Thunk SyntaxTheme) :=
  PygmentsStyle.builtin.fold (init := {}) fun m name th => m.insert name (Thunk.mk fun _ => ofStyle th.get)

/-- rich `PygmentsSyntaxTheme(name)`: a builtin pygments style; unknown names give `default`. -/
def new (theme : String) : SyntaxTheme :=
  match cache.get? theme with
  | some th => th.get
  | none => (cache.get? "default").map (·.get) |>.getD default

end PygmentsSyntaxTheme

/-- A theme name or a theme (rich `Union[str, SyntaxTheme]`). -/
inductive SyntaxThemeSpec where
  | name (s : String)
  | theme (t : SyntaxTheme)

instance : Coe String SyntaxThemeSpec := ⟨.name⟩
instance : Coe SyntaxTheme SyntaxThemeSpec := ⟨.theme⟩
instance : Inhabited SyntaxThemeSpec := ⟨.name "monokai"⟩

/-- A lexer alias or a lexer (rich `Union[Lexer, str]`). -/
inductive LexerSpec where
  | name (s : String)
  | lexer (l : Pygments.Lexer)

instance : Coe String LexerSpec := ⟨.name⟩
instance : Coe Pygments.Lexer LexerSpec := ⟨.lexer⟩
instance : Inhabited LexerSpec := ⟨.name "text"⟩

private def ansiDarkTheme : Thunk SyntaxTheme := Thunk.mk fun _ => ANSISyntaxTheme.new ANSI_DARK
private def ansiLightTheme : Thunk SyntaxTheme := Thunk.mk fun _ => ANSISyntaxTheme.new ANSI_LIGHT

/-- A range to stylize (rich `_SyntaxHighlightRange`). Positions are (line number from 1,
column from 0). -/
structure SyntaxHighlightRange where
  style : StyleLike
  start : Nat × Nat
  stop : Nat × Nat
  styleBefore : Bool := false
  deriving Inhabited

/-- Syntax-highlighted code (rich `Syntax`). -/
structure Syntax where
  code : String
  lexer : LexerSpec
  theme : SyntaxTheme := default
  dedent : Bool := false
  lineNumbers : Bool := false
  startLine : Nat := 1
  /-- `(start, end)` lines, 1-based and inclusive; `some (none, none)` is still a range. -/
  lineRange : Option (Option Nat × Option Nat) := none
  highlightLines : Array Nat := #[]
  codeWidth : Option Nat := none
  tabSize : Nat := 4
  wordWrap : Bool := false
  backgroundColor : Option String := none
  indentGuides : Bool := false
  padding : PaddingDimensions := 0
  stylizedRanges : Array SyntaxHighlightRange := #[]
  deriving Inhabited

namespace Syntax

/-- rich `Syntax.get_theme`. -/
def getTheme (name : SyntaxThemeSpec) : SyntaxTheme :=
  match name with
  | .theme t => t
  | .name "ansi_dark" => ansiDarkTheme.get
  | .name "ansi_light" => ansiLightTheme.get
  | .name n => PygmentsSyntaxTheme.new n

/-- Construct a `Syntax` (rich `Syntax(code, lexer, ...)`). -/
def new (code : String) (lexer : LexerSpec) (theme : SyntaxThemeSpec := .name DEFAULT_THEME)
    (dedent := false) (lineNumbers := false) (startLine : Nat := 1)
    (lineRange : Option (Option Nat × Option Nat) := none) (highlightLines : List Nat := [])
    (codeWidth : Option Nat := none) (tabSize : Nat := 4) (wordWrap := false)
    (backgroundColor : Option String := none) (indentGuides := false)
    (padding : PaddingDimensions := 0) : Syntax :=
  { code, lexer, theme := getTheme theme, dedent, lineNumbers, startLine, lineRange,
    highlightLines := highlightLines.toArray, codeWidth, tabSize, wordWrap, backgroundColor,
    indentGuides, padding }

/-- rich `Syntax.guess_lexer`: the alias of the lexer pygments would pick for a file name
(and optionally its contents), or `"default"`. -/
def guessLexer (path : String) (code : Option String := none) : String :=
  Pygments.guessLexerName path code

/-- rich `Syntax.from_path`: read a file and guess its lexer (unless one is given). -/
def fromPath (path : System.FilePath) (lexer : Option LexerSpec := none)
    (theme : SyntaxThemeSpec := .name DEFAULT_THEME) (dedent := false) (lineNumbers := false)
    (lineRange : Option (Option Nat × Option Nat) := none) (startLine : Nat := 1)
    (highlightLines : List Nat := []) (codeWidth : Option Nat := none) (tabSize : Nat := 4)
    (wordWrap := false) (backgroundColor : Option String := none) (indentGuides := false)
    (padding : PaddingDimensions := 0) : IO Syntax := do
  let code ← IO.FS.readFile path
  let lexer := match lexer with
    | some (.name n) => if n.isEmpty then LexerSpec.name (guessLexer path.toString (some code)) else .name n
    | some l => l
    | none => .name (guessLexer path.toString (some code))
  return new code lexer theme dedent lineNumbers startLine lineRange highlightLines codeWidth tabSize
    wordWrap backgroundColor indentGuides padding

/-- `Style(bgcolor=background_color) if background_color else Style()`. -/
def backgroundStyle (s : Syntax) : Style :=
  match s.backgroundColor with
  | some c => if c.isEmpty then Style.null else
    match Color.parse? c with
    | .ok col => Style.new (bgcolor := some col)
    | .error _ => Style.null
  | none => Style.null

/-- rich `_get_base_style`. -/
def getBaseStyle (s : Syntax) : Style := s.theme.getBackgroundStyle ++ s.backgroundStyle

/-- rich `Syntax.lexer`: the lexer to use, if it can be found. -/
def getLexer (s : Syntax) : Option Pygments.Lexer :=
  match s.lexer with
  | .lexer l => some l
  | .name n => getLexerByName n { stripnl := false, ensurenl := true, tabsize := s.tabSize }

/-- rich `Syntax.default_lexer`. -/
def defaultLexer (s : Syntax) : Pygments.Lexer :=
  (getLexerByName "text" { stripnl := false, ensurenl := true, tabsize := s.tabSize }).get!

/-- rich `stylize_range`: style a region given (line, column) positions (lines from 1). -/
def stylizeRange (s : Syntax) (style : StyleLike) (start stop : Nat × Nat) (styleBefore := false) : Syntax :=
  { s with stylizedRanges := s.stylizedRanges.push { style, start, stop, styleBefore } }

/-- rich `_get_code_index_for_syntax_position` (Python negative indexing for line 0). -/
private def codeIndex (offsets : Array Nat) (pos : Nat × Nat) : Option Int :=
  let (lineNumber, column) := pos
  let count := offsets.size
  if lineNumber > count || count < lineNumber + 1 then none else
  let at_ (i : Int) : Int := if i < 0 then offsets[(count : Int) + i |>.toNat]! else offsets[i.toNat]!
  let lineIndex : Int := (lineNumber : Int) - 1
  let lineLength := at_ (lineIndex + 1) - at_ lineIndex - 1
  some (at_ lineIndex + min lineLength (column : Int))

private def applyStylizedRanges (s : Syntax) (text : Text) : Text := Id.run do
  let mut offsets : Array Nat := #[0]
  let mut i := 0
  for c in text.plain.toList do
    i := i + 1
    if c == '\n' then offsets := offsets.push i
  offsets := offsets.push (text.length + 1)
  let mut text := text
  for r in s.stylizedRanges do
    match codeIndex offsets r.start, codeIndex offsets r.stop with
    | some a, some b =>
      text := if r.styleBefore then text.stylizeBefore r.style a (some b) else text.stylize r.style a (some b)
    | _, _ => pure ()
  return text

/-- `str.partition('\n')`-based splitting of tokens into lines (rich `line_tokenize`). -/
private def lineTokenize (toks : Array (TokenType × String)) : Array (TokenType × String) := Id.run do
  let mut out := #[]
  for (t, v) in toks do
    if !v.any (· == '\n') then
      if !v.isEmpty then out := out.push (t, v)
    else
      let parts := v.splitOn "\n"
      let n := parts.length
      let mut k := 0
      for p in parts do
        k := k + 1
        if k < n then out := out.push (t, p ++ "\n")
        else if !p.isEmpty then out := out.push (t, p)
  return out

/-- `t.split "\n" (allowBlank := allowBlank)`: the same lines as rich's `Text.split` (via
`Text.divide`), computed in a single pass over the text. -/
def splitNewlines (t : Text) (allowBlank : Bool) : Array Text := Id.run do
  let s := t.plain
  let mut starts : Array Nat := #[0]
  let mut ends : Array Nat := #[]
  let mut bstarts : Array String.Pos.Raw := #[⟨0⟩]
  let mut bends : Array String.Pos.Raw := #[]
  let mut i := 0
  let mut p : String.Pos.Raw := ⟨0⟩
  while !(String.Pos.Raw.atEnd s p) do
    let c := String.Pos.Raw.get s p
    let np := String.Pos.Raw.next s p
    if c == '\n' then
      ends := ends.push i
      bends := bends.push p
      starts := starts.push (i + 1)
      bstarts := bstarts.push np
    i := i + 1
    p := np
  ends := ends.push i
  bends := bends.push p
  if ends.size == 1 then return #[t]
  let n := starts.size
  let mut perLine : Array (Array Span) := Array.replicate n #[]
  for sp in t.spans do
    if sp.stop ≤ sp.start then continue
    -- last line starting at or before the span start
    let mut lo := 0
    let mut hi := n
    while lo + 1 < hi do
      let mid := (lo + hi) / 2
      if starts[mid]! ≤ sp.start then lo := mid else hi := mid
    let mut k := lo
    while k < n && starts[k]! < sp.stop do
      let ls := starts[k]!
      let ns := sp.start - ls
      let ne := min sp.stop ends[k]! - ls
      if ne > ns then perLine := perLine.modify k (·.push ⟨ns, ne, sp.style⟩)
      k := k + 1
  let mut lines : Array Text := Array.mkEmpty n
  for k in [0:n] do
    lines := lines.push { plain := String.Pos.Raw.extract s bstarts[k]! bends[k]!, length := ends[k]! - starts[k]!,
                          spans := perLine[k]!, style := t.style, justify := t.justify, overflow := t.overflow }
  if !allowBlank && s.endsWith "\n" then lines := lines.pop
  return lines

/-- `t.render(console, end="")` (rich `Text.render`); a direct pass when the spans are sorted and
do not overlap (the usual case for highlighted code), else the general algorithm. -/
def renderLine (t : Text) (c : Console) : Array Segment := Id.run do
  if t.spans.isEmpty then return #[Segment.plain t.plain]
  let mut prev := 0
  for sp in t.spans do
    if sp.start < prev || sp.stop < sp.start then return t.renderWith c ""
    prev := sp.stop
  if prev > t.length then return t.renderWith c ""
  let base := c.getStyle t.style
  let s := t.plain
  let ascii := isAsciiLen s t.length
  let mut out : Array Segment := Array.mkEmpty (2 * t.spans.size + 1)
  let mut pos := 0
  let mut bpos : String.Pos.Raw := ⟨0⟩
  let byteAt (from_ : String.Pos.Raw) (n : Nat) (target : Nat) : String.Pos.Raw :=
    if ascii then ⟨target⟩ else charToByte s (target - n) from_
  for sp in t.spans do
    if sp.start > pos then
      let b := byteAt bpos pos sp.start
      out := out.push ⟨String.Pos.Raw.extract s bpos b, some base, none⟩
      pos := sp.start
      bpos := b
    if sp.stop > sp.start then
      let b := byteAt bpos pos sp.stop
      out := out.push ⟨String.Pos.Raw.extract s bpos b, some (base ++ c.getStyle sp.style), none⟩
      pos := sp.stop
      bpos := b
  if pos < t.length then
    out := out.push ⟨String.Pos.Raw.extract s bpos s.rawEndPos, some base, none⟩
  return out

/-- Append `(content, style)` tokens (rich `Text.append_tokens`; `none` = no style). -/
private def appendTokens (text : Text) (toks : Array (String × Option Style)) : Text := Id.run do
  let mut plain := text.plain
  let mut spans := text.spans
  let mut off := text.length
  for (v, st) in toks do
    let v := stripControlCodes v
    let len := v.length
    plain := plain ++ v
    if let some st := st then
      if !st.isNull then spans := spans.push ⟨off, off + len, .style st⟩
    off := off + len
  return { text with plain, length := off, spans }

/-- rich `Syntax.highlight`: highlight code to a `Text`. -/
def highlight (s : Syntax) (code : String) (lineRange : Option (Option Nat × Option Nat) := none) : Text :=
  let baseStyle := s.getBaseStyle
  let justify : JustifyMethod := if baseStyle.transparentBackground then .default else .left
  let text := Text.new "" (style := .style baseStyle) (justify := some justify) (tabSize := some s.tabSize)
    (noWrap := some (!s.wordWrap))
  let getStyle := s.theme.getStyleForToken
  let lexer := s.getLexer.getD s.defaultLexer
  let toks := lexer.getTokens code
  let text := match lineRange with
    | some (lineStart, lineEnd) => Id.run do
      let lt := lineTokenize toks
      let mut out : Array (String × Option Style) := #[]
      let mut lineNo := 0
      let ls := match lineStart with | some l => if l == 0 then 0 else l - 1 | none => 0
      let mut i := 0
      while lineNo < ls && i < lt.size do
        let (_, v) := lt[i]!
        out := out.push (v, none)
        if v.endsWith "\n" then lineNo := lineNo + 1
        i := i + 1
      while i < lt.size do
        let (t, v) := lt[i]!
        out := out.push (v, some (getStyle t))
        i := i + 1
        if v.endsWith "\n" then
          lineNo := lineNo + 1
          match lineEnd with
          | some e => if e != 0 && lineNo ≥ e then break
          | none => pure ()
      appendTokens text out
    | none => appendTokens text (toks.map fun (t, v) => (v, some (getStyle t)))
  let text := match s.backgroundColor with
    | some c => text.stylize (.name s!"on {c}")
    | none => text
  if s.stylizedRanges.isEmpty then text else s.applyStylizedRanges text

/-- rich `_get_line_numbers_color`. -/
def getLineNumbersColor (s : Syntax) (blend : Float := 0.3) : Color :=
  let bgStyle := s.theme.getBackgroundStyle ++ s.backgroundStyle
  match bgStyle.bgcolor with
  | none => Color.default
  | some bg =>
    if bg.isSystemDefined then Color.default else
    match (s.theme.getStyleForToken Token.Text).color with
    | none => Color.default
    | some fg =>
      if fg.isSystemDefined then fg
      else Color.fromTriplet (blendRgb bg.getTruecolor fg.getTruecolor blend)

/-- rich `_numbers_column_width`. -/
def numbersColumnWidth (s : Syntax) : Nat :=
  if s.lineNumbers then
    (toString (s.startLine + (s.code.toList.filter (· == '\n')).length)).length + NUMBERS_COLUMN_DEFAULT_PADDING
  else 0

/-- rich `_get_number_styles`: (background, number, highlighted number) styles. -/
def getNumberStyles (s : Syntax) (c : Console) : Style × Style × Style :=
  let bgStyle := s.getBaseStyle
  if bgStyle.transparentBackground then (Style.null, Style.new (dim := some true), Style.null)
  else if c.colorSystem == some .eightBit || c.colorSystem == some .truecolor then
    let textStyle := s.theme.getStyleForToken Token.Text
    let number := Style.chain [bgStyle, textStyle, Style.new (color := some s.getLineNumbersColor), s.backgroundStyle]
    let hl := Style.chain [bgStyle, textStyle,
      Style.new (bold := some true) (color := some (s.getLineNumbersColor 0.9)), s.backgroundStyle]
    (bgStyle, number, hl)
  else
    (bgStyle, bgStyle ++ Style.new (dim := some true), bgStyle ++ Style.new (dim := some false))

/-- rich `Syntax.__rich_measure__`. -/
def measure (s : Syntax) (_c : Console) (_o : ConsoleOptions) : Measurement :=
  let padding := s.padding.left + s.padding.right
  let ncw := s.numbersColumnWidth
  match s.codeWidth with
  | some w => ⟨ncw, w + ncw + padding + 1⟩
  | none =>
    let lines := Rich.splitLines s.code
    let width := ncw + padding + lines.foldl (fun acc l => max acc (Rich.cellLen l)) 0
    ⟨ncw, if s.lineNumbers then width + 1 else width⟩

/-- Python 3.14 `textwrap.dedent`. -/
def textwrapDedent (text : String) : String :=
  let lines := text.splitOn "\n"
  let isSpace (l : String) := !l.isEmpty && l.all isPySpace
  let nonBlank := lines.filter fun l => !l.isEmpty && !isSpace l
  let lt (a b : String) : Bool := compare a.toList b.toList == .lt
  match nonBlank with
  | [] => "\n".intercalate (lines.map fun l => if isSpace l then "" else l)
  | first :: rest =>
    let l1 := rest.foldl (fun m l => if lt l m then l else m) first
    let l2 := rest.foldl (fun m l => if lt m l then l else m) first
    let c1 := l1.toList.toArray
    let c2 := l2.toList.toArray
    let margin := Id.run do
      let mut m := 0
      for i in [0:c1.size] do
        m := i
        let c := c1[i]!
        if c2[i]? != some c || !(c == ' ' || c == '\t') then break
      return m
    "\n".intercalate (lines.map fun l => if isSpace l then "" else Rich.sliceFrom l margin)

/-- rich `_process_code`: (ends on newline, processed code). -/
def processCode (s : Syntax) (code : String) : Bool × String :=
  let endsOnNl := code.endsWith "\n"
  let processed := if endsOnNl then code else code ++ "\n"
  let processed := if s.dedent then textwrapDedent processed else processed
  (endsOnNl, Pygments.expandTabs processed s.tabSize)

/-- rich `_get_syntax`. -/
def getSyntax (s : Syntax) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let baseStyle := s.getBaseStyle
  let transparent := baseStyle.transparentBackground
  let horizontalPadding := s.padding.left + s.padding.right
  let ncw := s.numbersColumnWidth
  let codeWidth : Int := match s.codeWidth with
    | some w => w
    | none => (if s.lineNumbers then (o.maxWidth : Int) - ncw - 1 else o.maxWidth) - horizontalPadding
  let codeWidth := (max 0 codeWidth).toNat
  let (endsOnNl, processed) := s.processCode s.code
  let mut text := s.highlight processed s.lineRange
  if !s.lineNumbers && !s.wordWrap && s.lineRange.isNone then
    if !endsOnNl then text := text.removeSuffix "\n"
    let style := baseStyle ++ s.theme.getStyleForToken Token.Comment ++ Style.new (dim := some true) ++
      s.backgroundStyle
    if s.indentGuides && !o.asciiOnly then
      text := text.withIndentGuides (some s.tabSize) (style := .style style)
      text := { text with overflow := some .crop }
    if style.transparentBackground then
      return c.render (.text text) (some (o.update (width := some codeWidth)))
    else
      let lines := c.renderLines (.text text)
        (some (o.update (width := some codeWidth) (height := some none) (justify := some (some .left))))
        (style := some s.backgroundStyle) (pad := true) (newLines := true)
      return lines.flatten
  let (startLine, endLine) := s.lineRange.getD (none, none)
  let lineOffset := match startLine with
    | some l => if l == 0 then 0 else l - 1
    | none => 0
  let mut lines := splitNewlines text endsOnNl
  if s.lineRange.isSome then
    if lineOffset > lines.size then return #[]
    lines := lines.extract lineOffset (endLine.getD lines.size)
  if s.indentGuides && !o.asciiOnly then
    let style := baseStyle ++ s.theme.getStyleForToken Token.Comment ++ Style.new (dim := some true) ++
      s.backgroundStyle
    lines := ((Text.new "\n").join lines |>.withIndentGuides (some s.tabSize)
      (style := .style (style ++ Style.new (italic := some false)))).split "\n" (allowBlank := true) |>.lines
  let renderOptions := o.update (width := some codeWidth)
  let linePointer := if o.legacyWindows then "> " else "❱ "
  let (bgStyle, numberStyle, hlNumberStyle) := s.getNumberStyles c
  let mut out : Array Segment := #[]
  let mut lineNo := s.startLine + lineOffset
  for line in lines do
    let wrappedLines : Array (Array Segment) :=
      if s.wordWrap then
        c.renderLines (.text line) (some (renderOptions.update (height := some none) (justify := some (some .left))))
          (style := some bgStyle) (pad := !transparent)
      else
        let segments := renderLine line c
        if o.noWrap == some true then #[segments]
        else #[Segment.adjustLineLength segments renderOptions.maxWidth (style := some bgStyle) (pad := !transparent)]
    if s.lineNumbers then
      let leftPad : Segment := ⟨"".pushn ' ' (ncw + 1), some bgStyle, none⟩
      let mut first := true
      for wrapped in wrappedLines do
        if first then
          let num := toString lineNo
          let lineColumn := "".pushn ' ' (ncw - 2 - num.length) ++ num ++ " "
          if s.highlightLines.contains lineNo then
            out := out.push ⟨linePointer, some (Style.new (color := some (Color.parse! "red"))), none⟩
            out := out.push ⟨lineColumn, some hlNumberStyle, none⟩
          else
            out := out.push ⟨"  ", some hlNumberStyle, none⟩
            out := out.push ⟨lineColumn, some numberStyle, none⟩
          first := false
        else out := out.push leftPad
        out := out ++ wrapped
        out := out.push Segment.line
    else
      for wrapped in wrappedLines do
        out := out ++ wrapped
        out := out.push Segment.line
    lineNo := lineNo + 1
  return out

/-- rich `Syntax.__rich_console__`. -/
def render (s : Syntax) (c : Console) (o : ConsoleOptions) : Array Segment :=
  let segments : Segments := { segments := s.getSyntax c o }
  let p := s.padding
  if p.top + p.right + p.bottom + p.left > 0 then
    c.renderChild (Padding.new segments p (style := .style s.getBaseStyle)) o
  else c.renderChild segments o

def toRenderable (s : Syntax) : Renderable := .custom { render := s.render, measure := some s.measure }
instance : ToRenderable Syntax := ⟨toRenderable⟩
instance : Coe Syntax Renderable := ⟨toRenderable⟩

end Syntax
end Rich
