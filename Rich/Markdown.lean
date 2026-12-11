import Rich.Console
import Rich.Containers
import Rich.Table
import Rich.Rule
import Rich.Box
import Rich.Syntax
import Rich.MarkdownIt

/-!
# Markdown (rich `markdown.py`)

`Markdown` renders Markdown source to the terminal, exactly as rich does:

```lean
c.print (Markdown.new "# Title\n\nSome *emphasis* and `code`.")
c.print (Markdown.new src (codeTheme := "ansi_dark") (hyperlinks := false)
  (inlineCodeLexer := some "python"))
```

The source is parsed with `Rich.MarkdownIt` (a port of markdown-it-py with the same token stream
as `MarkdownIt().enable("strikethrough").enable("table")`), and the tokens are turned into
elements by the same algorithm as rich's `Markdown.__rich_console__`: the `_flatten_tokens`
walk, the `MarkdownContext` style stack and element stack, and the `new_line` bookkeeping that
decides where blank lines go.

## Elements

rich's `MarkdownElement` class hierarchy (mutable objects) becomes the inductive
`MarkdownElement`, with one constructor per element class and the instance state as
constructor fields. The methods (`create`, `on_enter`, `on_text`, `on_leave`,
`on_child_close`, `__rich_console__`) are functions that return the updated element and
context instead of mutating them. Python's `TextElement` base class has no constructor of its
own: its behaviour (enter a style, collect text, leave the style) is shared by `paragraph`,
`heading`, `codeBlock`, `blockQuote`, `listItem`, `link` and `imageItem`.

Like rich, an image (`![alt](src)`) is rendered as soon as it is parsed, before the
paragraph that contains it, and a stray `</kbd>` pops a style from the stack.

## Differences from Python

* Python's `Markdown.elements` dict (which a subclass can override to plug in custom element
  classes) is the fixed function `MarkdownElement.create`.
* rich raises `IndexError` when a stray `</kbd>` empties the style stack; `StyleStack.pop`
  keeps the base style instead, so rendering continues.
* Hyperlink ids are derived from the URL rather than random (as everywhere in this port).
-/

namespace Rich
open Rich.MarkdownIt (Token)

/-- A `Markdown` renderable (rich `Markdown`). Build it with `Markdown.new`, which parses the
source once. -/
structure Markdown where
  /-- The Markdown source. -/
  markup : String
  /-- Pygments theme for code blocks. -/
  codeTheme : SyntaxThemeSpec := .name "monokai"
  /-- Justification of paragraphs (`none` = left). -/
  justify : Option JustifyMethod := none
  /-- Base style for the whole document. -/
  style : StyleLike := "none"
  /-- Render links as terminal hyperlinks (otherwise `text (url)`). -/
  hyperlinks : Bool := true
  /-- Lexer used to highlight inline code (`none` = no highlighting). -/
  inlineCodeLexer : Option LexerSpec := none
  /-- Theme for inline code highlighting (rich: `inline_code_theme or code_theme`). -/
  inlineCodeTheme : SyntaxThemeSpec := .name "monokai"
  /-- The parsed token stream (rich `Markdown.parsed`). -/
  parsed : Array Token := #[]

/-- A Markdown element (rich `MarkdownElement` and its subclasses). The fields are the
instance attributes of the Python class. -/
inductive MarkdownElement where
  /-- rich `UnknownElement`: an ignored token (e.g. `html_block`). -/
  | unknown
  /-- rich `Paragraph`. -/
  | paragraph (justify : JustifyMethod) (style : Style) (text : Text)
  /-- rich `Heading` (`tag` is `"h1"` … `"h6"`). -/
  | heading (tag : String) (text : Text)
  /-- rich `CodeBlock` (fenced or indented code). -/
  | codeBlock (lexerName : String) (theme : SyntaxThemeSpec) (style : Style) (text : Text)
  /-- rich `BlockQuote`. -/
  | blockQuote (style : Style) (text : Text) (elements : Array MarkdownElement)
  /-- rich `HorizontalRule`. -/
  | horizontalRule
  /-- rich `TableElement`. -/
  | tableElement (header : Option MarkdownElement) (body : Option MarkdownElement)
  /-- rich `TableHeaderElement`. -/
  | tableHeaderElement (row : Option MarkdownElement)
  /-- rich `TableBodyElement`. -/
  | tableBodyElement (rows : Array MarkdownElement)
  /-- rich `TableRowElement`. -/
  | tableRowElement (cells : Array MarkdownElement)
  /-- rich `TableDataElement` (a `th` or `td` cell). -/
  | tableDataElement (justify : JustifyMethod) (content : Text)
  /-- rich `ListElement` (`listType` is `"bullet_list_open"` or `"ordered_list_open"`). -/
  | listElement (listType : String) (listStart : Option Nat) (items : Array MarkdownElement)
  /-- rich `ListItem`. -/
  | listItem (style : Style) (text : Text) (elements : Array MarkdownElement)
  /-- rich `Link` (only used when hyperlinks are off). -/
  | link (text : Text) (href : String)
  /-- rich `ImageItem`. -/
  | imageItem (destination : String) (hyperlinks : Bool) (link : Option String) (style : Style)
      (text : Text)
  deriving Inhabited

/-- rich `MarkdownContext`: the state shared by the elements while tokens are processed. -/
structure MarkdownContext where
  console : Console
  options : ConsoleOptions
  styleStack : StyleStack
  /-- The element stack (rich `Stack[MarkdownElement]`); the top is the last element. -/
  stack : Array MarkdownElement := #[]
  /-- Highlighter for inline code (rich `_syntax`). -/
  inlineSyntax : Option Syntax := none

private def nonEmpty? (s : String) : Option String := if s.isEmpty then none else some s

/-- Python `x or y` for optional strings (an empty string is falsy). -/
private def orElse (a : Option String) (b : Option String) : Option String :=
  match a with
  | some s => if s.isEmpty then b else some s
  | none => b

/-- Python `needle in haystack` for strings. -/
private def containsStr (haystack needle : String) : Bool :=
  (haystack.splitOn needle).length > 1

namespace MarkdownContext

/-- rich `MarkdownContext(console, options, style, inline_code_lexer, inline_code_theme)`. -/
def new (console : Console) (options : ConsoleOptions) (style : Style)
    (inlineCodeLexer : Option LexerSpec := none)
    (inlineCodeTheme : SyntaxThemeSpec := .name "monokai") : MarkdownContext :=
  { console, options, styleStack := StyleStack.new style,
    inlineSyntax := inlineCodeLexer.map fun l => Syntax.new "" l (theme := inlineCodeTheme) }

/-- rich `MarkdownContext.current_style`. -/
@[inline] def currentStyle (ctx : MarkdownContext) : Style := ctx.styleStack.current

/-- rich `enter_style`: push a style (resolved with default `"none"`); returns the new
current style. -/
def enterStyle (ctx : MarkdownContext) (styleName : StyleLike) : MarkdownContext × Style :=
  let style := ctx.console.getStyle styleName (default := some "none")
  let styleStack := ctx.styleStack.push style
  ({ ctx with styleStack }, styleStack.current)

/-- rich `leave_style`: pop a style; returns the new current style. -/
def leaveStyle (ctx : MarkdownContext) : MarkdownContext × Style :=
  let styleStack := ctx.styleStack.pop
  ({ ctx with styleStack }, styleStack.current)

/-- Apply `f` to the top element (taking it out of the stack so it is updated in place). -/
@[inline] def modifyTop (ctx : MarkdownContext) (f : MarkdownElement → MarkdownElement) : MarkdownContext :=
  let stack := ctx.stack
  let ctx := { ctx with stack := #[] }
  match stack.back? with
  | none => { ctx with stack }
  | some top =>
    let stack := stack.pop
    { ctx with stack := stack.push (f top) }

/-- Push an element on the element stack. -/
@[inline] def push (ctx : MarkdownContext) (e : MarkdownElement) : MarkdownContext :=
  let stack := ctx.stack
  let ctx := { ctx with stack := #[] }
  { ctx with stack := stack.push e }

/-- Pop the top element from the element stack. -/
@[inline] def pop (ctx : MarkdownContext) : MarkdownContext × Option MarkdownElement :=
  let stack := ctx.stack
  let ctx := { ctx with stack := #[] }
  match stack.back? with
  | none => ({ ctx with stack }, none)
  | some top => ({ ctx with stack := stack.pop }, some top)

end MarkdownContext

namespace MarkdownElement

/-- rich `MarkdownElement.new_line`: emit a blank line before the next rendered element. -/
def newLine : MarkdownElement → Bool
  | .horizontalRule | .imageItem .. => false
  | _ => true

private def emptyLeftText : Text := Text.new "" (justify := some .left)

/-- rich `TableDataElement.create`: the justification from the cell's `style` attribute. -/
def tableDataJustify (token : Token) : JustifyMethod :=
  -- Python: `str(token.attrs.get("style")) or ""`
  let style := (token.attrStr? "style").getD "None"
  if containsStr style "text-align:right" then .right
  else if containsStr style "text-align:center" then .center
  else if containsStr style "text-align:left" then .left
  else .default

/-- rich `Link.create`. -/
def createLink (token : Token) : MarkdownElement :=
  .link (Text.new token.content) ((token.attrStr? "href").getD "#")

/-- rich `Markdown.elements[token.type].create(markdown, token)` (`UnknownElement` for token
types without an element class). -/
def create (md : Markdown) (token : Token) : MarkdownElement :=
  match token.type with
  | "paragraph_open" => .paragraph (md.justify.getD .left) Style.null emptyLeftText
  | "heading_open" => .heading token.tag (Text.new "")
  | "fence" | "code_block" =>
    let lexerName := (token.info.splitOn " ").headD ""
    .codeBlock (if lexerName.isEmpty then "text" else lexerName) md.codeTheme Style.null emptyLeftText
  | "blockquote_open" => .blockQuote Style.null emptyLeftText #[]
  | "hr" => .horizontalRule
  | "bullet_list_open" | "ordered_list_open" =>
    let start := match token.attrGet? "start" with
      | some (.int n) => n
      | some (.str s) => s.toNat?.getD 1
      | none => 1
    .listElement token.type (some start) #[]
  | "list_item_open" => .listItem Style.null emptyLeftText #[]
  | "image" => .imageItem ((token.attrStr? "src").getD "") md.hyperlinks none Style.null emptyLeftText
  | "table_open" => .tableElement none none
  | "tbody_open" => .tableBodyElement #[]
  | "thead_open" => .tableHeaderElement none
  | "tr_open" => .tableRowElement #[]
  | "td_open" | "th_open" =>
    let justify := tableDataJustify token
    .tableDataElement justify (Text.new "" (justify := some justify))
  | _ => .unknown

/-- rich `on_enter`. Text elements push their style (`TextElement.on_enter`). -/
def onEnter (e : MarkdownElement) (ctx : MarkdownContext) : MarkdownElement × MarkdownContext :=
  match e with
  | .paragraph justify _ _ =>
    let (ctx, style) := ctx.enterStyle "markdown.paragraph"
    (.paragraph justify style emptyLeftText, ctx)
  | .heading tag _ =>
    let (ctx, _) := ctx.enterStyle (.name s!"markdown.{tag}")
    (.heading tag (Text.new ""), ctx)
  | .codeBlock lexerName theme _ _ =>
    let (ctx, style) := ctx.enterStyle "markdown.code_block"
    (.codeBlock lexerName theme style emptyLeftText, ctx)
  | .blockQuote _ _ elements =>
    let (ctx, style) := ctx.enterStyle "markdown.block_quote"
    (.blockQuote style emptyLeftText elements, ctx)
  | .listItem _ _ elements =>
    let (ctx, style) := ctx.enterStyle "markdown.item"
    (.listItem style emptyLeftText elements, ctx)
  | .imageItem destination hyperlinks _ _ _ =>
    let lnk := ctx.currentStyle.link
    let (ctx, style) := ctx.enterStyle "none"
    (.imageItem destination hyperlinks lnk style emptyLeftText, ctx)
  | e => (e, ctx)

/-- Append text to an element's text (rich `TextElement.on_text` / `Text.append`): a string is
styled with the current style, a `Text` keeps its own styles. -/
@[inline] private def appendTo (t : Text) (style : Style) (text : TextType) : Text :=
  match text with
  | .str s => t.appendStr s (.style style)
  | .text other => t.appendText other

/-- rich `on_text`; `style` is the context's current style. -/
def onText (e : MarkdownElement) (style : Style) (text : TextType) : MarkdownElement :=
  match e with
  | .paragraph j st t => .paragraph j st (appendTo t style text)
  | .heading tag t => .heading tag (appendTo t style text)
  | .codeBlock l th st t => .codeBlock l th st (appendTo t style text)
  | .blockQuote st t els => .blockQuote st (appendTo t style text) els
  | .listItem st t els => .listItem st (appendTo t style text) els
  | .link t href => .link (appendTo t style text) href
  | .imageItem d h l st t => .imageItem d h l st (appendTo t style text)
  | .tableDataElement j content => .tableDataElement j (appendTo content style text)
  | e => e

/-- rich `on_leave`: text elements pop their style. -/
def onLeave (e : MarkdownElement) (ctx : MarkdownContext) : MarkdownContext :=
  match e with
  | .paragraph .. | .heading .. | .codeBlock .. | .blockQuote .. | .listItem .. | .link ..
  | .imageItem .. => ctx.leaveStyle.1
  | _ => ctx

/-- rich `on_child_close`: containers collect the child and return `false` (don't render it
now); other elements return `true`. -/
def onChildClose (e : MarkdownElement) (child : MarkdownElement) : MarkdownElement × Bool :=
  match e with
  | .blockQuote st t els => (.blockQuote st t (els.push child), false)
  | .listItem st t els => (.listItem st t (els.push child), false)
  | .listElement ty start items => (.listElement ty start (items.push child), false)
  | .tableElement header body =>
    match child with
    | .tableHeaderElement .. => (.tableElement (some child) body, false)
    | .tableBodyElement .. => (.tableElement header (some child), false)
    | _ => (e, false)  -- rich raises "Couldn't process markdown table."
  | .tableHeaderElement _ => (.tableHeaderElement (some child), false)
  | .tableBodyElement rows => (.tableBodyElement (rows.push child), false)
  | .tableRowElement cells => (.tableRowElement (cells.push child), false)
  | e => (e, true)

/-- `self.destination.strip("/").rsplit("/", 1)[-1]`. -/
private def lastPathPart (s : String) : String :=
  let cs := s.toList.dropWhile (· == '/') |>.reverse |>.dropWhile (· == '/')
  String.ofList (cs.takeWhile (· != '/')).reverse

/-- Python `str.rjust(width)`. -/
private def rjust (s : String) (width : Nat) : String :=
  "".pushn ' ' (width - s.length) ++ s

mutual

/-- rich `__rich_console__` of each element. -/
partial def render (e : MarkdownElement) (c : Console) (o : ConsoleOptions) : Array Segment :=
  match e with
  | .paragraph justify _ text => c.renderChild (.text { text with justify := some justify }) o
  | .heading tag text =>
    let justify : JustifyMethod := if tag == "h1" then .center else .left
    c.renderChild (.text { text with justify := some justify }) o
  | .codeBlock lexerName theme _ text =>
    let code := rstrip text.plain
    c.renderChild (Syntax.new code (.name lexerName) theme (wordWrap := true) (padding := 1)).toRenderable o
  | .blockQuote style _ elements =>
    let renderOptions := o.update (width := some (o.maxWidth - 4))
    let lines := c.renderLines (renderables elements) (some renderOptions) (style := some style)
    let padding := Segment.styled "▌ " style
    lines.foldl (init := Array.mkEmpty (lines.size * 4)) fun out line =>
      (out.push padding ++ line).push Segment.line
  | .horizontalRule =>
    let style := c.getStyle "markdown.hr" (default := some "none")
    c.renderChild (Rule.new (style := .style style) (characters := "-")).toRenderable o ++
      c.renderChild (.text (Text.new "")) o
  | .tableElement header body =>
    let table := Table.new (box := some Box.SIMPLE) (padEdge := false) (style := "markdown.table.border")
      (showEdge := true) (collapsePadding := true)
    let table := match header with
      | some (.tableHeaderElement (some (.tableRowElement cells))) =>
        cells.foldl (init := table) fun (table : Table) (cell : MarkdownElement) =>
          match cell with
          | .tableDataElement _ content =>
            table.addColumn (header := Cell.of (content.stylize "markdown.table.header"))
          | _ => table
      | _ => table
    let table := match body with
      | some (.tableBodyElement rows) =>
        rows.foldl (init := table) fun (table : Table) (row : MarkdownElement) =>
          match row with
          | .tableRowElement cells =>
            table.addRow (cells.toList.map fun (cell : MarkdownElement) => match cell with
              | .tableDataElement _ content => some (Cell.of content)
              | _ => some (Cell.of (Text.new "")))
          | _ => table
      | _ => table
    c.renderChild table.toRenderable o
  | .listElement listType listStart items =>
    if listType == "bullet_list_open" then
      items.foldl (init := #[]) fun out item => out ++ renderBullet item c o
    else
      let number := listStart.getD 1
      let lastNumber := number + items.size
      (items.zipIdx).foldl (init := #[]) fun out (item, index) =>
        out ++ renderNumber item c o (number + index) lastNumber
  | .imageItem destination hyperlinks lnk _ text =>
    let linkStyle := Style.new (link := orElse lnk (nonEmpty? destination))
    let title := if text.length > 0 then text else Text.new (lastPathPart destination)
    let title := if hyperlinks then title.stylize (.style linkStyle) else title
    c.renderChild (.text (Text.assemble [.str "🌆 ", .text title, .str " "] (end_ := ""))) o
  | _ => #[]

/-- rich `Renderables(elements)`. -/
partial def renderables (elements : Array MarkdownElement) : Renderable :=
  (Renderables.mk (elements.map toRenderable)).toRenderable

/-- The element as a renderable (it has no `__rich_measure__`). -/
partial def toRenderable (e : MarkdownElement) : Renderable :=
  .custom { render := e.render, measure := none }

/-- rich `ListItem.render_bullet`. -/
partial def renderBullet (item : MarkdownElement) (c : Console) (o : ConsoleOptions) : Array Segment :=
  match item with
  | .listItem style _ elements =>
    let renderOptions := o.update (width := some (o.maxWidth - 3))
    let lines := c.renderLines (renderables elements) (some renderOptions) (style := some style)
    let bulletStyle := c.getStyle "markdown.item.bullet" (default := some "none")
    let bullet := Segment.styled " • " bulletStyle
    let padding := Segment.styled "   " bulletStyle
    (lines.zipIdx).foldl (init := Array.mkEmpty (lines.size * 4)) fun out (line, i) =>
      (out.push (if i == 0 then bullet else padding) ++ line).push Segment.line
  | _ => #[]

/-- rich `ListItem.render_number`. -/
partial def renderNumber (item : MarkdownElement) (c : Console) (o : ConsoleOptions) (number lastNumber : Nat) :
    Array Segment :=
  match item with
  | .listItem style _ elements =>
    let numberWidth := (toString lastNumber).length + 2
    let renderOptions := o.update (width := some (o.maxWidth - numberWidth))
    let lines := c.renderLines (renderables elements) (some renderOptions) (style := some style)
    let numberStyle := c.getStyle "markdown.item.number" (default := some "none")
    let padding := Segment.styled ("".pushn ' ' numberWidth) numberStyle
    let numeral := Segment.styled (rjust (toString number) (numberWidth - 1) ++ " ") numberStyle
    (lines.zipIdx).foldl (init := Array.mkEmpty (lines.size * 4)) fun out (line, i) =>
      (out.push (if i == 0 then numeral else padding) ++ line).push Segment.line
  | _ => #[]

end

instance : ToRenderable MarkdownElement := ⟨toRenderable⟩

end MarkdownElement

namespace MarkdownContext

/-- rich `MarkdownContext.on_text`: send text to the top element, highlighting inline code
when an inline code lexer is set. -/
def onText (ctx : MarkdownContext) (text : String) (nodeType : String) : MarkdownContext :=
  let style := ctx.currentStyle
  match ctx.inlineSyntax with
  | some syn =>
    if nodeType == "fence" || nodeType == "code_inline" then
      let highlighted := (syn.highlight text).rstrip
      let t := Text.assemble [.text highlighted] (style := .style style)
      ctx.modifyTop (·.onText style (.text t))
    else ctx.modifyTop (·.onText style (.str text))
  | none => ctx.modifyTop (·.onText style (.str text))

end MarkdownContext

namespace Markdown

/-- rich `Markdown.inlines`: tags rendered by pushing a `markdown.<tag>` style. -/
def inlines : Array String := #["em", "strong", "code", "s"]

/-- rich `Markdown(markup, code_theme, justify, style, hyperlinks, inline_code_lexer,
inline_code_theme)`. -/
def new (markup : String) (codeTheme : SyntaxThemeSpec := .name "monokai")
    (justify : Option JustifyMethod := none) (style : StyleLike := "none") (hyperlinks := true)
    (inlineCodeLexer : Option LexerSpec := none) (inlineCodeTheme : Option SyntaxThemeSpec := none) :
    Markdown :=
  let inlineCodeTheme := match inlineCodeTheme with
    | some (.name "") | none => codeTheme
    | some t => t
  { markup, codeTheme, justify, style, hyperlinks, inlineCodeLexer, inlineCodeTheme,
    parsed := MarkdownIt.parse markup }

/-- rich `Markdown._flatten_tokens`: inline tokens are replaced by their children, except
images and fences. -/
partial def flattenTokens (tokens : Array Token) (acc : Array Token := #[]) : Array Token :=
  tokens.foldl (init := acc) fun acc token =>
    let isFence := token.type == "fence"
    let isImage := token.tag == "img"
    match token.children with
    | some children =>
      if !children.isEmpty && !(isImage || isFence) then flattenTokens children acc
      else acc.push token
    | none => acc.push token

/-- `context.stack.top.on_child_close(context, element)` if the stack is not empty
(`true` if it is). -/
private def childClose (ctx : MarkdownContext) (element : MarkdownElement) : MarkdownContext × Bool :=
  let stack := ctx.stack
  let ctx := { ctx with stack := #[] }
  match stack.back? with
  | none => ({ ctx with stack }, true)
  | some top =>
    let stack := stack.pop
    let (top, shouldRender) := top.onChildClose element
    ({ ctx with stack := stack.push top }, shouldRender)

/-- rich `Markdown.__rich_console__`. -/
def render (md : Markdown) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let style := c.getStyle md.style (default := some "none")
  let options := o.update (height := some none)
  let mut ctx := MarkdownContext.new c options style md.inlineCodeLexer md.inlineCodeTheme
  let mut newLine := false
  let mut out : Array Segment := #[]
  for token in flattenTokens md.parsed do
    let nodeType := token.type
    let tag := token.tag
    let entering := token.nesting == 1
    let exiting := token.nesting == -1
    let selfClosing := token.nesting == 0
    if nodeType == "text" then
      ctx := ctx.onText token.content nodeType
    else if nodeType == "hardbreak" then
      ctx := ctx.onText "\n" nodeType
    else if nodeType == "softbreak" then
      ctx := ctx.onText " " nodeType
    else if nodeType == "link_open" then
      let href := (token.attrStr? "href").getD ""
      if md.hyperlinks then
        let linkStyle := c.getStyle "markdown.link_url" (default := some "none") ++
          Style.new (link := nonEmpty? href)
        ctx := (ctx.enterStyle (.style linkStyle)).1
      else
        ctx := ctx.push (MarkdownElement.createLink token)
    else if nodeType == "html_inline" then
      if token.content == "<kbd>" then
        let kbdStyle := c.getStyle "markdown.kbd" (default := some "bold")
        ctx := (ctx.enterStyle (.style kbdStyle)).1
      else if token.content == "</kbd>" then
        ctx := ctx.leaveStyle.1
      else
        continue
    else if nodeType == "link_close" then
      if md.hyperlinks then
        ctx := ctx.leaveStyle.1
      else
        let (ctx', element) := ctx.pop
        ctx := ctx'
        if let some (.link text href) := element then
          let linkStyle := c.getStyle "markdown.link" (default := some "none")
          ctx := (ctx.enterStyle (.style linkStyle)).1
          ctx := ctx.onText text.plain nodeType
          ctx := ctx.leaveStyle.1
          ctx := ctx.onText " (" nodeType
          let linkUrlStyle := c.getStyle "markdown.link_url" (default := some "none")
          ctx := (ctx.enterStyle (.style linkUrlStyle)).1
          ctx := ctx.onText href nodeType
          ctx := ctx.leaveStyle.1
          ctx := ctx.onText ")" nodeType
    else if inlines.contains tag && nodeType != "fence" && nodeType != "code_block" then
      if entering then
        ctx := (ctx.enterStyle (.name s!"markdown.{tag}")).1
      else if exiting then
        ctx := ctx.leaveStyle.1
      else
        ctx := (ctx.enterStyle (.name s!"markdown.{tag}")).1
        if !token.content.isEmpty then
          ctx := ctx.onText token.content nodeType
        ctx := ctx.leaveStyle.1
    else
      let element := MarkdownElement.create md token
      if entering then
        let (element, ctx') := element.onEnter ctx
        ctx := ctx'.push element
      else if exiting then
        let (ctx', popped) := ctx.pop
        ctx := ctx'
        if let some element := popped then
          let (ctx', shouldRender) := childClose ctx element
          ctx := ctx'
          if shouldRender then
            if newLine then out := out.push Segment.line
            out := out ++ c.render element.toRenderable (some ctx.options)
          ctx := element.onLeave ctx
          newLine := element.newLine
      else if selfClosing then
        let (element, ctx') := element.onEnter ctx
        ctx := ctx'
        let element := element.onText ctx.currentStyle (.str token.content)
        let (ctx', shouldRender) := childClose ctx element
        ctx := ctx'
        if shouldRender then
          if newLine && nodeType != "inline" then out := out.push Segment.line
          out := out ++ c.render element.toRenderable (some ctx.options)
        ctx := element.onLeave ctx
        newLine := element.newLine
  return out

/-- A `Markdown` has no `__rich_measure__`: it measures as `(0, max_width)`. -/
def toRenderable (md : Markdown) : Renderable := .custom { render := md.render, measure := none }
instance : ToRenderable Markdown := ⟨toRenderable⟩
instance : Coe Markdown Renderable := ⟨toRenderable⟩

end Markdown
end Rich
