import Rich.Console
import Rich.PyRepr
import Rich.Export

/-!
# Rule

A horizontal line with an optional title (rich `rule.py`), and `Console.rule`.

```lean
console.print (Rule.new "Chapter 1")
console.rule "[bold red]Section" (align := .left)
```

Difference from Python: rich mutates a `Text` title while rendering (newlines replaced,
tabs expanded, truncated), so rendering the same `Rule` twice at different widths can give
different results in Python; here the title is never modified.
-/

namespace Rich

/-- A console renderable to draw a horizontal rule (rich `Rule`). -/
structure Rule where
  title : TextType := .str ""
  /-- Character(s) used to draw the line. -/
  characters : String := "─"
  style : StyleLike := "rule.line"
  /-- Character at the end of the rule (ignored when there is no title, as in rich). -/
  end_ : String := "\n"
  align : AlignMethod := .center
  deriving Inhabited

namespace Rule

/-- `Rule(title, characters=…, style=…, end=…, align=…)`, failing if `characters` has no width. -/
def new? (title : TextType := .str "") (characters := "─") (style : StyleLike := "rule.line")
    (end_ := "\n") (align : AlignMethod := .center) : Except String Rule :=
  if cellLen characters < 1 then .error "'characters' argument must have a cell width of at least 1"
  else .ok { title, characters, style, end_, align }

/-- `Rule(title, characters=…, style=…, end=…, align=…)`; panics if `characters` has no width. -/
def new (title : TextType := .str "") (characters := "─") (style : StyleLike := "rule.line")
    (end_ := "\n") (align : AlignMethod := .center) : Rule :=
  match new? title characters style end_ align with
  | .ok r => r
  | .error e => panic! e

private def styleLikeRepr : StyleLike → String
  | .name s => PyRepr.pyStrRepr s
  | .style s => s.pyRepr

/-- rich `Rule.__repr__`, e.g. `Rule('Title', '─')`. -/
def repr (r : Rule) : String :=
  let t := match r.title with
    | .str s => PyRepr.pyStrRepr s
    | .text t =>
      let spans := t.spans.toList.map fun (sp : Span) => s!"Span({sp.start}, {sp.stop}, {styleLikeRepr sp.style})"
      s!"<text {PyRepr.pyStrRepr t.plain} [{", ".intercalate spans}] {styleLikeRepr t.style}>"
  s!"Rule({t}, {PyRepr.pyStrRepr r.characters})"

/-- rich `Rule._rule_line` (note: uses `self.characters`, not the ASCII substitute). -/
private def ruleLine (r : Rule) (charsLen width : Nat) : Text :=
  let t := Text.new (strRepeat r.characters (width / charsLen + 1)) r.style
  let t := t.truncate width
  t.setPlain (setCellSize t.plain width)

/-- Render the rule (rich `Rule.__rich_console__`). -/
def render (r : Rule) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let width := o.maxWidth
  let characters : String := if o.asciiOnly && !r.characters.all (fun (ch : Char) => ch.toNat < 128) then "-" else r.characters
  let charsLen := max 1 (cellLen characters)
  if r.title.isEmpty then return c.renderChild (.text (r.ruleLine charsLen width)) o
  let titleText0 : Text := match r.title with
    | .text t => t
    | .str s => c.renderStr s "rule.text"
  let titleText := (titleText0.setPlain (titleText0.plain.replace "\n" " ")).expandTabs
  let requiredSpace := if r.align == .center then 4 else 2
  let truncateWidth := width - requiredSpace
  if truncateWidth == 0 then return c.renderChild (.text (r.ruleLine charsLen width)) o
  let mut ruleText := Text.new "" (end_ := r.end_)
  match r.align with
  | .center =>
    let titleText := titleText.truncate truncateWidth (overflow := some .ellipsis)
    let sideWidth := (width - cellLen titleText.plain) / 2
    let left := (Text.new (strRepeat characters (sideWidth / charsLen + 1))).truncate (sideWidth - 1)
    let rightLength := width - cellLen left.plain - cellLen titleText.plain
    let right := (Text.new (strRepeat characters (sideWidth / charsLen + 1))).truncate rightLength
    ruleText := ruleText.appendStr (left.plain ++ " ") r.style
    ruleText := ruleText.appendText titleText
    ruleText := ruleText.appendStr (" " ++ right.plain) r.style
  | .left =>
    let titleText := titleText.truncate truncateWidth (overflow := some .ellipsis)
    ruleText := ruleText.appendText titleText
    ruleText := ruleText.appendStr " "
    ruleText := ruleText.appendStr (strRepeat characters (width - ruleText.cellLen)) r.style
  | .right =>
    let titleText := titleText.truncate truncateWidth (overflow := some .ellipsis)
    ruleText := ruleText.appendStr (strRepeat characters (width - titleText.cellLen - 1)) r.style
    ruleText := ruleText.appendStr " "
    ruleText := ruleText.appendText titleText
  ruleText := ruleText.setPlain (setCellSize ruleText.plain width)
  return c.renderChild (.text ruleText) o

/-- rich `Rule.__rich_measure__`. -/
def measure (_ : Rule) (_ : Console) (_ : ConsoleOptions) : Measurement := ⟨1, 1⟩

def toRenderable (r : Rule) : Renderable := .custom { render := r.render, measure := some r.measure }
instance : ToRenderable Rule := ⟨toRenderable⟩
instance : Coe Rule Renderable := ⟨toRenderable⟩

end Rule

namespace Console

/-- Draw a line with an optional centered title (rich `Console.rule`). -/
def rule (c : Console) (title : TextType := .str "") (characters := "─") (style : StyleLike := "rule.line")
    (align : AlignMethod := .center) : IO Unit :=
  c.print (Rule.new title characters style (align := align))

end Console
end Rich
