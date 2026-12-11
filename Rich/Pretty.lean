import Rich.Repr
import Rich.Console
import Rich.Ansi

/-!
# Pretty printing (rich `pretty.py`)

`prettyRepr x` formats a value (anything with a `ToPretty` instance, see `Rich.Repr`) the way
rich's `pretty_repr` does: containers are expanded one level at a time until each line fits
in `maxWidth`. `Pretty` is the renderable (highlighted with `ReprHighlighter`, optional
indent guides), and `pprint` prints a value.

```lean
structure Point where
  x : Int
  y : Int
deriving ToPretty        -- needs `import Rich.ReprDerive`; or write the instance by hand

#eval IO.println (prettyRepr [Point.mk 1 2, Point.mk 3 4] (maxWidth := 24))
-- [
--     Point(x=1, y=2),
--     Point(x=3, y=4)
-- ]

def main : IO Unit := do
  let console ← Console.new
  console.print (Pretty.new (#[1, 2, 3], "four") (indentGuides := true))
  pprint [("a", 1.5), ("b", 2.0)]
```

The algorithm (`Pretty.Node`, `Pretty.Line`, `Pretty.traverse`, `Pretty.Node.render`) is a
direct port of rich's `Node`, `_Line`, `traverse` and `Node.render`, so line breaking,
`max_length`/`max_string`/`max_depth` truncation and tuple/namedtuple details match rich.

Not ported: `pretty.install` (the Python REPL display hook) and the IPython integration.
-/

namespace Rich

/-- A node in the tree of a value being pretty-printed (rich `pretty.Node`). -/
structure Pretty.Node where
  keyRepr : String := ""
  valueRepr : String := ""
  openBrace : String := ""
  closeBrace : String := ""
  empty : String := ""
  last : Bool := false
  isTuple : Bool := false
  isNamedtuple : Bool := false
  children : Option (Array Pretty.Node) := none
  keySeparator : String := ": "
  separator : String := ", "
  deriving Inhabited

namespace Pretty.Node

/-- Add the cell lengths of the node's tokens (rich `iter_tokens`) to `total`, failing as soon
as the sum exceeds `max` (rich `check_length`). -/
partial def fitTokens (n : Node) (total max : Int) : Option Int := do
  let step (t : Int) (s : String) : Option Int :=
    let t := t + cellLen s
    if t > max then none else some t
  let mut t := total
  if !n.keyRepr.isEmpty then
    t ← step t n.keyRepr
    t ← step t n.keySeparator
  if !n.valueRepr.isEmpty then
    t ← step t n.valueRepr
  else if let some cs := n.children then
    if !cs.isEmpty then
      t ← step t n.openBrace
      if n.isTuple && !n.isNamedtuple && cs.size == 1 then
        t ← cs[0]!.fitTokens t max
        t ← step t ","
      else
        for c in cs do
          t ← c.fitTokens t max
          if !c.last then t ← step t n.separator
      t ← step t n.closeBrace
    else
      t ← step t n.empty
  return t

/-- Check the node's tokens fit in `maxLength` after `startLength` cells (rich `check_length`). -/
def checkLength (n : Node) (startLength maxLength : Int) : Bool :=
  (n.fitTokens startLength maxLength).isSome

/-- Append the node's one-line repr to `out` (rich `Node.__str__`). -/
partial def writeTo (n : Node) (out : String) : String := Id.run do
  let mut out := out
  if !n.keyRepr.isEmpty then out := out ++ n.keyRepr ++ n.keySeparator
  if !n.valueRepr.isEmpty then return out ++ n.valueRepr
  match n.children with
  | none => return out
  | some cs =>
    if cs.isEmpty then return out ++ n.empty
    out := out ++ n.openBrace
    if n.isTuple && !n.isNamedtuple && cs.size == 1 then
      out := cs[0]!.writeTo out ++ ","
    else
      for c in cs do
        out := c.writeTo out
        if !c.last then out := out ++ n.separator
    return out ++ n.closeBrace

/-- The node's repr on one line (rich `str(node)`). -/
def toStr (n : Node) : String := n.writeTo ""

instance : ToString Node := ⟨toStr⟩

end Pretty.Node

/-- A line of pretty-printed output, possibly holding a node to expand (rich `pretty._Line`). -/
structure Pretty.Line where
  isRoot : Bool := false
  node : Option Pretty.Node := none
  text : String := ""
  suffix : String := ""
  whitespace : String := ""
  last : Bool := false
  deriving Inhabited

namespace Pretty.Line

/-- Can the line be expanded? (rich `_Line.expandable`) -/
def expandable (l : Line) : Bool :=
  match l.node with
  | some n => match n.children with
    | some cs => !cs.isEmpty
    | none => false
  | none => false

/-- Does the line fit in `maxLength` cells? (rich `_Line.check_length`) -/
def checkLength (l : Line) (maxLength : Int) : Bool :=
  let start : Int := l.whitespace.length + cellLen l.text + cellLen l.suffix
  match l.node with
  | some n => n.checkLength start maxLength
  | none => true

/-- Expand the line's node into an opening line, one line per child and a closing line
(rich `_Line.expand`). -/
def expand (l : Line) (indentSize : Nat) : Array Line := Id.run do
  let some node := l.node | return #[l]
  let children := node.children.getD #[]
  let ws := l.whitespace
  let first : Line :=
    if !node.keyRepr.isEmpty then { text := node.keyRepr ++ node.keySeparator ++ node.openBrace, whitespace := ws }
    else { text := node.openBrace, whitespace := ws }
  let childWs := ws ++ String.spaces indentSize
  let tupleOfOne := node.isTuple && children.size == 1
  let mut out := #[first]
  for (last, child) in loopLast children do
    let separator := if tupleOfOne then "," else node.separator
    out := out.push { node := some child, whitespace := childWs, suffix := separator,
                      last := last && !tupleOfOne }
  out := out.push { text := node.closeBrace, whitespace := ws, suffix := l.suffix, last := l.last }
  return out

/-- The line as text (rich `_Line.__str__`). -/
def toStr (l : Line) : String :=
  let base := l.whitespace ++ l.text
  let base := match l.node with
    | some n => n.writeTo base
    | none => base
  if l.last then base else base ++ rstrip l.suffix

instance : ToString Line := ⟨toStr⟩

end Pretty.Line

namespace Pretty.Node

private partial def renderLine (maxWidth : Int) (indentSize : Nat) (expandAll : Bool)
    (line : Line) (acc : Array String) : Array String :=
  if line.expandable && (expandAll || !line.checkLength maxWidth) then
    (line.expand indentSize).foldl (fun acc l => renderLine maxWidth indentSize expandAll l acc) acc
  else acc.push line.toStr

/-- Render the node, expanding containers until lines fit `maxWidth` (rich `Node.render`). -/
def render (n : Node) (maxWidth : Int := 80) (indentSize : Nat := 4) (expandAll := false) : String :=
  "\n".intercalate (renderLine maxWidth indentSize expandAll { node := some n, isRoot := true } #[]).toList

end Pretty.Node

namespace Pretty

/-- rich's `to_repr` inside `traverse`: `repr()`, with strings and bytes longer than
`maxString` truncated as `'abc'+3`. -/
def toRepr (maxString : Option Nat) (obj : PyValue) : String :=
  match maxString, obj with
  | some ms, .str s =>
    let n := s.length
    if n > ms then PyRepr.pyStrRepr (sliceL s n 0 ms) ++ "+" ++ toString (n - ms) else obj.repr
  | some ms, .bytes b =>
    if b.size > ms then PyValue.bytesRepr (b.extract 0 ms) ++ "+" ++ toString (b.size - ms) else obj.repr
  | _, _ => obj.repr

private def isTupleV : PyValue → Bool
  | .tuple _ => true
  | _ => false

private def isNamedtupleV : PyValue → Bool
  | .namedtuple _ _ => true
  | _ => false

private partial def traverseAux (maxLength maxString maxDepth : Option Nat) (obj : PyValue)
    (root : Bool) (depth : Nat) : Node :=
  let reached : Bool := match maxDepth with
    | some m => decide (depth ≥ m)
    | none => false
  let child (v : PyValue) : Node := traverseAux maxLength maxString maxDepth v false (depth + 1)
  let keyed (fields : Array (String × PyValue)) : Array Node :=
    (loopLast fields).map fun (last, (k, v)) => { child v with last, keyRepr := k, keySeparator := "=" }
  let seqNode (o c e : String) (xs : Array PyValue) : Node :=
    if reached then { valueRepr := o ++ "..." ++ c }
    else if !xs.isEmpty then
      let n := xs.size
      let take := match maxLength with
        | some m => min m n
        | none => n
      let children := (xs.extract 0 take).mapIdx fun i x => { child x with last := i + 1 == n }
      let children := if take < n then children.push { valueRepr := s!"... +{n - take}", last := true } else children
      { openBrace := o, closeBrace := c, children := some children, last := root }
    else { empty := e, children := some #[], last := root }
  let mapNode (o c e : String) (kvs : Array (PyValue × PyValue)) : Node :=
    if reached then { valueRepr := o ++ "..." ++ c }
    else if !kvs.isEmpty then
      let n := kvs.size
      let take := match maxLength with
        | some m => min m n
        | none => n
      let children := (kvs.extract 0 take).mapIdx fun i (k, v) =>
        { child v with keyRepr := toRepr maxString k, last := i + 1 == n }
      let children := if take < n then children.push { valueRepr := s!"... +{n - take}", last := true } else children
      { openBrace := o, closeBrace := c, children := some children, last := root }
    else { empty := e, children := some #[], last := root }
  let node : Node := match obj with
    | .richRepr name args angular =>
      let args : Array (Option String × PyValue) := args.filterMap fun
        | .kwDefault k v d => if PyValue.pyEq d v then none else some (some k, v)
        | .kw k v => some (some k, v)
        | .pos v => some (none, v)
      if !args.isEmpty then
        if reached then { valueRepr := if angular then s!"<{name}...>" else s!"{name}(...)" }
        else
          let children := (loopLast args).map fun (last, (k, v)) =>
            match k with
            | some k => { child v with last, keyRepr := k, keySeparator := "=" }
            | none => { child v with last }
          if angular then
            { openBrace := s!"<{name} ", closeBrace := ">", children := some children, last := root, separator := " " }
          else { openBrace := s!"{name}(", closeBrace := ")", children := some children, last := root }
      else { valueRepr := if angular then s!"<{name}>" else s!"{name}()", children := some #[], last := root }
    | .attrs name fields =>
      if !fields.isEmpty then
        if reached then { valueRepr := s!"{name}(...)" }
        else { openBrace := s!"{name}(", closeBrace := ")", children := some (keyed fields), last := root }
      else { valueRepr := s!"{name}()", children := some #[], last := root }
    | .dataclass name fields =>
      if reached then { valueRepr := s!"{name}(...)" }
      else { openBrace := s!"{name}(", closeBrace := ")", children := some (keyed fields), last := root,
             empty := s!"{name}()" }
    | .namedtuple name fields =>
      if reached then { valueRepr := s!"{name}(...)" }
      else { openBrace := s!"{name}(", closeBrace := ")", children := some (keyed fields), empty := s!"{name}()" }
    | .list xs => seqNode "[" "]" "[]" xs
    | .tuple xs => seqNode "(" ")" "()" xs
    | .set xs => seqNode "{" "}" "set()" xs
    | .frozenset xs => seqNode "frozenset({" "})" "frozenset()" xs
    | .sequence o c e xs => seqNode o c e xs
    | .dict kvs => mapNode "{" "}" "{}" kvs
    | .mapping o c e kvs => mapNode o c e kvs
    | _ => { valueRepr := toRepr maxString obj, last := root }
  { node with isTuple := isTupleV obj, isNamedtuple := isNamedtupleV obj }

/-- Build the node tree of a value (rich `pretty.traverse`). -/
def traverse (obj : PyValue) (maxLength maxString maxDepth : Option Nat := none) : Node :=
  traverseAux maxLength maxString maxDepth obj true 0

end Pretty

/-- Pretty-format a value as rich's `pretty_repr` does: containers are expanded until each line
fits in `maxWidth` cells. -/
def prettyRepr [ToPretty α] (x : α) (maxWidth : Int := 80) (indentSize : Nat := 4)
    (maxLength maxString maxDepth : Option Nat := none) (expandAll := false) : String :=
  (Pretty.traverse (toPretty x) maxLength maxString maxDepth).render maxWidth indentSize expandAll

/-- A renderable that pretty-prints a value (rich `Pretty`). -/
structure Pretty where
  obj : PyValue
  /-- Highlighter for the repr; `none` uses `ReprHighlighter`. -/
  highlighter : Option Highlighter := none
  indentSize : Nat := 4
  justify : Option JustifyMethod := none
  overflow : Option OverflowMethod := none
  noWrap : Option Bool := some false
  indentGuides : Bool := false
  maxLength : Option Nat := none
  maxString : Option Nat := none
  maxDepth : Option Nat := none
  expandAll : Bool := false
  margin : Nat := 0
  insertLine : Bool := false
  deriving Inhabited

namespace Pretty

/-- Pretty-print any value with a `ToPretty` instance (rich `Pretty(obj, …)`). -/
def new [ToPretty α] (x : α) (highlighter : Option Highlighter := none) (indentSize : Nat := 4)
    (justify : Option JustifyMethod := none) (overflow : Option OverflowMethod := none)
    (noWrap : Option Bool := some false) (indentGuides := false)
    (maxLength maxString maxDepth : Option Nat := none) (expandAll := false) (margin : Nat := 0)
    (insertLine := false) : Pretty :=
  { obj := toPretty x, highlighter, indentSize, justify, overflow, noWrap, indentGuides, maxLength,
    maxString, maxDepth, expandAll, margin, insertLine }

/-- rich `Text.from_ansi` (see `Rich.Ansi`). -/
def textFromAnsi (s : String) (style : StyleLike := .none) (justify : Option JustifyMethod := none)
    (overflow : Option OverflowMethod := none) (noWrap : Option Bool := none) (end_ := "\n")
    (tabSize : Option Nat := some 8) : Text :=
  Text.fromAnsi s style justify overflow noWrap end_ tabSize

/-- The pretty repr as styled text (the body of rich `Pretty.__rich_console__`). -/
def toText (p : Pretty) (o : ConsoleOptions) : Text := Id.run do
  let prettyStr := prettyRepr p.obj (maxWidth := (o.maxWidth : Int) - p.margin) (indentSize := p.indentSize)
    (maxLength := p.maxLength) (maxString := p.maxString) (maxDepth := p.maxDepth) (expandAll := p.expandAll)
  let prettyText := textFromAnsi prettyStr (style := "pretty") (justify := p.justify <|> o.justify)
    (overflow := p.overflow <|> o.overflow) (noWrap := some (pickBool [p.noWrap, o.noWrap]))
  let mut prettyText :=
    if !prettyText.isEmpty then (p.highlighter.getD ReprHighlighter).apply prettyText
    else Text.new s!"{p.obj.typeRepr}.__repr__ returned empty string" (style := "dim italic")
  if p.indentGuides && !o.asciiOnly then
    prettyText := prettyText.withIndentGuides (some p.indentSize) (style := "repr.indent")
  return prettyText

/-- Render (rich `Pretty.__rich_console__`). -/
def render (p : Pretty) (c : Console) (o : ConsoleOptions) : Array Segment :=
  let t := p.toText o
  let blank := if p.insertLine && hasChar t.plain '\n' then c.renderChild (.str "") o else #[]
  blank ++ c.renderChild (.text t) o

/-- Measure (rich `Pretty.__rich_measure__`): the widest line of the repr at the maximum width. -/
def measure (p : Pretty) (_c : Console) (o : ConsoleOptions) : Measurement :=
  let prettyStr := prettyRepr p.obj (maxWidth := (o.maxWidth : Int)) (indentSize := p.indentSize)
    (maxLength := p.maxLength) (maxString := p.maxString) (maxDepth := p.maxDepth) (expandAll := p.expandAll)
  let w := if prettyStr.isEmpty then 0 else (splitLines prettyStr).foldl (fun m l => max m (cellLen l)) 0
  ⟨w, w⟩

def toRenderable (p : Pretty) : Renderable := .custom { render := p.render, measure := some p.measure }
instance : ToRenderable Pretty := ⟨toRenderable⟩
instance : Coe Pretty Renderable := ⟨toRenderable⟩

end Pretty

/-- Pretty-print a value to a console (rich `pprint`). Uses the global console if none is given. -/
def pprint [ToPretty α] (x : α) (console : Option Console := none) (indentGuides := true)
    (maxLength maxString maxDepth : Option Nat := none) (expandAll := false) : IO Unit := do
  let c ← match console with
    | some c => pure c
    | none => getConsole
  c.print (Pretty.new x (maxLength := maxLength) (maxString := maxString) (maxDepth := maxDepth)
    (indentGuides := indentGuides) (expandAll := expandAll) (overflow := some .ignore)) (softWrap := some true)

end Rich
