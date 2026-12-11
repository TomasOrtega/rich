import Rich.Console

/-!
# Tree

A renderable for tree structures with guide lines (rich `tree.py`).

Python builds trees by mutation (`child = tree.add("label")`). Trees here are immutable
values, so build them bottom-up or use `add` with a `build` function for the new child:

```lean
let tree := (Tree.new "Root")
  |>.add "Fruit" (build := fun t => t.add "Apple" |>.add "Banana")
  |>.add "Vegetables" (guideStyle := some "bold") (build := fun t => t.add "Carrot")
  |>.addTree (Tree.new "Prebuilt subtree" (style := "italic"))
console.print tree
```

A child created with `add` inherits the parent's `style` and `guideStyle` unless given, as in
rich. Guides are ASCII when the console encoding isn't UTF, heavy when the guide style is bold,
double when it is `underline2`, and always thin on legacy Windows consoles.
-/

namespace Rich

/-- A tree renderable (rich `Tree`). -/
structure Tree where
  label : Renderable
  style : StyleLike := "tree"
  guideStyle : StyleLike := "tree.line"
  children : Array Tree := #[]
  expanded : Bool := true
  highlight : Bool := false
  hideRoot : Bool := false

instance : Inhabited Tree := ⟨{ label := .str "" }⟩

namespace Tree

/-- ASCII guides: space, continue, fork, end (rich `Tree.ASCII_GUIDES`). -/
def ASCII_GUIDES : Array String := #["    ", "|   ", "+-- ", "`-- "]
/-- Thin, heavy and double guides (rich `Tree.TREE_GUIDES`). -/
def TREE_GUIDES : Array (Array String) := #[
  #["    ", "│   ", "├── ", "└── "],
  #["    ", "┃   ", "┣━━ ", "┗━━ "],
  #["    ", "║   ", "╠══ ", "╚══ "]]

/-- Create a tree (rich `Tree(label, style=…, guide_style=…, expanded=…, highlight=…, hide_root=…)`). -/
def new [ToRenderable α] (label : α) (style : StyleLike := "tree") (guideStyle : StyleLike := "tree.line")
    (expanded := true) (highlight := false) (hideRoot := false) : Tree :=
  { label := ToRenderable.toRenderable label, style, guideStyle, expanded, highlight, hideRoot }

/-- A new child node of `t` (not yet attached), inheriting style and guide style unless
given, as rich's `Tree.add` creates it. -/
def child [ToRenderable α] (t : Tree) (label : α) (style : Option StyleLike := none)
    (guideStyle : Option StyleLike := none) (expanded := true) (highlight : Option Bool := some false) : Tree :=
  { label := ToRenderable.toRenderable label, style := style.getD t.style,
    guideStyle := guideStyle.getD t.guideStyle, expanded, highlight := highlight.getD t.highlight }

/-- Add a child (rich `Tree.add`) and return the updated tree. `build` is applied to the new
child before it is attached, so nested trees can be built inline. -/
def add [ToRenderable α] (t : Tree) (label : α) (style : Option StyleLike := none)
    (guideStyle : Option StyleLike := none) (expanded := true) (highlight : Option Bool := some false)
    (build : Tree → Tree := id) : Tree :=
  { t with children := t.children.push (build (t.child label style guideStyle expanded highlight)) }

/-- Attach an already built subtree. -/
def addTree (t : Tree) (sub : Tree) : Tree := { t with children := t.children.push sub }

/-- Attach several subtrees. -/
def addTrees (t : Tree) (subs : Array Tree) : Tree := { t with children := t.children ++ subs }

/-- Replace the last child with `f` applied to it (handy for building deep trees step by step). -/
def modifyLast (t : Tree) (f : Tree → Tree) : Tree :=
  if t.children.isEmpty then t else { t with children := t.children.modify (t.children.size - 1) f }

private def SPACE : Nat := 0
private def CONTINUE : Nat := 1
private def FORK : Nat := 2
private def END : Nat := 3

private def setBack (xs : Array Segment) (x : Segment) : Array Segment :=
  if xs.isEmpty then xs else xs.set! (xs.size - 1) x

private def backStyle (xs : Array Segment) : Style :=
  match xs.back? with
  | some s => s.style.getD Style.null
  | none => Style.null

/-- Render the tree (rich `Tree.__rich_console__`). -/
def render (t : Tree) (c : Console) (o : ConsoleOptions) : Array Segment := Id.run do
  let makeGuide (index : Nat) (style : Style) : Segment :=
    let line :=
      if o.asciiOnly then ASCII_GUIDES[index]!
      else
        let guide := if style.has .bold then 1 else if style.has .underline2 then 2 else 0
        (TREE_GUIDES[if o.legacyWindows then 0 else guide]!)[index]!
    ⟨line, some style, none⟩
  let guideStyle0 := c.getStyle t.guideStyle (default := some "")
  let mut levels : Array Segment := #[makeGuide CONTINUE guideStyle0]
  let mut stack : Array (Array Tree × Nat) := #[(#[t], 0)]
  let mut guideStyleStack := StyleStack.new (c.getStyle t.guideStyle)
  let mut styleStack := StyleStack.new (c.getStyle t.style)
  let removeGuideStyles := Style.new (bold := some false) (underline2 := some false)
  let mut depth := 0
  let mut out : Array Segment := #[]
  while !stack.isEmpty do
    let (nodes, i) := stack.back!
    stack := stack.pop
    if h : i < nodes.size then
      let node := nodes[i]
      let last := i + 1 == nodes.size
      stack := stack.push (nodes, i + 1)
      if last then levels := setBack levels (makeGuide END (backStyle levels))
      let guideStyle := guideStyleStack.current ++ c.getStyle node.guideStyle
      let style := styleStack.current ++ c.getStyle node.style
      let mut pre := levels.extract (if t.hideRoot then 2 else 1) levels.size
      let preWidth := pre.foldl (fun acc s => acc + s.cellLength) 0
      let lines := c.renderLines (Styled.toRenderable ⟨node.label, .style style⟩)
        (some (o.update (width := some (o.maxWidth - preWidth)) (highlight := some (some t.highlight))
          (height := some none))) (pad := o.justify.isSome)
      if !(depth == 0 && t.hideRoot) then
        let mut first := true
        for line in lines do
          if !pre.isEmpty then
            out := out ++ Segment.applyStyle pre (some style.backgroundStyle) (some removeGuideStyles)
          out := out ++ line
          out := out.push Segment.line
          if first && !pre.isEmpty then
            pre := setBack pre (makeGuide (if last then SPACE else CONTINUE) (backStyle pre))
          first := false
      if node.expanded && !node.children.isEmpty then
        levels := setBack levels (makeGuide (if last then SPACE else CONTINUE) (backStyle levels))
        levels := levels.push (makeGuide (if node.children.size == 1 then END else FORK) guideStyle)
        styleStack := styleStack.push (c.getStyle node.style)
        guideStyleStack := guideStyleStack.push (c.getStyle node.guideStyle)
        stack := stack.push (node.children, 0)
        depth := depth + 1
    else
      levels := levels.pop
      if !levels.isEmpty then
        levels := setBack levels (makeGuide FORK (backStyle levels))
        guideStyleStack := guideStyleStack.pop
        styleStack := styleStack.pop
  return out

private partial def measureGo (c : Console) (o : ConsoleOptions) (node : Tree) (level : Nat) (acc : Nat × Nat) :
    Nat × Nat :=
  let m := c.measure node.label (some o)
  let indent := level * 4
  let acc := (max (m.minimum + indent) acc.1, max (m.maximum + indent) acc.2)
  if node.expanded && !node.children.isEmpty then
    node.children.foldl (fun a ch => measureGo c o ch (level + 1) a) acc
  else acc

/-- Minimum and maximum width (rich `Tree.__rich_measure__`): label widths plus 4 cells per level. -/
def measure (t : Tree) (c : Console) (o : ConsoleOptions) : Measurement :=
  let (mn, mx) := measureGo c o t 0 (0, 0)
  ⟨mn, mx⟩

def toRenderable (t : Tree) : Renderable := .custom { render := t.render, measure := some t.measure }
instance : ToRenderable Tree := ⟨toRenderable⟩
instance : Coe Tree Renderable := ⟨toRenderable⟩

end Tree
end Rich
