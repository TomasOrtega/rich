import Rich.Layout
import Rich.Tree
import Rich.Table
import Rich.Pretty

/-!
# `Layout.tree`

rich's `Layout.tree` property: a `Tree` summarising a layout and its children, one row per
layout with the splitter icon and `Pretty(layout)` (dimmed when the layout is hidden).
-/

namespace Rich.Layout

/-- rich `Layout.__rich_repr__` as a value for `Pretty`. -/
def toPyValue (l : Layout) : PyValue :=
  .richRepr "Layout" #[RichArg.keyDefault "name" l.name (none : Option String),
    RichArg.keyDefault "size" l.size (none : Option Nat),
    RichArg.keyDefault "minimum_size" l.minimumSize 1, RichArg.keyDefault "ratio" l.ratio 1]

instance : ToPretty Layout := ⟨toPyValue⟩

private def summary (l : Layout) : Renderable :=
  let pretty : Renderable := Pretty.new l.toPyValue
  let text : Renderable := if l.visible then pretty else Styled.toRenderable ⟨pretty, "dim"⟩
  let table := (Table.grid (padding := ⟨0, 1, 0, 0⟩)).addRow [some (l.splitter.treeIcon : Cell), some (text : Cell)]
  table

private partial def addChildren (t : Tree) (l : Layout) : Tree :=
  l.children.foldl (init := t) fun t child =>
    t.add (summary child) (guideStyle := some (.name s!"layout.tree.{child.splitter.name}"))
      (build := fun sub => addChildren sub child)

/-- A tree view of the layout (rich `Layout.tree`). -/
def tree (l : Layout) : Tree :=
  addChildren (Tree.new (summary l) (guideStyle := .name s!"layout.tree.{l.splitter.name}") (highlight := true)) l

end Rich.Layout
