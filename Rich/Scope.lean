import Rich.Panel
import Rich.Table
import Rich.Pretty

/-!
# Scope

Port of `rich.scope.render_scope`: render a mapping of names to values (e.g. a frame's
locals) as a panel of `name = value` rows.
-/

namespace Rich

/-- rich `render_scope`. Keys starting with `__` come first; with `sortKeys` the rest are
ordered case-insensitively (a stable sort, as in Python). -/
def renderScope (scope : Array (String × PyValue)) (title : Option TextType := none) (sortKeys := true)
    (indentGuides := false) (maxLength maxString maxDepth : Option Nat := none)
    (overflow : Option OverflowMethod := none) : Renderable := Id.run do
  let mut table := Table.grid (padding := ⟨0, 1, 0, 1⟩)
  table := table.addColumn (justify := .right)
  let items :=
    if sortKeys then
      let indexed := scope.mapIdx fun i kv => (i, kv)
      let key (k : String) : Bool × String := (!k.startsWith "__", k.toLower)
      let lt (a b : Nat × String × PyValue) : Bool :=
        let ka := key a.2.1
        let kb := key b.2.1
        if ka.1 != kb.1 then (!ka.1 && kb.1)
        else if ka.2 != kb.2 then ka.2 < kb.2
        else a.1 < b.1
      (indexed.qsort lt).map (·.2)
    else scope
  for (k, v) in items do
    let keyText := Text.assemble [.styled k (if k.startsWith "__" then "scope.key.special" else "scope.key"),
      .styled " =" "scope.equals"]
    let pretty := Pretty.new v (highlighter := some ReprHighlighter) (indentGuides := indentGuides)
      (maxLength := maxLength) (maxString := maxString) (maxDepth := maxDepth) (overflow := overflow)
    table := table.addRow [some (keyText : Cell), some ((pretty : Renderable) : Cell)]
  return Panel.fit table (title := title) (borderStyle := "scope.border") (padding := ⟨0, 1, 0, 1⟩)

end Rich
