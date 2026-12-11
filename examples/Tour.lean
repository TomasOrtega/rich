import Rich
import Rich.ReprDerive

/-! `lake exe rich-tour`: the tour from `docs/guide.md`, runnable. -/

open Rich

structure Planet where
  name : String
  moons : List String
  massKg : Float
  habitable : Bool := false
deriving ToPretty

def main : IO Unit := do
  let console ← Console.new
  -- Markup, emoji and highlighting
  console.print "Hello, [bold magenta]World[/bold magenta]! :vampire: 42 'strings' https://lean-lang.org"
  console.rule "[bold red]Tables"
  -- Tables
  let mut table := Table.new (title := "Star Wars Movies")
  table := table.addColumn "Released" (style := "cyan") (noWrap := true)
  table := table.addColumn "Title" (style := "magenta")
  table := table.addColumn "Box Office" (justify := .right) (style := "green")
  table := table.addRowOf ["Dec 20, 2019", "Star Wars: The Rise of Skywalker", "$952,110,690"]
  table := table.addRowOf ["May 25, 2018", "Solo: A Star Wars Story", "$393,151,347"]
  table := table.addRowOf ["Dec 15, 2017", "Star Wars Ep. V111: The Last Jedi", "$1,332,539,889"]
  console.print table
  -- Panels, trees and columns
  console.print (Panel.fit "[bold yellow]Hi, I'm a Panel" (borderStyle := "red"))
  let tree := (Tree.new "[bold]Rich")
    |>.add "Renderables" (build := fun t => t.add "Table" |>.add "Panel" |>.add "Tree")
    |>.add "Live displays" (build := (·.add "Progress" |>.add "Status"))
  console.print tree
  console.print (Columns.new ((List.range 12).map fun i => s!"item {i}"))
  -- Syntax highlighting and Markdown
  console.print (Syntax.new "def hello(name: str) -> str:\n    return f\"Hello {name}\"" "python"
    (lineNumbers := true))
  console.print (Markdown.new "# Markdown\n\n*Rich* renders **Markdown**, including `code` and\n\n- lists\n- tables")
  -- Pretty printing (with `deriving ToPretty`) and JSON
  console.print (Pretty.new [Planet.mk "Earth" ["Moon"] 5.972e24 true, { name := "Mars", moons := ["Phobos", "Deimos"], massKg := 6.417e23 }])
  console.printJson (some "{\"name\": \"rich\", \"lean\": true, \"version\": [4, 33]}")
  -- Progress bars
  for _ in track (List.range 20) (description := "Processing...") (console := some console) do
    IO.sleep 20
