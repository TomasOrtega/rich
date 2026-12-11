import Rich
open Rich

namespace Docs.Columns

-- docs:start
def run (console : Console) : IO Unit := do
  let planets := ["Mercury", "Venus", "Earth", "Mars", "Jupiter", "Saturn", "Uranus",
    "Neptune"]
  let cards := planets.map fun p => Panel.fit s!"[bold]{p}[/]\n{p.length} letters"
  console.print (Columns.new cards)
  let items := (List.range 24).map fun i => s!"item {i}"
  console.print (Columns.new items (equal := true) (expand := true))
-- docs:end

end Docs.Columns
