import Rich
open Rich

namespace Docs.Tables

-- docs:start
def run (console : Console) : IO Unit := do
  let mut table := Table.new (title := "Star Wars Movies")
  table := table.addColumn "Released" (style := "cyan") (noWrap := true)
  table := table.addColumn "Title" (style := "magenta")
  table := table.addColumn "Box Office" (justify := .right) (style := "green")
  let rows := [
    ["Dec 20, 2019", "Star Wars: The Rise of Skywalker", "$952,110,690"],
    ["May 25, 2018", "Solo: A Star Wars Story", "$393,151,347"],
    ["Dec 15, 2017", "Star Wars Ep. VIII: The Last Jedi", "$1,332,539,889"],
    ["Dec 16, 2016", "Rogue One: A Star Wars Story", "$1,332,439,889"]]
  for row in rows do
    table := table.addRowOf row
  console.print table
-- docs:end

end Docs.Tables
