import Rich
open Rich

namespace Docs.Trees

-- docs:start
def run (console : Console) : IO Unit := do
  let tree := (Tree.new "[bold]rich")
    |>.add "[green]Rich/" (build := fun t => t
      |>.add "Console.lean" |>.add "Table.lean" |>.add "Tree.lean")
    |>.add "[green]examples/" (build := fun t => t
      |>.add "Demo.lean" |>.add "Tour.lean")
    |>.add "[blue]README.md"
    |>.add "[blue]lakefile.lean"
  console.print tree
-- docs:end

end Docs.Trees
