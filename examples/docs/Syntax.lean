import Rich
open Rich

namespace Docs.Syntax

-- docs:start
def code : String := "def fib : Nat → Nat
  | 0 => 0
  | 1 => 1
  | n + 2 => fib n + fib (n + 1)

#eval (List.range 8).map fib  -- [0, 1, 1, 2, 3, 5, 8, 13]"

def run (console : Console) : IO Unit := do
  let highlighted := Syntax.new code "lean4" (theme := .name "monokai") (lineNumbers := true)
  console.print highlighted
-- docs:end

end Docs.Syntax
