import tests.Harness
import Rich.Scope

namespace Tests.Parity.Scope
open Rich

def SCOPE : Array (String × PyValue) := #[
  ("zeta", toPretty (1 : Nat)), ("__name__", toPretty "__main__"), ("Alpha", toPretty [1, 2, 3]),
  ("beta", .dict #[(toPretty "k", .tuple #[toPretty (1 : Nat), toPretty (2 : Nat)]),
    (toPretty "s", toPretty ("".pushn 'x' 30))]),
  ("_private", .none), ("__doc__", .none), ("gamma", toPretty (3.5 : Float)), ("name", toPretty "rich")]

def cases : Array Case := #[
  { name := "scope_basic", width := 60, run := fun c => c.print (renderScope SCOPE (title := some "locals")) },
  { name := "scope_options", width := 40, run := fun c => do
      c.print (renderScope SCOPE (sortKeys := false))
      c.print (renderScope SCOPE (title := some "[b]limited") (maxLength := some 2) (maxString := some 5)
        (indentGuides := true))
      c.print (renderScope #[] (title := some "empty")) }
]

end Tests.Parity.Scope
