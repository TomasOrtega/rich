import tests.Harness
import Rich.Demo

namespace Tests.Parity.Demo
open Rich

def cases : Array Case := #[
  { name := "demo_test_card", width := 100, run := fun c => c.print Demo.makeTestCard },
  { name := "demo_test_card_narrow", width := 60, colorSystem := some "256",
    run := fun c => c.print Demo.makeTestCard }
]

end Tests.Parity.Demo
