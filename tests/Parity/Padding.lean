import tests.Harness
import Rich.Padding

namespace Tests.Parity.Padding
open Rich

def cases : Array Case := #[
  { name := "padding_basic", width := 30, run := fun c => do
      c.print (Padding.new "Hello, World" 1)
      c.print (Padding.new "Hello" ((1, 4) : Nat × Nat))
      c.print (Padding.new "Hello" ((0, 1, 2, 3) : Nat × Nat × Nat × Nat) (style := "on blue")) },
  { name := "padding_noexpand", width := 30, run := fun c => do
      c.print (Padding.new "Hi there" 2 (expand := false) (style := "red on white"))
      c.print (Padding.indent "Indented text that wraps around the narrow width" 6) },
  { name := "padding_nested", width := 24, run := fun c => do
      c.print (Padding.new (Padding.new (Text.new "Nested [not markup]" (style := "bold")) ((1, 2) : Nat × Nat)
        (style := "on red")) 1)
      c.print (Padding.new ("".pushn 'x' 40) ((0, 3) : Nat × Nat))
      c.print (Padding.new "" 1 (style := "on green")) }
]

end Tests.Parity.Padding
