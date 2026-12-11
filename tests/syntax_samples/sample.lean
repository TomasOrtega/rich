/-- A doc comment -/
namespace Demo

structure Point where
  x : Nat
  y : Nat := 0
  deriving Repr

def Point.add (p q : Point) : Point := ⟨p.x + q.x, p.y + q.y⟩

theorem add_comm' (a b : Nat) : a + b = b + a := by
  simp [Nat.add_comm]

-- line comment
instance : ToString Point where
  toString p := s!"({p.x}, {p.y})"

#eval (Point.add ⟨1, 2⟩ ⟨3, 4⟩).x
example : ∀ n : Nat, n ≥ 0 := fun n => Nat.zero_le n
def f (x : Float) : Float := 2.5 * x + 0x1F.toFloat
end Demo
