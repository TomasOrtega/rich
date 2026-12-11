/-!
# Measurement

Minimum and maximum widths of a renderable (rich `measure.py`).
-/

namespace Rich

/-- The minimum and maximum number of cells a renderable needs. -/
structure Measurement where
  minimum : Nat
  maximum : Nat
  deriving BEq, Repr, Inhabited

namespace Measurement
def span (m : Measurement) : Nat := m.maximum - m.minimum
def normalize (m : Measurement) : Measurement :=
  let mn := min m.minimum m.maximum
  ⟨mn, max mn m.maximum⟩
def withMaximum (m : Measurement) (width : Nat) : Measurement := ⟨min m.minimum width, min m.maximum width⟩
def withMinimum (m : Measurement) (width : Nat) : Measurement := ⟨max m.minimum width, max m.maximum width⟩
def clamp (m : Measurement) (minWidth : Option Nat := none) (maxWidth : Option Nat := none) : Measurement :=
  let m := match minWidth with | some w => m.withMinimum w | none => m
  match maxWidth with | some w => m.withMaximum w | none => m
end Measurement

end Rich
