import Rich.PyFloat
import Rich.PyNumber

/-!
# File sizes (rich `filesize.py`)

Human-readable file sizes in decimal (SI) units, as used by progress bars:

```lean
#eval Rich.FileSize.decimal 30000          -- "30.0 kB"
#eval Rich.FileSize.decimal 1234567 2 ""   -- "1.23MB"
#eval Rich.FileSize.pickUnitAndSuffix 3500000 ["bytes", "kB", "MB", "GB"] 1000  -- (1000000, "MB")
```

The value is `base * size / unit` computed as Python's true division (correctly rounded), then
formatted like `'{:,.{precision}f}'`.
-/

namespace Rich.FileSize

/-- Python `f'{size:,}'` for an int. -/
def groupInt (size : Int) : String :=
  (if size < 0 then "-" else "") ++ PyFloat.groupThousands (toString size.natAbs)

/-- Convert a size to a string with the first suffix whose unit exceeds it (rich
`filesize._to_str`). Suffixes start at `base^2`… as in rich (`"kB"` is `base^1`). -/
def toStr (size : Int) (suffixes : List String) (base : Nat) (precision : Nat := 1)
    (separator : String := " ") : String := Id.run do
  if size == 1 then return "1 byte"
  if size < base then return s!"{groupInt size} bytes"
  let mut unit := base ^ 2
  let mut suffix := suffixes.headD ""
  let mut i := 2
  for s in suffixes do
    unit := base ^ i
    suffix := s
    if size < unit then break
    i := i + 1
  let value := PyNumber.ratToFloat (size < 0) (base * size.natAbs) unit
  return PyFloat.formatF value precision (grouping := true) ++ separator ++ suffix

/-- The unit and suffix for a size: the largest `base^i` with `size < base^(i+1)`
(rich `filesize.pick_unit_and_suffix`). -/
def pickUnitAndSuffix (size : Int) (suffixes : List String) (base : Nat) : Nat × String := Id.run do
  let mut unit := 1
  let mut suffix := suffixes.headD ""
  let mut i := 0
  for s in suffixes do
    unit := base ^ i
    suffix := s
    if size < unit * base then break
    i := i + 1
  return (unit, suffix)

/-- Decimal (SI, powers of 1000) suffixes used by `decimal`. -/
def decimalSuffixes : List String := ["kB", "MB", "GB", "TB", "PB", "EB", "ZB", "YB"]

/-- A size in bytes as a human-readable string in powers of 1000, e.g. `"1.2 MB"`
(rich `filesize.decimal`). -/
def decimal (size : Int) (precision : Nat := 1) (separator : String := " ") : String :=
  toStr size decimalSuffixes 1000 precision separator

end Rich.FileSize
