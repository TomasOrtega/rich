import tests.Harness
import Rich.FileSize

namespace Tests.Parity.FileSize
open Rich

/-! Mirrors tests/gen/filesize.py. -/

def SIZES : List Int := [0, 1, 2, 999, 1000, 1001, 1050, 1250, 1350, 1450, 1499, 1500, 1550, 1949, 1950, 999949,
  999950, 999999, 1000000, 123456789, 10 ^ 9, 10 ^ 12 - 1, 10 ^ 15, 10 ^ 18 + 5 * 10 ^ 16, 10 ^ 21, 10 ^ 24,
  10 ^ 27, 10 ^ 30, 2 ^ 64, 2 ^ 100, -5, -1000000, 7777777777777]

def cases : Array Case := #[
  { name := "filesize_decimal", run := fun c => do
      for s in SIZES do c.print (Text.new (FileSize.decimal s)) },
  { name := "filesize_options", run := fun c => do
      for s in SIZES do
        c.print (Text.new (" | ".intercalate [FileSize.decimal s (precision := 0), FileSize.decimal s (precision := 2),
          FileSize.decimal s (precision := 3) (separator := ""), FileSize.decimal s (separator := "_")])) },
  { name := "filesize_pick_unit", run := fun c => do
      for s in SIZES do
        let (u1, s1) := FileSize.pickUnitAndSuffix s ["bytes", "kB", "MB", "GB", "TB"] 1000
        let (u2, s2) := FileSize.pickUnitAndSuffix s ["bytes", "KiB", "MiB", "GiB"] 1024
        c.print (Text.new s!"{s} {u1} {s1} {u2} {s2}")
      c.print (Text.new (FileSize.toStr 5000 ["KiB", "MiB"] 1024))
      c.print (Text.new (FileSize.toStr 5000000 ["KiB", "MiB"] 1024 (precision := 2)))
      c.print (Text.new (FileSize.toStr 1023 ["KiB", "MiB"] 1024)) }
]

end Tests.Parity.FileSize
