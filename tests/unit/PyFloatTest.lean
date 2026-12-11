import Rich.PyFloat
open Rich.PyFloat
def main (args : List String) : IO UInt32 := do
  let lines := (← IO.FS.readFile args[0]!).splitOn "\n" |>.filter (· ≠ "")
  let mut bad := 0
  for l in lines do
    let f := (l.splitOn "\t").toArray
    let x := Float.ofBits f[0]!.toNat!.toUInt64
    let got := #[pyRepr x, formatG x, formatG x 3, formatF x 2, formatF x 1 true, formatF x 0, formatE x 4, formatG x 17]
    for i in [0:8] do
      if got[i]! != f[i+1]! then
        bad := bad + 1
        if bad < 15 then IO.println s!"{f[1]!} col {i}: want {f[i+1]!} got {got[i]!}"
  IO.println s!"{lines.length} values, {bad} mismatches"
  return if bad == 0 then 0 else 1
