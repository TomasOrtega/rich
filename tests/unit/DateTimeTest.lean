import Rich.DateTime
open Rich
def main (args : List String) : IO UInt32 := do
  let lines := (← IO.FS.readFile args[0]!).splitOn "\n" |>.filter (· ≠ "")
  let mut bad := 0
  for l in lines do
    let f := (l.splitOn "\t").toArray
    if f[0]! == "TD" then
      let got := formatTimedelta f[1]!.toInt!
      if got != f[2]! then
        bad := bad + 1
        IO.println s!"td {f[1]!}: want {f[2]!} got {got}"
      continue
    let n (i : Nat) : Nat := f[i]!.toNat!
    let dt : DateTime := DateTime.mk f[0]!.toInt! (n 1) (n 2) (n 3) (n 4) (n 5) (n 6) none none
    let fmt := f[7]!
    let got := dt.strftime fmt
    let want := "\t".intercalate (f.toList.drop 9)
    if got != want then
      bad := bad + 1
      if bad < 10 then IO.println s!"{f[8]!} {fmt}: want [{want}] got [{got}]"
    if dt.isoformat != f[8]! then
      bad := bad + 1
      if bad < 10 then IO.println s!"iso want {f[8]!} got {dt.isoformat}"
  IO.println s!"{lines.length} lines, {bad} mismatches"
  return if bad == 0 then 0 else 1
