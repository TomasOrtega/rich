import Rich.PyRepr
def unhex (s : String) : String :=
  let bs := (List.range (s.length / 2)).map fun i =>
    (String.Pos.Raw.extract s ⟨2*i⟩ ⟨2*i+2⟩).foldl (fun acc c => acc * 16 + (if c.isDigit then c.toNat - 48 else c.toNat - 87)) 0
  String.fromUTF8! (ByteArray.mk (bs.map (·.toUInt8)).toArray)
def main (args : List String) : IO UInt32 := do
  let lines := (← IO.FS.readFile args[0]!).splitOn "\n" |>.filter (· ≠ "")
  let mut bad := 0
  for l in lines do
    match l.splitOn "\t" with
    | [a, b] =>
      let got := Rich.PyRepr.pyStrRepr (unhex a)
      if got != unhex b then
        bad := bad + 1
        if bad < 10 then IO.println s!"want {unhex b} got {got}"
    | _ => pure ()
  IO.println s!"{lines.length} strings, {bad} mismatches"
  return if bad == 0 then 0 else 1
