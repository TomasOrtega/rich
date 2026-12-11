import Rich

/-!
# Parity test harness

A `Case` renders something to a console configured exactly like the Python
harness (`tests/gen/harness.py`) and compares the output byte-for-byte with
`tests/golden/<name>.txt`, produced by Python rich.
-/

namespace Tests
open Rich

structure Case where
  name : String
  width : Nat := 80
  height : Nat := 25
  highlight : Bool := false
  emoji : Bool := true
  markup : Bool := true
  colorSystem : Option String := some "truecolor"
  record : Bool := false
  softWrap : Bool := false
  tabSize : Nat := 8
  legacyWindows : Bool := false
  safeBox : Bool := true
  forceTerminal : Bool := true
  run : Console → IO Unit

/-- Make escape codes and invisible characters visible for diagnostics. -/
def visible (s : String) : String :=
  String.join <| s.toList.map fun c =>
    if c == '\x1b' then "␛" else if c == '\n' then "⏎\n" else if c == '\t' then "→" else c.toString

/-- Replace hyperlink ids (random in rich) with a placeholder. -/
def normalizeLinks (s : String) : String := Id.run do
  let parts := s.splitOn "\x1b]8;id="
  match parts with
  | [] => return s
  | first :: rest =>
    let mut out := first
    for p in rest do
      match p.splitOn ";" with
      | _ :: tl => out := out ++ "\x1b]8;id=X;" ++ ";".intercalate tl
      | [] => out := out ++ "\x1b]8;id=" ++ p
    return out

def goldenDir : System.FilePath := "tests" / "golden"

/-- The harness's fixed `get_datetime` (see tests/gen/harness.py). -/
def fixedDatetime : DateTime := { year := 2026, month := 1, day := 2, hour := 3, minute := 4, second := 5 }

/-- Render a case with Lean rich. -/
def render (c : Case) : IO String := do
  let (console, buf) ← Console.newBuffer c.width c.height c.colorSystem c.forceTerminal c.record c.markup
    c.emoji c.highlight c.softWrap (tabSize := c.tabSize) (legacyWindows := c.legacyWindows) (safeBox := c.safeBox)
  -- the Python harness fixes get_time and get_datetime
  let console := { console with getTime := pure 1000.0, getDatetime := pure fixedDatetime }
  c.run console
  Console.getBufferOutput buf

/-- Run cases, comparing with golden files. Returns the number of failures. -/
def runCases (cases : Array Case) (filter : List String := []) (verbose := false) : IO Nat := do
  let mut failures := 0
  let mut passed := 0
  let mut missing := 0
  for c in cases do
    if !filter.isEmpty && !filter.any (fun f => c.name.startsWith f) then continue
    let path := goldenDir / (c.name ++ ".txt")
    if !(← path.pathExists) then
      IO.println s!"MISSING golden for {c.name}"
      missing := missing + 1
      continue
    let expected := normalizeLinks (← IO.FS.readFile path)
    let got ← try (normalizeLinks <$> render c) catch e => pure s!"<exception: {e}>"
    if got == expected then
      passed := passed + 1
      if verbose then IO.println s!"ok   {c.name}"
    else
      failures := failures + 1
      IO.println s!"FAIL {c.name}"
      let el := (expected.splitOn "\n").toArray
      let gl := (got.splitOn "\n").toArray
      let mut shown := 0
      for i in [0:max el.size gl.size] do
        let e := el[i]?.getD "<none>"
        let g := gl[i]?.getD "<none>"
        if e != g && shown < 3 then
          IO.println s!"  line {i + 1}:\n    expected: {visible e}\n    got:      {visible g}"
          shown := shown + 1
  IO.println s!"{passed} passed, {failures} failed, {missing} missing golden"
  return failures + missing

end Tests
