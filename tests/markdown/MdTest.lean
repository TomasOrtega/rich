import Lean.Data.Json
import Rich.MarkdownIt

/-!
Token-stream parity test for `Rich.MarkdownIt` against markdown-it-py.

    nice lake build Rich.MarkdownIt
    nice lake env lean --run tests/markdown/MdTest.lean [CASES.jsonl] [NAME-PREFIX…]

Reads the cases written by `tests/markdown/gen_cases.py` and compares the JSON rendering of
every token (all fields, children included) with markdown-it-py's. Prints the first
differing token of each failing case; exits with 1 if any case fails.
-/

open Lean Rich.MarkdownIt

def main (args : List String) : IO UInt32 := do
  let path := args.headD "tests/markdown/cases.jsonl"
  let prefixes := args.drop 1
  let content ← IO.FS.readFile path
  let mut pass := 0
  let mut fail := 0
  let mut shown := 0
  let t0 ← IO.monoMsNow
  for line in content.splitOn "\n" do
    if line.isEmpty then continue
    let j ← IO.ofExcept (Json.parse line)
    let name ← IO.ofExcept (j.getObjValAs? String "name")
    if !prefixes.isEmpty && !prefixes.any (name.startsWith ·) then continue
    let src ← IO.ofExcept (j.getObjValAs? String "src")
    let expected ← IO.ofExcept (j.getObjValAs? (Array String) "tokens")
    let got := (parse src).map Token.toJson
    if got == expected then
      pass := pass + 1
    else
      fail := fail + 1
      if shown < 40 then
        shown := shown + 1
        IO.println s!"FAIL {name}: src={(Json.str src).compress}"
        let n := max got.size expected.size
        for i in [0:n] do
          let g := got[i]?.getD "<none>"
          let e := expected[i]?.getD "<none>"
          if g != e then
            IO.println s!"  token {i}:\n    expected {e}\n    got      {g}"
            break
        if got.size != expected.size then
          IO.println s!"  token count: expected {expected.size}, got {got.size}"
  let t1 ← IO.monoMsNow
  IO.println s!"{pass}/{pass + fail} cases passed ({t1 - t0} ms)"
  return if fail == 0 then 0 else 1
