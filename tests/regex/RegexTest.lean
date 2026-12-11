/-
Differential test for `Rich.Regex` against CPython's `re`.

Run from the repository root (needs the `Rich.Regex` olean, e.g. `lake build Rich.Regex`):

    lake env lean --run tests/regex/RegexTest.lean [path/to/cases.tsv]

The corpus is produced by `tests/regex/gen_cases.py` (see that file for the format).
-/
import Rich.Regex

open Rich.Regex

/-- Undo the escaping of `gen_cases.py`. -/
partial def unescape (s : String) : String :=
  let rec go (cs : List Char) (acc : String) : String :=
    match cs with
    | [] => acc
    | '\\' :: 'u' :: '{' :: rest =>
      let hex := rest.takeWhile (· != '}')
      let rest' := (rest.dropWhile (· != '}')).drop 1
      let v := hex.foldl (fun a c =>
        a * 16 + (if c.isDigit then c.toNat - 48 else (c.toLower.toNat - 'a'.toNat + 10))) 0
      go rest' (acc.push (Char.ofNat v))
    | '\\' :: 'n' :: rest => go rest (acc.push '\n')
    | '\\' :: 't' :: rest => go rest (acc.push '\t')
    | '\\' :: 'r' :: rest => go rest (acc.push '\r')
    | '\\' :: '\\' :: rest => go rest (acc.push '\\')
    | c :: rest => go rest (acc.push c)
  go s.toList ""

/-- Same escaping as `gen_cases.esc`. -/
def esc (s : String) (extra : List Char := []) : String :=
  s.foldl (init := "") fun acc ch =>
    let o := ch.toNat
    if ch == '\\' then acc ++ "\\\\"
    else if ch == '\t' then acc ++ "\\t"
    else if ch == '\n' then acc ++ "\\n"
    else if ch == '\r' then acc ++ "\\r"
    else if o < 0x20 || (0x7F ≤ o && o ≤ 0x9F) || extra.contains ch || o == 0x2028 || o == 0x2029 ||
        o == 0x85 then
      acc ++ "\\u{" ++ String.ofList (Nat.toDigits 16 o) ++ "}"
    else acc.push ch

def fmtList (items : Array String) : String :=
  ";".intercalate (items.toList.map (esc · [';', ',', ':']))

def parseFlags (s : String) : Flags :=
  { ignoreCase := s.contains 'i', multiline := s.contains 'm', dotAll := s.contains 's',
    verbose := s.contains 'x', ascii := s.contains 'a' }

def fmtMatches (ms : Array Match) : String :=
  ";".intercalate <| ms.toList.map fun m =>
    ",".intercalate <| m.groups.toList.map fun
      | some (a, b) => s!"{a}:{b}"
      | none => "-"

structure Stats where
  total : Nat := 0
  passed : Nat := 0
  failures : Array String := #[]

def Stats.record (st : Stats) (ok : Bool) (msg : Unit → String) : Stats :=
  let st := { st with total := st.total + 1 }
  if ok then { st with passed := st.passed + 1 }
  else { st with failures := if st.failures.size < 20 then st.failures.push (msg ()) else st.failures }

/-- Hand-written checks of the API surface that the corpus does not cover. -/
def apiChecks : Array (String × Bool) :=
  let r := compile! "(?P<a>x)(?<b>y)?(z)"
  let named := compile! "(?<year>\\d{4})-(?<month>\\d\\d)"
  #[("groupNames", r.groupNames == #[("a", 1), ("b", 2)]),
    ("groupIndex?", r.groupIndex? "b" == some 2 && r.groupIndex? "c" == none),
    ("groupCount", r.groupCount == 3),
    ("(?<name>) extension",
      (named.search "on 2024-05!").map (fun m => (m.span, m.group 1, m.group 2)) ==
        some ((3, 10), some (3, 7), some (8, 10))),
    ("matchChars anchored", (r.matchChars (toChars "axz") 1).map (·.span) == some (1, 3) &&
      (r.matchChars (toChars "axz") 0).isNone),
    ("fullmatch", ((compile! "a|ab").fullmatch "ab").map (·.span) == some (0, 2)),
    ("search pos", ((compile! "^a|b").search "aab" 1).map (·.span) == some (2, 3)),
    ("findallGroups", (compile! "(a)(b)?").findallGroups "aba" == #[#["a", "b"], #["a", ""]]),
    ("split maxsplit", (compile! ",").split "a,b,c" 1 == #["a", "b,c"]),
    ("sub count", (compile! "a").sub "aaa" (fun _ => "b") 2 == "bba"),
    ("compile error", (compile "(").toOption.isNone),
    ("flags param", ((compile! "A.B" { ignoreCase := true, dotAll := true }).search "x a\nb").isSome),
    ("unicode offsets", ((compile! "b").search "日本b").map (·.span) == some (2, 3))]

def main (args : List String) : IO UInt32 := do
  let path := args.headD "tests/regex/cases.tsv"
  let lines ← IO.FS.lines path
  let t0 ← IO.monoMsNow
  let mut st : Stats := {}
  let mut cacheKey : String × String := ("\x00", "")
  let mut cache : Except String Regex := .error "none"
  for line in lines do
    if line.isEmpty then continue
    let f := (line.splitOn "\t").toArray
    if f.size < 5 then
      st := st.record false (fun _ => s!"malformed line: {line}")
      continue
    let kind := f[0]!
    if kind == "Q" then
      let got := esc (escape (unescape f[1]!))
      st := st.record (got == f[4]!) (fun _ => s!"escape {f[1]!}: expected {f[4]!} got {got}")
      continue
    let pat := unescape f[1]!
    let flags := f[2]!
    if cacheKey != (pat, flags) then
      cacheKey := (pat, flags)
      cache := compile pat (parseFlags flags)
    if kind == "X" then
      st := st.record cache.toOption.isNone (fun _ => s!"expected compile error: {f[1]!}")
      continue
    match cache with
    | .error e =>
      st := st.record false (fun _ => s!"compile failed: {f[1]!} [{flags}]: {e}")
    | .ok r =>
      let subj := unescape f[3]!
      let expected := f[4]!
      let got :=
        if kind == "M" then fmtMatches (r.finditerChars (toChars subj))
        else if kind == "S" then fmtList (r.split subj)
        else if kind == "F" then fmtList (r.findall subj)
        else if kind == "R" then
          let cs := toChars subj
          esc (r.sub subj (fun m => "<" ++ (m.groupStr cs 0).getD "" ++ ">"))
        else s!"unknown kind {kind}"
      st := st.record (got == expected) fun _ =>
        s!"{kind} /{f[1]!}/ [{flags}] on \"{f[3]!}\"\n    expected: {expected}\n    got:      {got}"
  for (name, ok) in apiChecks do
    st := st.record ok (fun _ => s!"API check failed: {name}")
  let t1 ← IO.monoMsNow
  IO.println s!"Rich.Regex: {st.passed}/{st.total} cases passed ({t1 - t0} ms)"
  for msg in st.failures do
    IO.println s!"  FAIL {msg}"
  return if st.passed == st.total then 0 else 1
