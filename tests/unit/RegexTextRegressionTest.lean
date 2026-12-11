import Rich.Regex
import Rich.Text

/-!
Regressions for ASCII/Unicode regex scopes, backreferences and Unicode word highlighting.
Expected matches and spans were checked against CPython `re` and Python rich 15.0.0.

Run from the repository root after `lake build Rich.Text`:
  lake env lean --run tests/unit/RegexTextRegressionTest.lean
-/

open Rich

private def regexCase (name pattern subject : String) (expected : Bool)
    (flags : Regex.Flags := {}) : String × Bool :=
  (name, ((Regex.compile! pattern flags).fullmatch subject).isSome == expected)

private def wordCase (name subject : String) (words : List String)
    (expected : Array (Nat × Nat)) (caseSensitive := false) : String × Bool :=
  let (text, count) := (Text.new subject).highlightWords words "bold" caseSensitive
  (name, count == expected.size && text.spans.map (fun s => (s.start, s.stop)) == expected &&
    text.plain == subject && text.length == subject.length &&
    text.spans.all (fun s => s.style == .name "bold"))

private def cases : Array (String × Bool) := #[
  regexCase "ASCII numeric backreference rejects Kelvin sign" "(?ai)([A-Z])\\1" "KK" false,
  regexCase "ASCII numeric backreference folds ASCII" "(?ai)([A-Z])\\1" "Kk" true,
  regexCase "Unicode numeric backreference folds Kelvin sign" "(?i)([A-Z])\\1" "KK" true,
  regexCase "ASCII numeric backreference leaves accented letters distinct" "(?ai)(É)\\1" "Éé" false,
  regexCase "Unicode numeric backreference folds accented letters" "(?i)(É)\\1" "Éé" true,
  regexCase "ASCII named backreference rejects Kelvin sign" "(?ai)(?P<letter>K)(?P=letter)" "KK" false,
  regexCase "ASCII named backreference folds ASCII" "(?ai)(?P<letter>K)(?P=letter)" "Kk" true,
  regexCase "Unicode named backreference folds Kelvin sign" "(?i)(?P<letter>K)(?P=letter)" "KK" true,
  regexCase "Unicode scope overrides outer ASCII" "(?a:(?u:\\w))" "é" true,
  regexCase "Unicode scope overrides ASCII flags argument" "(?u:\\w)" "é" true { ascii := true },
  regexCase "ASCII scope is restored after Unicode scope" "(?a:(?u:\\w)\\w)" "éé" false,
  regexCase "ASCII scope accepts ASCII after Unicode scope" "(?a:(?u:\\w)\\w)" "éa" true,
  regexCase "Unicode scope is restored after ASCII scope" "(?a:\\w)\\w" "aé" true,
  regexCase "Inner ASCII scope still restricts word characters" "(?a:\\w)\\w" "éa" false,
  regexCase "Backreference uses inner Unicode mode" "(?ai:(?u:([A-Z])\\1))" "KK" true,
  regexCase "Backreference uses inner ASCII mode" "(?i:(?a:([A-Z])\\1))" "KK" false,
  regexCase "Backreference restores ASCII mode" "(?ai:(?u:([A-Z])\\1)\\1)" "KKK" false,
  regexCase "Restored ASCII backreference still folds ASCII" "(?ai:(?u:([A-Z])\\1)\\1)" "KKk" true,
  wordCase "Accented and Greek uppercase words" "Éé äÄ Ωω" ["é", "ä", "ω"]
    #[(0, 1), (1, 2), (3, 4), (4, 5), (6, 7), (7, 8)],
  wordCase "Sigma equivalents" "Σσς" ["σ"] #[(0, 1), (1, 2), (2, 3)],
  wordCase "Dotted and dotless I" "İIıi" ["i"] #[(0, 1), (1, 2), (2, 3), (3, 4)],
  wordCase "Long S and Kelvin sign" "ſsS KkK" ["s", "k"]
    #[(0, 1), (1, 2), (2, 3), (4, 5), (5, 6), (6, 7)],
  wordCase "Micro sign and Greek mu" "µμΜ" ["μ"] #[(0, 1), (1, 2), (2, 3)],
  wordCase "Case matching does not expand sharp S to ss" "ßẞ ssSS" ["ss"] #[(3, 5), (5, 7)],
  wordCase "Case matching does not normalize combining accents" "é é" ["é"] #[(0, 1)],
  wordCase "Words are literal, including regex punctuation" "a.b A.B a?b [A]" ["a.b", "[a]"]
    #[(0, 3), (4, 7), (12, 15)],
  wordCase "Earlier short word wins" "foobar foo" ["foo", "foobar"] #[(0, 3), (7, 10)] true,
  wordCase "Earlier long word wins" "foobar foo" ["foobar", "foo"] #[(0, 6), (7, 10)] true,
  wordCase "Word matches do not overlap" "ababa" ["aba", "ba"] #[(0, 3), (3, 5)] true,
  wordCase "Case-sensitive highlighting remains exact" "é É" ["é"] #[(0, 1)] true,
  wordCase "Empty word list follows Python's empty pattern" "ab" [] #[(0, 0), (1, 1), (2, 2)] true,
  wordCase "Empty word follows Python's empty pattern" "ab" [""] #[(0, 0), (1, 1), (2, 2)] true,
  wordCase "Empty alternative allows a nonempty match at the same offset" "a" ["", "a"]
    #[(0, 0), (0, 1), (1, 1)] true,
  ("Existing spans are preserved",
    let original := (Text.new "É é").stylize "underline" 0 (some 1)
    let (text, count) := original.highlightWords ["é"] "bold" false
    count == 2 && text.spans.size == 3 && text.spans[0]? == original.spans[0]? &&
      (text.spans.extract 1 3).map (fun s => (s.start, s.stop)) == #[(0, 1), (2, 3)])
]

def main : IO UInt32 := do
  let mut failures := 0
  for (name, passed) in cases do
    if !passed then
      failures := failures + 1
      IO.println s!"FAIL {name}"
  IO.println s!"Regex/Text regressions: {cases.size - failures}/{cases.size} passed"
  return if failures == 0 then 0 else 1
