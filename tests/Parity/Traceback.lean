import tests.Harness
import Rich.Traceback

/-! Parity cases for `Rich.Traceback` (Python: tests/gen/traceback_cases.py). -/

namespace Tests.Parity.Traceback
open Rich Rich.Traceback

def S : String := "tests/traceback_samples/"
def APP : String := S ++ "app.py"

private def s (x : String) : PyValue := .str x
private def i (n : Int) : PyValue := .int n

def LOCALS : Array (String × PyValue) := #[
  ("argv", .list #[s "app", s "config.json"]),
  ("config", .dict #[(s "name", s "demo"), (s "values", .list #[i 1, i 2, i 3]), (s "verbose", .bool true)]),
  ("result", .float 4.0),
  ("_hidden", s "sunder"),
  ("__file__", s "app.py"),
  ("long_text", s ("".pushn 'x' 120)),
  ("many", .list (((List.range 30).map fun (n : Nat) => PyValue.int (Int.ofNat n)).toArray)),
  ("nested", .dict #[(s "a", .dict #[(s "b", .dict #[(s "c", .list #[i 1, i 2, .dict #[(s "d", .none)]])])])])]

def mainFrame (locals : Option (Array (String × PyValue)) := none)
    (last : Option ((Nat × Nat) × (Nat × Nat)) := none) : Frame :=
  { filename := APP, lineno := 21, name := "main", locals, lastInstruction := last }

def appFrames : Array Frame := #[
  { filename := APP, lineno := 37, name := "<module>" },
  { filename := APP, lineno := 21, name := "main", lastInstruction := some ((21, 8), (21, 58)) }]

def frame (f : String) (l : Nat) (n : String) (locals : Option (Array (String × PyValue)) := none)
    (last : Option ((Nat × Nat) × (Nat × Nat)) := none) : Frame :=
  { filename := f, lineno := l, name := n, locals, lastInstruction := last }

def stk (t v : String) (frames : Array Frame := #[]) (notes : Array String := #[]) (isCause := false)
    (syntaxError : Option SyntaxErrorInfo := none) (isGroup := false) (exceptions : Array Trace := #[]) : Stack :=
  { excType := t, excValue := v, frames, notes, isCause, syntaxError, isGroup, exceptions }

def se (offset : Int) (filename line : String) (lineno : Nat) (msg : String) : Option SyntaxErrorInfo :=
  some { offset, filename, line, lineno, msg }

def tr (stacks : List Stack) : Trace := ⟨stacks.toArray⟩

def one (t v : String) (frames : Array Frame := #[]) : Trace := { stacks := #[{ excType := t, excValue := v, frames }] }

def cases : Array Case := #[
  { name := "traceback_basic", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "result too large: 4.0" appFrames)) },
  { name := "traceback_default_width", run := fun c => do
      c.print (← Traceback.new (one "ValueError" "result too large: 4.0" appFrames)) },
  { name := "traceback_no_frames", width := 100, run := fun c => do
      c.print (← Traceback.new (one "KeyError" "'missing'"))
      c.print (← Traceback.new (one "StopIteration" ""))
      c.printException (IO.userError "config file is invalid") },
  { name := "traceback_notes", width := 100, run := fun c => do
      c.print (← Traceback.new (tr [stk "ValueError" "bad [value] 42" #[mainFrame]
        (notes := #["first note", "second note with 'str' 3.5"])])) },
  { name := "traceback_chain_cause", width := 100, run := fun c => do
      c.print (← Traceback.new (tr [stk "RuntimeError" "could not compute" #[frame APP 37 "<module>"],
        stk "ValueError" "result too large: 4.0" #[mainFrame] (isCause := true)])) },
  { name := "traceback_chain_context", width := 100, run := fun c => do
      c.print (← Traceback.new (tr [stk "KeyError" "'x'" #[frame APP 14 "compute"],
        stk "ZeroDivisionError" "division by zero" #[frame APP 33 "process"],
        stk "OSError" "disk full" (isCause := true)])) },
  { name := "traceback_syntax_error", width := 100, run := fun c => do
      c.print (← Traceback.new (tr [stk "SyntaxError" "invalid syntax"
        (syntaxError := se 12 (S ++ "bad_syntax.py") "def broken(:\n" 1 "invalid syntax")])) },
  { name := "traceback_syntax_error_variants", width := 80, run := fun c => do
      c.print (← Traceback.new (tr [stk "SyntaxError" "x" (syntaxError := se 5 "<stdin>" "1 +* 2" 1 "invalid syntax")]))
      c.print (← Traceback.new (tr [stk "SyntaxError" "x"
        (syntaxError := se 0 "missing.py" "    x = [1, 2" 3 "'[' was never closed")]))
      c.print (← Traceback.new (tr [stk "IndentationError" "x"
        (syntaxError := se 40 (S ++ "bad_syntax.py") "  pass  " 2 "unexpected indent")]) (width := some 50))
      c.print (← Traceback.new (tr [stk "SyntaxError" "x" #[mainFrame] (notes := #["note one"])
        (syntaxError := se 3 (S ++ "bad_syntax.py") "def broken(:" 1 "bad")])) },
  { name := "traceback_locals", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "result too large: 4.0"
        #[mainFrame (some LOCALS) (some ((21, 8), (21, 58)))]) (showLocals := true)) },
  { name := "traceback_locals_options", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some LOCALS)]) (showLocals := true)
        (localsHideDunder := false) (localsHideSunder := true) (localsMaxLength := some 3) (localsMaxString := some 10))
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some LOCALS)]) (showLocals := true)
        (localsHideDunder := false) (localsMaxDepth := some 2) (indentGuides := false))
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some LOCALS)]))
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some #[("__x", i 1)])]) (showLocals := true)) },
  { name := "traceback_locals_overflow", width := 60, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some #[("s", s (strRepeat "word " 30)), ("t", s "abc")])])
        (showLocals := true) (localsOverflow := some .ellipsis) (localsMaxString := none)) },
  { name := "traceback_angle_filename", width := 100, run := fun c => do
      c.print (← Traceback.new (one "NameError" "name 'y' is not defined" #[
        frame "<string>" 1 "<module>" (some #[("a", i 1), ("b", s "two")]),
        frame "<stdin>" 3 "f", mainFrame]) (showLocals := true)) },
  { name := "traceback_missing_file", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ImportError" "cannot import name 'x'" #[
        frame (S ++ "does_not_exist.py") 10 "load", mainFrame])) },
  { name := "traceback_max_frames", width := 100, run := fun c => do
      let frames := (Array.replicate 12 (frame (S ++ "deep.py") 4 "recurse")).push (frame (S ++ "deep.py") 3 "recurse")
      c.print (← Traceback.new (one "RecursionError" "maximum recursion depth exceeded" frames) (maxFrames := 6)) },
  { name := "traceback_max_frames_small", width := 100, run := fun c => do
      let frames := Array.replicate 6 (frame (S ++ "deep.py") 4 "recurse")
      c.print (← Traceback.new (one "RecursionError" "deep" frames) (maxFrames := 1) (extraLines := 0))
      c.print (← Traceback.new (one "RecursionError" "deep" frames) (maxFrames := 5) (extraLines := 0)) },
  { name := "traceback_max_frames_unlimited", width := 100, run := fun c => do
      let frames := Array.replicate 5 (frame (S ++ "deep.py") 4 "recurse")
      c.print (← Traceback.new (one "RecursionError" "deep" frames) (maxFrames := 0) (extraLines := 1)) },
  { name := "traceback_extra_lines", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[frame APP 21 "main"]) (extraLines := 0))
      c.print (← Traceback.new (one "ValueError" "v" #[frame APP 2 "<module>"]) (extraLines := 5))
      c.print (← Traceback.new (one "ValueError" "v" #[frame APP 37 "<module>"]) (extraLines := 1))
      c.print (← Traceback.new (one "ValueError" "v" #[frame APP 80 "ghost"]) (extraLines := 2)) },
  { name := "traceback_themes", width := 100, run := fun c => do
      for theme in ["monokai", "ansi_light", "github-dark"] do
        c.print (← Traceback.new (one "ValueError" "v" #[frame APP 14 "compute" (last := some ((14, 11), (14, 34)))])
          (theme := some (.name theme)) (showLocals := true)) },
  { name := "traceback_theme_locals", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some #[("x", i 1), ("y", .list #[i 1, i 2])])])
        (theme := some (.name "monokai")) (showLocals := true)) },
  { name := "traceback_word_wrap", width := 70, run := fun c => do
      let f := frame (S ++ "wide.py") 2 "greet" (last := some ((2, 14), (2, 80)))
      let t := one "TypeError" "can only concatenate str" #[f]
      c.print (← Traceback.new t (wordWrap := true) (codeWidth := some 40))
      c.print (← Traceback.new t (wordWrap := false) (codeWidth := some 40))
      c.print (← Traceback.new t (codeWidth := none)) },
  { name := "traceback_width", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame]) (width := some 60))
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame]) (width := none) (extraLines := 0)) },
  { name := "traceback_narrow", width := 40, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "a long message that will wrap across lines [1, 2, 3]" appFrames)
        (showLocals := true)) },
  { name := "traceback_indent_guides", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[frame APP 13 "compute"]) (indentGuides := false)) },
  { name := "traceback_last_instruction", width := 100, run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[
        frame APP 30 "run" (last := some ((29, 4), (31, 20))),
        frame APP 12 "compute" (last := some ((12, 0), (12, 30))),
        frame APP 21 "main" (last := some ((90, 1), (90, 5)))])) },
  { name := "traceback_lexers", width := 100, run := fun c => do
      c.print (← Traceback.new (one "SystemExit" "1" #[
        frame (S ++ "script") 5 "<module>", frame (S ++ "notes.txt") 2 "read",
        frame (S ++ "crlf.py") 2 "windows_style"])) },
  { name := "traceback_group", width := 100, run := fun c => do
      let sub1 := one "ValueError" "first" #[frame APP 14 "compute"]
      let sub2 := tr [stk "TypeError" "second", stk "KeyError" "'k'" (isCause := true)]
      c.print (← Traceback.new (tr [stk "ExceptionGroup" "many errors (2 sub-exceptions)" #[mainFrame]
        (isGroup := true) (exceptions := #[sub1, sub2])])) },
  { name := "traceback_group_nested", width := 80, run := fun c => do
      let inner := tr [stk "ExceptionGroup" "inner (1 sub-exception)" (isGroup := true)
        (exceptions := #[one "OSError" "nope"])]
      c.print (← Traceback.new (tr [stk "ExceptionGroup" "outer (2 sub-exceptions)" (isGroup := true)
        (exceptions := #[inner, one "ValueError" ""]), stk "RuntimeError" "before"])) },
  { name := "traceback_suppress", width := 100, run := fun c => do
      -- Keep displayed paths relative: replacing an absolute prefix after rendering
      -- leaves padding (or wrapping) dependent on the checkout path's length.
      let helperDir := S ++ "lib"
      let helpers := helperDir ++ "/helpers.py"
      let trace := one "AttributeError" "'int' object has no attribute 'missing'" #[
        mainFrame (some #[("x", i 1)]), frame helpers 2 "helper" (some #[("x", i 1)])]
      let tb ← Traceback.new trace (suppress := [helperDir]) (showLocals := true)
      -- Check constructor normalization separately, then match the relative fixture paths.
      unless tb.suppress == #[← Traceback.abspath helperDir] do
        throw (IO.userError "Traceback.new did not normalize the suppression path")
      c.print ({ tb with suppress := #[helperDir] } : Traceback) },
  { name := "traceback_wrap_main", width := 100, run := fun c => do
      let code ← Traceback.wrapMain (do throw (IO.userError "boom")) (console := some c)
      c.print s!"exit code {code}"
      let code ← Traceback.wrapMainUnit (discard <| IO.FS.readFile "tests/traceback_samples/missing.txt")
        (console := some c)
      c.print s!"exit code {code}"
      let code ← Traceback.wrapMain (pure 3) (console := some c)
      c.print s!"exit code {code}"
      c.print (← Traceback.ofError "a plain string error")
      c.print (← Traceback.new (Trace.ofError (42 : Nat) (notes := #["from a Nat"])) (width := some 40)) },
  { name := "traceback_standard_colors", width := 100, colorSystem := some "standard", run := fun c => do
      c.print (← Traceback.new (one "ValueError" "v" #[mainFrame (some #[("x", .list #[i 1, i 2])])])
        (showLocals := true) (theme := some (.name "monokai"))) }
]

end Tests.Parity.Traceback
