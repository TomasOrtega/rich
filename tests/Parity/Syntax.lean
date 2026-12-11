import tests.Harness
import Rich.Syntax

namespace Tests.Parity.Syntax
open Rich
open Rich.Pygments (getLexerByName getAllStyles)

def sample (name : String) : IO String := IO.FS.readFile ("tests/syntax_samples/" ++ name)

/-- (case suffix, lexer alias, sample file) -/
def langs : Array (String × String × String) := #[
  ("python", "python", "sample.py"), ("python3", "python3", "sample.py"), ("py", "py", "sample.py"),
  ("pycon", "pycon", "sample_pycon.txt"), ("json", "json", "sample.json"),
  ("bash", "bash", "sample.sh"), ("toml", "toml", "sample.toml"), ("yaml", "yaml", "sample.yaml"),
  ("javascript", "javascript", "sample.js"), ("typescript", "typescript", "sample.ts"),
  ("c", "c", "sample.c"), ("cpp", "cpp", "sample.cpp"), ("rust", "rust", "sample.rs"),
  ("go", "go", "sample.go"), ("html", "html", "sample.html"), ("xml", "xml", "sample.xml"),
  ("css", "css", "sample.css"), ("sql", "sql", "sample.sql"), ("diff", "diff", "sample.diff"),
  ("ini", "ini", "sample.ini"), ("make", "make", "Makefile"), ("markdown", "markdown", "sample.md"),
  ("lean4", "lean4", "sample.lean"), ("text", "text", "sample.txt")]

def langCases : Array Case := langs.flatMap fun (suffix, alias, fname) => #[
  { name := s!"syntax_lang_{suffix}", width := 80, run := fun c => do
      c.print (Syntax.new (← sample fname) alias) },
  { name := s!"syntax_tokens_{suffix}", width := 80, run := fun c => do
      let lexer := (getLexerByName alias { stripnl := false, ensurenl := true }).get!
      for (t, v) in lexer.getTokens (← sample fname) do
        c.print (Text.new s!"{t} {PyRepr.pyStrRepr v}") (softWrap := some true) }]

/-- More languages, token streams only: (case suffix, lexer alias, file under `syntax_samples/extra`) -/
def extra : Array (String × String × String) := #[
  ("php", "php", "sample.php"), ("lua", "lua", "sample.lua"), ("csharp", "csharp", "sample.cs"),
  ("swift", "swift", "sample.swift"), ("objective_c", "objective-c", "sample.m"),
  ("elixir", "elixir", "sample.ex"), ("scheme", "scheme", "sample.scm"),
  ("common_lisp", "common-lisp", "sample.lisp"), ("cuda", "cuda", "sample.cu"),
  ("arduino", "arduino", "sample.ino"), ("java", "java", "Sample.java"), ("kotlin", "kotlin", "sample.kt"),
  ("haskell", "haskell", "sample.hs"), ("perl", "perl", "sample.pl"), ("powershell", "powershell", "sample.ps1"),
  ("docker", "docker", "Dockerfile"), ("smarty", "smarty", "sample.tpl")]

def showTokens (c : Console) (lexer : Rich.Pygments.Lexer) (code : String) : IO Unit := do
  for (t, v) in lexer.getTokens code do
    c.print (Text.new s!"{t} {PyRepr.pyStrRepr v}") (softWrap := some true)

def extraCases : Array Case := (extra.map fun (suffix, alias, fname) =>
  { name := s!"syntax_tokens_x_{suffix}", width := 80, run := fun c => do
      showTokens c (getLexerByName alias { stripnl := false, ensurenl := true }).get! (← sample ("extra/" ++ fname)) }) ++ #[
  { name := "syntax_lang_x_php", width := 80, run := fun c => do
      c.print (Syntax.new (← sample "extra/sample.php") "php" (lineNumbers := true)) },
  { name := "syntax_lexer_options", width := 80, run := fun c => do
      let dump (l : Rich.Pygments.Lexer) (code : String) : IO Unit := do
        c.print (Text.new l.name) (softWrap := some true)
        showTokens c l code
      let php := "echo strlen('x'); $y = array_map(null, []);\n"
      dump (getLexerByName "php").get! php
      dump (getLexerByName "php" { startinline := true }).get! php
      dump (getLexerByName "php" { startinline := true, funcnamehighlighting := false }).get! php
      let lua := "print(string.format('%d', 1), foo.bar, table.insert)\n"
      dump (getLexerByName "lua").get! lua
      dump (getLexerByName "lua" { funcnamehighlighting := false }).get! lua
      let cCode := "size_t n; int32_t m; atomic_int a; ssize_t k; FILE *f;\n"
      dump (getLexerByName "c").get! cCode
      dump (getLexerByName "c" { stdlibhighlighting := false, c99highlighting := false }).get! cCode
      dump (getLexerByName "c" { c11highlighting := false, platformhighlighting := false }).get! cCode
      c.print (Syntax.new php (getLexerByName "php" { startinline := true }).get!) }]

def SNIPPET : String := "def fib(n: int) -> int:
    \"\"\"Return the n-th Fibonacci number.\"\"\"
    if n < 2:  # base case
        return n
    return fib(n - 1) + fib(n - 2)

print([fib(i) for i in range(10)], 'done', 0x1F, 3.5)
"

def themeCases : Array Case := (getAllStyles ++ #["ansi_dark", "ansi_light", "no-such-style"]).map fun (style : String) =>
  { name := s!"syntax_theme_{style}", width := 60, run := fun c =>
      c.print (Syntax.new SNIPPET "python" (theme := style) (lineNumbers := true)) }

def TABS : String := "def f():\n\tif x:\n\t\treturn 1\n\treturn\t2  # tab\tinside\n"
def DEDENT : String := "    def f():\n        return 1\n\n    \n    x = 2\n"

def guesses : Array (String × Option String) := #[
  ("x.py", some "import os\n"), ("x.py", none), ("x.json", some "{}"), ("x.js", some "var x = 1;"),
  ("x.js", some "{% block x %}{{ y }}"), ("page.html", some "<!DOCTYPE html>\n<html></html>"),
  ("page.html", some "<?php echo 1; ?>"), ("page.html", some "<p>hi</p>"),
  ("data.xml", some "<?xml version='1.0'?><a/>"),
  ("data.xml", some "<a>b</a>"), ("style.css", some "a { color: red; }"), ("q.sql", some "SELECT 1;"),
  ("q.sql", some "DECLARE @x INT"), ("q.sql", some "select {{ ref('a') }}"), ("x.h", some "#include <stdio.h>\n"),
  ("x.h", some "@interface Foo\n@end\n"), ("Makefile", some "all:\n"), ("x.mk", some "A = $(B)\n"),
  ("x.lean", some "import Mathlib\n"), ("x.lean", some "import data.nat\n"), ("x.lean", some "def x := 1\n"),
  ("x.rb", some "puts 1"), ("x.unknownext", some "hello"), (".bashrc", some "alias x=y"), ("x.txt", some "text"),
  ("dir.d/file", some "x"), ("x.cpp", some "using namespace std;"), ("x.yml", some "a: 1"), ("x.PY", some "x = 1"),
  ("x.tsx", some "let x = 1"), ("x.sh", some "#!/bin/bash\n"), ("x.ini", some "[a]\nb=c\n"), ("x.diff", some "diff x")]

def rangeStr : Option Nat × Option Nat → String
  | (a, b) =>
    let f : Option Nat → String := fun x => match x with | some n => toString n | none => "None"
    s!"range ({f a}, {f b})"

def optionCases : Array Case := #[
  { name := "syntax_bench_sample", width := 100, height := 40, run := fun c => do
      let code ← IO.FS.readFile "bench/data/sample.py"
      c.print (Syntax.new code "python" (lineNumbers := true) (theme := "monokai")) },
  { name := "syntax_line_numbers", width := 60, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (startLine := 98))
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (highlightLines := [2, 4, 99]))
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (startLine := 0) (highlightLines := [0, 3])) },
  { name := "syntax_line_range", width := 60, run := fun c => do
      let ranges : List (Option Nat × Option Nat) := [(some 2, some 4), (none, some 3), (some 5, none),
        (none, none), (some 3, some 3), (some 10, some 20), (some 0, some 2), (some 2, some 0), (some 7, some 9)]
      for rng in ranges do
        c.print (rangeStr rng) (markup := some false)
        c.print (Syntax.new SNIPPET "python" (lineRange := some rng))
        c.print (Syntax.new SNIPPET "python" (lineRange := some rng) (lineNumbers := true) (highlightLines := [3])) },
  { name := "syntax_word_wrap", width := 30, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (wordWrap := true))
      c.print (Syntax.new SNIPPET "python" (wordWrap := true) (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (wordWrap := false))
      c.print (Syntax.new SNIPPET "python" (wordWrap := false) (lineNumbers := true)) },
  { name := "syntax_word_wrap_narrow", width := 16, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (wordWrap := true) (lineNumbers := true) (theme := "ansi_dark"))
      c.print (Syntax.new SNIPPET "python" (wordWrap := true) (lineNumbers := true) (lineRange := some (some 2, some 3)))
      c.print (Syntax.new SNIPPET "python" (wordWrap := false) (lineNumbers := true) (theme := "default")) },
  { name := "syntax_code_width", width := 60, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (codeWidth := some 20))
      c.print (Syntax.new SNIPPET "python" (codeWidth := some 20) (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (codeWidth := some 0))
      c.print (Syntax.new SNIPPET "python" (codeWidth := some 80) (wordWrap := true)) },
  { name := "syntax_tab_size", width := 50, run := fun c => do
      c.print (Syntax.new TABS "python")
      c.print (Syntax.new TABS "python" (tabSize := 2))
      c.print (Syntax.new TABS "python" (tabSize := 8) (lineNumbers := true))
      c.print (Syntax.new TABS "python" (tabSize := 3) (indentGuides := true)) },
  { name := "syntax_indent_guides", width := 60, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (indentGuides := true))
      c.print (Syntax.new SNIPPET "python" (indentGuides := true) (lineNumbers := true))
      c.print (Syntax.new (← sample "sample.yaml") "yaml" (indentGuides := true) (tabSize := 2) (theme := "ansi_light"))
      c.print (Syntax.new SNIPPET "python" (indentGuides := true) (wordWrap := true) (theme := "ansi_dark")) },
  { name := "syntax_padding", width := 50, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (padding := 1))
      c.print (Syntax.new SNIPPET "python" (padding := ((1, 2) : Nat × Nat)) (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (padding := ((0, 1, 2, 3) : Nat × Nat × Nat × Nat)) (theme := "ansi_dark"))
      c.print (Syntax.new SNIPPET "python" (padding := ((1, 4) : Nat × Nat)) (wordWrap := true) (lineNumbers := true)) },
  { name := "syntax_background", width := 50, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (backgroundColor := some "#000033"))
      c.print (Syntax.new SNIPPET "python" (backgroundColor := some "red") (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (backgroundColor := some "default") (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (backgroundColor := some "#102030") (theme := "ansi_light") (lineNumbers := true))
      c.print (Syntax.new SNIPPET "python" (backgroundColor := some "default") (theme := "ansi_dark") (wordWrap := true)) },
  { name := "syntax_dedent", width := 40, run := fun c => do
      c.print (Syntax.new DEDENT "python")
      c.print (Syntax.new DEDENT "python" (dedent := true))
      c.print (Syntax.new DEDENT "python" (dedent := true) (lineNumbers := true))
      c.print (Syntax.new "\tdef g():\n\t    pass\n" "python" (dedent := true)) },
  { name := "syntax_edges", width := 40, run := fun c => do
      c.print (Syntax.new "" "python")
      c.print (Syntax.new "" "python" (lineNumbers := true))
      c.print (Syntax.new "x = 1" "python")
      c.print (Syntax.new "x = 1" "python" (lineNumbers := true))
      c.print (Syntax.new "x = 1\n\n\n" "python" (lineNumbers := true))
      c.print (Syntax.new "\n\nx = 1\n\n" "python")
      c.print (Syntax.new "x = 1\r\ny = 2\rz = 3\n" "python")
      c.print (Syntax.new "s = '日本語のテキスト'  # wide 文字 characters here\n" "python" (lineNumbers := true))
      c.print (Syntax.new "s = '日本語のテキスト'  # wide 文字 characters\n" "python" (wordWrap := true) (lineNumbers := true))
      c.print (Syntax.new "x = 1\n" "no-such-lexer")
      c.print (Syntax.new "x = 1\n" "") },
  { name := "syntax_stylize_range", width := 60, run := fun c => do
      let s := Syntax.new SNIPPET "python"
        |>.stylizeRange "bold red" (1, 4) (1, 7)
        |>.stylizeRange "on blue" (2, 0) (3, 10) (styleBefore := true)
        |>.stylizeRange "underline" (5, 2) (5, 100)
        |>.stylizeRange "reverse" (99, 0) (100, 1)
        |>.stylizeRange "italic" (7, 0) (8, 0)
      c.print s
      let t := Syntax.new SNIPPET "python" (lineNumbers := true) (lineRange := some (some 2, some 5))
        |>.stylizeRange "bold magenta" (3, 4) (4, 8)
        |>.stylizeRange "strike" (0, 0) (1, 3)
      c.print t },
  { name := "syntax_measure", width := 80, run := fun c => do
      let ss := #[Syntax.new SNIPPET "python", Syntax.new SNIPPET "python" (lineNumbers := true),
        Syntax.new SNIPPET "python" (codeWidth := some 30),
        Syntax.new SNIPPET "python" (padding := ((1, 3) : Nat × Nat)),
        Syntax.new SNIPPET "python" (codeWidth := some 30) (lineNumbers := true) (padding := 2),
        Syntax.new "" "python", Syntax.new "日本語\n" "python" (lineNumbers := true) (startLine := 99)]
      for s in ss do
        let m := c.measure s.toRenderable (some c.options)
        c.print s!"{m.minimum} {m.maximum}"
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true)) (width := some 40) },
  { name := "syntax_highlight_method", width := 60, run := fun c => do
      let s := Syntax.new SNIPPET "python" (theme := "ansi_dark")
      let text := s.highlight "x = [1, 2]\nprint(x)\n"
      c.print text
      c.print (PyRepr.pyStrRepr text.plain) (markup := some false)
      c.print (s.highlight SNIPPET (lineRange := some (some 2, some 3))) },
  { name := "syntax_lexer_object", width := 60, run := fun c => do
      c.print (Syntax.new "\n\nx = 1\n\n" (getLexerByName "python").get!)
      c.print (Syntax.new "\n\nx = 1\n\n" (getLexerByName "python" { stripnl := false }).get!)
      c.print (Syntax.new "[1, 2]" (getLexerByName "json").get! (lineNumbers := true)) },
  { name := "syntax_color_256", width := 60, colorSystem := some "256", run := fun c => do
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (highlightLines := [2]))
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (theme := "ansi_dark")) },
  { name := "syntax_color_standard", width := 60, colorSystem := some "standard", run := fun c => do
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (highlightLines := [2]))
      c.print (Syntax.new SNIPPET "python" (theme := "solarized-light")) },
  { name := "syntax_no_color", width := 60, colorSystem := none, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (highlightLines := [2]) (wordWrap := true)) },
  { name := "syntax_legacy_windows", width := 60, legacyWindows := true, run := fun c => do
      c.print (Syntax.new SNIPPET "python" (lineNumbers := true) (highlightLines := [1, 3])) },
  { name := "syntax_from_path", width := 70, run := fun c => do
      for name in ["sample.rs", "sample.go", "sample.yaml", "sample.json", "Makefile", "sample.c",
                   "sample.html", "sample.xml", "sample.css", "sample.sql", "sample.diff", "sample.ini",
                   "sample.md", "sample.lean", "sample.ts", "sample.js", "sample.toml", "sample.sh"] do
        let s ← Syntax.fromPath ("tests/syntax_samples/" ++ name) (lineNumbers := true) (lineRange := some (some 1, some 4))
        c.print s!"{name}:" (markup := some false)
        c.print s
      c.print (← Syntax.fromPath "tests/syntax_samples/sample.py" (lexer := some "text") (lineRange := some (some 1, some 2))) },
  { name := "syntax_guess_lexer", width := 80, run := fun c => do
      for (path, code) in guesses do
        c.print s!"{path} -> {Syntax.guessLexer path code}" (markup := some false) }
]

def cases : Array Case := langCases ++ extraCases ++ themeCases ++ optionCases

end Tests.Parity.Syntax
