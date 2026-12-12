import Lake
open Lake DSL System

package rich where
  version := v!"0.1.0"
  description := "Rich text and beautiful formatting in the terminal, for Lean 4 (a port of Python's rich)"
  keywords := #["terminal", "ansi", "color", "formatting", "cli", "table", "progress", "markdown", "syntax-highlighting"]
  license := "MIT"
  licenseFiles := #["LICENSE", "THIRD_PARTY_NOTICES"]

/-- Native helpers (terminal size). -/
target rich_ffi.o pkg : FilePath := do
  let oFile := pkg.buildDir / "c" / "rich_ffi.o"
  let srcJob ← inputTextFile <| pkg.dir / "c" / "rich_ffi.c"
  let weakArgs := #["-I", (← getLeanIncludeDir).toString]
  buildO oFile srcJob weakArgs #["-fPIC", "-O2"] "cc" getLeanTrace

@[default_target]
lean_lib Rich where
  moreLinkObjs := #[rich_ffi.o]

lean_exe «rich-demo» where
  root := `examples.Demo

/-- Parity tests against Python rich (golden files in tests/golden). -/
lean_lib RichTests where
  srcDir := "."
  roots := #[`tests.Harness]
  globs := #[.one `tests.Harness, .submodules `tests.Parity]

@[test_driver]
lean_exe «rich-tests» where
  root := `tests.Main

/-- Benchmarks against Python rich: see bench/. -/
lean_exe «rich-bench» where
  root := `bench.Bench

/-- Startup-time probe for the benchmarks. -/
lean_exe «rich-hello» where
  root := `bench.Hello

/-- The documentation examples (docs/gallery.md). -/
lean_lib DocsExamples where
  srcDir := "."
  globs := #[.submodules `examples.docs]

/-- Render the documentation examples to SVG: `lake exe rich-docs-screens [DIR]`. -/
lean_exe «rich-docs-screens» where
  root := `examples.DocsScreens

/-- The tour from docs/guide.md: `lake exe rich-tour`. -/
lean_exe «rich-tour» where
  root := `examples.Tour
