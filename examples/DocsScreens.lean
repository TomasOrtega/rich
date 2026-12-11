import Rich
import Rich.Demo
import examples.docs.Text
import examples.docs.Tables
import examples.docs.Panels
import examples.docs.Trees
import examples.docs.Columns
import examples.docs.Syntax
import examples.docs.Markdown
import examples.docs.Pretty
import examples.docs.Progress
import examples.docs.Logging
import examples.docs.Layout

/-!
`lake exe rich-docs-screens [DIR]`: render the documentation examples (`examples/docs/`) and
the feature card to SVG files in `DIR` (default `docs/_static/screens`), using the console's
own SVG export. Each picture is the real output of the code shown next to it.
-/

open Rich

/-- A fixed clock, so the pictures don't change from one build to the next. -/
def fixedDatetime : DateTime := { year := 2026, month := 1, day := 2, hour := 3, minute := 4, second := 5 }

/-- (file name, window title, width, example). -/
def screens : List (String × String × Nat × (Console → IO Unit)) := [
  ("demo", "lake exe rich-demo", 100, fun c => c.print Rich.Demo.makeTestCard),
  ("text", "Text and markup", 80, Docs.Text.run),
  ("tables", "Tables", 80, Docs.Tables.run),
  ("panels", "Panels", 80, Docs.Panels.run),
  ("trees", "Trees", 80, Docs.Trees.run),
  ("columns", "Columns", 80, Docs.Columns.run),
  ("syntax", "Syntax highlighting", 80, Docs.Syntax.run),
  ("markdown", "Markdown", 80, Docs.Markdown.run),
  ("pretty", "Pretty printing", 80, Docs.Pretty.run),
  ("progress", "Progress", 80, Docs.Progress.run),
  ("logging", "Logging", 80, Docs.Logging.run),
  ("layout", "Layout", 80, Docs.Layout.run)]

def main (args : List String) : IO UInt32 := do
  let dir : System.FilePath := args.headD "docs/_static/screens"
  IO.FS.createDirAll dir
  for (name, title, width, run) in screens do
    let (console, _) ← Console.newBuffer (width := width) (height := 25) (record := true)
      (highlight := true)
    let console := { console with getTime := pure 1000.0, getDatetime := pure fixedDatetime }
    run console
    console.saveSvg (dir / s!"{name}.svg") (title := title)
    IO.println s!"wrote {dir / s!"{name}.svg"}"
  return 0
