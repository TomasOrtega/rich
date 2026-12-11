-- Python-compatibility helpers
import Rich.Util
import Rich.Regex
import Rich.PyFloat
import Rich.PyNumber
import Rich.PyRepr
import Rich.DateTime
-- Core
import Rich.Cells
import Rich.Color
import Rich.Style
import Rich.Segment
import Rich.Theme
import Rich.Emoji
import Rich.Measure
import Rich.Text
import Rich.Markup
import Rich.Highlighter
import Rich.ConsoleBase
import Rich.Containers
import Rich.Padding
import Rich.Console
import Rich.Box
import Rich.Terminal
import Rich.Errors
-- Renderables
import Rich.Panel
import Rich.Rule
import Rich.Table
import Rich.Columns
import Rich.Tree
import Rich.Layout
import Rich.LayoutTree
import Rich.Bar
import Rich.Spinner
import Rich.ProgressBar
import Rich.EmojiRenderable
import Rich.Repr
import Rich.Pretty
import Rich.Json
import Rich.Scope
import Rich.Syntax
import Rich.MarkdownIt
import Rich.Markdown
-- Live displays and interaction
import Rich.LiveRender
import Rich.Live
import Rich.Status
import Rich.Screen
import Rich.FileProxy
import Rich.Progress
import Rich.Prompt
import Rich.Pager
-- Output and diagnostics
import Rich.Ansi
import Rich.Export
import Rich.FileSize
import Rich.Diagnose
import Rich.LogRender
import Rich.ConsoleLog
import Rich.Logging
import Rich.Traceback
import Rich.Inspect

/-!
# rich for Lean 4

`import Rich` brings in the whole library: a port of Python's
[rich](https://github.com/Textualize/rich) 15.0.0 with byte-identical output.
Two modules need the Lean compiler API and are imported separately:
`Rich.ReprDerive` (`deriving ToPretty`) and `Rich.JsonLean` (`ToPretty Lean.Json`).
-/
