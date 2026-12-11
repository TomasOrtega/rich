import tests.Harness
import Rich.Layout
import Rich.LayoutTree

namespace Tests.Parity.Layout
open Rich

def regions (c : Console) (layout : Layout) (width height : Nat) : IO Unit := do
  let c ← c.refresh
  for (lay, lr) in layout.renderRegions c (c.options.updateDimensions width height) do
    let name := match lay.name with | some n => n | none => "None"
    let r := lr.region
    c.print s!"{name} {r.x} {r.y} {r.width} {r.height} {lr.render.size}" (markup := some false)

def nm (s : String) : Option String := some s

def cases : Array Case := #[
  { name := "layout_placeholder", width := 40, height := 8, run := fun c => do
      c.print (Layout.new) },
  { name := "layout_named_placeholder", width := 40, height := 6, run := fun c => do
      c.print (Layout.new (name := nm "root"))
      c.print (Layout.new (name := nm "sized") (size := some 3) (minimumSize := 2) (ratio := 4)) },
  { name := "layout_split_column", width := 40, height := 12, run := fun c => do
      let layout := (Layout.new (name := nm "root")).splitColumn
        #[Layout.new (name := nm "header") (size := some 3), Layout.new (name := nm "main"),
          Layout.new (name := nm "footer") (size := some 3)]
      c.print layout },
  { name := "layout_split_row", width := 60, height := 6, run := fun c => do
      let layout := Layout.new.splitRow
        #[Layout.new (name := nm "a"), Layout.new (name := nm "b") (ratio := 2),
          Layout.of "fixed" (name := nm "c") (size := some 10)]
      c.print layout },
  { name := "layout_nested", width := 60, height := 14, run := fun c => do
      let layout := (Layout.new (name := nm "root")).split
        #[Layout.new (name := nm "header") (size := some 3), Layout.new (ratio := 1) (name := nm "main"),
          Layout.new (size := some 4) (name := nm "footer")]
      let layout := layout.modify "main" (·.splitRow #[Layout.new (name := nm "side"),
        Layout.new (name := nm "body") (ratio := 2) (minimumSize := 20)])
      let layout := layout.modify "side" (·.split #[Layout.new (name := nm "top"), Layout.new (name := nm "bottom")])
      let layout := layout.updateNamed "header" (Panel.new "[bold]Header[/]" (style := "on blue"))
      let layout := layout.updateNamed "body"
        (Text.new "Body text that is quite long and should wrap around inside the region" "green")
      let layout := layout.updateNamed "footer" "Footer [italic]markup[/]"
      c.print layout
      regions c layout 60 14 },
  { name := "layout_visible", width := 40, height := 6, run := fun c => do
      let layout := Layout.new.splitRow #[Layout.of "one" (name := nm "one"),
        Layout.of "two" (name := nm "two") (visible := false), Layout.of "three" (name := nm "three")]
      c.print layout
      let layout := layout.modify "two" ({ · with visible := true })
      let layout := layout.modify "one" ({ · with visible := false })
      c.print layout },
  { name := "layout_add_unsplit", width := 40, height := 5, run := fun c => do
      let layout := (Layout.of "root content").splitRow #[Layout.of "a", Layout.of "b"]
      let layout := layout.addSplit #[Layout.of "c", ("plain string" : Renderable)]
      c.print layout
      c.print layout.unsplit },
  { name := "layout_minimum_size", width := 30, height := 6, run := fun c => do
      c.print (Layout.new.splitRow #[Layout.of "x" (minimumSize := 20), Layout.of "y" (minimumSize := 20),
        Layout.of "z" (size := some 5)])
      c.print (Layout.new.splitRow #[Layout.of "p" (minimumSize := 0) (size := some 40), Layout.of "q" (minimumSize := 0)])
      c.print (Layout.new.splitRow #[Layout.of "r" (ratio := 0), Layout.of "s" (ratio := 3), Layout.of "t" (size := some 0)]) },
  { name := "layout_ratios", width := 37, height := 7, run := fun c => do
      c.print (Layout.new.splitColumn #[Layout.of "1" (ratio := 1), Layout.of "2" (ratio := 2), Layout.of "3" (ratio := 3)])
      c.print (Layout.new.splitRow ((Array.range 5).map fun i => Layout.of (toString (i + 1)) (ratio := i + 1))) },
  { name := "layout_narrow", width := 12, height := 6, run := fun c => do
      c.print ((Layout.new (name := nm "a very long name")).splitRow
        #[Layout.new (name := nm "left side"), Layout.new (name := nm "r") (size := some 5)]) },
  { name := "layout_narrow_tiny", width := 5, height := 3, run := fun c => do
      c.print (Layout.new (name := nm "x"))
      c.print Layout.new },
  { name := "layout_cjk", width := 40, height := 6, run := fun c => do
      c.print ((Layout.new (name := nm "中文")).splitRow
        #[Layout.of "你好世界，这是一个很长的句子" (name := nm "左"), Layout.new (name := nm "右边")]) },
  { name := "layout_empty_renderable", width := 30, height := 4, run := fun c => do
      let layout := Layout.new.splitRow #[Layout.of "", Layout.of (Text.new ""), Layout.new (name := nm "u")]
      c.print (layout.updateNamed "u" "") },
  { name := "layout_print_height", width := 30, height := 20, run := fun c => do
      c.print ((Layout.new (name := nm "h")).splitColumn #[Layout.of "top", Layout.of "bottom"]) (height := some 6) },
  { name := "layout_in_panel", width := 40, height := 20, run := fun c => do
      let layout := Layout.new.splitRow #[Layout.of "left", Layout.of "right"]
      c.print (Panel.new layout (height := some 6) (title := some "Layout in panel")) },
  { name := "layout_get", width := 40, height := 5, run := fun c => do
      let layout := (Layout.new (name := nm "root")).splitRow
        #[Layout.new (name := nm "left"), Layout.new (name := nm "right") (visible := false)]
      let layout := layout.modify "right" (·.splitColumn #[Layout.new (name := nm "deep")])
      for name in ["root", "left", "right", "deep", "missing"] do
        let found := match layout.get? name with | some l => l.repr | none => "None"
        c.print s!"{name}: {found}" (markup := some false)
      if (layout.get? "missing").isNone then
        c.print s!"\"No layout with name {PyRepr.pyStrRepr "missing"}\"" (markup := some false)
      match Splitter.ofName? "diagonal" with
      | .error e => c.print e (markup := some false)
      | .ok _ => pure ()
      c.print (Layout.new (name := nm "x") (size := some 3) (minimumSize := 2) (ratio := 3)).repr (markup := some false)
      c.print (layout.get! "deep") },
  { name := "layout_refresh_screen", width := 30, height := 6, run := fun c => do
      let layout := (Layout.new (name := nm "root")).splitRow
        #[Layout.of "left" (name := nm "left"), Layout.of "right" (name := nm "right")]
      c.print layout
      let _ ← c.setAltScreen true
      let layout := layout.updateNamed "right" "[bold]updated[/] content here"
      layout.refreshScreen c "right"
      let _ ← c.setAltScreen false },
  { name := "layout_style_renderables", width := 40, height := 6, run := fun c => do
      let layout := Layout.new.splitRow #[Layout.of (Panel.new "A" (borderStyle := "red")),
        Layout.of (Panel.fit "B" (title := some "t"))]
      c.print layout (style := some "on grey23") },
  { name := "layout_tree", width := 80, run := fun c => do
      let layout := (Layout.new (name := some "root")).split #[Layout.new (name := some "header") (size := some 3),
        Layout.new (ratio := 1) (name := some "main"), Layout.new (size := some 10) (name := some "footer")]
      let layout := layout.modify "main" (·.splitRow #[Layout.new (name := some "side"),
        Layout.new (name := some "body") (ratio := 2) (minimumSize := 4)])
      let layout := layout.modify "side" fun l => { l with visible := false }
      let layout := layout.modify "body" (·.splitColumn #[Layout.new, Layout.new (name := some "deep")])
      c.print layout.tree
      c.print (Layout.new).tree }
]

end Tests.Parity.Layout
