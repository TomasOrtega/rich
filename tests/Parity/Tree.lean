import tests.Harness
import Rich.Tree

namespace Tests.Parity.Tree
open Rich

def sample : Tree :=
  (Tree.new "Root")
  |>.add "Fruit" (build := fun t => t.add "Apple" |>.add "Banana"
      |>.add "Citrus" (build := fun t => t.add "Orange" |>.add "Lemon"))
  |>.add "Vegetables" (build := (·.add "Carrot"))
  |>.add "Nuts"

def chain : Nat → Nat → Tree → Tree
  | 0, _, n => n
  | k + 1, i, n => n.add s!"level{i}" (build := fun lv => chain k (i + 1) (lv.add s!"leaf{i}"))

def printMeasure (c : Console) (t : Tree) (o : ConsoleOptions) : IO Unit := do
  let m := c.measure t (some o)
  c.print s!"{m.minimum} {m.maximum}"

def cases : Array Case := #[
  { name := "tree_basic", width := 40, run := fun c => do
      c.print sample
      c.print (Tree.new "Lonely root")
      c.print ((Tree.new "One child").add "only" (build := (·.add "grandchild"))) },
  { name := "tree_guide_styles", width := 50, run := fun c => do
      let tree := (Tree.new "Styled" (guideStyle := "bold bright_blue"))
        |>.add "bold guides (heavy)" (build := (·.add "inherits heavy"))
        |>.add "double" (guideStyle := some "underline2 red")
            (build := fun b => b.add "double child" |>.add "double child 2" (build := (·.add "deeper")))
        |>.add "thin green" (guideStyle := some "green")
            (build := fun d => d.add "thin child" |>.add "bold again" (guideStyle := some "bold") (build := (·.add "x")))
      c.print tree },
  { name := "tree_styles", width := 50, run := fun c => do
      let tree := (Tree.new "[b]Root[/b]" (style := "italic") (guideStyle := "dim"))
        |>.add "Red node" (style := some "red")
            (build := fun a => a.add "inherits red"
              |>.add "on blue background" (style := some "on blue") (build := (·.add "child of blue bg")))
        |>.add (Text.new "Text label" (style := "magenta"))
        |>.add "plain [underline]markup[/]" (style := some (.style (Style.new (bold := some true))))
        |>.add "guide with bgcolor" (guideStyle := some "yellow on red") (build := (·.add "leaf"))
      c.print tree },
  { name := "tree_expanded", width := 40, run := fun c => do
      let tree := (Tree.new "Root")
        |>.add "collapsed" (expanded := false) (build := fun a => a.add "hidden 1" |>.add "hidden 2")
        |>.add "open" (build := (·.add "visible" (build :=
            (·.add "collapsed leaf parent" (expanded := false) (build := (·.add "hidden"))))))
        |>.add "last"
      c.print tree
      c.print (Tree.new "collapsed root" (expanded := false))
      c.print ((Tree.new "collapsed root with kids" (expanded := false)).add "kid") },
  { name := "tree_hide_root", width := 40, run := fun c => do
      c.print { sample with hideRoot := true }
      c.print ((Tree.new "hidden" (hideRoot := true)).add "single" (build := (·.add "child")))
      c.print (Tree.new "hidden" (hideRoot := true))
      let t3 := (Tree.new "hidden" (hideRoot := true) (guideStyle := "bold red"))
        |>.add "a" (build := fun x => x.add "a1" |>.add "a2")
        |>.add "b" (build := (·.add "b1"))
      c.print t3 },
  { name := "tree_highlight", width := 60, run := fun c => do
      c.print ((Tree.new "Numbers 123 and 'strings' True None" (highlight := true)).add "child 456 [1, 2, 3]"
        (build := (·.add "http://example.org 0x1F")))
      c.print ((Tree.new "No highlight 123 True").add "child 456") },
  { name := "tree_wide", width := 24, run := fun c => do
      let tree := (Tree.new "A root label that is long enough to wrap around")
        |>.add "A child label which also wraps over several lines" (build := fun a =>
            a.add "Grandchild with more words that wrap" (build := (·.add "Great grandchild deep in the tree"))
            |>.add "中文字符的标签很宽")
        |>.add "multi\nline\nlabel" (build := (·.add "child\nof multi"))
        |>.add "last child with wrapping text here"
      c.print tree },
  { name := "tree_narrow", width := 10, run := fun c => c.print (chain 4 0 (Tree.new "root")) },
  { name := "tree_very_narrow", width := 4, run := fun c => c.print sample },
  { name := "tree_ascii", width := 40, run := fun c => do
      let c := { c with encoding := "ascii" }
      let t := { sample with children := sample.children.modify 0 fun ch => { ch with guideStyle := "bold" } }
      c.print t },
  { name := "tree_legacy", width := 40, legacyWindows := true, run := fun c => do
      let t := (Tree.new "Legacy" (guideStyle := "bold"))
        |>.add "a" (build := (·.add "b"))
        |>.add "c" (guideStyle := some "underline2")
      c.print t },
  { name := "tree_renderable_labels", width := 40, run := fun c => do
      let inner := (Tree.new "inner tree").add "inner child"
      let tree := (Tree.new (Padding.new "padded root" ((0, 2) : Nat × Nat) (style := "on green")))
        |>.add inner
        |>.add (Group.new [.str "group line 1", .str "group line 2"])
        |>.add (Align.right (.str "right"))
        |>.add ""
        |>.add "after empty"
      c.print tree },
  { name := "tree_justify", width := 40, run := fun c => do
      c.print sample (justify := some .center)
      c.print sample (justify := some .right)
      c.print sample (justify := some .left)
      c.print sample (justify := some .full) },
  { name := "tree_measure", width := 40, run := fun c => do
      for t in [sample, Tree.new "x", Tree.new "collapsed" (expanded := false)] do
        printMeasure c t c.options
      let t := sample.add "a much longer label at the top level of this tree"
      printMeasure c t c.options
      printMeasure c t (c.options.updateWidth 20) },
  { name := "tree_style_names", width := 40, run := fun c => do
      c.print ((Tree.new "root" (style := "layout.tree.row") (guideStyle := "layout.tree.column")).add "child"
        (build := (·.add "grandchild" (style := some "not dim green")))) },
  { name := "tree_segments", width := 30, run := fun c => do
      c.print ({ segments := c.render sample (some (c.options.update (width := some 16))) } : Segments) }
]

end Tests.Parity.Tree
