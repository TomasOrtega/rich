import tests.Harness
import Rich.Table

namespace Tests.Parity.Table
open Rich

def movieRows : List (List String) := [
  ["Dec 20, 2019", "Star Wars: The Rise of Skywalker", "$952,110,690"],
  ["May 25, 2018", "Solo: A Star Wars Story", "$393,151,347"],
  ["Dec 15, 2017", "Star Wars Ep. V111: The Last Jedi", "$1,332,539,889"],
  ["Dec 16, 2016", "Rogue One: A Star Wars Story", "$1,332,439,889"]]

def movies (t : Table := Table.new) : Table :=
  let t := t.addColumn "Released" (style := "cyan") (noWrap := true)
    |>.addColumn "Title" (style := "magenta")
    |>.addColumn "Box Office" (justify := .right) (style := "green")
  movieRows.foldl (fun t r => t.addRowOf r) t

def small (t : Table := Table.new) : Table :=
  t.addColumn "A" (footer := "fa") |>.addColumn "Bee" (footer := "fb")
    |>.addRow ["1", "one"] |>.addRow ["22", "two\nlines"] |>.addRow ["333", "three"]

def benchTable : Table := Id.run do
  let mut t := Table.new (title := "Benchmark table") (box := Box.ROUNDED) (headerStyle := "bold magenta")
  for name in ["ID", "Name", "Description", "Price", "Status"] do
    t := t.addColumn name (justify := if name == "ID" || name == "Price" then .right else .left)
  for i in [0:30] do
    t := t.addRow [toString i, s!"Item {i}", s!"A [italic]longer[/italic] description for item {i}",
      PyFloat.formatF (i.toFloat * 3.5) 2, if i % 3 != 0 then "[green]ok[/green]" else "[red]fail[/red]"]
  return t

def lorem : String :=
  "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod tempor " ++
  "incididunt ut labore et dolore magna aliqua."

/-! Randomised tables, mirroring `fuzz_table` in tests/gen/table.py (same LCG). -/

def rnd (n : Nat) : StateM Nat Nat := modifyGet fun x =>
  let x := (x * 1103515245 + 12345) % 2147483648
  ((x >>> 8) % n, x)

def fuzzWords : Array String := #["a", "bb", "ccc", "word", "hello", "longerword", "x",
  "supercalifragilistic", "中文", "日本語テキスト", "[bold]b[/]", "two\nlines", "",
  "some longer text with spaces", "end."]
def fuzzBoxes : Array (Option Box) := #[Box.ASCII, Box.SQUARE, Box.MINIMAL, Box.SIMPLE, Box.HORIZONTALS,
  Box.ROUNDED, Box.HEAVY_HEAD, Box.DOUBLE_EDGE, Box.MARKDOWN, none]
def fuzzPads : Array PaddingDimensions := #[⟨0, 1, 0, 1⟩, 0, ⟨1, 2, 1, 2⟩, ⟨0, 1, 0, 2⟩, ⟨1, 1, 0, 0⟩]

def fuzzText : StateM Nat String := do
  let n ← rnd 4
  let mut parts : Array String := #[]
  for _ in [0:n] do parts := parts.push fuzzWords[← rnd fuzzWords.size]!
  return " ".intercalate parts.toList

def fuzzNested : StateM Nat Table := do
  let mut t := Table.new (box := if (← rnd 2) == 0 then Box.SIMPLE else Box.SQUARE)
  for _ in [0:1 + (← rnd 2)] do
    t := t.addColumn (← fuzzText : String)
  let a ← fuzzText
  let b ← fuzzText
  return t.addRow [a, b]

def fuzzTable : StateM Nat (Table × Nat) := do
  let box := fuzzBoxes[← rnd fuzzBoxes.size]!
  let showHeader := (← rnd 4) != 0
  let showFooter := (← rnd 3) == 0
  let showEdge := (← rnd 4) != 0
  let showLines := (← rnd 3) == 0
  let padding := fuzzPads[← rnd fuzzPads.size]!
  let collapsePadding := (← rnd 3) == 0
  let padEdge := (← rnd 4) != 0
  let expand := (← rnd 3) == 0
  let width ← if (← rnd 6) ≥ 4 then pure (some (20 + (← rnd 40))) else pure none
  let minWidth ← if (← rnd 6) ≥ 4 then pure (some (10 + (← rnd 50))) else pure none
  let leading := if (← rnd 8) == 0 then 1 else 0
  let title ← if (← rnd 4) == 0 then pure (some (TextType.str (← fuzzText))) else pure none
  let titleJustify := #[JustifyMethod.left, .center, .right, .full][← rnd 4]!
  let rowStyles : List StyleLike := if (← rnd 4) == 0 then ["", "on blue"] else []
  let mut t := Table.new (box := box) (showHeader := showHeader) (showFooter := showFooter)
    (showEdge := showEdge) (showLines := showLines) (padding := padding) (collapsePadding := collapsePadding)
    (padEdge := padEdge) (expand := expand) (width := width) (minWidth := minWidth) (leading := leading)
    (title := title) (titleJustify := titleJustify) (rowStyles := rowStyles)
  let ncols := 1 + (← rnd 5)
  for _ in [0:ncols] do
    let justify := #[JustifyMethod.left, .center, .right, .full][← rnd 4]!
    let vertical := #[VerticalAlignMethod.top, .middle, .bottom][← rnd 3]!
    let overflow := #[OverflowMethod.fold, .crop, .ellipsis, .ignore][← rnd 4]!
    let noWrap := (← rnd 5) == 0
    let cwidth ← if (← rnd 8) == 0 then pure (some (1 + (← rnd 15))) else pure none
    let cminWidth ← if (← rnd 6) == 0 then pure (some (← rnd 20)) else pure none
    let cmaxWidth ← if (← rnd 6) == 0 then pure (some (← rnd 20)) else pure none
    let ratio ← if (← rnd 5) == 0 then pure (some (← rnd 4)) else pure none
    let header ← fuzzText
    let footer ← fuzzText
    t := t.addColumn header footer (justify := justify) (vertical := vertical) (overflow := overflow)
      (noWrap := noWrap) (width := cwidth) (minWidth := cminWidth) (maxWidth := cmaxWidth) (ratio := ratio)
  let nrows ← rnd 5
  for _ in [0:nrows] do
    let n ← rnd (ncols + 2)
    let mut cells : Array (Option Cell) := #[]
    for _ in [0:n] do
      if (← rnd 12) == 0 then cells := cells.push (some ((← fuzzNested) : Renderable))
      else cells := cells.push (some (← fuzzText : String))
    let endSection := (← rnd 5) == 0
    t := t.addRow cells.toList (endSection := endSection)
  let w := 5 + (← rnd 70)
  return (t, w)

def fuzzCase (seed : Nat) : Case :=
  { name := s!"table_fuzz_{seed}", width := 80, run := fun c => do
      let mut st := seed
      for i in [0:25] do
        let ((t, w), st') := fuzzTable.run st
        st := st'
        c.print s!"#{i} width={w}"
        c.print t (width := some w) }

def cases : Array Case := #[
  { name := "table_basic", width := 80, run := fun c => do
      c.print (movies (Table.new (title := "Star Wars Movies"))) },
  { name := "table_bench", width := 100, height := 40, run := fun c => c.print benchTable },
  { name := "table_bench_hl", width := 100, height := 40, highlight := true, run := fun c => c.print benchTable },
  { name := "table_markup_off", width := 60, run := fun c => do
      let t := Table.new ["[b]head[/b]", "plain"] (title := "[i]title[/i]") (caption := "[u]cap[/u]")
        |>.addRow ["[red]not markup[/red]", Text.new "[x]"] |>.addColumn "hl [1]" (highlight := some true)
      c.print t (markup := some false)
      c.print t },
  { name := "table_console_markup_off", width := 60, markup := false, run := fun c => do
      c.print (Table.new ["[b]head[/b]", "plain"] (title := "[i]title[/i]")
        |>.addRow ["[red]not markup[/red]", "x"]) },
  { name := "table_boxes", width := 40, run := fun c => do
      for b in Box.all do
        c.print b.name
        c.print (small (Table.new (box := b) (showFooter := true))) },
  { name := "table_boxes_lines", width := 40, run := fun c => do
      for b in Box.all do
        c.print (small (Table.new (box := b) (showLines := true) (title := b.name))) },
  { name := "table_boxes_noheader", width := 40, run := fun c => do
      for b in Box.all do
        c.print (small (Table.new (box := b) (showHeader := false) (caption := b.name))) },
  { name := "table_boxes_noedge", width := 40, run := fun c => do
      for b in Box.all do
        c.print (small (Table.new (box := b) (showEdge := false) (showFooter := true) (showLines := true))) },
  { name := "table_show_flags", width := 50, run := fun c => do
      for header in [true, false] do
        for footer in [true, false] do
          for edge in [true, false] do
            for lines in [true, false] do
              c.print s!"header={PyRepr.pyBoolRepr header} footer={PyRepr.pyBoolRepr footer} edge={PyRepr.pyBoolRepr edge} lines={PyRepr.pyBoolRepr lines}"
              c.print (small (Table.new (showHeader := header) (showFooter := footer) (showEdge := edge)
                (showLines := lines))) },
  { name := "table_no_box", width := 50, run := fun c => do
      c.print (small (Table.new (box := none)))
      c.print (small (Table.new (box := none) (showFooter := true) (showLines := true) (leading := 1)))
      c.print (small (Table.new (box := none) (showHeader := false) (padding := 0))) },
  { name := "table_leading", width := 50, run := fun c => do
      c.print (small (Table.new (leading := 1)))
      c.print (small (Table.new (leading := 2) (showFooter := true) (box := Box.SQUARE)))
      c.print (small (Table.new (leading := 1) (showEdge := false) (box := Box.ROUNDED))) },
  { name := "table_sections", width := 50, run := fun c => do
      let t := Table.new ["Name", "Value"] (box := Box.ROUNDED)
        |>.addRow ["a", "1"] |>.addRow ["b", "2"] (endSection := true) |>.addRow ["c", "3"]
        |>.addSection |>.addRow ["d", "4"] |>.addRow ["e", "5"] |>.addSection
      c.print t
      c.print { t with showFooter := true }
      c.print (Table.new ["x"] |>.addSection) },
  { name := "table_row_styles", width := 60, run := fun c => do
      c.print (movies (Table.new (rowStyles := ["", "on grey11"])))
      c.print (movies (Table.new (rowStyles := ["dim", "bold"]) (box := Box.SIMPLE)))
      c.print (Table.new ["A", "B"] (box := Box.MINIMAL) (rowStyles := ["on blue"])
        |>.addRow ["1", "2"] (style := some "on red") |>.addRow ["3", "4"]
        |>.addRow ["5", "6"] (style := some "italic"))
      c.print (Table.new ["A", "B"] (box := Box.SIMPLE_HEAD)
        |>.addRow ["x", "y"] (style := some "on #203040") |>.addRow ["z", "w"] (style := none)) },
  { name := "table_title_caption", width := 60, run := fun c => do
      for (j, name) in [(JustifyMethod.left, "left"), (.center, "center"), (.right, "right"), (.full, "full")] do
        c.print (movies (Table.new (title := s!"Title {name} justified with some words")
          (caption := s!"Caption {name} justified, a long caption that will wrap around")
          (titleJustify := j) (captionJustify := j)))
      c.print (small (Table.new (title := "[bold]Styled[/] title") (titleStyle := "red on white")
        (caption := "cap") (captionStyle := "italic blue")))
      c.print (small (Table.new (title := Text.new "Text title" (style := "green"))
        (caption := Text.new "Text caption" (justify := some .right))))
      c.print (small (Table.new (title := "") (caption := "")))
      c.print (small (Table.new (title := "no style") (titleStyle := ""))) },
  { name := "table_padding", width := 60, run := fun c => do
      c.print (small (Table.new (padding := 0)))
      c.print (small (Table.new (padding := ((1, 2) : Nat × Nat))))
      c.print (small (Table.new (padding := ((1, 2, 0, 3) : Nat × Nat × Nat × Nat)) (showFooter := true)))
      c.print (small (Table.new (padding := ((1, 2) : Nat × Nat)) (collapsePadding := true)))
      c.print (small (Table.new (padding := ((0, 2) : Nat × Nat)) (padEdge := false)))
      c.print (small (Table.new (padding := 1) (padEdge := false) (collapsePadding := true) (showLines := true)))
      c.print (small (Table.new (padding := ((2, 1, 1, 3) : Nat × Nat × Nat × Nat)) (collapsePadding := true)
        (box := none))) },
  { name := "table_expand", width := 60, run := fun c => do
      c.print (small (Table.new (expand := true)))
      c.print (small (Table.new (width := some 40)))
      c.print (small (Table.new (width := some 20)))
      c.print (small (Table.new (minWidth := some 30)))
      c.print (small (Table.new (minWidth := some 30) (expand := true)))
      c.print (movies (Table.new (expand := true)))
      c.print (small (Table.new (minWidth := some 10) (expand := true)))
      c.print (small (Table.new (width := some 50) (minWidth := some 70))) },
  { name := "table_ratio", width := 60, run := fun c => do
      c.print (Table.new (expand := true) |>.addColumn "one" (ratio := some 1)
        |>.addColumn "two" (ratio := some 2) |>.addColumn "fixed" |>.addRow ["a", "b", "c"])
      c.print (Table.new (expand := true) (box := Box.SQUARE) |>.addColumn "r3" (ratio := some 3)
        |>.addColumn "r1" (ratio := some 1) (width := some 20) |>.addColumn "none"
        |>.addRow ["some text here", "x", "fixed width column"])
      c.print (Table.new (width := some 30) |>.addColumn "A" (ratio := some 1)
        |>.addColumn "B" (ratio := some 1) |>.addColumn "C" (ratio := some 1)
        |>.addRow ["a long piece of text that wraps", "b", "c"])
      c.print (Table.new |>.addColumn "not expanded" (ratio := some 2) |>.addColumn "x" (ratio := some 1)
        |>.addRow ["ratio ignored", "y"])
      c.print (Table.grid (expand := true) |>.addColumn (ratio := some 1)
        |>.addColumn (ratio := some 3) (justify := .right) |>.addRow ["left", "right"])
      c.print (Table.new (expand := true) |>.addColumn "big" (ratio := some 1)
        |>.addColumn "fixed" (minWidth := some 50) |>.addRow ["x", "y"])
      c.print (Table.new (expand := true) |>.addColumn "zero" (ratio := some 0)
        |>.addColumn "one" (ratio := some 1) |>.addRow ["x", "y"]) },
  { name := "table_minmax", width := 60, run := fun c => do
      c.print (Table.new |>.addColumn "min" (minWidth := some 12) |>.addColumn "max" (maxWidth := some 6)
        |>.addColumn "both" (minWidth := some 4) (maxWidth := some 8) |>.addColumn "fixed" (width := some 5)
        |>.addRow ["a", "long text in max column", "text text text", "abcdefghij"])
      c.print (Table.new (box := Box.ASCII) |>.addColumn "w0" (width := some 0)
        |>.addColumn "w1" (width := some 1) |>.addRow ["x", "yy"]) },
  { name := "table_narrow", width := 40, run := fun c => do
      let t := Table.new ["Name", "Description", "Notes"]
        |>.addRow ["short", lorem, "x"] |>.addRow ["a bit longer name", "words", slice lorem 0 50]
      c.print t
      c.print t (width := some 25)
      c.print t (width := some 12)
      c.print t (width := some 6)
      c.print t (width := some 3)
      let t := (Table.new ["nowrap", "wrap"]).modifyColumn 0 ({ · with noWrap := true })
        |>.addRow ["this column will not wrap at all", "this one wraps around nicely"]
      c.print t
      c.print (movies) (width := some 30) },
  { name := "table_overflow", width := 40, run := fun c => do
      for (ov, name) in [(OverflowMethod.fold, "fold"), (.crop, "crop"), (.ellipsis, "ellipsis"), (.ignore, "ignore")] do
        c.print (Table.new (title := name) |>.addColumn "col" (overflow := ov) (maxWidth := some 8)
          |>.addColumn "nowrap" (overflow := ov) (noWrap := true) (maxWidth := some 8)
          |>.addRow ["supercalifragilistic word", "another long line here"]) },
  { name := "table_justify_vertical", width := 70, run := fun c => do
      let mut t := Table.new (showLines := true)
      for (j, name) in [(JustifyMethod.left, "left"), (.center, "center"), (.right, "right"), (.full, "full")] do
        t := t.addColumn name (justify := j) (width := some 12)
      c.print (t.addRow (List.replicate 4 (some ("some words to justify in a cell" : Cell))))
      let mut t2 := Table.new (showLines := true)
      for (v, name) in [(VerticalAlignMethod.top, "top"), (.middle, "middle"), (.bottom, "bottom")] do
        t2 := t2.addColumn name (vertical := v)
      t2 := t2.addColumn "tall"
      c.print (t2.addRow ["a", "b", "c", "1\n2\n3\n4\n5"] |>.addRow ["x\ny", "x\ny", "x\ny", "1\n2\n3\n4"])
      let t3 := Table.new ["A", "B"]
        |>.addRow [(Align.left "top" (vertical := some .top) : Cell), "1\n2\n3"]
        |>.addRow [(Align.center "mid" (vertical := some .middle) : Cell), "1\n2\n3"]
        |>.addRow [(Align.right "bot" (vertical := some .bottom) : Cell), "1\n2\n3"]
      c.print (t3.modifyColumn 0 ({ · with vertical := .bottom }))
      c.print (Table.new [.column { header := "H1\nH2\nH3", footer := "f" },
          .column { header := "short header", vertical := .middle, footer := "foot\ntwo\nthree" }]
          (showFooter := true) |>.addRow ["x", "y"]) },
  { name := "table_cjk", width := 50, run := fun c => do
      let t := Table.new ["名前", "説明"] (title := "日本語のテーブル")
        |>.addRow ["東京", "日本の首都であり、最大の都市です。"]
        |>.addRow ["大阪", "関西地方の中心都市"]
        |>.addRow ["mixed 漢字 text", "😀 emoji 😀 and 한국어"]
      c.print t
      c.print t (width := some 24)
      c.print t (width := some 14) },
  { name := "table_empty", width := 40, run := fun c => do
      c.print (Table.new)
      c.print (Table.new (title := "no columns"))
      c.print (Table.new ["A", "B"])
      c.print (Table.new ["A", "B"] (showHeader := false))
      c.print (Table.new ["A", "B"] (showFooter := true))
      c.print (Table.new ["A", "B"] (title := "header only") (box := Box.ROUNDED))
      c.print (Table.new (showHeader := false) |>.addColumn)
      c.print (Table.new ["", ""] |>.addRow ["", ""])
      c.print (Table.grid)
      c.print (Table.grid |>.addRow []) },
  { name := "table_nested", width := 70, run := fun c => do
      let inner := Table.new ["x", "y"] (box := Box.SIMPLE) |>.addRow ["1", "2"] |>.addRow ["3", "4"]
      c.print (Table.new ["outer", "nested"] (title := "Nested")
        |>.addRow ["first", inner] |>.addRow ["second", movies (Table.new (box := Box.MINIMAL))])
      let deep := Table.new ["level 3"] |>.addRow ["deep cell content"]
      let mid := Table.new ["level 2"] (box := Box.DOUBLE) |>.addRow [deep]
      let top := Table.new ["level 1"] (box := Box.ROUNDED) (expand := true) |>.addRow [mid]
      c.print top
      c.print top (width := some 20)
      c.print (Table.grid (padding := ((0, 1) : Nat × Nat))
        |>.addRow [inner, (Padding.new inner 1 : Renderable)]) },
  { name := "table_grid", width := 50, run := fun c => do
      c.print (Table.grid |>.addColumn |>.addColumn (justify := .right)
        |>.addRow ["Name:", "Value"] |>.addRow ["Longer name:", "v"])
      c.print (Table.grid (padding := 1) |>.addRow ["a", "b", "c"] |>.addRow ["dd", "ee", "ff"])
      c.print (Table.grid (expand := true) |>.addColumn (justify := .left) |>.addColumn (justify := .center)
        |>.addColumn (justify := .right) |>.addRow ["left", "center", "right"])
      c.print (Table.grid ["h1", "h2"] (padEdge := true) (padding := ((0, 2) : Nat × Nat)) |>.addRow ["x", "y"])
      c.print (Table.grid (collapsePadding := false) (padding := ((1, 2) : Nat × Nat))
        |>.addRow ["p", "q"] |>.addRow ["r", "s"]) },
  { name := "table_styles", width := 60, run := fun c => do
      c.print (movies (Table.new (style := "on grey23") (borderStyle := "bright_blue") (headerStyle := "bold red")
        (title := "styled") (titleStyle := "reverse")))
      let t := small (Table.new (showFooter := true) (footerStyle := "italic yellow") (headerStyle := "")
        (borderStyle := "green"))
      let t := t.modifyColumn 0 ({ · with headerStyle := "underline" })
      let t := t.modifyColumn 1 ({ · with footerStyle := "bold", style := "on dark_red" })
      c.print t
      c.print (small (Table.new (box := Box.SIMPLE) (style := "blue") (rowStyles := ["on #101010", "on #303030"]))) },
  { name := "table_highlight", width := 60, run := fun c => do
      c.print (Table.new ["data", "more"] (highlight := true)
        |>.addRow ["1 2 3 True None", "'string' https://example.com"] |>.addColumn "late column")
      c.print (Table.new (title := "1 2 3 not highlighted") |>.addColumn "hl" (highlight := some true)
        |>.addColumn "no" |>.addRow ["[1, 2.5, None]", "[1, 2.5, None]"]) },
  { name := "table_highlight_console", width := 60, highlight := true, run := fun c => do
      c.print (Table.new ["numbers 123", "plain"] (title := "Title 123") |>.addRow ["1 2 3", "x"]) },
  { name := "table_extra_cells", width := 60, run := fun c => do
      c.print (Table.new ["A"] |>.addRow ["1"] |>.addRow ["2", "extra", "more"] |>.addRow [none, "x"]
        |>.addRow [])
      c.print (Table.new ["A", "B"] |>.addRow ["x", "y"] |>.addColumn "C" |>.addRow ["p", "q", "r"])
      c.print (Table.new ["A", "B"] (showFooter := true) |>.addRow ["only"]) },
  { name := "table_columns_obj", width := 60, run := fun c => do
      let t := Table.new [.column { header := "First", style := "red", justify := .center }, "Second",
          .column { header := "Third", footer := "foot", noWrap := true }] (showFooter := true)
        |>.addRow ["a", "b", "c"]
      c.print t
      c.file.putStr s!"{t.rowCount}\n" },
  { name := "table_measure", width := 60, run := fun c => do
      c.print (small) (justify := some .center)
      c.print (small) (justify := some .right)
      c.print (Padding.new (small (Table.new (title := "padded"))) ((0, 4) : Nat × Nat) (expand := false))
      c.print (Align.center (small (Table.new (width := some 30))))
      c.print (Align.center (small (Table.new (minWidth := some 36))))
      c.print (Table.new ["aaa", "b"] (box := Box.ROUNDED) (showEdge := false) |>.addRow ["x", "y"])
        (justify := some .center)
      c.print (Align.center Table.grid)
      c.print (Align.right (Table.new (box := none))) },
  { name := "table_text_cells", width := 60, run := fun c => do
      c.print (Table.new ["Text", "Markup"]
        |>.addRow [Text.new "plain [not markup]", "[bold red]markup[/]"]
        |>.addRow [Text.new "right justified" (justify := some .right), Text.new "styled" (style := "blue on white")]
        |>.addRow [Text.assemble [("multi", "bold"), " ", ("styled", "italic")], ":smile: emoji"]
        |>.addRow [Text.new "no wrap text that is long" (noWrap := some true) (overflow := some .ellipsis),
          "".pushn 'x' 70]) },
  { name := "table_legacy_windows", width := 40, legacyWindows := true, run := fun c => do
      c.print (small (Table.new (box := Box.ROUNDED)))
      c.print (small (Table.new (box := Box.ROUNDED) (safeBox := some false)))
      c.print (small (Table.new (box := Box.HEAVY_HEAD))) },
  { name := "table_unsafe_console", width := 40, legacyWindows := true, safeBox := false, run := fun c => do
      c.print (small (Table.new (box := Box.ROUNDED)))
      c.print (small (Table.new (box := Box.ROUNDED) (safeBox := some true))) },
  { name := "table_many_columns", width := 50, run := fun c => do
      c.print (Table.new ((List.range 12).map fun i => (s!"c{i}" : TableHeader))
        |>.addRow ((List.range 12).map fun i => some (s!"value {i}" : Cell)))
      c.print (Table.new ((List.range 30).map fun i => (s!"col{i}" : TableHeader)) (box := Box.ASCII)
        |>.addRow (List.replicate 30 (some ("v" : Cell)))) },
  { name := "table_wide_content", width := 80, run := fun c => do
      let mut t := Table.new ["id", "text", "more"] (box := Box.HEAVY_EDGE) (showLines := true)
      for i in [0:5] do
        t := t.addRow [toString i, String.join (List.replicate (i % 3 + 1) lorem),
          String.join (List.replicate (i * 4) "word ")]
      c.print t }
] ++ #[1, 3, 4, 5, 6, 7, 8, 9, 10, 11].map fuzzCase

end Tests.Parity.Table
