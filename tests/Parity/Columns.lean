import tests.Harness
import Rich.Columns

namespace Tests.Parity.Columns
open Rich

def words : List String := ["apple", "banana", "cherry", "date", "elderberry", "fig", "grape", "honeydew",
  "kiwi", "lemon", "mango", "nectarine", "orange", "papaya", "quince", "raspberry",
  "strawberry", "tangerine", "ugli", "vanilla", "watermelon", "xigua", "yam", "zucchini"]

def mixedItems : List Renderable :=
  let t := Table.new ["a", "b"] (box := Box.ROUNDED) |>.addRow ["1", "2"]
  ["[bold]markup[/bold]", Text.new "text object" (style := "green"), t,
   Padding.new "padded" 1 (style := "on blue"), "plain string", "名前 漢字 wide", "😀😀"]

/-! Randomised columns, mirroring `fuzz_columns` in tests/gen/columns.py. -/

def rnd (n : Nat) : StateM Nat Nat := modifyGet fun x =>
  let x := (x * 1103515245 + 12345) % 2147483648
  ((x >>> 8) % n, x)

def fuzzWords : Array String := #["a", "bb", "ccc", "word", "hello", "longerword", "x",
  "supercalifragilistic", "中文", "日本語テキスト", "[bold]b[/]", "two\nlines", "", "end."]
def fuzzPads : Array PaddingDimensions := #[⟨0, 1, 0, 1⟩, 0, ⟨1, 2, 1, 2⟩, ⟨0, 1, 0, 2⟩, ⟨0, 2, 0, 0⟩]
def fuzzAlign : Array (Option AlignMethod) := #[none, some .left, some .center, some .right]

def fuzzItem : StateM Nat String := do
  let mut parts : Array String := #[]
  for _ in [0:1 + (← rnd 3)] do parts := parts.push fuzzWords[← rnd fuzzWords.size]!
  return " ".intercalate parts.toList

def fuzzColumns : StateM Nat (Columns × Nat) := do
  let mut items : Array String := #[]
  for _ in [0:← rnd 30] do items := items.push (← fuzzItem)
  let padding := fuzzPads[← rnd fuzzPads.size]!
  let expand := (← rnd 3) == 0
  let equal := (← rnd 3) == 0
  let columnFirst := (← rnd 2) == 0
  let rightToLeft := (← rnd 4) == 0
  let align := fuzzAlign[← rnd 4]!
  let width ← if (← rnd 5) == 0 then pure (some (3 + (← rnd 10))) else pure none
  let title ← if (← rnd 5) == 0 then pure (some (TextType.str (← fuzzItem))) else pure none
  let w := 15 + (← rnd 65)
  return (Columns.new items.toList (padding := padding) (expand := expand) (equal := equal)
    (columnFirst := columnFirst) (rightToLeft := rightToLeft) (align := align) (width := width)
    (title := title), w)

def fuzzCase (seed : Nat) : Case :=
  { name := s!"columns_fuzz_{seed}", width := 80, run := fun c => do
      let mut st := seed
      for i in [0:20] do
        let ((cols, w), st') := fuzzColumns.run st
        st := st'
        c.print s!"#{i} width={w}"
        c.print cols (width := some w) }

def cases : Array Case := #[
  { name := "columns_bench", width := 100, height := 40, run := fun c => do
      c.print (Columns.new ((List.range 60).map fun i => s!"item number {i}")) },
  { name := "columns_bench_hl", width := 100, height := 40, highlight := true, run := fun c => do
      c.print (Columns.new ((List.range 60).map fun i => s!"item number {i}")) },
  { name := "columns_in_table", width := 60, run := fun c => do
      c.print (Table.new ["name", "columns"] (box := Box.ROUNDED)
        |>.addRow ["fruits", Columns.new (words.take 12)]
        |>.addRow ["short", Columns.new ["x", "y"] (expand := true)])
      c.print (Table.grid (expand := true) |>.addColumn (ratio := some 1) |>.addColumn (ratio := some 1)
        |>.addRow [Columns.new (words.take 8) (equal := true),
          Columns.new ((words.drop 8).take 8) (columnFirst := true)]) },
  { name := "columns_basic", width := 60, run := fun c => do
      c.print (Columns.new words)
      c.print (Columns.new (words.take 3))
      c.print (Columns.new ["single"]) },
  { name := "columns_equal_expand", width := 60, run := fun c => do
      c.print (Columns.new words (equal := true))
      c.print (Columns.new words (expand := true))
      c.print (Columns.new words (equal := true) (expand := true)) },
  { name := "columns_column_first", width := 60, run := fun c => do
      c.print (Columns.new words (columnFirst := true))
      c.print (Columns.new (words.take 7) (columnFirst := true))
      c.print (Columns.new (words.take 5) (columnFirst := true) (equal := true))
      c.print (Columns.new words (columnFirst := true) (rightToLeft := true)) },
  { name := "columns_right_to_left", width := 60, run := fun c => do
      c.print (Columns.new words (rightToLeft := true))
      c.print (Columns.new (words.take 5) (rightToLeft := true) (equal := true) (expand := true)) },
  { name := "columns_align", width := 60, run := fun c => do
      for a in [AlignMethod.left, .center, .right] do
        c.print (Columns.new (words.take 10) (align := some a) (equal := true))
      c.print (Columns.new (words.take 10) (align := some .center) (expand := true))
      c.print (Columns.new (words.take 10) (align := some .right) (columnFirst := true)) },
  { name := "columns_width", width := 60, run := fun c => do
      c.print (Columns.new words (width := some 10))
      c.print (Columns.new (words.take 6) (width := some 12) (expand := true))
      c.print (Columns.new (words.take 6) (width := some 5))
      c.print (Columns.new (words.take 6) (width := some 8) (align := some .right)) },
  { name := "columns_padding", width := 60, run := fun c => do
      c.print (Columns.new words (padding := ((0, 3) : Nat × Nat)))
      c.print (Columns.new (words.take 8) (padding := ((1, 2) : Nat × Nat)))
      c.print (Columns.new (words.take 8) (padding := 0))
      c.print (Columns.new (words.take 8) (padding := ((0, 1, 0, 4) : Nat × Nat × Nat × Nat))) },
  { name := "columns_title", width := 60, run := fun c => do
      c.print (Columns.new words (title := "Fruits"))
      c.print (Columns.new (words.take 4) (title := Text.new "Styled title" (style := "bold red")) (expand := true)) },
  { name := "columns_empty", width := 60, run := fun c => do
      c.print (Columns.new ([] : List String))
      c.print ({} : Columns)
      c.print "after" },
  { name := "columns_mixed", width := 60, run := fun c => do
      c.print (Columns.new mixedItems)
      c.print (Columns.new mixedItems (equal := true))
      c.print (Columns.new mixedItems (columnFirst := true) (align := some .center)) },
  { name := "columns_narrow", width := 20, run := fun c => do
      c.print (Columns.new words)
      c.print (Columns.new ["a long string that is wider than the console width", "short"])
      c.print (Columns.new (words.take 6) (equal := true) (expand := true)) },
  { name := "columns_highlight", width := 60, highlight := true, run := fun c => do
      c.print (Columns.new ((List.range 10).map fun i => s!"value {i} = {PyFloat.pyRepr (i.toFloat * 1.5)}")) },
  { name := "columns_many", width := 80, run := fun c => do
      c.print (Columns.new ((List.range 200).map toString))
      c.print (Columns.new ((List.range 50).map fun i => "".pushn 'x' (i % 7 + 1)) (columnFirst := true)) }
] ++ #[1, 2, 3, 4].map fuzzCase

end Tests.Parity.Columns
